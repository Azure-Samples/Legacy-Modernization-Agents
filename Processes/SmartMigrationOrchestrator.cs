using System.Globalization;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Persistence;

namespace CobolToQuarkusMigration.Processes;

/// <summary>
/// Smart migration orchestrator that automatically routes files to the appropriate process:
/// - Small files (below threshold) → MigrationProcess (direct conversion)
/// - Large files (above threshold) → ChunkedMigrationProcess (smart chunking)
/// - Files whose whole-program prompt would not fit the converter model's context budget
///   (<see cref="ContextWindowBudget"/>) → ChunkedMigrationProcess as well
/// 
/// This ensures no code is ever truncated or lost during migration.
/// </summary>
public class SmartMigrationOrchestrator
{
    private readonly ResponsesApiClient? _responsesClient;
    private readonly IChatClient _chatClient;
    private readonly ILoggerFactory _loggerFactory;
    private readonly ILogger<SmartMigrationOrchestrator> _logger;
    private readonly FileHelper _fileHelper;
    private readonly AppSettings _settings;
    private readonly IMigrationRepository _migrationRepository;
    private readonly EnhancedLogger _enhancedLogger;

    /// <summary>
    /// Statistics about file categorization for dashboard display.
    /// </summary>
    public class MigrationStats
    {
        public int? RunId { get; set; }
        public int TotalFiles { get; set; }
        public int SmallFiles { get; set; }
        public int LargeFiles { get; set; }
        public int ChunkedFiles { get; set; }
        public int DirectFiles { get; set; }
        public long TotalChunks { get; set; }
        /// <summary>The run finished but was marked Failed because its generated output failed validation.</summary>
        public bool ValidationFailed { get; set; }
        /// <summary>Programs not sent to the AI because nothing changed since their last assisted conversion.</summary>
        public int Unchanged { get; set; }
        /// <summary>Every selected program was unchanged, so nothing was converted.</summary>
        public bool NothingChanged { get; set; }
        public List<FileCategorizationInfo> FileCategorization { get; set; } = new();
    }

    /// <summary>
    /// Information about how a file was categorized.
    /// </summary>
    public class FileCategorizationInfo
    {
        public string FileName { get; set; } = string.Empty;
        public int LineCount { get; set; }
        public int CharCount { get; set; }
        public int EstimatedPromptTokens { get; set; }
        public bool RequiresChunking { get; set; }
        /// <summary>Chunked only because a whole-program prompt would not fit the model's context budget.</summary>
        public bool ExceedsContextBudget { get; set; }
        public int EstimatedChunks { get; set; }
        public string ProcessingMethod { get; set; } = string.Empty;
    }

    /// <summary>
    /// Initializes a new SmartMigrationOrchestrator.
    /// </summary>
    public SmartMigrationOrchestrator(
        ResponsesApiClient? responsesClient,
        IChatClient chatClient,
        ILoggerFactory loggerFactory,
        FileHelper fileHelper,
        AppSettings settings,
        IMigrationRepository migrationRepository)
    {
        _responsesClient = responsesClient;
        _chatClient = chatClient;
        _loggerFactory = loggerFactory;
        _logger = loggerFactory.CreateLogger<SmartMigrationOrchestrator>();
        _fileHelper = fileHelper;
        _settings = settings;
        _migrationRepository = migrationRepository;
        _enhancedLogger = new EnhancedLogger(_logger);
    }

    /// <summary>
    /// Runs the smart migration, automatically routing files to the appropriate process.
    /// </summary>
    /// <param name="cobolSourceFolder">The folder containing COBOL source files.</param>
    /// <param name="outputFolder">The folder for output files.</param>
    /// <param name="progressCallback">Optional callback for progress reporting.</param>
    /// <param name="existingRunId">Optional run ID to resume.</param>
    /// <param name="businessLogicExtracts">Optional business logic extracted during reverse engineering to guide conversion.</param>
    /// <param name="cancellationToken">Cancellation token.</param>
    public async Task<MigrationStats> RunAsync(
        string cobolSourceFolder,
        string outputFolder,
        Action<string, int, int>? progressCallback = null,
        int? existingRunId = null,
        List<BusinessLogic>? businessLogicExtracts = null,
        DependencyMap? existingDependencyMap = null,
        string? runType = null,
        CancellationToken cancellationToken = default)
    {
        var stats = new MigrationStats();
        var targetName = _settings.ApplicationSettings.TargetLanguage == TargetLanguage.CSharp 
            ? "C# .NET" : JavaGeneration.TargetName(_settings.ConversionSettings);
        var startTime = DateTime.UtcNow;
        var runId = existingRunId ?? await _migrationRepository.StartRunAsync(cobolSourceFolder, outputFolder);
        stats.RunId = runId;
        using var attempt = AiLoopEvents.BeginRun(runId, existingRunId.HasValue ? "resume"
            : ConversionEligibility.IsPartial(_settings.ConversionSettings) ? "partial-tree" : "smart",
            targetName, outputFolder, cancellationToken);

        try
        {
            cancellationToken.ThrowIfCancellationRequested();
            _enhancedLogger.ShowSectionHeader(
                $"🧠 SMART MIGRATION ORCHESTRATOR",
                $"Intelligent file routing for COBOL to {targetName}");

            if (existingRunId.HasValue)
            {
                _enhancedLogger.ShowWarning($"Resuming migration for Run ID: {existingRunId}");
            }

            // Step 1: Scan and categorize files
            _enhancedLogger.ShowStep(1, 4, "File Analysis", "Scanning and categorizing COBOL files");
            progressCallback?.Invoke("Analyzing files for chunking requirements", 1, 4);

            var cobolFiles = await _fileHelper.ScanDirectoryForCobolFilesAsync(cobolSourceFolder);
            cancellationToken.ThrowIfCancellationRequested();
            PromptLoader.CodebaseProfile = PromptLoader.GenerateCodebaseProfile(cobolFiles);

            if (cobolFiles.Count == 0)
            {
                _enhancedLogger.ShowWarning($"No COBOL files found in folder: {cobolSourceFolder}");
                await _migrationRepository.CompleteRunAsync(runId, "NoFiles", "No COBOL programs discovered");
                AiLoopEvents.Finished(runId, "no_files", startTime);
                return stats;
            }

            stats.TotalFiles = cobolFiles.Count;

            if (ConversionEligibility.IsPartial(_settings.ConversionSettings))
            {
                var sourceRoot = Path.GetFullPath(cobolSourceFolder);
                await _migrationRepository.SaveCobolFilesAsync(runId, cobolFiles, cancellationToken);
                var converter = Agents.JavaConverterAgent.Create(_responsesClient, _chatClient,
                    _loggerFactory.CreateLogger<Agents.JavaConverterAgent>(),
                    _settings.AISettings.ResolveJavaConverterModelId(), settings: _settings, runId: runId);
                converter.SourceDirectory = sourceRoot;
                converter.RepositoryRoot = RepositoryRootLocator.ConfiguredOrCurrentDirectory();
                var repair = Agents.ParityRepairAgent.Create(_responsesClient, _chatClient,
                    _loggerFactory.CreateLogger<Agents.ParityRepairAgent>(),
                    _settings.AISettings.ResolveJavaConverterModelId(), _settings);
                await new PartialTreeMigrationProcess(converter, _settings, _logger).RunAsync(
                    cobolFiles, sourceRoot, outputFolder, repair.RepairAsync, cancellationToken);
                await _migrationRepository.CompleteRunAsync(runId,
                    Environment.ExitCode == 0 ? "Partial" : "Failed",
                    "Source-isolated routine subset, NOT a complete application; see partial-tree-plan.json.", cancellationToken);
                AiLoopEvents.Finished(runId, Environment.ExitCode == 0 ? "partial" : "failed", startTime);
                return stats;
            }

            // Step 2: Categorize files
            var (smallFiles, largeFiles) = CategorizeFiles(cobolFiles, stats);
            stats.SmallFiles = smallFiles.Count;
            stats.LargeFiles = largeFiles.Count;

            // Display categorization summary
            DisplayCategorizationSummary(stats);

            // Step 3: Process files based on category
            _enhancedLogger.ShowStep(2, 4, "Migration Routing", "Routing files to appropriate process");

            if (largeFiles.Count > 0)
            {
                // Process large files with ChunkedMigrationProcess
                Console.WriteLine($"📦 Routing {largeFiles.Count} large file(s) to ChunkedMigrationProcess");
                progressCallback?.Invoke($"Processing {largeFiles.Count} large files with smart chunking", 2, 4);

                await ProcessLargeFilesAsync(
                    largeFiles,
                    smallFiles,
                    cobolSourceFolder,
                    outputFolder,
                    stats,
                    progressCallback,
                    runId,
                    businessLogicExtracts,
                    existingDependencyMap,
                    cancellationToken,
                    runType);
            }
            else if (smallFiles.Count > 0)
            {
                // All files are small - use standard MigrationProcess
                Console.WriteLine($"⚡ All {smallFiles.Count} file(s) are small - using direct conversion");
                progressCallback?.Invoke($"Processing {smallFiles.Count} files directly", 2, 4);

                await ProcessSmallFilesOnlyAsync(
                    cobolSourceFolder,
                    outputFolder,
                    progressCallback,
                    runId,
                    businessLogicExtracts,
                    existingDependencyMap,
                    runType: runType,
                    cancellationToken: cancellationToken);

                stats.DirectFiles = smallFiles.Count;
            }

            // Step 4: Summary
            if (ConversionEligibility.IsDraft(_settings.ConversionSettings))
            {
                _enhancedLogger.ShowWarning("Partial draft — NOT VERIFIED. Only independently justified programs were eligible; see draft-conversion-plan.json for blocked inputs. Selected-input routing counts are not converted-program counts.");
            }
            else
            {
                var run = await _migrationRepository.GetRunAsync(runId, cancellationToken);
                stats.ValidationFailed = string.Equals(run?.Status, "Failed", StringComparison.OrdinalIgnoreCase);
                // The plan is set inside the awaited process, so its scope does not flow back here; read the file.
                if (ConversionEligibility.IsAssisted(_settings.ConversionSettings)
                    && AssistedConversionPlan.Load(outputFolder) is { } assisted)
                {
                    stats.Unchanged = assisted.Carried.Count;
                    stats.NothingChanged = assisted.NothingToConvert;
                }
                _enhancedLogger.ShowStep(4, 4, stats.ValidationFailed ? "Migration Finished" : "Migration Complete",
                    stats.ValidationFailed ? "Generated output failed validation" : "All files processed");
                foreach (var line in FinalSummaryLines(stats, outputFolder,
                             _settings.ApplicationSettings.TargetLanguage == TargetLanguage.CSharp))
                    Console.WriteLine(line);
            }

            return stats;
        }
        catch (Exception ex)
        {
            if (!AiLoopEvents.IsFinished)
            {
                AiLoopEvents.Finished(runId, ex is OperationCanceledException ? "cancelled" : "failed", startTime,
                    ex.GetType().Name, ex.GetType().Name);
                try
                {
                    await _migrationRepository.CompleteRunAsync(runId,
                        ex is OperationCanceledException ? "Cancelled" : "Failed", ex.GetType().Name);
                }
                catch (Exception persistenceError)
                {
                    _logger.LogWarning(persistenceError, "Failed to finalize migration run {RunId}", runId);
                }
            }
            throw;
        }
    }

    /// <summary>
    /// Categorizes files into small (direct processing) and large (chunked processing).
    /// </summary>
    private (List<CobolFile> small, List<CobolFile> large) CategorizeFiles(
        List<CobolFile> files, 
        MigrationStats stats)
    {
        var small = new List<CobolFile>();
        var large = new List<CobolFile>();
        var budget = ContextWindowBudget.For(_settings);

        foreach (var file in files)
        {
            var categorization = Categorize(file, _settings.ChunkingSettings, budget);
            stats.FileCategorization.Add(categorization);

            if (categorization.RequiresChunking)
            {
                large.Add(file);
                stats.TotalChunks += categorization.EstimatedChunks;
                if (categorization.ExceedsContextBudget)
                    _logger.LogInformation("{Reroute}", budget.DescribeReroute(
                        file.FileName, categorization.EstimatedPromptTokens, "source alone, before context is added"));
                else
                    _logger.LogInformation(
                        "🔷 LARGE FILE: {File} ({Lines:N0} lines, {Chars:N0} chars) → will be chunked into ~{Chunks} parts",
                        file.FileName, categorization.LineCount, categorization.CharCount, categorization.EstimatedChunks);
            }
            else
            {
                small.Add(file);
                _logger.LogInformation(
                    "🔹 Small file: {File} ({Lines:N0} lines, {Chars:N0} chars) → direct conversion",
                    file.FileName, categorization.LineCount, categorization.CharCount);
            }
        }

        return (small, large);
    }

    /// <summary>
    /// Routes one file: chunked when it exceeds the size thresholds, or when its source alone would not
    /// leave a whole-program prompt inside the converter model's context budget. The converters repeat
    /// the budget check on the fully assembled prompt and fall back to chunking there.
    /// </summary>
    internal static FileCategorizationInfo Categorize(
        CobolFile file, ChunkingSettings chunkingSettings, ContextWindowBudget? budget)
    {
        var charCount = file.Content.Length;
        var lineCount = file.Content.Split('\n').Length;
        var promptTokens = ContextWindowBudget.EstimateTokens(file.Content);
        var requiresChunking = chunkingSettings.RequiresChunking(charCount, lineCount);
        var budgetChunking = !requiresChunking && budget is not null && !budget.Fits(promptTokens)
            ? budget.ChunkingFor(chunkingSettings, lineCount, promptTokens, promptTokens)
            : null;
        var exceedsBudget = budgetChunking is not null;
        var maxLinesPerChunk = budgetChunking?.MaxLinesPerChunk ?? chunkingSettings.MaxLinesPerChunk;
        var chunked = requiresChunking || exceedsBudget;

        return new FileCategorizationInfo
        {
            FileName = file.FileName,
            LineCount = lineCount,
            CharCount = charCount,
            EstimatedPromptTokens = promptTokens,
            RequiresChunking = chunked,
            ExceedsContextBudget = exceedsBudget,
            EstimatedChunks = chunked ? Math.Max(1, (int)Math.Ceiling((double)lineCount / maxLinesPerChunk)) : 1,
            ProcessingMethod = chunked ? "Chunked" : "Direct"
        };
    }

    /// <summary>
    /// Whether <see cref="CategorizeFiles"/> would have sent <paramref name="file"/> to chunked conversion
    /// under <paramref name="settings"/>. A whole-program converter uses it to tell a misrouted program
    /// from one the router deliberately kept whole.
    /// </summary>
    internal static bool WouldChunk(CobolFile file, AppSettings? settings) =>
        Categorize(file, settings?.ChunkingSettings ?? new ChunkingSettings(), ContextWindowBudget.For(settings))
            .RequiresChunking;

    /// <summary>
    /// Processes large files using ChunkedMigrationProcess, which handles both large and small files.
    /// </summary>
    private async Task ProcessLargeFilesAsync(
        List<CobolFile> largeFiles,
        List<CobolFile> smallFiles,
        string cobolSourceFolder,
        string outputFolder,
        MigrationStats stats,
        Action<string, int, int>? progressCallback,
        int? existingRunId,
        List<BusinessLogic>? businessLogicExtracts,
        DependencyMap? existingDependencyMap,
        CancellationToken cancellationToken,
        string? runType = null)
    {
        _enhancedLogger.ShowSectionHeader(
            "📦 CHUNKED MIGRATION PROCESS",
            $"Processing {largeFiles.Count} large + {smallFiles.Count} small files with smart chunking");

        // ChunkedMigrationProcess handles both large and small files efficiently
        var chunkedProcess = new ChunkedMigrationProcess(
            _chatClient,
            _responsesClient,
            _loggerFactory.CreateLogger<ChunkedMigrationProcess>(),
            _fileHelper,
            _settings,
            _migrationRepository);

        chunkedProcess.InitializeAgents();

        if (businessLogicExtracts != null && businessLogicExtracts.Count > 0)
        {
            chunkedProcess.SetBusinessLogicContext(businessLogicExtracts);
        }

        if (existingDependencyMap != null)
        {
            chunkedProcess.SetDependencyMap(existingDependencyMap);
        }

        await chunkedProcess.RunAsync(
            cobolSourceFolder,
            outputFolder,
            (status, current, total, percent) =>
            {
                progressCallback?.Invoke(status, current + 1, 4);
            },
            existingRunId: existingRunId,
            cancellationToken: cancellationToken,
            runType: runType);

        stats.ChunkedFiles = largeFiles.Count;
        stats.DirectFiles = smallFiles.Count;
    }

    /// <summary>
    /// Processes only small files using the standard MigrationProcess.
    /// </summary>
    private async Task ProcessSmallFilesOnlyAsync(
        string cobolSourceFolder,
        string outputFolder,
        Action<string, int, int>? progressCallback,
        int? existingRunId = null,
        List<BusinessLogic>? businessLogicExtracts = null,
        DependencyMap? existingDependencyMap = null,
        string? runType = null,
        CancellationToken cancellationToken = default)
    {
        _enhancedLogger.ShowSectionHeader(
            "⚡ DIRECT MIGRATION PROCESS",
            "All files below chunking threshold - using optimized direct conversion");

        var migrationProcess = new MigrationProcess(
            _responsesClient,
            _chatClient,
            _loggerFactory.CreateLogger<MigrationProcess>(),
            _fileHelper,
            _settings,
            _migrationRepository);

        migrationProcess.InitializeAgents();

        if (businessLogicExtracts != null && businessLogicExtracts.Count > 0)
        {
            migrationProcess.SetBusinessLogicContext(businessLogicExtracts);
        }

        if (existingDependencyMap != null)
        {
            migrationProcess.SetDependencyMap(existingDependencyMap);
        }

        await migrationProcess.RunAsync(
            cobolSourceFolder,
            outputFolder,
            (status, current, total) =>
            {
                progressCallback?.Invoke(status, current + 1, 4);
            },
            existingRunId,
            runType,
            cancellationToken);
    }

    /// <summary>
    /// Displays the file categorization summary.
    /// </summary>
    private void DisplayCategorizationSummary(MigrationStats stats)
    {
        Console.WriteLine();
        Console.WriteLine("╔══════════════════════════════════════════════════════════════════════╗");
        Console.WriteLine("║                    📊 FILE CATEGORIZATION SUMMARY                    ║");
        Console.WriteLine("╠══════════════════════════════════════════════════════════════════════╣");
        Console.WriteLine($"║  Total Files:     {stats.TotalFiles,5}                                           ║");
        Console.WriteLine($"║  Small Files:     {stats.SmallFiles,5} (direct conversion)                       ║");
        Console.WriteLine($"║  Large Files:     {stats.LargeFiles,5} (smart chunking)                          ║");
        if (stats.TotalChunks > 0)
        {
            Console.WriteLine($"║  Est. Chunks:     {stats.TotalChunks,5} (for large files)                         ║");
        }
        Console.WriteLine("╠══════════════════════════════════════════════════════════════════════╣");
        
        var charThreshold = _settings.ChunkingSettings.AutoChunkCharThreshold;
        var lineThreshold = _settings.ChunkingSettings.AutoChunkLineThreshold;
        Console.WriteLine($"║  Chunking Thresholds:                                                ║");
        Console.WriteLine($"║    Characters: > {charThreshold:N0}                                           ║");
        Console.WriteLine($"║    Lines:      > {lineThreshold:N0}                                               ║");
        Console.WriteLine("╚══════════════════════════════════════════════════════════════════════╝");
        Console.WriteLine();

        // Per-file details
        if (stats.FileCategorization.Count > 0)
        {
            Console.WriteLine("  File Details:");
            foreach (var file in stats.FileCategorization)
            {
                var icon = file.RequiresChunking ? "📦" : "📄";
                var method = file.RequiresChunking 
                    ? $"→ {file.EstimatedChunks} chunks" 
                    : "→ direct";
                Console.WriteLine($"    {icon} {file.FileName,-25} {file.LineCount,6:N0} lines  {file.CharCount,8:N0} chars  {method}");
            }
            Console.WriteLine();
        }
    }

    /// <summary>
    /// The final summary banner. A run whose output failed validation (exit code 5, run marked Failed)
    /// says so and names the reports to read instead of announcing a completed migration.
    /// </summary>
    private static string BoxLine(string text) => $"║  {text,-68}║";

    internal static IReadOnlyList<string> FinalSummaryLines(MigrationStats stats, string outputFolder, bool csharp)
    {
        // An all-unchanged run converted nothing, so the file counts would mislead.
        if (stats.NothingChanged)
            return
            [
                "",
                "╔══════════════════════════════════════════════════════════════════════╗",
                "║                    ✅ NOTHING CHANGED                                 ║",
                "╠══════════════════════════════════════════════════════════════════════╣",
                BoxLine($"Unchanged, skipped: {stats.Unchanged.ToString(CultureInfo.InvariantCulture)} program(s); nothing sent to the AI."),
                BoxLine("Use --reconvert-all to convert them again."),
                "╚══════════════════════════════════════════════════════════════════════╝",
            ];
        var lines = new List<string>
        {
            "",
            "╔══════════════════════════════════════════════════════════════════════╗",
            stats.ValidationFailed
                ? "║            ⚠️  MIGRATION FINISHED — VALIDATION FAILED                  ║"
                : "║                    ✅ MIGRATION COMPLETE                              ║",
            "╠══════════════════════════════════════════════════════════════════════╣",
            $"║  Files Processed:  {stats.TotalFiles,5}                                          ║",
            $"║  Direct Convert:   {stats.DirectFiles,5}                                          ║",
            $"║  Chunked Convert:  {stats.ChunkedFiles,5}                                          ║",
        };
        if (stats.TotalChunks > 0)
            lines.Add($"║  Total Chunks:     {stats.TotalChunks,5}                                          ║");
        if (stats.Unchanged > 0)
            lines.Add(BoxLine($"Unchanged, skipped: {stats.Unchanged,3} (output carried from earlier runs)"));
        lines.Add("║                                                                      ║");
        if (stats.ValidationFailed)
        {
            lines.Add("║  The generated code was written but did not pass validation.         ║");
            lines.Add("║  The run is marked Failed (exit code 5).                             ║");
        }
        else
        {
            lines.Add("║  ⚠️  NO CODE WAS TRUNCATED - ALL FILES FULLY CONVERTED               ║");
        }
        lines.Add("╚══════════════════════════════════════════════════════════════════════╝");
        if (stats.ValidationFailed)
        {
            lines.Add("  See:");
            lines.Add($"    {Path.Combine(outputFolder, "migration-report.md")} (validation section)");
            if (csharp)
                lines.Add($"    {Path.Combine(outputFolder, CSharpCompileGate.StatusFile)}");
            else
            {
                lines.Add($"    {Path.Combine(outputFolder, "java-compile-status.json")}");
                lines.Add($"    {Path.Combine(outputFolder, "java-build.log")}");
            }
        }
        lines.Add("");
        return lines;
    }

    /// <summary>
    /// Gets the current migration statistics for dashboard display.
    /// Call this during or after migration to get stats for the portal.
    /// </summary>
    public static MigrationStats AnalyzeFilesForDashboard(
        List<CobolFile> files, 
        ChunkingSettings chunkingSettings,
        ContextWindowBudget? budget = null)
    {
        var stats = new MigrationStats { TotalFiles = files.Count };

        foreach (var file in files)
        {
            var categorization = Categorize(file, chunkingSettings, budget);
            if (categorization.RequiresChunking)
            {
                stats.LargeFiles++;
                stats.TotalChunks += categorization.EstimatedChunks;
            }
            else
            {
                stats.SmallFiles++;
            }

            stats.FileCategorization.Add(categorization);
        }

        return stats;
    }
}
