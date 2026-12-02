using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Agents.Interfaces;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Jcl.Generation;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Persistence;
using System.Text;

namespace CobolToQuarkusMigration.Processes;

/// <summary>
/// Main class for the COBOL to Java Quarkus migration process.
/// Uses dual-API architecture:
/// - ResponsesApiClient for code agents (gpt-5.1-codex-mini via Responses API)
/// - IChatClient for chat/report agents (gpt-5.1-chat via Chat Completions API)
/// </summary>
public class MigrationProcess
{
    private readonly ResponsesApiClient? _responsesClient;
    private readonly IChatClient _chatClient;
    private readonly ILogger<MigrationProcess> _logger;
    private readonly FileHelper _fileHelper;
    private readonly AppSettings _settings;
    private readonly EnhancedLogger _enhancedLogger;
    private readonly ChatLogger _chatLogger;
    private readonly IMigrationRepository _migrationRepository;
    private readonly MigrationExecutionOptions _execution;
    private int? _activeRunId;

    private ICobolAnalyzerAgent? _cobolAnalyzerAgent;
    private IJavaConverterAgent? _javaConverterAgent;
    private ICodeConverterAgent? _codeConverterAgent;
    private CompileGateResult? _compileGate;
    private CompileRepairAgent? _compileRepairAgent;
    private ParityRepairAgent? _parityRepairAgent;
    private GeneratedOutputValidationResult? _validation;
    private string? _sourceRoot;
    private CallTargetRegistry SourceCallTargets => CallTargetRegistryHolder.GetOrBuild(
        _execution.RepositoryRoot ?? RepositoryRootLocator.ConfiguredOrCurrentDirectory(), _sourceRoot!);
    private IDependencyMapperAgent? _dependencyMapperAgent;
    private List<BusinessLogic>? _businessLogicExtracts;
    private Lazy<ChunkedMigrationProcess>? _chunkedFallback;

    /// <summary>
    /// Initializes a new instance with dual-API support.
    /// </summary>
    /// <param name="responsesClient">The Responses API client for code agents (codex models).</param>
    /// <param name="chatClient">The Chat client for report/chat agents (chat models via Chat Completions API).</param>
    /// <param name="logger">The logger.</param>
    /// <param name="fileHelper">The file helper.</param>
    /// <param name="settings">The application settings.</param>
    /// <param name="migrationRepository">The migration repository.</param>
    public MigrationProcess(
        ResponsesApiClient? responsesClient,
        IChatClient chatClient,
        ILogger<MigrationProcess> logger,
        FileHelper fileHelper,
        AppSettings settings,
        IMigrationRepository migrationRepository,
        MigrationExecutionOptions? execution = null)
    {
        _responsesClient = responsesClient;
        _chatClient = chatClient;
        _logger = logger;
        _fileHelper = fileHelper;
        _settings = settings;
        _execution = execution ?? new();
        _enhancedLogger = new EnhancedLogger(logger);
        var providerName = chatClient is Agents.Infrastructure.CopilotChatClient
            ? "GitHub Copilot"
            : settings.AISettings.ServiceType?.Equals("OpenAI", StringComparison.OrdinalIgnoreCase) == true
                ? "OpenAI"
                : "Azure OpenAI";
        _chatLogger = new ChatLogger(LoggerFactory.Create(builder => builder.AddConsole()).CreateLogger<ChatLogger>(),
            logDirectory: _execution.LogDirectory, providerName: providerName);
        _migrationRepository = migrationRepository;
    }

    /// <summary>
    /// Initializes the agents using the appropriate API client for each.
    /// Code agents use ResponsesApiClient (codex via Responses API), others use IChatClient (chat).
    /// </summary>
    public void InitializeAgents()
    {
        _enhancedLogger.ShowSectionHeader("INITIALIZING AI AGENTS", "Setting up COBOL migration agents with dual-API support");

        var loggerFactory = LoggerFactory.Create(builder =>
        {
            builder.AddConsole();
        });

        // CobolAnalyzerAgent uses Responses API if available, otherwise IChatClient
        _enhancedLogger.ShowStep(1, 3, "CobolAnalyzerAgent", "Analyzing COBOL code structure and patterns", recordStage: false);
        _cobolAnalyzerAgent = CobolAnalyzerAgent.Create(
            _responsesClient, _chatClient,
            loggerFactory.CreateLogger<CobolAnalyzerAgent>(),
            _settings.AISettings.ResolveCobolAnalyzerModelId(),
            _enhancedLogger, _chatLogger, settings: _settings);

        // Initialize converter based on target language - uses Responses API (codex for code generation)
        var targetLang = _settings.ApplicationSettings.TargetLanguage;
        var targetName = targetLang == TargetLanguage.CSharp ? "C#" : JavaGeneration.TargetName(_settings.ConversionSettings);

        _enhancedLogger.ShowStep(2, 3, $"{targetName} converter", $"Converting COBOL to {targetName}", recordStage: false);
        if (targetLang == TargetLanguage.CSharp)
        {
            _codeConverterAgent = CSharpConverterAgent.Create(
                _responsesClient, _chatClient,
                loggerFactory.CreateLogger<CSharpConverterAgent>(),
                _settings.AISettings.ResolveJavaConverterModelId(),
                _enhancedLogger, _chatLogger, settings: _settings);
            _compileRepairAgent = CompileRepairAgent.Create(
                _responsesClient, _chatClient,
                loggerFactory.CreateLogger<CompileRepairAgent>(),
                _settings.AISettings.ResolveJavaConverterModelId(),
                _enhancedLogger, _chatLogger, _settings);
        }
        else
        {
            var javaAgent = JavaConverterAgent.Create(
                _responsesClient, _chatClient,
                loggerFactory.CreateLogger<JavaConverterAgent>(),
                _settings.AISettings.ResolveJavaConverterModelId(),
                _enhancedLogger, _chatLogger, settings: _settings);

            _javaConverterAgent = javaAgent;
            _codeConverterAgent = javaAgent;
        }

        _parityRepairAgent = ParityRepairAgent.Create(_responsesClient, _chatClient,
            loggerFactory.CreateLogger<ParityRepairAgent>(), _settings.AISettings.ResolveJavaConverterModelId(), _settings);

        // DependencyMapperAgent
        _enhancedLogger.ShowStep(3, 3, "DependencyMapperAgent", "Mapping COBOL dependencies and generating diagrams", recordStage: false);
        _dependencyMapperAgent = DependencyMapperAgent.Create(
            _responsesClient, _chatClient,
            loggerFactory.CreateLogger<DependencyMapperAgent>(),
            _settings.AISettings.ResolveDependencyMapperModelId(),
            _enhancedLogger, _chatLogger, settings: _settings);

        _enhancedLogger.ShowSuccess("All agents initialized (provider: " + (_responsesClient != null ? "Responses API" : "IChatClient") + ")");
    }

    /// <summary>
    /// Sets the business logic context extracted during reverse engineering so that
    /// the converter agents can inject it into their conversion prompts.
    /// Must be called after <see cref="InitializeAgents"/>.
    /// </summary>
    /// <param name="businessLogicExtracts">Per-file business logic from reverse engineering.</param>
    public void SetBusinessLogicContext(List<BusinessLogic> businessLogicExtracts)
    {
        _businessLogicExtracts = businessLogicExtracts;
        _codeConverterAgent?.SetBusinessLogicContext(businessLogicExtracts);
    }

    /// <summary>
    /// Lets the converter hand a program whose assembled prompt exceeds the model's context budget
    /// to chunked conversion. The chunked process is only created when a program needs it.
    /// </summary>
    private void EnableChunkedFallback(int runId, string sourceRoot, string repositoryRoot, CancellationToken cancellationToken)
    {
        if (_codeConverterAgent is not IChunkedFallbackConverter converter)
            return;

        _chunkedFallback = new Lazy<ChunkedMigrationProcess>(() =>
        {
            var chunked = new ChunkedMigrationProcess(
                _chatClient, _responsesClient,
                LoggerFactory.Create(builder => builder.AddConsole()).CreateLogger<ChunkedMigrationProcess>(),
                _fileHelper, _settings, _migrationRepository, _execution, _chatLogger);
            chunked.InitializeAgents();
            if (_businessLogicExtracts is not null)
                chunked.SetBusinessLogicContext(_businessLogicExtracts);
            return chunked;
        });
        var chunkedFallback = _chunkedFallback;
        converter.ChunkedConversionFallback = (file, chunkSizes) => chunkedFallback.Value
            .ConvertOversizedProgramAsync(runId, file, chunkSizes, sourceRoot, repositoryRoot, cancellationToken);
    }

    public void SetDependencyMap(DependencyMap dependencyMap)
    {
        _existingDependencyMap = dependencyMap;
    }

    private DependencyMap? _existingDependencyMap;

    /// <summary>
    /// Runs the migration process.
    /// </summary>
    /// <param name="cobolSourceFolder">The folder containing COBOL source files.</param>
    /// <param name="javaOutputFolder">The folder for Java output files.</param>
    /// <param name="progressCallback">Optional callback for progress reporting.</param>
    /// <param name="existingRunId">Optional existing run ID to resume.</param>
    /// <returns>A task representing the asynchronous operation.</returns>
    public async Task RunAsync(
        string cobolSourceFolder,
        string javaOutputFolder,
        Action<string, int, int>? progressCallback = null,
        int? existingRunId = null,
        string? runType = null,
        CancellationToken cancellationToken = default)
    {
        var migrationTargetLang = _settings.ApplicationSettings.TargetLanguage;
        _validation = null;
        _compileGate = null;
        var targetName = migrationTargetLang == TargetLanguage.CSharp ? "C# .NET" : JavaGeneration.TargetName(_settings.ConversionSettings);
        _enhancedLogger.ShowSectionHeader($"COBOL TO {targetName} MIGRATION", "AI-Powered Legacy Code Modernization");

        _logger.LogInformation("COBOL source folder: {CobolSourceFolder}", cobolSourceFolder);
        _logger.LogInformation("{TargetLanguage} output folder: {OutputFolder}", targetName, javaOutputFolder);

        var totalSteps = 6;
        var startTime = DateTime.UtcNow;

        int runId;
        if (existingRunId.HasValue)
        {
            runId = existingRunId.Value;
            _logger.LogInformation("Resuming existing run ID: {RunId}", runId);
            _enhancedLogger.ShowWarning($"Resuming migration for Run ID: {runId}");
        }
        else
        {
            runId = await _migrationRepository.StartRunAsync(cobolSourceFolder, javaOutputFolder);
        }
        _activeRunId = runId;

        // Ambient run id so every agent's LLM call is attributed to this run,
        // not just the converters that are handed the id explicitly.
        using var attempt = AiLoopEvents.BeginRun(runId, existingRunId.HasValue ? "resume" : "standard",
            targetName, javaOutputFolder, cancellationToken, reuseExistingAttempt: true);

        try
        {
            cancellationToken.ThrowIfCancellationRequested();
            var sourceRoot = Path.GetFullPath(cobolSourceFolder);
            _sourceRoot = sourceRoot;
            if (_cobolAnalyzerAgent == null || _codeConverterAgent == null || _dependencyMapperAgent == null)
                throw new InvalidOperationException("Agents not initialized. Call InitializeAgents() first.");
            // Show initial dashboard
            _enhancedLogger.ShowDashboardSummary(
                runId,
                targetName,
                "RUNNING",
                "Initializing",
                0);

            // Pass run ID to agent for Spec Lookup (works for both C# and Java converters)
            _codeConverterAgent?.SetRunId(runId);
            var repositoryRoot = _execution.RepositoryRoot
                ?? RepositoryRootLocator.ConfiguredOrCurrentDirectory();
            foreach (var agent in new AgentBase?[]
                     {
                         _codeConverterAgent as AgentBase, _cobolAnalyzerAgent as AgentBase,
                         _dependencyMapperAgent as AgentBase, _compileRepairAgent, _parityRepairAgent
                     })
            {
                if (agent is null) continue;
                agent.SourceDirectory = sourceRoot;
                agent.RepositoryRoot = repositoryRoot;
            }
            EnableChunkedFallback(runId, sourceRoot, repositoryRoot, cancellationToken);

            // Also call directly on _javaConverterAgent if it's separate (though _codeConverterAgent covers it in current logic)
            // Kept for safety if instantiation logic changes
            if (_javaConverterAgent != null && _javaConverterAgent != _codeConverterAgent)
            {
                _javaConverterAgent.SetRunId(runId);
            }

            // Step 1: Scan the COBOL source folder for COBOL files
            _enhancedLogger.ShowStep(1, totalSteps, "File Discovery", "Scanning for COBOL programs and copybooks");
            _enhancedLogger.ShowDashboardSummary(runId, targetName, "RUNNING", "File Discovery", 5);
            _enhancedLogger.LogBehindTheScenes("MIGRATION", "STEP_1_START",
                $"Starting file discovery in {cobolSourceFolder}");
            progressCallback?.Invoke("Scanning for COBOL files", 1, totalSteps);

            var cobolFiles = await _fileHelper.ScanDirectoryForCobolFilesAsync(cobolSourceFolder);
            cancellationToken.ThrowIfCancellationRequested();
            PromptLoader.CodebaseProfile = PromptLoader.GenerateCodebaseProfile(cobolFiles);
            await _migrationRepository.SaveCobolFilesAsync(runId, cobolFiles);

            if (cobolFiles.Count == 0)
            {
                _enhancedLogger.LogBehindTheScenes("WARNING", "NO_FILES_FOUND",
                    $"No COBOL files discovered in {cobolSourceFolder}");
                _enhancedLogger.ShowWarning($"No COBOL files found in folder: {cobolSourceFolder}");
                await _migrationRepository.CompleteRunAsync(runId, "NoFiles", "No COBOL programs discovered");
                AiLoopEvents.Finished(runId, "no_files", startTime);
                return;
            }

            _enhancedLogger.LogBehindTheScenes("MIGRATION", "FILES_DISCOVERED",
                $"Discovered {cobolFiles.Count} COBOL files ({cobolFiles.Count(f => f.FileName.EndsWith(".cbl"))} programs, {cobolFiles.Count(f => SourceTypeRegistry.IsCopybook(f.FileName))} copybooks)");
            _enhancedLogger.ShowSuccess($"Found {cobolFiles.Count} COBOL files");

            // Step 2: Dependency analysis (reused from RE when available)
            _enhancedLogger.ShowStep(2, totalSteps, "Dependency Analysis", "Mapping COBOL relationships and dependencies");
            _enhancedLogger.ShowDashboardSummary(runId, targetName, "RUNNING", "Dependency Analysis", 20);
            progressCallback?.Invoke("Analyzing dependencies", 2, totalSteps);

            cobolFiles = ConversionEligibility.Select(cobolFiles, sourceRoot,
                ConversionEligibility.FactsDirectory(repositoryRoot), javaOutputFolder,
                _settings.ConversionSettings, _existingDependencyMap, AssistedIncremental.Target(
                    _settings.ApplicationSettings.TargetLanguage == TargetLanguage.CSharp, JavaGeneration.Framework(_settings.ConversionSettings)));
            if (AssistedRunOutcome.Active(_settings.ConversionSettings) is { } assistedPlan)
            {
                foreach (var line in AssistedRunOutcome.TerminalSummary(assistedPlan))
                    _enhancedLogger.ShowWarning(line);
                if (assistedPlan.NothingToConvert)
                {
                    var unchanged = AssistedRunOutcome.FinishUnchanged(assistedPlan, javaOutputFolder);
                    _enhancedLogger.ShowSuccess(unchanged);
                    _enhancedLogger.ShowDashboardSummary(runId, targetName, "UNCHANGED", "Finished", 100);
                    var unchangedStatus = AssistedRunOutcome.TerminalStatus(assistedPlan);
                    await _migrationRepository.CompleteRunAsync(runId, unchangedStatus, unchanged);
                    AiLoopEvents.Finished(runId, unchangedStatus.ToLowerInvariant(), startTime, outcome: "unchanged");
                    return;
                }
            }
            if (ConversionEligibility.IsSubset(_settings.ConversionSettings))
            {
                _existingDependencyMap = null;
                PromptLoader.CodebaseProfile = PromptLoader.GenerateCodebaseProfile(cobolFiles);
            }

            DependencyMap dependencyMap;
            if (_existingDependencyMap != null)
            {
                dependencyMap = _existingDependencyMap;
                dependencyMap.MermaidDiagram = await _dependencyMapperAgent.GenerateMermaidDiagramAsync(
                    dependencyMap, enableAiGeneration: false);
                _enhancedLogger.ShowSuccess($"Reusing dependency map from reverse engineering ({dependencyMap.Dependencies.Count} relationships)");
            }
            else
            {
                _enhancedLogger.LogBehindTheScenes("MIGRATION", "STEP_2_START",
                    "Mapping dependencies from hash-verified REKT disk exports with separate advisory AI commentary");
                dependencyMap = await _dependencyMapperAgent.AnalyzeDependenciesAsync(cobolFiles, new List<CobolAnalysis>());
                _enhancedLogger.ShowSuccess($"Dependency analysis complete - {dependencyMap.Dependencies.Count} relationships found");
            }

            _enhancedLogger.LogBehindTheScenes("FILE_OUTPUT", "DEPENDENCY_EXPORT",
                $"Saving dependency map to {javaOutputFolder}");
            await _fileHelper.SaveDependencyOutputsAsync(dependencyMap, javaOutputFolder);
            await _migrationRepository.SaveDependencyMapAsync(runId, dependencyMap);

            _enhancedLogger.LogBehindTheScenes("MIGRATION", "DEPENDENCIES_ANALYZED",
                $"Found {dependencyMap.Dependencies.Count} dependencies, {dependencyMap.CopybookUsage.Count} copybook relationships");

            // Step 3: Analyze the COBOL files
            _enhancedLogger.ShowStep(3, totalSteps, "COBOL Analysis", "AI-powered code structure analysis");
            _enhancedLogger.ShowDashboardSummary(runId, targetName, "RUNNING", "COBOL Analysis", 40);
            _enhancedLogger.LogBehindTheScenes("MIGRATION", "STEP_3_START",
                $"Starting COBOL analysis for {cobolFiles.Count} files using AI model");
            progressCallback?.Invoke("Analyzing COBOL files", 3, totalSteps);

            var cobolAnalyses = await _cobolAnalyzerAgent.AnalyzeCobolFilesAsync(
                cobolFiles,
                (current, total) =>
                {
                    _enhancedLogger.ShowProgressBar(current, total, "Analyzing COBOL files");
                    _enhancedLogger.LogBehindTheScenes("PROGRESS", "COBOL_ANALYSIS",
                        $"Analyzing file {current}/{total}");
                    progressCallback?.Invoke($"Analyzing COBOL files ({current}/{total})", 3, totalSteps);
                });
            await _migrationRepository.SaveAnalysesAsync(runId, cobolAnalyses);

            _enhancedLogger.LogBehindTheScenes("MIGRATION", "COBOL_ANALYSIS_COMPLETE",
                $"Completed analysis of {cobolAnalyses.Count} COBOL files");
            _enhancedLogger.ShowSuccess($"COBOL analysis complete - {cobolAnalyses.Count} files analyzed");

            // Step 4: Convert the COBOL files to target language
            var targetLang = _settings.ApplicationSettings.TargetLanguage;
            var langName = targetLang == TargetLanguage.CSharp ? "C#" : "Java";
            var frameworkName = targetLang == TargetLanguage.CSharp ? ".NET"
                : JavaGeneration.Framework(_settings.ConversionSettings) == "Spring" ? "Spring Boot" : "Quarkus";

            _enhancedLogger.ShowStep(4, totalSteps, $"{langName} Conversion", $"Converting to {langName} {frameworkName} microservices");
            _enhancedLogger.ShowDashboardSummary(runId, targetName, "RUNNING", $"{langName} Conversion", 60);
            _enhancedLogger.LogBehindTheScenes("MIGRATION", "STEP_4_START",
                $"Starting AI-powered COBOL to {langName} conversion");
            progressCallback?.Invoke($"Converting to {langName}", 4, totalSteps);

            var codeFiles = await _codeConverterAgent!.ConvertAsync(
                cobolFiles,
                cobolAnalyses,
                (current, total) =>
                {
                    _enhancedLogger.ShowProgressBar(current, total, $"Converting to {langName}");
                    _enhancedLogger.LogBehindTheScenes("PROGRESS", "CODE_CONVERSION",
                        $"Converting file {current}/{total} to {langName} {frameworkName}");
                    progressCallback?.Invoke($"Converting to {langName} ({current}/{total})", 4, totalSteps);
                });

            // Keep original CodeFile type for C# files to preserve extensions
            // Only wrap in JavaFile when target is Java
            var javaFiles = codeFiles.Select(cf =>
            {
                // CRITICAL: Check target language FIRST, before type checking
                // This prevents C# files from being wrapped in JavaFile objects
                if (targetLang == TargetLanguage.CSharp)
                {
                    // For C# target, always return as CodeFile (even if it's a JavaFile)
                    if (cf is JavaFile jf)
                    {
                        // Unwrap JavaFile to CodeFile for C# targets
                        return new CodeFile
                        {
                            FileName = jf.FileName.Replace(".java", ".cs"),
                            Content = jf.Content,
                            ClassName = jf.ClassName,
                            NamespaceName = jf.PackageName,
                            OriginalCobolFileName = jf.OriginalCobolFileName,
                            OriginalSourcePath = jf.OriginalSourcePath
                        };
                    }
                    return cf; // Already a CodeFile, keep it
                }

                // For Java target, wrap in JavaFile if needed
                if (cf is JavaFile javaFile) return javaFile;
                return new JavaFile
                {
                    FileName = cf.FileName,
                    Content = cf.Content,
                    ClassName = cf.ClassName,
                    PackageName = cf.NamespaceName,
                    OriginalCobolFileName = cf.OriginalCobolFileName,
                    OriginalSourcePath = cf.OriginalSourcePath
                };
            }).ToList();

            _enhancedLogger.LogBehindTheScenes("MIGRATION", "CODE_CONVERSION_COMPLETE",
                $"Generated {codeFiles.Count} {langName} files from COBOL sources");
            _enhancedLogger.ShowSuccess($"{langName} conversion complete - {codeFiles.Count} {langName} files generated");

            // Step 5: Save the generated files
            var saveLangName = targetLang == TargetLanguage.CSharp ? "C#" : "Java";
            var fileExtension = targetLang == TargetLanguage.CSharp ? ".cs" : ".java";
            _enhancedLogger.ShowStep(5, totalSteps, "File Generation", $"Writing {saveLangName} output files");
            _enhancedLogger.ShowDashboardSummary(runId, targetName, "RUNNING", "File Generation", 80);
            _enhancedLogger.LogBehindTheScenes("MIGRATION", "STEP_5_START",
                $"Writing {javaFiles.Count} {saveLangName} files to {javaOutputFolder}");
            progressCallback?.Invoke($"Saving {saveLangName} files", 5, totalSteps);

            for (int i = 0; i < javaFiles.Count; i++)
            {
                var javaFile = javaFiles[i];

                // Save with correct extension based on actual file type
                string savedPath = string.Empty;
                if (javaFile is JavaFile jf && targetLang == TargetLanguage.Java)
                {
                    // Java files use JavaFile-specific save method
                    savedPath = await _fileHelper.SaveJavaFileAsync(jf, javaOutputFolder);
                }
                else if (javaFile is CodeFile codeFile)
                {
                    // C# or other CodeFiles use generic save with explicit extension
                    savedPath = await _fileHelper.SaveCodeFileAsync(codeFile, javaOutputFolder, fileExtension);
                }
                else
                {
                    // javaFile is null — skip safely
                    _logger.LogWarning("Skipping file save because entry at index {Index} is null.", i);
                }

                // Needed by the post-run quality check, which re-opens each file.
                if (javaFile is CodeFile asCode) asCode.FilePath = savedPath;

                _enhancedLogger.ShowProgressBar(i + 1, javaFiles.Count, $"Saving {saveLangName} files");
                var logFileType = javaFile?.GetType().Name ?? "<null>";
                var logFileName = javaFile?.FileName ?? "<null>";
                var logContentLen = javaFile?.Content?.Length ?? 0;
                _enhancedLogger.LogBehindTheScenes("FILE_OUTPUT", "CODE_FILE_SAVED",
                    $"Saved {logFileName} ({logContentLen} chars)");
                progressCallback?.Invoke($"Saving {saveLangName} files ({i + 1}/{javaFiles.Count})", 5, totalSteps);
            }            // Step 6: Generate migration report

            // A run folder of loose .cs files is not something a compiler can be pointed at. The
            // converter emits a fixed using block that does not cover the framework types it goes
            // on to use, which on a measured run accounted for 1028 of 1140 compiler errors. The
            // usings and package references are read out of the generated code and written beside
            // it, so the folder can be built without one being written by hand.
            if (!ConversionEligibility.IsSubset(_settings.ConversionSettings))
                JclJobGeneration.Run(_settings.JclJobs, cobolSourceFolder, javaOutputFolder, targetLang, _logger);

            if (targetLang == TargetLanguage.CSharp)
            {
                try
                {
                    var scaffold = GeneratedProjectScaffold.Write(
                        javaOutputFolder, ConversionNamespacePolicy.Root("C#"),
                        callTargets: SourceCallTargets,
                        sharedNamespace: ConversionNamespacePolicy.ForSharedTypes("C#"));

                    if (scaffold.WroteAnything)
                    {
                        _logger.LogInformation(
                            "Wrote build scaffolding for the generated output: {Usings} global using(s), {Packages} package reference(s), {Normalized} file(s) rewritten to block-scoped namespaces",
                            scaffold.Usings.Count, scaffold.Packages.Count, scaffold.Normalized.Count);
                    }
                }
                catch (IOException ex)
                {
                    // Scaffolding is additive. A run that produced code is still a successful run
                    // even if the project file could not be written beside it.
                    _logger.LogWarning("Could not write build scaffolding: {Message}", ex.Message);
                }
            }
            else
            {
                WriteJavaCallTargetContracts(javaOutputFolder);
                RefreshFromDisk(javaFiles);
            }

            if (targetLang == TargetLanguage.CSharp && _settings.CompileGate.Enabled)
            {
                progressCallback?.Invoke("Compiling generated code", 5, totalSteps);
                var beforeCarriedHashes = AssistedIncremental.SnapshotCarriedHashes(
                    javaOutputFolder, AssistedConversionScope.Plan);
                var (compileFiles, compileSources) = AssistedIncremental.WithCarriedCompileInputs(
                    javaOutputFolder, sourceRoot, javaFiles, cobolFiles);
                _compileGate = await CSharpCompileGate.RunAsync(
                    javaOutputFolder,
                    ConversionNamespacePolicy.Root("C#"),
                    ConversionNamespacePolicy.ForSharedTypes("C#"),
                    _compileRepairAgent,
                    _settings.CompileGate,
                    _logger,
                    callTargets: SourceCallTargets,
                    cancellationToken: cancellationToken,
                    generatedFiles: compileFiles,
                    sourceFiles: compileSources,
                    sourceDirectory: cobolSourceFolder);
                AssistedConversionScope.RecordMutatedCarriedFiles(
                    AssistedIncremental.FindMutatedCarriedFiles(javaOutputFolder, AssistedConversionScope.Plan, beforeCarriedHashes));
                RefreshFromDisk(javaFiles);
            }

            _enhancedLogger.ShowStep(6, totalSteps, "Report Generation", "Creating migration summary and metrics");
            _enhancedLogger.ShowDashboardSummary(runId, targetName, "RUNNING", "Report Generation", 95);
            _enhancedLogger.LogBehindTheScenes("MIGRATION", "STEP_6_START",
                "Generating comprehensive migration report and documentation");
            progressCallback?.Invoke("Generating reports", 6, totalSteps);

            await GenerateMigrationReportAsync(cobolFiles, javaFiles, dependencyMap, javaOutputFolder, startTime, cancellationToken);

            // Export conversation logs
            var logPath = Path.Combine(javaOutputFolder, "migration-conversation-log.md");
            _enhancedLogger.LogBehindTheScenes("FILE_OUTPUT", "LOG_EXPORT",
                $"Exporting conversation logs to {logPath}");
            await _enhancedLogger.ExportConversationLogAsync(logPath);

            // Show comprehensive API statistics and analytics
            _enhancedLogger.ShowSectionHeader("MIGRATION ANALYTICS", "API Call Statistics and Performance Analysis");
            _enhancedLogger.LogBehindTheScenes("MIGRATION", "ANALYTICS_DISPLAY",
                "Displaying comprehensive API call statistics and performance metrics");
            _enhancedLogger.ShowApiStatistics();
            _enhancedLogger.ShowCostAnalysis();
            _enhancedLogger.ShowRecentApiCalls(5);

            _enhancedLogger.ShowConversationSummary();

            // Export chat logs for AI conversations
            try
            {
                _enhancedLogger.ShowStep(99, 100, "Exporting Chat Logs", "Generating readable AI conversation logs");
                await _chatLogger.SaveChatLogAsync();
                await _chatLogger.SaveChatLogJsonAsync();

                _logger.LogInformation("Chat logs exported to Logs/ directory");

                // Show chat statistics
                var stats = _chatLogger.GetStatistics();
                _enhancedLogger.ShowSuccess($"Chat Logging Complete: {stats.TotalMessages} messages, {stats.TotalTokens} tokens, {stats.AgentBreakdown.Count} agents");
            }
            catch (Exception ex)
            {
                _logger.LogWarning(ex, "Failed to export chat logs, but migration completed successfully");
            }

            if (_validation is { Accepted: false })
            {
                const string failure = "Generated output failed validation; see the migration report.";
                _enhancedLogger.ShowWarning(failure);
                _enhancedLogger.ShowDashboardSummary(runId, targetName, "FAILED", "Validation failed", 100);
                await _migrationRepository.CompleteRunAsync(runId, "Failed", failure);
                AiLoopEvents.Finished(runId, "failed", startTime, failure, "ValidationFailed");
                progressCallback?.Invoke(failure, totalSteps, totalSteps);
                return;
            }
            var assisted = AssistedRunOutcome.Active(_settings.ConversionSettings);
            if (assisted is not null)
            {
                AssistedRunOutcome.Record(assisted, javaOutputFolder);
                foreach (var line in AssistedRunOutcome.TerminalSummary(assisted))
                    _enhancedLogger.ShowWarning(line);
            }
            _enhancedLogger.ShowSuccess(ConversionEligibility.IsDraft(_settings.ConversionSettings)
                ? "Partial draft generated — NOT VERIFIED; see draft-conversion-plan.json."
                : assisted is not null ? AssistedRunOutcome.Message(assisted) : "Migration process completed successfully!");
            _enhancedLogger.ShowDashboardSummary(runId, targetName,
                ConversionEligibility.IsDraft(_settings.ConversionSettings) ? "PARTIAL — NOT VERIFIED"
                : assisted is not null ? AssistedRunOutcome.DashboardStatus(assisted) : "COMPLETED", "Finished", 100);

            var totalTime = DateTime.UtcNow - startTime;
            _enhancedLogger.LogBehindTheScenes("MIGRATION", "COMPLETION",
                $"Total migration completed in {totalTime.TotalSeconds:F1} seconds");
            _logger.LogInformation("Total migration time: {TotalTime}", totalTime);
            var terminalStatus = ConversionEligibility.IsDraft(_settings.ConversionSettings) ? "Partial"
                : assisted is not null ? AssistedRunOutcome.TerminalStatus(assisted) : "Completed";
            var terminalMessage = assisted is { Verified: false } ? AssistedRunOutcome.Message(assisted)
                : terminalStatus == "Partial" ? "Draft subset; not verified. See draft-conversion-plan.json." : runType;
            await _migrationRepository.CompleteRunAsync(runId, terminalStatus, terminalMessage);
            AiLoopEvents.Finished(runId, terminalStatus.ToLowerInvariant(), startTime);

            progressCallback?.Invoke(assisted is { Verified: false } ? "Converted with assumptions — not verified"
                : terminalStatus == "Partial" ? "Partial draft — not verified" : "Migration completed successfully", totalSteps, totalSteps);
        }
        catch (Exception ex)
        {
            if (AiLoopEvents.IsFinished) throw;
            AiLoopEvents.Finished(runId, ex is OperationCanceledException ? "cancelled" : "failed", startTime,
                ex.GetType().Name, ex.GetType().Name);
            _enhancedLogger.ShowError($"Error in migration process: {ex.Message}", ex);
            if (_activeRunId.HasValue)
            {
                try
                {
                    await _migrationRepository.CompleteRunAsync(_activeRunId.Value,
                        ex is OperationCanceledException ? "Cancelled" : "Failed", ex.GetType().Name);
                }
                catch (Exception repoEx)
                {
                    _logger.LogWarning(repoEx, "Failed to mark migration run {RunId} as failed", _activeRunId.Value);
                }
            }
            progressCallback?.Invoke($"Error: {ex.Message}", 0, 0);
            throw;
        }
        finally
        {
            AssistedConversionScope.Clear();
        }
    }

    /// <summary>
    /// Generates a comprehensive migration report.
    /// </summary>
    /// <param name="cobolFiles">The original COBOL files.</param>
    /// <param name="generatedFiles">The generated code files (Java or C#).</param>
    /// <param name="dependencyMap">The dependency analysis results.</param>
    /// <param name="outputFolder">The output folder for the report.</param>
    /// <param name="startTime">The migration start time.</param>
    private async Task GenerateMigrationReportAsync(
        List<CobolFile> cobolFiles,
        List<CodeFile> generatedFiles,
        DependencyMap dependencyMap,
        string outputFolder,
        DateTime startTime,
        CancellationToken cancellationToken = default)
    {
        _validation = await GeneratedOutputValidator.RunAsync(generatedFiles, cobolFiles,
            _sourceRoot!, outputFolder, _settings.ApplicationSettings.TargetLanguage, _settings.CompileGate, _logger,
            _parityRepairAgent is null ? null : _parityRepairAgent.RepairAsync, _execution, cancellationToken,
            _settings.ConversionSettings);
        AiLoopEvents.SubStageStarted("Writing report");
        var totalTime = DateTime.UtcNow - startTime;
        var reportPath = Path.Combine(outputFolder, "migration-report.md");

        var report = new StringBuilder();
        var targetLang = _settings.ApplicationSettings.TargetLanguage;
        var langName = targetLang == TargetLanguage.CSharp ? "C#" : "Java";
        var framework = targetLang == TargetLanguage.CSharp ? ".NET" : JavaGeneration.Framework(_settings.ConversionSettings);

        report.AppendLine($"# COBOL to {langName} {framework} Migration Report");
        report.AppendLine($"Generated: {DateTime.UtcNow:yyyy-MM-dd HH:mm:ss} UTC");
        report.AppendLine($"Total Migration Time: {totalTime}");
        report.AppendLine();

        // Overview section
        report.AppendLine("## 📊 Migration Overview");
        if (ConversionEligibility.IsDraft(_settings.ConversionSettings))
            report.AppendLine("\n> PARTIAL DRAFT — NOT VERIFIED. Results cover only eligible whole programs. Blocked areas have no generated implementation. See draft-conversion-plan.json; routine impact is not measured. JCL entry points are not generated.\n");
        else if (AssistedRunOutcome.Active(_settings.ConversionSettings) is { Verified: false } assistedPlan)
            report.AppendLine($"\n> CONVERTED WITH ASSUMPTIONS — NOT VERIFIED. {AssistedRunOutcome.Message(assistedPlan)} Search the code for `// ASSUMPTION:`.\n");
        report.AppendLine($"- **Source Files**: {cobolFiles.Count} COBOL files");
        report.AppendLine($"- **Generated Files**: {generatedFiles.Count} {langName} files");
        report.AppendLine($"- **Dependencies Found**: {dependencyMap.Dependencies.Count}");
        report.AppendLine($"- **Copybooks Analyzed**: {dependencyMap.Metrics.TotalCopybooks}");
        report.AppendLine($"- **Average Dependencies per Program**: {dependencyMap.Metrics.AverageDependenciesPerProgram:F1}");
        report.AppendLine();

        if (AssistedRunOutcome.Active(_settings.ConversionSettings) is { } assistedReport)
            AssistedRunOutcome.AppendReport(assistedReport, report);

        // Report unusable files without discarding successful conversions.
        var brokenFiles = new List<(string cobol, string javaPath, string reason)>();
        foreach (var gf in generatedFiles)
        {
            try
            {
                var filePath = gf.FilePath;
                if (string.IsNullOrWhiteSpace(filePath) || !File.Exists(filePath)) continue;
                var size = new FileInfo(filePath).Length;
                if (size == 0)
                {
                    brokenFiles.Add((gf.OriginalCobolFileName ?? "?", filePath, "0-byte file — model returned no output"));
                    continue;
                }

                var text = File.ReadAllText(filePath);
                if (text.Contains("CONVERSION DID NOT PRODUCE USABLE", StringComparison.Ordinal))
                    brokenFiles.Add((gf.OriginalCobolFileName ?? "?", filePath, "Stub placeholder — see file header for diagnosis"));
                else if (size < 200 && !text.Contains("class ", StringComparison.Ordinal))
                    brokenFiles.Add((gf.OriginalCobolFileName ?? "?", filePath, $"No 'class' keyword — non-{langName} output"));
            }
            catch (Exception ex)
            {
                _logger.LogDebug(ex, "Quality check could not inspect {File}", gf.FileName);
            }
        }

        if (brokenFiles.Count > 0)
        {
            report.AppendLine("## ⚠ Quality Warning — Unusable Conversions");
            report.AppendLine();
            report.AppendLine($"**{brokenFiles.Count} of {generatedFiles.Count} generated file(s) are stubs or empty.** These conversions did not produce usable {langName} code. The files are kept so the failures stay visible, but **do not assume they compile**.");
            report.AppendLine();
            report.AppendLine("| COBOL Source | Generated File | Problem |");
            report.AppendLine("|--------------|----------------|---------|");
            foreach (var (cobol, path, reason) in brokenFiles.Take(20))
            {
                report.AppendLine($"| {cobol} | {Path.GetFileName(path)} | {reason} |");
            }
            report.AppendLine();
            report.AppendLine("**Likely causes and fixes:**");
            report.AppendLine("- **Deps-only source program** — REKT could not fully parse the COBOL (missing copybooks or dialect issues). Resolve the entries in `output/rekt/missing-copybooks.txt`, re-run `./doctor.sh rekt-full`, then re-convert.");
            report.AppendLine("- **Model hit its output-token budget** — re-run with chunking enabled or switch to a provider with a higher per-call budget.");
            report.AppendLine("- **Provider rate-limit or timeout** — wait and re-run.");
            report.AppendLine();
            report.AppendLine("Open each stub file — its header comment explains the specific failure mode.");
            report.AppendLine();
        }

        var langLabel = targetLang == TargetLanguage.CSharp ? "C#" : "Java";
        report.Append(_validation.Markdown);
        if (_compileGate is not null)
        {
            report.AppendLine("\n### Initial C# compiler-repair history\n");
            report.Append(_compileGate.ToMarkdown(_settings.CompileGate.MaxErrorsInReport));
        }

        // File mapping section
        report.AppendLine("## 🗂️ File Mapping");
        report.AppendLine($"| COBOL File | {langName} File | Type |");
        report.AppendLine("|------------|-----------|------|");

        foreach (var cobolFile in cobolFiles.Take(20)) // Limit to first 20 for readability
        {
            var generatedFile = generatedFiles.FirstOrDefault(j => j.OriginalSourcePath == SourcePathHelper.ForFile(cobolFile));
            var generatedFileName = generatedFile?.ClassName ?? "Not Generated";
            var fileType = SourceTypeRegistry.IsCopybook(cobolFile.FileName) ? "Copybook" : "Program";
            report.AppendLine($"| {cobolFile.FileName} | {generatedFileName} | {fileType} |");
        }

        if (cobolFiles.Count > 20)
        {
            report.AppendLine($"| ... and {cobolFiles.Count - 20} more files | ... | ... |");
        }
        report.AppendLine();

        // Dependency analysis section
        report.AppendLine("## 🔗 Dependency Analysis");
        if (dependencyMap.Metrics.CircularDependencies.Any())
        {
            report.AppendLine("### ⚠️ Circular Dependencies Found");
            foreach (var circular in dependencyMap.Metrics.CircularDependencies)
            {
                report.AppendLine($"- {circular}");
            }
            report.AppendLine();
        }

        report.AppendLine("### Most Used Copybooks");
        var topCopybooks = dependencyMap.ReverseDependencies
            .OrderByDescending(kv => kv.Value.Count)
            .Take(10);

        foreach (var copybook in topCopybooks)
        {
            report.AppendLine($"- **{copybook.Key}**: Used by {copybook.Value.Count} programs");
        }
        report.AppendLine();

        // Migration metrics
        report.AppendLine("## 📈 Migration Metrics");
        report.AppendLine($"- **Files per Minute**: {(cobolFiles.Count / Math.Max(totalTime.TotalMinutes, 1)):F1}");
        report.AppendLine($"- **Average File Size**: {cobolFiles.Average(f => f.Content.Length):F0} characters");
        report.AppendLine($"- **Total Lines of Code**: {cobolFiles.Sum(f => f.Content.Split('\n').Length):N0}");
        report.AppendLine();

        // Next steps
        report.AppendLine("## 🚀 Next Steps");
        report.AppendLine("1. Review generated Java files for accuracy");
        report.AppendLine("2. Run unit tests (if UnitTestAgent is configured)");
        report.AppendLine("3. Check dependency diagram for architecture insights");
        report.AppendLine("4. Validate business logic in converted code");
        report.AppendLine("5. Configure Quarkus application properties");
        report.AppendLine();

        // Files generated
        report.AppendLine("## 📁 Generated Files");
        report.AppendLine("- `dependency-map.json` - Complete dependency analysis");
        report.AppendLine("- `dependency-diagram.md` - Mermaid dependency visualization");
        report.AppendLine("- `migration-conversation-log.md` - AI agent conversation log");
        report.AppendLine("- Individual Java files in respective packages");

        await File.WriteAllTextAsync(reportPath, report.ToString());
        _logger.LogInformation("Migration report generated: {ReportPath}", reportPath);
    }

    // Java has no scaffold step like C#'s, so the call-target interfaces are written here. Additive:
    // a run that produced code still succeeds if they cannot be written.
    private void WriteJavaCallTargetContracts(string outputFolder)
    {
        try
        {
            var written = JavaProjectScaffold.WriteCallTargetContracts(
                outputFolder, SourceCallTargets, ConversionNamespacePolicy.ForSharedTypes("Java"));
            if (written.Count > 0)
                _logger.LogInformation("Wrote {Count} call-target interface(s) read from the COBOL", written.Count);
        }
        catch (IOException ex)
        {
            _logger.LogWarning("Could not write call-target interfaces: {Message}", ex.Message);
        }
    }

    // The compile gate rewrites files on disk; the report and parity pass read the in-memory copies.
    private static void RefreshFromDisk(IEnumerable<object?> files)
    {
        foreach (var file in files)
        {
            if (file is CodeFile code && !string.IsNullOrEmpty(code.FilePath) && File.Exists(code.FilePath))
                code.Content = File.ReadAllText(code.FilePath);
        }
    }
}
