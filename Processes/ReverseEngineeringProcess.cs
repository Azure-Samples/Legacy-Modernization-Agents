using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Interfaces;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Persistence;
using System.Text.Json;

namespace CobolToQuarkusMigration.Processes;

/// <summary>
/// Orchestrates the reverse engineering process for COBOL applications.
/// Can run standalone or as part of the full migration pipeline.
/// </summary>
public class ReverseEngineeringProcess
{
    private readonly ICobolAnalyzerAgent _cobolAnalyzerAgent;
    private readonly BusinessLogicExtractorAgent _businessLogicExtractorAgent;
    private readonly IDependencyMapperAgent _dependencyMapperAgent;
    private readonly FileHelper _fileHelper;
    private readonly ILogger<ReverseEngineeringProcess> _logger;
    private readonly EnhancedLogger _enhancedLogger;
    private readonly IMigrationRepository? _migrationRepository;
    private Glossary? _glossary;

    public ReverseEngineeringProcess(
        ICobolAnalyzerAgent cobolAnalyzerAgent,
        BusinessLogicExtractorAgent businessLogicExtractorAgent,
        IDependencyMapperAgent dependencyMapperAgent,
        FileHelper fileHelper,
        ILogger<ReverseEngineeringProcess> logger,
        EnhancedLogger enhancedLogger,
        IMigrationRepository? migrationRepository = null)
    {
        _cobolAnalyzerAgent = cobolAnalyzerAgent;
        _businessLogicExtractorAgent = businessLogicExtractorAgent;
        _dependencyMapperAgent = dependencyMapperAgent;
        _fileHelper = fileHelper;
        _logger = logger;
        _enhancedLogger = enhancedLogger;
        _migrationRepository = migrationRepository;
    }

    /// <summary>
    /// Runs the reverse engineering process.
    /// </summary>
    /// <param name="cobolSourceFolder">The folder containing COBOL source files.</param>
    /// <param name="outputFolder">The folder for reverse engineering output.</param>
    /// <param name="progressCallback">Optional callback for progress reporting.</param>
    /// <param name="existingRunId">Optional run ID to attach to.</param>
    /// <returns>A task representing the asynchronous operation.</returns>
    public async Task<ReverseEngineeringResult> RunAsync(
        string cobolSourceFolder,
        string outputFolder,
        Action<string, int, int>? progressCallback = null,
        int? existingRunId = null,
        CancellationToken cancellationToken = default)
    {
        var result = new ReverseEngineeringResult();
        var startTime = DateTime.UtcNow;
        var runId = existingRunId ?? 0;
        IDisposable? attempt = null;

        try
        {
            _enhancedLogger.ShowSectionHeader("REVERSE ENGINEERING PROCESS", "Extracting Business Logic and Technical Details");
            _logger.LogInformation("Starting reverse engineering process");
            _logger.LogInformation("Source folder: {SourceFolder}", cobolSourceFolder);
            _logger.LogInformation("Output folder: {OutputFolder}", outputFolder);

            // Create run if needed
            if (!existingRunId.HasValue && _migrationRepository != null)
            {
                runId = await _migrationRepository.StartRunAsync(cobolSourceFolder, outputFolder);
                _logger.LogInformation("Started new run ID: {RunId}", runId);
            }
            if (runId > 0)
            {
                result.RunId = runId;
                attempt = AiLoopEvents.BeginRun(runId, "reverse-engineering", "analysis", outputFolder, cancellationToken);
            }
            cancellationToken.ThrowIfCancellationRequested();

            // Load glossary if available
            await LoadGlossaryAsync();

            var totalSteps = 5;

            // Step 1: Scan for COBOL files
            _enhancedLogger.ShowStep(1, totalSteps, "File Discovery", "Scanning for COBOL files");
            progressCallback?.Invoke("Scanning for COBOL files", 1, totalSteps);

            var cobolFiles = await _fileHelper.ScanDirectoryForCobolFilesAsync(cobolSourceFolder);
            cancellationToken.ThrowIfCancellationRequested();
            PromptLoader.CodebaseProfile = PromptLoader.GenerateCodebaseProfile(cobolFiles);
            _enhancedLogger.ShowSuccess($"Found {cobolFiles.Count} COBOL files");
            _logger.LogInformation("Found {Count} COBOL files", cobolFiles.Count);

            result.TotalFilesAnalyzed = cobolFiles.Count;

            if (cobolFiles.Count == 0)
            {
                _enhancedLogger.ShowWarning("No COBOL files found. Nothing to reverse engineer.");
                if (_migrationRepository != null && runId > 0)
                    await _migrationRepository.CompleteRunAsync(runId, "NoFiles", "No COBOL programs discovered");
                if (runId > 0) AiLoopEvents.Finished(runId, "no_files", startTime);
                return result;
            }

            if (_migrationRepository != null && runId > 0)
            {
                await _migrationRepository.SaveCobolFilesAsync(runId, cobolFiles);
            }

            // Step 2: Parser facts (Starforge evidence; parses programs whose evidence is missing or stale)
            _enhancedLogger.ShowStep(2, totalSteps, "Parser Facts", "Reading Starforge parser evidence");
            progressCallback?.Invoke("Reading parser facts", 2, totalSteps);
            var parserFacts = await ParserFactsReport.RunStepAsync(
                cobolSourceFolder, cobolFiles, _enhancedLogger, _businessLogicExtractorAgent, cancellationToken);
            result.ParserFacts = parserFacts;

            // Step 3: Analyze COBOL structure
            _enhancedLogger.ShowStep(3, totalSteps, "Technical Analysis", "Analyzing COBOL code structure");
            progressCallback?.Invoke("Analyzing COBOL structure", 3, totalSteps);

            var analyses = await _cobolAnalyzerAgent.AnalyzeCobolFilesAsync(
                cobolFiles,
                (processed, total) => _enhancedLogger.ShowProgressBar(processed, total, "files analyzed"));

            _enhancedLogger.ShowSuccess($"Completed technical analysis of {analyses.Count} files");
            result.TechnicalAnalyses = analyses;

            // Step 4: Extract business logic
            _enhancedLogger.ShowStep(4, totalSteps, "Business Logic Extraction", "Extracting feature descriptions and use cases");
            progressCallback?.Invoke("Extracting business logic", 4, totalSteps);

            var businessLogicList = await _businessLogicExtractorAgent.ExtractBusinessLogicAsync(
                cobolFiles,
                analyses,
                _glossary,
                (processed, total) => _enhancedLogger.ShowProgressBar(processed, total, "files processed"));

            _enhancedLogger.ShowSuccess($"Extracted business logic from {businessLogicList.Count} files");
            result.BusinessLogicExtracts = businessLogicList;

            // Calculate totals
            result.TotalUserStories = businessLogicList.Sum(bl => bl.UserStories.Count);
            result.TotalFeatures = businessLogicList.Sum(bl => bl.Features.Count);
            result.TotalBusinessRules = businessLogicList.Sum(bl => bl.BusinessRules.Count);

            // Persist for --reuse-re
            if (_migrationRepository != null && runId > 0)
            {
                await _migrationRepository.SaveBusinessLogicAsync(runId, businessLogicList);
                result.RunId = runId;
            }

            // Step 5: Map dependencies
            _enhancedLogger.ShowStep(5, totalSteps, "Dependency Mapping", "Analyzing inter-program dependencies and copybook usage");
            progressCallback?.Invoke("Mapping dependencies", 5, totalSteps);

            var dependencyMap = await ParserFactsReport.MapDependenciesAsync(
                _dependencyMapperAgent, parserFacts, cobolFiles, analyses, _enhancedLogger);
            _enhancedLogger.ShowSuccess($"Dependency analysis complete - {dependencyMap.Dependencies.Count} relationships found");
            result.DependencyMap = dependencyMap;

            if (_migrationRepository != null && runId > 0)
            {
                await _migrationRepository.SaveDependencyMapAsync(runId, dependencyMap);
            }

            // Generate output files
            _logger.LogInformation("Generating documentation...");
            Console.WriteLine("📝 Generating documentation...");
            await GenerateOutputAsync(outputFolder, result, dependencyMap);

            _enhancedLogger.ShowSuccess("✓ Reverse engineering complete!");
            _logger.LogInformation("Output location: {OutputFolder}", outputFolder);
            Console.WriteLine($"📂 Output location: {outputFolder}");

            if (_migrationRepository != null && runId > 0 && !existingRunId.HasValue)
            {
                await _migrationRepository.CompleteRunAsync(runId, "Completed", "Reverse Engineering Only");
            }
            if (runId > 0) AiLoopEvents.Finished(runId, "completed", startTime);

            result.Success = true;
            result.OutputFolder = outputFolder;

            return result;
        }
        catch (Exception ex)
        {
            if (runId > 0)
            {
                AiLoopEvents.Finished(runId, ex is OperationCanceledException ? "cancelled" : "failed",
                    startTime, ex.GetType().Name, ex.GetType().Name);
                if (_migrationRepository != null)
                {
                    try
                    {
                        await _migrationRepository.CompleteRunAsync(runId,
                            ex is OperationCanceledException ? "Cancelled" : "Failed", ex.GetType().Name);
                    }
                    catch (Exception persistenceError)
                    {
                        _logger.LogWarning(persistenceError, "Failed to finalize reverse engineering run {RunId}", runId);
                    }
                }
            }
            _logger.LogError(ex, "Error during reverse engineering process");
            _enhancedLogger.ShowError($"Reverse engineering failed: {ex.Message}");
            result.Success = false;
            result.ErrorMessage = ex.Message;
            throw;
        }
        finally
        {
            attempt?.Dispose();
        }
    }

    private async Task LoadGlossaryAsync()
    {
        try
        {
            // Try to load glossary if it exists
            var glossaryPath = Path.Combine(Directory.GetCurrentDirectory(), "Data", "glossary.json");
            if (File.Exists(glossaryPath)) 
            {
                // Simple implementation since FileHelper.LoadGlossaryAsync might not exist or be accessible
                // If FileHelper has LoadGlossaryAsync, use it. Assuming it does based on _fileHelper usage.
                _glossary = await _fileHelper.LoadGlossaryAsync();
            }
        }
        catch (Exception ex)
        {
            _logger.LogWarning(ex, "Failed to load glossary file");
        }
    }

    private async Task GenerateOutputAsync(string outputFolder, ReverseEngineeringResult result, DependencyMap? dependencyMap = null)
    {
        Directory.CreateDirectory(outputFolder);

        // Generate single unified reverse-engineering-details.md
        var content = GenerateReverseEngineeringDetailsMarkdown(result);
        var outputPath = Path.Combine(outputFolder, "reverse-engineering-details.md");
        await File.WriteAllTextAsync(outputPath, content);
        _logger.LogInformation("Generated reverse engineering documentation: {Path}", outputPath);

        if (dependencyMap != null)
        {
            await _fileHelper.SaveDependencyOutputsAsync(dependencyMap, outputFolder);
            _logger.LogInformation("Generated dependency map in: {Folder}", outputFolder);
        }
    }

    private string GenerateReverseEngineeringDetailsMarkdown(ReverseEngineeringResult result)
    {
        var sb = new System.Text.StringBuilder();

        // Calculate program vs copybook counts
        var programCount = result.BusinessLogicExtracts.Count(bl => !bl.IsCopybook);
        var copybookCount = result.BusinessLogicExtracts.Count(bl => bl.IsCopybook);

        sb.AppendLine("# Reverse Engineering Details");
        sb.AppendLine();
        sb.AppendLine($"**Generated**: {DateTime.Now:yyyy-MM-dd HH:mm:ss}");
        sb.AppendLine($"**Total Files Analyzed**: {result.TotalFilesAnalyzed} ({programCount} programs, {copybookCount} copybooks)");
        BusinessLogicMarkdownFormatter.AppendTotals(
            sb,
            result.TotalUserStories,
            result.TotalFeatures,
            result.TotalBusinessRules);
        sb.AppendLine();
        sb.AppendLine("---");
        sb.AppendLine();
        ParserFactsReport.AppendSections(sb, result.ParserFacts, result.TechnicalAnalyses);
        sb.AppendLine("---");
        sb.AppendLine();
        sb.AppendLine("## Business Logic");
        sb.AppendLine();

        foreach (var businessLogic in result.BusinessLogicExtracts)
        {
            var fileTypeLabel = businessLogic.IsCopybook ? " [Copybook]" : "";
            sb.AppendLine($"## {businessLogic.FileName}{fileTypeLabel}");
            sb.AppendLine();

            if (!string.IsNullOrWhiteSpace(businessLogic.BusinessPurpose))
            {
                sb.AppendLine("### Business Purpose");
                sb.AppendLine(businessLogic.BusinessPurpose);
                sb.AppendLine();
            }

            BusinessLogicMarkdownFormatter.AppendUserStories(sb, businessLogic);

            // Features
            if (businessLogic.Features.Any())
            {
                sb.AppendLine("### Features");
                sb.AppendLine();

                foreach (var feature in businessLogic.Features)
                {
                    sb.AppendLine($"#### {feature.Id}: {feature.Name}");
                    sb.AppendLine();
                    if (!string.IsNullOrWhiteSpace(feature.Description))
                    {
                        sb.AppendLine($"**Description:** {feature.Description}");
                        sb.AppendLine();
                    }

                    if (feature.BusinessRules.Any())
                    {
                        sb.AppendLine("**Business Rules:**");
                        foreach (var rule in feature.BusinessRules)
                        {
                            sb.AppendLine($"- {rule}");
                        }
                        sb.AppendLine();
                    }

                    if (feature.Inputs.Any())
                    {
                        sb.AppendLine("**Inputs:**");
                        foreach (var input in feature.Inputs)
                        {
                            sb.AppendLine($"- {input}");
                        }
                        sb.AppendLine();
                    }

                    if (feature.Outputs.Any())
                    {
                        sb.AppendLine("**Outputs:**");
                        foreach (var output in feature.Outputs)
                        {
                            sb.AppendLine($"- {output}");
                        }
                        sb.AppendLine();
                    }

                    if (feature.ProcessingSteps.Any())
                    {
                        sb.AppendLine("**Processing Steps:**");
                        for (int i = 0; i < feature.ProcessingSteps.Count; i++)
                        {
                            sb.AppendLine($"{i + 1}. {feature.ProcessingSteps[i]}");
                        }
                        sb.AppendLine();
                    }

                    if (!string.IsNullOrWhiteSpace(feature.SourceLocation))
                    {
                        sb.AppendLine($"*Source: {feature.SourceLocation}*");
                        sb.AppendLine();
                    }
                }
            }

            BusinessLogicMarkdownFormatter.AppendBusinessRules(sb, businessLogic);

            sb.AppendLine("---");
            sb.AppendLine();
        }

        // Add technical analysis section
        sb.AppendLine("---");
        sb.AppendLine();
        sb.AppendLine("## Technical Analysis");
        sb.AppendLine();
        foreach (var analysis in result.TechnicalAnalyses)
        {
            var fileTypeLabel = analysis.IsCopybook ? " [Copybook]" : "";
            sb.AppendLine($"### {analysis.FileName}{fileTypeLabel}");
            sb.AppendLine();

            if (!string.IsNullOrWhiteSpace(analysis.ProgramDescription))
            {
                sb.AppendLine($"**Program Description:** {analysis.ProgramDescription}");
                sb.AppendLine();
            }

            if (analysis.DataDivisions.Any())
            {
                sb.AppendLine("**Data Divisions:**");
                foreach (var div in analysis.DataDivisions)
                {
                    sb.AppendLine($"- {div}");
                }
                sb.AppendLine();
            }

            if (analysis.ProcedureDivisions.Any())
            {
                sb.AppendLine("**Procedure Divisions:**");
                foreach (var div in analysis.ProcedureDivisions)
                {
                    sb.AppendLine($"- {div}");
                }
                sb.AppendLine();
            }

            if (analysis.CopybooksReferenced.Any())
            {
                sb.AppendLine("**Copybooks Referenced:**");
                foreach (var copybook in analysis.CopybooksReferenced)
                {
                    sb.AppendLine($"- {copybook}");
                }
                sb.AppendLine();
            }

            // Fall back to raw AI response when structured fields were not parsed
            bool hasStructuredData = analysis.DataDivisions.Any() || analysis.ProcedureDivisions.Any()
                || analysis.CopybooksReferenced.Any() || analysis.Paragraphs.Any();
            if (!hasStructuredData && !string.IsNullOrWhiteSpace(analysis.RawAnalysisData))
            {
                sb.AppendLine(analysis.RawAnalysisData);
                sb.AppendLine();
            }

            sb.AppendLine("---");
            sb.AppendLine();
        }

        return sb.ToString();
    }
}

/// <summary>
/// Result of the reverse engineering process.
/// </summary>
public class ReverseEngineeringResult
{
    public bool Success { get; set; }
    public string ErrorMessage { get; set; } = string.Empty;
    public string OutputFolder { get; set; } = string.Empty;
    public int RunId { get; set; }
    public int TotalFilesAnalyzed { get; set; }
    public int TotalUserStories { get; set; }
    public int TotalFeatures { get; set; }
    public int TotalBusinessRules { get; set; }
    public int TotalModernizationOpportunities { get; set; }
    public List<CobolAnalysis> TechnicalAnalyses { get; set; } = new List<CobolAnalysis>();
    public List<BusinessLogic> BusinessLogicExtracts { get; set; } = new List<BusinessLogic>();
    public DependencyMap? DependencyMap { get; set; }
    public ParserFactsSnapshot? ParserFacts { get; set; }
}
