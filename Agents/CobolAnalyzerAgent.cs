using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Agents.Interfaces;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Helpers;
using System.Diagnostics;

namespace CobolToQuarkusMigration.Agents;

/// <summary>
/// Implementation of the COBOL analyzer agent supporting both Chat Completions API and Responses API.
/// Analyzes COBOL source files and extracts structured information about program structure,
/// variables, paragraphs, logic flow, and embedded SQL/DB2.
/// </summary>
public class CobolAnalyzerAgent : AgentBase, ICobolAnalyzerAgent
{
    protected override string AgentName => "CobolAnalyzerAgent";

    // The output is prose, not code, so halving the source and stitching code halves does not apply.
    protected override bool AllowsAdaptiveRechunk => false;

    /// <summary>
    /// Creates a CobolAnalyzerAgent, routing to Responses API or Chat API based on availability.
    /// </summary>
    public static CobolAnalyzerAgent Create(
        ResponsesApiClient? responsesClient,
        IChatClient? chatClient,
        ILogger<CobolAnalyzerAgent> logger,
        string modelId,
        EnhancedLogger? enhancedLogger = null,
        ChatLogger? chatLogger = null,
        IRateLimiter? rateLimiter = null,
        AppSettings? settings = null)
    {
        return responsesClient != null
            ? new CobolAnalyzerAgent(responsesClient, logger, modelId, enhancedLogger, chatLogger, rateLimiter, settings)
            : new CobolAnalyzerAgent(chatClient!, logger, modelId, enhancedLogger, chatLogger, rateLimiter, settings);
    }

    /// <summary>
    /// Initializes a new instance using Responses API (for codex models).
    /// </summary>
    public CobolAnalyzerAgent(
        ResponsesApiClient responsesClient,
        ILogger<CobolAnalyzerAgent> logger,
        string modelId,
        EnhancedLogger? enhancedLogger = null,
        ChatLogger? chatLogger = null,
        IRateLimiter? rateLimiter = null,
        AppSettings? settings = null)
        : base(responsesClient, logger, modelId, enhancedLogger, chatLogger, rateLimiter, settings)
    {
        // Keeps the shared Responses profile within the model's output limit, as the chat path does.
        ContentAwareReasoning.ClampProfileToModel(Profile, Capabilities);
    }

    public CobolAnalyzerAgent(
        IChatClient chatClient,
        ILogger<CobolAnalyzerAgent> logger,
        string modelId,
        EnhancedLogger? enhancedLogger = null,
        ChatLogger? chatLogger = null,
        IRateLimiter? rateLimiter = null,
        AppSettings? settings = null)
        : base(chatClient, logger, modelId, enhancedLogger, chatLogger, rateLimiter, settings)
    {
    }

    /// <inheritdoc/>
    public async Task<CobolAnalysis> AnalyzeCobolFileAsync(CobolFile cobolFile)
    {
        var stopwatch = Stopwatch.StartNew();

        Logger.LogInformation("Analyzing COBOL file: {FileName}", cobolFile.FileName);
        EnhancedLogger?.LogBehindTheScenes("AI_PROCESSING", "COBOL_ANALYSIS_START",
            $"Starting analysis of {cobolFile.FileName}", cobolFile.FileName);

        try
        {
            AiLoopEvents.CancellationToken.ThrowIfCancellationRequested();
            // Character limit for API safety (use configured threshold or default to 150K)
            int maxContentChars = Settings?.ChunkingSettings?.AutoChunkCharThreshold ?? 150_000;

            var contentToAnalyze = cobolFile.Content;

            Logger.LogInformation("File {FileName} has {Length:N0} characters", cobolFile.FileName, contentToAnalyze.Length);

            // NEVER TRUNCATE - fail if file is too large
            if (contentToAnalyze.Length > maxContentChars)
            {
                var errorMsg = $"❌ FILE TOO LARGE: {cobolFile.FileName} has {contentToAnalyze.Length:N0} chars (max: {maxContentChars:N0}). " +
                              "Large files are automatically chunked for processing. Truncation is disabled to preserve context.";

                Logger.LogError(errorMsg);
                AiLoopEvents.Fallback(AgentName, cobolFile.FileName, "input_too_large", null);

                return new CobolAnalysis
                {
                    FileName = cobolFile.FileName,
                    FilePath = cobolFile.FilePath,
                    ProgramDescription = errorMsg,
                    Paragraphs = new List<CobolParagraph>(),
                    Variables = new List<CobolVariable>(),
                    RawAnalysisData = errorMsg
                };
            }

            var estimatedInputTokens = TokenHelper.EstimateCobolTokens(contentToAnalyze);
            Logger.LogDebug("Estimated input tokens for {FileName}: {Tokens}", cobolFile.FileName, estimatedInputTokens);

            // System prompt for COBOL analysis
            var systemPrompt = PromptLoader.LoadSection("CobolAnalyzer", "System");

            // User prompt for COBOL analysis
            var userPrompt = PromptLoader.LoadSection("CobolAnalyzer", "User", new Dictionary<string, string>
            {
                ["CobolContent"] = contentToAnalyze
            });

            var (analysisText, usedFallback, fallbackReason) = await ExecuteWithFallbackAsync(
                systemPrompt,
                userPrompt,
                cobolFile.FileName);

            if (usedFallback)
            {
                return CreateFallbackAnalysis(cobolFile, fallbackReason ?? "Unknown error");
            }

            stopwatch.Stop();
            EnhancedLogger?.LogPerformanceMetrics($"COBOL Analysis - {cobolFile.FileName}", stopwatch.Elapsed, 1);

            // Parse the analysis into a structured object
            var analysis = new CobolAnalysis
            {
                FileName = cobolFile.FileName,
                FilePath = cobolFile.FilePath,
                IsCopybook = cobolFile.IsCopybook,
                RawAnalysisData = analysisText,
                ProgramDescription = "Extracted from AI analysis"
            };

            Logger.LogInformation("Completed analysis of COBOL file: {FileName}", cobolFile.FileName);

            return analysis;
        }
        catch (Exception ex)
        {
            stopwatch.Stop();

            var detailedError = BuildDetailedErrorMessage(ex, cobolFile.FileName);
            EnhancedLogger?.LogBehindTheScenes("ERROR", "COBOL_ANALYSIS_FAILED",
                $"Failed to analyze {cobolFile.FileName}: {ex.Message}", detailedError);

            Logger.LogError(ex, "Error analyzing COBOL file: {FileName}", cobolFile.FileName);
            throw;
        }
    }

    /// <inheritdoc/>
    public async Task<List<CobolAnalysis>> AnalyzeCobolFilesAsync(List<CobolFile> cobolFiles, Action<int, int>? progressCallback = null)
    {
        Logger.LogInformation("Analyzing {Count} COBOL files", cobolFiles.Count);

        int processedCount = 0;
        var lockObj = new object();

        // Get max parallel analysis from settings (default to 6)
        var maxParallel = Math.Min(Settings?.ChunkingSettings?.MaxParallelAnalysis ?? 6, cobolFiles.Count);
        var enableParallel = Settings?.ChunkingSettings?.EnableParallelProcessing ?? true;

        if (enableParallel && cobolFiles.Count > 1 && maxParallel > 1)
        {
            Logger.LogInformation("🚀 Using parallel analysis with {Workers} workers for {FileCount} files", maxParallel, cobolFiles.Count);

            using var semaphore = new SemaphoreSlim(maxParallel, maxParallel);
            var staggerDelay = Settings?.ChunkingSettings?.ParallelStaggerDelayMs ?? 500;

            // Use indexed tuples to preserve original order after parallel completion
            var indexedTasks = new List<Task<(int Index, CobolAnalysis Analysis)>>();

            for (int i = 0; i < cobolFiles.Count; i++)
            {
                var file = cobolFiles[i];
                var index = i;

                var task = Task.Run(async () =>
                {
                    await semaphore.WaitAsync();
                    try
                    {
                        var analysis = await AnalyzeCobolFileAsync(file);

                        lock (lockObj)
                        {
                            processedCount++;
                            progressCallback?.Invoke(processedCount, cobolFiles.Count);
                            Logger.LogInformation("📊 Analysis progress: {Completed}/{Total} files ({Percent:F1}%) - {FileName}",
                                processedCount, cobolFiles.Count, (processedCount * 100.0) / cobolFiles.Count, file.FileName);
                        }

                        return (Index: index, Analysis: analysis);
                    }
                    finally
                    {
                        semaphore.Release();
                    }
                });

                indexedTasks.Add(task);

                // Stagger task starts to avoid burst requests
                await Task.Delay(staggerDelay);
            }

            var results = await Task.WhenAll(indexedTasks);

            // Sort by original index to preserve file order for context coherence
            var analyses = results
                .OrderBy(r => r.Index)
                .Select(r => r.Analysis)
                .ToList();

            Logger.LogInformation("✅ Completed parallel analysis of {Count} COBOL files (order preserved)", cobolFiles.Count);
            return analyses;
        }
        else
        {
            // Sequential processing for single file or when parallel is disabled
            var analyses = new List<CobolAnalysis>();
            foreach (var cobolFile in cobolFiles)
            {
                var analysis = await AnalyzeCobolFileAsync(cobolFile);
                analyses.Add(analysis);

                processedCount++;
                progressCallback?.Invoke(processedCount, cobolFiles.Count);
            }

            Logger.LogInformation("✅ Completed sequential analysis of {Count} COBOL files", cobolFiles.Count);
            return analyses;
        }
    }

    private static CobolAnalysis CreateFallbackAnalysis(CobolFile cobolFile, string reason)
    {
        var message = $"AI analysis unavailable for {cobolFile.FileName}: {reason}";

        return new CobolAnalysis
        {
            FileName = cobolFile.FileName,
            FilePath = cobolFile.FilePath,
            IsCopybook = cobolFile.IsCopybook,
            ProgramDescription = $"Analysis skipped because the AI service was unavailable. Reason: {reason}",
            RawAnalysisData = message,
            Paragraphs =
            {
                new CobolParagraph
                {
                    Name = "FALLBACK",
                    Description = "AI analysis unavailable",
                    Logic = message,
                    VariablesUsed = new List<string>(),
                    ParagraphsCalled = new List<string>()
                }
            }
        };
    }
}
