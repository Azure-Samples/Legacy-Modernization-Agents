using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Agents.Interfaces;
using CobolToQuarkusMigration.Chunking.Interfaces;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Helpers;
using System.Diagnostics;
using System.Text;

namespace CobolToQuarkusMigration.Agents;

/// <summary>
/// Chunk-aware Java/Quarkus converter that processes large files piece by piece
/// while maintaining consistency across chunks. Supports both Responses API (codex) and Chat Completions API.
/// </summary>
public class ChunkAwareJavaConverter : AgentBase, IChunkAwareConverter
{
    private readonly ConversionSettings _conversionSettings;
    private int? _runId;
    private List<BusinessLogic> _businessLogicExtracts = new();

    public string TargetLanguage => "Java";
    public string FileExtension => ".java";
    protected override string AgentName => "ChunkAwareJavaConverter";

    /// <summary>
    /// Creates a ChunkAwareJavaConverter, routing to Responses API or Chat API based on availability.
    /// </summary>
    public static ChunkAwareJavaConverter Create(
        ResponsesApiClient? responsesClient,
        IChatClient? chatClient,
        ILogger<ChunkAwareJavaConverter> logger,
        string modelId,
        ConversionSettings conversionSettings,
        EnhancedLogger? enhancedLogger = null,
        ChatLogger? chatLogger = null,
        IRateLimiter? rateLimiter = null,
        AppSettings? settings = null,
        int? runId = null)
    {
        return responsesClient != null
            ? new ChunkAwareJavaConverter(responsesClient, logger, modelId, conversionSettings, enhancedLogger, chatLogger, rateLimiter, settings, runId)
            : new ChunkAwareJavaConverter(chatClient!, logger, modelId, conversionSettings, enhancedLogger, chatLogger, rateLimiter, settings, runId);
    }

    /// <summary>
    /// Sets the Run ID for the current context.
    /// </summary>
    public void SetRunId(int runId)
    {
        _runId = runId;
    }

    /// <inheritdoc/>
    public void SetBusinessLogicContext(List<BusinessLogic> businessLogicExtracts)
    {
        _businessLogicExtracts = businessLogicExtracts ?? new();
    }

    /// <summary>
    /// Initializes a new instance using Responses API (for codex models like gpt-5.1-codex-mini).
    /// </summary>
    public ChunkAwareJavaConverter(
        ResponsesApiClient responsesClient,
        ILogger<ChunkAwareJavaConverter> logger,
        string modelId,
        ConversionSettings conversionSettings,
        EnhancedLogger? enhancedLogger = null,
        ChatLogger? chatLogger = null,
        IRateLimiter? rateLimiter = null,
        AppSettings? settings = null,
        int? runId = null)
        : base(responsesClient, logger, modelId, enhancedLogger, chatLogger, rateLimiter, settings)
    {
        _conversionSettings = conversionSettings;
        _runId = runId;
    }

    /// <summary>
    /// Initializes a new instance using Chat Completions API (for chat models).
    /// </summary>
    public ChunkAwareJavaConverter(
        IChatClient chatClient,
        ILogger<ChunkAwareJavaConverter> logger,
        string modelId,
        ConversionSettings conversionSettings,
        EnhancedLogger? enhancedLogger = null,
        ChatLogger? chatLogger = null,
        IRateLimiter? rateLimiter = null,
        AppSettings? settings = null,
        int? runId = null)
        : base(chatClient, logger, modelId, enhancedLogger, chatLogger, rateLimiter, settings)
    {
        _conversionSettings = conversionSettings;
        _runId = runId;
    }

    private int MaxContentChars => Settings?.ChunkingSettings?.AutoChunkCharThreshold ?? 150_000;

    /// <inheritdoc/>
    public async Task<ChunkConversionResult> ConvertChunkAsync(
        ChunkResult chunk,
        ChunkContext context,
        CancellationToken cancellationToken = default)
    {
        var stopwatch = Stopwatch.StartNew();
        Logger.LogInformation(
            "Converting chunk {Index} of {File} to Java (lines {Start}-{End}, {ContentLen} chars)",
            chunk.ChunkIndex, chunk.SourceFile, chunk.StartLine, chunk.EndLine, chunk.Content?.Length ?? 0);

        MetricsSink.CurrentRunId = _runId;

        var contentLength = chunk.Content?.Length ?? 0;
        if (contentLength > MaxContentChars)
        {
            var errorMsg = $"❌ CHUNK TOO LARGE: Chunk {chunk.ChunkIndex} has {contentLength:N0} chars (max: {MaxContentChars:N0}).";
            Logger.LogError(errorMsg);

            return new ChunkConversionResult
            {
                ChunkIndex = chunk.ChunkIndex,
                SourceFile = chunk.SourceFile,
                Success = false,
                ErrorMessage = errorMsg,
                ProcessingTimeMs = stopwatch.ElapsedMilliseconds
            };
        }

        var rawResponse = "";
        try
        {
            var systemPrompt = BuildChunkAwareSystemPrompt(chunk, context);
            var userPrompt = await BuildChunkAwareUserPromptAsync(chunk, context);

            if (context.RejectWhenOverContextBudget)
            {
                var promptTokens = ContextWindowBudget.EstimateTokens(systemPrompt, userPrompt);
                if (!ContextWindowBudget.For(Settings, ModelId).Fits(promptTokens))
                {
                    return new ChunkConversionResult
                    {
                        ChunkIndex = chunk.ChunkIndex,
                        SourceFile = chunk.SourceFile,
                        Success = false,
                        ErrorMessage = $"Prompt (~{promptTokens:N0} tokens) exceeds the context budget of {ModelId}",
                        PromptTokensOverBudget = promptTokens,
                        ProcessingTimeMs = stopwatch.ElapsedMilliseconds
                    };
                }
            }

            EnhancedLogger?.LogBehindTheScenes("AI_PROCESSING", "CHUNK_CONVERSION_START",
                $"Converting chunk {chunk.ChunkIndex + 1}/{context.TotalChunks} of {chunk.SourceFile}",
                new { ChunkIndex = chunk.ChunkIndex, TotalChunks = context.TotalChunks });

            var contextIdentifier = $"{chunk.SourceFile} chunk {chunk.ChunkIndex}";
            var (javaCode, usedFallback, fallbackReason) = await ExecuteWithFallbackAsync(
                systemPrompt, userPrompt, contextIdentifier);
            rawResponse = javaCode;

            if (usedFallback)
            {
                return new ChunkConversionResult
                {
                    ChunkIndex = chunk.ChunkIndex,
                    SourceFile = chunk.SourceFile,
                    Success = false,
                    ErrorMessage = fallbackReason ?? "Fallback triggered",
                    ConvertedCode = rawResponse,
                    ProcessingTimeMs = stopwatch.ElapsedMilliseconds
                };
            }

            var opensType = chunk.ChunkIndex == 0;
            var (reply, declinedAgain) = await RetryChunkIfModelDeclinedAsync(
                systemPrompt, userPrompt, javaCode, "Java", contextIdentifier, opensType,
                code => IsUsableChunkReply(code, opensType));
            rawResponse = reply;
            stopwatch.Stop();

            if (declinedAgain && ConversionOutputGuard.StatesRefusal(reply))
            {
                return new ChunkConversionResult
                {
                    ChunkIndex = chunk.ChunkIndex,
                    SourceFile = chunk.SourceFile,
                    Success = false,
                    ErrorMessage = ConversionOutputGuard.ChunkDeclinedReason,
                    ConvertedCode = rawResponse,
                    ProcessingTimeMs = stopwatch.ElapsedMilliseconds
                };
            }

            javaCode = ToJavaCode(reply);

            if (!ConversionOutputGuard.IsUsableChunk(
                    javaCode,
                    "package ",
                    "class ",
                    "Java",
                    requireStructure: opensType,
                    out var reason))
            {
                Logger.LogWarning("[ChunkAwareJavaConverter] Empty/unusable chunk output for {File} chunk {Idx} — retaining raw response",
                    chunk.SourceFile, chunk.ChunkIndex);

                return new ChunkConversionResult
                {
                    ChunkIndex = chunk.ChunkIndex,
                    SourceFile = chunk.SourceFile,
                    Success = false,
                    ErrorMessage = reason,
                    ConvertedCode = rawResponse,
                    ProcessingTimeMs = stopwatch.ElapsedMilliseconds
                };
            }

            var definedMethods = ExtractDefinedMethods(javaCode);

            return new ChunkConversionResult
            {
                ChunkIndex = chunk.ChunkIndex,
                SourceFile = chunk.SourceFile,
                Success = true,
                ConvertedCode = javaCode,
                DefinedMethods = definedMethods,
                ProcessingTimeMs = stopwatch.ElapsedMilliseconds
            };
        }
        catch (Exception ex)
        {
            stopwatch.Stop();
            Logger.LogError(ex, "Error converting chunk {Index} of {File}", chunk.ChunkIndex, chunk.SourceFile);

            return new ChunkConversionResult
            {
                ChunkIndex = chunk.ChunkIndex,
                SourceFile = chunk.SourceFile,
                Success = false,
                ErrorMessage = ex.Message,
                ConvertedCode = rawResponse,
                ProcessingTimeMs = stopwatch.ElapsedMilliseconds
            };
        }
    }

    /// <inheritdoc/>
    public async Task<ChunkConversionResult> ApplyCorrectionsAsync(
        ChunkResult originalChunk,
        ChunkConversionResult originalConversion,
        IReadOnlyList<string> corrections,
        CancellationToken cancellationToken = default)
    {
        var stopwatch = Stopwatch.StartNew();
        Logger.LogInformation("Applying {Count} corrections to chunk {Index} of {File}",
            corrections.Count, originalChunk.ChunkIndex, originalChunk.SourceFile);

        try
        {
            var systemPrompt = PromptLoader.LoadSection("ChunkAwareJavaConverter", "CorrectionsSystem", new Dictionary<string, string>
            {
                ["Corrections"] = string.Join("\n", corrections.Select((c, i) => $"{i + 1}. {c}"))
            });
            if (JavaGeneration.Framework(_conversionSettings) == "Spring")
                systemPrompt += "\n" + PromptLoader.LoadSection("JavaSpringConverter", "StructuralPolicy");

            var userPrompt = PromptLoader.LoadSection("ChunkAwareJavaConverter", "CorrectionsUser", new Dictionary<string, string>
            {
                ["Code"] = originalConversion.ConvertedCode ?? string.Empty
            });

            var (correctedCode, usedFallback, fallbackReason) = await ExecuteWithFallbackAsync(
                systemPrompt, userPrompt, $"{originalChunk.SourceFile} chunk {originalChunk.ChunkIndex} corrections");

            stopwatch.Stop();

            if (usedFallback)
            {
                return new ChunkConversionResult
                {
                    ChunkIndex = originalChunk.ChunkIndex,
                    SourceFile = originalChunk.SourceFile,
                    Success = false,
                    ErrorMessage = fallbackReason ?? "Correction fallback triggered",
                    ProcessingTimeMs = stopwatch.ElapsedMilliseconds
                };
            }

            correctedCode = GeneratedCodeEntities.DecodeInCode(ExtractJavaCode(correctedCode));

            return new ChunkConversionResult
            {
                ChunkIndex = originalChunk.ChunkIndex,
                SourceFile = originalChunk.SourceFile,
                Success = true,
                ConvertedCode = correctedCode,
                DefinedMethods = ExtractDefinedMethods(correctedCode),
                ProcessingTimeMs = stopwatch.ElapsedMilliseconds
            };
        }
        catch (Exception ex)
        {
            stopwatch.Stop();
            Logger.LogError(ex, "Error applying corrections to chunk {Index}", originalChunk.ChunkIndex);

            return new ChunkConversionResult
            {
                ChunkIndex = originalChunk.ChunkIndex,
                SourceFile = originalChunk.SourceFile,
                Success = false,
                ErrorMessage = ex.Message,
                ProcessingTimeMs = stopwatch.ElapsedMilliseconds
            };
        }
    }

    /// <inheritdoc/>
    public async Task<CodeFile> ConvertAsync(CobolFile cobolFile, CobolAnalysis cobolAnalysis)
    {
        var chunk = new ChunkResult
        {
            ChunkIndex = 0,
            SourceFile = SourcePathHelper.ForFile(cobolFile),
            Content = cobolFile.Content,
            StartLine = 1,
            EndLine = cobolFile.Content.Split('\n').Length
        };

        var context = new ChunkContext { TotalChunks = 1 };
        var result = await ConvertChunkAsync(chunk, context);

        return new JavaFile
        {
            // Use centralized NamingHelper for consistent naming
            FileName = NamingHelper.GetOutputFileName(cobolFile.FileName, FileExtension),
            Content = result.ConvertedCode ?? string.Empty,
            ClassName = NamingHelper.DeriveClassNameFromCobolFile(cobolFile.FileName),
            OriginalCobolFileName = cobolFile.FileName,
            OriginalSourcePath = SourcePathHelper.ForFile(cobolFile)
        };
    }

    /// <inheritdoc/>
    public async Task<List<CodeFile>> ConvertAsync(
        List<CobolFile> cobolFiles,
        List<CobolAnalysis> cobolAnalyses,
        Action<int, int>? progressCallback = null)
    {
        var maxParallel = Math.Min(
            Settings?.ChunkingSettings?.MaxParallelConversion ?? 1, cobolFiles.Count);
        var enableParallel = maxParallel > 1 && cobolFiles.Count > 1;

        if (enableParallel)
        {
            Logger.LogInformation(
                "\u26a1 Parallel conversion: {Workers} workers for {Files} files",
                maxParallel, cobolFiles.Count);

            var staggerDelay = Settings?.ChunkingSettings?.ParallelStaggerDelayMs ?? 500;
            using var semaphore = new SemaphoreSlim(maxParallel, maxParallel);
            var completed = 0;

            var tasks = cobolFiles.Select((cobolFile, i) =>
            {
                var analysis = i < cobolAnalyses.Count ? cobolAnalyses[i] : null;
                return Task.Run(async () =>
                {
                    await semaphore.WaitAsync();
                    try
                    {
                        if (analysis == null)
                        {
                            Logger.LogWarning("No analysis found for file: {FileName}", cobolFile.FileName);
                            return (Index: i, Result: (CodeFile?)null);
                        }

                        await Task.Delay((i % maxParallel) * staggerDelay);
                        var result = await ConvertAsync(cobolFile, analysis);
                        var done = Interlocked.Increment(ref completed);
                        progressCallback?.Invoke(done, cobolFiles.Count);
                        return (Index: i, Result: (CodeFile?)result);
                    }
                    finally
                    {
                        semaphore.Release();
                    }
                });
            }).ToList();

            var all = await Task.WhenAll(tasks);
            return all.Where(r => r.Result != null)
                      .OrderBy(r => r.Index)
                      .Select(r => r.Result!)
                      .ToList();
        }

        // Sequential fallback
        var results = new List<CodeFile>();
        for (int i = 0; i < cobolFiles.Count; i++)
        {
            var cobolFile = cobolFiles[i];
            var analysis = i < cobolAnalyses.Count ? cobolAnalyses[i] : null;

            if (analysis == null)
            {
                Logger.LogWarning("No analysis found for file: {FileName}", cobolFile.FileName);
                continue;
            }

            var result = await ConvertAsync(cobolFile, analysis);
            results.Add(result);
            progressCallback?.Invoke(i + 1, cobolFiles.Count);
        }

        return results;
    }

    private string BuildChunkAwareSystemPrompt(ChunkResult chunk, ChunkContext context)
    {
        var sb = new StringBuilder();

        sb.Append(PromptLoader.LoadSectionValidated(JavaGeneration.ConverterPrompt(_conversionSettings, chunked: true), "System", new Dictionary<string, string>
        {
            ["ChunkNumber"] = (chunk.ChunkIndex + 1).ToString(),
            ["TotalChunks"] = context.TotalChunks.ToString()
        }));

        var chunkSection = context.TotalChunks <= 1 ? "ChunkSingle"
            : chunk.ChunkIndex == 0 ? "ChunkFirst"
            : chunk.ChunkIndex == context.TotalChunks - 1 ? "ChunkLast"
            : "ChunkMiddle";
        sb.AppendLine(PromptLoader.LoadSectionValidated(
            "ChunkAwareJavaConverter", chunkSection, new Dictionary<string, string>()));

        // Add context from previous chunks
        if (context.PreviousSignatures.Any())
        {
            var items = string.Join(
                Environment.NewLine,
                context.PreviousSignatures.Take(20).Select(sig => $"  - {sig.TargetSignature}"));
            sb.AppendLine();
            sb.AppendLine(PromptLoader.LoadSectionValidated(
                "ChunkAwareJavaConverter", "PreviousSignatures", new Dictionary<string, string>
                {
                    ["Items"] = items
                }));
        }

        if (!string.IsNullOrWhiteSpace(context.PreviousChunkTail))
        {
            sb.AppendLine();
            sb.AppendLine(PromptLoader.LoadSectionValidated(
                "ChunkAwareJavaConverter", "PreviousChunkTail", new Dictionary<string, string>
                {
                    ["Code"] = context.PreviousChunkTail
                }));
        }

        if (context.PreviousVariables.Any())
        {
            var items = string.Join(
                Environment.NewLine,
                context.PreviousVariables.Take(30)
                    .Select(variable => $"  - {variable.TargetType} {variable.TargetName}"));
            sb.AppendLine();
            sb.AppendLine(PromptLoader.LoadSectionValidated(
                "ChunkAwareJavaConverter", "PreviousVariables", new Dictionary<string, string>
                {
                    ["Items"] = items
                }));
        }

        return sb.ToString();
    }

    private async Task<string> BuildChunkAwareUserPromptAsync(ChunkResult chunk, ChunkContext context)
    {
        var semanticUnitsContext = chunk.SemanticUnitNames.Any()
            ? PromptLoader.LoadSectionValidated("ChunkAwareJavaConverter", "SemanticUnits", new Dictionary<string, string>
            {
                ["Items"] = string.Join(
                    Environment.NewLine,
                    chunk.SemanticUnitNames.Select(unit => $"  - {unit}"))
            })
            : string.Empty;

        var forwardReferencesContext = context.PendingForwardReferences.Any()
            ? PromptLoader.LoadSectionValidated("ChunkAwareJavaConverter", "ForwardReferences", new Dictionary<string, string>
            {
                ["Items"] = string.Join(
                    Environment.NewLine,
                    context.PendingForwardReferences.Take(10).Select(reference => $"  - {reference.TargetMethod}"))
            })
            : string.Empty;

        // Inject business logic context from reverse engineering when available
        var businessLogic = BusinessLogicReuse.Find(_businessLogicExtracts, chunk.SourceFile);
        var businessLogicContext = businessLogic is null
            ? string.Empty
            : PromptLoader.LoadSectionValidated("ChunkAwareJavaConverter", "BusinessLogic", new Dictionary<string, string>
            {
                ["BusinessLogic"] = FormatBusinessLogicContext(businessLogic)
            });

        // REKT structural context + shared-types registry (opt-in via ENABLE_REKT_CONTEXT).
        var structuralContextBuilder = new StringBuilder();
        await RektPromptInjector.InjectAsync(
            structuralContextBuilder, "Java", chunk.SourceFile ?? "(unknown)",
            "ChunkAwareJavaConverter", _runId, Logger, SourceDirectory, RepositoryRoot,
            verifiedDraftContext: Settings?.ConversionSettings.DependencyMode == "draft",
            javaFramework: JavaGeneration.Framework(_conversionSettings));

        return PromptLoader.LoadSectionValidated("ChunkAwareJavaConverter", "User", new Dictionary<string, string>
        {
            ["StartLine"] = chunk.StartLine.ToString(),
            ["EndLine"] = chunk.EndLine.ToString(),
            ["CobolContent"] = SanitizeCobolContent(chunk.Content ?? string.Empty),
            ["SemanticUnitsContext"] = semanticUnitsContext,
            ["ForwardReferencesContext"] = forwardReferencesContext,
            ["BusinessLogicContext"] = businessLogicContext,
            ["StructuralContext"] = structuralContextBuilder.ToString()
        });
    }

    // A reply the chunk protocol cannot read (prose around a code fence) is not usable either.
    private bool IsUsableChunkReply(string reply, bool opensType)
    {
        try
        {
            return ConversionOutputGuard.IsUsableChunk(ToJavaCode(reply), "package ", "class ", "Java", opensType, out _);
        }
        catch (InvalidDataException)
        {
            return false;
        }
    }

    private string ToJavaCode(string reply) => GeneratedCodeEntities.DecodeInCode(ExtractJavaCode(reply));

    private string ExtractJavaCode(string input)
    {
        return ChunkOutputProtocol.ReadResponse(input, "java");
    }

    private List<MethodSignature> ExtractDefinedMethods(string javaCode)
    {
        var methods = new List<MethodSignature>();
        if (string.IsNullOrWhiteSpace(javaCode)) return methods;

        var lines = javaCode.Split('\n');
        foreach (var line in lines)
        {
            var trimmed = line.Trim();
            if ((trimmed.StartsWith("public ") || trimmed.StartsWith("private ") ||
                 trimmed.StartsWith("protected ") || trimmed.StartsWith("void ")) &&
                trimmed.Contains("(") && !trimmed.Contains("=") && !trimmed.Contains("new "))
            {
                var parenClose = trimmed.IndexOf(')');
                if (parenClose > 0)
                {
                    var signature = trimmed.Substring(0, parenClose + 1);
                    methods.Add(new MethodSignature
                    {
                        TargetSignature = signature,
                        TargetMethodName = ExtractMethodName(signature)
                    });
                }
            }
        }
        return methods;
    }

    private string ExtractMethodName(string signature)
    {
        var parenIndex = signature.IndexOf('(');
        if (parenIndex <= 0) return string.Empty;

        var beforeParen = signature.Substring(0, parenIndex).Trim();
        var parts = beforeParen.Split(' ', StringSplitOptions.RemoveEmptyEntries);
        return parts.Length > 0 ? parts[^1] : string.Empty;
    }

    private string SanitizeCobolContent(string cobolContent)
    {
        if (string.IsNullOrEmpty(cobolContent)) return cobolContent;

        var sanitizationMap = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase)
        {
            {"FEJL", "ERROR_CODE"},
            {"FEJLMELD", "ERROR_MSG"},
            {"FEJL-", "ERROR_"},
            {"KALD", "CALL_OP"},
            {"MEDD-TEKST", "MSG_TEXT"},
        };

        string sanitizedContent = cobolContent;
        foreach (var (original, replacement) in sanitizationMap)
        {
            if (sanitizedContent.Contains(original))
                sanitizedContent = sanitizedContent.Replace(original, replacement);
        }
        return sanitizedContent;
    }
}
