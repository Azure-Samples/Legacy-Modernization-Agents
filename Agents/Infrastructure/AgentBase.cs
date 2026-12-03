using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using System.Collections.Concurrent;
using System.Text;
using System.Text.RegularExpressions;

using AIChatMessage = Microsoft.Extensions.AI.ChatMessage;

namespace CobolToQuarkusMigration.Agents.Infrastructure;

/// <summary>
/// Base class for all agents supporting both Responses API (for codex models) and Chat Completions API (for chat models).
/// Provides common functionality for chat completions, error handling, and fallback logic.
/// </summary>
public abstract class AgentBase
{
    protected readonly IChatClient? ChatClient;
    protected readonly ResponsesApiClient? ResponsesClient;
    protected readonly ILogger Logger;
    protected readonly string ModelId;
    protected readonly EnhancedLogger? EnhancedLogger;
    protected readonly ChatLogger? ChatLogger;
    protected readonly IRateLimiter? RateLimiter;
    protected readonly AppSettings? Settings;
    protected readonly bool UseResponsesApi;
    public string? SourceDirectory { get; set; }
    public string? RepositoryRoot { get; set; }

    protected abstract string AgentName { get; }

    // Re-chunking splits the COBOL in the prompt and stitches two code halves; agents whose answer is not code opt out.
    protected virtual bool AllowsAdaptiveRechunk => true;

    // Keyed by context identifier because one agent instance converts several files concurrently.
    private readonly ConcurrentDictionary<string, bool> _endedNormally = new(StringComparer.Ordinal);

    // True only when the provider said the model stopped on its own; unknown counts as false.
    protected bool ProviderReportedNormalEnd(string contextIdentifier) =>
        _endedNormally.TryGetValue(contextIdentifier, out var ended) && ended;

    protected string ProviderName =>
        ChatClient is CopilotChatClient ? "GitHub Copilot" : "Azure OpenAI";

    // Used when the reply declares no package or namespace (a diagnostic placeholder, or no reply
    // at all). A shared catch-all puts a program and a copybook with the same stem in one place,
    // where the second write is rejected as a collision and the whole run is lost.
    protected string AssignedNamespace(CobolFile file, string targetLanguage)
    {
        if (file.IsCopybook || SourceTypeRegistry.IsCopybook(file.FileName))
            return ConversionNamespacePolicy.ForSharedTypes(targetLanguage);

        string? relative = null;
        if (!string.IsNullOrWhiteSpace(SourceDirectory) && Path.IsPathRooted(file.FilePath))
        {
            var root = Path.IsPathRooted(SourceDirectory)
                ? SourceDirectory
                : Path.Combine(RepositoryRoot ?? Directory.GetCurrentDirectory(), SourceDirectory);
            var candidate = SourcePathHelper.RelativeToSource(file.FilePath, Path.GetFullPath(root));
            if (!candidate.StartsWith("../", StringComparison.Ordinal)) relative = candidate;
        }
        return ConversionNamespacePolicy.ForProgram(targetLanguage, relative);
    }

    /// <summary>Detected capabilities of the configured model (family, reasoning strategy, etc.).</summary>
    protected ModelCapabilities Capabilities { get; }

    /// <summary>The model profile controlling reasoning effort tiers and token limits.</summary>
    protected ModelProfileSettings Profile { get; }

    // Reasoning tier fixed by the caller of ExecuteWithFallbackAsync; null keeps the complexity-based tier.
    private static readonly AsyncLocal<string?> FixedReasoningTier = new();

    // Pre-compiled config-driven indicator regexes (built at construction)
    private readonly List<(Regex regex, int weight)> _compiledIndicators;

    /// <summary>
    /// Initializes a new instance using Chat Completions API (for chat models like gpt-5.1-chat).
    /// </summary>
    protected AgentBase(
        IChatClient chatClient,
        ILogger logger,
        string modelId,
        EnhancedLogger? enhancedLogger = null,
        ChatLogger? chatLogger = null,
        IRateLimiter? rateLimiter = null,
        AppSettings? settings = null)
    {
        ChatClient = chatClient ?? throw new ArgumentNullException(nameof(chatClient));
        Logger = logger ?? throw new ArgumentNullException(nameof(logger));
        ModelId = modelId ?? throw new ArgumentNullException(nameof(modelId));
        EnhancedLogger = enhancedLogger;
        ChatLogger = chatLogger;
        Settings = settings;
        UseResponsesApi = false;
        Capabilities = ModelCapabilities.Detect(modelId);
        Profile = settings?.ModelProfile ?? new ModelProfileSettings();
        ContentAwareReasoning.ClampProfileToModel(Profile, Capabilities);
        // The Responses API client limits itself; the chat path shares one limiter per provider and model.
        RateLimiter = rateLimiter ?? LlmRateLimiter.Shared(
            $"chat|{ProviderName}|{modelId}", Profile,
            settings?.ChunkingSettings?.RateLimitSafetyFactor ?? 0.90, logger);
        _compiledIndicators = ContentAwareReasoning.CompileIndicators(Profile);

        logger.LogInformation(
            "[{Agent}] IChatClient path: model={Model}, family={Family}, reasoning={Reasoning}",
            GetType().Name, modelId, Capabilities.Family, Capabilities.Reasoning);
    }

    /// <summary>
    /// Initializes a new instance using Responses API (for codex models like gpt-5.1-codex-mini).
    /// </summary>
    protected AgentBase(
        ResponsesApiClient responsesClient,
        ILogger logger,
        string modelId,
        EnhancedLogger? enhancedLogger = null,
        ChatLogger? chatLogger = null,
        IRateLimiter? rateLimiter = null,
        AppSettings? settings = null)
    {
        ResponsesClient = responsesClient ?? throw new ArgumentNullException(nameof(responsesClient));
        Logger = logger ?? throw new ArgumentNullException(nameof(logger));
        ModelId = modelId ?? throw new ArgumentNullException(nameof(modelId));
        EnhancedLogger = enhancedLogger;
        ChatLogger = chatLogger;
        RateLimiter = rateLimiter;
        Settings = settings;
        UseResponsesApi = true;
        Capabilities = ModelCapabilities.Detect(modelId);
        Profile = responsesClient.Profile;
        _compiledIndicators = ContentAwareReasoning.CompileIndicators(Profile);
    }

    /// <summary>
    /// Executes a chat completion with the specified prompts.
    /// Automatically selects the appropriate API based on how the agent was initialized.
    /// </summary>
    protected async Task<string> ExecuteChatCompletionAsync(
        string systemPrompt,
        string userPrompt,
        string contextIdentifier)
    {
        var estimatedInputTokens = TokenHelper.EstimateTokens(systemPrompt + userPrompt);
        var cancellationToken = AiLoopEvents.CancellationToken;
        cancellationToken.ThrowIfCancellationRequested();
        ThrowIfPromptCannotFit(systemPrompt, userPrompt, contextIdentifier);
        using var reservation = RateLimiter is null ? null : await RateLimiter.AcquireAsync(estimatedInputTokens, cancellationToken);

        Logger.LogDebug("[{Agent}] Executing {ApiType} for {Context}",
            AgentName, UseResponsesApi ? "Responses API" : "Chat Completions API", contextIdentifier);

        // Log the request
        EnhancedLogger?.LogBehindTheScenes("API_CALL", UseResponsesApi ? "ResponsesAPI" : "ChatCompletion",
            $"Calling {ProviderName} for {contextIdentifier}", AgentName);

        var stopwatch = System.Diagnostics.Stopwatch.StartNew();
        var requestId = AiLoopEvents.RequestStarted(AgentName, ProviderName, ModelId, contextIdentifier, systemPrompt, userPrompt);
        ChatLogger?.LogUserMessage(AgentName, contextIdentifier, userPrompt, systemPrompt, requestId);
        long? inputTokens = null, outputTokens = null;
        UsageDetails? usage = null;
        int? requestedOutputTokens = null;
        var outcomeRecorded = false;
        try
        {
            string responseText;

            if (UseResponsesApi && ResponsesClient != null)
            {
                // Use Responses API for codex models with auto-optimized token settings
                responseText = await ResponsesClient.GetResponseAutoAsync(systemPrompt, userPrompt, cancellationToken,
                    reported => (usage, inputTokens, outputTokens) = (reported, reported.InputTokenCount, reported.OutputTokenCount),
                    FixedReasoningTier.Value);
                _endedNormally.TryRemove(contextIdentifier, out _);
            }
            else if (ChatClient != null)
            {
                // Use Chat Completions API with content-aware token/reasoning optimization
                var (maxTokens, reasoningEffort) = CalculateTokenSettings(systemPrompt, userPrompt);
                requestedOutputTokens = maxTokens;

                var messages = new List<AIChatMessage>
                {
                    new AIChatMessage(ChatRole.System, systemPrompt),
                    new AIChatMessage(ChatRole.User, userPrompt)
                };

                var options = new ChatOptions
                {
                    ModelId = ModelId,
                    MaxOutputTokens = maxTokens
                };

                // Apply model-specific reasoning options
                ApplyModelSpecificOptions(options, reasoningEffort, maxTokens);

                var response = await ChatClient.GetResponseAsync(messages, options, cancellationToken);
                responseText = ExtractResponseText(response);
                inputTokens = response.Usage?.InputTokenCount;
                outputTokens = response.Usage?.OutputTokenCount;
                usage = response.Usage;

                // ── Truncation detection ──
                DetectTruncation(response, responseText, maxTokens, reasoningEffort, contextIdentifier);
                _endedNormally[contextIdentifier] = response.FinishReason == ChatFinishReason.Stop;
            }
            else
            {
                throw new InvalidOperationException("No API client configured");
            }

            AiLoopEvents.Call(AgentName, ProviderName, ModelId, contextIdentifier, stopwatch.ElapsedMilliseconds,
                true, systemPrompt.Length + userPrompt.Length, responseText.Length, inputTokens, outputTokens, null, requestId,
                usage: usage);
            outcomeRecorded = true;
            reservation?.Commit((int)((inputTokens ?? estimatedInputTokens) + (outputTokens ?? TokenHelper.EstimateTokens(responseText))));
            ChatLogger?.LogAIResponse(AgentName, contextIdentifier, responseText, requestId: requestId);
            EnhancedLogger?.LogBehindTheScenes("API_RESPONSE", UseResponsesApi ? "ResponsesAPI" : "ChatCompletion",
                $"Received {responseText.Length} chars from {ProviderName}", AgentName);
            return responseText;
        }
        catch (Exception ex)
        {
            if (LlmErrorClassifier.IsRateLimit(ex))
                RateLimiter?.NoteRateLimitResponse(LlmErrorClassifier.GetRetryAfter(ex) ?? LlmErrorClassifier.DefaultRateLimitCooldown);
            var tooLarge = !outcomeRecorded && LlmErrorClassifier.IsPromptTooLarge(ex);
            if (!outcomeRecorded)
                AiLoopEvents.Call(AgentName, ProviderName, ModelId, contextIdentifier, stopwatch.ElapsedMilliseconds,
                    false, systemPrompt.Length + userPrompt.Length, 0, inputTokens, outputTokens,
                    ex.GetType().Name, requestId, ex is OperationCanceledException, usage,
                    tooLarge ? AiLoopEvents.PromptTooLargeReason : null);
            if (tooLarge)
                throw ProviderRejectedPrompt(ex, estimatedInputTokens, requestedOutputTokens);
            Logger.LogError(ex, "[{Agent}] Error executing {ApiType} for {Context}",
                AgentName, UseResponsesApi ? "Responses API" : "Chat Completions", contextIdentifier);
            throw;
        }
    }

    // Only an operator-set or provider-stated limit can stop a call here; see ContextWindowBudget.CertainlyTooLarge.
    private void ThrowIfPromptCannotFit(string systemPrompt, string userPrompt, string contextIdentifier)
    {
        var budget = PromptBudget();
        var estimated = ContextWindowBudget.EstimateTokens(systemPrompt, userPrompt);
        if (!budget.CertainlyTooLarge(estimated)) return;
        AiLoopEvents.CallSkipped(AgentName, ProviderName, ModelId, contextIdentifier, AiLoopEvents.PromptTooLargeReason,
            estimated, budget.SendLimitTokens, systemPrompt.Length + userPrompt.Length);
        throw new PromptTooLargeException(ModelId, estimated, budget.SendLimitTokens, tokensEstimated: true,
            sentToProvider: false);
    }

    // The prompt budget for this agent's provider and model, including limits learned from earlier rejections.
    protected ContextWindowBudget PromptBudget() => ContextWindowBudget.For(Settings, ModelId, ProviderName);

    private PromptTooLargeException ProviderRejectedPrompt(Exception ex, int estimatedTokens, int? requestedOutputTokens)
    {
        var (tokens, limit) = LlmErrorClassifier.PromptTooLargeSize(ex);
        if (LlmErrorClassifier.StatedPromptLimit(ex, requestedOutputTokens) is { } promptLimit)
        {
            LearnedModelLimits.Record(ProviderName, ModelId, promptLimit);
            Logger.LogWarning("[{Agent}] {Provider} stated a {Limit:N0}-token prompt limit for {Model}; using it from now on",
                AgentName, ProviderName, promptLimit, ModelId);
        }
        return new PromptTooLargeException(ModelId, tokens ?? estimatedTokens, limit, tokensEstimated: tokens is null,
            sentToProvider: true, ex);
    }

    private async Task<string> ExecuteEscalationAsync(string systemPrompt, string userPrompt, string context,
        int maxTokens, string effort)
    {
        var estimated = TokenHelper.EstimateTokens(systemPrompt + userPrompt);
        var cancellationToken = AiLoopEvents.CancellationToken;
        cancellationToken.ThrowIfCancellationRequested();
        using var reservation = RateLimiter is null ? null : await RateLimiter.AcquireAsync(estimated, cancellationToken);
        var requestId = AiLoopEvents.RequestStarted(AgentName, ProviderName, ModelId, context, systemPrompt, userPrompt);
        ChatLogger?.LogUserMessage(AgentName, context, userPrompt, systemPrompt, requestId);
        var stopwatch = System.Diagnostics.Stopwatch.StartNew();
        long? input = null, output = null;
        UsageDetails? usage = null;
        var outcomeRecorded = false;
        try
        {
            string text;
            if (UseResponsesApi && ResponsesClient is not null)
            {
                text = await ResponsesClient.GetResponseAsync(systemPrompt, userPrompt, maxTokens, effort, cancellationToken,
                    reported => (usage, input, output) = (reported, reported.InputTokenCount, reported.OutputTokenCount));
                _endedNormally.TryRemove(context, out _);
            }
            else
            {
                var options = new ChatOptions { ModelId = ModelId, MaxOutputTokens = maxTokens };
                ApplyModelSpecificOptions(options, effort, maxTokens);
                var response = await ChatClient!.GetResponseAsync(
                    [new AIChatMessage(ChatRole.System, systemPrompt), new AIChatMessage(ChatRole.User, userPrompt)], options,
                    cancellationToken);
                text = ExtractResponseText(response);
                input = response.Usage?.InputTokenCount;
                output = response.Usage?.OutputTokenCount;
                usage = response.Usage;
                DetectTruncation(response, text, maxTokens, effort, context);
                _endedNormally[context] = response.FinishReason == ChatFinishReason.Stop;
            }
            AiLoopEvents.Call(AgentName, ProviderName, ModelId, context, stopwatch.ElapsedMilliseconds, true,
                systemPrompt.Length + userPrompt.Length, text.Length, input, output, null, requestId, usage: usage);
            outcomeRecorded = true;
            reservation?.Commit((int)((input ?? estimated) + (output ?? TokenHelper.EstimateTokens(text))));
            ChatLogger?.LogAIResponse(AgentName, context, text, requestId: requestId);
            return text;
        }
        catch (Exception ex)
        {
            if (LlmErrorClassifier.IsRateLimit(ex))
                RateLimiter?.NoteRateLimitResponse(LlmErrorClassifier.GetRetryAfter(ex) ?? LlmErrorClassifier.DefaultRateLimitCooldown);
            var tooLarge = !outcomeRecorded && LlmErrorClassifier.IsPromptTooLarge(ex);
            if (!outcomeRecorded)
                AiLoopEvents.Call(AgentName, ProviderName, ModelId, context, stopwatch.ElapsedMilliseconds, false,
                    systemPrompt.Length + userPrompt.Length, 0, input, output, ex.GetType().Name, requestId,
                    ex is OperationCanceledException, usage, tooLarge ? AiLoopEvents.PromptTooLargeReason : null);
            if (tooLarge)
                throw ProviderRejectedPrompt(ex, estimated, maxTokens);
            throw;
        }
    }

    /// <summary>
    /// Checks an assembled whole-program prompt against the model's context budget. When it does not fit
    /// and chunking can help, logs one re-route line and converts the program through
    /// <paramref name="chunkedFallback"/>. Rerouted is false when the prompt fits or no chunked path is
    /// available, in which case the caller sends the prompt as before.
    /// </summary>
    protected async Task<(bool Rerouted, CodeFile? File)> TryConvertOverBudgetInChunksAsync(
        CobolFile cobolFile,
        string systemPrompt,
        string userPrompt,
        Func<CobolFile, ChunkingSettings, Task<CodeFile?>>? chunkedFallback)
    {
        var budget = PromptBudget();
        var promptTokens = ContextWindowBudget.EstimateTokens(systemPrompt, userPrompt);
        if (budget.Fits(promptTokens))
            return (false, null);

        var chunking = chunkedFallback is null
            ? null
            : budget.ChunkingFor(Settings?.ChunkingSettings ?? new ChunkingSettings(),
                cobolFile.Content.Split('\n').Length, ContextWindowBudget.EstimateTokens(cobolFile.Content), promptTokens);
        if (chunking is null)
        {
            Logger.LogWarning(
                "📐 Context budget: {File} needs ~{Prompt:N0} prompt tokens but {Model} allows {Max:N0}; no chunked path can fit it, sending it whole",
                cobolFile.FileName, promptTokens, budget.ModelId, budget.MaxPromptTokens);
            return (false, null);
        }

        Logger.LogInformation("{Reroute}", budget.DescribeReroute(cobolFile.FileName, promptTokens, "assembled prompt"));
        return (true, await chunkedFallback!(cobolFile, chunking));
    }

    /// <summary>
    /// Asks once more when the model declined to convert, quoting its reply back with the platform
    /// semantics it treated as missing. Returns the retry only when it is a conversion; otherwise the
    /// original reply, which then becomes the visible diagnostic stub.
    /// </summary>
    protected async Task<string> RetryIfModelDeclinedAsync(
        string systemPrompt, string userPrompt, string reply, string language, string contextIdentifier) =>
        (await RetryOnceIfDeclinedAsync(systemPrompt, userPrompt, reply, language, contextIdentifier,
            chunk: false, retryUnusable: true, ConversionOutputGuard.DeclaresType)).Reply;

    /// <summary>
    /// The chunk form of <see cref="RetryIfModelDeclinedAsync"/>. Only the chunk that opens the type
    /// (the first or only one) is asked again for a reply that <paramref name="isUsable"/> rejects; a
    /// later chunk legitimately holds only members, so it is asked again only when it states a refusal.
    /// The retry is accepted only when it states no refusal and passes <paramref name="isUsable"/>, the
    /// check the original reply faces. <c>DeclinedAgain</c> is true when a retry was not accepted.
    /// </summary>
    protected Task<(string Reply, bool DeclinedAgain)> RetryChunkIfModelDeclinedAsync(
        string systemPrompt, string userPrompt, string reply, string language, string contextIdentifier,
        bool opensType, Func<string, bool> isUsable) =>
        RetryOnceIfDeclinedAsync(systemPrompt, userPrompt, reply, language, contextIdentifier,
            chunk: true, retryUnusable: opensType, isUsable);

    private async Task<(string Reply, bool DeclinedAgain)> RetryOnceIfDeclinedAsync(
        string systemPrompt, string userPrompt, string reply, string language, string contextIdentifier,
        bool chunk, bool retryUnusable, Func<string, bool> isUsable)
    {
        // A reply cut off before its type declaration is truncated, not declined; continuation handles it.
        // An empty reply is a budget or provider failure, which the fallback path handles.
        if (!ConversionOutputGuard.StatesRefusal(reply)
            && !(retryUnusable && !string.IsNullOrWhiteSpace(reply) && !isUsable(reply)
                 && ProviderReportedNormalEnd(contextIdentifier)))
            return (reply, false);

        Logger.LogWarning("[{Agent}] {File}: the model declined to convert; asking once more", AgentName, contextIdentifier);
        var (retry, usedFallback, _) = await ExecuteWithFallbackAsync(
            systemPrompt, userPrompt + ConversionOutputGuard.RefusalRetryPrompt(language, reply, chunk), contextIdentifier);
        if (!usedFallback && !string.IsNullOrWhiteSpace(retry) && !ConversionOutputGuard.StatesRefusal(retry) && isUsable(retry))
        {
            Logger.LogInformation("[{Agent}] {File}: converted on the second request", AgentName, contextIdentifier);
            return (retry, false);
        }

        Logger.LogWarning("[{Agent}] {File}: the model declined again; keeping its reasons as a diagnostic stub",
            AgentName, contextIdentifier);
        return (reply, true);
    }

    /// <summary>
    /// Executes a chat completion with fallback handling for common errors.
    /// Returns a tuple of (response, usedFallback, fallbackReason).
    /// </summary>
    protected async Task<(string Response, bool UsedFallback, string? FallbackReason)> ExecuteWithFallbackAsync(
        string systemPrompt,
        string userPrompt,
        string contextIdentifier,
        int maxRetries = 3,
        string? reasoningTier = null,
        bool throwIfPromptTooLarge = false)
    {
        // Async-local, so it covers only this call even when one agent instance serves parallel calls.
        FixedReasoningTier.Value = reasoningTier;
        int attempt = 0;
        Exception? lastException = null;

        while (attempt < maxRetries)
        {
            attempt++;

            try
            {
                var response = await ExecuteChatCompletionAsync(systemPrompt, userPrompt, contextIdentifier);
                return (response, false, null);
            }
            catch (OperationCanceledException)
            {
                throw;
            }
            // The same prompt cannot fit on another attempt, so it is never retried.
            catch (PromptTooLargeException tooLarge)
            {
                Logger.LogWarning("[{Agent}] {Context} not retried: {Reason}{Where}", AgentName, contextIdentifier,
                    tooLarge.Message, tooLarge.SentToProvider ? " (rejected by the provider before the model ran)" : " (not sent)");
                AiLoopEvents.Fallback(AgentName, contextIdentifier, "prompt_too_large", tooLarge.Message);
                if (throwIfPromptTooLarge) throw;
                return (string.Empty, true, tooLarge.Message);
            }
            // ── Reasoning exhaustion catch (before transient error catch) ──
            catch (ReasoningExhaustionException rex) when (UseResponsesApi && ResponsesClient != null)
            {
                var profile = ResponsesClient.Profile;
                var maxExhaustionRetries = profile.ReasoningExhaustionMaxRetries;

                Logger.LogWarning(
                    "[{Agent}] Reasoning exhaustion for {Context}: {Message}",
                    AgentName, contextIdentifier, rex.Message);

                EnhancedLogger?.LogBehindTheScenes("REASONING_EXHAUSTION", "DETECTED",
                    $"max_output_tokens={rex.MaxOutputTokens}, reasoning={rex.ReasoningTokens}, " +
                    $"output={rex.ActualOutputTokens}, effort='{rex.ReasoningEffort}'", AgentName);

                // Escalation loop: increase tokens and promote reasoning effort
                var currentMaxTokens = rex.MaxOutputTokens;
                var currentEffort = rex.ReasoningEffort;

                for (int exhaustionRetry = 0; exhaustionRetry < maxExhaustionRetries; exhaustionRetry++)
                {
                    // Double the output tokens
                    currentMaxTokens = (int)(currentMaxTokens * profile.ReasoningExhaustionRetryMultiplier);
                    // Cap at profile maximum
                    currentMaxTokens = Math.Min(currentMaxTokens, profile.MaxOutputTokens);

                    // Promote reasoning effort: low → medium → high
                    if (currentEffort == profile.LowReasoningEffort && currentEffort != profile.MediumReasoningEffort)
                        currentEffort = profile.MediumReasoningEffort;
                    else if (currentEffort == profile.MediumReasoningEffort && currentEffort != profile.HighReasoningEffort)
                        currentEffort = profile.HighReasoningEffort;

                    // Thrash guard — if already at max tokens AND max effort, don't burn another API call
                    if (currentMaxTokens >= profile.MaxOutputTokens && currentEffort == profile.HighReasoningEffort)
                    {
                        Logger.LogError(
                            "[{Agent}] Thrash guard: already at max tokens ({Tokens}) and max effort ('{Effort}') " +
                            "for {Context}. Failing fast — further retries are hopeless.",
                            AgentName, currentMaxTokens, currentEffort, contextIdentifier);

                        EnhancedLogger?.LogBehindTheScenes("REASONING_EXHAUSTION", "THRASH_GUARD",
                            $"Stopped retrying: tokens={currentMaxTokens} (max), effort='{currentEffort}' (max)", AgentName);

                        break;
                    }

                    AiLoopEvents.Retry(AgentName, contextIdentifier, "reasoning_exhaustion", exhaustionRetry + 1);
                    Logger.LogInformation(
                        "[{Agent}] Reasoning exhaustion retry {Retry}/{MaxRetries} for {Context}: " +
                        "max_output_tokens={Tokens}, effort='{Effort}'",
                        AgentName, exhaustionRetry + 1, maxExhaustionRetries,
                        contextIdentifier, currentMaxTokens, currentEffort);

                    try
                    {
                        var retryResponse = await ExecuteEscalationAsync(
                            systemPrompt, userPrompt, contextIdentifier, currentMaxTokens, currentEffort);

                        EnhancedLogger?.LogBehindTheScenes("REASONING_EXHAUSTION_RECOVERED", "SUCCESS",
                            $"Recovered on retry {exhaustionRetry + 1} with tokens={currentMaxTokens}, effort='{currentEffort}'",
                            AgentName);

                        return (retryResponse, false, null);
                    }
                    catch (ReasoningExhaustionException)
                    {
                        // Still exhausted, continue escalation loop
                        Logger.LogWarning(
                            "[{Agent}] Still exhausted after retry {Retry} with tokens={Tokens}",
                            AgentName, exhaustionRetry + 1, currentMaxTokens);
                    }
                }

                // All exhaustion retries failed — try adaptive re-chunking
                Logger.LogWarning(
                    "[{Agent}] All {MaxRetries} reasoning exhaustion retries failed for {Context}. " +
                    "Attempting adaptive re-chunking…",
                    AgentName, maxExhaustionRetries, contextIdentifier);

                EnhancedLogger?.LogBehindTheScenes("ADAPTIVE_RECHUNK", "TRIGGERED",
                    $"Exhaustion retries exhausted for {contextIdentifier}. " +
                    "Splitting input at semantic boundary and re-processing.", AgentName);

                var rechunkResult = await TryAdaptiveRechunkAsync(
                    systemPrompt, userPrompt, contextIdentifier, currentMaxTokens, currentEffort);

                if (rechunkResult.HasValue)
                    return rechunkResult.Value;

                // Adaptive re-chunking also failed — give up
                Logger.LogError(
                    "[{Agent}] Adaptive re-chunking failed for {Context}. No further recovery possible.",
                    AgentName, contextIdentifier);

                AiLoopEvents.Fallback(AgentName, contextIdentifier, "reasoning_exhaustion", null);
                return (string.Empty, true,
                    $"Reasoning exhaustion: all {maxExhaustionRetries} escalation retries AND adaptive re-chunking failed");
            }
            // ── END Reasoning exhaustion ──
            // ── Output truncation catch (IChatClient path) ──
            catch (OutputTruncationException otex)
            {
                Logger.LogWarning(
                    "[{Agent}] Output truncated for {Context}: {Message}",
                    AgentName, contextIdentifier, otex.Message);

                EnhancedLogger?.LogBehindTheScenes("OUTPUT_TRUNCATION", "DETECTED",
                    $"max_output_tokens={otex.MaxOutputTokens}, output={otex.OutputCharCount} chars, " +
                    $"effort='{otex.ReasoningEffort}', signal='{otex.TruncationSignal}'", AgentName);

                // Escalation loop: increase tokens and promote reasoning effort
                var currentMaxTokens = otex.MaxOutputTokens;
                var currentEffort = otex.ReasoningEffort;
                var maxTruncRetries = Profile.ReasoningExhaustionMaxRetries;

                for (int truncRetry = 0; truncRetry < maxTruncRetries; truncRetry++)
                {
                    currentMaxTokens = (int)(currentMaxTokens * Profile.ReasoningExhaustionRetryMultiplier);
                    currentMaxTokens = Math.Min(currentMaxTokens, Profile.MaxOutputTokens);

                    // Promote reasoning effort
                    if (currentEffort == Profile.LowReasoningEffort && currentEffort != Profile.MediumReasoningEffort)
                        currentEffort = Profile.MediumReasoningEffort;
                    else if (currentEffort == Profile.MediumReasoningEffort && currentEffort != Profile.HighReasoningEffort)
                        currentEffort = Profile.HighReasoningEffort;

                    // Thrash guard
                    if (currentMaxTokens >= Profile.MaxOutputTokens && currentEffort == Profile.HighReasoningEffort)
                    {
                        Logger.LogError(
                            "[{Agent}] Thrash guard: already at max tokens ({Tokens}) and max effort ('{Effort}') " +
                            "for {Context}. Moving to adaptive re-chunking.",
                            AgentName, currentMaxTokens, currentEffort, contextIdentifier);
                        break;
                    }

                    AiLoopEvents.Retry(AgentName, contextIdentifier, "output_truncation", truncRetry + 1);
                    Logger.LogInformation(
                        "[{Agent}] Truncation retry {Retry}/{MaxRetries} for {Context}: " +
                        "max_output_tokens={Tokens}, effort='{Effort}'",
                        AgentName, truncRetry + 1, maxTruncRetries,
                        contextIdentifier, currentMaxTokens, currentEffort);

                    try
                    {
                        var retryText = await ExecuteEscalationAsync(
                            systemPrompt, userPrompt, contextIdentifier, currentMaxTokens, currentEffort);

                        EnhancedLogger?.LogBehindTheScenes("OUTPUT_TRUNCATION_RECOVERED", "SUCCESS",
                            $"Recovered on retry {truncRetry + 1} with tokens={currentMaxTokens}, effort='{currentEffort}'",
                            AgentName);

                        return (retryText, false, null);
                    }
                    catch (OutputTruncationException)
                    {
                        Logger.LogWarning(
                            "[{Agent}] Still truncated after retry {Retry} with tokens={Tokens}",
                            AgentName, truncRetry + 1, currentMaxTokens);
                    }
                }

                // All truncation retries failed — try adaptive re-chunking
                Logger.LogWarning(
                    "[{Agent}] All {MaxRetries} truncation retries failed for {Context}. " +
                    "Attempting adaptive re-chunking…",
                    AgentName, maxTruncRetries, contextIdentifier);

                EnhancedLogger?.LogBehindTheScenes("ADAPTIVE_RECHUNK", "TRIGGERED",
                    $"Truncation retries exhausted for {contextIdentifier}. " +
                    "Splitting input at semantic boundary and re-processing.", AgentName);

                var rechunkResult = await TryAdaptiveRechunkAsync(
                    systemPrompt, userPrompt, contextIdentifier, currentMaxTokens, currentEffort);

                if (rechunkResult.HasValue)
                    return rechunkResult.Value;

                Logger.LogError(
                    "[{Agent}] Adaptive re-chunking failed for {Context}. No further recovery possible.",
                    AgentName, contextIdentifier);

                AiLoopEvents.Fallback(AgentName, contextIdentifier, "output_truncation", null);
                return (string.Empty, true,
                    $"Output truncation: all {maxTruncRetries} escalation retries AND adaptive re-chunking failed");
            }
            // ── END Output truncation ──
            catch (Exception ex) when (IsRateLimitError(ex) && attempt < maxRetries)
            {
                lastException = ex;
                var retryAfter = LlmErrorClassifier.GetRetryAfter(ex);
                var maxWait = TimeSpan.FromSeconds(Profile.RateLimitMaxWaitSeconds);
                if (LlmErrorClassifier.RateLimitDelay(attempt, retryAfter, maxWait) is not { } delay)
                {
                    var reason = $"Rate limited: provider asked to wait {retryAfter!.Value.TotalSeconds:F0}s, over the {maxWait.TotalSeconds:F0}s limit (ModelProfile.RateLimitMaxWaitSeconds)";
                    Logger.LogWarning("[{Agent}] {Reason} for {Context}", AgentName, reason, contextIdentifier);
                    AiLoopEvents.Fallback(AgentName, contextIdentifier, "rate_limit", reason);
                    return (string.Empty, true, reason);
                }
                AiLoopEvents.Retry(AgentName, contextIdentifier, "rate_limit", attempt);

                Logger.LogWarning(
                    "[{Agent}] Rate limited on attempt {Attempt}/{MaxRetries} for {Context}. Retrying in {Delay:F0}s ({Source})",
                    AgentName, attempt, maxRetries, contextIdentifier, delay.TotalSeconds,
                    retryAfter is null ? "back-off" : "Retry-After");

                EnhancedLogger?.LogBehindTheScenes("RATE_LIMIT", "THROTTLED",
                    $"Rate limited, waiting {delay.TotalSeconds:F0}s before retry");

                await Task.Delay(delay, AiLoopEvents.CancellationToken);
            }
            catch (Exception ex) when (IsTransientError(ex) && attempt < maxRetries)
            {
                lastException = ex;
                var delay = LlmErrorClassifier.TransientDelay(attempt);
                AiLoopEvents.Retry(AgentName, contextIdentifier, "transient_error", attempt);

                Logger.LogWarning(
                    "[{Agent}] Transient error on attempt {Attempt}/{MaxRetries} for {Context}. Retrying in {Delay}s. Error: {Error}",
                    AgentName, attempt, maxRetries, contextIdentifier, delay.TotalSeconds, ex.Message);

                EnhancedLogger?.LogBehindTheScenes("RETRY", "TRANSIENT_ERROR",
                    $"Retry {attempt}/{maxRetries} for {contextIdentifier}: {ex.Message}");

                await Task.Delay(delay, AiLoopEvents.CancellationToken);
            }
            catch (Exception ex) when (IsContentFilterError(ex))
            {
                Logger.LogWarning(
                    "[{Agent}] Content filter triggered for {Context}: {Error}",
                    AgentName, contextIdentifier, ex.Message);

                EnhancedLogger?.LogBehindTheScenes("CONTENT_FILTER", "BLOCKED",
                    $"Content filter blocked request for {contextIdentifier}: {ex.Message}");

                AiLoopEvents.Fallback(AgentName, contextIdentifier, "content_filter", ex.Message);
                return (string.Empty, true, $"Content filter: {ex.Message}");
            }
            catch (Exception ex)
            {
                // Non-retryable error
                Logger.LogError(ex,
                    "[{Agent}] Non-retryable error for {Context}: {Error}",
                    AgentName, contextIdentifier, ex.Message);

                AiLoopEvents.Fallback(AgentName, contextIdentifier, "non_retryable_error", ex.Message);
                return (string.Empty, true, ex.Message);
            }
        }

        // All retries exhausted
        var finalReason = $"Max retries ({maxRetries}) exhausted. Last error: {lastException?.Message}";
        Logger.LogError("[{Agent}] {Reason}", AgentName, finalReason);
        AiLoopEvents.Fallback(AgentName, contextIdentifier, "retries_exhausted", lastException?.Message);

        return (string.Empty, true, finalReason);
    }

    /// <summary>
    /// Extracts the text content from a chat response.
    /// </summary>
    protected string ExtractResponseText(ChatResponse response)
    {
        if (response == null)
            return string.Empty;

        // The ChatResponse has a Messages property for multi-turn, 
        // or we can look at the last message
        var sb = new StringBuilder();

        // Get assistant messages
        foreach (var message in response.Messages)
        {
            if (message.Role == ChatRole.Assistant)
            {
                if (message.Text != null)
                {
                    sb.Append(message.Text);
                }
                else if (message.Contents != null)
                {
                    foreach (var content in message.Contents)
                    {
                        if (content is TextContent textContent)
                        {
                            sb.Append(textContent.Text);
                        }
                    }
                }
            }
        }

        return sb.ToString();
    }

    /// <summary>
    /// Determines if an exception represents a transient error that can be retried.
    /// </summary>
    protected virtual bool IsTransientError(Exception ex) => LlmErrorClassifier.IsTransient(ex);

    /// <summary>
    /// Determines if an exception represents a content filter error.
    /// </summary>
    protected virtual bool IsContentFilterError(Exception ex) => LlmErrorClassifier.IsContentFilter(ex);

    /// <summary>
    /// Determines if an exception represents a rate limit error.
    /// </summary>
    protected virtual bool IsRateLimitError(Exception ex) => LlmErrorClassifier.IsRateLimit(ex);

    /// <summary>
    /// Builds a detailed error message for logging.
    /// </summary>
    protected string BuildDetailedErrorMessage(Exception ex, string context)
    {
        var sb = new StringBuilder();
        sb.AppendLine($"Error in {AgentName} for {context}:");
        sb.AppendLine($"  Message: {ex.Message}");
        sb.AppendLine($"  Type: {ex.GetType().FullName}");

        if (ex.InnerException != null)
        {
            sb.AppendLine($"  Inner: {ex.InnerException.Message}");
        }

        return sb.ToString();
    }

    // =========================================================================
    // Adaptive Re-Chunking — splits input on OUTPUT exhaustion
    // =========================================================================

    /// <summary>
    /// Number of overlap lines to include between re-chunked halves for context continuity.
    /// </summary>
    private const int RechunkOverlapLines = 50;

    /// <summary>
    /// Regex that matches COBOL semantic boundaries: DIVISIONs, SECTIONs, and paragraph headers.
    /// Paragraph headers are identified as lines that start in Area A (cols 8-11) and end with a period.
    /// </summary>
    private static readonly Regex CobolBoundaryRegex = new(
        @"^\s{0,3}\S.*\b(DIVISION|SECTION)\b|^\s{7}\S[\w-]+\.\s*$",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    /// <summary>
    /// Attempts adaptive re-chunking when reasoning exhaustion retries are exhausted.
    /// Splits the COBOL source inside the user prompt into two halves at a semantic boundary,
    /// processes each half independently, and merges the results.
    /// </summary>
    /// <returns>A merged result tuple, or null if re-chunking is not applicable or fails.</returns>
    private async Task<(string Response, bool UsedFallback, string? FallbackReason)?> TryAdaptiveRechunkAsync(
        string systemPrompt,
        string userPrompt,
        string contextIdentifier,
        int maxOutputTokens,
        string reasoningEffort)
    {
        if (!AllowsAdaptiveRechunk)
        {
            Logger.LogWarning("[{Agent}] Adaptive re-chunking skipped: this agent's answer is not code.", AgentName);
            return null;
        }

        // Step 1 — Extract COBOL source from user prompt
        var (cobolContent, beforeCobol, afterCobol) = ExtractCobolFromPrompt(userPrompt);

        if (string.IsNullOrWhiteSpace(cobolContent))
        {
            Logger.LogWarning("[{Agent}] Adaptive re-chunking skipped: no COBOL content found in user prompt.",
                AgentName);
            return null;
        }

        var cobolLines = cobolContent.Split('\n');
        if (cobolLines.Length < 20)
        {
            Logger.LogWarning(
                "[{Agent}] Adaptive re-chunking skipped: COBOL content too small ({Lines} lines) to split.",
                AgentName, cobolLines.Length);
            return null;
        }

        // Step 2 — Find best semantic split point near the midpoint
        var splitLine = FindSemanticSplitPoint(cobolLines);

        Logger.LogInformation(
            "[{Agent}] Adaptive re-chunking: splitting {TotalLines} lines at line {SplitLine} for {Context}",
            AgentName, cobolLines.Length, splitLine, contextIdentifier);

        EnhancedLogger?.LogBehindTheScenes("ADAPTIVE_RECHUNK", "SPLITTING",
            $"Total lines={cobolLines.Length}, split at line {splitLine} " +
            $"(first half={splitLine}, second half={cobolLines.Length - splitLine})",
            AgentName);

        // Step 3 — Build two halves with overlap
        var overlapStart = Math.Max(0, splitLine - RechunkOverlapLines);
        var firstHalf = string.Join("\n", cobolLines.Take(splitLine));
        var secondHalf = string.Join("\n", cobolLines.Skip(overlapStart));

        // Step 4 — Build prompts for each half
        var firstUserPrompt = RebuildUserPrompt(beforeCobol, firstHalf, afterCobol,
            chunkLabel: $"PART 1 of 2 (lines 1-{splitLine})");
        var secondUserPrompt = RebuildUserPrompt(beforeCobol, secondHalf, afterCobol,
            chunkLabel: $"PART 2 of 2 (lines {overlapStart + 1}-{cobolLines.Length})");

        var firstSystemPrompt = systemPrompt + @"

ADAPTIVE RE-CHUNK INSTRUCTIONS (PART 1 of 2):
- You are processing the FIRST half of a file that was too large for a single pass.
- Output ALL converted code for this portion — do NOT abbreviate or summarize.
- Do NOT close the class — the second part will continue from where you stop.
- End with a comment: // --- END OF PART 1 ---";

        var secondSystemPrompt = systemPrompt + @"

ADAPTIVE RE-CHUNK INSTRUCTIONS (PART 2 of 2):
- You are processing the SECOND half of a file that was continued from a previous part.
- The first ~" + RechunkOverlapLines + @" lines overlap with Part 1 to provide context continuity.
- Do NOT re-convert code that was already converted — skip the overlap region's logic.
- Continue from where Part 1 left off.
- Output ALL converted code for this portion — do NOT abbreviate or summarize.
- End with a comment: // --- END OF PART 2 ---";

        // Step 5 — Process both halves (sequentially to respect rate limits)
        string? firstResponse = null;
        string? secondResponse = null;

        try
        {
            Logger.LogInformation("[{Agent}] Re-chunk: processing Part 1 of 2 for {Context}…",
                AgentName, contextIdentifier);

            firstResponse = UseResponsesApi && ResponsesClient != null
                ? await ExecuteEscalationAsync(firstSystemPrompt, firstUserPrompt,
                    $"{contextIdentifier} [rechunk-part-1]", maxOutputTokens, reasoningEffort)
                : await ExecuteChatCompletionAsync(firstSystemPrompt, firstUserPrompt,
                    $"{contextIdentifier} [rechunk-part-1]");

        }
        catch (OperationCanceledException)
        {
            // Preserve cancellation semantics for callers.
            throw;
        }
        catch (Exception ex) when (ex is not OperationCanceledException)
        {
            Logger.LogError(ex, "[{Agent}] Re-chunk Part 1 failed for {Context}: {Error}",
                AgentName, contextIdentifier, ex.Message);
            return null;
        }

        try
        {
            Logger.LogInformation("[{Agent}] Re-chunk: processing Part 2 of 2 for {Context}…",
                AgentName, contextIdentifier);

            secondResponse = UseResponsesApi && ResponsesClient != null
                ? await ExecuteEscalationAsync(secondSystemPrompt, secondUserPrompt,
                    $"{contextIdentifier} [rechunk-part-2]", maxOutputTokens, reasoningEffort)
                : await ExecuteChatCompletionAsync(secondSystemPrompt, secondUserPrompt,
                    $"{contextIdentifier} [rechunk-part-2]");

        }
        catch (OperationCanceledException)
        {
            // Preserve cancellation semantics for callers.
            throw;
        }
        catch (Exception ex) when (ex is not OperationCanceledException)
        {
            Logger.LogError(ex, "[{Agent}] Re-chunk Part 2 failed for {Context}: {Error}",
                AgentName, contextIdentifier, ex.Message);

            // Part 1 succeeded but Part 2 failed — return partial result with warning
            if (!string.IsNullOrWhiteSpace(firstResponse))
            {
                Logger.LogWarning(
                    "[{Agent}] Returning partial result (Part 1 only) for {Context}.",
                    AgentName, contextIdentifier);
                return (firstResponse, false,
                    "Adaptive re-chunking: Part 2 failed, returning partial Part 1 result");
            }
            return null;
        }

        // Step 6 — Merge and validate
        var merged = MergeAndValidateChunkOutputs(firstResponse, secondResponse, contextIdentifier);

        EnhancedLogger?.LogBehindTheScenes("ADAPTIVE_RECHUNK", "SUCCESS",
            $"Merged {firstResponse.Length + secondResponse.Length} chars " +
            $"from 2 parts into {merged.Length} chars for {contextIdentifier}",
            AgentName);

        Logger.LogInformation(
            "[{Agent}] Adaptive re-chunking succeeded for {Context}: " +
            "Part 1={Part1Len} chars + Part 2={Part2Len} chars → Merged={MergedLen} chars",
            AgentName, contextIdentifier, firstResponse.Length, secondResponse.Length, merged.Length);

        return (merged, false, null);
    }

    /// <summary>
    /// Extracts COBOL source code from the user prompt.
    /// Looks for content between ```cobol markers, or falls back to the entire prompt.
    /// Returns (cobolContent, textBeforeCobol, textAfterCobol).
    /// </summary>
    private static (string CobolContent, string Before, string After) ExtractCobolFromPrompt(string userPrompt)
    {
        // Look for ```cobol ... ``` markers
        var cobolStart = userPrompt.IndexOf("```cobol", StringComparison.OrdinalIgnoreCase);
        if (cobolStart >= 0)
        {
            var contentStart = userPrompt.IndexOf('\n', cobolStart);
            if (contentStart < 0) contentStart = cobolStart + 8;
            else contentStart++; // skip the newline

            var contentEnd = userPrompt.IndexOf("```", contentStart);
            if (contentEnd < 0) contentEnd = userPrompt.Length;

            var before = userPrompt[..cobolStart];
            var cobol = userPrompt[contentStart..contentEnd];
            var afterStart = Math.Min(contentEnd + 3, userPrompt.Length);
            var after = userPrompt[afterStart..];

            return (cobol.Trim(), before, after);
        }

        // No markers found — check for generic code block
        var genericStart = userPrompt.IndexOf("```", StringComparison.Ordinal);
        if (genericStart >= 0)
        {
            var contentStartGeneric = userPrompt.IndexOf('\n', genericStart);
            if (contentStartGeneric < 0) contentStartGeneric = genericStart + 3;
            else contentStartGeneric++;

            var contentEndGeneric = userPrompt.IndexOf("```", contentStartGeneric);
            if (contentEndGeneric < 0) contentEndGeneric = userPrompt.Length;

            var before = userPrompt[..genericStart];
            var cobol = userPrompt[contentStartGeneric..contentEndGeneric];
            var afterStart = Math.Min(contentEndGeneric + 3, userPrompt.Length);
            var after = userPrompt[afterStart..];

            return (cobol.Trim(), before, after);
        }

        // No code block at all — cannot safely split
        return (string.Empty, userPrompt, string.Empty);
    }

    /// <summary>
    /// Finds the best line index at which to split COBOL content.
    /// Prefers DIVISION or SECTION boundaries near the midpoint.
    /// Falls back to paragraph boundaries, then to the raw midpoint.
    /// </summary>
    private static int FindSemanticSplitPoint(string[] lines)
    {
        var midpoint = lines.Length / 2;
        var searchRadius = lines.Length / 4; // look within ±25% of midpoint

        int bestDivisionLine = -1;
        int bestDivisionDistance = int.MaxValue;
        int bestSectionLine = -1;
        int bestSectionDistance = int.MaxValue;
        int bestParagraphLine = -1;
        int bestParagraphDistance = int.MaxValue;

        var rangeStart = Math.Max(10, midpoint - searchRadius);  // don't split in first 10 lines
        var rangeEnd = Math.Min(lines.Length - 10, midpoint + searchRadius); // don't split in last 10 lines

        for (int i = rangeStart; i < rangeEnd; i++)
        {
            var line = lines[i];
            if (string.IsNullOrWhiteSpace(line)) continue;

            var distance = Math.Abs(i - midpoint);

            // Check for DIVISION boundary (highest priority)
            if (Regex.IsMatch(line, @"\bDIVISION\b", RegexOptions.IgnoreCase) && distance < bestDivisionDistance)
            {
                bestDivisionLine = i;
                bestDivisionDistance = distance;
            }
            // Check for SECTION boundary
            else if (Regex.IsMatch(line, @"\bSECTION\b", RegexOptions.IgnoreCase) && distance < bestSectionDistance)
            {
                bestSectionLine = i;
                bestSectionDistance = distance;
            }
            // Check for paragraph boundary (starts in Area A, ends with period)
            else if (CobolBoundaryRegex.IsMatch(line) && distance < bestParagraphDistance)
            {
                bestParagraphLine = i;
                bestParagraphDistance = distance;
            }
        }

        // Return best available boundary, preferring divisions > sections > paragraphs > midpoint
        if (bestDivisionLine >= 0) return bestDivisionLine;
        if (bestSectionLine >= 0) return bestSectionLine;
        if (bestParagraphLine >= 0) return bestParagraphLine;

        return midpoint;
    }

    /// <summary>
    /// Rebuilds the user prompt with a different COBOL content portion and a chunk label.
    /// </summary>
    private static string RebuildUserPrompt(string before, string cobolContent, string after, string chunkLabel)
    {
        var sb = new StringBuilder();

        if (!string.IsNullOrWhiteSpace(before))
            sb.Append(before);

        sb.AppendLine($"[{chunkLabel}]");
        sb.AppendLine("```cobol");
        sb.AppendLine(cobolContent);
        sb.AppendLine("```");

        if (!string.IsNullOrWhiteSpace(after))
            sb.Append(after);

        return sb.ToString();
    }

    /// <summary>
    /// Merges the output from two re-chunked parts and validates that no content was truncated.
    /// Removes part-boundary markers, deduplicates overlap regions, and checks for truncation signals.
    /// </summary>
    private string MergeAndValidateChunkOutputs(string part1, string part2, string contextIdentifier)
    {
        // Clean up part boundary markers
        part1 = Regex.Replace(part1, @"//\s*-+\s*END OF PART 1\s*-+", "", RegexOptions.IgnoreCase).TrimEnd();
        part2 = Regex.Replace(part2, @"//\s*-+\s*END OF PART 2\s*-+", "", RegexOptions.IgnoreCase).TrimEnd();

        // Remove duplicate package/import declarations from part 2 (they belong in part 1 only)
        var part2Lines = part2.Split('\n').ToList();
        var cleanedPart2Lines = new List<string>();
        var seenPackageOrImport = false;

        for (int idx = 0; idx < part2Lines.Count; idx++)
        {
            var line = part2Lines[idx];
            var trimmed = line.TrimStart();

            // Skip package declarations and import statements at the top of part 2
            // (these would have been generated by part 1 already)
            if (!seenPackageOrImport &&
                (trimmed.StartsWith("package ") || trimmed.StartsWith("import ") ||
                 trimmed.StartsWith("using ") || string.IsNullOrWhiteSpace(trimmed)))
            {
                if (trimmed.StartsWith("package ") || trimmed.StartsWith("import ") || trimmed.StartsWith("using "))
                    seenPackageOrImport = true;
                continue;
            }

            // Also skip duplicate class declarations
            if (!seenPackageOrImport && (trimmed.StartsWith("public class ") || trimmed.StartsWith("public final class ")))
            {
                seenPackageOrImport = true;
                continue;
            }

            cleanedPart2Lines.Add(line);

            // Once we hit actual code, stop filtering and add all remaining lines
            if (!string.IsNullOrWhiteSpace(trimmed) &&
                !trimmed.StartsWith("package ") && !trimmed.StartsWith("import ") && !trimmed.StartsWith("using "))
            {
                cleanedPart2Lines.AddRange(part2Lines.Skip(idx + 1));
                break;
            }
        }

        var mergedPart2 = string.Join("\n", cleanedPart2Lines).TrimStart();

        // Merge with a clear separator comment
        var merged = part1 + "\n\n" +
                     "    // ── Adaptive re-chunk boundary ──────────────────────\n\n" +
                     mergedPart2;

        // Validate: check for common truncation signals
        var truncationPatterns = new[]
        {
            @"//\s*\.\.\.\s*(remaining|rest|continue|more|etc)",
            @"//\s*TODO:?\s*(implement|add|complete|remaining)",
            @"//\s*(omitted|truncated|abbreviated|skipped)",
            @"\.\.\.\s*$"  // trailing ellipsis
        };

        var truncationWarnings = new List<string>();
        foreach (var pattern in truncationPatterns)
        {
            var matches = Regex.Matches(merged, pattern, RegexOptions.IgnoreCase | RegexOptions.Multiline);
            foreach (Match match in matches)
            {
                truncationWarnings.Add(match.Value.Trim());
            }
        }

        if (truncationWarnings.Count > 0)
        {
            Logger.LogWarning(
                "[{Agent}] ⚠️ Truncation signals detected in merged output for {Context}: {Signals}",
                AgentName, contextIdentifier, string.Join("; ", truncationWarnings.Take(5)));

            EnhancedLogger?.LogBehindTheScenes("ADAPTIVE_RECHUNK", "TRUNCATION_WARNING",
                $"Detected {truncationWarnings.Count} potential truncation signal(s) in merged output: " +
                string.Join("; ", truncationWarnings.Take(5)),
                AgentName);
        }
        else
        {
            Logger.LogInformation(
                "[{Agent}] ✅ No truncation signals detected in merged output for {Context}.",
                AgentName, contextIdentifier);
        }

        return merged;
    }

    /// <summary>
    /// Formats a <see cref="BusinessLogic"/> object as a concise text block suitable for injection
    /// into AI conversion prompts. Shared by all converter agents.
    /// </summary>
    /// <param name="businessLogic">The business logic extracted during reverse engineering.</param>
    /// <returns>A formatted string describing the business logic context.</returns>
    protected static string FormatBusinessLogicContext(BusinessLogic businessLogic)
    {
        if (string.IsNullOrWhiteSpace(businessLogic.BusinessPurpose)
            && businessLogic.BusinessRules.Count == 0
            && businessLogic.Features.Count == 0
            && businessLogic.UserStories.Count == 0)
        {
            return string.Empty;
        }

        var sb = new StringBuilder();
        if (!string.IsNullOrWhiteSpace(businessLogic.BusinessPurpose))
        {
            sb.AppendLine($"Purpose: {businessLogic.BusinessPurpose}");
        }
        if (businessLogic.BusinessRules.Count > 0)
        {
            sb.AppendLine("Business Rules:");
            foreach (var rule in businessLogic.BusinessRules)
            {
                sb.AppendLine($"- {rule.Description}");
                if (!string.IsNullOrWhiteSpace(rule.Condition))
                    sb.AppendLine($"  Condition: {rule.Condition}");
                if (!string.IsNullOrWhiteSpace(rule.Action))
                    sb.AppendLine($"  Action: {rule.Action}");
            }
        }
        if (businessLogic.Features.Count > 0)
        {
            sb.AppendLine("Features:");
            foreach (var feature in businessLogic.Features)
            {
                sb.AppendLine($"- {feature.Name}: {feature.Description}");
            }
        }
        if (businessLogic.UserStories.Count > 0)
        {
            sb.AppendLine("Feature Descriptions:");
            foreach (var story in businessLogic.UserStories)
            {
                sb.AppendLine($"- {story.Title}: {story.Action}");
            }
        }
        sb.AppendLine();
        return sb.ToString();
    }

    // ═══════════════════════════════════════════════════════════════════════
    // THREE-TIER CONTENT-AWARE REASONING — delegates to ContentAwareReasoning
    // ═══════════════════════════════════════════════════════════════════════

    /// <summary>
    /// Calculates optimal max_output_tokens and reasoning effort based on content complexity.
    /// </summary>
    protected (int maxOutputTokens, string reasoningEffort) CalculateTokenSettings(
        string systemPrompt,
        string userPrompt)
    {
        var fixedTier = FixedReasoningTier.Value;
        var (maxOutputTokens, reasoningEffort) = ContentAwareReasoning.CalculateTokenSettings(
            systemPrompt, userPrompt, Profile, Capabilities, _compiledIndicators, fixedTier);

        var cobolSource = ContentAwareReasoning.ExtractCobolSourceFromPrompt(userPrompt);
        var measuredScore = ContentAwareReasoning.CalculateComplexityScore(cobolSource, Profile, _compiledIndicators);
        var complexityScore = ContentAwareReasoning.ApplyFixedTier(measuredScore, fixedTier, Profile);
        var inputTokens = ContentAwareReasoning.EstimateTokens(systemPrompt) + ContentAwareReasoning.EstimateTokens(userPrompt);

        Logger.LogInformation(
            "[{Agent}] Token settings ({Model}/{Family}): Input ~{Input}, complexity={Score} → {Tier} " +
            "(effort='{Effort}', multiplier={Mult:F1}×), max_output_tokens={MaxOutput}",
            AgentName, ModelId, Capabilities.Family, inputTokens, measuredScore,
            (complexityScore >= Profile.HighThreshold ? "HIGH" :
            complexityScore >= Profile.MediumThreshold ? "MEDIUM" : "LOW") + (fixedTier is null ? "" : " (fixed)"),
            reasoningEffort,
            complexityScore >= Profile.HighThreshold ? Profile.HighMultiplier :
            complexityScore >= Profile.MediumThreshold ? Profile.MediumMultiplier : Profile.LowMultiplier,
            maxOutputTokens);

        return (maxOutputTokens, reasoningEffort);
    }

    /// <summary>
    /// Applies model-specific reasoning options to ChatOptions based on detected capabilities.
    /// </summary>
    private void ApplyModelSpecificOptions(ChatOptions options, string reasoningEffort, int maxOutputTokens)
    {
        ContentAwareReasoning.ApplyModelSpecificOptions(options, reasoningEffort, maxOutputTokens, Capabilities);

        if (Capabilities.Reasoning == ReasoningStrategy.ThinkingBudget)
        {
            Logger.LogInformation(
                "[{Agent}] Claude thinking budget: {Budget} tokens (effort: {Effort})",
                AgentName, ContentAwareReasoning.CalculateThinkingBudget(maxOutputTokens, reasoningEffort), reasoningEffort);
        }
        else if (Capabilities.Reasoning == ReasoningStrategy.EffortBased)
        {
            Logger.LogInformation(
                "[{Agent}] Reasoning effort: '{Effort}' for {Model}",
                AgentName, reasoningEffort, ModelId);
        }
    }

    // ═══════════════════════════════════════════════════════════════════════
    // OUTPUT TRUNCATION DETECTION — delegates to ContentAwareReasoning
    // ═══════════════════════════════════════════════════════════════════════

    /// <summary>
    /// Checks a ChatResponse for truncation via FinishReason and text-based signals.
    /// Throws <see cref="OutputTruncationException"/> if truncation is detected.
    /// </summary>
    private void DetectTruncation(
        ChatResponse response,
        string responseText,
        int maxOutputTokens,
        string reasoningEffort,
        string contextIdentifier)
    {
        try
        {
            ContentAwareReasoning.DetectTruncation(response, responseText, maxOutputTokens, reasoningEffort, contextIdentifier);
        }
        catch (OutputTruncationException otex)
        {
            Logger.LogWarning(
                "[{Agent}] {Signal} for {Context} — output truncated at {Tokens} max_output_tokens",
                AgentName, otex.TruncationSignal, contextIdentifier, maxOutputTokens);
            throw;
        }
    }
}
