using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Helpers;

// The prompt size a model call may use with the configured converter model.
//
// The limit is the provider's input limit: the most prompt tokens it accepts, with the output not
// counted against it. It comes from AISettings.ContextWindowSize when set (AZURE_OPENAI_CONTEXT_WINDOW_SIZE),
// then from a limit the provider stated in an earlier rejection (LearnedModelLimits), otherwise from
// ModelCapabilities.ContextWindowSize for the model family. Routing keeps a margin for the
// chars-per-token estimate below it.
public sealed class ContextWindowBudget
{
    // Share of the limit kept free because prompt tokens are estimated, not counted.
    public const double SafetyMargin = 0.10;

    // The input limit in tokens.
    public int ContextWindowTokens { get; }
    public string ModelId { get; }

    // "ContextWindowSize setting", "limit stated by <provider>" or "model capabilities (family)".
    public string Source { get; }

    public ContextWindowBudget(int contextWindowTokens, string modelId, string source)
    {
        ContextWindowTokens = Math.Max(0, contextWindowTokens);
        ModelId = modelId;
        Source = source;
    }

    public int MaxPromptTokens => Math.Max(0, (int)(ContextWindowTokens * (1 - SafetyMargin)));

    public bool Fits(int estimatedPromptTokens) => estimatedPromptTokens <= MaxPromptTokens;

    public const string ConfiguredSource = "ContextWindowSize setting";
    public const string LearnedSourcePrefix = "limit stated by ";

    // Set by the operator or stated by the provider, as opposed to a family guess.
    public bool IsKnownLimit => Source == ConfiguredSource || Source.StartsWith(LearnedSourcePrefix, StringComparison.Ordinal);

    // The input limit itself, without the routing margin.
    public int SendLimitTokens => ContextWindowTokens;

    // Stopping a call must not refuse a prompt the provider accepts. Family limits are conservative guesses
    // (gpt-6.x deployments take more), so only a configured or provider-stated limit can stop a call, and
    // only when the estimate is over it by more than the estimate margin.
    public bool CertainlyTooLarge(int estimatedPromptTokens) =>
        IsKnownLimit && ContextWindowTokens > 0
        && estimatedPromptTokens > SendLimitTokens * (1 + SafetyMargin);

    // Budget for the converter model; modelId defaults to the configured converter, provider to the one
    // the settings select (as AgentBase names it).
    public static ContextWindowBudget For(AppSettings? settings, string? modelId = null, string? provider = null)
    {
        var model = !string.IsNullOrWhiteSpace(modelId)
            ? modelId
            : settings?.AISettings.ResolveJavaConverterModelId() ?? string.Empty;
        var caps = ModelCapabilities.Detect(model);
        provider ??= ProviderFor(settings);

        var configured = settings?.AISettings.ContextWindowSize;
        if (configured is > 0)
            return new ContextWindowBudget(configured.Value, model, ConfiguredSource);
        if (LearnedModelLimits.Get(provider, model) is { } learned)
            return new ContextWindowBudget(learned, model, LearnedSourcePrefix + provider);
        return new ContextWindowBudget(caps.ContextWindowSize, model, $"model capabilities ({caps.Family})");
    }

    public static string ProviderFor(AppSettings? settings) =>
        settings?.AISettings.ServiceType?.StartsWith("GitHubCopilot", StringComparison.OrdinalIgnoreCase) == true
            ? "GitHub Copilot"
            : "Azure OpenAI";

    // Code and data names tokenise denser than prose: one repair prompt of 950,281 chars the provider
    // counted as 292,525 tokens (3.25 chars per token). TokenHelper's 3.5 still paces rate limits.
    public const double CharsPerToken = 3.25;

    public static int EstimateTokens(params string?[] promptParts) =>
        (int)Math.Ceiling(promptParts.Sum(part => (long)(part?.Length ?? 0)) / CharsPerToken);

    /// <summary>
    /// Chunk sizes that keep each chunk's prompt inside the budget, or null when chunking is off or
    /// splitting the source cannot help because the rest of the prompt alone does not fit.
    /// </summary>
    /// <param name="promptTokens">Whole-program prompt estimate; pass the source estimate when the rest is not known yet.</param>
    public ChunkingSettings? ChunkingFor(ChunkingSettings baseSettings, int lineCount, int sourceTokens, int promptTokens)
    {
        if (!baseSettings.EnableChunking || lineCount < 2)
            return null;

        // Half of what is left after the shared context goes to the chunk source; the other half
        // covers overlap lines and the signatures carried over from earlier chunks.
        var sharedContextTokens = Math.Max(0, promptTokens - sourceTokens);
        var sourceTokensPerChunk = (MaxPromptTokens - sharedContextTokens) / 2;
        if (sourceTokensPerChunk <= 0)
            return null;

        var parts = Math.Max(2, (int)Math.Ceiling(sourceTokens / (double)sourceTokensPerChunk));
        var linesPerChunk = Math.Max(1, (int)Math.Ceiling(lineCount / (double)parts));

        var tuned = baseSettings.Clone();
        tuned.MaxLinesPerChunk = Math.Min(baseSettings.MaxLinesPerChunk, linesPerChunk);
        tuned.MaxTokensPerChunk = Math.Min(baseSettings.MaxTokensPerChunk, sourceTokensPerChunk);
        tuned.OverlapLines = Math.Min(baseSettings.OverlapLines, tuned.MaxLinesPerChunk / 5);
        return tuned;
    }

    /// <summary>One log line for a program sent to chunked conversion; names the program, never its source.</summary>
    public string DescribeReroute(string programName, int promptTokens, string stage) => string.Create(
        System.Globalization.CultureInfo.InvariantCulture,
        $"📐 Context budget: {programName} needs ~{promptTokens:N0} prompt tokens ({stage}) but {ModelId} allows {MaxPromptTokens:N0} ({ContextWindowTokens:N0}-token input limit from {Source}, minus a {SafetyMargin:P0} margin) → chunked conversion");
}
