using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Helpers;

/// <summary>
/// The prompt size a whole-program conversion may use with the configured converter model.
///
/// The window is <see cref="AISettings.ContextWindowSize"/> when set (AZURE_OPENAI_CONTEXT_WINDOW_SIZE),
/// otherwise <see cref="ModelCapabilities.ContextWindowSize"/> for the model family. It is treated as
/// the most the provider accepts for prompt + requested output, so the output reserve and a safety
/// margin for the chars-per-token estimate are taken off before comparing with a prompt estimate.
/// </summary>
public sealed class ContextWindowBudget
{
    /// <summary>Share of the window kept free because prompt tokens are estimated, not counted.</summary>
    public const double SafetyMargin = 0.10;

    public int ContextWindowTokens { get; }
    public int ReservedOutputTokens { get; }
    public string ModelId { get; }

    /// <summary>"ContextWindowSize setting" or "model capabilities (family)".</summary>
    public string Source { get; }

    public ContextWindowBudget(int contextWindowTokens, int reservedOutputTokens, string modelId, string source)
    {
        ContextWindowTokens = Math.Max(0, contextWindowTokens);
        ReservedOutputTokens = Math.Max(0, reservedOutputTokens);
        ModelId = modelId;
        Source = source;
    }

    public int MaxPromptTokens =>
        Math.Max(0, (int)(ContextWindowTokens * (1 - SafetyMargin)) - ReservedOutputTokens);

    public bool Fits(int estimatedPromptTokens) => estimatedPromptTokens <= MaxPromptTokens;

    public const string ConfiguredSource = "ContextWindowSize setting";

    // The prompt size the window takes once the output is reserved, without the routing margin.
    public int SendLimitTokens => Math.Max(0, ContextWindowTokens - ReservedOutputTokens);

    // Stopping a call must not refuse a prompt the provider accepts. Family windows are conservative guesses
    // (gpt-6.x deployments take more), so only a configured window can stop a call, and only when the
    // estimate is over the send limit by more than the estimate margin.
    public bool CertainlyTooLarge(int estimatedPromptTokens) =>
        Source == ConfiguredSource && ContextWindowTokens > 0
        && estimatedPromptTokens > SendLimitTokens * (1 + SafetyMargin);

    /// <summary>Budget for the converter model; <paramref name="modelId"/> defaults to the configured converter.</summary>
    public static ContextWindowBudget For(AppSettings? settings, string? modelId = null)
    {
        var model = !string.IsNullOrWhiteSpace(modelId)
            ? modelId
            : settings?.AISettings.ResolveJavaConverterModelId() ?? string.Empty;
        var caps = ModelCapabilities.Detect(model);

        var configured = settings?.AISettings.ContextWindowSize;
        var (window, source) = configured is > 0
            ? (configured.Value, ConfiguredSource)
            : (caps.ContextWindowSize, $"model capabilities ({caps.Family})");

        var reserve = caps.DefaultMaxOutputTokens;
        if (settings?.ModelProfile is { MaxOutputTokens: > 0 } profile)
            reserve = reserve > 0 ? Math.Min(reserve, profile.MaxOutputTokens) : profile.MaxOutputTokens;

        return new ContextWindowBudget(window, reserve, model, source);
    }

    public static int EstimateTokens(params string?[] promptParts) =>
        promptParts.Sum(part => TokenHelper.EstimateTokens(part ?? string.Empty));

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
    public string DescribeReroute(string programName, int promptTokens, string stage) =>
        $"📐 Context budget: {programName} needs ~{promptTokens:N0} prompt tokens ({stage}) but {ModelId} allows " +
        $"{MaxPromptTokens:N0} ({ContextWindowTokens:N0}-token window from {Source}, minus {ReservedOutputTokens:N0} " +
        $"reserved output and a {SafetyMargin:P0} margin) → chunked conversion";
}
