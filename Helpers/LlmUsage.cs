using Microsoft.Extensions.AI;

namespace CobolToQuarkusMigration.Helpers;

// Usage as the provider reported it for one request. Every field is null when the provider did not
// report it; nothing here is estimated from text length.
public sealed record LlmUsage(
    long? InputTokens,
    long? OutputTokens,
    long? CacheReadTokens,
    long? CacheWriteTokens,
    long? ReasoningTokens,
    double? Cost,
    long? NanoAiu)
{
    // UsageDetails.AdditionalCounts only holds integers, so the Copilot multiplier travels in millionths.
    public const string CacheWriteTokensKey = "CacheWriteTokens";
    public const string CopilotCostMicrosKey = "CopilotCostMicros";
    public const string CopilotNanoAiuKey = "CopilotNanoAiu";

    public static LlmUsage From(UsageDetails? usage) => new(
        usage?.InputTokenCount,
        usage?.OutputTokenCount,
        usage?.CachedInputTokenCount,
        Additional(usage, CacheWriteTokensKey),
        usage?.ReasoningTokenCount,
        Additional(usage, CopilotCostMicrosKey) is { } micros ? micros / 1_000_000d : null,
        Additional(usage, CopilotNanoAiuKey));

    private static long? Additional(UsageDetails? usage, string key) =>
        usage?.AdditionalCounts is { } counts && counts.TryGetValue(key, out var value) ? value : null;
}
