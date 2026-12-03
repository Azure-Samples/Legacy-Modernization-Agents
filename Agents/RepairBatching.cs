using System.Globalization;

namespace CobolToQuarkusMigration.Agents;

// One part of a repair that was split because the whole request does not fit the model.
// Keys name the gaps (parity) or error groups (compile) this part covers.
public sealed record RepairBatch(int Number, int Count, IReadOnlyList<string> Keys)
{
    public string Label => string.Create(CultureInfo.InvariantCulture, $"batch {Number}/{Count}");
}

// Thrown before any model call when a parity repair must be split. The caller runs the batches
// one at a time and checks each one; TooLarge lists gaps that do not fit even alone.
public sealed class RepairBatchesRequiredException(
    IReadOnlyList<IReadOnlyList<string>> batches, IReadOnlyList<string> tooLarge, string reason)
    : Exception($"repair split into {batches.Count} batch(es): {reason}")
{
    public IReadOnlyList<IReadOnlyList<string>> Batches { get; } = batches;
    public IReadOnlyList<string> TooLarge { get; } = tooLarge;
    public string Reason { get; } = reason;
}

internal static class RepairBatchPlanner
{
    public const int DefaultMaxBatches = 6;
    public const string MaxBatchesVariable = "PARITY_REPAIR_MAX_BATCHES";

    public static int MaxBatchesFromEnvironment()
    {
        var raw = Environment.GetEnvironmentVariable(MaxBatchesVariable);
        if (string.IsNullOrWhiteSpace(raw)) return DefaultMaxBatches;
        if (!int.TryParse(raw, NumberStyles.Integer, CultureInfo.InvariantCulture, out var value) || value < 1)
            throw new InvalidOperationException($"{MaxBatchesVariable} must be a positive integer.");
        return value;
    }

    // Greedy, in the given order: a batch grows while its prompt fits and leaves nothing out. A single item
    // that leaves something out still goes alone; one that does not fit at all is too large. Items past
    // maxBatches are left for the next round.
    public static (List<List<T>> Batches, List<T> TooLarge) Plan<T>(
        IReadOnlyList<T> items, Func<IReadOnlyList<T>, (int Tokens, bool LeftOut)> measure, int maxPromptTokens,
        int maxBatches)
    {
        var batches = new List<List<T>>();
        var tooLarge = new List<T>();
        var current = new List<T>();
        foreach (var item in items)
        {
            if (current.Count > 0)
            {
                var (tokens, leftOut) = measure([.. current, item]);
                if (tokens <= maxPromptTokens && !leftOut)
                {
                    current.Add(item);
                    continue;
                }
                batches.Add(current);
                current = [];
            }
            if (batches.Count >= maxBatches) break;
            if (measure([item]).Tokens <= maxPromptTokens) current.Add(item);
            else tooLarge.Add(item);
        }
        if (current.Count > 0 && batches.Count < maxBatches) batches.Add(current);
        return (batches, tooLarge);
    }
}
