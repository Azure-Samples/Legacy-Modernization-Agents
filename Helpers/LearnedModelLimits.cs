using System.Collections.Concurrent;
using System.Text.Json;

namespace CobolToQuarkusMigration.Helpers;

// Prompt limits a provider stated when it rejected a prompt as too large ("limit 272000"), per provider
// and model. They hold for the rest of the process and are kept in output/.metrics/model-limits.json so
// later runs start with them. ContextWindowBudget prefers a configured size, then these, then the family
// default.
public static class LearnedModelLimits
{
    public const string FileName = "model-limits.json";

    private static readonly JsonSerializerOptions Json = new() { WriteIndented = true };

    // One table per store file, so runs (and tests) under different repository roots stay apart.
    private static readonly ConcurrentDictionary<string, Store> Stores = new(StringComparer.Ordinal);

    private sealed class Store
    {
        public readonly object Gate = new();
        public Dictionary<string, int> Limits = new(StringComparer.OrdinalIgnoreCase);
    }

    public static string StorePath() =>
        Path.Combine(RepositoryRootLocator.ConfiguredOrCurrentDirectory(), "output", ".metrics", FileName);

    public static int? Get(string provider, string modelId)
    {
        if (string.IsNullOrWhiteSpace(modelId)) return null;
        var store = Current();
        lock (store.Gate)
            return store.Limits.TryGetValue(Key(provider, modelId), out var limit) ? limit : null;
    }

    // The latest stated limit wins: a provider can raise a model's limit between runs.
    public static void Record(string provider, string modelId, int limitTokens)
    {
        if (string.IsNullOrWhiteSpace(modelId) || limitTokens <= 0) return;
        var path = StorePath();
        var store = Current(path);
        lock (store.Gate)
        {
            if (store.Limits.TryGetValue(Key(provider, modelId), out var known) && known == limitTokens) return;
            store.Limits[Key(provider, modelId)] = limitTokens;
            // Like the metrics files, only a run writes to output/; a limit learned outside one still holds in memory.
            if (MetricsSink.CurrentRunId is null) return;
            try
            {
                Directory.CreateDirectory(Path.GetDirectoryName(path)!);
                var temp = path + ".tmp";
                File.WriteAllText(temp, JsonSerializer.Serialize(store.Limits, Json));
                File.Move(temp, path, overwrite: true);
            }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException)
            {
                Console.Error.WriteLine($"[LearnedModelLimits] Could not save {FileName}: {ex.Message}");
            }
        }
    }

    // Forgets what this process learned, so the next lookup reads the file again (a new process, in tests).
    internal static void ForgetLoaded() => Stores.Clear();

    private static string Key(string provider, string modelId) => $"{provider}|{modelId}";

    private static Store Current(string? path = null) =>
        Stores.GetOrAdd(Path.GetFullPath(path ?? StorePath()), Load);

    private static Store Load(string path)
    {
        var store = new Store();
        try
        {
            if (File.Exists(path)
                && JsonSerializer.Deserialize<Dictionary<string, int>>(File.ReadAllText(path)) is { } saved)
                foreach (var (key, limit) in saved)
                    if (limit > 0) store.Limits[key] = limit;
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException)
        {
            Console.Error.WriteLine($"[LearnedModelLimits] Ignoring unreadable {FileName}: {ex.Message}");
        }
        return store;
    }
}
