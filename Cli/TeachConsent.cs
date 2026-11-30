using System.Text.Json;
using System.Text.Json.Nodes;

namespace CobolToQuarkusMigration.Cli;

// The person's one-time agreement that an automatic teach-parser run may send pseudonymised excerpts from these estates
// to this endpoint without asking per group. Kept locally (Config/ is git-ignored). Another folder, other contents or
// another endpoint asks again; 'teach-parser forget' withdraws it.
public sealed class TeachConsent(string path)
{
    public const string DefaultPath = "Config/starforge-teach-consent.local.json";

    public string FilePath => path;

    public bool Covers(IReadOnlyList<string> roots, TeachAiEndpoint ai)
    {
        var agreed = Load();
        return roots.Count > 0 && roots.All(r => agreed.Any(e => Same(e, Key(r), Contents(r), ai)));
    }

    public void Give(IReadOnlyList<string> roots, TeachAiEndpoint ai)
    {
        var agreed = Load();
        foreach (var root in roots.Where(r => !agreed.Any(e => Same(e, Key(r), Contents(r), ai))))
        {
            agreed.Add(new JsonObject
            {
                ["folder"] = Key(root),
                ["contents"] = new JsonArray(Contents(root).Select(c => (JsonNode?)c).ToArray()),
                ["service"] = ai.Service,
                ["endpoint"] = ai.Endpoint,
                ["agreedAt"] = DateTime.UtcNow.ToString("yyyy-MM-ddTHH:mm:ssZ", System.Globalization.CultureInfo.InvariantCulture),
            });
        }

        var dir = Path.GetDirectoryName(Path.GetFullPath(path));
        if (!string.IsNullOrEmpty(dir))
        {
            Directory.CreateDirectory(dir);
        }

        var doc = new JsonObject { ["schemaVersion"] = 2, ["agreed"] = new JsonArray(agreed.Select(e => e.DeepClone()).ToArray()) };
        File.WriteAllText(path, doc.ToJsonString(new JsonSerializerOptions { WriteIndented = true }) + "\n");
    }

    public bool Forget()
    {
        if (!File.Exists(path))
        {
            return false;
        }

        File.Delete(path);
        return true;
    }

    private static bool Same(JsonObject e, string folder, IReadOnlyList<string> contents, TeachAiEndpoint ai)
        => Str(e, "folder") == folder && Str(e, "service") == ai.Service && Str(e, "endpoint") == ai.Endpoint
            && e["contents"] is JsonArray agreed && agreed.Select(c => c is JsonValue v && v.TryGetValue<string>(out var s) ? s : null)
                .SequenceEqual(contents);

    // A single estate is parsed from source/ itself, so the path alone would let another estate copied there inherit
    // the agreement. Its top-level folders (and whether loose files sit beside them) tell the estates apart.
    private static List<string> Contents(string root)
    {
        var full = Path.GetFullPath(root);
        if (!Directory.Exists(full))
        {
            return [];
        }

        static bool Visible(string path) => !Path.GetFileName(path).StartsWith('.');
        var contents = Directory.EnumerateDirectories(full).Where(Visible).Select(d => Path.GetFileName(d) + "/")
            .Order(StringComparer.Ordinal).ToList();
        if (Directory.EnumerateFiles(full).Any(Visible))
        {
            contents.Add("(top-level files)");
        }

        return contents;
    }

    private static string Key(string root) => Path.GetFullPath(root).TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);

    private static string? Str(JsonObject e, string name) => e[name] is JsonValue v && v.TryGetValue<string>(out var s) ? s : null;

    // An unreadable file counts as no agreement: the run asks again rather than sending on a guess.
    private List<JsonObject> Load()
    {
        try
        {
            return File.Exists(path) && JsonNode.Parse(File.ReadAllText(path))?["agreed"] is JsonArray list
                ? list.OfType<JsonObject>().Select(o => (JsonObject)o.DeepClone()).ToList()
                : [];
        }
        catch (Exception ex) when (ex is JsonException or IOException or InvalidOperationException)
        {
            return [];
        }
    }
}
