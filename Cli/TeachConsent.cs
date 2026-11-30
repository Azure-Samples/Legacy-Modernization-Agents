using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;

namespace CobolToQuarkusMigration.Cli;

// The person's one-time agreement that an automatic teach-parser run may send pseudonymised excerpts from these estates
// to this endpoint without asking per group. Kept locally (Config/ is git-ignored). Another folder, other contents or
// another endpoint asks again; 'teach-parser forget' withdraws it. sourceFolder is source/ itself, whose agreement
// also keeps the names of its program and copybook files.
public sealed class TeachConsent(string path, string? sourceFolder = null)
{
    public const string DefaultPath = "Config/starforge-teach-consent.local.json";
    public const string DefaultSourceFolder = "source";

    private static readonly string[] EstateFileExtensions = [".cbl", ".cob", ".cpy", ".copy", ".dcl"];

    public string FilePath => path;

    public bool Covers(IReadOnlyList<string> roots, TeachAiEndpoint ai)
    {
        var agreed = Load();
        return roots.Count > 0 && roots.Select(r => Identify(r, roots)).All(id => agreed.Any(e => Same(e, id, ai)));
    }

    public void Give(IReadOnlyList<string> roots, TeachAiEndpoint ai)
    {
        var agreed = Load();
        foreach (var id in roots.Select(r => Identify(r, roots)).Where(id => !agreed.Any(e => Same(e, id, ai))))
        {
            var entry = new JsonObject
            {
                ["folder"] = id.Folder,
                ["contents"] = new JsonArray(id.Contents.Select(c => (JsonNode?)c).ToArray()),
                ["service"] = ai.Service,
                ["endpoint"] = ai.Endpoint,
                ["agreedAt"] = DateTime.UtcNow.ToString("yyyy-MM-ddTHH:mm:ssZ", System.Globalization.CultureInfo.InvariantCulture),
            };
            if (id.Files is { } files)
            {
                entry["files"] = files;
            }

            agreed.Add(entry);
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

    private sealed record Identity(string Folder, List<string> Contents, string? Files);

    private Identity Identify(string root, IReadOnlyList<string> roots) => new(Key(root), Contents(root), Files(root, roots));

    private static bool Same(JsonObject e, Identity id, TeachAiEndpoint ai)
        => Str(e, "folder") == id.Folder && Str(e, "files") == id.Files && Str(e, "service") == ai.Service && Str(e, "endpoint") == ai.Endpoint
            && e["contents"] is JsonArray agreed && agreed.Select(c => c is JsonValue v && v.TryGetValue<string>(out var s) ? s : null)
                .SequenceEqual(id.Contents);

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

    // source/ itself usually holds generic folders (cbl/, cpy/), so two estates look alike by folder. A sha256 of its
    // program and copybook file names (not contents) tells them apart; folders that are estates of this run are left out.
    private string? Files(string root, IReadOnlyList<string> roots)
    {
        var full = Key(root);
        if (sourceFolder is null || full != Key(sourceFolder) || !Directory.Exists(full))
        {
            return null;
        }

        var others = roots.Select(Key).Where(r => r != full).ToHashSet(StringComparer.Ordinal);
        var names = new List<string>();
        var pending = new Stack<string>([full]);
        while (pending.Count > 0)
        {
            var dir = pending.Pop();
            foreach (var sub in Directory.EnumerateDirectories(dir).Where(d => !Path.GetFileName(d).StartsWith('.') && !others.Contains(d)))
            {
                pending.Push(sub);
            }

            names.AddRange(Directory.EnumerateFiles(dir)
                .Where(f => !Path.GetFileName(f).StartsWith('.') && EstateFileExtensions.Contains(Path.GetExtension(f), StringComparer.OrdinalIgnoreCase))
                .Select(f => Path.GetRelativePath(full, f).Replace('\\', '/')));
        }

        names.Sort(StringComparer.Ordinal);
        return Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes(string.Join("\n", names))));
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
