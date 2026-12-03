using System.Globalization;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;

namespace CobolToQuarkusMigration.Cli;

// AI answers keyed by the exact text sent, the instructions, the endpoint and the model. A later run that would send the
// same text reuses the answer instead of paying for the same call again. Kept under output/, like the run records.
public sealed class TeachAnswers(string path)
{
    public const string DefaultPath = TeachJournal.Folder + "/answers.json";
    private const int MaxEntries = 2000;

    private static readonly JsonSerializerOptions Indented = new() { WriteIndented = true };

    public string FilePath => path;

    public static string Key(TeachAiEndpoint ai, string systemPrompt, string userPrompt)
    {
        var text = string.Join("\n\u0000", ai.Service, ai.Endpoint, ai.Model, systemPrompt, userPrompt);
        return Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(text))).ToLowerInvariant();
    }

    public (string Reply, string At)? Find(string key)
        => Load()[key] is JsonObject entry && entry["reply"]?.GetValue<string>() is { Length: > 0 } reply
            ? (reply, entry["at"]?.GetValue<string>() ?? string.Empty)
            : null;

    public void Keep(string key, string reply)
    {
        var answers = Load();
        answers.Remove(key);
        answers[key] = new JsonObject
        {
            ["reply"] = reply,
            ["at"] = DateTime.UtcNow.ToString("yyyy-MM-ddTHH:mm:ssZ", CultureInfo.InvariantCulture),
        };
        // Re-kept entries move to the end, so the first entries are the oldest.
        while (answers.Count > MaxEntries)
        {
            answers.Remove(answers.First().Key);
        }

        Write(answers);
    }

    public void Forget(string key)
    {
        var answers = Load();
        if (answers.Remove(key))
        {
            Write(answers);
        }
    }

    // A store that cannot be written only costs a repeated call later; it never stops the run.
    private void Write(JsonObject answers)
    {
        var pending = path + $".{Environment.ProcessId}.pending";
        try
        {
            var dir = Path.GetDirectoryName(Path.GetFullPath(path));
            if (!string.IsNullOrEmpty(dir))
            {
                Directory.CreateDirectory(dir);
            }

            var doc = new JsonObject { ["schemaVersion"] = 1, ["answers"] = answers };
            File.WriteAllText(pending, doc.ToJsonString(Indented) + "\n");
            File.Move(pending, path, overwrite: true);
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException)
        {
        }
    }

    private JsonObject Load()
    {
        try
        {
            if (File.Exists(path) && JsonNode.Parse(File.ReadAllText(path)) is JsonObject doc
                && doc["schemaVersion"]?.GetValue<int>() == 1 && doc["answers"] is JsonObject answers)
            {
                return answers.DeepClone().AsObject();
            }
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException or InvalidOperationException or FormatException)
        {
        }

        return [];
    }
}
