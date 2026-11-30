using System.Text.Json;
using CobolToQuarkusMigration.Helpers;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

public sealed record GeneratedFileEntry(string Source, string Generated, string Kind);

public sealed record CarriedProgram(string Program, string From, DateTime ConvertedAt)
{
    public string? ConvertedIn { get; init; }
}

// generated-source-map.json: which generated file came from which COBOL source.
public static class GeneratedSourceMap
{
    public const string FileName = "generated-source-map.json";

    private static readonly JsonSerializerOptions Json = new()
    {
        WriteIndented = true,
        PropertyNamingPolicy = JsonNamingPolicy.CamelCase,
        PropertyNameCaseInsensitive = true,
    };

    public static IReadOnlyList<GeneratedFileEntry> Read(string folder)
    {
        var path = Path.Combine(folder, FileName);
        if (!File.Exists(path)) return [];
        try
        {
            return (JsonSerializer.Deserialize<List<GeneratedFileEntry>>(File.ReadAllText(path), Json) ?? [])
                .Where(e => !string.IsNullOrWhiteSpace(e.Source) && !string.IsNullOrWhiteSpace(e.Generated)).ToList();
        }
        catch (Exception ex) when (ex is JsonException or IOException) { return []; }
    }

    // Adds entries for files carried from an earlier run, so the next run can carry them again.
    public static void Merge(string folder, IReadOnlyList<GeneratedFileEntry> entries)
    {
        if (entries.Count == 0) return;
        var current = Read(folder).ToList();
        var known = current.Select(e => e.Generated).ToHashSet(StringComparer.Ordinal);
        current.AddRange(entries.Where(e => known.Add(e.Generated)));
        Directory.CreateDirectory(folder);
        File.WriteAllText(Path.Combine(folder, FileName), JsonSerializer.Serialize(current, Json));
    }
}

// Skips programs whose label, assumptions, source and evidence are the same as at their last
// conversion, and copies their earlier output into the new run so the run folder stays complete.
public static class AssistedIncremental
{
    public const string ReconvertAllVariable = "CONVERSION_RECONVERT_ALL";

    public static bool ReconvertAllFromEnvironment() =>
        Environment.GetEnvironmentVariable(ReconvertAllVariable)?.Trim().ToLowerInvariant() is "1" or "true" or "yes";

    // Output for one target cannot stand in for another, so records are matched on this.
    public static string Target(bool csharp, string? javaFramework) =>
        csharp ? "C#" : "Java/" + (string.IsNullOrWhiteSpace(javaFramework) ? "Quarkus" : javaFramework);

    public static AssistedConversionPlan SkipUnchanged(
        AssistedConversionPlan plan, AssistedConversionRecord? history, string outputFolder, bool reconvertAll, bool copy = true)
    {
        plan = plan with { ReconvertAll = reconvertAll };
        if (history is null || reconvertAll) return plan;
        var output = Path.GetFullPath(outputFolder);
        var maps = new Dictionary<string, IReadOnlyList<GeneratedFileEntry>>(StringComparer.Ordinal);
        IReadOnlyList<GeneratedFileEntry> MapOf(string folder) =>
            maps.TryGetValue(folder, out var map) ? map : maps[folder] = GeneratedSourceMap.Read(folder);

        var carried = new List<CarriedProgram>();
        var missing = new Dictionary<string, string>(StringComparer.Ordinal);
        var files = new List<(string Folder, GeneratedFileEntry Entry)>();
        foreach (var program in plan.Converting.Where(p => p.Reconversion is null))
        {
            if (!history.Programs.TryGetValue(program.Program, out var last) || last.Folder is null) continue;
            var own = MapOf(last.Folder).Where(e => e.Kind == "program" && Same(e.Source, program.Program)).ToList();
            if (own.Count == 0 || !own.All(e => Inside(last.Folder, e.Generated) is { } path && File.Exists(path)))
            {
                missing[program.Program] = $"Earlier output not found in {Path.GetFileName(last.Folder)}; converting again.";
                continue;
            }
            carried.Add(new(program.Program, last.Folder, last.ConvertedAt) { ConvertedIn = last.ConvertedIn ?? Path.GetFileName(last.Folder) });
            files.AddRange(own.Select(e => (last.Folder, e)));
        }
        // Carried programs use the copybook classes of their run; copybooks this run converts overwrite them.
        foreach (var folder in carried.Select(c => c.From).Distinct(StringComparer.Ordinal).OrderByDescending(f => f, StringComparer.Ordinal))
            files.AddRange(MapOf(folder).Where(e => e.Kind == "copybook").Select(e => (folder, e)));

        var programs = plan.Programs.Select(p => missing.TryGetValue(p.Program, out var why) ? p with { Reconversion = why } : p).ToList();
        plan = plan with
        {
            Programs = programs,
            Carried = carried,
            NeedsReconversion = programs.Where(p => p.Reconversion is not null).Select(p => p.Program).ToList(),
        };
        // With nothing to convert, no new output is made and the earlier output stays where it is.
        return plan.NothingToConvert || !copy ? plan : plan with { CarriedFiles = Copy(files, output, plan.SourceRoot) };
    }

    private static List<GeneratedFileEntry> Copy(IEnumerable<(string Folder, GeneratedFileEntry Entry)> files, string output, string? sourceRoot)
    {
        var copied = new List<GeneratedFileEntry>();
        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var (folder, entry) in files)
        {
            if (!seen.Add(entry.Generated) || Inside(folder, entry.Generated) is not { } from || !File.Exists(from)
                || Inside(output, entry.Generated) is not { } to) continue;
            if (!string.Equals(from, to, StringComparison.Ordinal) && !File.Exists(to))
            {
                Directory.CreateDirectory(Path.GetDirectoryName(to)!);
                File.Copy(from, to);
                GeneratedOutputOwnership.Carry(folder, output, entry.Generated,
                    sourceRoot is null ? null : Path.GetFullPath(Path.Combine(sourceRoot, entry.Source)));
            }
            copied.Add(entry);
        }
        return copied;
    }

    // A map entry is trusted only when it stays inside its run folder.
    private static string? Inside(string folder, string relative)
    {
        if (Path.IsPathRooted(relative)) return null;
        var root = Path.GetFullPath(folder).TrimEnd(Path.DirectorySeparatorChar) + Path.DirectorySeparatorChar;
        var path = Path.GetFullPath(Path.Combine(root, relative));
        return path.StartsWith(root, StringComparison.Ordinal) ? path : null;
    }

    private static bool Same(string a, string b) =>
        string.Equals(a.Replace('\\', '/'), b.Replace('\\', '/'), StringComparison.OrdinalIgnoreCase);
}
