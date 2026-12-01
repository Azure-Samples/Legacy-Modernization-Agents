using System.Security.Cryptography;
using System.Text.Json;
using System.Text.Json.Serialization;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

public sealed record GeneratedFileEntry(string Source, string Generated, string Kind)
{
    // Origin run folder for in-memory SHA-256 and parity carry checks; omitted from generated-source-map.json.
    [JsonIgnore]
    public string? From { get; init; }

    [JsonIgnore]
    public string? ConvertedIn { get; init; }
}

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
        var known = current.Select(e => e.Generated.Replace('\\', '/')).ToHashSet(StringComparer.Ordinal);
        current.AddRange(entries
            .Select(e => e with { Generated = e.Generated.Replace('\\', '/') })
            .Where(e => known.Add(e.Generated)));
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
            var convertedIn = last.ConvertedIn ?? Path.GetFileName(last.Folder);
            carried.Add(new(program.Program, last.Folder, last.ConvertedAt) { ConvertedIn = convertedIn });
            files.AddRange(own.Select(e => (last.Folder, e with { From = last.Folder, ConvertedIn = convertedIn })));
        }
        // Carried programs use the copybook classes of their run; copybooks this run converts overwrite them.
        foreach (var folder in carried.Select(c => c.From).Distinct(StringComparer.Ordinal).OrderByDescending(f => f, StringComparer.Ordinal))
        {
            var convertedIn = Path.GetFileName(Path.GetFullPath(folder).TrimEnd('/', '\\'));
            files.AddRange(MapOf(folder).Where(e => e.Kind == "copybook")
                .Select(e => (folder, e with { From = folder, ConvertedIn = convertedIn })));
        }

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
    internal static string? Inside(string folder, string relative)
    {
        if (Path.IsPathRooted(relative)) return null;
        var root = Path.GetFullPath(folder).TrimEnd(Path.DirectorySeparatorChar) + Path.DirectorySeparatorChar;
        var path = Path.GetFullPath(Path.Combine(root, relative));
        return path.StartsWith(root, StringComparison.Ordinal) ? path : null;
    }

    internal static bool SameSource(string a, string b) => Same(a, b);

    private static bool Same(string a, string b) =>
        string.Equals(a.Replace('\\', '/'), b.Replace('\\', '/'), StringComparison.OrdinalIgnoreCase);

    internal static string? FileSha256(string? path)
    {
        if (string.IsNullOrWhiteSpace(path) || !File.Exists(path)) return null;
        try { return Convert.ToHexStringLower(SHA256.HashData(File.ReadAllBytes(path))); }
        catch (IOException) { return null; }
    }

    internal static bool SameBytes(string folderA, string folderB, string relative) =>
        Inside(folderA, relative) is { } a && Inside(folderB, relative) is { } b
        && FileSha256(a) is { } ha && ha == FileSha256(b);

    internal static string? ResolveOriginFolder(AssistedConversionPlan plan, GeneratedFileEntry entry)
    {
        if (!string.IsNullOrWhiteSpace(entry.From)) return entry.From;
        if (entry.Kind == "program")
            return plan.Carried.FirstOrDefault(c => Same(c.Program, entry.Source))?.From;
        return plan.Carried.Select(c => c.From)
            .Distinct(StringComparer.Ordinal)
            .OrderByDescending(f => f, StringComparer.Ordinal)
            .FirstOrDefault(f => Inside(f, entry.Generated) is { } path && File.Exists(path));
    }

    internal static bool OwnFilesModifiedOnDisk(
        string outputFolder, CarriedProgram carried, IReadOnlyList<GeneratedFileEntry>? carriedFiles = null)
    {
        var own = GeneratedSourceMap.Read(carried.From)
            .Where(e => e.Kind == "program" && Same(e.Source, carried.Program))
            .ToList();
        if (own.Count == 0 && carriedFiles is not null)
            own = carriedFiles.Where(e => e.Kind == "program" && Same(e.Source, carried.Program)).ToList();
        // Pure metadata tests without carried files on disk have nothing to compare against.
        if (own.Count == 0) return false;
        return own.Any(e => AssistedConversionScope.IsMutatedCarriedFile(e.Generated)
            || Inside(outputFolder, e.Generated) is { } outPath && File.Exists(outPath)
                && !SameBytes(carried.From, outputFolder, e.Generated));
    }

    internal static Dictionary<string, string> SnapshotCarriedHashes(string outputFolder, AssistedConversionPlan? plan)
    {
        var hashes = new Dictionary<string, string>(StringComparer.Ordinal);
        if (plan is null) return hashes;
        foreach (var entry in plan.CarriedFiles)
        {
            var rel = entry.Generated.Replace('\\', '/');
            if (Inside(outputFolder, rel) is { } path && FileSha256(path) is { } hash)
                hashes[rel] = hash;
        }
        return hashes;
    }

    internal static HashSet<string> FindMutatedCarriedFiles(
        string outputFolder, AssistedConversionPlan? plan, IReadOnlyDictionary<string, string> beforeHashes)
    {
        var mutated = new HashSet<string>(StringComparer.Ordinal);
        if (plan is null) return mutated;
        foreach (var entry in plan.CarriedFiles)
        {
            var rel = entry.Generated.Replace('\\', '/');
            var after = Inside(outputFolder, rel) is { } path ? FileSha256(path) : null;
            beforeHashes.TryGetValue(rel, out var before);
            if (!string.Equals(before, after, StringComparison.Ordinal))
                mutated.Add(rel);
        }
        return mutated;
    }

    // Carried files live in the same project that Maven / dotnet build compiles, so compile repair needs
    // their COBOL source identity whenever a regenerated peer breaks a carried caller (or vice versa).
    internal static (IReadOnlyList<CodeFile> Files, IReadOnlyList<CobolFile> Sources) WithCarriedCompileInputs(
        string outputFolder, string sourceRoot, IReadOnlyList<CodeFile> generatedFiles, IReadOnlyList<CobolFile> sourceFiles)
    {
        if (AssistedConversionScope.Plan is not { CarriedFiles.Count: > 0 } plan)
            return (generatedFiles, sourceFiles);

        var existingGenerated = generatedFiles
            .Where(f => !string.IsNullOrWhiteSpace(f.FilePath))
            .Select(f => Path.GetFullPath(f.FilePath))
            .ToHashSet(StringComparer.Ordinal);
        var existingSources = sourceFiles.ToDictionary(
            s => SourcePathHelper.ForFile(s).Replace('\\', '/'),
            StringComparer.Ordinal);
        var mergedFiles = generatedFiles.ToList();
        var mergedSources = sourceFiles.ToList();

        foreach (var entry in plan.CarriedFiles)
        {
            if (Inside(outputFolder, entry.Generated) is not { } genPath || !File.Exists(genPath))
                continue;
            if (!existingGenerated.Add(genPath))
                continue;
            var srcPath = Path.GetFullPath(Path.Combine(sourceRoot, SourcePathHelper.ToOsRelativePath(entry.Source)));
            var srcKey = srcPath.Replace('\\', '/');
            if (!existingSources.TryGetValue(srcKey, out var cobolFile))
            {
                if (!File.Exists(srcPath)) continue;
                cobolFile = new CobolFile
                {
                    FileName = Path.GetFileName(srcPath),
                    FilePath = srcPath,
                    Content = File.ReadAllText(srcPath),
                    IsCopybook = entry.Kind == "copybook" || SourceTypeRegistry.IsCopybook(entry.Source),
                };
                existingSources[srcKey] = cobolFile;
                mergedSources.Add(cobolFile);
            }
            mergedFiles.Add(new CodeFile
            {
                FileName = Path.GetFileName(genPath),
                FilePath = genPath,
                Content = File.ReadAllText(genPath),
                OriginalCobolFileName = SourcePathHelper.NormalizeRelativePath(entry.Source),
                OriginalSourcePath = SourcePathHelper.ForFile(cobolFile),
                TargetLanguage = genPath.EndsWith(".java", StringComparison.OrdinalIgnoreCase)
                    ? "Java" : "CSharp",
            });
        }
        return (mergedFiles, mergedSources);
    }
}
