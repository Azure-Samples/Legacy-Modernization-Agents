using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;
using System.Text.Json.Serialization;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Agents.Infrastructure.Rekt;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

public sealed record DependencyEvidence
{
    [JsonPropertyName("schemaVersion")] public int SchemaVersion { get; init; }
    [JsonPropertyName("producer")] public string Producer { get; init; } = "";
    [JsonPropertyName("relativePath")] public string RelativePath { get; init; } = "";
    [JsonPropertyName("originalSourcePath")] public string OriginalSourcePath { get; init; } = "";
    [JsonPropertyName("originalSourceSha256")] public string OriginalSourceSha256 { get; init; } = "";
    [JsonPropertyName("exportPath")] public string ExportPath { get; init; } = "";
    [JsonPropertyName("exportSha256")] public string ExportSha256 { get; init; } = "";
    [JsonPropertyName("exportExitCode")] public int? ExportExitCode { get; init; }
    [JsonPropertyName("coverage")] public Dictionary<string, string> Coverage { get; init; } = new();
    [JsonPropertyName("definitions")] public List<DependencyDefinition> Definitions { get; init; } = new();
    [JsonPropertyName("unresolvedDiagnostics")] public List<string> UnresolvedDiagnostics { get; init; } = new();
    [JsonPropertyName("placeholderContaminated")] public bool? PlaceholderContaminated { get; init; }
}

public sealed record DependencyDefinition
{
    [JsonPropertyName("kind")] public string Kind { get; init; } = "";
    [JsonPropertyName("name")] public string Name { get; init; } = "";
    [JsonPropertyName("path")] public string Path { get; init; } = "";
    [JsonPropertyName("sha256")] public string Sha256 { get; init; } = "";
}

/// <summary>
/// Validates local parser exports, not a Neo4j query or a new parser execution.
/// Global parse confidence and a successful process exit are not dependency coverage.
/// </summary>
public sealed partial class DependencyEvidenceGate(string factsDirectory)
{
    public static readonly IReadOnlyList<string> RequiredKinds =
        new[] { "COPY", "CALL", "EXEC_SQL", "EXEC_CICS", "FILE_IO" };

    // One facts-tree walk per gate instead of one per program: the locator's basename fallback
    // otherwise rescans the whole artifact tree for every identity it validates.
    private readonly Lazy<string[]> factsFiles = new(() => Directory.Exists(factsDirectory)
        ? Directory.EnumerateFiles(factsDirectory, "*" + ProgramFactsArtifactLocator.FactsSuffix,
            SearchOption.AllDirectories).ToArray()
        : Array.Empty<string>());

    public static string GetEvidencePath(string factsDirectory, string relativePath) =>
        Path.Combine(factsDirectory, SourcePathHelper.ToOsRelativePath(relativePath) + ".report",
            "dependency-evidence.json");

    public static DependencyEvidence? LoadRawEvidence(string factsDirectory, string relativePath)
    {
        var path = GetEvidencePath(factsDirectory, relativePath);
        if (VerificationCache.Current is { } cache)
            return cache.GetOrAddRawEvidence(path, static p => File.Exists(p)
                ? JsonSerializer.Deserialize<DependencyEvidence>(File.ReadAllText(p))
                : null);
        return File.Exists(path)
            ? JsonSerializer.Deserialize<DependencyEvidence>(File.ReadAllText(path))
            : null;
    }

    public static DependencyEvidence? LoadEvidence(string factsDirectory, string relativePath, string? sourceRoot = null)
    {
        if (VerificationCache.Current is { } cache)
            return cache.GetOrAddResolvedEvidence(factsDirectory, relativePath, sourceRoot, () =>
            {
                var cachedRaw = LoadRawEvidence(factsDirectory, relativePath);
                return cachedRaw is null ? null : DependencyEvidencePaths.Resolve(cachedRaw, factsDirectory, relativePath, sourceRoot);
            });
        var raw = LoadRawEvidence(factsDirectory, relativePath);
        return raw is null ? null : DependencyEvidencePaths.Resolve(raw, factsDirectory, relativePath, sourceRoot);
    }

    // Name-based selection can carry same-named copybooks the parser never resolved, such as another
    // estate's copy or a stale generated map; unbound copybooks stay selected so the gate rejects them.
    public List<CobolFile> ExcludeSupersededCopybooks(
        IReadOnlyList<CobolFile> files, string sourceRoot, ICollection<string>? excluded = null)
    {
        var bound = new List<DependencyDefinition>();
        foreach (var program in files.Where(file => SourceTypeRegistry.IsCobolProgram(file.FileName)))
        {
            try
            {
                if (LoadEvidence(factsDirectory, Identity(program, sourceRoot), sourceRoot) is { } evidence)
                    bound.AddRange(evidence.Definitions.Where(definition => definition.Kind is "COPY" or "PLATFORM_INPUT"));
            }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException)
            {
                return files.ToList();
            }
        }
        var boundPaths = bound.Select(definition => Path.GetFullPath(definition.Path)).ToHashSet(StringComparer.Ordinal);
        var kept = new List<CobolFile>();
        foreach (var file in files)
        {
            var path = Path.GetFullPath(file.FilePath);
            if (SourceTypeRegistry.IsCopybook(file.FileName) && !boundPaths.Contains(path)
                && bound.Any(definition => SameTarget(definition.Name, Path.GetFileNameWithoutExtension(file.FileName))))
            {
                excluded?.Add(Identity(file, sourceRoot));
                continue;
            }
            kept.Add(file);
        }
        return kept;
    }

    public DependencyMap RequireVerified(
        IReadOnlyList<CobolFile> files, string sourceRoot, DependencyMap? reusedMap = null) =>
        RequireVerified(files, sourceRoot, reusedMap, ProgramSourceCatalog.FromStagingDirectory(sourceRoot));

    // accept lets assisted mode pass issues the planner recorded as explicit assumptions; accepted issues do
    // not stop the remaining checks, so a hidden hard block still surfaces. Null keeps strict behaviour.
    internal DependencyMap RequireVerified(
        IReadOnlyList<CobolFile> files, string sourceRoot, DependencyMap? reusedMap, ProgramSourceCatalog catalog,
        Func<string, bool>? accept = null, ICollection<string>? accepted = null)
    {
        using var scope = VerificationCache.EnsureScope();
        accept ??= AssistedConversionScope.Accepts;
        var issues = new List<string>();
        bool Rejected(int from) => issues.Skip(from).Any(issue => accept is null || !accept(issue));
        var map = new DependencyMap();
        var copyContexts = new List<(string Program, DependencyDefinition Definition)>();
        foreach (var file in files.Where(file => SourceTypeRegistry.IsCobolProgram(file.FileName)))
        {
            var identity = Identity(file, sourceRoot);
            try
            {
                var evidence = LoadEvidence(factsDirectory, identity, sourceRoot);
                if (evidence is null)
                {
                    issues.Add($"{identity}: missing dependency-evidence.json; legacy High confidence is not dependency coverage.");
                    continue;
                }

                var startIssues = issues.Count;
                Validate(evidence, identity, file.FilePath, issues);
                if (Rejected(startIssues)) continue;

                using var producer = NativeProducer.Use(NativeProducer.OfEvidence(evidence.Producer)!);
                // With an accept hook, export diagnostics become issues (classified like the evidence's own)
                // instead of stopping every later check for this program.
                var exportDiagnostics = accept is null ? null : new List<string>();
                var tree = ReadExportTree(evidence.ExportPath, identity, requireIdentity: true, exportDiagnostics);
                foreach (var diagnostic in (exportDiagnostics ?? []).Distinct(StringComparer.Ordinal))
                    if (!evidence.UnresolvedDiagnostics.Contains("native:" + diagnostic, StringComparer.Ordinal))
                        issues.Add($"{identity}: unresolved dependency: native:{diagnostic}");
                var export = tree.Direct;
                FindContradictions(file.FilePath, identity, export,
                    tree.RuntimeRequirements.Where(requirement => requirement.Program == identity).ToArray(), issues);
                ValidateProfiles(identity, evidence, tree.RuntimeRequirements, sourceRoot, issues);
                ValidatePlatformCopies(identity, evidence, tree.RuntimeRequirements, issues);
                ValidateTransactions(identity, evidence, tree, sourceRoot, issues);
                ValidateCicsTerminalEvidence(identity, evidence, tree.RuntimeRequirements, sourceRoot, issues);
                ValidateBmsLayouts(identity, evidence, tree.DerivedInputs, sourceRoot, issues);
                ValidateFacts(identity, evidence, export, sourceRoot, catalog, issues);
                ValidateCommareaClosures(identity, evidence, evidence.ExportPath, sourceRoot, issues);
                var copies = export.Where(edge => edge.Kind == "COPY").Select(edge => edge.Name)
                    .Distinct(StringComparer.OrdinalIgnoreCase).Order(StringComparer.OrdinalIgnoreCase).ToList();
                foreach (var copy in tree.Supporting.Where(edge => edge.Kind == "COPY").Select(edge => edge.Name))
                {
                    if (!evidence.Definitions.Any(definition => definition.Kind == "COPY"
                            && SameTarget(definition.Name, copy)))
                        issues.Add($"{identity}: COPY {copy} has no hash-bound resolved definition.");
                }
                foreach (var call in tree.Supporting.Where(edge => edge.Kind == "CALL"))
                {
                    if (!evidence.Definitions.Any(definition => definition.Kind is "CALL" or "RUNTIME_CONTRACT"
                            && SameTarget(definition.Name, call.Name)))
                        issues.Add($"{identity}: CALL {call.Name} has no hash-bound resolved definition; external input remains unresolved.");
                }
                foreach (var definition in evidence.Definitions.Where(definition => definition.Kind is "COPY" or "CALL" or "RUNTIME_CONTRACT"))
                {
                    if (!tree.Supporting.Any(edge => edge.Kind == (definition.Kind == "RUNTIME_CONTRACT" ? "CALL" : definition.Kind)
                            && SameTarget(definition.Name, edge.Name)))
                        issues.Add($"{identity}: resolved {definition.Kind} {definition.Name} is absent from the bound parser export.");
                }
                if (!Rejected(startIssues))
                {
                    copyContexts.AddRange(evidence.Definitions.Where(definition => definition.Kind == "COPY")
                        .Select(definition => (identity, definition)));
                    map.RuntimeRequirements.AddRange(tree.RuntimeRequirements);
                }

                map.CopybookUsage[identity] = copies;
                foreach (var edge in export)
                {
                    var target = edge.Kind == "CALL"
                        ? ResolveCallTarget(edge.Name, evidence, sourceRoot, catalog)
                        : edge.Name;
                    map.Dependencies.Add(new DependencyRelationship
                    {
                        SourceFile = identity,
                        TargetFile = target,
                        DependencyType = edge.Kind,
                        Context = "Verified local REKT dependency export; no Neo4j query or new parser execution."
                    });
                }
            }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException
                                      or InvalidDataException or ArgumentException or NullReferenceException
                                      or KeyNotFoundException or InvalidOperationException or FormatException)
            {
                issues.Add($"{identity}: dependency evidence unreadable or invalid: {ex.Message}");
            }
        }
        ValidateSelectedCopybooks(files, sourceRoot, copyContexts, map, issues);

        if (issues.Count == 0 && reusedMap is not null)
        {
            if (!Edges(map).SequenceEqual(Edges(reusedMap), StringComparer.OrdinalIgnoreCase)
                || !CopyUsage(map).SequenceEqual(CopyUsage(reusedMap), StringComparer.OrdinalIgnoreCase)
                || !RuntimeRequirements(map).SequenceEqual(RuntimeRequirements(reusedMap), StringComparer.Ordinal))
                issues.Add("Reused dependency map differs from the current hash-verified parser export; regenerate the map.");
        }
        if (accept is not null)
        {
            var assumed = issues.Where(accept).ToList();
            foreach (var issue in assumed) accepted?.Add(issue);
            issues.RemoveAll(issue => accept(issue));
            map.EvidenceDiagnostics.AddRange(assumed.Select(issue => "Accepted as an explicit assumption: " + issue));
        }
        if (issues.Count > 0)
            throw new InvalidDataException("Required REKT dependency evidence rejected before model conversion:\n- "
                + string.Join("\n- ", issues));

        map.EvidenceDiagnostics.Add("Dependency coverage and current source/export/definition hashes verified from local " +
            "REKT disk exports. Neo4j was not queried; no parser was executed by this gate.");
        return map;
    }

    private void ValidateSelectedCopybooks(
        IReadOnlyList<CobolFile> files, string sourceRoot,
        IReadOnlyList<(string Program, DependencyDefinition Definition)> contexts,
        DependencyMap map, List<string> issues)
    {
        foreach (var file in files.Where(file => SourceTypeRegistry.IsCopybook(file.FileName)))
        {
            var identity = Identity(file, sourceRoot);
            var path = Path.GetFullPath(file.FilePath);
            var bindings = contexts.Where(context => Path.GetFullPath(context.Definition.Path) == path).ToList();
            if (bindings.Count == 0)
            {
                issues.Add($"{identity}: selected copybook is not an exact-path, hash-bound COPY definition of a validated selected program.");
                continue;
            }
            if (bindings.Any(binding => contexts.Where(context => context.Program == binding.Program
                        && SameTarget(context.Definition.Name, binding.Definition.Name))
                    .Select(context => Path.GetFullPath(context.Definition.Path)).Distinct(StringComparer.Ordinal).Count() > 1))
            {
                issues.Add($"{identity}: ambiguous COPY definition in a selected program context; multiple resolved paths share its target name.");
                continue;
            }
            var startIssues = issues.Count;
            foreach (var binding in bindings)
                CheckHash(path, binding.Definition.Sha256, $"{identity}: selected COPY definition", issues.Add);
            if (File.Exists(path) && IsPlaceholder(path))
                issues.Add($"{identity}: selected COPY definition is placeholder/stub-backed.");
            if (ProgramFactsArtifactLocator.TryLoad(factsDirectory, identity, () => factsFiles.Value) is not null)
                issues.Add($"{identity}: standalone copybook facts lack verified definition-context projection provenance; " +
                    "they must not be injected as program facts.");
            if (issues.Count != startIssues) continue;
            map.EvidenceDiagnostics.Add($"{identity}: selected copybook is a hash-bound COPY definition of " +
                $"{string.Join(", ", bindings.Select(binding => binding.Program).Distinct().Order())}; " +
                "no standalone parser coverage, program facts or COPY self-edge is asserted.");
        }
    }

    private void Validate(DependencyEvidence evidence, string identity, string sourcePath, List<string> issues)
    {
        void Issue(string message) => issues.Add($"{identity}: {message}");
        if (evidence.SchemaVersion != 1 || NativeProducer.OfEvidence(evidence.Producer) is null)
            Issue("unsupported dependency evidence schema or producer.");
        if (!string.Equals(evidence.RelativePath, identity, StringComparison.Ordinal)
            || !Path.IsPathFullyQualified(evidence.OriginalSourcePath)
            || !SameLocalFile(evidence.OriginalSourcePath, sourcePath))
            Issue("source-relative identity or original source path mismatch.");
        CheckHash(sourcePath, evidence.OriginalSourceSha256, "original source", Issue);
        if (evidence.ExportExitCode != 0) Issue("dependency exporter did not complete successfully.");
        if (!Path.IsPathFullyQualified(evidence.ExportPath)
            || !IsWithin(evidence.ExportPath, factsDirectory)
            || !ProgramFactsArtifactLocator.IsActiveArtifactPath(evidence.ExportPath, factsDirectory))
            Issue("dependency export must be bound to the selected REKT artifact directory.");
        else
            CheckHash(evidence.ExportPath, evidence.ExportSha256, "dependency export", Issue);
        foreach (var kind in RequiredKinds)
        {
            if (!evidence.Coverage.TryGetValue(kind, out var coverage) || coverage != "complete")
                Issue($"{kind} coverage is {coverage ?? "missing"}; explicit complete parser evidence is required.");
        }
        if (evidence.PlaceholderContaminated != false)
            Issue("placeholder/stub contamination is present or has not been checked.");
        foreach (var diagnostic in evidence.UnresolvedDiagnostics)
            Issue($"unresolved dependency: {diagnostic}");
        foreach (var definition in evidence.Definitions)
        {
            if (!(RequiredKinds.Contains(definition.Kind) || definition.Kind is "BMS" or "COPY_INPUT" or "CICS_FILE"
                    or "ANALYSIS_PROFILE" or "RUNTIME_CONTRACT" or "CICS_PROGRAM" or "CICS_TRANSACTION" or "SQL_DECLARATION" or "BMS_LAYOUT"
                    or "PLATFORM_COPY" or "PLATFORM_INPUT" or "CICS_MAP" or "CICS_MAP_LAYOUT"
                    or "CICS_CONTINUATION" or "CICS_CONTINUATION_SOURCE" or "CICS_DATASET"
                    or "CICS_TDQUEUE" or "COMMAREA_CLOSURE" or "ASSEMBLER_SOURCE")
                || string.IsNullOrWhiteSpace(definition.Name)
                || !Path.IsPathFullyQualified(definition.Path))
            {
                Issue("resolved definition has invalid kind/name/path.");
                continue;
            }
            CheckHash(definition.Path, definition.Sha256, $"{definition.Kind} definition {definition.Name}", Issue);
            if (File.Exists(definition.Path) && IsPlaceholder(definition.Path))
                Issue($"{definition.Kind} definition {definition.Name} is placeholder/stub-backed.");
        }
        if (File.Exists(sourcePath) && IsPlaceholder(sourcePath))
            Issue("original source contains generated placeholder/stub evidence.");
    }

    private static bool SameLocalFile(string left, string right)
    {
        var comparison = OperatingSystem.IsWindows() ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal;
        if (string.Equals(Path.GetFullPath(left), Path.GetFullPath(right), comparison)) return true;
        return File.Exists(left) && File.Exists(right)
            && string.Equals(PyCompat.Resolve(left), PyCompat.Resolve(right), comparison);
    }

    private void ValidateFacts(
        string identity, DependencyEvidence evidence, IReadOnlyList<(string Kind, string Name)> export,
        string sourceRoot, ProgramSourceCatalog catalog, List<string> issues)
    {
        var facts = ProgramFactsArtifactLocator.TryLoad(factsDirectory, identity, () => factsFiles.Value);
        if (facts is null) return; // A verified disk dependency export does not require a facts projection.
        var snapshot = facts.DependencyEvidence is null
            ? null
            : DependencyEvidencePaths.Resolve(facts.DependencyEvidence, factsDirectory, identity, sourceRoot);
        if (snapshot is null || snapshot.RelativePath != identity
            || !SameLocalFile(snapshot.OriginalSourcePath, evidence.OriginalSourcePath)
            || snapshot.OriginalSourceSha256 != evidence.OriginalSourceSha256
            || !SameLocalFile(snapshot.ExportPath, evidence.ExportPath) || snapshot.ExportSha256 != evidence.ExportSha256
            || snapshot.PlaceholderContaminated != false
            || !DefinitionKeys(snapshot).SequenceEqual(DefinitionKeys(evidence), StringComparer.OrdinalIgnoreCase))
            issues.Add($"{identity}: existing program facts are stale or lack matching dependency evidence; regenerate facts from the current verified inputs.");
        else if (!snapshot.UnresolvedDiagnostics.SequenceEqual(evidence.UnresolvedDiagnostics, StringComparer.Ordinal)
            || RequiredKinds.Any(kind => snapshot.Coverage.GetValueOrDefault(kind) != evidence.Coverage.GetValueOrDefault(kind)))
            issues.Add($"{identity}: existing program facts are stale or lack matching dependency evidence; regenerate facts from the current verified inputs.");
        // Facts that faithfully copy the evidence's own gaps are not stale; the gaps are judged on the evidence.
        else if (snapshot.UnresolvedDiagnostics.Count > 0
            || RequiredKinds.Any(kind => !snapshot.Coverage.TryGetValue(kind, out var status) || status != "complete"))
            issues.Add($"{identity}: existing program facts carry the same unresolved dependency gaps as the evidence.");
        var copies = export.Where(edge => edge.Kind == "COPY").Select(edge => edge.Name);
        var calls = export.Where(edge => edge.Kind == "CALL")
            .Select(edge => ResolveCallTarget(edge.Name, evidence, sourceRoot, catalog));
        // A bare callee name is the same callee as its unique bound path; a path must still match exactly.
        var factCalls = facts.Callees.Select(callee => callee.Contains('/') || Path.HasExtension(callee)
            ? callee
            : ResolveCallTarget(callee, evidence, sourceRoot, catalog));
        if (!Values(copies).SequenceEqual(Values(facts.Data.CopybooksUsed), StringComparer.OrdinalIgnoreCase)
            || !Values(calls).SequenceEqual(Values(factCalls), StringComparer.OrdinalIgnoreCase))
            issues.Add($"{identity}: existing program facts dependency entries differ from the bound parser export.");
        if (facts.Warnings.Any(warning => warning.StartsWith("generated-copybook-stub:", StringComparison.OrdinalIgnoreCase)
                || warning.StartsWith("missing-copybook:", StringComparison.OrdinalIgnoreCase)))
            issues.Add($"{identity}: existing program facts contain unresolved/placeholder dependency warnings.");
    }

    // A hash-bound definition names the exact callee; a same-named catalog file it did not bind is another program.
    internal static string ResolveCallTarget(
        string name, DependencyEvidence? evidence, string sourceRoot, ProgramSourceCatalog catalog)
    {
        var bound = evidence?.Definitions.Where(definition => definition.Kind is "CALL" or "RUNTIME_CONTRACT"
            && SameTarget(definition.Name, name)).ToList() ?? [];
        if (bound.Count == 0) return catalog.ResolveCallTarget(name) ?? name;
        var local = bound.Where(definition => definition.Kind == "CALL"
                && Path.IsPathFullyQualified(definition.Path) && IsWithin(definition.Path, sourceRoot))
            .Select(definition => SourcePathHelper.NormalizeRelativePath(
                Path.GetRelativePath(Path.GetFullPath(sourceRoot), Path.GetFullPath(definition.Path))))
            .Distinct(StringComparer.OrdinalIgnoreCase).ToList();
        return local.Count == 1 && bound.All(definition => definition.Kind == "CALL") ? local[0] : name;
    }

    private static IEnumerable<string> Values(IEnumerable<string> values) =>
        values.Distinct(StringComparer.OrdinalIgnoreCase).Order(StringComparer.OrdinalIgnoreCase);

    private static IEnumerable<string> DefinitionKeys(DependencyEvidence evidence) =>
        Values(evidence.Definitions.Select(definition =>
            $"{definition.Kind}\0{definition.Name}\0{definition.Path}\0{definition.Sha256}"));

    internal static string ComputeSha256Hex(string path) =>
        VerificationCache.Current is { } cache
            ? cache.FileHashAndPlaceholder(path).Hash
            : Convert.ToHexString(SHA256.HashData(File.ReadAllBytes(path)));

    internal static byte[] ReadBytesCached(string path) =>
        VerificationCache.Current is { } cache
            ? cache.ReadAllBytes(path)
            : File.ReadAllBytes(path);

    internal static JsonElement ParseJsonRoot(string path)
    {
        if (VerificationCache.Current is { } cache) return cache.ParseJsonRoot(path);
        using var document = JsonDocument.Parse(File.ReadAllText(path));
        return document.RootElement.Clone();
    }

    private static void CheckHash(string path, string? expected, string label, Action<string> issue)
    {
        if (expected is null || expected.Length != 64 || !expected.All(Uri.IsHexDigit) || !File.Exists(path)
            || !string.Equals(ComputeSha256Hex(path), expected, StringComparison.OrdinalIgnoreCase))
            issue($"{label} missing or SHA256 mismatch (stale/unbound evidence): {path}");
    }

    internal static bool IsPlaceholder(string path) =>
        VerificationCache.Current is { } cache
            ? cache.FileHashAndPlaceholder(path).Placeholder
            : ContainsPlaceholderText(File.ReadAllText(path), path);

    internal static bool ContainsPlaceholderText(string text, string path) =>
        text.Contains("AUTO-GENERATED STUB", StringComparison.OrdinalIgnoreCase)
            || Regex.IsMatch(text, @"^\s*(?:\d{6}\s*)?(?:01|77)\s+[\w-]+-STUB\b",
                RegexOptions.IgnoreCase | RegexOptions.Multiline)
            || text.Contains(".stubcache", StringComparison.OrdinalIgnoreCase)
            || path.Contains(".stubcache", StringComparison.OrdinalIgnoreCase);

    private static bool IsWithin(string path, string root)
    {
        var relative = Path.GetRelativePath(Path.GetFullPath(root), Path.GetFullPath(path));
        return !Path.IsPathRooted(relative) && relative != ".."
            && !relative.StartsWith(".." + Path.DirectorySeparatorChar, StringComparison.Ordinal);
    }

    public static string Identity(CobolFile file, string sourceRoot)
    {
        if (string.IsNullOrWhiteSpace(file.FilePath) || !IsWithin(file.FilePath, sourceRoot))
            throw new InvalidDataException($"Source file is outside the selected source root: {file.FilePath}");
        return SourcePathHelper.NormalizeRelativePath(Path.GetRelativePath(sourceRoot, file.FilePath));
    }

    private static bool SameTarget(string left, string right) =>
        string.Equals(Path.GetFileNameWithoutExtension(left), Path.GetFileNameWithoutExtension(right),
            StringComparison.OrdinalIgnoreCase);

    private static IEnumerable<string> Edges(DependencyMap map) =>
        map.Dependencies.Select(edge => $"{edge.SourceFile}\0{edge.DependencyType}\0{edge.TargetFile}")
            .Distinct(StringComparer.OrdinalIgnoreCase).Order(StringComparer.OrdinalIgnoreCase);

    private static IEnumerable<string> CopyUsage(DependencyMap map) =>
        map.CopybookUsage.Select(pair => $"{pair.Key}\0{string.Join("\0", pair.Value.Order(StringComparer.OrdinalIgnoreCase))}")
            .Order(StringComparer.OrdinalIgnoreCase);

    private static IEnumerable<string> RuntimeRequirements(DependencyMap map) =>
        map.RuntimeRequirements.Select(requirement => JsonSerializer.Serialize(requirement)).Order(StringComparer.Ordinal);

    private static void FindContradictions(
        string sourcePath, string identity, IReadOnlyList<(string Kind, string Name)> export,
        IReadOnlyList<RuntimeImplementationRequirement> runtimeRequirements, List<string> issues)
    {
        // A positive source match can disprove an export. A negative match never proves coverage.
        var lines = VerificationCache.Current is { } cache ? cache.ReadAllLinesUtf8(sourcePath) : File.ReadAllLines(sourcePath);
        var tokens = ContradictionTokens(lines);
        if (lines.Any(line => line.Length > 7 && line.Take(6).All(character => character is ' ' or >= '0' and <= '9')
                && line[6] is 'D' or 'd' && line[7] == ' ')
            && Enumerable.Range(0, Math.Max(0, tokens.Count - 2)).Any(index =>
                !tokens[index].IsLiteral && !tokens[index + 1].IsLiteral && !tokens[index + 2].IsLiteral
                && string.Equals(tokens[index].Text, "WITH", StringComparison.OrdinalIgnoreCase)
                && string.Equals(tokens[index + 1].Text, "DEBUGGING", StringComparison.OrdinalIgnoreCase)
                && string.Equals(tokens[index + 2].Text, "MODE", StringComparison.OrdinalIgnoreCase)))
            issues.Add($"{identity}: active WITH DEBUGGING MODE lines are excluded by static preprocessing; dependency coverage remains unverified.");
        var remaining = runtimeRequirements.ToList();
        var inDialect = false;
        for (var index = 0; index + 1 < tokens.Count; index++)
        {
            var token = tokens[index];
            var operand = tokens[index + 1];
            if (token.IsLiteral) continue;
            var keyword = token.Text.ToUpperInvariant();
            if (keyword == "END-EXEC")
            {
                inDialect = false;
                continue;
            }
            if (keyword is "DFHRESP" or "DFHVALUE" && operand.Text == "(")
            {
                var requirement = remaining.FirstOrDefault(requirement =>
                    requirement.Kind == "EXEC_CICS" && requirement.Operation == keyword);
                if (requirement is null)
                    issues.Add($"{identity}: EXEC_CICS source expression {keyword} contradicts the dependency export.");
                else
                    remaining.Remove(requirement);
                continue;
            }
            if (inDialect) continue;
            if (keyword == "COPY" && operand.Text != ".")
            {
                if (!export.Any(edge => edge.Kind == "COPY" && SameTarget(edge.Name, operand.Text))
                    && !runtimeRequirements.Any(requirement => requirement.Kind == "PLATFORM_COPY"
                        && SameTarget(requirement.Operation, operand.Text)))
                    issues.Add($"{identity}: source COPY {operand.Text} contradicts the dependency export; no scanner edge substituted.");
            }
            else if (keyword == "CALL")
            {
                // A dynamic operand passes only with a verified constant proof on an exported runtime leaf,
                // and the export must then carry the resolved program, not the data name.
                var resolved = operand.IsLiteral ? operand.Text : runtimeRequirements.FirstOrDefault(requirement =>
                        requirement.Kind == "EXTERNAL_RUNTIME"
                        && requirement.Evidence.TryGetProperty("targetResolution", out var resolution)
                        && string.Equals(Text(resolution, "operand"), operand.Text, StringComparison.OrdinalIgnoreCase))
                    ?.Operation;
                if (resolved is null)
                    issues.Add($"{identity}: dynamic CALL target remains unresolved; no target was invented.");
                else if (!export.Any(edge => edge.Kind == "CALL" && SameTarget(edge.Name, resolved)))
                    issues.Add($"{identity}: source CALL {operand.Text} contradicts the dependency export; no scanner edge substituted.");
            }

            var unsupportedKind = keyword == "EXEC" && !operand.IsLiteral
                ? operand.Text.ToUpperInvariant() switch { "SQL" => "EXEC_SQL", "CICS" => "EXEC_CICS", _ => null }
                : keyword is "OPEN" or "READ" or "WRITE" or "REWRITE" or "CLOSE" or "DELETE" or "START"
                    ? "FILE_IO" : null;
            if (keyword == "EXEC" && unsupportedKind is not null)
            {
                inDialect = true;
                var operation = index + 2 < tokens.Count ? tokens[index + 2].Text : "";
                if (unsupportedKind == "EXEC_SQL"
                    && string.Equals(operation, "INCLUDE", StringComparison.OrdinalIgnoreCase)
                    && index + 4 < tokens.Count && !tokens[index + 3].IsLiteral
                    && string.Equals(tokens[index + 4].Text, "END-EXEC", StringComparison.OrdinalIgnoreCase)
                    && export.Any(edge => edge.Kind == "COPY" && SameTarget(edge.Name, tokens[index + 3].Text)))
                    continue;
                var requirement = remaining.FirstOrDefault(requirement => requirement.Kind == unsupportedKind
                    && string.Equals(requirement.Operation, operation, StringComparison.OrdinalIgnoreCase));
                if (requirement is not null)
                {
                    remaining.Remove(requirement);
                    continue;
                }
            }
            if (unsupportedKind == "FILE_IO")
            {
                // Native FILE_IO statements are bound to their SELECT entry and FD by the parser.
                var requirement = remaining.FirstOrDefault(requirement => requirement.Kind == "FILE_IO"
                    && string.Equals(requirement.Operation, keyword, StringComparison.OrdinalIgnoreCase));
                if (requirement is not null)
                {
                    remaining.Remove(requirement);
                    continue;
                }
            }
            if (unsupportedKind is not null)
                issues.Add($"{identity}: {unsupportedKind} source evidence cannot be represented by this dependency export shape at {keyword}; required inputs remain unresolved.");
        }
    }

    private readonly record struct SourceToken(string Text, bool IsLiteral = false);

    private static List<SourceToken> ContradictionTokens(IEnumerable<string> lines)
    {
        var tokens = new List<SourceToken>();
        var literal = new StringBuilder();
        char? quote = null;
        var identification = false;
        var documentaryParagraph = false;
        foreach (var raw in lines)
        {
            var fixedFormat = raw.Length > 6 && raw.Take(6).All(character => character is ' ' or >= '0' and <= '9')
                && (raw[6] is ' ' or '-' or '*' or '/' || raw[6] is 'D' or 'd' && raw.Length > 7 && raw[7] == ' ');
            if (fixedFormat && raw[6] is '*' or '/' or 'D' or 'd') continue;
            var line = fixedFormat ? raw[7..Math.Min(raw.Length, 72)] : raw;
            if (Regex.IsMatch(line, @"^\s*(?:IDENTIFICATION|ID)(?:\s+DIVISION\b|\s*$)", RegexOptions.IgnoreCase))
                identification = true;
            if (identification && Regex.IsMatch(line, @"^\s*(?:ENVIRONMENT|DATA|PROCEDURE)(?:\s+DIVISION\b|\s*$)", RegexOptions.IgnoreCase))
            {
                identification = false;
                documentaryParagraph = false;
            }
            if (identification && Regex.IsMatch(line,
                    @"^\s*(?:AUTHOR|INSTALLATION|DATE-WRITTEN|DATE-COMPILED|SECURITY|REMARKS)\s*\.", RegexOptions.IgnoreCase))
                documentaryParagraph = true;
            if (documentaryParagraph) continue;
            var index = 0;
            if (quote is not null && fixedFormat && raw[6] == '-')
            {
                // Fixed-format literal continuation repeats its delimiter; it does not close the literal.
                while (index < line.Length && char.IsWhiteSpace(line[index])) index++;
                if (index < line.Length && line[index] == quote) index++;
            }
            while (index < line.Length)
            {
                var character = line[index];
                if (quote is not null)
                {
                    if (character != quote)
                        literal.Append(character);
                    else if (index + 1 < line.Length && line[index + 1] == quote)
                    {
                        literal.Append(character);
                        index++;
                    }
                    else
                    {
                        tokens.Add(new SourceToken(literal.ToString(), IsLiteral: true));
                        literal.Clear();
                        quote = null;
                    }
                    index++;
                    continue;
                }
                if (character == '*' && index + 1 < line.Length && line[index + 1] == '>') break;
                if (character is '\'' or '"')
                {
                    quote = character;
                    index++;
                }
                else if (char.IsLetterOrDigit(character) || character is '_' or '-')
                {
                    var start = index++;
                    while (index < line.Length && (char.IsLetterOrDigit(line[index]) || line[index] is '_' or '-'))
                        index++;
                    tokens.Add(new SourceToken(line[start..index]));
                }
                else
                {
                    if (!char.IsWhiteSpace(character)) tokens.Add(new SourceToken(character.ToString()));
                    index++;
                }
            }
        }
        return tokens;
    }

    // Discovery reads positive root edges only; RequireVerified still rejects diagnostics and incomplete coverage.
    internal static IReadOnlyList<(string Kind, string Name)> ReadDiscoveredEdges(string path)
    {
        using var document = JsonDocument.Parse(File.ReadAllText(path));
        var edges = new List<(string Kind, string Name)>();
        if (document.RootElement.ValueKind != JsonValueKind.Object
            || !document.RootElement.TryGetProperty("dependencies", out var dependencies)
            || dependencies.ValueKind != JsonValueKind.Array)
            return edges;
        foreach (var node in dependencies.EnumerateArray().Where(node => node.ValueKind == JsonValueKind.Object))
        {
            var target = node.TryGetProperty("callTarget", out var callTarget) ? callTarget : node;
            if (Text(target, "name") is not { Length: > 0 } name) continue;
            var kind = node.TryGetProperty("dependencyKind", out var kindNode)
                ? kindNode.ValueKind == JsonValueKind.String ? kindNode.GetString() : null
                : Path.GetExtension(name).ToLowerInvariant() is ".cpy" or ".cpb" ? "COPY" : "CALL";
            if (kind is "EXTERNAL_RUNTIME" or "CICS_LINK" or "CICS_RUN" or "IDMS_TRANSFER") kind = "CALL";
            if (kind is not ("COPY" or "CALL")
                || kind == "CALL" && target.TryGetProperty("programReferenceType", out var referenceType)
                && referenceType.ToString().Contains("DYNAMIC", StringComparison.OrdinalIgnoreCase))
                continue;
            edges.Add((kind, name));
        }
        return edges.Distinct().ToList();
    }

    private sealed record ExportTree(
        IReadOnlyList<(string Kind, string Name)> Direct,
        IReadOnlyList<(string Kind, string Name)> Supporting,
        IReadOnlyList<RuntimeImplementationRequirement> RuntimeRequirements,
        IReadOnlyList<JsonElement> DerivedInputs);

    private static ExportTree ReadExportTree(string path, string identity, bool requireIdentity, List<string>? diagnosticSink = null)
    {
        var rootElement = ParseJsonRoot(path);
        if (requireIdentity && (!rootElement.TryGetProperty("callTarget", out var rootTarget)
            || !rootTarget.TryGetProperty("name", out var rootName)
            || rootName.ValueKind != JsonValueKind.String
            || !(string.Equals(rootName.GetString(), Path.GetFileName(identity), StringComparison.OrdinalIgnoreCase)
                || string.Equals(rootName.GetString(), identity, StringComparison.Ordinal))))
            throw new InvalidDataException($"{identity}: dependency export source identity mismatch.");
        if (requireIdentity && NativeProducer.Of(rootElement) != NativeProducer.Current)
            throw new InvalidDataException($"{identity}: dependency export producer does not match the evidence producer " +
                $"{NativeProducer.Current}.");
        var direct = new List<(string Kind, string Name)>();
        var supporting = new List<(string Kind, string Name)>();
        var runtimeRequirements = new List<RuntimeImplementationRequirement>();
        var derivedInputs = new List<JsonElement>();
        Visit(rootElement, depth: 0, identity);
        return new ExportTree(direct.Distinct().ToList(), supporting.Distinct().ToList(),
            runtimeRequirements, derivedInputs);

        void Visit(JsonElement node, int depth, string program)
        {
            var owner = program;
            if (node.ValueKind != JsonValueKind.Object)
                throw new InvalidDataException("unrecognized dependency export node.");
            if (node.TryGetProperty("dependencyDiagnostics", out var diagnostics)
                && (diagnostics.ValueKind != JsonValueKind.Array || diagnostics.GetArrayLength() > 0))
            {
                if (diagnosticSink is null || diagnostics.ValueKind != JsonValueKind.Array)
                    throw new InvalidDataException($"unresolved parser dependency diagnostics at depth {depth}: {diagnostics}");
                diagnosticSink.AddRange(diagnostics.EnumerateArray().Select(d => d.ToString()));
            }
            if (node.TryGetProperty("dependencyDerivedInputs", out var derived))
            {
                if (derived.ValueKind != JsonValueKind.Array)
                    throw new InvalidDataException("native derived inputs must be an array.");
                foreach (var binding in derived.EnumerateArray())
                {
                    if (Text(binding, "kind") != "BMS_LAYOUT")
                        throw new InvalidDataException("unsupported native derived input.");
                    derivedInputs.Add(binding.Clone());
                }
            }
            var target = node.TryGetProperty("callTarget", out var callTarget) ? callTarget : node;
            if (depth > 0 && target.TryGetProperty("name", out var programName)
                && programName.ValueKind == JsonValueKind.String)
                program = programName.GetString() ?? program;
            if (node.TryGetProperty("dependencyDialectStatements", out var statements))
            {
                if (statements.ValueKind != JsonValueKind.Array)
                    throw new InvalidDataException("native dialect statements must be an array.");
                foreach (var statement in statements.EnumerateArray())
                {
                    if (statement.ValueKind != JsonValueKind.Object
                        || !statement.TryGetProperty("kind", out var kind)
                        || kind.ValueKind != JsonValueKind.String
                        || kind.GetString() is not ("EXEC_CICS" or "EXEC_SQL" or "FILE_IO")
                        || !statement.TryGetProperty("operation", out var operation)
                        || operation.ValueKind != JsonValueKind.String
                        || string.IsNullOrWhiteSpace(operation.GetString()))
                        throw new InvalidDataException("native dialect statement has invalid kind/operation.");
                    if (!statement.TryGetProperty("bindingStatus", out var binding)
                        || binding.ValueKind != JsonValueKind.String || binding.GetString() != "complete"
                        || !statement.TryGetProperty("grammarRule", out var grammar)
                        || grammar.ValueKind != JsonValueKind.String
                        || !statement.TryGetProperty("sourceText", out var text)
                        || text.ValueKind != JsonValueKind.String || string.IsNullOrWhiteSpace(text.GetString())
                        || !statement.TryGetProperty("syntax", out var syntax)
                        || !ValidSyntax(syntax) || NativeProducer.NodeName(syntax) is not { } syntaxRule
                        || syntaxRule != grammar.GetString()
                        || kind.GetString() == "EXEC_SQL"
                        && (!statement.TryGetProperty("semanticStatus", out var semanticStatus)
                            || semanticStatus.ValueKind != JsonValueKind.String || semanticStatus.GetString() != "complete"
                            || !statement.TryGetProperty("semanticSyntax", out var semanticSyntax)
                            || !ValidSyntax(semanticSyntax)
                            || !NativeProducer.IsRule(semanticSyntax, "StartSqlRuleContext")))
                        throw new InvalidDataException("native dialect statement lacks complete parsed syntax/bindings.");
                    runtimeRequirements.Add(new(program, kind.GetString()!, operation.GetString()!, statement.Clone()));
                }
            }
            if (depth > 0)
            {
                if (!target.TryGetProperty("name", out var nameNode) || nameNode.ValueKind != JsonValueKind.String
                    || string.IsNullOrWhiteSpace(nameNode.GetString()))
                    throw new InvalidDataException("dependency export target has no name.");
                var name = nameNode.GetString()!;
                var kind = node.TryGetProperty("dependencyKind", out var kindNode)
                    ? kindNode.GetString()
                    : Path.GetExtension(name).ToLowerInvariant() is ".cpy" or ".cpb" ? "COPY" : "CALL";
                if (kind is not ("COPY" or "CALL" or "EXTERNAL_CONTROL" or "EXTERNAL_RUNTIME" or "CICS_LINK" or "CICS_RUN" or "IDMS_TRANSFER" or "PLATFORM_COPY"))
                    throw new InvalidDataException($"unsupported explicit dependency kind {kind} for {name}.");
                if (target.TryGetProperty("programReferenceType", out var referenceType)
                    && kind is "CALL" or "EXTERNAL_RUNTIME" or "CICS_LINK" or "CICS_RUN" or "IDMS_TRANSFER"
                    && referenceType.ToString().Contains("DYNAMIC", StringComparison.OrdinalIgnoreCase))
                    throw new InvalidDataException($"unresolved dynamic CALL {name}; no target was invented.");
                if (kind == "EXTERNAL_RUNTIME")
                {
                    if (Text(target, "programReferenceType") != "STATIC"
                        || !node.TryGetProperty("runtimeContractBindingComplete", out var bound)
                        || bound.ValueKind != JsonValueKind.True
                        || !node.TryGetProperty("dependencyAnalysisComplete", out var analyzed)
                        || analyzed.ValueKind != JsonValueKind.False
                        || node.TryGetProperty("sourcePath", out var body) && body.ValueKind != JsonValueKind.Null
                        || node.TryGetProperty("sourceSha256", out var bodyHash) && bodyHash.ValueKind != JsonValueKind.Null
                        || !node.TryGetProperty("dependencies", out var children)
                        || children.ValueKind != JsonValueKind.Array || children.GetArrayLength() != 0
                        || !node.TryGetProperty("runtimeContract", out var contract)
                        || !ValidRuntimeContract(contract, name))
                        throw new InvalidDataException($"invalid documented platform-service binding for {name}; no COBOL body was parsed.");
                    runtimeRequirements.Add(new(owner, "EXTERNAL_RUNTIME", name, contract.Clone()));
                }
                if (kind == "PLATFORM_COPY")
                    runtimeRequirements.Add(ReadPlatformCopy(node, owner, name));
                if (kind is not ("EXTERNAL_CONTROL" or "PLATFORM_COPY"))
                {
                    var edgeKind = kind is "EXTERNAL_RUNTIME" or "CICS_LINK" or "CICS_RUN" or "IDMS_TRANSFER" ? "CALL" : kind;
                    supporting.Add((edgeKind, name));
                    if (depth == 1) direct.Add((edgeKind, name));
                }
            }
            if (node.TryGetProperty("dependencies", out var dependencies))
            {
                if (dependencies.ValueKind != JsonValueKind.Array)
                    throw new InvalidDataException("dependency export dependencies must be an array.");
                foreach (var dependency in dependencies.EnumerateArray())
                    Visit(dependency, depth + 1, program);
            }
            else if (depth == 0)
                throw new InvalidDataException($"{identity}: dependency export has no explicit dependency array.");
        }
    }

    private static bool ValidSyntax(JsonElement syntax)
    {
        if (syntax.ValueKind != JsonValueKind.Object) return false;
        if (syntax.TryGetProperty("token", out var token))
            return token.ValueKind == JsonValueKind.String && syntax.EnumerateObject().Count() == 1;
        if (NativeProducer.IsStarforge)
            return NativeProducer.IsStarforgeNode(syntax) && syntax.GetProperty("children").EnumerateArray().All(ValidSyntax);
        return syntax.TryGetProperty("rule", out var rule) && rule.ValueKind == JsonValueKind.String
            && syntax.TryGetProperty("children", out var children) && children.ValueKind == JsonValueKind.Array
            && children.EnumerateArray().All(ValidSyntax);
    }

    private static string? Text(JsonElement element, string property) =>
        element.ValueKind == JsonValueKind.Object && element.TryGetProperty(property, out var value)
            && value.ValueKind == JsonValueKind.String ? value.GetString() : null;

    // Omitted DYNAMIC is IBM CICS DYNAMIC(NO); the exporter records that as dynamicProvenance=cics-default.
    private static bool ValidProgramAttributes(JsonElement attributes)
    {
        if (attributes.ValueKind != JsonValueKind.Object
            || Text(attributes, "language") != "COBOL" || Text(attributes, "dynamic") != "NO")
            return false;
        var names = attributes.EnumerateObject().Select(property => property.Name).ToArray();
        // IBM CICS runs COBOL under Language Environment with LANGUAGE(COBOL) or a blank LANGUAGE.
        return names.Length == 2
            || names.Length == 3 && Text(attributes, "dynamicProvenance") == "cics-default"
            || names.Length == 3 && Text(attributes, "languageProvenance") == "cics-blank-language-environment"
            || names.Length == 4 && Text(attributes, "dynamicProvenance") == "cics-default"
                && Text(attributes, "languageProvenance") == "cics-blank-language-environment";
    }

    private static void ValidateBmsLayouts(string identity, DependencyEvidence evidence,
        IReadOnlyList<JsonElement> bindings, string sourceRoot, List<string> issues)
    {
        foreach (var source in evidence.Definitions.Where(definition => definition.Kind == "BMS").Distinct())
        {
            // A supplied symbolic map is parsed through its preprocessed COPY_INPUT; a generated map is the COPY.
            var parsed = evidence.Definitions.Where(definition => definition.Kind == "COPY_INPUT"
                && SameTarget(definition.Name, source.Name)).Distinct().ToArray();
            var copies = parsed.Length > 0 ? parsed : evidence.Definitions.Where(definition => definition.Kind == "COPY"
                && SameTarget(definition.Name, source.Name)).Distinct().ToArray();
            var layouts = evidence.Definitions.Where(definition => definition.Kind == "BMS_LAYOUT"
                && SameTarget(definition.Name, source.Name)).Distinct().ToArray();
            if (copies.Length != 1 || layouts.Length != 1
                || !IsWithin(source.Path, sourceRoot) || !IsWithin(layouts[0].Path, sourceRoot)
                || !IsWithin(copies[0].Path, sourceRoot))
            {
                issues.Add($"{identity}: BMS {source.Name} lacks one grounded symbolic layout and COPY.");
                continue;
            }
            var proof = ParseJsonRoot(layouts[0].Path);
            if (proof.ValueKind != JsonValueKind.Object
                || !proof.TryGetProperty("schemaVersion", out var version) || version.ValueKind != JsonValueKind.Number
                || !version.TryGetInt32(out var number) || number != 1
                || Text(proof, "producer") != "bms-symbolic-map/layout-v1" || Text(proof, "status") != "complete"
                || Text(proof, "sourceSha256") != source.Sha256 || Text(proof, "outputSha256") != copies[0].Sha256
                || !proof.TryGetProperty("maps", out var maps) || maps.ValueKind != JsonValueKind.Array || maps.GetArrayLength() == 0
                || !bindings.Any(binding => SameTarget(Text(binding, "name") ?? "", source.Name)
                    && Text(binding, "sourceSha256") == source.Sha256
                    && Text(binding, "outputSha256") == copies[0].Sha256
                    && Text(binding, "layoutSha256") == layouts[0].Sha256))
                issues.Add($"{identity}: BMS {source.Name} layout differs from its original source, COPY or native derivation.");
        }
    }

    private static bool ValidParameters(JsonElement definition) =>
        definition.TryGetProperty("parameters", out var parameters) && parameters.ValueKind == JsonValueKind.Array
        && parameters.EnumerateArray().All(parameter => parameter.ValueKind == JsonValueKind.Object
            && Text(parameter, "passing") == "BY REFERENCE"
            && Text(parameter, "direction") is "in" or "out" or "inout"
            && !string.IsNullOrWhiteSpace(Text(parameter, "name"))
            && !string.IsNullOrWhiteSpace(Text(parameter, "representation")));

    private static bool ValidRuntimeContract(JsonElement binding, string name)
    {
        if (Text(binding, "name") != name
            || Text(binding, "resolutionKind") != "documented-platform-contract"
            || Text(binding, "runtimeMapping") != "unverified"
            || !binding.TryGetProperty("definition", out var definition) || definition.ValueKind != JsonValueKind.Object
            || binding.TryGetProperty("targetResolution", out var resolution)
                && !RektEvidence.DynamicCallResolutionBound(JsonNode.Parse(resolution.GetRawText()), name))
            return false;
        if (Text(definition, "kind") == "estate-assembler-routine")
            return !RektEvidence.RuntimeDocumentation.ContainsKey(name)
                && AssemblerRoutineProblem(name, definition, null, null) is null;
        return RektEvidence.RuntimeDocumentation.TryGetValue(name, out var expected)
            && Text(definition, "kind") == "documented-platform-service"
            && Text(definition, "platform") == expected.Platform
            && definition.TryGetProperty("documentation", out var documentation)
            && documentation.ValueKind == JsonValueKind.Array
            && documentation.EnumerateArray().Any(reference => reference.ValueKind == JsonValueKind.String
                && reference.GetString() == expected.Reference)
            && ValidParameters(definition)
            && definition.GetProperty("parameters").GetArrayLength() == expected.Count;
    }

    private static string? AssemblerRoutineProblem(string name, JsonElement definition, string? sourceRoot, string? estate) =>
        RektEvidence.AssemblerRoutineProblem(name, JsonNode.Parse(definition.GetRawText()), sourceRoot, estate);

    private static void ValidateTransactions(string identity, DependencyEvidence evidence,
        ExportTree tree, string sourceRoot, List<string> issues)
    {
        foreach (var requirement in tree.RuntimeRequirements.Where(requirement =>
                     requirement.Kind == "EXEC_CICS" && requirement.Operation is "RUN" or "RETURN"))
        {
            var continuation = requirement.Operation == "RETURN";
            if (continuation && CicsOperands(requirement.Evidence.GetProperty("syntax"), "TRANSID").Count == 0)
                continue;
            if (!requirement.Evidence.TryGetProperty("resourceBindings", out var resources)
                || resources.ValueKind != JsonValueKind.Array)
            {
                issues.Add($"{identity}: {requirement.Operation} lacks grounded transaction routing.");
                continue;
            }
            var transactions = resources.EnumerateArray()
                .Where(binding => Text(binding, "kind") == "CICS_TRANSACTION").ToArray();
            if (transactions.Length == 0)
                issues.Add($"{identity}: {requirement.Operation} lacks grounded transaction routing.");
            foreach (var transaction in transactions)
            {
                if (!transaction.TryGetProperty("attributes", out var attributes)
                    || !RektEvidence.CicsTransactionAttributesValid(JsonNode.Parse(attributes.GetRawText()))
                    || !Bound(transaction, "CICS_TRANSACTION")
                    || !transaction.TryGetProperty("programBinding", out var program)
                    || Text(program, "kind") != "CICS_PROGRAM"
                    || Text(program, "name") != Text(attributes, "program") || !Bound(program, "CICS_PROGRAM")
                    || !program.TryGetProperty("attributes", out var programAttributes)
                    || !ValidProgramAttributes(programAttributes)
                    || !continuation && !tree.Supporting.Any(edge => edge.Kind == "CALL"
                        && SameTarget(edge.Name, Text(program, "name") ?? ""))
                    || Text(program, "programSourcePath") is not { } programSourcePath
                    || !DependencyEvidencePaths.IsAnyPlatformAbsolute(programSourcePath)
                    || !evidence.Definitions.Any(definition => definition.Kind == (continuation ? "CICS_CONTINUATION" : "CALL")
                        && SameTarget(definition.Name, Text(program, "name") ?? "")
                        && definition.Sha256 == Text(program, "programSourceSha256")
                        && DependencyEvidencePaths.FileName(definition.Path) == DependencyEvidencePaths.FileName(programSourcePath)
                        && IsWithin(definition.Path, sourceRoot))
                    || !transaction.TryGetProperty("targetResolution", out var resolution)
                    || !continuation && Text(resolution, "kind") is not ("literal" or "bounded-varying-string")
                    || continuation && (transactions.Length != 1
                        || Text(transaction, "controlEffect") != "transaction-continuation"
                        || CicsOperands(requirement.Evidence.GetProperty("syntax"), "TRANSID").Count != 1
                        || CicsConstantOperand(CicsOperands(requirement.Evidence.GetProperty("syntax"), "TRANSID")[0],
                            resolution, 4, 4) is not { } continuationName
                        || continuationName != Text(transaction, "name")
                        || !evidence.Definitions.Any(definition => definition.Kind == "CICS_CONTINUATION_SOURCE"
                            && SameTarget(definition.Name, Text(program, "name") ?? "")
                            && IsWithin(definition.Path, sourceRoot))))
                    issues.Add($"{identity}: {requirement.Operation} transaction {Text(transaction, "name")} lacks a local catalog, finite target proof or supplied program source.");
            }
            var bounded = transactions.Where(transaction => transaction.TryGetProperty("targetResolution", out var resolution)
                && Text(resolution, "kind") == "bounded-varying-string").ToArray();
            if (bounded.Length > 0)
            {
                var proof = bounded[0].GetProperty("targetResolution");
                if (bounded.Length != transactions.Length
                    || Text(proof, "usageProof") != "single-native-program:unconditional-string-with-read-only-target-and-counter-uses"
                    || new[] { "definitionSyntax", "counterDefinitionSyntax", "loopHeaderSyntax", "stringSyntax" }
                        .Any(property => !proof.TryGetProperty(property, out var syntax) || !ValidSyntax(syntax))
                    || !proof.TryGetProperty("transactionNames", out var names) || names.ValueKind != JsonValueKind.Array
                    || !names.EnumerateArray().Select(name => name.ValueKind == JsonValueKind.String ? name.GetString() : null)
                        .SequenceEqual(transactions.Select(transaction => Text(transaction, "name")))
                    || bounded.Any(transaction => !JsonElement.DeepEquals(proof, transaction.GetProperty("targetResolution"))))
                    issues.Add($"{identity}: RUN finite transaction set differs from its native construction proof.");
            }
        }

        bool Bound(JsonElement binding, string kind) =>
            !string.IsNullOrWhiteSpace(Text(binding, "sourcePath"))
            && DependencyEvidencePaths.IsAnyPlatformAbsolute(Text(binding, "sourcePath"))
            && evidence.Definitions.Any(definition => definition.Kind == kind
                && definition.Name == Text(binding, "name") && definition.Sha256 == Text(binding, "sourceSha256")
                && IsWithin(definition.Path, sourceRoot)
                && DependencyEvidencePaths.FileName(definition.Path) == DependencyEvidencePaths.FileName(Text(binding, "sourcePath")));
    }

    private enum ProfileSection { RuntimeContract, SqlSchema, SuppliedTdQueue }

    private static void ValidateProfiles(string identity, DependencyEvidence evidence,
        IReadOnlyList<RuntimeImplementationRequirement> requirements, string sourceRoot, List<string> issues)
    {
        foreach (var requirement in requirements)
        {
            if (requirement.Kind == "EXTERNAL_RUNTIME")
            {
                Validate(requirement.Evidence, "RUNTIME_CONTRACT", requirement.Operation, ProfileSection.RuntimeContract);
                if (requirement.Evidence.TryGetProperty("definition", out var routine)
                    && Text(routine, "kind") == "estate-assembler-routine")
                {
                    var estate = identity.Replace('\\', '/').Split('/')[0];
                    var problem = AssemblerRoutineProblem(requirement.Operation, routine, sourceRoot, estate);
                    var sources = new[] { routine }.Concat(routine.GetProperty("includes").EnumerateArray());
                    if (problem is not null || !sources.All(source => evidence.Definitions.Any(definition =>
                            definition.Kind == "ASSEMBLER_SOURCE" && definition.Sha256 == Text(source, "sourceSha256")
                            && IsWithin(definition.Path, sourceRoot)
                            && Path.GetFullPath(definition.Path) == Path.GetFullPath(Path.Combine(sourceRoot, Text(source, "source")!)))))
                        issues.Add($"{identity}: assembler routine {requirement.Operation} is not a closed hash-bound estate source: {problem ?? "missing ASSEMBLER_SOURCE evidence"}.");
                }
            }
            else if (requirement.Kind == "EXEC_CICS"
                     && requirement.Evidence.TryGetProperty("resourceBindings", out var cicsBindings)
                     && cicsBindings.ValueKind == JsonValueKind.Array)
            {
                foreach (var binding in cicsBindings.EnumerateArray().Where(binding => Text(binding, "definitionScope") == "cics-supplied"))
                {
                    if (Text(binding, "kind") != "CICS_TDQUEUE" || Text(binding, "name") is not { } queue
                        || !binding.TryGetProperty("definition", out var supplied)
                        || !RektEvidence.CicsSuppliedTdQueueValid(queue, JsonNode.Parse(supplied.GetRawText())))
                        issues.Add($"{identity}: CICS-supplied TD queue {Text(binding, "name")} is not a documented IBM queue.");
                    else
                        Validate(binding, "CICS_TDQUEUE", queue, ProfileSection.SuppliedTdQueue);
                }
            }
            else if (requirement.Kind == "EXEC_SQL"
                     && requirement.Evidence.TryGetProperty("resourceBindings", out var bindings)
                     && bindings.ValueKind == JsonValueKind.Array)
                foreach (var binding in bindings.EnumerateArray())
                {
                    if (binding.TryGetProperty("qualification", out var qualification))
                        Validate(qualification, "ANALYSIS_PROFILE", Text(qualification, "profileName"), ProfileSection.SqlSchema);
                    if (Text(binding, "definitionScope") != "explicit-sql-catalog") continue;
                    var declarations = evidence.Definitions.Where(definition => definition.Kind == "SQL_DECLARATION"
                        && definition.Name == Text(binding, "name")
                        && definition.Sha256 == Text(binding, "sourceSha256")
                        && IsWithin(definition.Path, sourceRoot)).ToArray();
                    if (Text(binding, "kind") != "SQL_RELATION" || declarations.Length != 1
                        || string.IsNullOrWhiteSpace(Text(binding, "sourcePath"))
                        || !DependencyEvidencePaths.IsAnyPlatformAbsolute(Text(binding, "sourcePath"))
                        || declarations.Length == 1
                        && DependencyEvidencePaths.FileName(declarations[0].Path) != DependencyEvidencePaths.FileName(Text(binding, "sourcePath"))
                        || !binding.TryGetProperty("definitionSyntax", out var declarationSyntax)
                        || !NativeProducer.IsRule(declarationSyntax, "Dbs_declare_tableContext"))
                        issues.Add($"{identity}: SQL declaration {Text(binding, "name")} lacks a hash-bound source catalog.");
                }
        }

        void Validate(JsonElement binding, string kind, string? name, ProfileSection section)
        {
            var definitions = evidence.Definitions.Where(definition => definition.Kind == kind
                && definition.Name == name && definition.Sha256 == Text(binding, "sourceSha256")).ToArray();
            if (Text(binding, "profileKind") != "target-port" || string.IsNullOrWhiteSpace(Text(binding, "profileName"))
                || definitions.Length != 1)
            {
                issues.Add($"{identity}: {kind} {name} lacks a hash-bound explicit target profile.");
                return;
            }
            var profile = ParseJsonRoot(definitions[0].Path);
            var valid = profile.TryGetProperty("schemaVersion", out var version)
                && version.ValueKind == JsonValueKind.Number && version.TryGetInt32(out var number) && number == 1
                && Text(profile, "profileKind") == Text(binding, "profileKind")
                && Text(profile, "profileName") == Text(binding, "profileName");
            if (section != ProfileSection.SqlSchema)
                valid = valid && profile.TryGetProperty(section == ProfileSection.RuntimeContract ? "runtimeContracts" : "cicsSuppliedTdQueues",
                        out var contracts)
                    && contracts.ValueKind == JsonValueKind.Object && contracts.TryGetProperty(name!, out var definition)
                    && binding.TryGetProperty("definition", out var exported) && JsonElement.DeepEquals(definition, exported);
            else
                valid = valid && !string.IsNullOrWhiteSpace(Text(binding, "schema"))
                    && Text(profile, "sqlDefaultSchema") == Text(binding, "schema");
            if (!valid) issues.Add($"{identity}: {kind} {name} differs from its current configured profile.");
        }
    }
}
