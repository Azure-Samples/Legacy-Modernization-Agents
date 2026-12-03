using System.Collections.Concurrent;
using System.Globalization;
using System.Text;
using System.Text.Json;
using System.Text.Json.Serialization;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using Microsoft.Extensions.Logging.Abstractions;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

// Authoritative whole-estate and selected-program conversion readiness shared across CLI, portal and MCP chat.
public sealed record EstateReadiness(
    IReadOnlyList<ProgramConversionPlan> Programs,
    string SourceFolder,
    string FactsFolder,
    DateTime CheckedAt,
    string? SelectionError = null)
{
    public string? SourceFolderId { get; init; }
    public AssistedConversionPlan? Assisted { get; init; }
    public string? AssistedSelectionError { get; init; }

    public bool AssistedAllowed => Assisted is { } plan && plan.Programs.Any(p => AssistedLabels.Converts(p.Label))
        && SelectionError is null && AssistedSelectionError is null;

    public bool StrictAllowed => Programs.Count > 0
        && Programs.All(p => p.Status == "eligible") && SelectionError is null;

    public bool DraftAllowed => Programs.Any(p => p.Status == "eligible") && SelectionError is null;

    public bool Allows(string mode) => mode switch
    {
        "assisted" => AssistedAllowed,
        "strict" => StrictAllowed,
        "draft" => DraftAllowed,
        "partial" => true,
        _ => false
    };

    public string BlockedMessageFor(string mode) => mode == "assisted"
        ? SelectionError ?? AssistedSelectionError
          ?? "Conversion will not start: the dependency evidence blocks or skips (low confidence) every selected program. "
          + "Each program lists what is wrong, where, why and how to fix it."
        : BlockedMessage;

    public string BlockedMessage => SelectionError
        ?? "Conversion will not start: the selected programs lack valid program dependency evidence. "
        + "Review the per-program blockers, supply the real inputs and regenerate matching parser evidence and facts. "
        + "Parsed structure alone does not establish dependency readiness.";

    // Every external and generated artifact whose contents participate in readiness verification.
    public static IEnumerable<string> ReferencedInputs(string sourceFolder, string factsFolder, IEnumerable<string> programs)
    {
        using var scope = VerificationCache.EnsureScope();
        var paths = new HashSet<string>(StringComparer.Ordinal);
        foreach (var rulePath in AssistedConversionPlanner.ExistingRulePaths(sourceFolder))
            paths.Add(rulePath);
        foreach (var program in programs)
        {
            var evidencePath = DependencyEvidenceGate.GetEvidencePath(factsFolder, program);
            if (File.Exists(evidencePath)) paths.Add(Path.GetFullPath(evidencePath));
            var warningsPath = Path.Combine(Path.GetDirectoryName(evidencePath)!, "parse-warnings.json");
            if (File.Exists(warningsPath)) paths.Add(Path.GetFullPath(warningsPath));
            var factsPath = Path.Combine(factsFolder, SourcePathHelper.ToOsRelativePath(program) + ProgramFactsArtifactLocator.FactsSuffix);
            if (File.Exists(factsPath)) paths.Add(Path.GetFullPath(factsPath));
            try
            {
                if (DependencyEvidenceGate.LoadEvidence(factsFolder, program, sourceFolder) is not { } evidence) continue;
                if (!string.IsNullOrWhiteSpace(evidence.ExportPath) && File.Exists(evidence.ExportPath))
                    paths.Add(Path.GetFullPath(evidence.ExportPath));
                foreach (var def in evidence.Definitions)
                    if (!string.IsNullOrWhiteSpace(def.Path) && Path.IsPathFullyQualified(def.Path) && File.Exists(def.Path))
                        paths.Add(Path.GetFullPath(def.Path));
            }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException
                or JsonException or ArgumentException or NotSupportedException)
            { }
        }
        return paths;
    }

    public static async Task<EstateReadiness> AssessAsync(
        string sourceRoot, string factsRoot, IReadOnlyList<string>? selectors = null,
        CancellationToken ct = default)
    {
        var scope = EstateEvidenceScope.Resolve(sourceRoot, factsRoot, selectors);
        if (scope.Widened) sourceRoot = scope.SourceRoot;
        sourceRoot = Path.GetFullPath(sourceRoot);
        factsRoot = Path.GetFullPath(factsRoot);

        var files = (await new FileHelper(NullLogger<FileHelper>.Instance)
                .ScanDirectoryForCobolFilesAsync(sourceRoot))
            .Where(file => !file.IsCopybook).ToList();
        ct.ThrowIfCancellationRequested();
        if (scope.Widened || selectors is { Count: > 0 })
        {
            files = ProgramSelection.Apply(files, scope.Widened ? scope.Selection : selectors, out var unmatched);
            if (unmatched.Count > 0)
                throw new ArgumentException($"Selected programs are not present: {string.Join(", ", unmatched)}.");
        }

        return await Task.Run(() =>
        {
            ct.ThrowIfCancellationRequested();
            using var cacheScope = VerificationCache.EnsureScope();
            var catalog = ProgramSourceCatalog.FromStagingDirectory(sourceRoot);
            var inventory = new DependencyInputInventory(sourceRoot);
            var precomputedInputs = new ConcurrentDictionary<string, DependencyInputInventoryResult>(StringComparer.Ordinal);
            var captured = ExecutionContext.Capture();

            if (files.Count > 1)
            {
                Parallel.For(0, files.Count, index =>
                {
                    void ReadInventory()
                    {
                        var identity = SourcePathHelper.NormalizeRelativePath(Path.GetRelativePath(sourceRoot, files[index].FilePath));
                        precomputedInputs[identity] = inventory.Read(factsRoot, identity);
                    }
                    if (captured is not null) ExecutionContext.Run(captured, _ => ReadInventory(), null);
                    else ReadInventory();
                });
            }
            else if (files.Count == 1)
            {
                var identity = SourcePathHelper.NormalizeRelativePath(Path.GetRelativePath(sourceRoot, files[0].FilePath));
                precomputedInputs[identity] = inventory.Read(factsRoot, identity);
            }

            var gate = new DependencyEvidenceGate(factsRoot);
            var plans = DraftConversionPlanner.AssessCore(
                gate, factsRoot, files, sourceRoot,
                propagateSelectedCallees: selectors is not null, catalog, precomputedInputs).Programs;

            string? error = null;
            if (selectors is not null)
            {
                var eligible = plans.Where(p => p.Status == "eligible").Select(p => p.Program)
                    .ToHashSet(StringComparer.Ordinal);
                var selected = files.Where(file => eligible.Contains(DependencyEvidenceGate.Identity(file, sourceRoot))).ToList();
                if (selected.Count > 0)
                {
                    try { gate.RequireVerified(selected, sourceRoot, null, catalog); }
                    catch (InvalidDataException ex) { error = ex.Message; }
                }
            }

            var conversion = new ConversionSettings();
            var thresholds = new AssistedThresholds(conversion.AssumptionLimit, conversion.AssumptionShare);
            var assisted = AssistedConversionPlanner.AssessCore(
                gate, factsRoot, files, sourceRoot, thresholds, null, catalog, precomputedInputs);

            string? assistedError = null;
            if (selectors is not null)
            {
                var converting = assisted.Converting.Select(p => p.Program).ToHashSet(StringComparer.Ordinal);
                var selected = files.Where(file => converting.Contains(DependencyEvidenceGate.Identity(file, sourceRoot))).ToList();
                if (selected.Count > 0)
                {
                    AssistedConversionScope.Set(assisted);
                    try { gate.RequireVerified(selected, sourceRoot, null, catalog); }
                    catch (InvalidDataException ex) { assistedError = ex.Message; }
                    finally { AssistedConversionScope.Clear(); }
                }
            }

            return new EstateReadiness(plans, sourceRoot, factsRoot, DateTime.UtcNow, error)
            {
                Assisted = assisted,
                AssistedSelectionError = assistedError,
            };
        }, ct);
    }
}

// Portable stamp-validated disk snapshot at <factsRoot>/estate-readiness.json.
// Display and chat reuse a stamp-valid snapshot in milliseconds; conversion launch still runs live SHA-256 verification.
public static class EstateReadinessSnapshot
{
    public const string FileName = "estate-readiness.json";
    private const string RepoPrefix = "@repo/";
    private const string RepoToken = "@repo";

    private static readonly JsonSerializerOptions Json = new()
    {
        WriteIndented = true,
        PropertyNamingPolicy = JsonNamingPolicy.CamelCase,
        DefaultIgnoreCondition = JsonIgnoreCondition.WhenWritingNull,
    };

    public static string GetSnapshotPath(string factsRoot) => Path.Combine(factsRoot, FileName);

    public static bool HasEvidence(string factsRoot)
    {
        if (!Directory.Exists(factsRoot)) return false;
        if (File.Exists(GetSnapshotPath(factsRoot))) return true;
        try
        {
            return Directory.EnumerateFiles(factsRoot, "dependency-evidence.json", SearchOption.AllDirectories).Any();
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException)
        {
            return false;
        }
    }

    public static async Task<EstateReadiness> LoadOrAssessAsync(
        string repoRoot, string sourceRoot, string factsRoot,
        CancellationToken ct = default, bool forceRefresh = false)
    {
        repoRoot = Path.GetFullPath(repoRoot);
        sourceRoot = Path.GetFullPath(sourceRoot);
        factsRoot = Path.GetFullPath(factsRoot);

        if (!forceRefresh && TryLoadValid(repoRoot, sourceRoot, factsRoot) is { } cached)
            return cached;

        var live = await EstateReadiness.AssessAsync(sourceRoot, factsRoot, selectors: null, ct);
        TrySave(repoRoot, live);
        return live;
    }

    public static bool TrySave(string repoRoot, EstateReadiness readiness)
    {
        try
        {
            repoRoot = Path.GetFullPath(repoRoot);
            var factsRoot = Path.GetFullPath(readiness.FactsFolder);
            var sourceRoot = Path.GetFullPath(readiness.SourceFolder);
            if (!Directory.Exists(factsRoot)) return false;
            if (!TryToPortable(repoRoot, sourceRoot, out var portableSource)
                || !TryToPortable(repoRoot, factsRoot, out var portableFacts))
                return false;

            var allInputs = new HashSet<string>(StringComparer.Ordinal);
            foreach (var p in readiness.Programs)
            {
                var src = Path.GetFullPath(Path.Combine(sourceRoot, SourcePathHelper.ToOsRelativePath(p.Program)));
                if (File.Exists(src)) allInputs.Add(src);
            }
            var copybookIdentities = Directory.Exists(sourceRoot)
                ? SourceTypeRegistry.EnumerateCopybookFiles(sourceRoot)
                    .Select(path =>
                    {
                        allInputs.Add(Path.GetFullPath(path));
                        return SourcePathHelper.NormalizeRelativePath(Path.GetRelativePath(sourceRoot, path));
                    })
                    .OrderBy(p => p, StringComparer.Ordinal).ToList()
                : [];
            foreach (var input in EstateReadiness.ReferencedInputs(sourceRoot, factsRoot, readiness.Programs.Select(p => p.Program)))
                allInputs.Add(Path.GetFullPath(input));

            var stamps = new List<FileStampEntry>(allInputs.Count);
            foreach (var fullPath in allInputs.OrderBy(p => p, StringComparer.Ordinal))
            {
                if (!TryToPortable(repoRoot, fullPath, out var portablePath))
                    return false; // Refuse to write external machine paths into portable output/rekt artifacts.
                var info = new FileInfo(fullPath);
                if (!info.Exists) return false;
                stamps.Add(new FileStampEntry(portablePath, info.Length, info.LastWriteTimeUtc.Ticks));
            }

            var ruleStamps = new List<string>();
            foreach (var rulePath in AssistedConversionPlanner.ExistingRulePaths(sourceRoot))
            {
                if (!TryToPortable(repoRoot, rulePath, out var portableRule)) return false;
                ruleStamps.Add(portableRule);
            }

            var settings = new ConversionSettings();
            var document = new SnapshotDocument(
                SchemaVersion: 1,
                SourceFolder: portableSource,
                FactsFolder: portableFacts,
                CheckedAtUtc: readiness.CheckedAt.ToUniversalTime(),
                AssumptionLimit: settings.AssumptionLimit,
                AssumptionShare: settings.AssumptionShare,
                Programs: readiness.Programs.Select(p => SanitizePlan(repoRoot, p)).ToList(),
                Assisted: readiness.Assisted is null ? null : SanitizeAssisted(repoRoot, readiness.Assisted),
                ProgramIdentities: readiness.Programs.Select(p => p.Program).OrderBy(p => p, StringComparer.Ordinal).ToList(),
                CopybookIdentities: copybookIdentities,
                ActiveRuleFiles: ruleStamps.OrderBy(p => p, StringComparer.Ordinal).ToList(),
                Stamps: stamps);

            var targetPath = GetSnapshotPath(factsRoot);
            var tempPath = targetPath + $".{Environment.ProcessId}.{Guid.NewGuid():N}.tmp";
            File.WriteAllText(tempPath, JsonSerializer.Serialize(document, Json));
            File.Move(tempPath, targetPath, overwrite: true);
            return true;
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException)
        {
            return false;
        }
    }

    public static EstateReadiness? TryLoadValid(string repoRoot, string sourceRoot, string factsRoot)
    {
        try
        {
            repoRoot = Path.GetFullPath(repoRoot);
            sourceRoot = Path.GetFullPath(sourceRoot);
            factsRoot = Path.GetFullPath(factsRoot);
            var snapshotPath = GetSnapshotPath(factsRoot);
            if (!File.Exists(snapshotPath)) return null;

            var doc = JsonSerializer.Deserialize<SnapshotDocument>(File.ReadAllText(snapshotPath), Json);
            if (doc is null || doc.SchemaVersion != 1) return null;
            if (FromPortablePath(repoRoot, doc.SourceFolder) != sourceRoot
                || FromPortablePath(repoRoot, doc.FactsFolder) != factsRoot)
                return null;

            var settings = new ConversionSettings();
            if (doc.AssumptionLimit != settings.AssumptionLimit
                || Math.Abs(doc.AssumptionShare - settings.AssumptionShare) > 1e-9)
                return null;

            var currentPrograms = Directory.Exists(sourceRoot)
                ? SourceTypeRegistry.EnumerateProgramFiles(sourceRoot)
                    .Select(p => SourcePathHelper.NormalizeRelativePath(Path.GetRelativePath(sourceRoot, p)))
                    .OrderBy(p => p, StringComparer.Ordinal).ToList()
                : [];
            if (!currentPrograms.SequenceEqual(doc.ProgramIdentities, StringComparer.Ordinal))
                return null;

            var currentCopybooks = Directory.Exists(sourceRoot)
                ? SourceTypeRegistry.EnumerateCopybookFiles(sourceRoot)
                    .Select(p => SourcePathHelper.NormalizeRelativePath(Path.GetRelativePath(sourceRoot, p)))
                    .OrderBy(p => p, StringComparer.Ordinal).ToList()
                : [];
            if (!currentCopybooks.SequenceEqual(doc.CopybookIdentities ?? [], StringComparer.Ordinal))
                return null;

            var currentRules = new List<string>();
            foreach (var rulePath in AssistedConversionPlanner.ExistingRulePaths(sourceRoot))
            {
                if (!TryToPortable(repoRoot, rulePath, out var portableRule)) return null;
                currentRules.Add(portableRule);
            }
            currentRules.Sort(StringComparer.Ordinal);
            if (!currentRules.SequenceEqual(doc.ActiveRuleFiles, StringComparer.Ordinal))
                return null;

            // Detect newly created parse-warnings.json or .facts.json files that did not exist when stamped.
            var stampedSet = doc.Stamps.Select(s => s.Path).ToHashSet(StringComparer.Ordinal);
            foreach (var program in currentPrograms)
            {
                var evidencePath = DependencyEvidenceGate.GetEvidencePath(factsRoot, program);
                var warningsPath = Path.Combine(Path.GetDirectoryName(evidencePath)!, "parse-warnings.json");
                var factsPath = Path.Combine(factsRoot, SourcePathHelper.ToOsRelativePath(program) + ProgramFactsArtifactLocator.FactsSuffix);
                foreach (var candidate in new[] { evidencePath, warningsPath, factsPath })
                {
                    if (!File.Exists(candidate)) continue;
                    if (!TryToPortable(repoRoot, candidate, out var portableCandidate) || !stampedSet.Contains(portableCandidate))
                        return null;
                }
            }

            foreach (var stamp in doc.Stamps)
            {
                var full = FromPortablePath(repoRoot, stamp.Path);
                var info = new FileInfo(full);
                if (!info.Exists || info.Length != stamp.Size || info.LastWriteTimeUtc.Ticks != stamp.MtimeUtcTicks)
                    return null;
            }

            var programs = doc.Programs.Select(p => HydratePlan(repoRoot, p)).ToList();
            var assisted = doc.Assisted is null ? null : HydrateAssisted(repoRoot, doc.Assisted);
            return new EstateReadiness(programs, sourceRoot, factsRoot, doc.CheckedAtUtc)
            {
                Assisted = assisted,
            };
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException or ArgumentException)
        {
            return null;
        }
    }

    private static bool TryToPortable(string repoRoot, string fullPath, out string portable)
    {
        var root = Path.TrimEndingDirectorySeparator(Path.GetFullPath(repoRoot));
        var target = Path.GetFullPath(fullPath);
        var comparison = OperatingSystem.IsWindows() ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal;
        if (string.Equals(target, root, comparison))
        {
            portable = RepoToken;
            return true;
        }
        if (target.StartsWith(root + Path.DirectorySeparatorChar, comparison))
        {
            var rel = Path.GetRelativePath(root, target).Replace('\\', '/');
            portable = RepoPrefix + rel;
            return true;
        }
        portable = "";
        return false;
    }

    private static string FromPortablePath(string repoRoot, string portable)
    {
        if (portable == RepoToken) return Path.GetFullPath(repoRoot);
        if (portable.StartsWith(RepoPrefix, StringComparison.Ordinal))
        {
            var rel = portable[RepoPrefix.Length..].Replace('/', Path.DirectorySeparatorChar);
            return Path.GetFullPath(Path.Combine(repoRoot, rel));
        }
        return portable;
    }

    private static string ScrubText(string repoRoot, string text)
    {
        var rootNative = Path.TrimEndingDirectorySeparator(Path.GetFullPath(repoRoot));
        var rootPosix = rootNative.Replace('\\', '/');
        return text
            .Replace(rootNative + Path.DirectorySeparatorChar, RepoPrefix, StringComparison.Ordinal)
            .Replace(rootPosix + "/", RepoPrefix, StringComparison.Ordinal)
            .Replace(rootNative, RepoToken, StringComparison.Ordinal)
            .Replace(rootPosix, RepoToken, StringComparison.Ordinal);
    }

    private static string RestoreText(string repoRoot, string text)
    {
        var rootNative = Path.TrimEndingDirectorySeparator(Path.GetFullPath(repoRoot));
        if (!text.Contains(RepoToken, StringComparison.Ordinal)) return text;
        return text
            .Replace(RepoPrefix, rootNative + Path.DirectorySeparatorChar, StringComparison.Ordinal)
            .Replace(RepoToken, rootNative, StringComparison.Ordinal);
    }

    private static ProgramConversionPlan SanitizePlan(string repoRoot, ProgramConversionPlan plan) =>
        new(plan.Program, plan.Status, plan.Blockers.Select(b => b with
        {
            MissingEvidence = ScrubText(repoRoot, b.MissingEvidence),
            Reason = ScrubText(repoRoot, b.Reason),
            Action = ScrubText(repoRoot, b.Action),
            Location = b.Location is null ? null : ScrubText(repoRoot, b.Location),
            Raw = b.Raw is null ? null : ScrubText(repoRoot, b.Raw),
        }).ToList())
        {
            DependencyInputs = SanitizeInventory(repoRoot, plan.DependencyInputs),
        };

    private static ProgramConversionPlan HydratePlan(string repoRoot, ProgramConversionPlan plan) =>
        new(plan.Program, plan.Status, plan.Blockers.Select(b => b with
        {
            MissingEvidence = RestoreText(repoRoot, b.MissingEvidence),
            Reason = RestoreText(repoRoot, b.Reason),
            Action = RestoreText(repoRoot, b.Action),
            Location = b.Location is null ? null : RestoreText(repoRoot, b.Location),
            Raw = b.Raw is null ? null : RestoreText(repoRoot, b.Raw),
        }).ToList())
        {
            DependencyInputs = HydrateInventory(repoRoot, plan.DependencyInputs),
        };

    private static DependencyInputInventoryResult? SanitizeInventory(string repoRoot, DependencyInputInventoryResult? inventory) =>
        inventory is null ? null : new(
            inventory.Items.Select(i => i with
            {
                Path = i.Path is not null && TryToPortable(repoRoot, i.Path, out var p) ? p
                    : i.Path is null ? null : ScrubText(repoRoot, i.Path),
                Reason = ScrubText(repoRoot, i.Reason),
            }).ToList(),
            inventory.Warning is null ? null : ScrubText(repoRoot, inventory.Warning));

    private static DependencyInputInventoryResult? HydrateInventory(string repoRoot, DependencyInputInventoryResult? inventory) =>
        inventory is null ? null : new(
            inventory.Items.Select(i => i with
            {
                Path = i.Path is null ? null : FromPortablePath(repoRoot, RestoreText(repoRoot, i.Path)),
                Reason = RestoreText(repoRoot, i.Reason),
            }).ToList(),
            inventory.Warning is null ? null : RestoreText(repoRoot, inventory.Warning));

    private static AssistedConversionPlan SanitizeAssisted(string repoRoot, AssistedConversionPlan assisted) =>
        assisted with
        {
            Programs = assisted.Programs.Select(p => p with
            {
                Assumptions = p.Assumptions.Select(a => a with
                {
                    What = ScrubText(repoRoot, a.What),
                    Where = a.Where is null ? null : ScrubText(repoRoot, a.Where),
                    Assumption = ScrubText(repoRoot, a.Assumption),
                    Raw = a.Raw.Select(r => ScrubText(repoRoot, r)).ToList(),
                }).ToList(),
                Blocks = p.Blocks.Select(b => b with
                {
                    What = ScrubText(repoRoot, b.What),
                    Where = b.Where is null ? null : ScrubText(repoRoot, b.Where),
                    Why = ScrubText(repoRoot, b.Why),
                    Action = ScrubText(repoRoot, b.Action),
                    Raw = ScrubText(repoRoot, b.Raw),
                }).ToList(),
                AcceptedIssues = p.AcceptedIssues.Select(i => ScrubText(repoRoot, i)).ToList(),
                DependencyInputs = SanitizeInventory(repoRoot, p.DependencyInputs),
            }).ToList(),
        };

    private static AssistedConversionPlan HydrateAssisted(string repoRoot, AssistedConversionPlan assisted) =>
        assisted with
        {
            Programs = assisted.Programs.Select(p => p with
            {
                Assumptions = p.Assumptions.Select(a => a with
                {
                    What = RestoreText(repoRoot, a.What),
                    Where = a.Where is null ? null : RestoreText(repoRoot, a.Where),
                    Assumption = RestoreText(repoRoot, a.Assumption),
                    Raw = a.Raw.Select(r => RestoreText(repoRoot, r)).ToList(),
                }).ToList(),
                Blocks = p.Blocks.Select(b => b with
                {
                    What = RestoreText(repoRoot, b.What),
                    Where = b.Where is null ? null : RestoreText(repoRoot, b.Where),
                    Why = RestoreText(repoRoot, b.Why),
                    Action = RestoreText(repoRoot, b.Action),
                    Raw = RestoreText(repoRoot, b.Raw),
                }).ToList(),
                AcceptedIssues = p.AcceptedIssues.Select(i => RestoreText(repoRoot, i)).ToList(),
                DependencyInputs = HydrateInventory(repoRoot, p.DependencyInputs),
            }).ToList(),
        };

    private sealed record FileStampEntry(string Path, long Size, long MtimeUtcTicks);

    private sealed record SnapshotDocument(
        int SchemaVersion,
        string SourceFolder,
        string FactsFolder,
        DateTime CheckedAtUtc,
        int AssumptionLimit,
        double AssumptionShare,
        List<ProgramConversionPlan> Programs,
        AssistedConversionPlan? Assisted,
        List<string> ProgramIdentities,
        List<string>? CopybookIdentities,
        List<string> ActiveRuleFiles,
        List<FileStampEntry> Stamps);
}

// Formats estate readiness for "Chat with your service" (both portal /api/chat and MCP server).
public static class EstateReadinessChatFormatter
{
    public const string Marker = "ESTATE CONVERSION READINESS:";

    public static string FormatContext(EstateReadiness readiness, string? prompt = null)
    {
        var sb = new StringBuilder();
        var assistedPlans = readiness.Assisted?.Programs ?? [];
        var verified = assistedPlans.Count(p => p.Label == AssistedLabels.Verified);
        var assumptions = assistedPlans.Count(p => p.Label == AssistedLabels.Assumptions);
        var blocked = assistedPlans.Count(p => p.Label == AssistedLabels.Blocked);
        var skipped = assistedPlans.Count(p => p.Label == AssistedLabels.Skipped);
        var strictEligible = readiness.Programs.Count(p => p.Status == "eligible");

        sb.AppendLine(Marker);
        sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
            $"Total COBOL programs: {readiness.Programs.Count} (checked {readiness.CheckedAt:yyyy-MM-dd HH:mm:ss} UTC)"));
        sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
            $"Assisted gate (default): {verified} Verified, {assumptions} Converted with assumptions, {blocked} Blocked, {skipped} Skipped (low confidence)."));
        sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
            $"Strict gate: {strictEligible}/{readiness.Programs.Count} eligible. Modes allowed: assisted={readiness.AssistedAllowed}, strict={readiness.StrictAllowed}, draft={readiness.DraftAllowed}."));

        var byEstate = assistedPlans
            .GroupBy(p => p.Program.Contains('/') ? p.Program.Split('/')[0] : "(root)", StringComparer.OrdinalIgnoreCase)
            .OrderBy(g => g.Key, StringComparer.OrdinalIgnoreCase)
            .ToList();
        if (byEstate.Count > 1)
        {
            sb.AppendLine("Per-estate breakdown:");
            foreach (var group in byEstate)
            {
                sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
                    $"  - {group.Key}: {group.Count(p => p.Label == AssistedLabels.Verified)} verified, "
                    + $"{group.Count(p => p.Label == AssistedLabels.Assumptions)} with assumptions, "
                    + $"{group.Count(p => p.Label == AssistedLabels.Blocked)} blocked, "
                    + $"{group.Count(p => p.Label == AssistedLabels.Skipped)} skipped"));
            }
        }

        var nonVerified = assistedPlans.Where(p => p.Label != AssistedLabels.Verified)
            .OrderBy(p => p.Program, StringComparer.OrdinalIgnoreCase).ToList();
        if (nonVerified.Count > 0)
        {
            sb.AppendLine("Programs needing attention (non-verified):");
            foreach (var p in nonVerified.Take(40))
                AppendProgramDetail(sb, p, readiness);
            if (nonVerified.Count > 40)
                sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
                    $"  ... and {nonVerified.Count - 40} additional non-verified programs (query get_estate_readiness tool for full list)."));
        }

        if (!string.IsNullOrWhiteSpace(prompt))
        {
            var mentioned = FindMentionedPrograms(assistedPlans, prompt)
                .Where(p => p.Label == AssistedLabels.Verified || nonVerified.IndexOf(p) >= 40)
                .ToList();
            if (mentioned.Count > 0)
            {
                sb.AppendLine("Mentioned program readiness details:");
                foreach (var p in mentioned.Take(10))
                    AppendProgramDetail(sb, p, readiness, includeInputs: true);
            }
        }

        return sb.ToString().TrimEnd();
    }

    public static IReadOnlyList<AssistedProgramPlan> FindMentionedPrograms(
        IEnumerable<AssistedProgramPlan> plans, string prompt)
    {
        var matches = new List<AssistedProgramPlan>();
        foreach (var plan in plans)
        {
            var fileName = Path.GetFileName(plan.Program);
            var stem = Path.GetFileNameWithoutExtension(plan.Program);
            if (prompt.Contains(plan.Program, StringComparison.OrdinalIgnoreCase)
                || prompt.Contains(fileName, StringComparison.OrdinalIgnoreCase)
                || stem.Length >= 4 && ContainsToken(prompt, stem))
                matches.Add(plan);
        }
        return matches;
    }

    private static bool ContainsToken(string text, string token)
    {
        var idx = 0;
        while ((idx = text.IndexOf(token, idx, StringComparison.OrdinalIgnoreCase)) >= 0)
        {
            var beforeOk = idx == 0 || !char.IsLetterOrDigit(text[idx - 1]);
            var afterIdx = idx + token.Length;
            var afterOk = afterIdx >= text.Length || !char.IsLetterOrDigit(text[afterIdx]);
            if (beforeOk && afterOk) return true;
            idx = afterIdx;
        }
        return false;
    }

    private static void AppendProgramDetail(
        StringBuilder sb, AssistedProgramPlan plan, EstateReadiness readiness, bool includeInputs = false)
    {
        sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
            $"  - {plan.Program}: {AssistedLabels.Title(plan.Label)} (order #{plan.Order}, {plan.ProcedureLines} proc lines)"));
        foreach (var b in plan.Blocks)
            sb.AppendLine($"      Block [{b.Title}]: {b.What} at {b.Where ?? plan.Program} — {b.Why} Fix: {b.Action}");
        foreach (var a in plan.Assumptions)
            sb.AppendLine($"      Assumption [{a.Title}]: {a.What} at {a.Where ?? plan.Program} -> {a.Assumption}");
        foreach (var reason in plan.SkipReasons)
            sb.AppendLine($"      Skip reason: {reason}");
        if (includeInputs && plan.DependencyInputs is { Items.Count: > 0 } inv)
        {
            var summary = string.Join(", ", inv.Items.Take(12).Select(i => $"{i.Kind} {i.Name} ({i.Status})"));
            sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
                $"      Inputs ({inv.Items.Count}): {summary}{(inv.Items.Count > 12 ? ", ..." : "")}"));
        }
    }
}
