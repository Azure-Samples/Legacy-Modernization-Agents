using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using System.Text;
using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Helpers;

public static class ConversionEligibility
{
    public const string EnvironmentVariable = "CONVERSION_DEPENDENCY_MODE";

    public static string FactsDirectory(string repositoryRoot)
    {
        var configured = Environment.GetEnvironmentVariable("REKT_FACTS_FOLDER");
        return Path.GetFullPath(string.IsNullOrWhiteSpace(configured)
            ? Path.Combine(repositoryRoot, "output", "rekt")
            : Path.IsPathRooted(configured) ? configured : Path.Combine(repositoryRoot, configured));
    }

    public const string DefaultMode = "assisted";

    public static string ValidateMode(string mode) => mode is "assisted" or "strict" or "draft" or "partial" ? mode
        : throw new ArgumentException("Dependency mode must be 'assisted' (default), 'strict', 'draft' or explicit source-isolated 'partial'.");

    public static bool IsPartial(ConversionSettings settings) => ValidateMode(settings.DependencyMode) == "partial";

    public static bool IsDraft(ConversionSettings settings) =>
        ValidateMode(settings.DependencyMode) == "draft";

    public static bool IsAssisted(ConversionSettings settings) =>
        ValidateMode(settings.DependencyMode) == "assisted";

    // True when the run converts only part of the selected programs, so estate-wide steps
    // (reused dependency map, codebase profile, JCL) must not assume the whole set.
    public static bool IsSubset(ConversionSettings settings) => IsDraft(settings)
        || IsAssisted(settings) && AssistedConversionScope.Plan is { } plan
            && (!plan.Programs.All(p => AssistedLabels.Converts(p.Label)) || plan.Carried.Count > 0);

    public static List<CobolFile> Select(
        List<CobolFile> files, string sourceRoot, string factsDirectory, string outputFolder,
        ConversionSettings settings, DependencyMap? reusedMap, string? target = null)
    {
        if (IsPartial(settings))
            throw new InvalidDataException("Source-isolated partial conversion must use the partial-tree process, not whole-program eligibility.");
        var gate = new DependencyEvidenceGate(factsDirectory);
        if (IsAssisted(settings))
            return SelectAssisted(gate, files, sourceRoot, factsDirectory, outputFolder, settings, reusedMap, target);
        if (!IsDraft(settings))
        {
            files = gate.ExcludeSupersededCopybooks(files, sourceRoot);
            gate.RequireVerified(files, sourceRoot, reusedMap);
            ConversionSourceScope.Set(files);
            return files;
        }
        if (Directory.Exists(outputFolder) && Directory.EnumerateFileSystemEntries(outputFolder).Any())
            throw new InvalidDataException("Draft conversion requires a fresh empty output directory; previous code must not masquerade as an eligible draft.");
        var plan = DraftConversionPlanner.Assess(gate, factsDirectory, files, sourceRoot);
        plan.Save(outputFolder);
        var eligible = plan.Programs.Where(p => p.Status == "eligible").Select(p => p.Program).ToHashSet(StringComparer.Ordinal);
        var selected = files.Where(f => eligible.Contains(DependencyEvidenceGate.Identity(f, sourceRoot))).ToList();
        if (selected.Count == 0)
            throw new InvalidDataException("No independently justified whole programs. See draft-conversion-plan.json for exact input/evidence blockers and corrective actions; no model conversion is permitted.");
        try { gate.RequireVerified(selected, sourceRoot); }
        catch (InvalidDataException ex)
        {
            plan = new(plan.Programs.Select(p => p.Status != "eligible" ? p : p with
            {
                Status = "blocked",
                Blockers = [new("artifact-blocker", "Consistent current selected-program evidence",
                    ex.Message, "Regenerate matching selected-program facts and exports for the exact sources; reassess before any model conversion.")]
            }).ToArray());
            plan.Save(outputFolder);
            throw;
        }
        ConversionSourceScope.Set(selected);
        return selected;
    }

    // Converts Verified programs and programs with explicit assumptions, callees first. Blocked and
    // low-confidence programs are listed with reasons; the run fails only when nothing can convert.
    // Programs unchanged since an earlier run of the same estate and target are skipped and carried.
    private static List<CobolFile> SelectAssisted(
        DependencyEvidenceGate gate, List<CobolFile> files, string sourceRoot, string factsDirectory,
        string outputFolder, ConversionSettings settings, DependencyMap? reusedMap, string? target)
    {
        AssistedConversionScope.Clear();
        var excluded = new List<string>();
        files = gate.ExcludeSupersededCopybooks(files, sourceRoot, excluded);
        var history = AssistedConversionRecord.History(outputFolder, sourceRoot, target);
        var plan = AssistedConversionPlanner.Assess(gate, factsDirectory, files, sourceRoot,
            new AssistedThresholds(settings.AssumptionLimit, settings.AssumptionShare), history)
            with { SourceRoot = Path.GetFullPath(sourceRoot), Target = target };
        plan = AssistedIncremental.SkipUnchanged(plan, history, outputFolder, settings.ReconvertAll);

        var byIdentity = files.ToDictionary(f => DependencyEvidenceGate.Identity(f, sourceRoot), StringComparer.Ordinal);
        var programs = plan.ToConvert.Select(p => byIdentity[p.Program]).ToList();
        var bound = BoundCopybooks(factsDirectory, programs, sourceRoot);
        var copybooks = files.Where(f => SourceTypeRegistry.IsCopybook(f.FileName)).ToList();
        var keptCopybooks = copybooks.Where(f => bound.Contains(Path.GetFullPath(f.FilePath))).ToList();
        plan = plan with
        {
            SkippedCopybooks = copybooks.Except(keptCopybooks).Select(f => DependencyEvidenceGate.Identity(f, sourceRoot))
                .Concat(excluded).Order(StringComparer.Ordinal).ToList(),
        };
        plan.Save(outputFolder);
        if (plan.NothingToConvert)
        {
            AssistedConversionScope.Set(plan);
            ConversionSourceScope.Set([]);
            return [];
        }
        if (programs.Count == 0)
            throw new InvalidDataException("No program can be converted: every program is blocked or skipped for low confidence. "
                + $"See {AssistedConversionPlan.ReadableFileName} in {outputFolder} for what, where, why and the fix.");

        var selected = programs.Concat(keptCopybooks).ToList();
        AssistedConversionScope.Set(plan);
        try { gate.RequireVerified(selected, sourceRoot, plan.Programs.All(p => AssistedLabels.Converts(p.Label)) ? reusedMap : null); }
        catch
        {
            AssistedConversionScope.Clear();
            throw;
        }
        ConversionSourceScope.Set(selected);
        return selected;
    }

    // Offline plan without saving anything; used to decide whether whole-estate steps such as reverse
    // engineering can run, since they still need complete evidence for every program.
    public static AssistedConversionPlan Preview(
        List<CobolFile> files, string sourceRoot, string factsDirectory, ConversionSettings settings)
    {
        var gate = new DependencyEvidenceGate(factsDirectory);
        return AssistedConversionPlanner.Assess(gate, factsDirectory, gate.ExcludeSupersededCopybooks(files, sourceRoot),
            sourceRoot, new AssistedThresholds(settings.AssumptionLimit, settings.AssumptionShare));
    }

    private static HashSet<string> BoundCopybooks(string factsDirectory, IEnumerable<CobolFile> programs, string sourceRoot)
    {
        var bound = new HashSet<string>(StringComparer.Ordinal);
        foreach (var program in programs)
        {
            var evidence = DependencyEvidenceGate.LoadEvidence(
                factsDirectory, DependencyEvidenceGate.Identity(program, sourceRoot), sourceRoot);
            foreach (var definition in evidence?.Definitions.Where(d => d.Kind == "COPY") ?? [])
                bound.Add(Path.GetFullPath(definition.Path));
        }
        return bound;
    }
}

// How an assisted run reports itself: never Verified unless every program was Verified.
public static class AssistedRunOutcome
{
    public static AssistedConversionPlan? Active(ConversionSettings settings) =>
        ConversionEligibility.IsAssisted(settings) ? AssistedConversionScope.Plan : null;

    public static IReadOnlyList<string> TerminalSummary(AssistedConversionPlan plan) => AssistedConversionReport.TerminalSummary(plan);

    public static string TerminalStatus(AssistedConversionPlan plan) => plan.Verified ? "Completed" : "Partial";

    public static string DashboardStatus(AssistedConversionPlan plan) =>
        plan.Verified ? "COMPLETED" : "CONVERTED WITH ASSUMPTIONS — NOT VERIFIED";

    public static string Message(AssistedConversionPlan plan)
    {
        var counts = plan.Counts;
        var unchanged = plan.Carried.Count == 0 ? ""
            : plan.NothingToConvert ? $" Nothing changed: {plan.Carried.Count} unchanged, skipped; nothing sent to the AI."
            : $" {plan.Carried.Count} unchanged, skipped.";
        return (plan.Verified
            ? $"All {plan.Programs.Count} program(s) Verified."
            : $"Assisted conversion: {counts[AssistedLabels.Verified]} verified, {counts[AssistedLabels.Assumptions]} converted with assumptions, "
              + $"{counts[AssistedLabels.Blocked]} blocked, {counts[AssistedLabels.Skipped]} skipped (low confidence). See {AssistedConversionPlan.ReadableFileName}.")
            + unchanged;
    }

    // Report section plus the record of what each program was converted with.
    public static void AppendReport(AssistedConversionPlan plan, StringBuilder report)
    {
        report.AppendLine();
        report.AppendLine("## Assisted conversion");
        report.AppendLine();
        report.AppendLine(Message(plan));
        report.AppendLine();
        AssistedConversionReport.Sections(report, plan.Programs, "###");
        AssistedConversionReport.Incremental(report, plan, "###");
    }

    // Every program is unchanged: write a short report beside the plan and send nothing to the AI.
    public static string FinishUnchanged(AssistedConversionPlan plan, string outputFolder)
    {
        var report = new StringBuilder();
        report.AppendLine("# Migration report");
        report.AppendLine();
        report.AppendLine(Message(plan));
        AppendReport(plan, report);
        Directory.CreateDirectory(outputFolder);
        File.WriteAllText(Path.Combine(outputFolder, "migration-report.md"), report.ToString());
        return Message(plan);
    }

    public static void Record(AssistedConversionPlan plan, string outputFolder) =>
        AssistedConversionRecord.Update(outputFolder, plan);
}
