using System.Globalization;
using System.Text;
using System.Text.Json;
using System.Text.Json.Serialization;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

public static class AssistedLabels
{
    public const string Verified = "verified";
    public const string Assumptions = "assumptions";
    public const string Blocked = "blocked";
    public const string Skipped = "skipped";

    public static string Title(string label) => label switch
    {
        Verified => "Verified",
        Assumptions => "Converted with assumptions",
        Blocked => "Blocked",
        Skipped => "Skipped: low confidence",
        _ => label,
    };

    public static bool Converts(string label) => label is Verified or Assumptions;
}

public static class AssumptionKinds
{
    public const string PlatformOperation = "platform-operation";
    public const string DynamicCall = "dynamic-call";
    public const string InferredDb2 = "inferred-db2";
    public const string UncheckedSql = "unchecked-sql";
    public const string ParserRepair = "parser-repair";
    public const string CalleeNotConverted = "callee-not-converted";
    public const string CalleeWithAssumptions = "callee-with-assumptions";

    public static string Title(string kind) => kind switch
    {
        PlatformOperation => "Platform operation with unknown behaviour",
        DynamicCall => "Called program not known until run time",
        InferredDb2 => "Db2 table without DDL (columns inferred)",
        UncheckedSql => "SQL the parser does not check yet (converted as written)",
        ParserRepair => "Source the parser repaired (fix the source)",
        CalleeNotConverted => "Called program not converted yet",
        CalleeWithAssumptions => "Called program converts with its own assumptions",
        _ => kind,
    };

    // A converted callee's own assumptions are listed on the callee; they are not this program's unknowns.
    public static bool CountsTowardConfidence(string kind) => kind != CalleeWithAssumptions;

    // Inferred Db2 still converts real SQL; only the column shape is a guess, so it does not count as
    // logic with unknown behaviour.
    public static bool UnknownBehaviour(string kind) =>
        kind is PlatformOperation or DynamicCall or CalleeNotConverted;
}

public static class BlockCategories
{
    public const string PreprocessorDirective = "preprocessor-directive";
    public const string UnreadableCode = "unreadable-code";
    public const string MissingCopybook = "missing-copybook";
    public const string InvalidCics = "invalid-cics";
    public const string StaleEvidence = "stale-evidence";
    public const string InconsistentEvidence = "inconsistent-evidence";
    public const string NotAProgram = "not-a-program";

    public static string Title(string category) => category switch
    {
        PreprocessorDirective => "Unsupported preprocessor or library directive",
        UnreadableCode => "Code the parser could not read",
        MissingCopybook => "Missing copybook",
        InvalidCics => "Not a valid CICS command",
        StaleEvidence => "Parser evidence is missing or out of date",
        InconsistentEvidence => "Evidence does not make sense",
        NotAProgram => "Not a program",
        _ => category,
    };
}

public sealed record ConversionAssumption(
    string Kind, string Key, string What, string? Where, string Assumption)
{
    public string Title => AssumptionKinds.Title(Kind);
    public string? Boundary { get; init; }
    public string? BoundaryMethod { get; init; }
    public string? Operation { get; init; }
    public int Lines { get; init; }
    public IReadOnlyList<int> SiteLines { get; init; } = [];
    public IReadOnlyList<string> InferredColumns { get; init; } = [];
    public IReadOnlyList<string> Raw { get; init; } = [];
}

public sealed record HardBlock(string Category, string What, string? Where, string Why, string Action, string Raw)
{
    public string Title => BlockCategories.Title(Category);
}

public sealed record EvidenceHashes(string Source, string Export, string Definitions);

public sealed record AssistedThresholds(int MaxAssumptions, double MaxShare)
{
    public const int DefaultMaxAssumptions = 12;
    public const double DefaultMaxShare = 0.5;
    public const string LimitVariable = "CONVERSION_ASSUMPTION_LIMIT";
    public const string ShareVariable = "CONVERSION_ASSUMPTION_SHARE";

    public static AssistedThresholds Default => new(DefaultMaxAssumptions, DefaultMaxShare);

    public static string Percent(double share) =>
        ((int)Math.Round(share * 100, MidpointRounding.AwayFromZero)).ToString(CultureInfo.InvariantCulture) + "%";

    public static int LimitFromEnvironment() =>
        int.TryParse(Environment.GetEnvironmentVariable(LimitVariable), NumberStyles.Integer, CultureInfo.InvariantCulture, out var value)
        && value >= 0 ? value : DefaultMaxAssumptions;

    public static double ShareFromEnvironment() =>
        double.TryParse(Environment.GetEnvironmentVariable(ShareVariable), NumberStyles.Float, CultureInfo.InvariantCulture, out var value)
        && value is >= 0 and <= 1 ? value : DefaultMaxShare;
}

public sealed record AssistedProgramPlan(string Program, string Label)
{
    public string LabelTitle => AssistedLabels.Title(Label);
    public int Order { get; init; }
    public IReadOnlyList<ConversionAssumption> Assumptions { get; init; } = [];
    public IReadOnlyList<HardBlock> Blocks { get; init; } = [];
    public IReadOnlyList<string> SkipReasons { get; init; } = [];
    public int AssumptionCount => Assumptions.Count(a => AssumptionKinds.CountsTowardConfidence(a.Kind));
    public int ProcedureLines { get; init; }
    public int AssumptionLines { get; init; }
    public double AssumptionShare => ProcedureLines == 0 ? 0 : Math.Round((double)AssumptionLines / ProcedureLines, 3);
    public IReadOnlyList<string> Callees { get; init; } = [];
    public EvidenceHashes? Hashes { get; init; }
    public string? Reconversion { get; init; }
    // Exact gate issues covered by the listed assumptions; nothing else is accepted at conversion time.
    public IReadOnlyList<string> AcceptedIssues { get; init; } = [];
    public DependencyInputInventoryResult? DependencyInputs { get; init; }
}

public sealed record AssistedConversionPlan(IReadOnlyList<AssistedProgramPlan> Programs, AssistedThresholds Thresholds)
{
    public const string FileName = "assisted-conversion-plan.json";
    public const string ReadableFileName = "assisted-conversion-plan.md";

    public string Mode => "assisted";
    public bool Verified => Programs.Count > 0 && Programs.All(p => p.Label == AssistedLabels.Verified);
    public IReadOnlyList<string> NeedsReconversion { get; init; } = [];
    public IReadOnlyList<string> SkippedCopybooks { get; init; } = [];
    public string? SourceRoot { get; init; }
    public string? Target { get; init; }
    public bool ReconvertAll { get; init; }
    // Programs unchanged since their last conversion: not sent to the AI; their output is carried over.
    public IReadOnlyList<CarriedProgram> Carried { get; init; } = [];
    public IReadOnlyList<GeneratedFileEntry> CarriedFiles { get; init; } = [];
    public IReadOnlyList<string> Unchanged => Carried.Select(c => c.Program).ToList();
    // Every program that would convert is unchanged; the run sends nothing to the AI.
    public bool NothingToConvert => Carried.Count > 0 && !ToConvert.Any();

    public IReadOnlyDictionary<string, int> Counts => new[]
        { AssistedLabels.Verified, AssistedLabels.Assumptions, AssistedLabels.Blocked, AssistedLabels.Skipped }
        .ToDictionary(label => label, label => Programs.Count(p => p.Label == label));

    [JsonIgnore]
    public IEnumerable<AssistedProgramPlan> Converting =>
        Programs.Where(p => AssistedLabels.Converts(p.Label)).OrderBy(p => p.Order);

    // What this run sends to the AI: converting programs minus the unchanged ones.
    [JsonIgnore]
    public IEnumerable<AssistedProgramPlan> ToConvert
    {
        get
        {
            var carried = Carried.Select(c => c.Program).ToHashSet(StringComparer.Ordinal);
            return Converting.Where(p => !carried.Contains(p.Program));
        }
    }

    internal static readonly JsonSerializerOptions Json = new()
    {
        WriteIndented = true,
        PropertyNamingPolicy = JsonNamingPolicy.CamelCase,
        DefaultIgnoreCondition = JsonIgnoreCondition.WhenWritingNull,
    };

    public void Save(string outputDirectory)
    {
        Directory.CreateDirectory(outputDirectory);
        File.WriteAllText(Path.Combine(outputDirectory, FileName), JsonSerializer.Serialize(this, Json));
        File.WriteAllText(Path.Combine(outputDirectory, ReadableFileName), AssistedConversionReport.Markdown(this));
    }

    public static AssistedConversionPlan? Load(string directory)
    {
        var path = Path.Combine(directory, FileName);
        return File.Exists(path) ? JsonSerializer.Deserialize<AssistedConversionPlan>(File.ReadAllText(path), Json) : null;
    }

    // The most common hard-block reasons, each with its action, for terminal and portal summaries.
    public IReadOnlyList<BlockReason> TopBlockReasons(int count = 5) =>
        Programs.Where(p => p.Label == AssistedLabels.Blocked)
            .SelectMany(p => p.Blocks.Select(b => (p.Program, Block: b)))
            .GroupBy(item => (item.Block.Category, item.Block.Why))
            .Select(group => new BlockReason(BlockCategories.Title(group.Key.Category), group.Key.Why, group.First().Block.Action,
                group.Select(item => item.Program).Distinct().Count())
            {
                Example = $"{group.First().Block.What} ({group.First().Block.Where ?? group.First().Program})",
            })
            .OrderByDescending(item => item.Programs).ThenBy(item => item.Title, StringComparer.Ordinal)
            .Take(count).ToList();

    public IReadOnlyList<BlockReason> TopReasons => TopBlockReasons();
}

public sealed record BlockReason(string Title, string Why, string Action, int Programs)
{
    public string? Example { get; init; }
}

public sealed record AssistedRecordEntry(
    string Label, IReadOnlyList<string> Assumptions, EvidenceHashes? Hashes, DateTime ConvertedAt)
{
    // Run folder where the AI produced this output; a carried entry keeps the original run.
    public string? ConvertedIn { get; init; }

    // Folder that holds this output now; set when the record is read, never stored.
    [JsonIgnore]
    public string? Folder { get; init; }
}

// What each program was last converted with, so a later run can say which outputs are out of date.
public sealed record AssistedConversionRecord(IReadOnlyDictionary<string, AssistedRecordEntry> Programs)
{
    public const string FileName = "assisted-conversion-record.json";
    public const string NotConvertedBefore = "Not converted before.";

    public string? SourceRoot { get; init; }
    public string? Target { get; init; }

    public static AssistedConversionRecord? Load(string path)
    {
        if (Directory.Exists(path)) path = Path.Combine(path, FileName);
        if (!File.Exists(path)) return null;
        try
        {
            var record = JsonSerializer.Deserialize<AssistedConversionRecord>(File.ReadAllText(path), AssistedConversionPlan.Json);
            if (record?.Programs is null) return null;
            var folder = Path.GetDirectoryName(Path.GetFullPath(path))!;
            return record with
            {
                Programs = record.Programs.ToDictionary(pair => pair.Key, pair => pair.Value with { Folder = folder }, StringComparer.Ordinal),
            };
        }
        catch (JsonException) { return null; }
    }

    // Every earlier record for the same estate and target, merged newest first: the folder itself,
    // its run folders, and its sibling run folders. Older records without estate or target are used too,
    // since each program's hashes still have to match.
    public static AssistedConversionRecord? History(string folder, string? sourceRoot, string? target)
    {
        folder = Path.GetFullPath(folder);
        var candidates = new List<string> { folder };
        candidates.AddRange(Helpers.ConversionOutputFolder.RunsIn(folder, "").Select(name => Path.Combine(folder, name)));
        if (Helpers.ConversionOutputFolder.LooksLikeRun(Path.GetFileName(folder)) && Path.GetDirectoryName(folder) is { } parent)
            candidates.AddRange(Helpers.ConversionOutputFolder.RunsIn(parent, "").Select(name => Path.Combine(parent, name)));
        var programs = new Dictionary<string, AssistedRecordEntry>(StringComparer.Ordinal);
        var found = false;
        foreach (var candidate in candidates.Distinct(StringComparer.Ordinal))
        {
            if (Load(candidate) is not { } record || !record.Matches(sourceRoot, target)) continue;
            found = true;
            foreach (var (program, entry) in record.Programs) programs.TryAdd(program, entry);
        }
        return found ? new AssistedConversionRecord(programs) { SourceRoot = sourceRoot, Target = target } : null;
    }

    public bool Matches(string? sourceRoot, string? target) =>
        (SourceRoot is null || sourceRoot is null
            || string.Equals(Path.GetFullPath(SourceRoot).TrimEnd('/', '\\'), Path.GetFullPath(sourceRoot).TrimEnd('/', '\\'), StringComparison.Ordinal))
        && (Target is null || target is null || string.Equals(Target, target, StringComparison.OrdinalIgnoreCase));

    // Programs converted in this run replace their entries; carried programs keep their earlier entry;
    // earlier entries for other programs in the same folder stay.
    public static void Update(string outputDirectory, AssistedConversionPlan plan, IEnumerable<string>? converted = null)
    {
        var previous = Load(outputDirectory)?.Programs ?? new Dictionary<string, AssistedRecordEntry>();
        var done = (converted ?? plan.ToConvert.Select(p => p.Program)).ToHashSet(StringComparer.Ordinal);
        var programs = new SortedDictionary<string, AssistedRecordEntry>(
            previous.ToDictionary(pair => pair.Key, pair => pair.Value), StringComparer.Ordinal);
        var run = Path.GetFileName(Path.GetFullPath(outputDirectory).TrimEnd('/', '\\'));
        var carried = plan.Carried.ToDictionary(c => c.Program, StringComparer.Ordinal);
        foreach (var program in plan.Programs.Where(p => AssistedLabels.Converts(p.Label)))
        {
            if (done.Contains(program.Program))
                programs[program.Program] = new(program.Label, Keys(program), program.Hashes, DateTime.UtcNow) { ConvertedIn = run };
            else if (carried.TryGetValue(program.Program, out var kept))
            {
                // Compile repair can rewrite a carried file in place; point ConvertedIn at the run whose bytes now live here.
                var modified = AssistedIncremental.OwnFilesModifiedOnDisk(outputDirectory, kept, plan.CarriedFiles);
                programs[program.Program] = modified
                    ? new(program.Label, Keys(program), program.Hashes, DateTime.UtcNow) { ConvertedIn = run }
                    : new(program.Label, Keys(program), program.Hashes, kept.ConvertedAt) { ConvertedIn = kept.ConvertedIn };
            }
        }
        Directory.CreateDirectory(outputDirectory);
        File.WriteAllText(Path.Combine(outputDirectory, FileName), JsonSerializer.Serialize(
            new AssistedConversionRecord(programs) { SourceRoot = plan.SourceRoot, Target = plan.Target }, AssistedConversionPlan.Json));
        GeneratedSourceMap.Merge(outputDirectory, plan.CarriedFiles);
    }

    public static IReadOnlyList<string> Keys(AssistedProgramPlan program) =>
        program.Assumptions.Select(a => a.Key).Distinct(StringComparer.Ordinal).Order(StringComparer.Ordinal).ToList();

    // Null means the program's last conversion still matches its current label, assumptions and evidence.
    public string? Reason(AssistedProgramPlan current)
    {
        if (!Programs.TryGetValue(current.Program, out var last))
            return AssistedLabels.Converts(current.Label) ? NotConvertedBefore : null;
        if (!AssistedLabels.Converts(current.Label))
            return $"Now {AssistedLabels.Title(current.Label).ToLowerInvariant()}; the earlier output is out of date.";
        if (last.Label != current.Label)
            return $"Label changed from {AssistedLabels.Title(last.Label)} to {AssistedLabels.Title(current.Label)}.";
        var now = Keys(current);
        var removed = last.Assumptions.Except(now, StringComparer.Ordinal).ToList();
        var added = now.Except(last.Assumptions, StringComparer.Ordinal).ToList();
        if (removed.Count > 0 || added.Count > 0)
            return "Assumptions changed" + (removed.Count > 0 ? $"; resolved: {string.Join(", ", removed)}" : "")
                + (added.Count > 0 ? $"; new: {string.Join(", ", added)}" : "") + ".";
        if (last.Hashes is not null && current.Hashes is not null && last.Hashes != current.Hashes)
            return last.Hashes.Source != current.Hashes.Source ? "Source changed."
                : "Evidence changed (export or a copybook, DDL or contract it uses).";
        return null;
    }
}

public static class AssistedConversionReport
{
    private static string Cell(string? value) => (value ?? "").Replace("|", "\\|").Replace("\n", " ");

    public static string Markdown(AssistedConversionPlan plan, string heading = "Assisted conversion plan")
    {
        var sb = new StringBuilder();
        var counts = plan.Counts;
        sb.AppendLine(CultureInfo.InvariantCulture, $"# {heading}");
        sb.AppendLine();
        sb.AppendLine(CultureInfo.InvariantCulture,
            $"{counts[AssistedLabels.Verified]} verified · {counts[AssistedLabels.Assumptions]} converted with assumptions · "
            + $"{counts[AssistedLabels.Blocked]} blocked · {counts[AssistedLabels.Skipped]} skipped (low confidence).");
        sb.AppendLine();
        sb.AppendLine(CultureInfo.InvariantCulture,
            $"Low-confidence limit: more than {plan.Thresholds.MaxAssumptions} assumptions, or more than "
            + $"{AssistedThresholds.Percent(plan.Thresholds.MaxShare)} of the procedure lines inside operations with unknown behaviour.");
        sb.AppendLine();
        Sections(sb, plan.Programs, "##");
        Incremental(sb, plan, "##");
        return sb.ToString();
    }

    // Which programs were skipped as unchanged and which convert again, with the reason.
    public static void Incremental(StringBuilder sb, AssistedConversionPlan plan, string level)
    {
        if (plan.Carried.Count > 0)
        {
            sb.AppendLine(CultureInfo.InvariantCulture, $"{level} Unchanged, skipped ({plan.Carried.Count})");
            sb.AppendLine();
            sb.AppendLine(plan.NothingToConvert
                ? "Same label, assumptions, source and evidence as their last conversion. Nothing was sent to the AI; the earlier output stays where it is."
                : "Same label, assumptions, source and evidence as their last conversion. Not sent to the AI; their earlier output is copied into this run.");
            sb.AppendLine("Use `--reconvert-all` (or `CONVERSION_RECONVERT_ALL=true`) to convert them again.");
            sb.AppendLine();
            sb.AppendLine("| Program | Label | Converted in | Output from |");
            sb.AppendLine("|---|---|---|---|");
            foreach (var carried in plan.Carried.OrderBy(c => c.Program, StringComparer.Ordinal))
            {
                var label = plan.Programs.FirstOrDefault(p => p.Program == carried.Program)?.LabelTitle ?? "";
                sb.AppendLine(CultureInfo.InvariantCulture,
                    $"| {Cell(carried.Program)} | {Cell(label)} | {Cell(carried.ConvertedIn)} | {Cell(Path.GetFileName(carried.From))} |");
            }
            sb.AppendLine();
        }
        if (plan.NeedsReconversion.Count > 0)
        {
            sb.AppendLine(CultureInfo.InvariantCulture, $"{level} Needs re-conversion ({plan.NeedsReconversion.Count})");
            sb.AppendLine();
            foreach (var program in plan.Programs.Where(p => p.Reconversion is not null))
                sb.AppendLine(CultureInfo.InvariantCulture, $"- **{program.Program}**: {program.Reconversion}");
            sb.AppendLine();
        }
    }

    // The four label sections, shared by the plan file and the migration report.
    public static void Sections(StringBuilder sb, IReadOnlyList<AssistedProgramPlan> programs, string level)
    {
        var verified = programs.Where(p => p.Label == AssistedLabels.Verified).OrderBy(p => p.Order).ToList();
        sb.AppendLine(CultureInfo.InvariantCulture, $"{level} Verified ({verified.Count})");
        sb.AppendLine();
        sb.AppendLine(verified.Count == 0 ? "None." : "Complete parser evidence; no assumptions.");
        foreach (var program in verified) sb.AppendLine(CultureInfo.InvariantCulture, $"- {program.Program}");
        sb.AppendLine();

        var assumed = programs.Where(p => p.Label == AssistedLabels.Assumptions).OrderBy(p => p.Order).ToList();
        sb.AppendLine(CultureInfo.InvariantCulture, $"{level} Converted with assumptions ({assumed.Count})");
        sb.AppendLine();
        if (assumed.Count == 0) sb.AppendLine("None.");
        else sb.AppendLine("Generated code marks each one with `// ASSUMPTION:`. Check them before relying on the code.");
        sb.AppendLine();
        foreach (var program in assumed)
        {
            sb.AppendLine(CultureInfo.InvariantCulture,
                $"**{program.Program}** — {program.AssumptionCount} assumption(s), {AssistedThresholds.Percent(program.AssumptionShare)} of its logic touches unknown behaviour.");
            sb.AppendLine();
            sb.AppendLine("| Assumption | What | Where | How it converts |");
            sb.AppendLine("|---|---|---|---|");
            foreach (var a in program.Assumptions)
                sb.AppendLine(CultureInfo.InvariantCulture,
                    $"| {Cell(AssumptionKinds.Title(a.Kind))} | {Cell(a.What)} | {Cell(a.Where)} | {Cell(a.Assumption)} |");
            sb.AppendLine();
        }

        var blocked = programs.Where(p => p.Label == AssistedLabels.Blocked).OrderBy(p => p.Program, StringComparer.Ordinal).ToList();
        sb.AppendLine(CultureInfo.InvariantCulture, $"{level} Blocked ({blocked.Count})");
        sb.AppendLine();
        sb.AppendLine(blocked.Count == 0 ? "None." : "Not sent to the AI. Fix each item, re-parse, and run again.");
        sb.AppendLine();
        foreach (var program in blocked)
        {
            sb.AppendLine(CultureInfo.InvariantCulture, $"**{program.Program}**");
            sb.AppendLine();
            sb.AppendLine("| Problem | What | Where | Why it cannot convert | Fix |");
            sb.AppendLine("|---|---|---|---|---|");
            foreach (var b in program.Blocks)
                sb.AppendLine(CultureInfo.InvariantCulture,
                    $"| {Cell(b.Title)} | {Cell(b.What)} | {Cell(b.Where)} | {Cell(b.Why)} | {Cell(b.Action)} |");
            sb.AppendLine();
        }

        var skipped = programs.Where(p => p.Label == AssistedLabels.Skipped).OrderBy(p => p.Program, StringComparer.Ordinal).ToList();
        sb.AppendLine(CultureInfo.InvariantCulture, $"{level} Skipped: low confidence ({skipped.Count})");
        sb.AppendLine();
        sb.AppendLine(skipped.Count == 0 ? "None." : "Not sent to the AI. A person should check these programs.");
        sb.AppendLine();
        foreach (var program in skipped)
        {
            sb.AppendLine(CultureInfo.InvariantCulture, $"**{program.Program}**: {string.Join(" ", program.SkipReasons)}");
            foreach (var a in program.Assumptions)
                sb.AppendLine(CultureInfo.InvariantCulture, $"- {AssumptionKinds.Title(a.Kind)}: {a.What}{(a.Where is null ? "" : $" ({a.Where})")}");
            sb.AppendLine();
        }
    }

    // A few plain lines for the end of a terminal run.
    public static IReadOnlyList<string> TerminalSummary(AssistedConversionPlan plan)
    {
        var counts = plan.Counts;
        var lines = new List<string>
        {
            $"Assisted conversion: {counts[AssistedLabels.Verified]} verified, {counts[AssistedLabels.Assumptions]} converted with assumptions, "
                + $"{counts[AssistedLabels.Blocked]} blocked, {counts[AssistedLabels.Skipped]} skipped (low confidence).",
        };
        foreach (var reason in plan.TopBlockReasons())
            lines.Add($"  Blocked ({reason.Programs} program(s)) — {reason.Title}: {reason.Example}. {reason.Why} Fix: {reason.Action}");
        foreach (var program in plan.Programs.Where(p => p.Label == AssistedLabels.Skipped).Take(5))
            lines.Add($"  Skipped {program.Program}: {string.Join(" ", program.SkipReasons)}");
        if (plan.Carried.Count > 0)
            lines.Add(plan.NothingToConvert
                ? $"  {plan.Carried.Count} unchanged, skipped: nothing changed since their last conversion, so nothing is sent to the AI. Use --reconvert-all to force."
                : $"  {plan.Carried.Count} unchanged, skipped (output carried from {string.Join(", ", plan.Carried.Select(c => Path.GetFileName(c.From)).Distinct().Take(3))}). Use --reconvert-all to force.");
        else if (plan.ReconvertAll)
            lines.Add("  Re-converting every program (--reconvert-all).");
        var fresh = plan.Programs.Count(p => p.Reconversion == AssistedConversionRecord.NotConvertedBefore);
        var changed = plan.Programs.Where(p => p.Reconversion is { } why && why != AssistedConversionRecord.NotConvertedBefore)
            .Select(p => p.Program).ToList();
        if (changed.Count > 0)
            lines.Add($"  Needs re-conversion ({changed.Count}, changed since their last conversion): {string.Join(", ", changed.Take(10))}{(changed.Count > 10 ? ", …" : "")}");
        if (fresh > 0 && (changed.Count > 0 || plan.Carried.Count > 0))
            lines.Add($"  Not converted before: {fresh} program(s).");
        lines.Add($"  Details: {AssistedConversionPlan.ReadableFileName}. Generated code marks assumptions with // ASSUMPTION:.");
        return lines;
    }
}
