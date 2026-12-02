using System.Globalization;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json.Nodes;
using CobolToQuarkusMigration.Agents.Infrastructure.Rekt;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using Starforge.Cobol.Dialect;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

// Labels each program Verified, Converted with assumptions, Blocked or Skipped (low confidence).
// A blocked callee never blocks its caller: the caller converts and calls it through its interface.
public static class AssistedConversionPlanner
{
    private static readonly HashSet<string> CalleeKinds = new(StringComparer.Ordinal) { "CALL", "CICS_LINK", "CICS_RUN", "CICS_XCTL" };

    public static AssistedConversionPlan Assess(
        DependencyEvidenceGate gate, string factsDirectory, IReadOnlyList<CobolFile> files, string sourceRoot,
        AssistedThresholds? thresholds = null, AssistedConversionRecord? previous = null)
    {
        thresholds ??= AssistedThresholds.Default;
        var catalog = ProgramSourceCatalog.FromStagingDirectory(sourceRoot);
        var rules = LoadRules(sourceRoot);
        var plans = new List<AssistedProgramPlan>();
        foreach (var file in files.Where(f => !SourceTypeRegistry.IsCopybook(f.FileName)))
            plans.Add(AssessProgram(gate, factsDirectory, file, sourceRoot, catalog, thresholds, rules));

        plans = PropagateCallees(plans, thresholds);
        plans = Ordered(plans);

        var inventory = new DependencyInputInventory(sourceRoot);
        plans = plans.Select(plan => plan with
        {
            DependencyInputs = inventory.Read(factsDirectory, plan.Program),
            Reconversion = previous?.Reason(plan),
        }).ToList();
        return new(plans, thresholds)
        {
            NeedsReconversion = plans.Where(p => p.Reconversion is not null).Select(p => p.Program).ToList(),
        };
    }

    internal static AssistedProgramPlan AssessProgram(
        DependencyEvidenceGate gate, string factsDirectory, CobolFile file, string sourceRoot,
        ProgramSourceCatalog catalog, AssistedThresholds thresholds, DialectRules? rules = null)
    {
        var identity = DependencyEvidenceGate.Identity(file, sourceRoot);
        if (!SourceTypeRegistry.IsCobolProgram(file.FileName))
            return new(identity, AssistedLabels.Blocked)
            {
                Blocks = [new(BlockCategories.NotAProgram, file.FileName, identity,
                    "This file is not a COBOL program, so it cannot be converted on its own.",
                    "Convert the program that uses it; copybooks convert as part of their programs.", "not-a-program")],
            };

        var rootLabel = Path.GetFileName(Path.GetFullPath(sourceRoot).TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar));
        var notProgram = rules?.NotProgram(identity) ?? (string.IsNullOrEmpty(rootLabel) ? null : rules?.NotProgram($"{rootLabel}/{identity}"));
        if (notProgram is not null)
            return new(identity, AssistedLabels.Blocked)
            {
                Blocks = [new(BlockCategories.NotAProgram, file.FileName, identity,
                    string.IsNullOrWhiteSpace(notProgram.Reason)
                        ? $"Taught rule {notProgram.Id} marks this file as not a COBOL program."
                        : $"Taught rule {notProgram.Id} marks this file as not a COBOL program: {notProgram.Reason}",
                    $"Leave excluded, or run ./doctor.sh teach-parser remove {notProgram.Id} if it is a program.",
                    $"taught-not-program:{notProgram.Id}")],
            };

        DependencyEvidence? evidence = null;
        try { evidence = DependencyEvidenceGate.LoadEvidence(factsDirectory, identity, sourceRoot); }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or System.Text.Json.JsonException) { }
        var context = Context(identity, file.FilePath, evidence);

        var accepted = new List<string>();
        var rejected = new List<string>();
        try
        {
            gate.RequireVerified([file], sourceRoot, null, catalog,
                issue => AssistedGapClassifier.Classify(context, issue).Accepted, accepted);
        }
        catch (InvalidDataException ex)
        {
            rejected.AddRange(ex.Message.Split("\n- ", StringSplitOptions.RemoveEmptyEntries).Skip(1));
        }

        var assumptions = new Dictionary<string, ConversionAssumption>(StringComparer.Ordinal);
        var blocks = new List<HardBlock>();
        var consequences = 0;
        foreach (var issue in rejected.Concat(accepted))
        {
            var finding = AssistedGapClassifier.Classify(context, issue);
            if (finding.Block is { } block)
            {
                if (!blocks.Any(b => b.Category == block.Category && b.What == block.What && b.Where == block.Where))
                    blocks.Add(block);
                continue;
            }
            if (finding.Consequence) consequences++;
            foreach (var assumption in finding.Assumptions)
                assumptions[assumption.Key] = assumptions.TryGetValue(assumption.Key, out var known)
                    ? Merge(known, assumption)
                    : assumption;
        }
        // Two checks can report the same CICS statement (e.g. terminal binding and unbound statement);
        // keep the more specific entry when it covers the same lines.
        foreach (var general in assumptions.Values.Where(a => a.Key.StartsWith("cics:", StringComparison.Ordinal)
                     && a.Key.Count(c => c == ':') == 1 && a.SiteLines.Count > 0).ToList())
        {
            var specific = assumptions.Values.FirstOrDefault(a => a.Key.StartsWith(general.Key + ":", StringComparison.Ordinal)
                && general.SiteLines.All(a.SiteLines.Contains));
            if (specific is null) continue;
            assumptions.Remove(general.Key);
            assumptions[specific.Key] = Merge(specific, general);
        }
        foreach (var repair in ParserRepairs(factsDirectory, identity, blocks))
            assumptions[repair.Key] = repair;
        if (blocks.Count == 0 && assumptions.Count == 0 && consequences > 0)
            blocks.Add(new(BlockCategories.InconsistentEvidence, "Incomplete coverage with no recorded cause", identity,
                "The evidence says coverage is incomplete but names nothing that is missing, so there is nothing to assume.",
                "Run ./doctor.sh rekt-parse again; if it stays, report it as a parser bug with this program's dependency-evidence.json.",
                string.Join(" | ", accepted)));

        var plan = new AssistedProgramPlan(identity, blocks.Count > 0 ? AssistedLabels.Blocked
            : assumptions.Count > 0 ? AssistedLabels.Assumptions : AssistedLabels.Verified)
        {
            Assumptions = assumptions.Values.OrderBy(a => a.Kind, StringComparer.Ordinal).ThenBy(a => a.Key, StringComparer.Ordinal).ToList(),
            Blocks = blocks,
            ProcedureLines = context.Sites.ProcedureLines,
            Callees = context.DirectCallees,
            Hashes = Hashes(evidence),
            AcceptedIssues = blocks.Count > 0 ? [] : accepted,
        };
        return Judge(plan, thresholds);
    }

    // Repairs the parser made to read broken source (e.g. an assumed period). The code converts as
    // the parser read it, so each repair is an explicit assumption until the source is fixed.
    internal static IEnumerable<ConversionAssumption> ParserRepairs(string factsDirectory, string identity, List<HardBlock> blocks)
    {
        var path = Path.Combine(Path.GetDirectoryName(DependencyEvidenceGate.GetEvidencePath(factsDirectory, identity))!, "parse-warnings.json");
        if (!File.Exists(path)) return [];
        IReadOnlyList<string> warnings;
        try { warnings = RektParseDiagnostics.ParserWarnings(path); }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or InvalidDataException or System.Text.Json.JsonException)
        {
            blocks.Add(new(BlockCategories.InconsistentEvidence, "Unreadable parser warnings", path,
                "The parser's warning file cannot be read, so it is unknown what the parser repaired.",
                "Run ./doctor.sh rekt-parse again; if it stays, report it as a parser bug.", ex.Message));
            return [];
        }
        return warnings.Select(warning =>
        {
            var at = System.Text.RegularExpressions.Regex.Match(warning, @" at \S+ line (\d+)");
            var line = at.Success ? int.Parse(at.Groups[1].Value, CultureInfo.InvariantCulture) : 0;
            var key = "parser-repair:" + System.Text.RegularExpressions.Regex.Replace(
                (at.Success ? warning[..at.Index] : warning).ToLowerInvariant(), "[^a-z0-9]+", "-").Trim('-');
            return new ConversionAssumption(AssumptionKinds.ParserRepair, key, warning.TrimEnd('.') + ".",
                line > 0 ? $"{identity}:{line.ToString(CultureInfo.InvariantCulture)}" : identity,
                "Converted as the parser read it. Fix the source so the next parse needs no repair.")
            {
                Operation = warning,
                Raw = [warning],
            };
        });
    }

    internal static ConversionAssumption Merge(ConversionAssumption known, ConversionAssumption more)
    {
        var lines = known.SiteLines.Union(more.SiteLines).Order().ToList();
        return known with
        {
            Raw = [.. known.Raw.Union(more.Raw)],
            SiteLines = lines,
            Lines = Math.Max(lines.Count, Math.Max(known.Lines, more.Lines)),
            Where = MergeWhere(known.Where, more.Where),
        };
    }

    private static string? MergeWhere(string? a, string? b)
    {
        if (a is null || b is null || a == b) return a ?? b;
        var (pa, la) = SplitWhere(a);
        var (pb, lb) = SplitWhere(b);
        if (pa != pb) return a;
        var all = la.Union(lb).Distinct().OrderBy(n => n).ToList();
        return all.Count == 0 ? pa : $"{pa}:{string.Join(",", all.Take(5).Select(n => n.ToString(CultureInfo.InvariantCulture)))}{(all.Count > 5 ? ",…" : "")}";
    }

    private static (string Program, List<int> Lines) SplitWhere(string where)
    {
        var colon = where.LastIndexOf(':');
        if (colon < 0) return (where, []);
        var numbers = where[(colon + 1)..].Split(',').Select(t => int.TryParse(t, NumberStyles.Integer, CultureInfo.InvariantCulture, out var n) ? n : -1).ToList();
        return numbers.All(n => n >= 0) || numbers.Count > 0 && numbers.Take(numbers.Count - 1).All(n => n >= 0) && where.EndsWith('…')
            ? (where[..colon], numbers.Where(n => n >= 0).ToList()) : (where, []);
    }

    // Applies the low-confidence limits; a program over either limit is skipped for a person to check.
    internal static AssistedProgramPlan Judge(AssistedProgramPlan plan, AssistedThresholds thresholds)
    {
        if (plan.Label == AssistedLabels.Blocked) return plan;
        var lines = plan.Assumptions.Where(a => AssumptionKinds.UnknownBehaviour(a.Kind))
            .SelectMany(a => a.SiteLines).Distinct().Count();
        plan = plan with
        {
            AssumptionLines = lines,
            Label = plan.Assumptions.Count == 0 ? AssistedLabels.Verified : AssistedLabels.Assumptions,
            SkipReasons = [],
        };
        var reasons = new List<string>();
        if (plan.AssumptionCount > thresholds.MaxAssumptions)
            reasons.Add($"{plan.AssumptionCount} assumptions; the limit is {thresholds.MaxAssumptions}.");
        if (plan.ProcedureLines > 0 && plan.AssumptionShare > thresholds.MaxShare)
            reasons.Add($"{AssistedThresholds.Percent(plan.AssumptionShare)} of its procedure lines are operations with unknown behaviour; "
                + $"the limit is {AssistedThresholds.Percent(thresholds.MaxShare)}.");
        return reasons.Count == 0 ? plan : plan with { Label = AssistedLabels.Skipped, SkipReasons = reasons };
    }

    // A caller of a blocked or skipped program still converts, with that callee listed as not converted.
    // A caller of a program converted with assumptions inherits a note, never a block.
    internal static List<AssistedProgramPlan> PropagateCallees(List<AssistedProgramPlan> plans, AssistedThresholds thresholds)
    {
        var byStem = plans.GroupBy(p => Stem(p.Program), StringComparer.OrdinalIgnoreCase)
            .Where(g => g.Count() == 1).ToDictionary(g => g.Key, g => g.First(), StringComparer.OrdinalIgnoreCase);
        bool changed;
        var guard = 0;
        do
        {
            changed = false;
            for (var i = 0; i < plans.Count; i++)
            {
                var plan = plans[i];
                if (plan.Label == AssistedLabels.Blocked) continue;
                var assumptions = plan.Assumptions.ToList();
                // Evidence lists gaps of indirect callees too; those in this plan are judged through the direct callee.
                var updated = assumptions.RemoveAll(a => a.Key.StartsWith("callee:", StringComparison.Ordinal)
                    && a.Key["callee:".Length..] is var indirect
                    && !plan.Callees.Contains(indirect, StringComparer.OrdinalIgnoreCase)
                    && byStem.TryGetValue(indirect, out var reached) && reached.Program != plan.Program) > 0;
                foreach (var callee in plan.Callees.Distinct(StringComparer.OrdinalIgnoreCase))
                {
                    if (!byStem.TryGetValue(callee, out var target) || target.Program == plan.Program) continue;
                    target = plans.First(p => p.Program == target.Program);
                    var name = callee.ToUpperInvariant();
                    var key = $"callee:{name}";
                    var existing = assumptions.FindIndex(a => a.Key == key);
                    var known = existing >= 0 ? assumptions[existing] : null;
                    var wanted = target.Label switch
                    {
                        AssistedLabels.Blocked or AssistedLabels.Skipped => new ConversionAssumption(AssumptionKinds.CalleeNotConverted, key,
                            $"{name} is not converted in this run ({AssistedLabels.Title(target.Label).ToLowerInvariant()}).",
                            known?.Where ?? plan.Program,
                            $"Calls {name} through its call-target interface; {name}'s own behaviour is not converted here.")
                        {
                            Boundary = AssistedGapClassifier.CallTargetName(name),
                            Operation = $"call {name}",
                            Lines = known?.Lines ?? 0,
                            SiteLines = known?.SiteLines ?? [],
                            Raw = known?.Raw ?? [],
                        },
                        _ when known is not null => known with
                        {
                            Kind = AssumptionKinds.CalleeWithAssumptions,
                            What = target.Label == AssistedLabels.Assumptions
                                ? $"{name} converts in this run with its own assumptions."
                                : $"{name} converts in this run.",
                            Assumption = $"Calls {name} through its call-target interface; see {name} for its own assumptions.",
                        },
                        _ => null,
                    };
                    if (wanted is null || known is not null && known.Kind == wanted.Kind && known.What == wanted.What) continue;
                    if (existing >= 0) assumptions[existing] = wanted;
                    else assumptions.Add(wanted);
                    updated = true;
                }
                if (!updated) continue;
                plans[i] = Judge(plan with
                {
                    Assumptions = assumptions.OrderBy(a => a.Kind, StringComparer.Ordinal).ThenBy(a => a.Key, StringComparer.Ordinal).ToList(),
                }, thresholds);
                changed |= plans[i].Label != plan.Label;
            }
        } while (changed && ++guard < plans.Count + 2);
        return plans;
    }

    // Leaves first: a callee comes before its callers so callers see its converted interface. A
    // cycle is broken at the alphabetically first program still waiting.
    internal static List<AssistedProgramPlan> Ordered(List<AssistedProgramPlan> plans)
    {
        var byStem = plans.GroupBy(p => Stem(p.Program), StringComparer.OrdinalIgnoreCase)
            .ToDictionary(g => g.Key, g => g.Select(p => p.Program).ToList(), StringComparer.OrdinalIgnoreCase);
        var waiting = plans.ToDictionary(p => p.Program, p => p.Callees
            .SelectMany(c => byStem.GetValueOrDefault(c) ?? []).Where(c => c != p.Program).ToHashSet(StringComparer.Ordinal),
            StringComparer.Ordinal);
        var order = new List<string>();
        while (waiting.Count > 0)
        {
            var ready = waiting.Where(w => w.Value.All(c => !waiting.ContainsKey(c))).Select(w => w.Key)
                .Order(StringComparer.Ordinal).ToList();
            if (ready.Count == 0) ready = [waiting.Keys.Order(StringComparer.Ordinal).First()];
            foreach (var program in ready)
            {
                order.Add(program);
                waiting.Remove(program);
            }
        }
        var index = order.Select((program, i) => (program, i)).ToDictionary(x => x.program, x => x.i + 1, StringComparer.Ordinal);
        return plans.Select(p => p with { Order = index[p.Program] }).OrderBy(p => p.Order).ToList();
    }

    private static string Stem(string program) => Path.GetFileNameWithoutExtension(program);

    internal static EvidenceHashes? Hashes(DependencyEvidence? evidence)
    {
        if (evidence is null) return null;
        var definitions = string.Join("\n", evidence.Definitions
            .Select(d => $"{d.Kind}|{d.Name}|{d.Sha256}").Order(StringComparer.Ordinal));
        return new(evidence.OriginalSourceSha256 ?? "", evidence.ExportSha256 ?? "",
            Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(definitions))));
    }

    // Splits the evidence's aggregated diagnostics by owner using the program's own export tree.
    internal static AssistedProgramContext Context(string identity, string sourcePath, DependencyEvidence? evidence)
    {
        var copybooks = evidence?.Definitions.Where(d => d.Kind == "COPY").Select(d => d.Path) ?? [];
        var context = new AssistedProgramContext
        {
            Program = identity,
            Sites = CobolSourceSites.Read(sourcePath, copybooks),
        };
        foreach (var diagnostic in evidence?.UnresolvedDiagnostics ?? [])
            if (diagnostic.StartsWith("original-operation-not-exported:", StringComparison.Ordinal))
                context.NotExportedKinds.Add(diagnostic.Split(':')[1]);
        if (evidence is null || string.IsNullOrWhiteSpace(evidence.ExportPath) || !File.Exists(evidence.ExportPath)) return context;
        JsonNode? root;
        try { root = JsonNode.Parse(File.ReadAllText(evidence.ExportPath)); }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or System.Text.Json.JsonException) { return context; }
        if (root is not JsonObject) return context;

        void Own(JsonNode? node)
        {
            foreach (var diagnostic in Strings(node?["dependencyDiagnostics"])) context.OwnDiagnostics.Add(diagnostic);
            foreach (var child in Children(node).Where(c => Kind(c) is "COPY" or "PLATFORM_COPY")) Own(child);
        }
        void Callee(JsonNode? node, string owner)
        {
            foreach (var diagnostic in Strings(node?["dependencyDiagnostics"])) context.CalleeDiagnostics.TryAdd(diagnostic, owner);
            foreach (var child in Children(node)) Callee(child, owner);
        }
        Own(root);
        foreach (var child in Children(root).Where(c => CalleeKinds.Contains(Kind(c) ?? "")))
        {
            var name = child?["callTarget"]?["name"]?.GetValue<string>();
            if (string.IsNullOrWhiteSpace(name)) continue;
            var stem = Path.GetFileNameWithoutExtension(name);
            if (!context.DirectCallees.Contains(stem, StringComparer.OrdinalIgnoreCase)) context.DirectCallees.Add(stem);
            Callee(child, stem.ToUpperInvariant());
        }
        foreach (var statement in root["dependencyDialectStatements"] as JsonArray ?? [])
        {
            var kind = statement?["kind"]?.GetValue<string>();
            var bound = kind switch
            {
                "EXEC_CICS" => RektEvidence.NativeCicsStatementBound(statement),
                "EXEC_SQL" => RektEvidence.NativeSqlStatementBound(statement),
                _ => true,
            };
            if (bound) continue;
            var line = statement?["line"] is JsonValue value
                ? int.TryParse(value.ToString(), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out var n) ? n : 0
                : 0;
            context.UnboundStatements.Add((kind!, statement?["operation"]?.GetValue<string>() ?? "",
                statement?["sourceText"]?.GetValue<string>() ?? "", line));
        }
        return context;
    }

    private static string? Kind(JsonNode? node) => node?["dependencyKind"]?.GetValue<string>();

    private static IEnumerable<JsonNode?> Children(JsonNode? node) => node?["dependencies"] as JsonArray ?? [];

    private static IEnumerable<string> Strings(JsonNode? node) =>
        (node as JsonArray ?? []).Select(item => item?.GetValue<string>()).Where(s => !string.IsNullOrEmpty(s))!;

    private static DialectRules? LoadRules(string sourceRoot)
    {
        var explicitPath = Environment.GetEnvironmentVariable("STARFORGE_RULES");
        var explicitShared = Environment.GetEnvironmentVariable("STARFORGE_SHARED_RULES");
        var parent = Directory.GetParent(Path.GetFullPath(sourceRoot.TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar)));

        var sharedPath = !string.IsNullOrWhiteSpace(explicitShared)
            ? (explicitShared.Equals("none", StringComparison.OrdinalIgnoreCase) ? null : explicitShared)
            : string.IsNullOrWhiteSpace(explicitPath) && parent is not null
                ? Path.Combine(parent.FullName, "contracts", "starforge-dialect.json")
                : null;
        var localPath = !string.IsNullOrWhiteSpace(explicitPath)
            ? explicitPath
            : parent is not null
                ? Path.Combine(parent.FullName, "Config", "starforge-dialect.local.json")
                : null;

        try
        {
            var shared = !string.IsNullOrWhiteSpace(sharedPath) && File.Exists(sharedPath) ? DialectRules.Load(sharedPath) : DialectRules.Empty;
            var local = !string.IsNullOrWhiteSpace(localPath) && File.Exists(localPath) ? DialectRules.Load(localPath) : DialectRules.Empty;
            var merged = DialectRules.Merge(shared, local);
            return merged.IsEmpty ? null : merged;
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or InvalidDataException)
        {
            return null;
        }
    }
}
