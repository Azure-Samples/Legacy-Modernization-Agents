using System.Globalization;
using System.Text;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;

namespace CobolToQuarkusMigration.Agents;

// Deterministic check that COBOL structure survived conversion. No LLM involvement: a
// validator that guesses is worse than no validator.
internal static class ConversionParityValidator
{
    internal const string ProceduresAxis = "procedures";
    internal const string DataFieldsAxis = "dataFields";
    internal const string CallTargetsAxis = "callTargets";
    internal const string SqlTablesAxis = "sqlTables";

    // Preview's published weighting, kept so scores stay comparable across branches.
    private const double ProceduresWeight = 0.40;
    private const double DataFieldsWeight = 0.25;
    private const double CallTargetsWeight = 0.20;
    private const double SqlTablesWeight = 0.15;

    // Below this length a name matches too much to mean anything.
    private const int MinimumComparableLength = 3;

    // Compact matching ignores word boundaries, so it needs a longer name to stay honest.
    private const int MinimumCompactLength = 4;

    // Weight of a symbol found only in comments or string literals. Not zero, because renaming
    // is legitimate; not one, because a comment is not converted code.
    private const double CommentEvidenceWeight = 0.5;

    // Storage-section prefixes carry no meaning a converter is expected to preserve.
    private static readonly HashSet<string> ScopePrefixes =
        new(StringComparer.Ordinal) { "ws", "ls", "lk", "fd", "sd" };

    private static readonly HashSet<string> PerformKeywords = new(StringComparer.OrdinalIgnoreCase)
    {
        "THRU", "THROUGH", "UNTIL", "VARYING", "TIMES", "TEST", "BEFORE", "AFTER",
        "FROM", "BY", "WITH", "AND", "OR", "NOT", "GIVING", "END-PERFORM", "PERFORM",
    };

    // The guard's own markers, plus the converter fallbacks emitted when the AI service is
    // unreachable. All are direct evidence of a failed conversion rather than a weak one.
    private static readonly string[] StubMarkers =
    {
        "CONVERSION DID NOT PRODUCE USABLE",
        "CHUNK CONVERSION DID NOT PRODUCE USABLE",
        "Placeholder implementation generated because the AI conversion service was unavailable",
    };

    private const string StubDetail =
        "File is a diagnostic stub or converter fallback; no converted code was produced.";

    internal static ProgramParityResult Evaluate(
        string program,
        string? generatedFile,
        string generatedCode,
        StructuralContext? structuralContext,
        ProgramFacts? facts,
        StubCopybookCatalog? stubCopybooks = null)
    {
        stubCopybooks ??= StubCopybookCatalog.Empty;
        var symbols = new SourceSymbols(generatedCode);
        var isStub = StubMarkers.Any(m => generatedCode.Contains(m, StringComparison.OrdinalIgnoreCase));

        // A guard stub is direct evidence the conversion failed, so it is a measured zero even
        // without structural context. Reporting it as unmeasurable would hide a known failure.
        if (structuralContext is null || structuralContext.Provenance == StructuralProvenance.None)
        {
            if (!isStub)
            {
                return new ProgramParityResult
                {
                    Program = program,
                    GeneratedFile = generatedFile,
                    Outcome = ParityOutcome.NotEvaluated,
                    NotEvaluatedReason =
                        "No structural context available; parity cannot be measured. Run './doctor.sh rekt-full'.",
                    Provenance = structuralContext?.Provenance.ToString(),
                    StructuralConfidence = structuralContext?.Confidence,
                };
            }

            return new ProgramParityResult
            {
                Program = program,
                GeneratedFile = generatedFile,
                Outcome = ParityOutcome.Evaluated,
                Score = 0,
                IsDiagnosticStub = true,
                Provenance = structuralContext?.Provenance.ToString(),
                StructuralConfidence = structuralContext?.Confidence,
                Gaps = [new ParityGap
                {
                    Axis = "file",
                    Symbol = generatedFile ?? program,
                    Kind = ParityGapKind.Missing,
                    Detail = StubDetail,
                }],
            };
        }

        // A stub or a file with no code at all is not a conversion, so a name surviving in its
        // comments is not evidence that anything was converted.
        var creditComments = !isStub && symbols.HasCode;

        var fieldNames = CollectDataFields(
            structuralContext, stubCopybooks, out var allFieldNames, out var stubbed, out var unreferencedCopybookCount);
        var expectedByAxis = new Dictionary<string, List<ExpectedSymbol>>
        {
            [ProceduresAxis] = structuralContext.Context.IsCopybook ? [] : CollectProcedures(structuralContext.Context, allFieldNames),
            [DataFieldsAxis] = fieldNames,
            [CallTargetsAxis] = structuralContext.Context.IsCopybook ? [] : CollectCallTargets(structuralContext.Context, facts),
            [SqlTablesAxis] = structuralContext.Context.IsCopybook ? [] : CollectSqlTables(structuralContext.Context, facts),
        };

        // Assisted runs: a platform call whose behaviour is an explicit assumption is reached through
        // the generated boundary, so its name is not expected in the code. Everything else is still scored.
        var assumedCalls = AssumedCallTargets(program);
        var assumedExcluded = expectedByAxis[CallTargetsAxis].RemoveAll(e => assumedCalls.Contains(e.Original));

        var weights = new Dictionary<string, double>
        {
            [ProceduresAxis] = ProceduresWeight,
            [DataFieldsAxis] = DataFieldsWeight,
            [CallTargetsAxis] = CallTargetsWeight,
            [SqlTablesAxis] = SqlTablesWeight,
        };

        var axes = new List<ParityAxisResult>();
        var gaps = new List<ParityGap>();

        // A CALL target or SQL table named in a string literal is executable, not decorative:
        // JDBC, JPA @Table and dynamic program invocation can express it no other way. A
        // procedure or field name in a literal is still only a mention.
        var literalAxes = new HashSet<string>(StringComparer.Ordinal) { CallTargetsAxis, SqlTablesAxis };

        foreach (var (axisName, expected) in expectedByAxis)
        {
            axes.Add(ScoreAxis(
                axisName, weights[axisName], expected, symbols,
                creditComments, literalAxes.Contains(axisName), gaps,
                axisName == DataFieldsAxis ? unreferencedCopybookCount : 0));
        }

        IReadOnlyList<string> evidenceNotes = stubbed.Count == 0
            ? Array.Empty<string>()
            : new[]
            {
                string.Create(CultureInfo.InvariantCulture, $"{stubbed.Count} data field(s) excluded as artefacts of auto-generated stub copybooks: ")
                + string.Join(", ", stubbed.OrderBy(n => n, StringComparer.OrdinalIgnoreCase))
                + ". The real copybooks were not found, so field-level parity is measured against "
                + "incomplete evidence.",
            };

        if (unreferencedCopybookCount > 0)
        {
            var programDisplayName = Path.GetFileName(SourcePathHelper.NormalizeRelativePath(program));
            if (string.IsNullOrEmpty(programDisplayName)) programDisplayName = program;
            evidenceNotes = [.. evidenceNotes, string.Create(CultureInfo.InvariantCulture,
                $"{unreferencedCopybookCount} unreferenced copybook data field(s) excluded (declared in included copybooks and not referenced in {programDisplayName}).")];
        }

        if (assumedExcluded > 0)
            evidenceNotes = [.. evidenceNotes, string.Create(CultureInfo.InvariantCulture, $"{assumedExcluded} call target(s) not scored: they are platform operations ")
                + "converted as boundary calls with an explicit assumption (// ASSUMPTION:)."];
        if (AssistedConversionScope.For(program) is { Label: AssistedLabels.Assumptions } assisted)
            evidenceNotes = [.. evidenceNotes, string.Create(CultureInfo.InvariantCulture, $"Converted with {assisted.Assumptions.Count} assumption(s); ")
                + "this score does not make the program Verified."];

        if (structuralContext.Provenance == StructuralProvenance.SourceDeclared)
            evidenceNotes = [.. evidenceNotes, structuralContext.Notes
                ?? "Only directly declared source members were measured."];

        var scored = axes.Where(a => a.Coverage.HasValue).ToList();
        if (scored.Count == 0)
        {
            return new ProgramParityResult
            {
                Program = program,
                GeneratedFile = generatedFile,
                Outcome = ParityOutcome.NotEvaluated,
                NotEvaluatedReason =
                    "Structural context contains no comparable symbols on any axis.",
                Provenance = structuralContext.Provenance.ToString(),
                StructuralConfidence = structuralContext.Confidence,
                IsDiagnosticStub = isStub,
                EvidenceNotes = evidenceNotes,
                Axes = axes,
            };
        }

        // Renormalise over present axes so an absent axis neither rewards nor penalises.
        var totalWeight = scored.Sum(a => a.Weight);
        var score = scored.Sum(a => a.Weight * a.Coverage!.Value) / totalWeight;

        if (isStub)
        {
            // A stub converted nothing, so incidental token overlap is not coverage: the
            // fallback's own Run() method otherwise scored full marks against a RUN paragraph.
            score = 0;
            gaps.Insert(0, new ParityGap
            {
                Axis = "file",
                Symbol = Path.GetFileName(generatedFile ?? program),
                Kind = ParityGapKind.Missing,
                Detail = StubDetail,
            });
        }

        return new ProgramParityResult
        {
            Program = program,
            GeneratedFile = generatedFile,
            Outcome = ParityOutcome.Evaluated,
            Provenance = structuralContext.Provenance.ToString(),
            StructuralConfidence = structuralContext.Confidence,
            Score = Math.Round(score, 4),
            IsDiagnosticStub = isStub,
            EvidenceNotes = evidenceNotes,
            Axes = axes,
            Gaps = gaps,
        };
    }

    private static ParityAxisResult ScoreAxis(
        string axisName,
        double weight,
        List<ExpectedSymbol> expected,
        SourceSymbols symbols,
        bool creditComments,
        bool literalsAreCode,
        List<ParityGap> gaps,
        int additionalExcluded = 0)
    {
        var comparable = expected.Where(e => e.IsComparable).ToList();
        var shortExcluded = expected.Count - comparable.Count;
        var excluded = shortExcluded + additionalExcluded;

        if (comparable.Count == 0)
        {
            var note = expected.Count == 0
                ? additionalExcluded > 0
                    ? string.Create(CultureInfo.InvariantCulture,
                        $"All {additionalExcluded} symbol(s) excluded as unreferenced copybook fields.")
                    : "No symbols of this kind in the structural context."
                : additionalExcluded > 0
                    ? string.Create(CultureInfo.InvariantCulture,
                        $"All {excluded} symbol(s) excluded ({shortExcluded} too short or non-comparable, {additionalExcluded} unreferenced copybook field(s)).")
                    : string.Create(CultureInfo.InvariantCulture,
                        $"All {excluded} symbol(s) excluded as too short or non-comparable.");
            return new ParityAxisResult
            {
                Name = axisName,
                Weight = weight,
                Expected = 0,
                Excluded = excluded,
                Coverage = null,
                Note = note,
            };
        }

        int inCode = 0, inCommentsOnly = 0, missing = 0;

        var codeMatched = symbols.MatchCode(comparable, literalsAreCode);
        var commentMatched = symbols.MatchComments(comparable, codeMatched, literalsAreCode);
        var weakEvidence = literalsAreCode ? "comments" : "comments or string literals";

        for (var i = 0; i < comparable.Count; i++)
        {
            var symbol = comparable[i];

            if (codeMatched[i])
            {
                inCode++;
                continue;
            }

            if (commentMatched[i])
            {
                if (creditComments)
                {
                    inCommentsOnly++;
                    gaps.Add(new ParityGap
                    {
                        Axis = axisName,
                        Symbol = symbol.Original,
                        Kind = ParityGapKind.PossiblyRenamedOrMerged,
                        Detail = symbol.Detail ?? $"Present in {weakEvidence} only.",
                    });
                    continue;
                }

                missing++;
                gaps.Add(new ParityGap
                {
                    Axis = axisName,
                    Symbol = symbol.Original,
                    Kind = ParityGapKind.Missing,
                    Detail = symbol.Detail
                             ?? $"Present in {weakEvidence} only, in a file containing no converted code.",
                });
                continue;
            }

            missing++;
            gaps.Add(new ParityGap
            {
                Axis = axisName,
                Symbol = symbol.Original,
                Kind = ParityGapKind.Missing,
                Detail = symbol.Detail,
            });
        }

        // Comment-only evidence is weaker than code: a renamed procedure characteristically
        // survives as a comment, but a file that only names its symbols in comments converted
        // nothing. Half credit keeps a handful of renames passing while a hollow file fails.
        var covered = (inCode + CommentEvidenceWeight * inCommentsOnly) / comparable.Count;

        return new ParityAxisResult
        {
            Name = axisName,
            Weight = weight,
            Expected = comparable.Count,
            MatchedInCode = inCode,
            MatchedInCommentsOnly = inCommentsOnly,
            Missing = missing,
            Excluded = excluded,
            Coverage = covered,
        };
    }

    private static List<ExpectedSymbol> CollectProcedures(RektContext ctx, HashSet<string> fieldNames)
    {
        var names = new List<string>();

        foreach (var section in ctx.Sections)
        {
            // The loader synthesises "(implicit)" for paragraphs with no enclosing section.
            if (!string.IsNullOrWhiteSpace(section.Name) && section.Name != "(implicit)")
                names.Add(section.Name);

            names.AddRange(section.Paragraphs
                .Select(paragraph => paragraph.Name)
                .Where(name => !string.IsNullOrWhiteSpace(name)));
        }

        // PERFORM targets are the only source of procedure names when a program's paragraphs
        // were not recorded, but a PERFORM ... UNTIL condition names a data item, not a procedure.
        names.AddRange(ctx.PerformGraph
            .SelectMany(edge => SplitPerformTarget(edge.To))
            .Where(word => !fieldNames.Contains(word)));

        return Distinct(names).Select(n => new ExpectedSymbol(n)).ToList();
    }

    private static IEnumerable<string> SplitPerformTarget(string target)
    {
        if (string.IsNullOrWhiteSpace(target)) return Enumerable.Empty<string>();

        return target
            .Split(new[] { ' ', '\t', ',', '(', ')' }, StringSplitOptions.RemoveEmptyEntries)
            .Select(word => word.Trim().Trim('\'', '"', '.'))
            .Where(trimmed =>
                trimmed.Length != 0
                && !PerformKeywords.Contains(trimmed)
                && trimmed.Any(char.IsLetter));
    }

    private static List<ExpectedSymbol> CollectDataFields(
        StructuralContext structuralContext,
        StubCopybookCatalog stubCopybooks,
        out HashSet<string> allFieldNames,
        out List<string> stubbed,
        out int unreferencedCopybookCount)
    {
        var ctx = structuralContext.Context;
        var found = new List<(string Name, string? Section)>();
        var conditionsByField = new Dictionary<string, List<string>>(StringComparer.OrdinalIgnoreCase);
        foreach (var item in ctx.DataStructure) FlattenDataItem(item, found, conditionsByField, null);

        // A copybook of bare condition names (IBM's CEEIGZCT feedback-token list) has no storage
        // of its own, so its names are the whole contract. Skipping them left it unmeasured.
        var conditionNamesOnly = false;
        if (found.Count == 0)
        {
            foreach (var item in ctx.DataStructure) FlattenConditionNames(item, found, null);
            conditionNamesOnly = found.Count > 0;
        }

        var sections = new Dictionary<string, string?>(StringComparer.OrdinalIgnoreCase);
        foreach (var (name, section) in found) sections.TryAdd(name, section);

        var distinct = Distinct(found.Select(f => f.Name));
        stubbed = distinct.Where(stubCopybooks.Contains).ToList();
        var nonStub = distinct.Where(n => !stubCopybooks.Contains(n)).ToList();

        allFieldNames = new HashSet<string>(nonStub, StringComparer.OrdinalIgnoreCase);
        foreach (var conditions in conditionsByField.Values)
            foreach (var condition in conditions)
                allFieldNames.Add(condition);

        unreferencedCopybookCount = 0;

        // Copybook DTOs exist to expose every declared member; programs only convert copybook fields they actually touch.
        CobolSourceScan? sourceScan = null;
        if (!ctx.IsCopybook && !string.IsNullOrWhiteSpace(structuralContext.UnexpandedSource))
        {
            var scanned = CobolSourceScanner.Scan(structuralContext.UnexpandedSource);
            if (scanned.HasCopyDirective)
                sourceScan = scanned;
        }

        var result = new List<ExpectedSymbol>(nonStub.Count);
        foreach (var name in nonStub)
        {
            var detail = conditionNamesOnly
                ? "Condition name (level 88); the source declares no storage fields."
                : DescribeSection(sections.GetValueOrDefault(name));

            if (sourceScan is null || sourceScan.Identifiers.Contains(name))
            {
                result.Add(new ExpectedSymbol(name, detail: detail));
                continue;
            }

            // A copybook flag tested only via an 88-level condition name is still active in the program,
            // and converters legitimately emit either the backing field or is<Condition>().
            if (conditionsByField.TryGetValue(name, out var conditions))
            {
                var referencedAliases = Distinct(conditions)
                    .Where(sourceScan.Identifiers.Contains)
                    .Select(c => new ExpectedSymbol(c))
                    .Where(s => s.IsComparable)
                    .ToList();
                if (referencedAliases.Count > 0)
                {
                    result.Add(new ExpectedSymbol(name, detail: detail, aliases: referencedAliases));
                    continue;
                }
            }

            unreferencedCopybookCount++;
        }

        return result;
    }

    private static void FlattenConditionNames(
        RektDataItem item, List<(string Name, string? Section)> into, string? inheritedSection)
    {
        var name = item.Name?.Trim() ?? "";
        var section = item.SourceSection ?? inheritedSection;
        if (item.Level == 88 && name.Length > 0 && !IsProcedureRegister(item))
            into.Add((name, section));

        foreach (var child in item.Children) FlattenConditionNames(child, into, section);
    }

    // A LINKAGE field is supplied by the caller, so a program that only reads it through a
    // condition name legitimately never spells it out. Saying where it came from stops the gap
    // being read as a dropped field.
    private static string? DescribeSection(string? section) =>
        string.Equals(section, "LINKAGE", StringComparison.OrdinalIgnoreCase)
            ? "Declared in the LINKAGE SECTION; supplied by the caller."
            : null;

    private static void FlattenDataItem(
        RektDataItem item,
        List<(string Name, string? Section)> into,
        Dictionary<string, List<string>> conditionsByField,
        string? inheritedSection)
    {
        var name = item.Name?.Trim() ?? "";
        var section = item.SourceSection ?? inheritedSection;
        var keep =
            name.Length > 0
            && item.Level >= 0
            && item.Level != 88   // condition names are booleans over another field, not storage
            && item.Level != 66   // RENAMES aliases an existing field
            && !IsProcedureRegister(item)
            && !name.Equals("FILLER", StringComparison.OrdinalIgnoreCase)
            && !name.StartsWith("TypedRecord", StringComparison.Ordinal);

        if (keep)
        {
            into.Add((name, section));
            CollectOwnConditionNames(item, name, conditionsByField);
        }

        foreach (var child in item.Children) FlattenDataItem(child, into, conditionsByField, section);
    }

    // Only direct 88-level children belong to `fieldName`; subordinate 05/10 storage children own their own conditions.
    private static void CollectOwnConditionNames(
        RektDataItem item, string fieldName, Dictionary<string, List<string>> conditionsByField)
    {
        foreach (var child in item.Children)
        {
            if (child.Level != 88 || IsProcedureRegister(child)) continue;

            var condName = child.Name?.Trim() ?? "";
            if (condName.Length > 0)
            {
                if (!conditionsByField.TryGetValue(fieldName, out var list))
                {
                    list = new List<string>();
                    conditionsByField[fieldName] = list;
                }
                list.Add(condName);
            }

            CollectOwnConditionNames(child, fieldName, conditionsByField);
        }
    }

    // A data node attributed to the PROCEDURE DIVISION is a special register smojol injected
    // (WHEN-COMPILED, TALLY), not declared storage, so no conversion can be expected to carry it.
    private static bool IsProcedureRegister(RektDataItem item) =>
        string.Equals(item.SourceSection, "PROCEDURE_DIVISION", StringComparison.OrdinalIgnoreCase);

    private static readonly string[] CobolSourceExtensions = { ".cbl", ".cob", ".cpy", ".ccp", ".cobol" };

    private static HashSet<string> AssumedCallTargets(string program)
    {
        var assumed = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        if (AssistedConversionScope.For(program) is not { } plan) return assumed;
        foreach (var assumption in plan.Assumptions.Where(a => a.Kind is AssumptionKinds.PlatformOperation or AssumptionKinds.DynamicCall))
        {
            var parts = assumption.Key.Split(':');
            if (parts[0] is "mq" or "dynamic" or "platform" && parts.Length > 1) assumed.Add(parts[^1]);
        }
        return assumed;
    }

    private static List<ExpectedSymbol> CollectCallTargets(RektContext ctx, ProgramFacts? facts)
    {
        // Dynamic targets name a variable resolved at runtime, so no generated identifier can
        // be expected to carry them. Facts list callees unfiltered, so the exclusion has to be
        // reapplied here rather than relying on the source that produced the list.
        var dynamicTargets = ctx.CallTargets
            .Where(c => c.IsDynamic && !string.IsNullOrWhiteSpace(c.TargetProgram))
            .Select(c => c.TargetProgram)
            .ToHashSet(StringComparer.OrdinalIgnoreCase);

        var names = facts?.Callees is { Count: > 0 } callees
            ? callees.Where(n => !dynamicTargets.Contains(n)).ToList()
            : ctx.CallTargets.Where(c => !c.IsDynamic).Select(c => c.TargetProgram).ToList();

        return Distinct(names)
            .Select(n => new ExpectedSymbol(n, comparable: ComparableProgramName(n)))
            .ToList();
    }

    // Facts record a callee as a source-relative path so identity stays unique across duplicate
    // basenames; only the program stem can plausibly appear in generated code.
    private static string ComparableProgramName(string name)
    {
        var trimmed = name.Trim().Trim('\'', '"').Replace('\\', '/');
        if (trimmed.Length == 0) return name;

        var segment = trimmed[(trimmed.LastIndexOf('/') + 1)..];
        if (segment.Length == 0) return trimmed;

        foreach (var ext in CobolSourceExtensions)
        {
            if (segment.EndsWith(ext, StringComparison.OrdinalIgnoreCase))
                return segment[..^ext.Length];
        }

        return segment;
    }

    private static List<ExpectedSymbol> CollectSqlTables(RektContext ctx, ProgramFacts? facts)
    {
        // Operations are carried into the gap detail but not scored: SELECT has no predictable
        // textual form in JPA or JDBC, so matching on it would invent failures.
        if (facts?.Io.DbTables is { Count: > 0 } tables)
        {
            return tables
                .Where(t => !string.IsNullOrWhiteSpace(t.Name))
                .GroupBy(t => t.Name, StringComparer.OrdinalIgnoreCase)
                .Select(g => new ExpectedSymbol(
                    g.Key,
                    $"SQL operations on this table: {string.Join(", ", g.SelectMany(t => t.Operations).Distinct())}"))
                .ToList();
        }

        var fromContext = ctx.SqlStatements
            .SelectMany(s => s.Tables.Select(t => (Table: t, s.Operation)))
            .Where(x => !string.IsNullOrWhiteSpace(x.Table))
            .GroupBy(x => x.Table, StringComparer.OrdinalIgnoreCase)
            .Select(g => new ExpectedSymbol(
                g.Key,
                $"SQL operations on this table: {string.Join(", ", g.Select(x => x.Operation).Distinct())}"))
            .ToList();

        return fromContext;
    }

    private static List<string> Distinct(IEnumerable<string> names) => names
        .Where(n => !string.IsNullOrWhiteSpace(n))
        .Select(n => n.Trim())
        .Distinct(StringComparer.OrdinalIgnoreCase)
        .ToList();

    internal sealed class ExpectedSymbol
    {
        internal ExpectedSymbol(
            string original,
            string? detail = null,
            string? comparable = null,
            IReadOnlyList<ExpectedSymbol>? aliases = null)
        {
            Original = original;
            Detail = detail;
            Aliases = aliases;

            var all = Tokenizer.SplitIdentifier(comparable ?? original);
            Tokens = all.Where(t => !t.All(char.IsDigit)).ToList();

            CoreTokens = Tokens.Count > 1 && ScopePrefixes.Contains(Tokens[0])
                ? Tokens.Skip(1).ToList()
                : Tokens;

            Compact = string.Concat(Tokens);
            CompactCore = string.Concat(CoreTokens);
        }

        internal string Original { get; }
        internal string? Detail { get; }
        internal IReadOnlyList<ExpectedSymbol>? Aliases { get; }
        internal List<string> Tokens { get; }
        internal List<string> CoreTokens { get; }
        internal string Compact { get; }
        internal string CompactCore { get; }

        internal bool IsComparableSelf => CompactCore.Length >= MinimumComparableLength;
        internal bool IsComparable => IsComparableSelf || (Aliases?.Any(a => a.IsComparable) ?? false);
    }

    // Identifiers from a generated file, kept in two buckets so a name that survives only
    // inside a comment is distinguishable from one that survives in code.
    internal sealed class SourceSymbols
    {
        private readonly List<Candidate> _code = new();
        private readonly List<Candidate> _comments = new();
        private readonly List<Candidate> _literals = new();

        internal SourceSymbols(string source)
        {
            var (code, comments, literals) = Tokenizer.Split(source);
            Load(code, _code, joinHyphens: false);
            // Comments and literals carry original COBOL names verbatim, so hyphens there join a
            // single symbol rather than separating operands as they would in code.
            Load(comments, _comments, joinHyphens: true);
            Load(literals, _literals, joinHyphens: true);
        }

        internal bool HasCode => _code.Count > 0;

        // Distinct forms only. Twelve fields named WS-LINE-01..12 all reduce to the same
        // comparable tokens, so without deduplication plus consumption a single generated
        // wsLine01 would satisfy all twelve and report a 92% loss as complete parity.
        private static void Load(string text, List<Candidate> pool, bool joinHyphens)
        {
            var seen = new HashSet<string>(StringComparer.Ordinal);
            foreach (var parts in Tokenizer.ExtractIdentifiers(text, joinHyphens)
                         .Select(Tokenizer.SplitIdentifier)
                         .Where(parts => parts.Count > 0))
            {
                var key = string.Join("\u0001", parts);
                if (seen.Add(key))
                    pool.Add(new Candidate(parts, string.Concat(parts.Where(p => !p.All(char.IsDigit)))));
            }
        }

        internal bool[] MatchCode(IReadOnlyList<ExpectedSymbol> expected, bool literalsAreCode)
            => Assign(expected, literalsAreCode ? Concat(_code, _literals) : _code, null);

        internal bool[] MatchComments(
            IReadOnlyList<ExpectedSymbol> expected, bool[] alreadyMatched, bool literalsAreCode)
            => Assign(expected, literalsAreCode ? _comments : Concat(_comments, _literals), alreadyMatched);

        private static List<Candidate> Concat(List<Candidate> a, List<Candidate> b)
        {
            var merged = new List<Candidate>(a.Count + b.Count);
            merged.AddRange(a);
            merged.AddRange(b);
            return merged;
        }

        // Each candidate satisfies at most one expected symbol. Exact token sequences are
        // assigned first so a short name cannot consume the candidate a longer one needs:
        // customerId would otherwise be taken by CUSTOMER, leaving CUSTOMER-ID unmatched.
        private static bool[] Assign(
            IReadOnlyList<ExpectedSymbol> expected, List<Candidate> pool, bool[]? skip)
        {
            var matched = new bool[expected.Count];
            var used = new bool[pool.Count];

            // Ordering by pass alone is not enough, because CUSTOMER and CUSTOMER-ID both match
            // customerId by sequence and so compete within the same pass. Whichever the structural
            // context happens to list first wins, and the loser cannot fall back to a shorter
            // candidate, since a longer token sequence never fits inside one. Claiming the most
            // specific symbol first keeps a conversion that produced both from losing credit.
            var order = Enumerable.Range(0, expected.Count)
                .OrderByDescending(i => expected[i].Tokens.Count)
                .ThenByDescending(i => expected[i].Compact.Length)
                .ToArray();

            for (var pass = 0; pass < 2; pass++)
            {
                // Indexed rather than foreach: the guard below reads `matched`, which earlier
                // iterations mutate, so the filter cannot be hoisted into the sequence.
                for (var k = 0; k < order.Length; k++)
                {
                    var i = order[k];
                    if (matched[i] || (skip is not null && skip[i])) continue;

                    for (var j = 0; j < pool.Count; j++)
                    {
                        if (used[j]) continue;

                        var hit = pass == 0
                            ? MatchesSequence(pool[j], expected[i])
                            : MatchesCompact(pool[j], expected[i]);

                        if (!hit) continue;

                        matched[i] = true;
                        used[j] = true;
                        break;
                    }
                }
            }

            return matched;
        }

        private static bool MatchesSequence(Candidate candidate, ExpectedSymbol symbol) =>
            MatchesSequenceSelf(candidate, symbol)
            || (symbol.Aliases?.Any(a => MatchesSequenceSelf(candidate, a)) ?? false);

        private static bool MatchesSequenceSelf(Candidate candidate, ExpectedSymbol symbol) =>
            symbol.IsComparableSelf
            && (ContainsSequence(candidate.Tokens, symbol.Tokens)
                || (!ReferenceEquals(symbol.CoreTokens, symbol.Tokens)
                    && ContainsSequence(candidate.Tokens, symbol.CoreTokens)));

        // COBOL names are unhyphenated inside a word (SUBPGM01), so word boundaries alone
        // miss conversions that reintroduce them (SubPgm01Service).
        private static bool MatchesCompact(Candidate candidate, ExpectedSymbol symbol) =>
            MatchesCompactSelf(candidate, symbol)
            || (symbol.Aliases?.Any(a => MatchesCompactSelf(candidate, a)) ?? false);

        private static bool MatchesCompactSelf(Candidate candidate, ExpectedSymbol symbol) =>
            (symbol.Compact.Length >= MinimumCompactLength
             && candidate.Compact.Contains(symbol.Compact, StringComparison.Ordinal))
            || (symbol.CompactCore.Length >= MinimumCompactLength
                && candidate.Compact.Contains(symbol.CompactCore, StringComparison.Ordinal));

        private static bool ContainsSequence(List<string> haystack, List<string> needle)
        {
            if (needle.Count == 0 || needle.Count > haystack.Count) return false;

            for (var start = 0; start <= haystack.Count - needle.Count; start++)
            {
                var matched = true;
                for (var i = 0; i < needle.Count; i++)
                {
                    if (!string.Equals(haystack[start + i], needle[i], StringComparison.Ordinal))
                    {
                        matched = false;
                        break;
                    }
                }

                if (matched) return true;
            }

            return false;
        }

        private sealed record Candidate(List<string> Tokens, string Compact);
    }
    internal static class Tokenizer
    {
        // Ambiguity resolves toward the comment bucket: under-counting code produces a visible
        // gap, whereas leaking comment text into code produces a silent false pass.
        internal static (string Code, string Comments) SplitCodeAndComments(string source)
        {
            var (code, comments, literals) = Split(source);
            return (code, comments + " " + literals);
        }

        // Literals are kept apart from comments because for CALL targets and SQL tables the
        // literal is the executable form: JDBC and JPA can only name a table inside a string.
        internal static (string Code, string Comments, string Literals) Split(string source)
        {
            var code = new StringBuilder(source.Length);
            var comments = new StringBuilder();
            var literals = new StringBuilder();
            var i = 0;

            while (i < source.Length)
            {
                var c = source[i];
                var next = i + 1 < source.Length ? source[i + 1] : '\0';

                if (c == '/' && next == '/')
                {
                    i = Consume(source, i + 2, comments, s => s == '\n');
                    continue;
                }

                if (c == '/' && next == '*')
                {
                    i = ConsumeUntil(source, i + 2, comments, "*/");
                    continue;
                }

                if (c == '"' && next == '"' && i + 2 < source.Length && source[i + 2] == '"')
                {
                    i = ConsumeUntil(source, i + 3, literals, "\"\"\"");
                    continue;
                }

                if (c == '@' && next == '"')
                {
                    i = ConsumeVerbatim(source, i + 2, literals);
                    continue;
                }

                if (c is '"' or '\'')
                {
                    i = ConsumeQuoted(source, i + 1, literals, c);
                    continue;
                }

                code.Append(c);
                i++;
            }

            return (code.ToString(), comments.ToString(), literals.ToString());
        }

        private static int Consume(string source, int start, StringBuilder sink, Func<char, bool> stop)
        {
            var i = start;
            while (i < source.Length && !stop(source[i])) sink.Append(source[i++]);
            sink.Append(' ');
            return i;
        }

        private static int ConsumeUntil(string source, int start, StringBuilder sink, string terminator)
        {
            var end = source.IndexOf(terminator, start, StringComparison.Ordinal);
            if (end < 0) end = source.Length;
            sink.Append(source, start, end - start);
            sink.Append(' ');
            return Math.Min(end + terminator.Length, source.Length);
        }

        private static int ConsumeQuoted(string source, int start, StringBuilder sink, char quote)
        {
            var i = start;
            while (i < source.Length)
            {
                if (source[i] == '\\') { i += 2; continue; }
                if (source[i] == quote) { i++; break; }
                if (source[i] == '\n') break;   // unterminated literal; do not swallow the file
                sink.Append(source[i++]);
            }

            sink.Append(' ');
            return i;
        }

        private static int ConsumeVerbatim(string source, int start, StringBuilder sink)
        {
            var i = start;
            while (i < source.Length)
            {
                if (source[i] == '"')
                {
                    if (i + 1 < source.Length && source[i + 1] == '"') { i += 2; continue; }
                    i++;
                    break;
                }

                sink.Append(source[i++]);
            }

            sink.Append(' ');
            return i;
        }

        internal static IEnumerable<string> ExtractIdentifiers(string text, bool joinHyphens = false)
        {
            var current = new StringBuilder();
            foreach (var c in text)
            {
                if (char.IsLetterOrDigit(c) || c == '_' || c == '$'
                    || (joinHyphens && c == '-' && current.Length > 0))
                {
                    current.Append(c);
                    continue;
                }

                if (current.Length > 0)
                {
                    yield return current.ToString();
                    current.Clear();
                }
            }

            if (current.Length > 0) yield return current.ToString();
        }

        internal static List<string> SplitIdentifier(string identifier)
        {
            var parts = new List<string>();
            var current = new StringBuilder();
            var previous = '\0';

            void Flush()
            {
                if (current.Length == 0) return;
                parts.Add(current.ToString().ToLowerInvariant());
                current.Clear();
            }

            for (var i = 0; i < identifier.Length; i++)
            {
                var c = identifier[i];
                if (!char.IsLetterOrDigit(c))
                {
                    Flush();
                    previous = '\0';
                    continue;
                }

                if (previous != '\0')
                {
                    var boundary =
                        (char.IsLower(previous) && char.IsUpper(c))
                        || char.IsDigit(previous) != char.IsDigit(c)
                        // SQLQuery: break before the last capital of a run followed by lowercase.
                        || (char.IsUpper(previous) && char.IsUpper(c)
                            && i + 1 < identifier.Length && char.IsLower(identifier[i + 1]));

                    if (boundary) Flush();
                }

                current.Append(c);
                previous = c;
            }

            Flush();
            return parts;
        }
    }

    internal sealed record CobolSourceScan(bool HasCopyDirective, HashSet<string> Identifiers);

    // Scans unexpanded COBOL program text to detect copybook directives and collect identifiers the program spells out.
    internal static class CobolSourceScanner
    {
        private static readonly HashSet<string> CommentEntryParagraphs = new(StringComparer.OrdinalIgnoreCase)
        {
            "AUTHOR", "INSTALLATION", "DATE-WRITTEN", "DATE-COMPILED", "SECURITY", "REMARKS",
        };

        private static readonly HashSet<string> IdentificationHeaders = new(StringComparer.OrdinalIgnoreCase)
        {
            "PROGRAM-ID", "CLASS-ID", "FACTORY", "OBJECT", "METHOD-ID", "FUNCTION-ID", "INTERFACE-ID", "OPTIONS",
        };

        private static readonly HashSet<string> IdmsCopyQualifiers = new(StringComparer.OrdinalIgnoreCase)
        {
            "RECORD", "FILE", "MODULE", "LR", "MAP-CONTROL", "MAP",
        };

        private static readonly HashSet<string> CopyClauseKeywords = new(StringComparer.OrdinalIgnoreCase)
        {
            "OF", "IN", "SUPPRESS", "REPLACING",
        };

        internal static CobolSourceScan Scan(string source)
        {
            var rawLines = source.Replace("\r\n", "\n").Replace('\r', '\n').Split('\n');
            for (var i = 0; i < rawLines.Length; i++)
                if (rawLines[i].Contains('\t'))
                    rawLines[i] = ExpandTabs(rawLines[i]);

            var isFixed = DetectInitialFixedFormat(rawLines);
            var debuggingMode = HasDebuggingMode(rawLines);
            var hasCopyDirective = false;
            var tokens = new List<CobolToken>();

            var inIdentification = false;
            var inCommentEntry = false;
            var inExecSql = false;
            var prevWord = "";
            var openQuote = '\0';
            var literalBuf = new StringBuilder();
            var prevLineCanContinueWord = false;

            foreach (var raw in rawLines)
            {
                if (TryParseSourceFormatDirective(raw, out var directiveFixed))
                {
                    isFixed = directiveFixed;
                    prevLineCanContinueWord = false;
                    continue;
                }

                if (openQuote == '\0' && IsLeadingIncludeDirective(raw))
                {
                    hasCopyDirective = true;
                    prevLineCanContinueWord = false;
                    continue;
                }

                if (raw.Length == 0)
                {
                    if (openQuote != '\0') { openQuote = '\0'; literalBuf.Clear(); }
                    prevLineCanContinueWord = false;
                    continue;
                }

                if (raw[0] is '*' or '/'
                    || (raw.Length > 6 && IsSequenceArea(raw.AsSpan(0, 6)) && raw[6] is '*' or '/'))
                {
                    continue;
                }

                if (!debuggingMode)
                {
                    if (isFixed && raw.Length > 6 && raw[6] is 'D' or 'd') continue;
                    var trimmedRaw = raw.AsSpan().TrimStart();
                    if (!isFixed
                        && trimmedRaw.StartsWith(">>D", StringComparison.OrdinalIgnoreCase)
                        && (trimmedRaw.Length == 3 || char.IsWhiteSpace(trimmedRaw[3])))
                    {
                        continue;
                    }
                }

                char indicator;
                string line;
                if (isFixed)
                {
                    if (raw.Length <= 7)
                    {
                        if (openQuote != '\0') { openQuote = '\0'; literalBuf.Clear(); }
                        prevLineCanContinueWord = false;
                        continue;
                    }

                    indicator = raw[6];
                    line = raw[7..Math.Min(raw.Length, 72)];
                }
                else
                {
                    indicator = ' ';
                    line = raw;
                }

                if (openQuote == '\0')
                {
                    UpdateDivisionState(line, ref inIdentification, ref inCommentEntry);
                    if (inIdentification && ShouldSkipIdentificationLine(line, ref inCommentEntry))
                    {
                        prevLineCanContinueWord = false;
                        continue;
                    }
                }

                var i = 0;
                var mergeWithPreviousWord = false;
                if (openQuote != '\0')
                {
                    if (isFixed && indicator == '-')
                    {
                        while (i < line.Length && char.IsWhiteSpace(line[i])) i++;
                        if (i < line.Length && line[i] is '\'' or '"') i++;
                    }
                    else
                    {
                        openQuote = '\0';
                        literalBuf.Clear();
                    }
                }
                else if (isFixed
                         && indicator == '-'
                         && prevLineCanContinueWord
                         && tokens.Count > 0
                         && !tokens[^1].IsLiteral
                         && tokens[^1].Value is not ("." or "=="))
                {
                    while (i < line.Length && char.IsWhiteSpace(line[i])) i++;
                    if (i < line.Length && IsCobolWordChar(line[i]))
                        mergeWithPreviousWord = true;
                }

                var endedInWordAtMargin = false;
                var endedWordWithHyphen = false;

                while (i < line.Length)
                {
                    if (openQuote != '\0')
                    {
                        var ch = line[i++];
                        if (ch == openQuote)
                        {
                            if (i < line.Length && line[i] == openQuote)
                            {
                                literalBuf.Append(openQuote);
                                i++;
                            }
                            else
                            {
                                tokens.Add(new CobolToken(literalBuf.ToString(), IsLiteral: true));
                                literalBuf.Clear();
                                openQuote = '\0';
                            }
                        }
                        else
                        {
                            literalBuf.Append(ch);
                        }

                        continue;
                    }

                    var c = line[i];
                    var next = i + 1 < line.Length ? line[i + 1] : '\0';

                    if (c == '*' && next == '>')
                    {
                        endedWordWithHyphen = false;
                        break;
                    }

                    if (inExecSql && c == '-' && next == '-')
                    {
                        endedWordWithHyphen = false;
                        break;
                    }

                    if (c == '=' && next == '=')
                    {
                        tokens.Add(new CobolToken("==", IsLiteral: false));
                        mergeWithPreviousWord = false;
                        endedWordWithHyphen = false;
                        i += 2;
                        continue;
                    }

                    if (c is '\'' or '"')
                    {
                        openQuote = c;
                        literalBuf.Clear();
                        mergeWithPreviousWord = false;
                        endedWordWithHyphen = false;
                        i++;
                        continue;
                    }

                    if (c == '.'
                        && (i + 1 == line.Length || char.IsWhiteSpace(next) || next is ',' or ';'))
                    {
                        tokens.Add(new CobolToken(".", IsLiteral: false));
                        mergeWithPreviousWord = false;
                        endedWordWithHyphen = false;
                        i++;
                        continue;
                    }

                    if (IsCobolWordStart(c) || (mergeWithPreviousWord && IsCobolWordChar(c)))
                    {
                        var start = i;
                        while (i < line.Length && IsCobolWordChar(line[i])) i++;
                        var word = line[start..i];

                        if (!mergeWithPreviousWord
                            && i < line.Length
                            && line[i] is '\'' or '"'
                            && IsLiteralPrefix(word))
                        {
                            openQuote = line[i++];
                            literalBuf.Clear();
                            endedWordWithHyphen = false;
                            continue;
                        }

                        if (mergeWithPreviousWord)
                        {
                            word = tokens[^1].Value + word;
                            tokens[^1] = new CobolToken(word, IsLiteral: false);
                            mergeWithPreviousWord = false;
                        }
                        else
                        {
                            tokens.Add(new CobolToken(word, IsLiteral: false));
                        }

                        if (prevWord.Equals("EXEC", StringComparison.OrdinalIgnoreCase)
                            && word.Equals("SQL", StringComparison.OrdinalIgnoreCase))
                        {
                            inExecSql = true;
                        }
                        else if (word.Equals("END-EXEC", StringComparison.OrdinalIgnoreCase))
                        {
                            inExecSql = false;
                        }

                        prevWord = word;
                        endedInWordAtMargin = isFixed && raw.Length >= 72 && i == line.Length;
                        endedWordWithHyphen = word.EndsWith('-') && line.AsSpan(i).Trim().IsEmpty;
                        continue;
                    }

                    if (!char.IsWhiteSpace(c)) endedWordWithHyphen = false;
                    mergeWithPreviousWord = false;
                    i++;
                }

                prevLineCanContinueWord = isFixed && openQuote == '\0' && (endedInWordAtMargin || endedWordWithHyphen);
            }

            return CollectFromTokens(tokens, hasCopyDirective);
        }

        private static CobolSourceScan CollectFromTokens(List<CobolToken> tokens, bool hasCopyDirective)
        {
            var identifiers = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            var inExecBlock = false;
            var idx = 0;

            while (idx < tokens.Count)
            {
                var tok = tokens[idx];
                if (tok.IsLiteral || tok.Value is "." or "==")
                {
                    idx++;
                    continue;
                }

                // EXEC SQL INCLUDE <member> END-EXEC pulls a copybook without referencing <member> as a field.
                if (tok.IsKeyword("EXEC")
                    && idx + 3 < tokens.Count
                    && tokens[idx + 1].IsKeyword("SQL")
                    && tokens[idx + 2].IsKeyword("INCLUDE")
                    && tokens[idx + 3].Value is not ("." or "=="))
                {
                    hasCopyDirective = true;
                    idx += 4;
                    while (idx < tokens.Count && !tokens[idx].IsKeyword("END-EXEC") && tokens[idx].Value != ".")
                        idx++;
                    if (idx < tokens.Count && tokens[idx].IsKeyword("END-EXEC")) idx++;
                    if (idx < tokens.Count && tokens[idx].Value == ".") idx++;
                    continue;
                }

                // COPY operands name the copybook, library, and REPLACING patterns rather than program field uses.
                if (!inExecBlock
                    && tok.IsKeyword("COPY")
                    && idx + 1 < tokens.Count
                    && tokens[idx + 1].Value is not ("." or "=="))
                {
                    hasCopyDirective = true;
                    idx = ConsumeCopyStatement(tokens, idx + 1);
                    continue;
                }

                if (tok.IsKeyword("EXEC")) inExecBlock = true;
                else if (tok.IsKeyword("END-EXEC")) inExecBlock = false;

                var clean = tok.Value.Trim('-');
                if (clean.Length > 0 && clean.Any(char.IsLetter))
                    identifiers.Add(clean);

                idx++;
            }

            return new CobolSourceScan(hasCopyDirective, identifiers);
        }

        private static int ConsumeCopyStatement(List<CobolToken> tokens, int idx)
        {
            if (idx < tokens.Count
                && tokens[idx].IsKeyword("IDMS")
                && idx + 1 < tokens.Count
                && IsCopyMemberToken(tokens[idx + 1]))
            {
                idx++;
                if (idx < tokens.Count
                    && IdmsCopyQualifiers.Contains(tokens[idx].Value)
                    && idx + 1 < tokens.Count
                    && IsCopyMemberToken(tokens[idx + 1]))
                {
                    idx++;
                }
            }

            if (idx < tokens.Count && tokens[idx].Value != ".") idx++;

            if (idx + 1 < tokens.Count
                && (tokens[idx].IsKeyword("OF") || tokens[idx].IsKeyword("IN"))
                && tokens[idx + 1].Value is not ("." or "=="))
            {
                idx += 2;
            }

            if (idx < tokens.Count && tokens[idx].IsKeyword("SUPPRESS"))
            {
                idx++;
                if (idx < tokens.Count && tokens[idx].IsKeyword("PRINTING")) idx++;
            }

            if (idx < tokens.Count && tokens[idx].IsKeyword("REPLACING"))
            {
                idx++;
                while (idx < tokens.Count && tokens[idx].Value != ".")
                {
                    var probe = idx;
                    if (probe < tokens.Count
                        && (tokens[probe].IsKeyword("LEADING") || tokens[probe].IsKeyword("TRAILING")))
                    {
                        probe++;
                    }

                    var afterFirst = SkipReplacingOperand(tokens, probe);
                    if (afterFirst < 0 || afterFirst >= tokens.Count || !tokens[afterFirst].IsKeyword("BY"))
                        break;

                    var afterSecond = SkipReplacingOperand(tokens, afterFirst + 1);
                    if (afterSecond < 0)
                        break;

                    idx = afterSecond;
                }
            }

            if (idx < tokens.Count && tokens[idx].Value == ".") idx++;
            return idx;
        }

        private static bool IsCopyMemberToken(CobolToken token) =>
            token.Value is not ("." or "==") && (token.IsLiteral || !CopyClauseKeywords.Contains(token.Value));

        private static int SkipReplacingOperand(List<CobolToken> tokens, int pos)
        {
            if (pos >= tokens.Count || tokens[pos].Value == ".") return -1;
            if (tokens[pos].Value != "==") return pos + 1;

            var p = pos + 1;
            while (p < tokens.Count && tokens[p].Value != "==") p++;
            return p < tokens.Count ? p + 1 : -1;
        }

        private static bool TryParseSourceFormatDirective(string raw, out bool isFixed)
        {
            isFixed = false;
            var span = raw.AsSpan().TrimStart();
            if (!span.StartsWith(">>", StringComparison.Ordinal)) return false;

            span = span[2..].TrimStart();
            if (!ConsumeLeadingWord(ref span, "SOURCE")) return false;
            ConsumeLeadingWord(ref span, "FORMAT");
            ConsumeLeadingWord(ref span, "IS");

            if (ConsumeLeadingWord(ref span, "FIXED"))
            {
                isFixed = true;
                return true;
            }

            if (ConsumeLeadingWord(ref span, "FREE"))
            {
                isFixed = false;
                return true;
            }

            return false;
        }

        private static bool ConsumeLeadingWord(ref ReadOnlySpan<char> span, string word)
        {
            if (!span.StartsWith(word, StringComparison.OrdinalIgnoreCase)) return false;
            if (span.Length > word.Length && IsCobolWordChar(span[word.Length])) return false;
            span = span[word.Length..].TrimStart();
            return true;
        }

        private static bool IsLeadingIncludeDirective(string raw)
        {
            var span = raw.AsSpan().TrimStart();
            foreach (var prefix in new[] { "++INCLUDE", "-COPY", "-INC" })
            {
                if (!span.StartsWith(prefix, StringComparison.OrdinalIgnoreCase)) continue;
                if (span.Length <= prefix.Length || !char.IsWhiteSpace(span[prefix.Length])) continue;
                var rest = span[prefix.Length..].Trim();
                return !rest.IsEmpty;
            }

            return false;
        }

        private static bool DetectInitialFixedFormat(string[] lines)
        {
            var sawNonFixedLine = false;
            foreach (var raw in lines)
            {
                if (TryParseSourceFormatDirective(raw, out var directiveFixed))
                    return directiveFixed;

                var trimmed = raw.AsSpan().TrimStart();
                if (trimmed.IsEmpty) continue;
                if (raw[0] is '*' or '/' || trimmed.StartsWith("*>", StringComparison.Ordinal)) continue;
                if (trimmed.StartsWith(">>", StringComparison.Ordinal)) continue;
                if (IsLeadingIncludeDirective(raw)) continue;
                if (StartsWithProcessCard(trimmed)) continue;
                if (raw.Length > 6 && IsSequenceArea(raw.AsSpan(0, 6)) && raw[6] is '*' or '/' or 'D' or 'd') continue;

                if (TryFindDivisionHeaderColumn(raw, out var col))
                    return col >= 7;

                if (raw.Length <= 6
                    || !IsSequenceArea(raw.AsSpan(0, 6))
                    || raw[6] is not (' ' or '-' or '*' or '/' or 'D' or 'd'))
                {
                    sawNonFixedLine = true;
                }
            }

            return !sawNonFixedLine;
        }

        private static bool StartsWithProcessCard(ReadOnlySpan<char> trimmed) =>
            (trimmed.StartsWith("CBL", StringComparison.OrdinalIgnoreCase)
                && (trimmed.Length == 3 || char.IsWhiteSpace(trimmed[3])))
            || (trimmed.StartsWith("PROCESS", StringComparison.OrdinalIgnoreCase)
                && (trimmed.Length == 7 || char.IsWhiteSpace(trimmed[7])));

        private static bool TryFindDivisionHeaderColumn(string raw, out int column)
        {
            column = 0;
            var limit = Math.Min(raw.Length, 72);
            var idx = 0;
            while (idx < limit && (raw[idx] == ' ' || (idx < 6 && char.IsAsciiDigit(raw[idx])))) idx++;
            if (idx >= limit) return false;

            var rest = raw.AsSpan(idx, limit - idx);
            foreach (var div in new[] { "IDENTIFICATION", "ID", "ENVIRONMENT", "DATA", "PROCEDURE" })
            {
                if (!ConsumeLeadingWord(ref rest, div)) continue;
                if (!ConsumeLeadingWord(ref rest, "DIVISION")) break;
                column = idx;
                return true;
            }

            return false;
        }

        private static bool HasDebuggingMode(string[] lines)
        {
            foreach (var raw in lines)
            {
                if (raw.Length == 0 || raw[0] is '*' or '/') continue;
                if (raw.Length > 6 && IsSequenceArea(raw.AsSpan(0, 6)) && raw[6] is '*' or '/') continue;
                var idx = raw.IndexOf("DEBUGGING", StringComparison.OrdinalIgnoreCase);
                if (idx < 0) continue;
                var span = raw.AsSpan();
                var withIdx = span[..idx].LastIndexOf("WITH", StringComparison.OrdinalIgnoreCase);
                var modeIdx = span[(idx + 9)..].IndexOf("MODE", StringComparison.OrdinalIgnoreCase);
                if (withIdx >= 0 && modeIdx >= 0) return true;
            }

            return false;
        }

        private static void UpdateDivisionState(string line, ref bool inIdentification, ref bool inCommentEntry)
        {
            var span = line.AsSpan().TrimStart();
            foreach (var div in new[] { "IDENTIFICATION", "ID", "ENVIRONMENT", "DATA", "PROCEDURE" })
            {
                var probe = span;
                if (!ConsumeLeadingWord(ref probe, div) || !ConsumeLeadingWord(ref probe, "DIVISION")) continue;
                inIdentification = div is "IDENTIFICATION" or "ID";
                inCommentEntry = false;
                return;
            }
        }

        private static bool ShouldSkipIdentificationLine(string line, ref bool inCommentEntry)
        {
            var span = line.AsSpan().TrimStart();
            if (span.IsEmpty) return inCommentEntry;

            var wordLen = 0;
            while (wordLen < span.Length && IsCobolWordChar(span[wordLen])) wordLen++;
            if (wordLen > 0)
            {
                var firstWord = span[..wordLen].ToString();
                if (IdentificationHeaders.Contains(firstWord))
                {
                    inCommentEntry = false;
                    return false;
                }

                if (CommentEntryParagraphs.Contains(firstWord))
                {
                    inCommentEntry = true;
                    return true;
                }
            }

            return inCommentEntry;
        }

        private static bool IsSequenceArea(ReadOnlySpan<char> span)
        {
            foreach (var c in span)
                if (c != ' ' && !char.IsAsciiDigit(c))
                    return false;
            return true;
        }

        private static bool IsCobolWordStart(char c) =>
            char.IsLetterOrDigit(c) || c is '_' or '#' or '@' or '$';

        private static bool IsCobolWordChar(char c) =>
            IsCobolWordStart(c) || c == '-';

        private static bool IsLiteralPrefix(string word) =>
            word.Equals("X", StringComparison.OrdinalIgnoreCase)
            || word.Equals("Z", StringComparison.OrdinalIgnoreCase)
            || word.Equals("N", StringComparison.OrdinalIgnoreCase)
            || word.Equals("NX", StringComparison.OrdinalIgnoreCase)
            || word.Equals("G", StringComparison.OrdinalIgnoreCase)
            || word.Equals("GX", StringComparison.OrdinalIgnoreCase)
            || word.Equals("B", StringComparison.OrdinalIgnoreCase)
            || word.Equals("BX", StringComparison.OrdinalIgnoreCase)
            || word.Equals("H", StringComparison.OrdinalIgnoreCase);

        private static string ExpandTabs(string line)
        {
            var sb = new StringBuilder(line.Length + 8);
            foreach (var c in line)
            {
                if (c == '\t')
                {
                    var spaces = 8 - (sb.Length % 8);
                    sb.Append(' ', spaces);
                }
                else
                {
                    sb.Append(c);
                }
            }

            return sb.ToString();
        }

        private readonly record struct CobolToken(string Value, bool IsLiteral)
        {
            internal bool IsKeyword(string keyword) =>
                !IsLiteral && Value.Equals(keyword, StringComparison.OrdinalIgnoreCase);
        }
    }
}
