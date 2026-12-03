using System.Text;
using System.Text.Json;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Tests.Helpers;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents.Infrastructure.Facts;

// Synthetic programs only; no estate source or AI calls.
public sealed class AssistedConversionPlanTests : IDisposable
{
    private readonly string _root = Path.GetFullPath(Path.Combine(".test-artifacts", $"assisted-plan-{Guid.NewGuid():N}"));
    private string SourceRoot => Path.Combine(_root, "source");
    private string FactsRoot => Path.Combine(_root, "output", "rekt");

    private const string Program = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. P.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-PGM PIC X(8).
               01 WS-ID PIC 9(9) COMP.
               01 WS-NAME PIC X(20).
               PROCEDURE DIVISION.
                   EXEC CICS START TRANSID('TX01') END-EXEC.
                   EXEC CICS RECEIVE INTO(WS-NAME) LENGTH(WS-ID) END-EXEC.
                   EXEC CICS LINK PROGRAM('CHILD') END-EXEC.
                   EXEC CICS LINK PROGRAM(WS-PGM) END-EXEC.
                   EXEC SQL SELECT NAME INTO :WS-NAME FROM CUSTOMER
                       WHERE ID = :WS-ID END-EXEC.
                   CALL WS-PGM.
                   CALL 'MQPUT'.
                   GOBACK.
        """;

    [Theory]
    [InlineData("COPY CUSTREC has no hash-bound resolved definition.", BlockCategories.MissingCopybook)]
    [InlineData("unresolved dependency: native:unresolved-copybook:CUSTREC", BlockCategories.MissingCopybook)]
    [InlineData("SEND map lacks a source-backed, matching BMS layout.", BlockCategories.MissingCopybook)]
    [InlineData("unresolved dependency: parser-diagnostic:syntax-error: invalid program id at P.cbl line 2", BlockCategories.UnreadableCode)]
    [InlineData("unresolved dependency: native:starforge-unsupported:sql:parse", BlockCategories.UnreadableCode)]
    [InlineData("unresolved dependency: native:starforge-unsupported:cics:FROBNICATE", BlockCategories.InvalidCics)]
    [InlineData("unresolved dependency: native:starforge-unsupported:cics:SEND:option:BOGUS", BlockCategories.InvalidCics)]
    [InlineData("unresolved dependency: native:starforge-unsupported:other:SITELOG", BlockCategories.UnreadableCode)]
    [InlineData("unresolved dependency: parser-diagnostic:preprocessor error:unsupported-library-directive at P.cbl line 1", BlockCategories.PreprocessorDirective)]
    [InlineData("unresolved dependency: parser-diagnostic:preprocessor error:unknown-library-directive at P.cbl line 4", BlockCategories.PreprocessorDirective)]
    [InlineData("missing dependency-evidence.json at output/rekt/P.cbl.report", BlockCategories.StaleEvidence)]
    [InlineData("original source missing or SHA256 mismatch: P.cbl", BlockCategories.StaleEvidence)]
    [InlineData("export claims a dependency kind nobody knows", BlockCategories.InconsistentEvidence)]
    public void HardBlocksSayWhatWhereWhyAndHowToFix(string issue, string category)
    {
        var finding = AssistedGapClassifier.Classify(Context(), "P.cbl: " + issue);
        finding.Accepted.Should().BeFalse();
        var block = finding.Block!;
        block.Category.Should().Be(category);
        block.What.Should().NotBeNullOrWhiteSpace();
        block.Where.Should().StartWith("P.cbl");
        block.Why.Should().NotBeNullOrWhiteSpace();
        block.Action.Should().NotBeNullOrWhiteSpace();
        block.Raw.Should().Be("P.cbl: " + issue);
        if (category == BlockCategories.UnreadableCode && issue.Contains("line 2")) block.Where.Should().Be("P.cbl:2");
    }

    [Fact]
    public void MissingProgramIdPeriodIsReportedAtItsOwnLineWithTheFix()
    {
        var context = Context(Program.Replace("PROGRAM-ID. P.", "PROGRAM-ID. P"));
        var blocks = new[] { "invalid-program-id at P.cbl line 3", "unexpected-identification-text at P.cbl line 4" }
            .Select(d => AssistedGapClassifier.Classify(context, $"P.cbl: unresolved dependency: parser-diagnostic:syntax error:{d}").Block!)
            .ToList();
        blocks.Should().AllSatisfy(b => b.Should().BeEquivalentTo(new
        {
            Category = BlockCategories.UnreadableCode,
            What = "PROGRAM-ID. P has no closing period",
            Where = "P.cbl:2",
            Action = "Add the missing period at line 2 (PROGRAM-ID. P.), then run ./doctor.sh rekt-parse.",
        }));
        AssistedGapClassifier.Classify(Context(), "P.cbl: unresolved dependency: parser-diagnostic:syntax error:invalid-program-id at P.cbl line 3")
            .Block!.What.Should().Be("Syntax error: invalid program id");
    }

    [Theory]
    [InlineData("unresolved dependency: native:starforge-unsupported:cics:START", AssumptionKinds.PlatformOperation, "cics:START", "P.cbl:9")]
    [InlineData("unresolved dependency: native:starforge-unsupported:cics:START:transaction:TX01", AssumptionKinds.PlatformOperation, "cics:START:TX01", "P.cbl:9")]
    [InlineData("RECEIVE has unsupported or inconsistent terminal binding evidence.", AssumptionKinds.PlatformOperation, "cics:RECEIVE", "P.cbl:10")]
    [InlineData("unresolved dependency: dynamic-call-target-unresolved:WS-PGM", AssumptionKinds.DynamicCall, "dynamic:WS-PGM", "P.cbl:15")]
    [InlineData("unresolved dependency: source-not-found:MQPUT", AssumptionKinds.PlatformOperation, "mq:MQPUT", "P.cbl:16")]
    [InlineData("unresolved dependency: source-not-found:CHILD", AssumptionKinds.CalleeNotConverted, "callee:CHILD", "P.cbl:11")]
    [InlineData("unresolved dependency: native:starforge-unsupported:sql:SELECT:relation:CUSTOMER", AssumptionKinds.InferredDb2, "db2:CUSTOMER", "P.cbl:13")]
    [InlineData("unresolved dependency: native:starforge-unsupported:sql:SELECT:operation", AssumptionKinds.UncheckedSql, "sql:SELECT", "P.cbl:13")]
    public void ValidButUnmappedOperationsBecomeExplicitAssumptions(string issue, string kind, string key, string where)
    {
        var finding = AssistedGapClassifier.Classify(Context(), "P.cbl: " + issue);
        finding.Accepted.Should().BeTrue();
        var assumption = finding.Assumptions.Should().ContainSingle().Subject;
        assumption.Kind.Should().Be(kind);
        assumption.Key.Should().Be(key);
        assumption.Where.Should().Be(where);
        assumption.What.Should().NotBeNullOrWhiteSpace();
        if (kind is AssumptionKinds.PlatformOperation or AssumptionKinds.DynamicCall)
        {
            assumption.Boundary.Should().Be("IPPlatformBoundary");
            assumption.BoundaryMethod.Should().NotBeNullOrWhiteSpace();
        }
        if (kind == AssumptionKinds.CalleeNotConverted) assumption.Boundary.Should().Be("IChildService");
        if (kind == AssumptionKinds.InferredDb2)
            assumption.InferredColumns.Should().Contain(["ID ← :WS-ID (PIC 9(9) COMP)", "NAME ← :WS-NAME (PIC X(20))"]);
    }

    [Fact]
    public void ConsequencesAndGapsOutsideTheProgramAddNothingOfTheirOwn()
    {
        var context = Context();
        AssistedGapClassifier.Classify(context, "P.cbl: COPY coverage is partial").Should().BeSameAs(AssistedFinding.Follows);
        AssistedGapClassifier.Classify(context, "P.cbl: SEND has unsupported or inconsistent terminal binding evidence.")
            .Should().BeSameAs(AssistedFinding.Follows, "the program has no SEND, so the gap belongs to a callee");

        var shape = "P.cbl: EXEC_CICS source evidence cannot be represented by this dependency export shape";
        AssistedGapClassifier.Classify(context, shape).Block!.Category.Should().Be(BlockCategories.InconsistentEvidence);
        context.NotExportedKinds.Add("EXEC_CICS");
        AssistedGapClassifier.Classify(context, shape).Should().BeSameAs(AssistedFinding.Follows);
    }

    [Fact]
    public void UnboundCicsStatementsSkipNamedLinksAndShareValueLookups()
    {
        var context = Context();
        context.UnboundStatements.AddRange([
            ("EXEC_CICS", "LINK", "LINK PROGRAM('CHILD')", 11),
            ("EXEC_CICS", "LINK", "LINK PROGRAM(WS-PGM)", 12),
            ("EXEC_CICS", "DFHRESP", "DFHRESP( NORMAL )", 17),
        ]);
        var finding = AssistedGapClassifier.Classify(context, "P.cbl: unresolved dependency: native-absence-proof-missing:EXEC_CICS");
        finding.Assumptions.Select(a => a.Key).Should().BeEquivalentTo(["dynamic:WS-PGM", "cics-value:DFHRESP(NORMAL)"]);
        finding.Assumptions.Single(a => a.Key == "dynamic:WS-PGM").Where.Should().Be("P.cbl:12");

        context.UnboundStatements.RemoveRange(1, 2);
        AssistedGapClassifier.Classify(context, "P.cbl: unresolved dependency: native-absence-proof-missing:EXEC_CICS")
            .Should().BeSameAs(AssistedFinding.Follows, "a LINK to a named program is judged on that program");
    }

    [Fact]
    public void TooManyAssumptionsOrTooMuchUnknownLogicSkipsTheProgramWithReasons()
    {
        var limits = new AssistedThresholds(2, 0.5);
        var few = Plan("A.cbl", 10, Assume(AssumptionKinds.PlatformOperation, "cics:START", 1, 2));
        AssistedConversionPlanner.Judge(few, limits).Label.Should().Be(AssistedLabels.Assumptions);

        var many = Plan("A.cbl", 100, Assume(AssumptionKinds.PlatformOperation, "a", 1), Assume(AssumptionKinds.DynamicCall, "b", 2),
            Assume(AssumptionKinds.UncheckedSql, "c", 3));
        var judged = AssistedConversionPlanner.Judge(many, limits);
        judged.Label.Should().Be(AssistedLabels.Skipped);
        judged.SkipReasons.Should().ContainSingle().Which.Should().Be("3 assumptions; the limit is 2.");

        var wide = Plan("A.cbl", 10, Assume(AssumptionKinds.PlatformOperation, "a", 1, 2, 3, 4, 5, 6));
        judged = AssistedConversionPlanner.Judge(wide, limits);
        judged.Label.Should().Be(AssistedLabels.Skipped);
        judged.SkipReasons.Should().ContainSingle().Which.Should().StartWith("60% of its procedure lines");

        // Inferred Db2 columns and a converted callee's own assumptions are not unknown behaviour here.
        var known = Plan("A.cbl", 10, Assume(AssumptionKinds.InferredDb2, "db2:T", 1, 2, 3, 4, 5, 6, 7, 8),
            Assume(AssumptionKinds.CalleeWithAssumptions, "callee:B", 9), Assume(AssumptionKinds.CalleeWithAssumptions, "callee:C", 9),
            Assume(AssumptionKinds.CalleeWithAssumptions, "callee:D", 9));
        judged = AssistedConversionPlanner.Judge(known, limits);
        judged.Label.Should().Be(AssistedLabels.Assumptions);
        judged.AssumptionCount.Should().Be(1);
    }

    [Fact]
    public void BlockedOrSkippedCalleeLeavesItsCallerConvertingThroughTheCallTargetInterface()
    {
        var blocked = new AssistedProgramPlan("LOG.cbl", AssistedLabels.Blocked)
        {
            Blocks = [new(BlockCategories.InvalidCics, "EXEC CICS FROB", "LOG.cbl", "why", "fix", "raw")],
        };
        var caller = Plan("MAIN.cbl", 10) with { Label = AssistedLabels.Verified, Callees = ["LOG", "HELPER"] };
        var helper = Plan("HELPER.cbl", 10, Assume(AssumptionKinds.PlatformOperation, "cics:START", 1));
        var plans = AssistedConversionPlanner.PropagateCallees([caller, blocked, helper], AssistedThresholds.Default);

        var main = plans.Single(p => p.Program == "MAIN.cbl");
        main.Label.Should().Be(AssistedLabels.Assumptions);
        main.Blocks.Should().BeEmpty();
        var callee = main.Assumptions.Should().ContainSingle().Subject;
        callee.Kind.Should().Be(AssumptionKinds.CalleeNotConverted);
        callee.Boundary.Should().Be("ILogService");
        callee.What.Should().Be("LOG is not converted in this run (blocked).");
        plans.Single(p => p.Program == "LOG.cbl").Label.Should().Be(AssistedLabels.Blocked);
    }

    [Fact]
    public void IndirectCalleeGapsAreJudgedThroughTheDirectCallee()
    {
        // TOP calls MID, MID calls LEAF; TOP's evidence also lists LEAF's gap transitively.
        var leaf = Plan("LEAF.cbl", 10, Assume(AssumptionKinds.PlatformOperation, "cics:DELETE:F", 1));
        var mid = Plan("MID.cbl", 10, Assume(AssumptionKinds.CalleeNotConverted, "callee:LEAF", 2)) with { Callees = ["LEAF"] };
        var top = Plan("TOP.cbl", 10, Assume(AssumptionKinds.CalleeNotConverted, "callee:LEAF"),
            Assume(AssumptionKinds.CalleeNotConverted, "callee:MID", 3)) with { Callees = ["MID"] };
        var plans = AssistedConversionPlanner.PropagateCallees([top, mid, leaf], AssistedThresholds.Default);

        var main = plans.Single(p => p.Program == "TOP.cbl");
        main.Assumptions.Should().ContainSingle().Which.Should().Match<ConversionAssumption>(a =>
            a.Key == "callee:MID" && a.Kind == AssumptionKinds.CalleeWithAssumptions && a.What == "MID converts in this run with its own assumptions.");
        plans.Single(p => p.Program == "MID.cbl").Assumptions.Single().What.Should().Be("LEAF converts in this run with its own assumptions.");
    }

    [Fact]
    public void AssessmentBlocksOnlyTheProgramWithTheMissingCopybook()
    {
        var caller = Source("MAIN.cbl", "           CALL 'LOG'.");
        var callee = Source("LOG.cbl");
        var main = DependencyEvidenceFixture.Write(_root, SourceRoot, "MAIN.cbl", new DependencyDefinition
        {
            Kind = "CALL", Name = "LOG.cbl", Path = callee.FilePath, Sha256 = DependencyEvidenceFixture.Hash(callee.FilePath)
        });
        DependencyEvidenceFixture.BindExport(_root, main, JsonSerializer.Serialize(new
        {
            callTarget = new { name = "MAIN.cbl" },
            dependencies = new[] { new { name = "LOG.cbl", dependencyKind = "CALL", callTarget = new { name = "LOG" } } },
        }));
        var evidence = DependencyEvidenceFixture.Write(_root, SourceRoot, "LOG.cbl");
        evidence.Coverage["COPY"] = "unsupported";
        evidence.UnresolvedDiagnostics.Add("native:unresolved-copybook:LOGREC");
        DependencyEvidenceFixture.Save(_root, evidence);

        var output = Path.Combine(_root, "assisted");
        var selected = ConversionEligibility.Select([caller, callee], SourceRoot, FactsRoot, output, new(), null);
        AssistedConversionScope.Clear();
        selected.Should().ContainSingle().Which.Should().BeSameAs(caller);
        var plan = AssistedConversionPlan.Load(output)!;
        var mainPlan = plan.Programs.Single(p => p.Program == "MAIN.cbl");
        mainPlan.Label.Should().Be(AssistedLabels.Assumptions);
        mainPlan.Assumptions.Should().ContainSingle().Which.Key.Should().Be("callee:LOG");
        plan.Programs.Select(p => p.Program).Should().Equal("LOG.cbl", "MAIN.cbl");
        var block = plan.Programs.Single(p => p.Program == "LOG.cbl").Blocks.Should().ContainSingle().Subject;
        block.Category.Should().Be(BlockCategories.MissingCopybook);
        block.What.Should().Be("Copybook LOGREC");
        File.ReadAllText(Path.Combine(output, AssistedConversionPlan.ReadableFileName)).Should().Contain("## Blocked (1)");

        var none = () => ConversionEligibility.Select([callee], SourceRoot, FactsRoot, Path.Combine(_root, "none"), new(), null);
        none.Should().Throw<InvalidDataException>().WithMessage("No program can be converted*");
    }

    [Fact]
    public void SourceTheParserRepairedIsAnAssumptionNotVerified()
    {
        var file = Source("MAIN.cbl");
        DependencyEvidenceFixture.Write(_root, SourceRoot, "MAIN.cbl");
        var warnings = Path.Combine(Path.GetDirectoryName(DependencyEvidenceGate.GetEvidencePath(FactsRoot, "MAIN.cbl"))!, "parse-warnings.json");
        File.WriteAllText(warnings, """[{"code":"program-id-period-assumed","severity":"WARNING","message":"Period assumed after PROGRAM-ID MAIN at MAIN.cbl line 2"}]""");
        var program = AssistedConversionPlanner.Assess(new(FactsRoot), FactsRoot, [file], SourceRoot).Programs.Single();
        program.Label.Should().Be(AssistedLabels.Assumptions);
        var repair = program.Assumptions.Should().ContainSingle().Subject;
        repair.Kind.Should().Be(AssumptionKinds.ParserRepair);
        repair.What.Should().Be("Period assumed after PROGRAM-ID MAIN at MAIN.cbl line 2.");
        repair.Where.Should().Be("MAIN.cbl:2");

        File.WriteAllText(warnings, "{");
        AssistedConversionPlanner.Assess(new(FactsRoot), FactsRoot, [file], SourceRoot).Programs.Single()
            .Blocks.Should().ContainSingle().Which.Category.Should().Be(BlockCategories.InconsistentEvidence);
    }

    [Fact]
    public void CalleesConvertBeforeCallersAndCyclesBreakAlphabetically()
    {
        var plans = new List<AssistedProgramPlan>
        {
            Plan("A.cbl", 1) with { Callees = ["B"] },
            Plan("B.cbl", 1) with { Callees = ["C"] },
            Plan("C.cbl", 1),
            Plan("D.cbl", 1),
            Plan("F.cbl", 1) with { Callees = ["E"] },
            Plan("E.cbl", 1) with { Callees = ["F"] },
        };
        AssistedConversionPlanner.Ordered(plans).Select(p => p.Program)
            .Should().Equal("C.cbl", "D.cbl", "B.cbl", "A.cbl", "E.cbl", "F.cbl");
    }

    [Fact]
    public void RecordSaysWhichProgramsNeedReConversionAndWhy()
    {
        var hashes = new EvidenceHashes("src", "export", "defs");
        var before = Plan("A.cbl", 10, Assume(AssumptionKinds.PlatformOperation, "cics:START", 1)) with { Hashes = hashes };
        var plan = new AssistedConversionPlan([before, Plan("B.cbl", 10) with { Label = AssistedLabels.Blocked }], AssistedThresholds.Default);
        var output = Path.Combine(_root, "record");
        AssistedConversionRecord.Update(output, plan);
        var record = AssistedConversionRecord.Load(output)!;
        record.Programs.Keys.Should().Equal("A.cbl");

        record.Reason(before).Should().BeNull();
        record.Reason(before with { Hashes = hashes with { Source = "new" } }).Should().Be("Source changed.");
        record.Reason(before with { Hashes = hashes with { Definitions = "new" } }).Should().StartWith("Evidence changed");
        record.Reason(before with { Assumptions = [Assume(AssumptionKinds.PlatformOperation, "cics:START", 1), Assume(AssumptionKinds.DynamicCall, "dynamic:X", 2)] })
            .Should().Be("Assumptions changed; new: dynamic:X.");
        record.Reason(before with { Label = AssistedLabels.Verified, Assumptions = [] })
            .Should().Be("Label changed from Converted with assumptions to Verified.");
        record.Reason(before with { Label = AssistedLabels.Skipped }).Should().StartWith("Now skipped: low confidence");
        record.Reason(Plan("C.cbl", 10)).Should().Be("Not converted before.");
        record.Reason(Plan("B.cbl", 10) with { Label = AssistedLabels.Blocked }).Should().BeNull();
    }

    [Fact]
    public async Task UnchangedProgramsAreSkippedAndTheirOutputCarriedIntoTheNextRun()
    {
        var a = Source("A.cbl");
        var b = Source("B.cbl");
        DependencyEvidenceFixture.Write(_root, SourceRoot, "A.cbl");
        DependencyEvidenceFixture.Write(_root, SourceRoot, "B.cbl");
        var java = Path.Combine(_root, "out", "java");
        string Run(string stamp) => Path.Combine(java, stamp);
        List<CobolFile> Select(string run, ConversionSettings? settings = null, string target = "Java/Quarkus")
        {
            try { return ConversionEligibility.Select([a, b], SourceRoot, FactsRoot, run, settings ?? new() { ReconvertAll = false }, null, target); }
            finally { AssistedConversionScope.Clear(); }
        }
        void Convert(string run, params string[] programs)
        {
            var map = programs.Select(program => new GeneratedFileEntry(program, $"com/x/{Path.GetFileNameWithoutExtension(program)}.java", "program"))
                .Append(new GeneratedFileEntry("REC.cpy", "com/shared/Rec.java", "copybook")).ToList();
            foreach (var entry in map)
            {
                Directory.CreateDirectory(Path.GetDirectoryName(Path.Combine(run, entry.Generated))!);
                File.WriteAllText(Path.Combine(run, entry.Generated), $"// {Path.GetFileName(run)}");
            }
            GeneratedSourceMap.Merge(run, map);
            AssistedRunOutcome.Record(AssistedConversionPlan.Load(run)!, run);
        }

        Select(Run("20261130-100000")).Should().HaveCount(2);
        Convert(Run("20261130-100000"), "A.cbl", "B.cbl");

        // Nothing changed: nothing converts, nothing is copied, and the plan says where the output is.
        Select(Run("20261130-110000")).Should().BeEmpty();
        var unchanged = AssistedConversionPlan.Load(Run("20261130-110000"))!;
        unchanged.NothingToConvert.Should().BeTrue();
        unchanged.Unchanged.Should().Equal("A.cbl", "B.cbl");
        unchanged.CarriedFiles.Should().BeEmpty();
        Directory.Exists(Path.Combine(Run("20261130-110000"), "com")).Should().BeFalse();
        AssistedRunOutcome.Message(unchanged).Should().Contain("Nothing changed: 2 unchanged, skipped; nothing sent to the AI.");

        // Another target or estate, or the force flag, converts everything again.
        Select(Run("20261130-111000"), target: "Java/Spring").Should().HaveCount(2);
        Select(Run("20261130-112000"), new() { ReconvertAll = true }).Should().HaveCount(2);
        AssistedConversionPlan.Load(Run("20261130-112000"))!.ReconvertAll.Should().BeTrue();

        // B's source changes: only B converts; A's output and the copybook class are carried.
        File.AppendAllText(b.FilePath, "      * changed\n");
        b = new() { FileName = b.FileName, FilePath = b.FilePath, Content = File.ReadAllText(b.FilePath) };
        DependencyEvidenceFixture.Write(_root, SourceRoot, "B.cbl");
        var third = Run("20261130-120000");
        Select(third).Should().ContainSingle().Which.FileName.Should().Be("B.cbl");
        var plan = AssistedConversionPlan.Load(third)!;
        plan.Unchanged.Should().Equal("A.cbl");
        plan.Programs.Single(p => p.Program == "B.cbl").Reconversion.Should().Be("Source changed.");
        File.ReadAllText(Path.Combine(third, "com/x/A.java")).Should().Be("// 20261130-100000");
        File.Exists(Path.Combine(third, "com/shared/Rec.java")).Should().BeTrue();
        File.Exists(Path.Combine(third, "com/x/B.java")).Should().BeFalse();
        // This run may rewrite the copied copybook class from the same copybook, but not from another source.
        await GeneratedOutputOwnership.WriteAsync(third, Path.Combine(third, "com/shared/Rec.java"),
            new CodeFile { OriginalSourcePath = Path.Combine(SourceRoot, "REC.cpy") }, () => Task.CompletedTask);
        var other = () => GeneratedOutputOwnership.WriteAsync(third, Path.Combine(third, "com/shared/Rec.java"),
            new CodeFile { OriginalSourcePath = Path.Combine(SourceRoot, "B.cbl") }, () => Task.CompletedTask);
        await other.Should().ThrowAsync<InvalidOperationException>();
        File.ReadAllText(Path.Combine(third, AssistedConversionPlan.ReadableFileName))
            .Should().Contain("## Unchanged, skipped (1)").And.Contain("| A.cbl | Verified | 20261130-100000 | 20261130-100000 |");
        AssistedConversionReport.TerminalSummary(plan).Should().Contain(line => line.Contains("1 unchanged, skipped (output carried from 20261130-100000)"));

        Convert(third, "B.cbl");
        var record = AssistedConversionRecord.Load(third)!;
        record.Target.Should().Be("Java/Quarkus");
        record.Programs["A.cbl"].ConvertedIn.Should().Be("20261130-100000");
        record.Programs["B.cbl"].ConvertedIn.Should().Be("20261130-120000");
        GeneratedSourceMap.Read(third).Select(e => e.Generated).Should().BeEquivalentTo("com/x/A.java", "com/x/B.java", "com/shared/Rec.java");

        // The newest run is now the history for both programs.
        Select(Run("20261130-130000")).Should().BeEmpty();
        AssistedConversionRecord.History(Run("20261130-130000"), SourceRoot, "Java/Quarkus")!.Programs.Values
            .Should().OnlyContain(entry => entry.Folder == third);
        AssistedConversionRecord.History(Run("20261130-130000"), Path.Combine(_root, "other"), "Java/Quarkus").Should().BeNull();
    }

    [Fact]
    public void ProgramWhoseEarlierOutputIsGoneConvertsAgain()
    {
        var hashes = new EvidenceHashes("src", "export", "defs");
        var program = Plan("A.cbl", 10) with { Hashes = hashes };
        var old = Path.Combine(_root, "java", "20261130-100000");
        AssistedConversionRecord.Update(old, new AssistedConversionPlan([program], AssistedThresholds.Default));
        GeneratedSourceMap.Merge(old, [new("A.cbl", "../escape/A.java", "program")]);
        var run = Path.Combine(_root, "java", "20261130-110000");
        var history = AssistedConversionRecord.History(run, null, null);

        var plan = AssistedIncremental.SkipUnchanged(new AssistedConversionPlan([program], AssistedThresholds.Default), history, run, false);
        plan.Carried.Should().BeEmpty();
        plan.ToConvert.Should().ContainSingle();
        plan.NeedsReconversion.Should().Equal("A.cbl");
        plan.Programs.Single().Reconversion.Should().Be("Earlier output not found in 20261130-100000; converting again.");
    }

    [Fact]
    public void ReportAndTerminalSummaryShowEveryLabelWithReasonsAndFixes()
    {
        var plan = new AssistedConversionPlan([
            Plan("V.cbl", 10) with { Label = AssistedLabels.Verified },
            Plan("A.cbl", 10, Assume(AssumptionKinds.PlatformOperation, "cics:START", 1)),
            new AssistedProgramPlan("B.cbl", AssistedLabels.Blocked)
            {
                Blocks = [new(BlockCategories.MissingCopybook, "Copybook LOGREC", "B.cbl:4",
                    "Copybook LOGREC is not in the source folder.", "Add LOGREC, then run ./doctor.sh rekt-parse.", "raw")],
            },
            Plan("S.cbl", 10) with { Label = AssistedLabels.Skipped, SkipReasons = ["14 assumptions; the limit is 12."] },
        ], AssistedThresholds.Default);

        var markdown = AssistedConversionReport.Markdown(plan);
        markdown.Should().Contain("## Verified (1)").And.Contain("## Converted with assumptions (1)")
            .And.Contain("## Blocked (1)").And.Contain("## Skipped: low confidence (1)")
            .And.Contain("`// ASSUMPTION:`").And.Contain("| Missing copybook | Copybook LOGREC | B.cbl:4 |")
            .And.Contain("Add LOGREC, then run ./doctor.sh rekt-parse.").And.Contain("14 assumptions; the limit is 12.")
            .And.Contain("more than 12 assumptions, or more than 50%");

        var summary = AssistedConversionReport.TerminalSummary(plan);
        summary[0].Should().Be("Assisted conversion: 1 verified, 1 converted with assumptions, 1 blocked, 1 skipped (low confidence).");
        summary.Should().Contain(line => line.Contains("Blocked (1 program(s)) — Missing copybook: Copybook LOGREC (B.cbl:4).") && line.Contains("Fix: Add LOGREC"));
    }

    [Fact]
    public async Task PromptAndScaffoldNameTheBoundaryMethodsAndTheAssumptionTag()
    {
        var start = Assume(AssumptionKinds.PlatformOperation, "cics:START", 9) with
        {
            Boundary = "IAPlatformBoundary", BoundaryMethod = "cicsStart", Operation = "EXEC CICS START TRANSID('TX01')", Where = "A.cbl:9",
        };
        var plan = new AssistedConversionPlan([
            Plan("A.cbl", 10, start, Assume(AssumptionKinds.CalleeNotConverted, "callee:LOG", 11) with
            {
                What = "LOG is not converted in this run (blocked).", Boundary = "ILogService",
            }),
            Plan("V.cbl", 10) with { Label = AssistedLabels.Verified },
        ], AssistedThresholds.Default);
        AssistedConversionScope.Set(plan);
        try
        {
            var prompt = AssistedConversionScope.PromptBlock("A.cbl", "Java");
            prompt.Should().Contain("call IAPlatformBoundary").And.Contain("int cicsStart(Object... operands)")
                .And.Contain("for: EXEC CICS START TRANSID('TX01') at A.cbl:9")
                .And.Contain("LOG is not converted in this run (blocked). Call it through ILogService.")
                .And.Contain("// ASSUMPTION:").And.Contain("Never invent the behaviour");
            AssistedConversionScope.PromptBlock("A.cbl", "C#").Should().Contain("int CicsStart(params object[] operands)");
            AssistedConversionScope.PromptBlock("V.cbl", "Java").Should().BeEmpty();

            var boundary = AssistedConversionScope.Boundaries().Should().ContainSingle().Subject;
            boundary.RenderJava("com.example.shared").Should().Contain("public interface IAPlatformBoundary {")
                .And.Contain("// ASSUMPTION: behaviour unknown: EXEC CICS START TRANSID('TX01') (A.cbl:9)")
                .And.Contain("int cicsStart(Object... operands);");
            var csharp = new StringBuilder();
            boundary.RenderCSharp(csharp);
            csharp.ToString().Should().Contain("public interface IAPlatformBoundary")
                .And.Contain("// ASSUMPTION: behaviour unknown:").And.Contain("int CicsStart(params object[] operands);");
            AssistedConversionScope.Accepts!("anything").Should().BeFalse();

            var injected = new StringBuilder();
            await RektPromptInjector.InjectAsync(
                injected,
                targetLanguage: "InvalidLanguageThatFailsNamespacePolicy",
                fileName: "A.cbl",
                agentName: "JavaConverter",
                runId: null,
                sourceDirectory: SourceRoot,
                repositoryRoot: _root);
            injected.ToString().Should().Contain("call IAPlatformBoundary")
                .And.Contain("LOG is not converted in this run (blocked). Call it through ILogService.");
        }
        finally
        {
            AssistedConversionScope.Clear();
        }
    }

    [Fact]
    public void MergedAssumptionsKeepEveryLineAndSource()
    {
        var a = Assume(AssumptionKinds.PlatformOperation, "cics:START", 9) with { Where = "P.cbl:9", Raw = ["one"] };
        var b = Assume(AssumptionKinds.PlatformOperation, "cics:START", 12, 13) with { Where = "P.cbl:12", Raw = ["two"] };
        var merged = AssistedConversionPlanner.Merge(a, b);
        merged.SiteLines.Should().Equal(9, 12, 13);
        merged.Lines.Should().Be(3);
        merged.Where.Should().Be("P.cbl:9,12");
        merged.Raw.Should().Equal("one", "two");
    }

    [Fact]
    public void TaughtExecAndTaughtStatementProduceExplicitBoundaryAssumptions()
    {
        const string dialectProgram = """
                   IDENTIFICATION DIVISION.
                   PROGRAM-ID. P.
                   DATA DIVISION.
                   WORKING-STORAGE SECTION.
                   01 WS-ID PIC X(8).
                   01 WS-NAME PIC X(20).
                   PROCEDURE DIVISION.
                       EXAMINE WS-NAME TALLYING ALL ';'.
                       EXEC SITELOG
                           EVENT('UPD') KEY(WS-ID)
                       END-EXEC.
                       GOBACK.
            """;
        var ctx = Context(dialectProgram);

        var execNative = AssistedGapClassifier.Classify(ctx, "P.cbl: unresolved dependency: native:starforge-unsupported:taught-exec:SITELOG")
            .Assumptions.Should().ContainSingle().Subject;
        var execDiag = AssistedGapClassifier.Classify(ctx, "P.cbl: unresolved dependency: parser-diagnostic:taught exec:EXEC SITELOG (rule exec-sitelog, effects unknown) at P.cbl line 9")
            .Assumptions.Should().ContainSingle().Subject;
        var mergedExec = AssistedConversionPlanner.Merge(execNative, execDiag);
        mergedExec.Key.Should().Be("exec:SITELOG");
        mergedExec.Where.Should().Be("P.cbl:9");
        mergedExec.SiteLines.Should().Equal(9, 10, 11);
        mergedExec.BoundaryMethod.Should().Be("execSitelog");

        var stmtNative = AssistedGapClassifier.Classify(ctx, "P.cbl: unresolved dependency: native:starforge-unsupported:taught-statement:EXAMINE")
            .Assumptions.Should().ContainSingle().Subject;
        var stmtDiag = AssistedGapClassifier.Classify(ctx, "P.cbl: unresolved dependency: parser-diagnostic:taught statement:EXAMINE (rule stmt-examine, effects unknown) at P.cbl line 8")
            .Assumptions.Should().ContainSingle().Subject;
        var mergedStmt = AssistedConversionPlanner.Merge(stmtNative, stmtDiag);
        mergedStmt.Key.Should().Be("statement:EXAMINE");
        mergedStmt.Where.Should().Be("P.cbl:8");
        mergedStmt.BoundaryMethod.Should().Be("statementExamine");

        var plan = new AssistedConversionPlan([Plan("P.cbl", 12, mergedExec, mergedStmt)], AssistedThresholds.Default);
        plan.Programs.Single().Label.Should().Be(AssistedLabels.Assumptions);
        AssistedConversionScope.Set(plan);
        try
        {
            var boundary = AssistedConversionScope.Boundaries().Should().ContainSingle().Subject;
            var java = boundary.RenderJava("com.example.shared");
            java.Should().Contain("// ASSUMPTION: behaviour unknown: EXEC SITELOG EVENT('UPD') KEY(WS-ID) (P.cbl:9)")
                .And.Contain("int execSitelog(Object... operands);")
                .And.Contain("// ASSUMPTION: behaviour unknown: EXAMINE WS-NAME TALLYING ALL ';' (P.cbl:8)")
                .And.Contain("int statementExamine(Object... operands);");
        }
        finally
        {
            AssistedConversionScope.Clear();
        }
    }

    private AssistedProgramContext Context(string source = Program)
    {
        var path = Path.Combine(SourceRoot, "P.cbl");
        Directory.CreateDirectory(SourceRoot);
        File.WriteAllText(path, source);
        return new() { Program = "P.cbl", Sites = CobolSourceSites.Read(path) };
    }

    private static ConversionAssumption Assume(string kind, string key, params int[] lines) =>
        new(kind, key, $"{key} what", null, "assumed") { SiteLines = lines, Lines = lines.Length };

    private static AssistedProgramPlan Plan(string program, int procedureLines, params ConversionAssumption[] assumptions) =>
        new(program, assumptions.Length == 0 ? AssistedLabels.Verified : AssistedLabels.Assumptions)
        {
            Assumptions = assumptions,
            ProcedureLines = procedureLines,
        };

    private CobolFile Source(string relative, string body = "           STOP RUN.")
    {
        var path = Path.Combine(SourceRoot, relative);
        Directory.CreateDirectory(Path.GetDirectoryName(path)!);
        File.WriteAllText(path, "       PROCEDURE DIVISION.\n" + body + "\n");
        return new() { FileName = Path.GetFileName(path), FilePath = path, Content = File.ReadAllText(path) };
    }

    public void Dispose()
    {
        if (Directory.Exists(_root)) Directory.Delete(_root, true);
    }
}
