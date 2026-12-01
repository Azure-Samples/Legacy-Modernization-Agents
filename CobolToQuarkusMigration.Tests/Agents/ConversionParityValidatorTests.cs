using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents;

public class ConversionParityValidatorTests
{
    [Theory]
    [InlineData("getCustomerRecord", new[] { "get", "customer", "record" })]
    [InlineData("SQLQuery", new[] { "sql", "query" })]
    [InlineData("subPgm01Service", new[] { "sub", "pgm", "01", "service" })]
    [InlineData("WS-CUSTOMER-RECORD", new[] { "ws", "customer", "record" })]
    [InlineData("1000-INIT", new[] { "1000", "init" })]
    [InlineData("SUBPGM01", new[] { "subpgm", "01" })]
    public void SplitIdentifier_ProducesWordTokens(string input, string[] expected)
    {
        ConversionParityValidator.Tokenizer.SplitIdentifier(input).Should().Equal(expected);
    }

    [Fact]
    public void SplitCodeAndComments_SeparatesLineAndBlockComments()
    {
        const string source = """
            public class Foo {
                // computeTotals was here
                void run() { /* readCustomer */ callThing(); }
            }
            """;

        var (code, comments) = ConversionParityValidator.Tokenizer.SplitCodeAndComments(source);

        code.Should().Contain("callThing").And.Contain("run");
        code.Should().NotContain("computeTotals").And.NotContain("readCustomer");
        comments.Should().Contain("computeTotals").And.Contain("readCustomer");
    }

    [Fact]
    public void SplitCodeAndComments_StringLiteralsCountAsComments()
    {
        const string source = "var q = \"SELECT * FROM CUSTOMER_MASTER\"; runQuery(q);";

        var (code, comments) = ConversionParityValidator.Tokenizer.SplitCodeAndComments(source);

        code.Should().NotContain("CUSTOMER_MASTER");
        comments.Should().Contain("CUSTOMER_MASTER");
        code.Should().Contain("runQuery");
    }

    [Fact]
    public void SplitCodeAndComments_UnterminatedStringDoesNotSwallowRestOfFile()
    {
        const string source = "String bad = \"oops;\nvoid keepMe() {}";

        var (code, _) = ConversionParityValidator.Tokenizer.SplitCodeAndComments(source);

        code.Should().Contain("keepMe");
    }

    [Fact]
    public void Split_KeepsLiteralsApartFromComments()
    {
        const string source = "// readCustomer\nvar q = \"FROM CUSTOMER_MASTER\"; runQuery(q);";

        var (code, comments, literals) = ConversionParityValidator.Tokenizer.Split(source);

        code.Should().Contain("runQuery").And.NotContain("CUSTOMER_MASTER");
        comments.Should().Contain("readCustomer").And.NotContain("CUSTOMER_MASTER");
        literals.Should().Contain("CUSTOMER_MASTER").And.NotContain("readCustomer");
    }

    // JDBC and JPA can only name a table inside a string, so scoring the literal as weak
    // evidence failed correct conversions: the axis hit MatchedInCode == 0 and IsTotalLoss.
    [Fact]
    public void Evaluate_SqlTableInQueryLiteralCountsAsCode()
    {
        const string code = """
            public class CustService {
                public void loadCustomer(long id) {
                    var sql = "SELECT NAME, BALANCE FROM CUSTOMER_MASTER WHERE ID = ?";
                    try (var ps = conn.prepareStatement(sql)) { ps.setLong(1, id); }
                }
            }
            """;

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "CustService.java", code,
            Context(new[] { "LOAD-CUSTOMER" }, Array.Empty<string>(), Array.Empty<string>(), new[] { "CUSTOMER_MASTER" }),
            null);

        var sql = result.Axes.Single(a => a.Name == "sqlTables");
        sql.MatchedInCode.Should().Be(1);
        sql.IsTotalLoss.Should().BeFalse();
        result.LostAxes.Should().BeEmpty();
        ConversionParityPostPass.Fails(result, 0.75).Should().BeFalse();
    }

    [Fact]
    public void Evaluate_CallTargetInInvocationLiteralCountsAsCode()
    {
        const string code = """
            public class CustService {
                public void mainRoutine() { invokeProgram("FORMAT-BALANCE"); }
            }
            """;

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "CustService.java", code,
            Context(new[] { "MAIN-ROUTINE" }, Array.Empty<string>(), new[] { "FORMAT-BALANCE" }, Array.Empty<string>()),
            null);

        var calls = result.Axes.Single(a => a.Name == "callTargets");
        calls.MatchedInCode.Should().Be(1);
        calls.IsTotalLoss.Should().BeFalse();
        ConversionParityPostPass.Fails(result, 0.75).Should().BeFalse();
    }

    // A procedure named only in a log message is still a mention, not an implementation.
    [Fact]
    public void Evaluate_ProcedureInLiteralIsNotCodeEvidence()
    {
        const string code = """
            public class CustService {
                public void run() { log.info("starting COMPUTE-TOTALS"); }
            }
            """;

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "CustService.java", code,
            Context(new[] { "COMPUTE-TOTALS" }, Array.Empty<string>(), Array.Empty<string>(), Array.Empty<string>()),
            null);

        var procedures = result.Axes.Single(a => a.Name == "procedures");
        procedures.MatchedInCode.Should().Be(0);
        procedures.MatchedInCommentsOnly.Should().Be(1);
    }

    // Numbers are dropped when comparing, so WS-LINE-01..12 share one comparable form. Without
    // consuming each generated identifier once, a single survivor scored the whole family.
    [Fact]
    public void Evaluate_OneSurvivorDoesNotSatisfyWholeNumberedFamily()
    {
        var fields = Enumerable.Range(1, 12).Select(i => $"WS-LINE-{i:D2}").ToArray();
        const string code = "public class C { void report(){ String wsLine01 = \"\"; } }";

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", code,
            Context(new[] { "REPORT" }, fields, Array.Empty<string>(), Array.Empty<string>()),
            null);

        var data = result.Axes.Single(a => a.Name == "dataFields");
        data.Expected.Should().Be(12);
        data.MatchedInCode.Should().Be(1);
        data.Missing.Should().Be(11);
        result.Score.Should().BeLessThan(0.75);
    }

    [Fact]
    public void Evaluate_AllMembersOfNumberedFamilyPresentScoresFull()
    {
        var fields = Enumerable.Range(1, 4).Select(i => $"WS-LINE-{i:D2}").ToArray();
        const string code = """
            public class C {
                void report(){ String wsLine01, wsLine02, wsLine03, wsLine04; }
            }
            """;

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", code,
            Context(new[] { "REPORT" }, fields, Array.Empty<string>(), Array.Empty<string>()),
            null);

        result.Axes.Single(a => a.Name == "dataFields").MatchedInCode.Should().Be(4);
    }

    // customerId contains both comparable forms; only one of them may claim it.
    [Fact]
    public void Evaluate_OneIdentifierDoesNotSatisfyTwoNestedNames()
    {
        const string code = "public class C { void main(){ long customerId; } }";

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", code,
            Context(new[] { "MAIN" }, new[] { "CUSTOMER", "CUSTOMER-ID" }, Array.Empty<string>(), Array.Empty<string>()),
            null);

        var data = result.Axes.Single(a => a.Name == "dataFields");
        data.MatchedInCode.Should().Be(1);
        data.Missing.Should().Be(1);
    }

    [Fact]
    public void Evaluate_BothNestedNamesPresentAreBothCredited()
    {
        // Both fields were genuinely converted. The less specific CUSTOMER is listed first and
        // matches customerId as a sub-sequence, so a first-fit assignment consumes the candidate
        // CUSTOMER-ID uniquely needs — CUSTOMER-ID cannot match the shorter `customer`, because a
        // longer token sequence never fits a shorter candidate. A correct conversion then scores
        // half marks. Declaration order decides, which makes the result arbitrary.
        const string code = "public class C { void main(){ long customerId; String customer; } }";

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", code,
            Context(new[] { "MAIN" }, new[] { "CUSTOMER", "CUSTOMER-ID" }, Array.Empty<string>(), Array.Empty<string>()),
            null);

        var data = result.Axes.Single(a => a.Name == "dataFields");
        data.MatchedInCode.Should().Be(2);
        data.Missing.Should().Be(0);
    }

    [Fact]
    public void Evaluate_ConverterFallbackIsTreatedAsStubAndScoresZero()
    {
        var context = Context(
            sections: new[] { "RUN" },
            fields: Array.Empty<string>(),
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        // The fallback's own Run() method matched the RUN paragraph and scored a clean 1.0
        // before fallback text was recognised as a stub.
        var result = ConversionParityValidator.Evaluate(
            "PROG", "Prog.java",
            """
            // Placeholder implementation generated because the AI conversion service was unavailable.
            public class Prog { public void run() { } }
            """,
            context, null);

        Assert.True(result.IsDiagnosticStub);
        Assert.Equal(0d, result.Score);
        Assert.Contains(result.Gaps, g => g.Axis == "file");

        // Same code without the fallback banner scores full marks, so the banner alone is what
        // changes the verdict. Without this the test would pass even if scoring broke entirely.
        var withoutBanner = ConversionParityValidator.Evaluate(
            "PROG", "Prog.java", "public class Prog { public void run() { } }", context, null);
        Assert.Equal(1d, withoutBanner.Score);
    }

    [Fact]
    public void BuildReport_StampsFailedFlagIncludingTotalAxisLoss()
    {
        var context = Context(
            sections: new[] { "MAIN" },
            fields: new[] { "WS-CUSTOMER-ID" },
            calls: new[] { "SUBPGM01" },
            tables: Array.Empty<string>());

        // Sections and fields intact hold the renormalised score above the threshold while the
        // call axis is entirely absent, which is the case the portal previously rendered green.
        var result = ConversionParityValidator.Evaluate(
            "PROG", "Prog.java",
            "public class Prog { private String customerId; void main() { } }",
            context, null);

        var report = ConversionParityPostPass.BuildReport(
            new List<ProgramParityResult> { result }, "java", 0.75,
            ConversionParityPostPass.ParityGate.Warn);

        Assert.Contains("callTargets", report.Programs[0].LostAxes);
        Assert.True(report.Programs[0].Failed);
        Assert.Equal(1, report.BelowThresholdCount);

        // The score must clear the threshold, or this would be an ordinary low-score failure
        // rather than the total-axis-loss case the flag exists to carry.
        Assert.True(report.Programs[0].Score >= 0.75);
    }

    [Fact]
    public void BuildReport_LeavesFailedUnsetForAPassingProgram()
    {
        var context = Context(
            sections: new[] { "MAIN" },
            fields: Array.Empty<string>(),
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        var result = ConversionParityValidator.Evaluate(
            "PROG", "Prog.java", "public class Prog { void main() { } }",
            context, null);

        var report = ConversionParityPostPass.BuildReport(
            new List<ProgramParityResult> { result }, "java", 0.75,
            ConversionParityPostPass.ParityGate.Warn);

        Assert.False(report.Programs[0].Failed);
    }

    [Fact]
    public void Evaluate_FullyRepresentedConversion_ScoresOne()
    {
        var context = Context(
            sections: new[] { "1000-INIT", "2000-PROCESS-CUSTOMER" },
            fields: new[] { "WS-CUSTOMER-ID", "WS-TOTAL-AMOUNT" },
            calls: new[] { "SUBPGM01" },
            tables: new[] { "CUSTOMER_MASTER" });

        const string java = """
            public class CustomerBatch {
                private String customerId;
                private BigDecimal totalAmount;
                void init() {}
                void processCustomer() { subPgm01Service.run(); customerMasterRepository.findAll(); }
            }
            """;

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "CustomerBatch.java", java, context, null);

        result.Outcome.Should().Be(ParityOutcome.Evaluated);
        result.Score.Should().Be(1.0);
        result.Gaps.Should().BeEmpty();
    }

    [Fact]
    public void Evaluate_DroppedSectionIsReportedMissing()
    {
        var context = Context(
            sections: new[] { "1000-INIT", "2000-PROCESS-CUSTOMER" },
            fields: Array.Empty<string>(),
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        const string java = "public class C { void init() {} }";

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", java, context, null);

        result.Outcome.Should().Be(ParityOutcome.Evaluated);
        result.Score.Should().Be(0.5);
        result.Gaps.Should().ContainSingle()
            .Which.Should().Match<ParityGap>(g =>
                g.Symbol == "2000-PROCESS-CUSTOMER" && g.Kind == ParityGapKind.Missing);
    }

    [Fact]
    public void Evaluate_SymbolOnlyInCommentScoresPartialCreditNotFull()
    {
        var context = Context(
            sections: new[] { "2000-PROCESS-CUSTOMER" },
            fields: Array.Empty<string>(),
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        const string java = """
            public class C {
                // 2000-PROCESS-CUSTOMER was folded into run()
                void run() {}
            }
            """;

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", java, context, null);

        result.Score.Should().Be(0.5);
        result.Gaps.Should().ContainSingle()
            .Which.Kind.Should().Be(ParityGapKind.PossiblyRenamedOrMerged);
    }

    [Fact]
    // A handful of renames must stay above the gate, or the validator gets switched off.
    public void Evaluate_MostlyConvertedWithOneRenameStaysAboveThreshold()
    {
        var context = Context(
            sections: new[] { "1000-INIT", "2000-PROCESS", "3000-REPORT", "4000-CLEANUP" },
            fields: Array.Empty<string>(),
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        const string java = """
            public class C {
                void init() {}
                void process() {}
                void report() {}
                // 4000-CLEANUP was folded into process()
            }
            """;

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", java, context, null);

        result.Score.Should().Be(0.875);
        result.Score.Should().BeGreaterThan(0.75);
    }

    [Fact]
    // The degenerate adversarial case: a file that converts nothing but names everything in a
    // comment scored a perfect 1.0 before comment evidence was down-weighted.
    public void Evaluate_HollowFileNamingEverythingInCommentsFails()
    {
        var context = Context(
            sections: new[] { "1000-INIT", "2000-PROCESS" },
            fields: new[] { "WS-CUSTOMER-TOTAL", "WS-ACCOUNT-BALANCE" },
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        const string java = """
            public class Empty {
                // 1000-INIT 2000-PROCESS WS-CUSTOMER-TOTAL WS-ACCOUNT-BALANCE
            }
            """;

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "Empty.java", java, context, null);

        result.Score.Should().Be(0.5);
        result.Score.Should().BeLessThan(0.75);
        result.Axes.Should().OnlyContain(a => a.Coverage == null || a.IsTotalLoss);
    }

    [Fact]
    public void Evaluate_DiagnosticStubScoresZeroDespiteEmbeddedCobol()
    {
        var context = Context(
            sections: new[] { "1000-INIT" },
            fields: new[] { "WS-CUSTOMER-ID" },
            calls: new[] { "SUBPGM01" },
            tables: new[] { "CUSTOMER_MASTER" });

        // The guard preserves the rejected model output inside a block comment, which is why
        // whole-file substring matching reports a failed conversion as a pass.
        var stub = ConversionOutputGuard.BuildWholeFileDiagnosticStub(
            "Java",
            "NO_JAVA_STRUCTURE",
            """
            public class CustomerBatch {
                void init() {}
                String customerId;
                void call() { subPgm01Service.run(); customerMasterRepository.findAll(); }
            }
            """);

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", stub, context, null);

        result.Outcome.Should().Be(ParityOutcome.Evaluated);
        result.IsDiagnosticStub.Should().BeTrue();
        result.Score.Should().Be(0.0);
        result.Gaps.Should().Contain(g => g.Axis == "file" && g.Kind == ParityGapKind.Missing);
    }

    [Fact]
    public void Evaluate_NoStructuralContextIsNotEvaluatedRatherThanPassing()
    {
        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", "public class C {}", null, null);

        result.Outcome.Should().Be(ParityOutcome.NotEvaluated);
        result.Score.Should().BeNull();
        result.NotEvaluatedReason.Should().NotBeNullOrWhiteSpace();
    }

    [Fact]
    public void Evaluate_StubWithoutStructuralContextIsMeasuredZeroNotUnmeasurable()
    {
        // The stub marker is direct evidence the conversion failed, so it outranks the
        // missing-context rule; otherwise a known failure is reported as unmeasurable.
        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", "// CONVERSION DID NOT PRODUCE USABLE OUTPUT", null, null);

        result.Outcome.Should().Be(ParityOutcome.Evaluated);
        result.Score.Should().Be(0);
        result.IsDiagnosticStub.Should().BeTrue();
        result.Gaps.Should().ContainSingle().Which.Axis.Should().Be("file");
    }

    [Fact]
    public void Evaluate_ProvenanceNoneIsNotEvaluated()
    {
        var context = Context(new[] { "1000-INIT" }, Array.Empty<string>(), Array.Empty<string>(), Array.Empty<string>());
        context.Provenance = StructuralProvenance.None;

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", "public class C {}", context, null);

        result.Outcome.Should().Be(ParityOutcome.NotEvaluated);
        result.Score.Should().BeNull();
    }

    [Fact]
    public void Evaluate_EmptyStructuralContextIsNotEvaluated()
    {
        var context = Context(Array.Empty<string>(), Array.Empty<string>(), Array.Empty<string>(), Array.Empty<string>());

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", "public class C {}", context, null);

        result.Outcome.Should().Be(ParityOutcome.NotEvaluated);
        result.Score.Should().BeNull();
    }

    [Fact]
    public void Evaluate_AbsentAxisNeitherRewardsNorPenalises()
    {
        // Only fields present; the score must come from that axis alone, not be diluted
        // toward zero by three empty axes.
        var context = Context(
            sections: Array.Empty<string>(),
            fields: new[] { "WS-CUSTOMER-ID", "WS-TOTAL-AMOUNT" },
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        const string java = "public class C { String customerId; }";

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", java, context, null);

        result.Score.Should().Be(0.5);
        result.Axes.Single(a => a.Name == "dataFields").Coverage.Should().Be(0.5);
        result.Axes.Single(a => a.Name == "procedures").Coverage.Should().BeNull();
    }

    [Fact]
    public void Evaluate_FillerAndConditionNamesAreExcluded()
    {
        var context = new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = new RektContext
            {
                DataStructure =
                {
                    new RektDataItem { Level = 1, Name = "WS-CUSTOMER-ID" },
                    new RektDataItem { Level = 5, Name = "FILLER" },
                    new RektDataItem { Level = 88, Name = "WS-CUSTOMER-VALID" },
                    new RektDataItem { Level = 66, Name = "WS-RENAMED-BLOCK" },
                    new RektDataItem { Level = 5, Name = "TypedRecordNoise" },
                },
            },
        };

        const string java = "public class C { String customerId; }";

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", java, context, null);

        result.Score.Should().Be(1.0);
        result.Axes.Single(a => a.Name == "dataFields").Expected.Should().Be(1);
    }

    [Fact]
    public void Evaluate_CopybookOfOnlyConditionNamesIsMeasuredOnThoseNames()
    {
        var context = new StructuralContext
        {
            Program = "FEEDBACK.cpy",
            Provenance = StructuralProvenance.SourceDeclared,
            Confidence = 0.8,
            Context = new RektContext
            {
                IsCopybook = true,
                DataStructure =
                {
                    new RektDataItem { Level = 88, Name = "FBK-TOKEN-OK" },
                    new RektDataItem { Level = 88, Name = "FBK-TOKEN-BAD" },
                },
            },
        };

        const string java = "public class Feedback { boolean fbkTokenOk; }";

        var result = ConversionParityValidator.Evaluate("FEEDBACK.cpy", "Feedback.java", java, context, null);

        result.Outcome.Should().Be(ParityOutcome.Evaluated);
        result.Score.Should().Be(0.5);
        result.Gaps.Should().ContainSingle(g => g.Symbol == "FBK-TOKEN-BAD")
            .Which.Detail.Should().Contain("Condition name");
    }

    [Fact]
    public void Evaluate_ProcedureDivisionRegistersAreExcluded()
    {
        var context = new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = new RektContext
            {
                DataStructure =
                {
                    new RektDataItem { Level = 1, Name = "WS-CUSTOMER-ID", SourceSection = "WORKING_STORAGE" },
                    new RektDataItem { Level = 1, Name = "WHEN-COMPILED", SourceSection = "PROCEDURE_DIVISION" },
                },
            },
        };

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", "public class C { String customerId; }", context, null);

        result.Axes.Single(a => a.Name == "dataFields").Expected.Should().Be(1);
        result.Gaps.Should().NotContain(g => g.Symbol == "WHEN-COMPILED");
        result.Score.Should().Be(1.0);
    }

    [Fact]
    public void Evaluate_LinkageFieldGapRecordsWhereTheFieldCameFrom()
    {
        var context = new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = new RektContext
            {
                DataStructure =
                {
                    new RektDataItem
                    {
                        Level = 1,
                        Name = "CUSTOMER-RECORD",
                        SourceSection = "LINKAGE",
                        Children = { new RektDataItem { Level = 5, Name = "CUST-STATUS" } },
                    },
                },
            },
        };

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", "public class C { CustomerRecord customerRecord; }", context, null);

        // The section is declared on the parent, so the child must inherit it.
        result.Gaps.Single(g => g.Symbol == "CUST-STATUS")
            .Detail.Should().Contain("LINKAGE");
    }

    [Fact]
    public void Evaluate_StubCopybookFieldsAreExcludedAndReportedAsWeakenedEvidence()
    {
        using var estate = new TempEstate();
        estate.WritePreprocessedCopybook(
            "ERROR-CODES.cpy",
            $"      *> {StubCopybookCatalog.Marker}\n       01 ERROR-CODES-STUB PIC X.\n       01 ERROR-CODES-VAL PIC X.\n");

        var catalog = StubCopybookCatalog.Load(estate.Root, "source");

        var context = new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = new RektContext
            {
                DataStructure =
                {
                    new RektDataItem { Level = 1, Name = "WS-CUSTOMER-ID" },
                    new RektDataItem { Level = 1, Name = "ERROR-CODES-STUB" },
                    new RektDataItem { Level = 1, Name = "ERROR-CODES-VAL" },
                },
            },
        };

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", "public class C { String customerId; }", context, null, catalog);

        result.Axes.Single(a => a.Name == "dataFields").Expected.Should().Be(1);
        result.Gaps.Should().NotContain(g => g.Symbol.StartsWith("ERROR-CODES"));
        result.EvidenceNotes.Should().ContainSingle()
            .Which.Should().Contain("ERROR-CODES-STUB").And.Contain("incomplete evidence");
    }

    [Fact]
    public void Load_TreatsOnlyMarkedCopybooksAsStubs()
    {
        using var estate = new TempEstate();
        estate.WritePreprocessedCopybook("REAL.cpy", "       01 REAL-FIELD PIC X.\n");
        estate.WritePreprocessedCopybook(
            "STUBBED.cpy", $"      *> {StubCopybookCatalog.Marker}\n       01 STUB-FIELD PIC X.\n");

        var catalog = StubCopybookCatalog.Load(estate.Root, "source");

        catalog.Contains("STUB-FIELD").Should().BeTrue();
        catalog.Contains("REAL-FIELD").Should().BeFalse("a real copybook must never have its fields excluded");
        catalog.Copybooks.Should().ContainSingle().Which.Should().Be("STUBBED");
    }

    [Fact]
    public void Load_ReadsOnlyTheEstatesTheConversionSelected()
    {
        using var estate = new TempEstate();
        var mine = Path.Combine(estate.Root, "source", "mine");
        var other = Path.Combine(estate.Root, "source", "other");
        foreach (var (dir, name) in new[] { (mine, "MINE"), (other, "OTHER") })
        {
            Directory.CreateDirectory(Path.Combine(dir, ".preprocessed"));
            File.WriteAllText(Path.Combine(dir, "PROG.cbl"), "       PROGRAM-ID. PROG.\n");
            File.WriteAllText(Path.Combine(dir, ".preprocessed", name + ".cpy"),
                $"      *> {StubCopybookCatalog.Marker}\n       01 {name}-STUB PIC X.\n");
        }

        StubCopybookCatalog.Load(estate.Root, "source").Copybooks.Should().BeEquivalentTo("MINE", "OTHER");

        try
        {
            ConversionSourceScope.Set([new CobolFile { FileName = "PROG.cbl", FilePath = Path.Combine(mine, "PROG.cbl") }]);
            var catalog = StubCopybookCatalog.Load(estate.Root, "source");

            catalog.Copybooks.Should().ContainSingle().Which.Should().Be("MINE");
            catalog.Contains("OTHER-STUB").Should().BeFalse();
        }
        finally
        {
            ConversionSourceScope.Clear();
        }
    }

    private sealed class TempEstate : IDisposable
    {
        public string Root { get; } = Directory.CreateTempSubdirectory("parity-stub-").FullName;

        public void WritePreprocessedCopybook(string name, string content)
        {
            var dir = Path.Combine(Root, "source", ".preprocessed");
            Directory.CreateDirectory(dir);
            File.WriteAllText(Path.Combine(dir, name), content);
        }

        public void Dispose()
        {
            try { Directory.Delete(Root, recursive: true); } catch (IOException) { }
        }
    }

    [Fact]
    public void Evaluate_ImplicitSectionIsNotCountedAsExpectedSymbol()
    {
        // The REKT loader synthesises "(implicit)" for paragraphs with no enclosing section.
        var context = new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = new RektContext
            {
                Sections = { new RektSection { Name = "(implicit)" } },
                DataStructure = { new RektDataItem { Level = 1, Name = "WS-CUSTOMER-ID" } },
            },
        };

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", "public class C { String customerId; }", context, null);

        result.Axes.Single(a => a.Name == "procedures").Coverage.Should().BeNull();
        result.Gaps.Should().NotContain(g => g.Symbol == "(implicit)");
    }

    [Fact]
    public void Evaluate_PerformTargetsSupplyParagraphNames()
    {
        var context = new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = new RektContext
            {
                PerformGraph =
                {
                    new RektPerformEdge { From = "", To = "0100-READ-CUSTOMER THRU 0199-EXIT" },
                    new RektPerformEdge { From = "", To = "5 TIMES" },
                },
            },
        };

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", "public class C { void readCustomer() {} }", context, null);

        var procedures = result.Axes.Single(a => a.Name == "procedures");
        procedures.Expected.Should().Be(2);
        result.Gaps.Should().ContainSingle().Which.Symbol.Should().Be("0199-EXIT");
    }

    [Fact]
    public void Evaluate_SqlTablesPreferProgramFactsAndCarryOperations()
    {
        var context = Context(
            Array.Empty<string>(), Array.Empty<string>(), Array.Empty<string>(),
            tables: new[] { "STALE_TABLE" });

        var facts = Facts(new DbTableAccess("CUSTOMER_MASTER", new[] { "SELECT", "UPDATE" }));

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", "public class C {}", context, facts);

        result.Gaps.Should().ContainSingle()
            .Which.Should().Match<ParityGap>(g =>
                g.Symbol == "CUSTOMER_MASTER" && g.Detail!.Contains("SELECT") && g.Detail.Contains("UPDATE"));
    }

    [Fact]
    public void Evaluate_ShortNamesAreExcludedRatherThanMatchedLoosely()
    {
        var context = Context(
            Array.Empty<string>(),
            fields: new[] { "WS-A", "WS-CUSTOMER-ID" },
            Array.Empty<string>(), Array.Empty<string>());

        const string java = "public class C { String customerId; }";

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", java, context, null);

        var fields = result.Axes.Single(a => a.Name == "dataFields");
        fields.Expected.Should().Be(1);
        fields.Excluded.Should().Be(1);
        result.Score.Should().Be(1.0);
    }

    [Fact]
    // ProgramFacts records callees as source-relative paths for identity. Comparing the raw
    // path tokenised to [shared, receiver, cbl], which no faithful conversion can match, so
    // every program with facts lost the whole call-target axis.
    public void Evaluate_CalleeRecordedAsSourceRelativePathMatchesGeneratedClass()
    {
        var context = Context(
            sections: new[] { "1000-MAIN" },
            fields: Array.Empty<string>(),
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        const string java = """
            public class C {
                void main() { receiverService.call(); }
            }
            """;

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", java, context, FactsWithCallees("shared/RECEIVER.cbl"));

        var axis = result.Axes.Single(a => a.Name == "callTargets");
        axis.Expected.Should().Be(1);
        axis.MatchedInCode.Should().Be(1);
        axis.IsTotalLoss.Should().BeFalse();

        // The path stays in the gap text so identity is not lost when a gap is real.
        result.Gaps.Should().NotContain(g => g.Axis == "callTargets");
    }

    [Fact]
    // A target resolved from a variable at runtime has no name a converter could emit, so
    // expecting one invents a gap that can never be closed.
    public void Evaluate_DynamicCallTargetIsNotExpectedInGeneratedCode()
    {
        var ctx = new RektContext();
        ctx.Sections.Add(new RektSection { Name = "1000-MAIN" });
        ctx.CallTargets.Add(new RektCallTarget { TargetProgram = "WS-PROGRAM-NAME", IsDynamic = true });
        ctx.CallTargets.Add(new RektCallTarget { TargetProgram = "FORMAT-BALANCE" });

        var context = new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = ctx,
        };

        const string java = """
            public class C {
                void main() { formatBalance(); }
            }
            """;

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", java, context, null);

        var axis = result.Axes.Single(a => a.Name == "callTargets");
        axis.Expected.Should().Be(1);
        axis.MatchedInCode.Should().Be(1);
    }

    [Fact]
    // The dynamic rule was enforced only on the fallback path. Facts are the preferred source
    // and carry dynamic targets unfiltered, so the rule did not hold where it normally applies.
    public void Evaluate_DynamicCallTargetIsNotExpectedWhenFactsSupplyIt()
    {
        var ctx = new RektContext();
        ctx.Sections.Add(new RektSection { Name = "1000-MAIN" });
        ctx.CallTargets.Add(new RektCallTarget { TargetProgram = "WS-PROGRAM-NAME", IsDynamic = true });
        ctx.CallTargets.Add(new RektCallTarget { TargetProgram = "FORMAT-BALANCE" });

        var context = new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = ctx,
        };

        const string java = """
            public class C {
                void main() { formatBalance(); }
            }
            """;

        var result = ConversionParityValidator.Evaluate(
            "CUST.cbl", "C.java", java, context,
            FactsWithCallees("WS-PROGRAM-NAME", "FORMAT-BALANCE"));

        var axis = result.Axes.Single(a => a.Name == "callTargets");
        axis.Expected.Should().Be(1);
        axis.MatchedInCode.Should().Be(1);
        result.Gaps.Should().NotContain(g => g.Symbol == "WS-PROGRAM-NAME");
    }

    [Fact]
    // Renormalising over present axes let a total loss stay above the gate: dropping every CALL
    // target with no SQL present scores 0.65/0.85 = 0.76 against a 0.75 threshold.
    public void Evaluate_TotalLossOfAnAxisIsFlaggedEvenWhenTheScoreClearsTheThreshold()
    {
        var context = Context(
            sections: new[] { "1000-MAIN" },
            fields: new[] { "WS-CUSTOMER-TOTAL" },
            calls: new[] { "FORMAT-BALANCE", "AUDIT-LOG" },
            tables: Array.Empty<string>());

        const string java = """
            public class C {
                int customerTotal;
                void main() {}
            }
            """;

        var result = ConversionParityValidator.Evaluate("CUST.cbl", "C.java", java, context, null);

        result.Score.Should().BeApproximately(0.7647, 0.0005);
        result.Score.Should().BeGreaterThan(0.75);
        result.LostAxes.Should().Equal("callTargets");
        ConversionParityPostPass.Fails(result, 0.75).Should().BeTrue();
    }

    private static StructuralContext Context(
        IEnumerable<string> sections,
        IEnumerable<string> fields,
        IEnumerable<string> calls,
        IEnumerable<string> tables)
    {
        var ctx = new RektContext();
        foreach (var s in sections) ctx.Sections.Add(new RektSection { Name = s });
        foreach (var f in fields) ctx.DataStructure.Add(new RektDataItem { Level = 5, Name = f });
        foreach (var c in calls) ctx.CallTargets.Add(new RektCallTarget { TargetProgram = c });
        foreach (var t in tables)
            ctx.SqlStatements.Add(new RektSqlStatement { Operation = "SELECT", Tables = { t } });

        return new StructuralContext
        {
            Program = "CUST.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = ctx,
        };
    }

    private static ProgramFacts Facts(params DbTableAccess[] tables) => new()
    {
        Basename = "CUST.cbl",
        Stem = "CUST",
        SourceHash = "hash",
        Confidence = FactConfidence.High,
        Summary = new ProgramSummary(),
        Io = new IoFacts { DbTables = tables },
    };

    private static ProgramFacts FactsWithCallees(params string[] callees) => new()
    {
        Basename = "CUST.cbl",
        Stem = "CUST",
        SourceHash = "hash",
        Confidence = FactConfidence.High,
        Summary = new ProgramSummary(),
        Io = new IoFacts(),
        Callees = callees,
    };

    [Fact]
    public void Evaluate_ProgramWithSharedCopybook_ExcludesUnreferencedCopybookFieldsAndRecordsEvidenceNote()
    {
        var context = BuildSharedCommareaProgramContext(unreferencedCount: 20);

        const string java = """
            public class Lgacvs01Service {
                private int wsResp;
                private int wsCustomerLen;

                public Lgcmarea mainline(Lgcmarea dfhcommarea) {
                    long num = dfhcommarea.getCaCustomerNum();
                    if (wsResp != 0) {
                        dfhcommarea.setCaReturnCode(80);
                        writeErrorMessage();
                    }
                    lgstsqService.invoke();
                    return dfhcommarea;
                }

                private void writeErrorMessage() {}
            }
            """;

        var result = ConversionParityValidator.Evaluate(
            "genapp/cbl/lgacvs01.cbl", "Lgacvs01Service.java", java, context, null);

        result.Outcome.Should().Be(ParityOutcome.Evaluated);
        result.Score.Should().Be(1.0);
        result.Gaps.Should().BeEmpty();

        var dataAxis = result.Axes.Single(a => a.Name == "dataFields");
        dataAxis.Expected.Should().Be(5);
        dataAxis.MatchedInCode.Should().Be(5);
        dataAxis.Missing.Should().Be(0);
        dataAxis.Excluded.Should().Be(20);
        dataAxis.Coverage.Should().Be(1.0);

        result.EvidenceNotes.Should().ContainSingle()
            .Which.Should().Be(
                "20 unreferenced copybook data field(s) excluded (declared in included copybooks and not referenced in lgacvs01.cbl).");
    }

    [Fact]
    public void Evaluate_ReferencedCopybookFieldMissingFromGeneratedCode_StillReportsMissingGap()
    {
        var context = BuildSharedCommareaProgramContext(unreferencedCount: 20);

        const string javaMissingReturnCode = """
            public class Lgacvs01Service {
                private int wsResp;
                private int wsCustomerLen;

                public Lgcmarea mainline(Lgcmarea dfhcommarea) {
                    long num = dfhcommarea.getCaCustomerNum();
                    writeErrorMessage();
                    lgstsqService.invoke();
                    return dfhcommarea;
                }

                private void writeErrorMessage() {}
            }
            """;

        var result = ConversionParityValidator.Evaluate(
            "genapp/cbl/lgacvs01.cbl", "Lgacvs01Service.java", javaMissingReturnCode, context, null);

        var dataAxis = result.Axes.Single(a => a.Name == "dataFields");
        dataAxis.Expected.Should().Be(5);
        dataAxis.MatchedInCode.Should().Be(4);
        dataAxis.Missing.Should().Be(1);
        dataAxis.Excluded.Should().Be(20);

        var gap = result.Gaps.Should().ContainSingle().Subject;
        gap.Axis.Should().Be("dataFields");
        gap.Symbol.Should().Be("CA-RETURN-CODE");
        gap.Kind.Should().Be(ParityGapKind.Missing);
        gap.Detail.Should().Contain("LINKAGE SECTION");
    }

    [Fact]
    public void Evaluate_CopybookArtifactItself_ScoresAllDeclaredFields()
    {
        var ctx = new RektContext
        {
            Program = "LGCMAREA.cpy",
            IsCopybook = true,
        };

        var declaredFields = Enumerable.Range(1, 22)
            .Select(i => $"CA-POLICY-FIELD-{i:D2}")
            .Append("CA-MOTOR-MAKE")
            .ToList();
        foreach (var f in declaredFields)
            ctx.DataStructure.Add(new RektDataItem { Level = 5, Name = f });

        var context = new StructuralContext
        {
            Program = "LGCMAREA.cpy",
            Provenance = StructuralProvenance.SourceDeclared,
            Confidence = 0.8,
            Context = ctx,
            UnexpandedSource = "           COPY NESTEDCPY.\n           05 CA-POLICY-FIELD-01 PIC X(10).",
        };

        var javaFields = string.Join("\n    ", Enumerable.Range(1, 22)
            .Select(i => $"private String caPolicyField{i:D2};"));
        var java = $"public class Lgcmarea {{\n    {javaFields}\n}}";

        var result = ConversionParityValidator.Evaluate("LGCMAREA.cpy", "Lgcmarea.java", java, context, null);

        var dataAxis = result.Axes.Single(a => a.Name == "dataFields");
        dataAxis.Expected.Should().Be(23);
        dataAxis.MatchedInCode.Should().Be(22);
        dataAxis.Missing.Should().Be(1);
        dataAxis.Excluded.Should().Be(0);
        result.Gaps.Should().ContainSingle(g => g.Symbol == "CA-MOTOR-MAKE" && g.Kind == ParityGapKind.Missing);
        result.EvidenceNotes.Should().NotContain(n => n.Contains("unreferenced copybook", StringComparison.OrdinalIgnoreCase));
    }

    [Fact]
    public void Evaluate_CommentedOutOrLiteralCopybookFieldMention_DoesNotCountAsReference()
    {
        var context = BuildSharedCommareaProgramContext(unreferencedCount: 0, extraCopybookFields: new[]
        {
            "CA-MOTOR-MAKE",
            "CA-HOUSE-VALUE",
            "CA-ENDOW-FUND",
            "CA-CLAIM-CAUSE",
            "CA-BROKER-REF",
        });

        context.UnexpandedSource = """
                   IDENTIFICATION DIVISION.
                   PROGRAM-ID. LGACVS01.
                   DATA DIVISION.
                   WORKING-STORAGE SECTION.
                   01  WS-RESP               PIC S9(8) COMP.
                   01  WS-CUSTOMER-LEN       PIC S9(4) COMP.
                   LINKAGE SECTION.
                   01  DFHCOMMAREA.
                     COPY LGCMAREA.
                   PROCEDURE DIVISION.
                   MAINLINE SECTION.
                  *     MOVE CA-MOTOR-MAKE TO WS-RESP.
                  /     MOVE CA-HOUSE-VALUE TO WS-RESP.
                  D     MOVE CA-BROKER-REF TO WS-RESP.
                       DISPLAY 'CA-CLAIM-CAUSE'.
                       MOVE CA-CUSTOMER-NUM TO WS-CUSTOMER-LEN *> CA-ENDOW-FUND
                       MOVE '80' TO CA-RETURN-CODE
                       PERFORM WRITE-ERROR-MESSAGE
                       CALL 'LGSTSQ' USING DFHCOMMAREA.
                   WRITE-ERROR-MESSAGE.
                       EXIT.
            """;

        const string java = """
            public class Lgacvs01Service {
                private int wsResp;
                private int wsCustomerLen;
                public void mainline(Lgcmarea dfhcommarea) {
                    dfhcommarea.getCaCustomerNum();
                    dfhcommarea.setCaReturnCode(80);
                    writeErrorMessage();
                    lgstsq();
                }
                private void writeErrorMessage() {}
                private void lgstsq() {}
            }
            """;

        var result = ConversionParityValidator.Evaluate("lgacvs01.cbl", "Lgacvs01Service.java", java, context, null);

        var dataAxis = result.Axes.Single(a => a.Name == "dataFields");
        dataAxis.Expected.Should().Be(5);
        dataAxis.Excluded.Should().Be(5);
        result.Score.Should().Be(1.0);
        result.Gaps.Should().BeEmpty();
    }

    [Fact]
    public void Evaluate_CopyReplacing_ScoresReferencedFieldAndExcludesUnreferencedField()
    {
        var ctx = new RektContext { Program = "CUSTPGM.cbl" };
        ctx.Sections.Add(new RektSection { Name = "1000-MAIN" });
        ctx.DataStructure.Add(new RektDataItem { Level = 1, Name = "WS-CUST-REC" });
        ctx.DataStructure.Add(new RektDataItem { Level = 5, Name = "WS-CUST-ID" });
        ctx.DataStructure.Add(new RektDataItem { Level = 5, Name = "WS-CUST-SECRET" });

        var context = new StructuralContext
        {
            Program = "CUSTPGM.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = ctx,
            UnexpandedSource = """
                       IDENTIFICATION DIVISION.
                       PROGRAM-ID. CUSTPGM.
                       DATA DIVISION.
                       WORKING-STORAGE SECTION.
                       COPY CUSTREC REPLACING ==:CUST:== BY ==WS-CUST==.
                       PROCEDURE DIVISION.
                       1000-MAIN.
                           MOVE 42 TO WS-CUST-ID.
                           GOBACK.
                """,
        };

        const string javaComplete = """
            public class CustpgmService {
                private int wsCustId;
                void main() { wsCustId = 42; }
            }
            """;

        var passing = ConversionParityValidator.Evaluate("CUSTPGM.cbl", "CustpgmService.java", javaComplete, context, null);
        var passingAxis = passing.Axes.Single(a => a.Name == "dataFields");
        passingAxis.Expected.Should().Be(1);
        passingAxis.MatchedInCode.Should().Be(1);
        passingAxis.Excluded.Should().Be(2);
        passing.Score.Should().Be(1.0);

        const string javaMissingReferenced = """
            public class CustpgmService {
                void main() {}
            }
            """;

        var failing = ConversionParityValidator.Evaluate("CUSTPGM.cbl", "CustpgmService.java", javaMissingReferenced, context, null);
        failing.Gaps.Should().ContainSingle(g => g.Axis == "dataFields" && g.Symbol == "WS-CUST-ID");
        failing.Gaps.Should().NotContain(g => g.Symbol == "WS-CUST-SECRET" || g.Symbol == "WS-CUST-REC");
    }

    [Fact]
    public void Evaluate_CopybookFieldReferencedOnlyViaConditionName_StaysExpectedAndMatchesConditionHelper()
    {
        var ctx = new RektContext { Program = "READPGM.cbl" };
        ctx.Sections.Add(new RektSection { Name = "1000-READ" });
        ctx.DataStructure.Add(new RektDataItem
        {
            Level = 5,
            Name = "EOF-SWITCH",
            Children =
            {
                new RektDataItem { Level = 88, Name = "END-OF-FILE" },
            },
        });
        ctx.DataStructure.Add(new RektDataItem
        {
            Level = 5,
            Name = "UNUSED-SWITCH",
            Children =
            {
                new RektDataItem { Level = 88, Name = "UNUSED-CONDITION" },
            },
        });

        var context = new StructuralContext
        {
            Program = "READPGM.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = ctx,
            UnexpandedSource = """
                       IDENTIFICATION DIVISION.
                       PROGRAM-ID. READPGM.
                       DATA DIVISION.
                       WORKING-STORAGE SECTION.
                       COPY IOFLAGS.
                       PROCEDURE DIVISION.
                       1000-READ.
                           IF END-OF-FILE
                               GOBACK
                           END-IF.
                """,
        };

        const string javaWithConditionMethod = """
            public class ReadpgmService {
                void read(Ioflags flags) {
                    if (flags.isEndOfFile()) {
                        return;
                    }
                }
            }
            """;

        var matched = ConversionParityValidator.Evaluate("READPGM.cbl", "ReadpgmService.java", javaWithConditionMethod, context, null);
        var matchedAxis = matched.Axes.Single(a => a.Name == "dataFields");
        matchedAxis.Expected.Should().Be(1);
        matchedAxis.MatchedInCode.Should().Be(1);
        matchedAxis.Excluded.Should().Be(1);
        matched.Score.Should().Be(1.0);

        const string javaDropped = """
            public class ReadpgmService {
                void read() {}
            }
            """;

        var dropped = ConversionParityValidator.Evaluate("READPGM.cbl", "ReadpgmService.java", javaDropped, context, null);
        dropped.Gaps.Should().ContainSingle(g => g.Axis == "dataFields" && g.Symbol == "EOF-SWITCH");
    }

    [Fact]
    public void Evaluate_ProgramWithNoCopyDirectives_KeepsAllDataStructureFieldsExpected()
    {
        var context = Context(
            sections: new[] { "1000-MAIN" },
            fields: new[] { "WS-ACTIVE-TOTAL", "WS-DECLARED-UNUSED" },
            calls: Array.Empty<string>(),
            tables: Array.Empty<string>());

        context.UnexpandedSource = """
                   IDENTIFICATION DIVISION.
                   PROGRAM-ID. SELFCONT.
                   DATA DIVISION.
                   WORKING-STORAGE SECTION.
                   01  WS-ACTIVE-TOTAL       PIC 9(5).
                   PROCEDURE DIVISION.
                   1000-MAIN.
                       ADD 1 TO WS-ACTIVE-TOTAL.
                       GOBACK.
            """;

        const string java = """
            public class SelfcontService {
                private int wsActiveTotal;
                void main() { wsActiveTotal++; }
            }
            """;

        var result = ConversionParityValidator.Evaluate("SELFCONT.cbl", "SelfcontService.java", java, context, null);

        var dataAxis = result.Axes.Single(a => a.Name == "dataFields");
        dataAxis.Expected.Should().Be(2);
        dataAxis.Excluded.Should().Be(0);
        result.Gaps.Should().ContainSingle(g => g.Symbol == "WS-DECLARED-UNUSED");
    }

    [Fact]
    public void Evaluate_WrapperProgramReferencingZeroCopybookFields_SetsDataFieldsCoverageNullAndRenormalizes()
    {
        var ctx = new RektContext { Program = "WRAPPER.cbl" };
        ctx.Sections.Add(new RektSection { Name = "1000-DISPATCH" });
        ctx.CallTargets.Add(new RektCallTarget { TargetProgram = "TARGETPGM" });
        ctx.DataStructure.Add(new RektDataItem { Level = 5, Name = "CA-MOTOR-MAKE" });
        ctx.DataStructure.Add(new RektDataItem { Level = 5, Name = "CA-HOUSE-VALUE" });
        ctx.DataStructure.Add(new RektDataItem { Level = 5, Name = "CA-CLAIM-CAUSE" });

        var context = new StructuralContext
        {
            Program = "WRAPPER.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = ctx,
            UnexpandedSource = """
                       IDENTIFICATION DIVISION.
                       PROGRAM-ID. WRAPPER.
                       DATA DIVISION.
                       WORKING-STORAGE SECTION.
                       EXEC SQL INCLUDE LGCMAREA END-EXEC.
                       PROCEDURE DIVISION.
                       1000-DISPATCH.
                           CALL 'TARGETPGM'.
                           GOBACK.
                """,
        };

        const string java = """
            public class WrapperService {
                void dispatch() { targetpgm(); }
                void targetpgm() {}
            }
            """;

        var result = ConversionParityValidator.Evaluate("WRAPPER.cbl", "WrapperService.java", java, context, null);

        var dataAxis = result.Axes.Single(a => a.Name == "dataFields");
        dataAxis.Expected.Should().Be(0);
        dataAxis.Excluded.Should().Be(3);
        dataAxis.Coverage.Should().BeNull();
        dataAxis.Note.Should().Contain("unreferenced copybook fields");
        result.Score.Should().Be(1.0);
        result.EvidenceNotes.Should().ContainSingle()
            .Which.Should().Contain("3 unreferenced copybook data field(s) excluded");
    }

    [Fact]
    public async Task StructuralContextProvider_LoadsUnexpandedProgramSourceForCopybookFieldFiltering()
    {
        var root = Path.Combine(AppContext.BaseDirectory, "test-artifacts", $"copybook-parity-{Guid.NewGuid():N}");
        try
        {
            var cblDir = Path.Combine(root, "source", "cbl");
            var rektDir = Path.Combine(root, "output", "rekt");
            Directory.CreateDirectory(cblDir);
            Directory.CreateDirectory(rektDir);

            await File.WriteAllTextAsync(Path.Combine(cblDir, "lgacvs01.cbl"), """
                       IDENTIFICATION DIVISION.
                       PROGRAM-ID. LGACVS01.
                       DATA DIVISION.
                       WORKING-STORAGE SECTION.
                       01  WS-RESP               PIC S9(8) COMP.
                       LINKAGE SECTION.
                       01  DFHCOMMAREA.
                         COPY LGCMAREA.
                       PROCEDURE DIVISION.
                       MAINLINE SECTION.
                           MOVE '80' TO CA-RETURN-CODE.
                           GOBACK.
                """);

            var reportDir = Path.Combine(rektDir, "cbl", "lgacvs01.cbl.report");
            Directory.CreateDirectory(Path.Combine(reportDir, "flow_ast"));
            Directory.CreateDirectory(Path.Combine(reportDir, "data_structures"));

            await File.WriteAllTextAsync(Path.Combine(reportDir, "flow_ast", "flow-ast-lgacvs01.cbl.json"), """
                {
                  "nodeType": "SECTION",
                  "name": "MAINLINE"
                }
                """);

            await File.WriteAllTextAsync(Path.Combine(reportDir, "data_structures", "lgacvs01.cbl-data.json"), """
                [
                  { "level": 1, "name": "WS-RESP", "sourceSection": "WORKING_STORAGE" },
                  {
                    "level": 1,
                    "name": "DFHCOMMAREA",
                    "sourceSection": "LINKAGE",
                    "children": [
                      { "level": 3, "name": "CA-RETURN-CODE", "sourceSection": "LINKAGE" },
                      { "level": 3, "name": "CA-MOTOR-MAKE", "sourceSection": "LINKAGE" },
                      { "level": 3, "name": "CA-ENDOW-FUND", "sourceSection": "LINKAGE" }
                    ]
                  }
                ]
                """);

            var provider = new StructuralContextProvider(root, "source", fallbackToAi: false);
            var structuralContext = await provider.GetAsync("cbl/lgacvs01.cbl");
            var byBasename = await provider.GetAsync("lgacvs01.cbl");

            structuralContext.UnexpandedSource.Should().NotBeNullOrWhiteSpace();
            byBasename.UnexpandedSource.Should().Be(structuralContext.UnexpandedSource);

            Directory.CreateDirectory(Path.Combine(root, "source", "billing"));
            Directory.CreateDirectory(Path.Combine(root, "source", "claims"));
            await File.WriteAllTextAsync(Path.Combine(root, "source", "billing", "dup.cbl"), "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. DUP.");
            await File.WriteAllTextAsync(Path.Combine(root, "source", "claims", "dup.cbl"), "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. DUP.");
            var providerWithDupes = new StructuralContextProvider(root, "source", fallbackToAi: false);
            (await providerWithDupes.GetAsync("dup.cbl")).UnexpandedSource.Should().BeNull();
            (await providerWithDupes.GetAsync("billing/dup.cbl")).UnexpandedSource.Should().NotBeNullOrWhiteSpace();

            const string java = """
                public class Lgacvs01Service {
                    private int wsResp;
                    public void mainline(Lgcmarea dfhcommarea) {
                        dfhcommarea.setCaReturnCode(80);
                    }
                }
                """;

            var result = ConversionParityValidator.Evaluate(
                "cbl/lgacvs01.cbl", "Lgacvs01Service.java", java, structuralContext, null);

            var dataAxis = result.Axes.Single(a => a.Name == "dataFields");
            dataAxis.Expected.Should().Be(3);
            dataAxis.MatchedInCode.Should().Be(3);
            dataAxis.Excluded.Should().Be(2);
            result.Score.Should().Be(1.0);
        }
        finally
        {
            if (Directory.Exists(root))
                Directory.Delete(root, recursive: true);
        }
    }

    private static StructuralContext BuildSharedCommareaProgramContext(
        int unreferencedCount,
        IEnumerable<string>? extraCopybookFields = null)
    {
        var ctx = new RektContext { Program = "genapp/cbl/lgacvs01.cbl" };
        ctx.Sections.Add(new RektSection
        {
            Name = "MAINLINE",
            Paragraphs = { new RektParagraph { Name = "WRITE-ERROR-MESSAGE" } },
        });
        ctx.CallTargets.Add(new RektCallTarget { TargetProgram = "LGSTSQ" });

        ctx.DataStructure.Add(new RektDataItem { Level = 1, Name = "WS-RESP", SourceSection = "WORKING_STORAGE" });
        ctx.DataStructure.Add(new RektDataItem { Level = 1, Name = "WS-CUSTOMER-LEN", SourceSection = "WORKING_STORAGE" });

        var commarea = new RektDataItem
        {
            Level = 1,
            Name = "DFHCOMMAREA",
            SourceSection = "LINKAGE",
            Children =
            {
                new RektDataItem { Level = 3, Name = "CA-CUSTOMER-NUM", SourceSection = "LINKAGE" },
                new RektDataItem { Level = 3, Name = "CA-RETURN-CODE", SourceSection = "LINKAGE" },
            },
        };

        for (var i = 1; i <= unreferencedCount; i++)
        {
            commarea.Children.Add(new RektDataItem
            {
                Level = 5,
                Name = $"CA-POLICY-UNUSED-{i:D2}",
                SourceSection = "LINKAGE",
            });
        }

        if (extraCopybookFields is not null)
        {
            foreach (var field in extraCopybookFields)
            {
                commarea.Children.Add(new RektDataItem
                {
                    Level = 5,
                    Name = field,
                    SourceSection = "LINKAGE",
                });
            }
        }

        ctx.DataStructure.Add(commarea);

        return new StructuralContext
        {
            Program = "genapp/cbl/lgacvs01.cbl",
            Provenance = StructuralProvenance.RektNative,
            Confidence = 0.95,
            Context = ctx,
            UnexpandedSource = """
                       IDENTIFICATION DIVISION.
                       PROGRAM-ID. LGACVS01.
                       DATA DIVISION.
                       WORKING-STORAGE SECTION.
                       01  WS-RESP               PIC S9(8) COMP.
                       01  WS-CUSTOMER-LEN       PIC S9(4) COMP.
                       LINKAGE SECTION.
                       01  DFHCOMMAREA.
                         COPY LGCMAREA.
                       PROCEDURE DIVISION.
                       MAINLINE SECTION.
                           EXEC CICS WRITE FILE('KSDSCUST')
                                     FROM(CA-CUSTOMER-NUM)
                                     LENGTH(WS-CUSTOMER-LEN)
                                     RIDFLD(CA-CUSTOMER-NUM)
                                     RESP(WS-RESP)
                           END-EXEC.
                           IF WS-RESP NOT = 0
                             MOVE '80' TO CA-RETURN-CODE
                             PERFORM WRITE-ERROR-MESSAGE
                           END-IF.
                           CALL 'LGSTSQ' USING DFHCOMMAREA.
                           GOBACK.
                       WRITE-ERROR-MESSAGE.
                           EXIT.
                """,
        };
    }
}
