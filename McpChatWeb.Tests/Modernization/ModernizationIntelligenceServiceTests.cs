using System.Linq;
using System.Threading.Tasks;
using CobolToQuarkusMigration.Agents.Infrastructure.RektCache;
using McpChatWeb.Services;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace McpChatWeb.Tests.Modernization;

public class ModernizationIntelligenceServiceTests
{
    private static ModernizationIntelligenceService ServiceFor(EstateFixture fixture) =>
        new(new RektEstateReader(NullLogger<RektEstateReader>.Instance, fixture.RepoRoot));

    [Fact]
    public async Task DependencyHealth_CountsEachFidelityBucket()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("FULL.cbl").AddProgram("PART.cbl")
               .AddProgram("DEPS.cbl").AddProgram("BAD.cbl").AddProgram("NONE.cbl");
        await fixture.AddScanEntryAsync("FULL.cbl", RektParseOutcome.Full, RektScanConfidence.High);
        await fixture.AddScanEntryAsync("PART.cbl", RektParseOutcome.StubBacked, RektScanConfidence.Partial);
        await fixture.AddScanEntryAsync("DEPS.cbl", RektParseOutcome.DepsOnly, RektScanConfidence.Low);
        await fixture.AddScanEntryAsync("BAD.cbl", RektParseOutcome.Failed, RektScanConfidence.None);

        var health = await ServiceFor(fixture).GetDependencyHealthAsync();

        Assert.Equal(5, health.TotalPrograms);
        Assert.Equal(1, health.FullFidelityCount);
        Assert.Equal(1, health.PartialFidelityCount);
        Assert.Equal(1, health.DepsOnlyCount);
        Assert.Equal(1, health.FailedCount);
        Assert.Equal(1, health.NotParsedCount);
        Assert.Equal(4, health.ScanCacheBackedCount);
        Assert.Equal(20d, health.CoveragePct, 3);
        // (1*1.0 + 1*0.5 + 1*0.25) / 5 * 100
        Assert.Equal(35d, health.ReadinessScore, 3);
    }

    [Fact]
    public async Task DependencyHealth_ReportsProgramsBlockedByMissingCopybooks()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl").AddProgram("BILLING.cbl").AddProgram("ACCOUNT.cbl");
        fixture.AddMissingCopybooks(
            "CUSTREC\treferenced by: CUSTOMER.cbl, BILLING.cbl\n");

        var health = await ServiceFor(fixture).GetDependencyHealthAsync();

        Assert.Equal(1, health.TotalMissingCopybooks);
        Assert.Equal(2, health.ProgramsBlockedByMissing);
        Assert.Equal(1, health.Programs.Single(p => p.Basename == "CUSTOMER.cbl").MissingCopybookCount);
        Assert.Equal(0, health.Programs.Single(p => p.Basename == "ACCOUNT.cbl").MissingCopybookCount);
    }

    // Preprocessing generates a symbolic map copybook from each *.bms mapset, so the parse
    // reports such programs as Full; counting the map as absent showed them as partial.
    [Fact]
    public async Task DependencyHealth_CopyOfABmsMapsetIsNotAMissingCopybook()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("cobol/MENU.cbl", CopyingProgram("MENU", "MENUMAP"))
               .AddProgram("cobol/ORDER.cbl", CopyingProgram("ORDER", "ORDERREC"))
               .AddJcl("bms/MENUMAP.bms", "MENUMAP  DFHMSD TYPE=MAP,LANG=COBOL\n");
        await fixture.AddScanEntryAsync("MENU.cbl", RektParseOutcome.Full, RektScanConfidence.High);
        await fixture.AddScanEntryAsync("ORDER.cbl", RektParseOutcome.Full, RektScanConfidence.High);

        var health = await ServiceFor(fixture).GetDependencyHealthAsync();

        var menu = health.Programs.Single(p => p.Basename == "MENU.cbl");
        Assert.Equal(0, menu.MissingCopybookCount);
        Assert.Equal("full", menu.ParseFidelity);
        var order = health.Programs.Single(p => p.Basename == "ORDER.cbl");
        Assert.Equal("partial", order.ParseFidelity);
        Assert.Equal("ORDERREC", Assert.Single(health.MissingCopybooks).Copybook);
    }

    private static string CopyingProgram(string programId, string copybook) => $"""
               IDENTIFICATION DIVISION.
               PROGRAM-ID. {programId}.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               COPY {copybook}.
               PROCEDURE DIVISION.
                   STOP RUN.
        """;

    [Fact]
    public async Task Topology_ResolvesCallAndCopyEdges()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl").AddProgram("ACCOUNT.cbl").AddProgram("CUSTREC.cpy");
        fixture.AddDeps("CUSTOMER", "ACCOUNT", "CUSTREC.cpy");

        var topology = await ServiceFor(fixture).GetTopologyAsync();

        Assert.Contains(topology.Edges, e =>
            e.Source == "CUSTOMER.cbl" && e.Target == "ACCOUNT.cbl" && e.Kind == "call");
        Assert.Contains(topology.Edges, e =>
            e.Source == "CUSTOMER.cbl" && e.Target == "CUSTREC.cpy" && e.Kind == "copy");
        Assert.Empty(topology.UnresolvedEdges);
    }

    [Fact]
    public async Task Topology_SurfacesUnresolvedTargetsSeparately()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl");
        fixture.AddDeps("CUSTOMER", "NOSUCHPGM", "GONE.cpy");

        var topology = await ServiceFor(fixture).GetTopologyAsync();

        Assert.Empty(topology.Edges);
        Assert.Equal(2, topology.UnresolvedEdges.Count);
        Assert.Contains(topology.UnresolvedEdges, e => e.Target == "NOSUCHPGM");
    }

    [Fact]
    public async Task ServiceChain_LinksJobsToProgramsAndCopybooks()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl").AddProgram("CUSTREC.cpy");
        fixture.AddDeps("CUSTOMER", "CUSTREC.cpy");
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'NIGHTLY BATCH',CLASS=A
            //STEP010  EXEC PGM=CUSTOMER
            //STEP020  EXEC PGM=IDCAMS
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Equal(1, chain.TotalJobs);
        var job = Assert.Single(chain.Jobs);
        Assert.Equal("NIGHTLY", job.JobName);
        // IDCAMS is an MVS utility, not a migration target.
        Assert.Equal(new[] { "CUSTOMER" }, job.PrimaryPrograms);

        var program = Assert.Single(chain.Programs, p => p.Basename == "CUSTOMER.cbl");
        Assert.Contains("CUSTREC.cpy", program.Copybooks);
        Assert.Contains("NIGHTLY", program.CalledByJobs);
    }

    [Fact]
    public async Task ServiceChain_IncludeUtilities_RetainsSystemPrograms()
    {
        using var fixture = new EstateFixture();
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'NIGHTLY BATCH',CLASS=A
            //STEP020  EXEC PGM=IDCAMS
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: true);

        Assert.Contains("IDCAMS", Assert.Single(chain.Jobs).PrimaryPrograms);
    }

    [Fact]
    public async Task ServiceChain_JobFilter_NarrowsToOneJob()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl").AddProgram("BILLING.cbl");
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'A',CLASS=A
            //STEP010  EXEC PGM=CUSTOMER
            """);
        fixture.AddJcl("jcl/MONTHLY.jcl", """
            //MONTHLY  JOB (ACCT),'B',CLASS=A
            //STEP010  EXEC PGM=BILLING
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync("NIGHTLY", null, includeUtilities: false);

        Assert.Equal("NIGHTLY", Assert.Single(chain.Jobs).JobName);
        Assert.DoesNotContain(chain.Programs, p => p.Basename == "BILLING.cbl");
    }

    [Fact]
    public async Task ServiceChain_Db2BatchStep_LinksProgramNamedInInStreamSystsin()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("PAYRB013.cbl");
        // The EXEC card names the TSO monitor; only SYSTSIN names the workload, so reading
        // the card alone reports a scheduled program as standalone.
        fixture.AddJcl("jcl/NITEJ014.jcl", """
            //NITEJ014 JOB (OPC0,001),'PAYR',CLASS=3
            //PAYRB013 EXEC PGM=IKJEFT01
            //SYSTSIN  DD *
              RUN PROGRAM(PAYRB013) PLAN(PAYRB013)
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Equal(new[] { "PAYRB013" }, Assert.Single(chain.Jobs).PrimaryPrograms);
        Assert.Contains("NITEJ014", Assert.Single(chain.Programs).CalledByJobs);
    }

    [Fact]
    public async Task ServiceChain_ProcStepNamedAfterProgram_LinksWhenSourceExists()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("PAYRB016.cbl");
        fixture.AddJcl("jcl/NITEJ015.jcl", """
            //NITEJ015 JOB (OPC0,001),'PAYR',CLASS=3
            //PAYRB016 EXEC PROC=PAYRP02P,
            //         SSID='DS0E'
            //SORT001  EXEC PROC=EXPRP23P
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Equal(new[] { "PAYRB016" }, Assert.Single(chain.Jobs).PrimaryPrograms);
        // SORT001 matches no source file, so the step is reported rather than inferred away.
        var unresolved = Assert.Single(chain.UnresolvedSteps);
        Assert.Equal("SORT001", unresolved.StepName);
        Assert.Equal("EXPRP23P", unresolved.ProcName);
    }

    [Fact]
    public async Task ServiceChain_UnresolvedSteps_QualifyTheStandaloneVerdict()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("ORPHAN.cbl");
        fixture.AddJcl("jcl/NITEJ001.jcl", """
            //NITEJ001 JOB (OPC0,001),'PAYR',CLASS=3
            //SORT001  EXEC PROC=EXPRP23P
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Empty(Assert.Single(chain.Programs).CalledByJobs);
        Assert.NotNull(chain.Note);
        Assert.Contains("standalone", chain.Note);
    }

    [Fact]
    public async Task ServiceChain_ProcInSource_IsExpandedAndItsProgramLinked()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("PAYCALC.cbl");
        fixture.AddJcl("proclib/PAYPROC.proc", """
            //PAYPROC  PROC
            //CALC     EXEC PGM=PAYCALC
            //SORT     EXEC PGM=SORT
            """);
        fixture.AddJcl("jcl/PAYJOB.jcl", """
            //PAYJOB   JOB (ACCT),'A',CLASS=A
            //RUN      EXEC PAYPROC
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Equal(["PAYCALC"], Assert.Single(chain.Jobs).PrimaryPrograms);
        Assert.Equal(["PAYJOB"], Assert.Single(chain.Programs).CalledByJobs);
        Assert.Empty(chain.UnresolvedSteps);
    }

    [Fact]
    public async Task ServiceChain_StepInsideAProcedure_LinksByItsOwnName()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("PAYCALC.cbl");
        fixture.AddJcl("proclib/OUTER.proc", """
            //OUTER    PROC
            //PAYCALC  EXEC MISSING
            """);
        fixture.AddJcl("jcl/PAYJOB.jcl", """
            //PAYJOB   JOB (ACCT),'A',CLASS=A
            //RUN1     EXEC OUTER
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Equal(["PAYCALC"], Assert.Single(chain.Jobs).PrimaryPrograms);
        Assert.Empty(chain.UnresolvedSteps);
    }

    [Fact]
    public async Task ServiceChain_ProcedureSavedAsJcl_IsNotAJob()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("PAYCALC.cbl");
        fixture.AddJcl("jcl/PAYPROC.jcl", """
            //PAYPROC  PROC
            //CALC     EXEC PGM=PAYCALC
            """);
        fixture.AddJcl("jcl/PAYJOB.jcl", """
            //PAYJOB   JOB (ACCT),'A',CLASS=A
            //RUN      EXEC PAYPROC
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Equal("PAYJOB", Assert.Single(chain.Jobs).JobName);
    }

    [Fact]
    public async Task ServiceChain_CommentedExecCard_IsNotAStep()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl");
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'A',CLASS=A
            //*STEP010 EXEC PGM=CUSTOMER
            //*  RUN PROGRAM(CUSTOMER)
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Empty(Assert.Single(chain.Jobs).PrimaryPrograms);
    }

    [Fact]
    public async Task ServiceChain_DiagramWithinCap_IsNotReportedTruncated()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl");
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'A',CLASS=A
            //STEP010  EXEC PGM=CUSTOMER
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.False(chain.MermaidTruncated);
        Assert.NotEqual(0, chain.MermaidEdgeCount);
    }

    [Fact]
    public async Task ServiceChain_HyphenatedProgramNames_StillLinkJobsToPrograms()
    {
        using var fixture = new EstateFixture();
        // A capture stopping at the hyphen yields CUSTOMER, which matches no program,
        // so every job-to-program edge vanishes without an error being reported.
        fixture.AddProgram("CUSTOMER-INQUIRY.cbl").AddProgram("CUSTOMER-DISPLAY.cbl");
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'A',CLASS=A
            //STEP010  EXEC PGM=CUSTOMER-INQUIRY
            //STEP020  EXEC PGM=CUSTOMER-DISPLAY
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        var job = Assert.Single(chain.Jobs);
        Assert.Equal(new[] { "CUSTOMER-INQUIRY", "CUSTOMER-DISPLAY" }, job.PrimaryPrograms);
        Assert.Contains(
            "NIGHTLY",
            Assert.Single(chain.Programs, p => p.Basename == "CUSTOMER-INQUIRY.cbl").CalledByJobs);
    }

    [Fact]
    public async Task ServiceChain_JobFilter_KeepsProgramsThatJobRuns()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER-INQUIRY.cbl").AddProgram("BILLING.cbl");
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'A',CLASS=A
            //STEP010  EXEC PGM=CUSTOMER-INQUIRY
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync("NIGHTLY", null, includeUtilities: false);

        Assert.Equal("CUSTOMER-INQUIRY.cbl", Assert.Single(chain.Programs).Basename);
    }

    [Fact]
    public async Task ServiceChain_ProgramFilter_KeepsJobsThatRunIt()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER-DISPLAY.cbl");
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'A',CLASS=A
            //STEP010  EXEC PGM=CUSTOMER-DISPLAY
            """);
        fixture.AddJcl("jcl/WEEKEND.jcl", """
            //WEEKEND  JOB (ACCT),'B',CLASS=A
            //STEP010  EXEC PGM=CUSTOMER-DISPLAY
            """);

        var chain = await ServiceFor(fixture)
            .GetServiceChainAsync(null, "CUSTOMER-DISPLAY", includeUtilities: false);

        Assert.Equal(
            new[] { "NIGHTLY", "WEEKEND" },
            chain.Jobs.Select(j => j.JobName).OrderBy(n => n).ToArray());
        Assert.Equal("CUSTOMER-DISPLAY.cbl", Assert.Single(chain.Programs).Basename);
    }

    [Fact]
    public async Task ServiceChain_JobAndProgramFilter_ThatDisagree_ReturnNothing()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER-INQUIRY.cbl").AddProgram("CUSTOMER-DISPLAY.cbl");
        fixture.AddJcl("jcl/WEEKEND.jcl", """
            //WEEKEND  JOB (ACCT),'B',CLASS=A
            //STEP010  EXEC PGM=CUSTOMER-DISPLAY
            """);

        // WEEKEND never runs CUSTOMER-INQUIRY, so returning it would imply a
        // schedule relationship that does not exist.
        var chain = await ServiceFor(fixture)
            .GetServiceChainAsync("WEEKEND", "CUSTOMER-INQUIRY", includeUtilities: false);

        Assert.Empty(chain.Jobs);
        Assert.Empty(chain.Programs);
    }

    [Fact]
    public async Task ServiceChain_EmptyEstate_ReturnsNoteNotFailure()
    {
        using var fixture = new EstateFixture();

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        Assert.Equal(0, chain.TotalJobs);
        Assert.NotNull(chain.Note);
    }

    [Fact]
    public async Task Flow_UnknownProgram_ReportsNoteWithoutThrowing()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl");

        var flow = await ServiceFor(fixture).GetProgramFlowAsync("NOSUCH.cbl");

        Assert.NotNull(flow.Note);
        Assert.False(flow.HasFlowAst);
    }

    [Fact]
    public async Task Flow_ResolvesByBasenameAndRelativePath()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("billing/CUSTOMER.cbl");
        fixture.AddFacts("billing/CUSTOMER.cbl", confidence: 3);

        var service = ServiceFor(fixture);
        var byPath = await service.GetProgramFlowAsync("billing/CUSTOMER.cbl");
        var byBasename = await service.GetProgramFlowAsync("CUSTOMER.cbl");

        Assert.Equal("CUSTOMER.cbl", byPath.Basename);
        Assert.Equal(byPath.RelativePath, byBasename.RelativePath);
    }

    // Dependency Health flags shared basenames as ambiguous and the UI answers by sending
    // the exact relative path, so an exact path must win outright instead of re-matching
    // every sibling by stem and reporting the ambiguity straight back.
    [Fact]
    public async Task Flow_ExactRelativePathWinsOverSiblingSharingBasename()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("billing/CUSTOMER.cbl");
        fixture.AddProgram("legacy/CUSTOMER.cbl");

        var flow = await ServiceFor(fixture).GetProgramFlowAsync("billing/CUSTOMER.cbl");

        Assert.Equal("billing/CUSTOMER.cbl", flow.RelativePath);
        Assert.Empty(flow.Candidates);
    }

    [Fact]
    public async Task ServiceChain_IgnoresExecPgmInJclCommentsAndInstreamData()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl").AddProgram("GHOSTPGM.cbl");
        fixture.AddJcl("jcl/NIGHTLY.jcl", """
            //NIGHTLY  JOB (ACCT),'NIGHTLY BATCH',CLASS=A
            //* STEP005 EXEC PGM=GHOSTPGM
            //*  decommissioned: EXEC PGM=GHOSTPGM
            //STEP010  EXEC PGM=CUSTOMER
            //SYSIN    DD *
              EXEC PGM=GHOSTPGM
            /*
            """);

        var chain = await ServiceFor(fixture).GetServiceChainAsync(null, null, includeUtilities: false);

        var job = Assert.Single(chain.Jobs);
        Assert.Equal(new[] { "CUSTOMER" }, job.PrimaryPrograms);
    }

    [Fact]
    public async Task DependencyHealth_AmbiguousBasenameDoesNotShareFlatArtifacts()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("billing/CUSTOMER.cbl");
        fixture.AddProgram("legacy/CUSTOMER.cbl");
        // A pre-v2 flat artifact cannot say which of the two produced it.
        fixture.AddDeps("CUSTOMER", "CUSTREC.cpy");
        fixture.AddReportDirectory("CUSTOMER");

        var health = await ServiceFor(fixture).GetDependencyHealthAsync();

        var rows = health.Programs.Where(p => p.Basename == "CUSTOMER.cbl").ToList();
        Assert.Equal(2, rows.Count);
        Assert.All(rows, r => Assert.True(r.AmbiguousBasename));
        Assert.All(rows, r => Assert.False(r.HasReport));
        Assert.All(rows, r => Assert.False(r.HasDepsOnly));
    }

    [Fact]
    public async Task Flow_ReturnsParagraphsSectionsPerformEdgesAndSql()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl");
        fixture.AddFlowAst("CUSTOMER");

        var flow = await ServiceFor(fixture).GetProgramFlowAsync("CUSTOMER.cbl");

        Assert.Equal(2, flow.ParagraphCount);
        Assert.True(flow.HasFlowAst);
        var section = Assert.Single(flow.Sections);
        Assert.Equal("MAIN-SECTION", section.Name);
        Assert.Equal(2, section.Paragraphs.Count);

        var edge = Assert.Single(flow.PerformEdges);
        Assert.Equal("MAIN-SECTION", edge.From);
        Assert.Equal("READ-PARA", edge.To);

        var sql = Assert.Single(flow.SqlStatements);
        Assert.Equal("SELECT", sql.Operation);
        Assert.Contains("CUSTOMER_TBL", sql.Tables);
    }

    // The scan records the referring program by source-relative path while the rest of the
    // estate carries the basename, so a list that matches only one identity reports every
    // program as healthy however many copybooks are absent.
    [Fact]
    public async Task ProgramList_CountsMissingCopybooksRecordedAgainstASourceRelativePath()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("LEGACY/SRC/CUSTOMER.cbl").AddProgram("LEGACY/SRC/ACCOUNT.cbl");
        fixture.AddMissingCopybooks(
            "CUSTREC\treferenced by: LEGACY/SRC/CUSTOMER.cbl\n");

        var list = await ServiceFor(fixture).GetProgramListAsync();

        Assert.Equal(1, list.Programs.Single(p => p.Basename == "CUSTOMER.cbl").MissingCopybookCount);
        Assert.Equal(0, list.Programs.Single(p => p.Basename == "ACCOUNT.cbl").MissingCopybookCount);
    }

    // smojol only degrades its outcome when a placeholder was synthesised for the absent COPY
    // target. Where none was, a full-parse label survives on a program missing a whole data
    // structure — a clean bill of health for the case most likely to produce wrong code.
    [Fact]
    public async Task AProgramMissingACopybookIsNeverReportedAsFullyParsed()
    {
        using var fixture = new EstateFixture();
        fixture.AddProgram("CUSTOMER.cbl").AddProgram("ACCOUNT.cbl");
        await fixture.AddScanEntryAsync("CUSTOMER.cbl", RektParseOutcome.Full, RektScanConfidence.High);
        await fixture.AddScanEntryAsync("ACCOUNT.cbl", RektParseOutcome.Full, RektScanConfidence.High);
        fixture.AddMissingCopybooks("CUSTREC\treferenced by: CUSTOMER.cbl\n");

        var service = ServiceFor(fixture);
        var health = await service.GetDependencyHealthAsync();
        var list = await service.GetProgramListAsync();

        Assert.Equal("partial", health.Programs.Single(p => p.Basename == "CUSTOMER.cbl").ParseFidelity);
        Assert.Equal("full", health.Programs.Single(p => p.Basename == "ACCOUNT.cbl").ParseFidelity);
        Assert.Equal("partial", list.Programs.Single(p => p.Basename == "CUSTOMER.cbl").ParseFidelity);

        // The headline is counted from the rows, so it cannot disagree with the table.
        Assert.Equal(1, health.FullFidelityCount);
        Assert.Equal(1, health.PartialFidelityCount);
    }
}
