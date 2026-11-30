using System.Security.Cryptography;
using System.Text.RegularExpressions;
using System.Text.Json.Nodes;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Doctor;

// Drives doctor.sh rekt-parse with the real Starforge parser and evidence writer.
public sealed class DoctorRektDependencyExportTests : IDisposable
{
    private static readonly string[] Kinds = ["COPY", "CALL", "EXEC_CICS", "EXEC_SQL", "FILE_IO"];
    private const string Relative = "estate/PROG.cbl";

    private readonly DoctorFixture _doctor = new();
    private readonly string _program;

    public DoctorRektDependencyExportTests()
    {
        _program = Write(Relative, "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. PROG.\n"
            + "       DATA DIVISION.\n       WORKING-STORAGE SECTION.\n       COPY REAL.\n"
            + "       PROCEDURE DIVISION.\n           CALL 'SUBPROG'.\n           GOBACK.\n");
        Write("estate/copy/REAL.cpy", "       01 REAL-FIELD PIC X.\n");
        var staleExport = Path.Join(Root, "output", Relative + "-deps.json");
        Directory.CreateDirectory(Path.GetDirectoryName(staleExport)!);
        File.WriteAllText(staleExport, """
            {"callTarget": {"name": "PROG.cbl", "programReferenceType": "STATIC"},
             "dependencies": [{"name": "REAL.cpy"}, {"callTarget": {"name": "SUBPROG"}, "dependencies": []}]}
            """);
    }

    private string _lastStdOut = "";

    public void Dispose() => _doctor.Dispose();

    private string Root => _doctor.Root;
    private string Source => Path.Join(Root, "source");
    private string RektOutput => Path.Join(Root, "output", "rekt");

    [Theory]
    [InlineData("", null, "unset")]
    [InlineData("/configured/input", null, "/configured/input")]
    [InlineData("/configured/input", "/shell/input", "/shell/input")]
    [InlineData("/configured/input", "", "")]
    public void DependencyInputs_PersistFromLocalConfig_WithoutOverridingExplicitShellValues(
        string configured, string? shellOverride, string expected)
    {
        var settings = DoctorScript.Split("# Optional dependency inputs preserve an explicitly empty shell override.\n", 2)[1]
            .Split("# A moved port", 2)[0];
        var env = DoctorFixture.ScrubbedEnvironment();
        env["CONFIGURED_INPUT"] = configured;
        if (shellOverride is not null)
            foreach (var key in new[] { "REKT_CICS_RESOURCE_DEFINITIONS", "REKT_DEPENDENCY_PROFILE", "REKT_SQL_DECLARATIONS" })
                env[key] = shellOverride;

        var output = Bash(env, "read_local_config_value() { printf \"%s\" \"$CONFIGURED_INPUT\"; }\n" + settings
            + "\nbash -c 'printf \"%s\\n\" \"${REKT_CICS_RESOURCE_DEFINITIONS-unset}\" \"${REKT_DEPENDENCY_PROFILE-unset}\" \"${REKT_SQL_DECLARATIONS-unset}\"'");

        output.Should().Equal(expected, expected, expected);
    }

    [Fact]
    public void EstateProfile_ReplacesConfiguredProfileOnlyForThatEstate()
    {
        var function = Between("rekt_dependency_profile_for() {", "\nrekt_source_programs() {");
        var profile = Path.Join(Root, "contracts/estates/carddemo.json");
        Directory.CreateDirectory(Path.GetDirectoryName(profile)!);
        File.WriteAllText(profile, "{}");
        var env = DoctorFixture.ScrubbedEnvironment();
        env["REPO_ROOT"] = DoctorFixture.Posix(Root);
        env["REKT_CONTRACTS_DIR"] = DoctorFixture.Posix(Path.Join(Root, "contracts"));
        env["REKT_DEPENDENCY_PROFILE"] = "/configured.json";

        var output = Bash(env, function + "\nfor estate in carddemo bank-of-z .all; do rekt_dependency_profile_for \"$estate\"; done"
            + "\nfor name in carddemo .root cbl; do _REKT_SINGLE_ESTATE_NAME=$name rekt_dependency_profile_for .all; done");

        output.Should().Equal(DoctorFixture.Posix(profile), "/configured.json", "/configured.json",
            DoctorFixture.Posix(profile), "/configured.json", "/configured.json");
    }

    [Fact]
    public void EstateCicsResources_UseItsOwnCsdFiles_UnlessConfiguredInsideTheEstate()
    {
        var function = Between("rekt_cics_resources_for() {", "\nrekt_source_programs() {");
        foreach (var path in new[] { "source/carddemo/csd/CARDDEMO.CSD", "source/carddemo/app-mq/csd/MQ.csd",
                     "source/carddemo/.preprocessed/OLD.csd", "source/bank-of-z/cics/defs.yaml" })
        {
            Directory.CreateDirectory(Path.GetDirectoryName(Path.Join(Root, path))!);
            File.WriteAllText(Path.Join(Root, path), "");
        }
        Directory.CreateDirectory(Path.Join(Root, "source/other-estate"));
        var env = DoctorFixture.ScrubbedEnvironment();
        env["REPO_ROOT"] = DoctorFixture.Posix(Root);
        env["REKT_CICS_RESOURCE_DEFINITIONS"] = "/source/bank-of-z/cics/defs.yaml";

        var output = Bash(env, function + "\nfor estate in carddemo bank-of-z other-estate .root; do rekt_cics_resources_for \"$estate\"; done");

        output.Should().Equal("/source/carddemo/app-mq/csd/MQ.csd:/source/carddemo/csd/CARDDEMO.CSD",
            "/source/bank-of-z/cics/defs.yaml", "/source/bank-of-z/cics/defs.yaml", "/source/bank-of-z/cics/defs.yaml");
    }

    [Fact]
    public void EstateCicsResources_FindResourceDefinitionYaml_AlsoForASingleEstate()
    {
        var function = Between("rekt_cics_resources_for() {", "\nrekt_source_programs() {");
        void Write(string path, string text)
        {
            Directory.CreateDirectory(Path.GetDirectoryName(Path.Join(Root, path))!);
            File.WriteAllText(Path.Join(Root, path), text);
        }

        Write("source/bank-of-z/cics/bank-defs.yaml", "# schema\nresourceDefinitions:\n  - program:\n      name: P1\n");
        Write("source/bank-of-z/cics/other.yml", "jobs:\n  resourceDefinitions: no\n");
        Write("source/bank-of-z/.preprocessed/old.yaml", "resourceDefinitions:\n");
        Write("source/bank-of-z/csd/REGION.csd", "");
        var env = DoctorFixture.ScrubbedEnvironment();
        env["REPO_ROOT"] = DoctorFixture.Posix(Root);

        var output = Bash(env, function + "\nfor estate in bank-of-z .all .root; do echo \"[$(rekt_cics_resources_for \"$estate\")]\"; done");

        output.Should().Equal("[/source/bank-of-z/cics/bank-defs.yaml:/source/bank-of-z/csd/REGION.csd]",
            "[/source/bank-of-z/cics/bank-defs.yaml:/source/bank-of-z/csd/REGION.csd]", "[]");
    }

    [Theory]
    [InlineData(null, null, true, "{dir}/ibm-platform-services-v1.json", "{dir}/cics-terminal-and-bms-v1.json")]
    [InlineData(null, null, false, "unset", "unset")]
    [InlineData("/configured.json", null, true, "/configured.json", "/configured.json")]
    [InlineData(null, "none", true, "", "")]
    [InlineData(null, "", true, "", "")]
    public void BuiltInPlatformKnowledge_IsOnByDefault_AndSettingsOnlyOverrideIt(
        string? configured, string? shellOverride, bool shipped, string expectedProfile, string expectedContracts)
    {
        var settings = DoctorScript.Split("# Optional dependency inputs preserve an explicitly empty shell override.\n", 2)[1]
            .Split("# A moved port", 2)[0];
        var contracts = Path.Join(Root, "contracts");
        Directory.CreateDirectory(contracts);
        if (shipped)
            foreach (var name in new[] { "ibm-platform-services-v1.json", "cics-terminal-and-bms-v1.json" })
                File.WriteAllText(Path.Join(contracts, name), "{}");
        var env = DoctorFixture.ScrubbedEnvironment();
        env["REKT_CONTRACTS_DIR"] = DoctorFixture.Posix(contracts);
        env["CONFIGURED_INPUT"] = configured ?? "";
        if (shellOverride is not null)
            foreach (var key in new[] { "REKT_DEPENDENCY_PROFILE", "REKT_PLATFORM_CONTRACTS" })
                env[key] = shellOverride;

        var output = Bash(env, "read_local_config_value() { printf \"%s\" \"$CONFIGURED_INPUT\"; }\n" + settings
            + "\nbash -c 'printf \"%s\\n\" \"${REKT_DEPENDENCY_PROFILE-unset}\" \"${REKT_PLATFORM_CONTRACTS-unset}\"'");

        var dir = DoctorFixture.Posix(contracts);
        output.Should().Equal(expectedProfile.Replace("{dir}", dir), expectedContracts.Replace("{dir}", dir));
    }

    [Fact]
    public void EstateSqlDeclarations_AreFoundInDeclarationFilesOnly_UnlessConfigured()
    {
        var function = Between("rekt_sql_declarations_for() {", "\nrekt_source_programs() {");
        void Write(string path, string text)
        {
            Directory.CreateDirectory(Path.GetDirectoryName(Path.Join(Root, path))!);
            File.WriteAllText(Path.Join(Root, path), text);
        }

        const string declare = "           EXEC SQL DECLARE ACCOUNT TABLE\n             ( ID CHAR(8) NOT NULL ) END-EXEC.\n";
        Write("source/bank-of-z/db2/ACCDB2.cpy", declare);
        Write("source/bank-of-z/db2/dclgen/CUSTDB2.dcl", declare.Replace("ACCOUNT", "CUSTOMER").ToLowerInvariant());
        Write("source/bank-of-z/cobol/INLINE.cbl", "       WORKING-STORAGE SECTION.\n" + declare + "       PROCEDURE DIVISION.\n");
        Write("source/bank-of-z/copy/CURSOR.cpy", "           EXEC SQL DECLARE C1 CURSOR FOR SELECT 1 END-EXEC.\n");
        Write("source/bank-of-z/.preprocessed/ACCDB2.cpy", declare);
        Write("source/bank-of-z/ddl/ORDERS.ddl", "create table orders (id int);\n");
        Write("source/bank-of-z/jcl/DB2CRE.jcl", "//SYSIN DD *\n  CREATE   TABLE <DBID>.policy\n   ( id INT );\n/*\n");
        Write("source/bank-of-z/jcl/SPACE.jcl", "//SYSIN DD *\n  CREATE TABLESPACE TS1 IN DB1;\n/*\n");
        Write("source/bank-of-z/cobol/MAKER.cbl", "           EXEC SQL CREATE TABLE T (A INT) END-EXEC.\n       PROCEDURE DIVISION.\n");
        Write("source/other/copy/PLAIN.cpy", "       01 X PIC X.\n");
        var env = DoctorFixture.ScrubbedEnvironment();
        env["REPO_ROOT"] = DoctorFixture.Posix(Root);
        const string each = "\nfor estate in bank-of-z other .all .root missing; do echo \"[$(rekt_sql_declarations_for \"$estate\")]\"; done";
        const string found = "[/source/bank-of-z/db2/ACCDB2.cpy:/source/bank-of-z/db2/dclgen/CUSTDB2.dcl"
            + ":/source/bank-of-z/ddl/ORDERS.ddl:/source/bank-of-z/jcl/DB2CRE.jcl]";

        Bash(env, function + each).Should().Equal(found, "[]", found, "[]", "[]");

        env["REKT_SQL_DECLARATIONS"] = "/source/bank-of-z/db2/ACCDB2.cpy";
        Bash(env, function + each).Should().AllBe("[/source/bank-of-z/db2/ACCDB2.cpy]");
        env["REKT_SQL_DECLARATIONS"] = "none";
        Bash(env, function + each).Should().AllBe("[]");
    }

    [Fact]
    public void EstateProfiles_CarryEveryBuiltInIbmServiceAndSuppliedQueue_BecauseTheyReplaceTheBuiltInProfile()
    {
        var contracts = Path.Join(DoctorFixture.RepoRoot, "contracts");
        var profile = JsonNode.Parse(File.ReadAllText(Path.Join(contracts, "ibm-platform-services-v1.json")))!;
        var builtIn = profile["runtimeContracts"]!.AsObject();
        var queues = profile["cicsSuppliedTdQueues"]!;
        queues.AsObject().Should().NotBeEmpty();
        builtIn.Select(entry => entry.Value!["kind"]!.GetValue<string>()).Should().AllBe("documented-platform-service");
        var estates = Directory.GetFiles(Path.Join(contracts, "estates"), "*.json");
        estates.Should().NotBeEmpty();

        foreach (var file in estates)
        {
            var document = JsonNode.Parse(File.ReadAllText(file))!;
            JsonNode.DeepEquals(document["cicsSuppliedTdQueues"], queues)
                .Should().BeTrue($"{Path.GetFileName(file)} must carry the built-in CICS-supplied TD queues unchanged");
            var own = document["runtimeContracts"]!.AsObject();
            foreach (var (name, contract) in builtIn)
                JsonNode.DeepEquals(own[name], contract).Should().BeTrue($"{Path.GetFileName(file)} must carry built-in {name} unchanged");
            own.Where(entry => entry.Value!["kind"]!.GetValue<string>() == "documented-platform-service")
                .Select(entry => entry.Key).Should().BeSubsetOf(builtIn.Select(entry => entry.Key),
                    $"{Path.GetFileName(file)} documents an IBM service the built-in profile lacks; add it there too");
        }
    }

    [Fact]
    public void EstateInputs_SummaryLine_SaysWhatWasFoundAndWhatCameFromSettings()
    {
        var functions = Between("rekt_dependency_profile_for() {", "\nrekt_source_programs() {");
        void Write(string path, string text)
        {
            Directory.CreateDirectory(Path.GetDirectoryName(Path.Join(Root, path))!);
            File.WriteAllText(Path.Join(Root, path), text);
        }

        var contracts = Path.Join(Root, "contracts");
        Write("contracts/estates/bank-of-z.json", "{}");
        Write("source/bank-of-z/cics/defs.yaml", "resourceDefinitions:\n");
        Write("source/bank-of-z/copy/ACCDB2.cpy", "           EXEC SQL DECLARE ACCOUNT TABLE ( ID CHAR(8) ) END-EXEC.\n");
        Write("source/bank-of-z/jcl/DEFVSAM.jcl", "//S1 EXEC PGM=IDCAMS\n");
        Directory.CreateDirectory(Path.Join(Root, "source/plain"));
        var env = DoctorFixture.ScrubbedEnvironment();
        env["REPO_ROOT"] = DoctorFixture.Posix(Root);
        env["REKT_CONTRACTS_DIR"] = DoctorFixture.Posix(contracts);
        env["REKT_DEPENDENCY_PROFILE"] = DoctorFixture.Posix(Path.Join(contracts, "ibm-platform-services-v1.json"));
        env["REKT_PLATFORM_CONTRACTS"] = DoctorFixture.Posix(Path.Join(contracts, "cics-terminal-and-bms-v1.json"));

        Bash(env, "BLUE=; NC=\n" + functions + "\nrekt_print_estate_inputs bank-of-z; rekt_print_estate_inputs plain").Should().Equal(
            "  [bank-of-z] Found: CICS definitions: 1 file(s) · Db2 declarations: 1 file(s) · VSAM (IDCAMS JCL): 1 file(s) · IBM services: estate (bank-of-z.json) · DFHAID/DFHBMSCA: built-in",
            "  [plain] Found: CICS definitions: none · Db2 declarations: none · VSAM (IDCAMS JCL): none · IBM services: built-in · DFHAID/DFHBMSCA: built-in");

        env["REKT_SQL_DECLARATIONS"] = "none";
        env["REKT_DEPENDENCY_PROFILE"] = "/elsewhere/site.json";
        env["REKT_PLATFORM_CONTRACTS"] = "";
        Bash(env, "BLUE=; NC=\n" + functions + "\nrekt_print_estate_inputs plain").Should().Equal(
            "  [plain] Found: CICS definitions: none · Db2 declarations: none (setting) · VSAM (IDCAMS JCL): none · IBM services: setting (site.json) · DFHAID/DFHBMSCA: off");
    }

    [Fact]
    public void Doctor_ExportsDependenciesWithStarforge_AndKeepsTheOldReportAsPrevious()
    {
        var (current, exports) = RunDoctor();

        exports.Should().ContainSingle();
        current["exportExitCode"]!.GetValue<int>().Should().Be(0);
        current["unresolvedDiagnostics"]!.AsArray().Should().BeEmpty();
        Coverage(current).Should().Equal(Kinds.ToDictionary(kind => kind, _ => "complete"));
        _doctor.Calls("docker").Should().NotContain(call => call.Count > 0 && call[0] == "exec");
    }

    [Fact]
    public void Doctor_UsesExplicitPrebuiltCliForFactExtractionAndPruning()
    {
        var assembly = Path.Join(Root, "build output/CobolToQuarkusMigration.dll");

        RunDoctor(factsCli: assembly);

        var dotnetCalls = _doctor.Calls("dotnet");
        var facts = dotnetCalls.Where(call => call.Contains("program-facts")).ToList();
        facts.Should().HaveCount(2, "{0}", string.Join(" | ", dotnetCalls.Select(call => string.Join(' ', call))));
        facts.Select(call => call[2]).Should().BeEquivalentTo("extract", "prune-orphans");
        facts.Should().OnlyContain(call => call[0] == assembly && call[1] == "program-facts");
    }

    [Fact]
    public void Doctor_ForwardsExplicitCicsResourcePathsAsHostPathsToTheDependencyExport()
    {
        Write("region one/resources.yaml", "resourceDefinitions:\n");
        Write("region-two/resources.yaml", "resourceDefinitions:\n");

        var (current, exports) = RunDoctor(cicsDefinitions: "/source/region one/resources.yaml:/source/region-two/resources.yaml");

        current["exportExitCode"]!.GetValue<int>().Should().Be(0);
        AllAfter(exports.Should().ContainSingle().Which, "--cics-definitions").Should().SatisfyRespectively(
            first => DoctorFixture.ShouldBeSamePath(first, Path.Join(Source, "region one/resources.yaml")),
            second => DoctorFixture.ShouldBeSamePath(second, Path.Join(Source, "region-two/resources.yaml")));
    }

    // Git Bash converts each path argument alone; a ':'-joined list reached the parser as one broken path (exit 2).
    [Fact]
    public void Doctor_PassesEachFoundDefinitionFileSeparately_AndBindsEveryDb2Declaration()
    {
        Write(Relative, Program("PROG", "           EXEC SQL DELETE FROM ACCOUNT WHERE ID = :WS-ID END-EXEC.\n"
            + "           EXEC SQL DELETE FROM CUSTOMER WHERE ID = :WS-ID END-EXEC.\n")
            .Replace("WORKING-STORAGE SECTION.\n", "WORKING-STORAGE SECTION.\n       01 WS-ID PIC X(8).\n"));
        var declarations = new[] { "ACCOUNT", "CUSTOMER" }.Select(table => Write($"estate/db2/{table}.cpy",
            $"           EXEC SQL DECLARE {table} TABLE\n           ( ID CHAR(8) NOT NULL )\n           END-EXEC.\n")).ToList();
        var catalogs = new[] { "a", "b" }.Select(name => Write($"estate/cics/{name}.yaml", "resourceDefinitions:\n")).ToList();
        var jobs = new[] { "DEFA", "DEFB" }.Select(name => Write($"estate/jcl/{name}.jcl",
            $"//{name} JOB\n//S1 EXEC PGM=IDCAMS\n//SYSIN DD *\n  DEFINE CLUSTER (NAME(TEST.{name}) RECORDSIZE(80 80))\n/*\n")).ToList();

        var (current, exports) = RunDoctor(callee: false);

        current["exportExitCode"]!.GetValue<int>().Should().Be(0, File.ReadAllText(Path.Join(RektOutput, Relative + ".parse.log")));
        var export = exports.Should().ContainSingle().Which;
        foreach (var (flag, files) in new[] { ("--sql-declarations", declarations), ("--cics-definitions", catalogs), ("--vsam-definitions", jobs) })
            AllAfter(export, flag).Should().SatisfyRespectively(
                first => DoctorFixture.ShouldBeSamePath(first, files[0]),
                second => DoctorFixture.ShouldBeSamePath(second, files[1]));
        current["coverage"]!["EXEC_SQL"]!.GetValue<string>().Should().Be("complete");
        var bound = current["definitions"]!.AsArray().Select(item => item!.AsObject())
            .Where(item => item["kind"]!.GetValue<string>() == "SQL_DECLARATION").ToList();
        bound.Select(item => item["name"]!.GetValue<string>()).Should().BeEquivalentTo("ACCOUNT", "CUSTOMER");
        foreach (var item in bound)
            DoctorFixture.ShouldBeSamePath(item["path"]!.GetValue<string>(),
                DoctorFixture.RealPath(declarations.Single(path => path.Contains(item["name"]!.GetValue<string>(), StringComparison.Ordinal))));
    }

    [Fact]
    public void Doctor_BindsADb2TableDeclaredOnlyByCreateTableInJcl()
    {
        Write(Relative, Program("PROG", "           EXEC SQL DELETE FROM ACCOUNT WHERE ID = :WS-ID END-EXEC.\n")
            .Replace("WORKING-STORAGE SECTION.\n", "WORKING-STORAGE SECTION.\n       01 WS-ID PIC X(8).\n"));
        var job = Write("estate/jcl/DB2CRE.jcl", "//DB2CRE JOB\n//S1 EXEC PGM=IKJEFT01\n//SYSIN DD *\n"
            + "  CREATE TABLE <DBID>.account\n   ( id CHAR(8) NOT NULL WITH DEFAULT, PRIMARY KEY (id) ) IN <DBID>.TS1 ;\n/*\n");

        var (current, exports) = RunDoctor(callee: false);

        current["exportExitCode"]!.GetValue<int>().Should().Be(0, File.ReadAllText(Path.Join(RektOutput, Relative + ".parse.log")));
        DoctorFixture.ShouldBeSamePath(DoctorFixture.After(exports.Should().ContainSingle().Which, "--sql-declarations"), job);
        current["coverage"]!["EXEC_SQL"]!.GetValue<string>().Should().Be("complete");
        var bound = current["definitions"]!.AsArray().Select(item => item!.AsObject())
            .Should().ContainSingle(item => item["kind"]!.GetValue<string>() == "SQL_DECLARATION").Which;
        bound["name"]!.GetValue<string>().Should().Be("ACCOUNT");
        DoctorFixture.ShouldBeSamePath(bound["path"]!.GetValue<string>(), DoctorFixture.RealPath(job));
    }

    [Fact]
    public void Doctor_SingleEstate_FindsItsIdcamsJcl_AndNamesItsProfileAndCommareaClosureAfterItsFolder()
    {
        var job = Write("estate/jcl/DEFVSAM.jcl", "//DEFVSAM JOB\n//S1 EXEC PGM=IDCAMS\n//SYSIN DD *\n  DEFINE CLUSTER (NAME(TEST.KSDS) RECORDSIZE(80 80))\n/*\n");
        _doctor.AddCheckoutFile("contracts/estates/carddemo.json");
        var profile = Path.Join(Root, "contracts/estates/estate.json");
        File.Copy(Path.Join(Root, "contracts/estates/carddemo.json"), profile);

        var (current, exports) = RunDoctor(callee: false, otherEstate: false);

        current["exportExitCode"]!.GetValue<int>().Should().Be(0, File.ReadAllText(Path.Join(RektOutput, Relative + ".parse.log")));
        Regex.Replace(_lastStdOut, @"\x1b\[[0-9;]*m", "").Should().Contain("[.all] Found:")
            .And.Contain("VSAM (IDCAMS JCL): 1 file(s) · IBM services: estate (estate.json)");
        var export = exports.Should().ContainSingle().Which;
        DoctorFixture.ShouldBeSamePath(DoctorFixture.After(export, "--vsam-definitions"), job);
        DoctorFixture.ShouldBeSamePath(DoctorFixture.After(export, "--profile"), profile);
        DoctorFixture.After(_doctor.Calls("dotnet").Should().ContainSingle(call => call.Contains("commarea-closure")).Which, "--estate")
            .Should().Be("estate");
        File.Exists(Path.Join(RektOutput, "estate", ".commarea-closure.json")).Should().BeTrue("the evidence writer reads the closure under the program's folder");
    }

    private static List<string> AllAfter(IReadOnlyList<string> args, string flag) =>
        args.Select((arg, index) => (arg, index)).Where(pair => pair.arg == flag && pair.index + 1 < args.Count)
            .Select(pair => args[pair.index + 1]).ToList();

    [Fact]
    public void FilteredNativeProgress_CountsSelectedProgramsNotDependencySearchContext()
    {
        RunDoctor(callee: true);

        var manifest = Directory.GetDirectories(Path.Join(Root, "output/rekt-scans"))
            .Select(dir => Path.Join(dir, "scan.json")).Where(File.Exists).Should().ContainSingle().Which;
        var activity = JsonNode.Parse(File.ReadAllText(manifest))!;
        activity["expectedPrograms"]!.GetValue<int>().Should().Be(1);
        activity["programs"]!.AsArray().Select(row => row!["relativePath"]!.GetValue<string>()).Should().Equal(Relative);
        File.Exists(Path.Join(Source, "estate/SUBPROG.cbl")).Should().BeTrue();
        File.Exists(Path.Join(Source, "other/PROG.cbl")).Should().BeTrue();
    }

    [Fact]
    public void Doctor_SingleProgramFolder_ResolvesCopybooksFromSiblingFolders()
    {
        // A source/cbl + source/cpy layout: programs sit in one folder, so all of source/ is one estate.
        Directory.Delete(Path.Join(Source, "estate/copy"), recursive: true);
        Write("cpy/REAL.cpy", "       01 REAL-FIELD PIC X.\n");

        var (current, _) = RunDoctor(callee: true, otherEstate: false);

        current["unresolvedDiagnostics"]!.AsArray().Should().BeEmpty();
        Coverage(current).Should().Equal(Kinds.ToDictionary(kind => kind, _ => "complete"));
        // The fixture leaves a .previous backup; that is not a degraded parse.
        _lastStdOut.Should().NotContain("reduced fidelity");
    }

    [Fact]
    public void Doctor_PrintsOneResultLinePerProgramWithStages()
    {
        RunDoctor();

        var output = Regex.Replace(_lastStdOut, @"\x1b\[[0-9;]*m", "");
        output.Should().NotContain("Parsing " + Relative);
        output.Should().MatchRegex(@"\n  ✅ Full  estate/PROG\.cbl  \d+s · AST ✓ CFG ✓ data ✓  \[1/1\]\n");
        output.Should().Contain("⋯ parsing " + Relative);
        output.Should().Contain("▶ Parse programs (1)").And.MatchRegex(@"✓ Parse programs \(1\) · \d+s");
    }

    [Fact]
    public void ProgramLine_ShowsCommareaPendingInsteadOfPartial_OnlyWhenTheClosurePassWillRecheckIt()
    {
        var function = Between("rekt_duration() {", "\n# Runs one program and prints its block");
        var env = DoctorFixture.ScrubbedEnvironment();
        env["REPO_ROOT"] = DoctorFixture.Posix(Root);
        Directory.CreateDirectory(Path.Join(Root, "progress"));
        File.WriteAllText(Path.Join(Root, "pending.status"), "Partial\tPROG.cbl\n");
        File.WriteAllText(Path.Join(Root, "pending.closure-pending"), "");
        File.WriteAllText(Path.Join(Root, "partial.status"), "Partial\tPROG.cbl\n");

        var output = Bash(env, function + "\n_REKT_STAGE_START=$(date +%s)\n"
            + "rekt_program_line pending PROG.cbl \"$_REKT_STAGE_START\" progress 1\n"
            + "rekt_program_line partial PROG.cbl \"$_REKT_STAGE_START\" progress 1");

        output.Select(line => Regex.Replace(line, @"\x1b\[[0-9;]*m|\\033\[[0-9;]*m", "")).Should().SatisfyRespectively(
            pending => pending.Should().StartWith("  ⏳ COMMAREA pending  PROG.cbl"),
            partial => partial.Should().StartWith("  ⚠️  Partial  PROG.cbl"));
    }

    [Fact]
    public void Doctor_RektVerbose_SaysWhichProgramIsExported()
    {
        RunDoctor(verbose: true);

        _lastStdOut.Should().Contain("Exporting dependencies (Starforge): " + Relative);
    }

    [Fact]
    public void Doctor_DependencyView_ResolvesGenuineSiblingWithoutChangingRootIdentity()
    {
        var (current, _) = RunDoctor(callee: true);

        current["unresolvedDiagnostics"]!.AsArray().Should().BeEmpty(
            File.ReadAllText(Path.Join(RektOutput, Relative + ".parse.log")));
        Coverage(current).Should().Equal(Kinds.ToDictionary(kind => kind, _ => "complete"));
        var callee = Path.Join(Source, "estate/SUBPROG.cbl");
        var call = CallDefinitions(current).Should().ContainSingle().Which;
        call.Select(property => property.Key).Should().BeEquivalentTo("kind", "name", "path", "sha256");
        call["kind"]!.GetValue<string>().Should().Be("CALL");
        call["name"]!.GetValue<string>().Should().Be("SUBPROG");
        DoctorFixture.ShouldBeSamePath(call["path"]!.GetValue<string>(), DoctorFixture.RealPath(callee));
        call["sha256"]!.GetValue<string>().Should().Be(Convert.ToHexStringLower(SHA256.HashData(File.ReadAllBytes(callee))));
    }

    [Fact]
    public void Doctor_DependencyView_WithholdsDuplicateCalleeStemsAcrossExtensions()
    {
        var (current, _) = RunDoctor(callee: true, duplicateCallee: "estate/dup/SUBPROG.cob");

        current["coverage"]!["CALL"]!.GetValue<string>().Should().NotBe("complete");
        Strings(current["unresolvedDiagnostics"]).Should().Contain(diagnostic => diagnostic.Contains("SUBPROG"));
        CallDefinitions(current).Should().BeEmpty();
    }

    [Fact]
    public void Doctor_OtherEstateCannotShadowOrStageIntoThisEstate()
    {
        var (current, _) = RunDoctor(callee: true, duplicateCallee: "other/SUBPROG.cob");

        current["unresolvedDiagnostics"]!.AsArray().Should().BeEmpty();
        var call = CallDefinitions(current).Should().ContainSingle().Which;
        DoctorFixture.ShouldBeSamePath(call["path"]!.GetValue<string>(), DoctorFixture.RealPath(Path.Join(Source, "estate/SUBPROG.cbl")));
        Directory.Exists(Path.Join(Source, "other/.preprocessed")).Should().BeFalse();
    }

    private (JsonNode Current, List<IReadOnlyList<string>> Exports) RunDoctor(bool callee = true,
        string? duplicateCallee = null, string? cicsDefinitions = null, string? factsCli = null,
        bool otherEstate = true, bool verbose = false)
    {
        _doctor.AddCheckoutFile("tools/preprocess-for-rekt.sh");
        var oldReport = Path.Join(RektOutput, Relative + ".report");
        Directory.CreateDirectory(oldReport);
        File.WriteAllText(Path.Join(oldReport, "data.json"), "{\"name\":\"DFHAID-STUB\"}");
        var other = Path.Join(RektOutput, "other/PROG.cbl-deps.json");
        Directory.CreateDirectory(Path.GetDirectoryName(other)!);
        File.WriteAllText(other, "unrelated");
        if (otherEstate) Write("other/PROG.cbl", Program("PROG", "           DISPLAY 'OTHER'.\n"));
        if (callee)
        {
            Write("estate/SUBPROG.cbl", Program("SUBPROG", ""));
            if (duplicateCallee is not null) Write(duplicateCallee, Program("SUBPROG", "           DISPLAY 'NOT THE CALLEE'.\n"));
        }

        var starforge = DoctorFixture.StarforgeAssembly;
        var env = _doctor.Env;
        env["_REKT_PROGRAM_FILTER"] = Relative;
        env["_PROGRAM_FACTS"] = "false";
        if (verbose) env["REKT_VERBOSE"] = "true";
        if (cicsDefinitions is not null) env["REKT_CICS_RESOURCE_DEFINITIONS"] = cicsDefinitions;
        if (factsCli is not null)
        {
            Directory.CreateDirectory(Path.GetDirectoryName(factsCli)!);
            File.WriteAllText(factsCli, "");
            env["MIGRATION_CLI_ASSEMBLY"] = factsCli;
            env["_PROGRAM_FACTS"] = "true";
            env["_PROGRAM_FACTS_PRUNE_ORPHANS"] = "true";
        }

        var result = _doctor.Run("rekt-parse");
        _lastStdOut = result.StdOut;

        result.ShouldSucceed();
        var exports = _doctor.Calls("dotnet").Where(call => call.Count > 1 && call[0] == starforge && call[1] == "native-export").ToList();
        File.ReadAllText(other).Should().Be("unrelated");
        Directory.GetFiles(Path.Join(RektOutput, ".previous"), "data.json", SearchOption.AllDirectories).Should().ContainSingle();
        var current = JsonNode.Parse(File.ReadAllText(Path.Join(RektOutput, Relative + ".report/dependency-evidence.json")))!;
        current["placeholderContaminated"]!.GetValue<bool>().Should().BeFalse();
        current["relativePath"]!.GetValue<string>().Should().Be(Relative);
        DoctorFixture.ShouldBeSamePath(current["originalSourcePath"]!.GetValue<string>(), DoctorFixture.RealPath(_program));
        foreach (var export in exports)
            DoctorFixture.After(export, "--program").Should().Contain($"/.dependency-input/{Relative}/");
        return (current, exports);
    }

    private static string Program(string name, string body) =>
        "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. " + name + ".\n"
        + "       DATA DIVISION.\n       WORKING-STORAGE SECTION.\n"
        + "       PROCEDURE DIVISION.\n" + body + "           GOBACK.\n";

    private static string DoctorScript { get; } =
        File.ReadAllText(Path.Join(DoctorFixture.RepoRoot, "doctor.sh")).ReplaceLineEndings("\n");

    private static string Between(string start, string end)
    {
        var from = DoctorScript.IndexOf(start, StringComparison.Ordinal);
        return DoctorScript[from..DoctorScript.IndexOf(end, from, StringComparison.Ordinal)];
    }

    private string[] Bash(Dictionary<string, string> env, string script)
    {
        var run = DoctorFixture.RunProcess(DoctorFixture.Bash, ["-c", script], Root, env, TimeSpan.FromSeconds(30));
        run.ShouldSucceed();
        var output = run.StdOut.ReplaceLineEndings("\n");
        if (output.EndsWith('\n')) output = output[..^1];
        return output.Length == 0 ? [] : output.Split('\n');
    }

    private string Write(string relative, string text)
    {
        var path = Path.Join(Source, relative);
        Directory.CreateDirectory(Path.GetDirectoryName(path)!);
        File.WriteAllText(path, text);
        return path;
    }

    private static Dictionary<string, string> Coverage(JsonNode current) =>
        current["coverage"]!.AsObject().ToDictionary(pair => pair.Key, pair => pair.Value!.GetValue<string>());

    private static List<string> Strings(JsonNode? array) =>
        array!.AsArray().Select(item => item!.GetValue<string>()).ToList();

    private static List<JsonObject> CallDefinitions(JsonNode current) =>
        current["definitions"]!.AsArray().Select(item => item!.AsObject())
            .Where(item => item["kind"]!.GetValue<string>() == "CALL").ToList();
}
