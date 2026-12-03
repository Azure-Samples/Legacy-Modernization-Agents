using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Agents.Infrastructure.Rekt;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Tests.Agents.Infrastructure.Rekt;
using FluentAssertions;
using Starforge.Cobol.Native;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents.Infrastructure.Facts;

// Portable relative dependency-evidence.json paths, checkout relocation, and cross-OS path validation.
[Collection(RektEvidenceCollection.Name)]
public sealed class PortableDependencyEvidenceTests : IDisposable
{
    private readonly string _sandbox = Path.Combine(Path.GetTempPath(), $"lma-portable-evidence-{Guid.NewGuid():N}");

    public void Dispose()
    {
        if (Directory.Exists(_sandbox))
            Directory.Delete(_sandbox, recursive: true);
    }

    [Fact]
    public async Task MovingCheckoutToANewDirectoryPreservesVerifiedEvidenceScopeAndReadinessWithoutReparsing()
    {
        var checkoutA = Path.Combine(_sandbox, "checkout-a");
        var checkoutB = Path.Combine(_sandbox, "relocated", "checkout-b");
        var sourceA = Path.Combine(checkoutA, "source");
        var factsA = Path.Combine(checkoutA, "output", "rekt");
        var contractsA = Path.Combine(checkoutA, "contracts");
        Directory.CreateDirectory(contractsA);

        var programRel = "estate/cbl/MAIN.cbl";
        var calleeRel = "estate/cbl/SUBPROG.cbl";
        var copyRel = "estate/cpy/CUSTREC.cpy";
        var sqlRel = "estate/db2/CUSTOMER.cpy";

        WriteText(Path.Combine(sourceA, programRel),
            "       IDENTIFICATION DIVISION.\n" +
            "       PROGRAM-ID. MAIN.\n" +
            "       DATA DIVISION.\n" +
            "       WORKING-STORAGE SECTION.\n" +
            "       COPY CUSTREC.\n" +
            "       COPY DFHAID.\n" +
            "       01  WS-ABCODE  PIC S9(9) BINARY VALUE 100.\n" +
            "       01  WS-CLEANUP PIC S9(9) BINARY VALUE 1.\n" +
            "       PROCEDURE DIVISION.\n" +
            "           IF EIBAID = DFHENTER\n" +
            "               CONTINUE\n" +
            "           END-IF.\n" +
            "           EXEC SQL DELETE FROM CUSTOMER WHERE ID = :CUST-ID END-EXEC.\n" +
            "           CALL 'SUBPROG' USING CUST-REC.\n" +
            "           CALL 'CEE3ABD' USING WS-ABCODE WS-CLEANUP.\n" +
            "           EXEC CICS RETURN END-EXEC.\n" +
            "           GOBACK.\n");
        WriteText(Path.Combine(sourceA, calleeRel),
            "       IDENTIFICATION DIVISION.\n" +
            "       PROGRAM-ID. SUBPROG.\n" +
            "       DATA DIVISION.\n" +
            "       LINKAGE SECTION.\n" +
            "       COPY CUSTREC.\n" +
            "       PROCEDURE DIVISION USING CUST-REC.\n" +
            "           GOBACK.\n");
        WriteText(Path.Combine(sourceA, copyRel),
            "       01  CUST-REC.\n" +
            "           05  CUST-ID PIC X(8).\n");
        var sqlPathA = WriteText(Path.Combine(sourceA, sqlRel),
            "           EXEC SQL DECLARE CUSTOMER TABLE\n" +
            "           ( ID CHAR(8) NOT NULL )\n" +
            "           END-EXEC.\n");
        var repoContracts = Path.GetFullPath(Path.Combine(AppContext.BaseDirectory, "..", "..", "..", "..", "contracts"));
        var contractPathA = Path.Combine(contractsA, "cics-terminal-and-bms-v1.json");
        var profilePathA = Path.Combine(contractsA, "ibm-platform-services-v1.json");
        File.Copy(Path.Combine(repoContracts, "cics-terminal-and-bms-v1.json"), contractPathA, overwrite: true);
        File.Copy(Path.Combine(repoContracts, "ibm-platform-services-v1.json"), profilePathA, overwrite: true);

        ExportAndWriteEvidence(sourceA, factsA, programRel, [sqlPathA], contractPathA, profilePathA);
        ExportAndWriteEvidence(sourceA, factsA, calleeRel, [], contractPathA, profilePathA);
        var stagingRootA = Path.Combine(sourceA, ".rekt-staging");
        var estateStagingA = Path.Combine(stagingRootA, "estate");

        var extractor = new ProgramFactsExtractor(checkoutA, estateStagingA, factsA);
        await extractor.ExtractAllAsync([programRel, calleeRel], factsA);
        if (Directory.Exists(stagingRootA)) Directory.Delete(stagingRootA, recursive: true);

        var rawEvidenceJson = File.ReadAllText(DependencyEvidenceGate.GetEvidencePath(factsA, programRel));
        var rawFactsJson = File.ReadAllText(ProgramFactsArtifactLocator.GetFactsFilePath(factsA, programRel));
        rawEvidenceJson.Should().NotContain(checkoutA);
        rawFactsJson.Should().NotContain(checkoutA);
        rawFactsJson.Should().NotContain(".rekt-staging");

        var rawNode = JsonNode.Parse(rawEvidenceJson)!;
        rawNode["originalSourcePath"]!.GetValue<string>().Should().Be(programRel);
        rawNode["exportPath"]!.GetValue<string>().Should().Be(programRel + "-deps.json");
        var rawPaths = rawNode["definitions"]!.AsArray().Select(d => d!["path"]!.GetValue<string>()).ToList();
        rawPaths.Should().Contain([
            copyRel,
            calleeRel,
            sqlRel,
            "estate/.preprocessed/platform-contracts.json",
            "estate/.preprocessed/DFHAID.cpy",
            "$workspace/contracts/ibm-platform-services-v1.json",
        ]);

        var closurePathA = WriteText(Path.Combine(factsA, "estate", ".commarea-closure.json"), """{"schema":1}""");
        var closurePortable = DependencyEvidencePaths.FormatDefinitionPath(closurePathA, sourceA, factsA);
        closurePortable.Should().Be("$output/estate/.commarea-closure.json");

        CopyDirectory(checkoutA, checkoutB);
        Directory.Delete(checkoutA, recursive: true);

        var sourceB = Path.Combine(checkoutB, "source");
        var estateB = Path.Combine(sourceB, "estate");
        var factsB = Path.Combine(checkoutB, "output", "rekt");
        var resolvedClosureB = DependencyEvidencePaths.Resolve(
            new DependencyEvidence
            {
                Definitions =
                [
                    new()
                    {
                        Kind = "COMMAREA_CLOSURE",
                        Name = "estate",
                        Path = closurePortable,
                        Sha256 = Sha256Lower(Path.Combine(factsB, "estate", ".commarea-closure.json")),
                    }
                ]
            },
            factsB,
            programRel,
            sourceB).Definitions[0].Path;
        PyCompat.Resolve(resolvedClosureB).Should().Be(PyCompat.Resolve(Path.Combine(factsB, "estate", ".commarea-closure.json")));
        var mainFileB = new CobolFile
        {
            FileName = "MAIN.cbl",
            FilePath = Path.Combine(sourceB, programRel),
            Content = File.ReadAllText(Path.Combine(sourceB, programRel)),
        };
        var subFileB = new CobolFile
        {
            FileName = "SUBPROG.cbl",
            FilePath = Path.Combine(sourceB, calleeRel),
            Content = File.ReadAllText(Path.Combine(sourceB, calleeRel)),
        };

        RektEvidence.EvidenceCurrent(sourceB, programRel, factsB).Should().BeTrue();
        RektEvidence.EvidenceCurrent(sourceB, calleeRel, factsB).Should().BeTrue();

        var scoped = EstateEvidenceScope.Resolve(estateB, factsB, [programRel, calleeRel]);
        scoped.Widened.Should().BeTrue();
        PyCompat.Resolve(scoped.SourceRoot).Should().Be(PyCompat.Resolve(sourceB));

        var gateB = new DependencyEvidenceGate(factsB);
        var map = gateB.RequireVerified([mainFileB, subFileB], sourceB);
        map.CopybookUsage[programRel].Should().Contain("CUSTREC.cpy");

        var plan = AssistedConversionPlanner.Assess(gateB, factsB, [mainFileB, subFileB], sourceB);
        plan.Programs.Select(p => p.Label).Should().Equal(AssistedLabels.Verified, AssistedLabels.Verified);
    }

    [Fact]
    public void LegacyWindowsAbsolutePathsInEvidenceAndExportVerifyOnCurrentHostWhenHashesMatch()
    {
        var checkout = Path.Combine(_sandbox, "windows-origin");
        var source = Path.Combine(checkout, "source");
        var facts = Path.Combine(checkout, "output", "rekt");
        var contracts = Path.Combine(checkout, "contracts");
        Directory.CreateDirectory(contracts);

        var programRel = "estate/cbl/WINPGM.cbl";
        var calleeRel = "estate/cbl/WINCAL.cbl";
        var sqlRel = "estate/db2/ACCT.cpy";
        var programPath = WriteText(Path.Combine(source, programRel),
            "       IDENTIFICATION DIVISION.\n" +
            "       PROGRAM-ID. WINPGM.\n" +
            "       DATA DIVISION.\n" +
            "       WORKING-STORAGE SECTION.\n" +
            "       01  ACCT-ID PIC X(8).\n" +
            "       01  WS-ABCODE  PIC S9(9) BINARY VALUE 100.\n" +
            "       01  WS-CLEANUP PIC S9(9) BINARY VALUE 1.\n" +
            "       COPY DFHAID.\n" +
            "       PROCEDURE DIVISION.\n" +
            "           IF EIBAID = DFHENTER\n" +
            "               CONTINUE\n" +
            "           END-IF.\n" +
            "           EXEC SQL DELETE FROM ACCT WHERE ID = :ACCT-ID END-EXEC.\n" +
            "           CALL 'WINCAL'.\n" +
            "           CALL 'CEE3ABD' USING WS-ABCODE WS-CLEANUP.\n" +
            "           EXEC CICS RETURN END-EXEC.\n" +
            "           GOBACK.\n");
        WriteText(Path.Combine(source, calleeRel),
            "       IDENTIFICATION DIVISION.\n" +
            "       PROGRAM-ID. WINCAL.\n" +
            "       PROCEDURE DIVISION.\n" +
            "           GOBACK.\n");
        var sqlPath = WriteText(Path.Combine(source, sqlRel),
            "           EXEC SQL DECLARE ACCT TABLE\n" +
            "           ( ID CHAR(8) NOT NULL )\n" +
            "           END-EXEC.\n");
        var repoContracts = Path.GetFullPath(Path.Combine(AppContext.BaseDirectory, "..", "..", "..", "..", "contracts"));
        var contractPath = Path.Combine(contracts, "cics-terminal-and-bms-v1.json");
        var profilePath = Path.Combine(contracts, "ibm-platform-services-v1.json");
        File.Copy(Path.Combine(repoContracts, "cics-terminal-and-bms-v1.json"), contractPath, overwrite: true);
        File.Copy(Path.Combine(repoContracts, "ibm-platform-services-v1.json"), profilePath, overwrite: true);

        ExportAndWriteEvidence(source, facts, programRel, [sqlPath], contractPath, profilePath);
        ExportAndWriteEvidence(source, facts, calleeRel, [], contractPath, profilePath);
        var stagingRoot = Path.Combine(source, ".rekt-staging");
        if (Directory.Exists(stagingRoot)) Directory.Delete(stagingRoot, recursive: true);

        const string winRepo = @"C:\Users\alice\work\Legacy-Modernization-Agents";
        const string winRepoJson = @"C:\\Users\\alice\\work\\Legacy-Modernization-Agents";
        var exportPath = Path.Combine(facts, programRel + "-deps.json");
        var winExport = File.ReadAllText(exportPath)
            .Replace(PyCompat.Resolve(checkout), winRepoJson, StringComparison.Ordinal)
            .Replace(checkout, winRepoJson, StringComparison.Ordinal)
            .Replace("/source/", @"\\source\\", StringComparison.Ordinal)
            .Replace("/estate/", @"\\estate\\", StringComparison.Ordinal)
            .Replace("/contracts/", @"\\contracts\\", StringComparison.Ordinal)
            .Replace("/.rekt-staging/", @"\\.rekt-staging\\", StringComparison.Ordinal)
            .Replace("/.dependency-input/", @"\\.dependency-input\\", StringComparison.Ordinal)
            .Replace("/.preprocessed/", @"\\.preprocessed\\", StringComparison.Ordinal)
            .Replace("/cbl/", @"\\cbl\\", StringComparison.Ordinal)
            .Replace("/db2/", @"\\db2\\", StringComparison.Ordinal);
        File.WriteAllText(exportPath, winExport, new UTF8Encoding(encoderShouldEmitUTF8Identifier: false));
        var exportSha = Sha256Lower(exportPath);

        var evidencePath = DependencyEvidenceGate.GetEvidencePath(facts, programRel);
        var evidenceDoc = JsonNode.Parse(File.ReadAllText(evidencePath))!.AsObject();
        evidenceDoc["originalSourcePath"] = winRepo + @"\source\estate\cbl\WINPGM.cbl";
        evidenceDoc["exportPath"] = winRepo + @"\output\rekt\estate\cbl\WINPGM.cbl-deps.json";
        evidenceDoc["exportSha256"] = exportSha;
        foreach (var def in evidenceDoc["definitions"]!.AsArray().Select(n => n!.AsObject()))
        {
            var p = def["path"]!.GetValue<string>();
            def["path"] = p.StartsWith("$workspace/", StringComparison.Ordinal)
                ? winRepo + @"\" + p["$workspace/".Length..].Replace('/', '\\')
                : p.StartsWith("$output/", StringComparison.Ordinal)
                    ? winRepo + @"\output\rekt\" + p["$output/".Length..].Replace('/', '\\')
                    : winRepo + @"\source\" + p.Replace('/', '\\');
        }
        File.WriteAllText(evidencePath, evidenceDoc.ToJsonString());

        var winFile = new CobolFile
        {
            FileName = "WINPGM.cbl",
            FilePath = programPath,
            Content = File.ReadAllText(programPath),
        };

        var scoped = EstateEvidenceScope.Resolve(Path.Combine(source, "estate"), facts, [programRel]);
        scoped.Widened.Should().BeTrue();
        PyCompat.Resolve(scoped.SourceRoot).Should().Be(PyCompat.Resolve(source));

        var verified = new DependencyEvidenceGate(facts).RequireVerified([winFile], source);
        verified.RuntimeRequirements.Should().Contain(r => r.Kind == "PLATFORM_COPY" && r.Operation == "DFHAID");
    }

    [Fact]
    public void PathTraversalAndCrossEstateRelativePathSpoofingAreRejected()
    {
        var checkout = Path.Combine(_sandbox, "tamper-check");
        var source = Path.Combine(checkout, "source");
        var facts = Path.Combine(checkout, "output", "rekt");
        var secret = WriteText(Path.Combine(_sandbox, "outside.cpy"), "       01  SECRET-FLD PIC X.\n");
        var programPath = WriteText(Path.Combine(source, "estate/MAIN.cbl"),
            "       IDENTIFICATION DIVISION.\n" +
            "       PROGRAM-ID. MAIN.\n" +
            "       PROCEDURE DIVISION.\n" +
            "           GOBACK.\n");
        WriteText(Path.Combine(_sandbox, "other-estate/source/estate/MAIN.cbl"),
            "       IDENTIFICATION DIVISION.\n" +
            "       PROGRAM-ID. MAIN.\n" +
            "       PROCEDURE DIVISION.\n" +
            "           DISPLAY 'DIFFERENT BYTES'.\n" +
            "           GOBACK.\n");

        ExportAndWriteEvidence(source, facts, "estate/MAIN.cbl", [], null);

        var unchangedScope = EstateEvidenceScope.Resolve(
            Path.Combine(_sandbox, "other-estate/source/estate"), facts, ["estate/MAIN.cbl"]);
        unchangedScope.Widened.Should().BeFalse();

        var evidencePath = DependencyEvidenceGate.GetEvidencePath(facts, "estate/MAIN.cbl");
        var doc = JsonNode.Parse(File.ReadAllText(evidencePath))!.AsObject();
        doc["definitions"]!.AsArray().Add(new JsonObject
        {
            ["kind"] = "COPY",
            ["name"] = "OUTSIDE",
            ["path"] = "../../outside.cpy",
            ["sha256"] = Sha256Lower(secret),
        });
        File.WriteAllText(evidencePath, doc.ToJsonString());

        var mainFile = new CobolFile { FileName = "MAIN.cbl", FilePath = programPath };
        var act = () => new DependencyEvidenceGate(facts).RequireVerified([mainFile], source);
        act.Should().Throw<InvalidDataException>();
    }

    private static void ExportAndWriteEvidence(
        string sourceRoot, string factsRoot, string relativePath,
        IReadOnlyList<string> sqlDeclarations, string? platformContracts, string? dependencyProfile = null)
    {
        var exportPath = Path.Combine(factsRoot, SourcePathHelper.ToOsRelativePath(relativePath) + "-deps.json");
        Directory.CreateDirectory(Path.GetDirectoryName(exportPath)!);

        var estateRoot = Path.Combine(sourceRoot, "estate");
        var estateStaging = Path.Combine(sourceRoot, ".rekt-staging", "estate");
        Directory.CreateDirectory(estateStaging);

        string? snapshotContracts = null;
        if (platformContracts is not null)
        {
            var preprocessed = Path.Combine(estateRoot, ".preprocessed");
            Directory.CreateDirectory(preprocessed);
            snapshotContracts = Path.Combine(preprocessed, "platform-contracts.json");
            File.Copy(platformContracts, snapshotContracts, overwrite: true);
            var dfhaid = Path.Combine(preprocessed, "DFHAID.cpy");
            if (!File.Exists(dfhaid))
                PlatformCopybookContracts.Generate(estateRoot, preprocessed, snapshotContracts, TextWriter.Null);
            var stagedDfhaid = Path.Combine(estateStaging, "DFHAID.cpy");
            if (!File.Exists(stagedDfhaid))
                RektEvidence.Stage(dfhaid, stagedDfhaid, transformed: dfhaid, derived: true, TextWriter.Null);
        }

        foreach (var cpy in Directory.EnumerateFiles(estateRoot, "*.cpy", SearchOption.AllDirectories))
        {
            if (cpy.Contains($"{Path.DirectorySeparatorChar}.preprocessed{Path.DirectorySeparatorChar}", StringComparison.Ordinal)
                || cpy.Contains($"{Path.DirectorySeparatorChar}db2{Path.DirectorySeparatorChar}", StringComparison.Ordinal))
                continue;
            var stagedCpy = Path.Combine(estateStaging, Path.GetFileName(cpy));
            if (!File.Exists(stagedCpy))
                RektEvidence.Stage(cpy, stagedCpy, transformed: null, derived: false, TextWriter.Null);
        }

        foreach (var cbl in Directory.EnumerateFiles(estateRoot, "*.cbl", SearchOption.AllDirectories))
        {
            var rel = Path.GetRelativePath(sourceRoot, cbl);
            var stagedCbl = Path.Combine(estateStaging, rel);
            if (!File.Exists(stagedCbl))
                RektEvidence.Stage(cbl, stagedCbl, transformed: null, derived: false, TextWriter.Null);
        }

        RektEvidence.DependencySearchView(estateStaging, relativePath);
        var viewProgram = Path.Combine(
            estateStaging, ".dependency-input", SourcePathHelper.ToOsRelativePath(relativePath), Path.GetFileName(relativePath));

        var priorPlatform = Environment.GetEnvironmentVariable("REKT_PLATFORM_CONTRACTS");
        var priorProfile = Environment.GetEnvironmentVariable("REKT_DEPENDENCY_PROFILE");
        try
        {
            Environment.SetEnvironmentVariable("REKT_PLATFORM_CONTRACTS", snapshotContracts);
            Environment.SetEnvironmentVariable("REKT_DEPENDENCY_PROFILE", dependencyProfile);
            var document = NativeExporter.Export(new NativeExportOptions(
                ProgramPath: viewProgram,
                CopybookRoot: estateStaging,
                ProfilePath: dependencyProfile,
                SqlDeclarations: sqlDeclarations,
                PlatformContracts: snapshotContracts));
            File.WriteAllText(exportPath, PyJson.Dumps(document), new UTF8Encoding(encoderShouldEmitUTF8Identifier: false));

            RektEvidence.Write(
                sourceRoot: sourceRoot,
                relativePath: relativePath,
                outputRoot: factsRoot,
                exportExitCode: 0,
                stagingRoot: estateStaging,
                parserSourceRoot: sourceRoot,
                dependencyProfile: dependencyProfile,
                sqlDeclarations: sqlDeclarations.Count == 0 ? null : string.Join(Path.PathSeparator, sqlDeclarations),
                engine: NativeProducer.Starforge).Should().Be(0);
        }
        finally
        {
            Environment.SetEnvironmentVariable("REKT_PLATFORM_CONTRACTS", priorPlatform);
            Environment.SetEnvironmentVariable("REKT_DEPENDENCY_PROFILE", priorProfile);
        }
    }

    private static string WriteText(string path, string content)
    {
        var full = Path.GetFullPath(path);
        Directory.CreateDirectory(Path.GetDirectoryName(full)!);
        File.WriteAllText(full, content, new UTF8Encoding(encoderShouldEmitUTF8Identifier: false));
        return full;
    }

    private static string Sha256Lower(string path) =>
        Convert.ToHexStringLower(SHA256.HashData(File.ReadAllBytes(path)));

    private static void CopyDirectory(string sourceDir, string destinationDir)
    {
        Directory.CreateDirectory(destinationDir);
        foreach (var file in Directory.GetFiles(sourceDir))
            File.Copy(file, Path.Combine(destinationDir, Path.GetFileName(file)), overwrite: true);
        foreach (var subDir in Directory.GetDirectories(sourceDir))
            CopyDirectory(subDir, Path.Combine(destinationDir, Path.GetFileName(subDir)));
    }
}
