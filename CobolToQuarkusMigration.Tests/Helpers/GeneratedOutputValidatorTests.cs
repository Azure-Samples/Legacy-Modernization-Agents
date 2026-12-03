using System.Text.Json;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

[Collection("EnvironmentSensitive")]
public sealed class GeneratedOutputValidatorTests : IDisposable
{
    private readonly string _root = Path.Combine(Path.GetTempPath(), $"output-validation-{Guid.NewGuid():N}");
    private readonly int _originalExit = Environment.ExitCode;
    private readonly string? _originalGate = Environment.GetEnvironmentVariable("ON_LOW_SCORE");
    private readonly string? _originalThreshold = Environment.GetEnvironmentVariable("MIN_PROGRAM_SCORE");
    private readonly string? _originalRounds = Environment.GetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS");
    private string SourceRoot => Path.Combine(_root, "source");
    private string OutputRoot => Path.Combine(_root, "generated");

    public GeneratedOutputValidatorTests()
    {
        Directory.CreateDirectory(SourceRoot);
        Directory.CreateDirectory(OutputRoot);
        Environment.ExitCode = 0;
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "stop");
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "0.75");
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", "0");
    }

    [Fact]
    public async Task Run_OrdinaryJavaScaffoldsBuildsAndMapsActualWriterPath()
    {
        var (source, file) = await WriteAsync("package authoritative.path;\npublic class Record { int neededValue = 1; }");
        var executable = await MavenAsync("exit 0\n", "exit /b 0\r\n");
        var result = await ValidateAsync([source], [file], executable);
        result.Accepted.Should().BeTrue();
        result.JavaBuild!.Compiled.Should().BeTrue();
        file.FilePath.Should().Be(Path.Combine(OutputRoot, "authoritative", "path", "Record.java"));
        var pom = await File.ReadAllTextAsync(Path.Combine(OutputRoot, "pom.xml"));
        pom.Should().Contain("<maven.compiler.release>17</maven.compiler.release>").And.NotContain("spring-boot");
        using var map = JsonDocument.Parse(await File.ReadAllTextAsync(Path.Combine(OutputRoot, "generated-source-map.json")));
        var row = map.RootElement.EnumerateArray().Should().ContainSingle().Which;
        row.GetProperty("source").GetString().Should().Be("RECORD.cpy");
        row.GetProperty("generated").GetString().Should().Be("authoritative/path/Record.java");
        var report = await ReadParityAsync();
        report.Programs.Should().ContainSingle().Which.Score.Should().Be(1);
        result.Markdown.Should().Contain("Compilation does not establish conversion completeness");
    }

    [Fact]
    public async Task Run_DefaultExecutionUsesExplicitRepositoryRootInsteadOfSkippingParity()
    {
        var originalRoot = Environment.GetEnvironmentVariable("REPO_ROOT");
        try
        {
            Environment.SetEnvironmentVariable("REPO_ROOT", _root);
            var (source, file) = await WriteAsync("public class Record { int neededValue = 1; }");
            var executable = await MavenAsync("exit 0\n", "exit /b 0\r\n");
            var result = await GeneratedOutputValidator.RunAsync([file], [source], SourceRoot, OutputRoot,
                TargetLanguage.Java, new CompileGateSettings { MaxRepairRounds = 0 }, NullLogger.Instance,
                execution: new MigrationExecutionOptions { MavenExecutable = executable });
            result.Accepted.Should().BeTrue();
            (await ReadParityAsync()).Programs.Should().ContainSingle().Which.Score.Should().Be(1);
        }
        finally
        {
            Environment.SetEnvironmentVariable("REPO_ROOT", originalRoot);
        }
    }

    [Fact]
    public async Task Run_RecordsParityAndCompileStagesWithProgress()
    {
        var (source, file) = await WriteAsync("public class Record { int neededValue = 1; }");
        var executable = await MavenAsync("exit 0\n", "exit /b 0\r\n");
        var originalRoot = Environment.GetEnvironmentVariable("REPO_ROOT");
        try
        {
            Environment.SetEnvironmentVariable("REPO_ROOT", _root);
            using (AiLoopEvents.BeginRun(424301, "full", "Java", _root))
                await ValidateAsync([source], [file], executable);
        }
        finally
        {
            Environment.SetEnvironmentVariable("REPO_ROOT", originalRoot);
        }

        var events = File.ReadAllLines(Path.Combine(_root, "output", ".metrics", "424301.jsonl"))
            .Select(line => JsonDocument.Parse(line).RootElement).ToList();
        events.Where(e => e.GetProperty("event").GetString() == AiLoopEvents.Stage)
            .Select(e => e.GetProperty("name").GetString())
            .Should().Equal("Conversion parity", "Compile gate", "Parity recheck after compile");
        var progress = events.Where(e => e.GetProperty("event").GetString() == AiLoopEvents.Progress)
            .Select(e => (e.GetProperty("done").GetInt32(), e.GetProperty("total").GetInt32(), e.GetProperty("detail").GetString()))
            .ToList();
        progress.Should().Contain((0, 1, "First build compiled"));
        progress.Last().Should().Be((1, 1, "1 of 1 program(s) at or above 0.75"));
    }

    [Fact]
    public async Task Run_CompileSuccessCannotConcealMissingConversionEvenWithWarnPolicy()
    {
        var (source, file) = await WriteAsync("public class Record { int neededValue = 1; }");
        var missing = new CobolFile { FileName = "MISSING.cpy", FilePath = Path.Combine(SourceRoot, "MISSING.cpy") };
        await File.WriteAllTextAsync(missing.FilePath, "       01 MISSING.\n          05 MISSING-VALUE PIC 9.");
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");
        var executable = await MavenAsync("exit 0\n", "exit /b 0\r\n");
        var result = await ValidateAsync([source, missing], [file], executable);
        result.JavaBuild!.Compiled.Should().BeTrue();
        result.Accepted.Should().BeFalse();
        result.Markdown.Should().Contain("Conversion incomplete");
        var missingResult = (await ReadParityAsync()).Programs.Single(program => program.Program == "MISSING.cpy");
        missingResult.Score.Should().Be(0);
        missingResult.Gaps.Should().ContainSingle().Which.Axis.Should().Be("file");
        Environment.ExitCode.Should().Be(ConversionParityPostPass.LowScoreExitCode);
    }

    [Fact]
    public async Task Run_FinalParityRemeasuresCompilerRepairRatherThanReportingOldScore()
    {
        var (source, file) = await WriteAsync("public class Record { int neededValue = broken; }");
        var executable = await MavenAsync(
            "if ! grep -q broken com/example/Record.java; then exit 0; fi\n" +
            "printf '[ERROR] com/example/Record.java:[1,1] cannot find symbol: broken\\n'\nexit 1\n",
            "findstr broken com\\example\\Record.java >nul\r\nif errorlevel 1 exit /b 0\r\n" +
            "echo [ERROR] com/example/Record.java:[1,1] cannot find symbol: broken\r\nexit /b 1\r\n");
        var calls = 0;
        var result = await ValidateAsync([source], [file], executable, request =>
        {
            request.CompilerDiagnostics.Should().ContainSingle();
            request.Source.Should().Contain("NEEDED-VALUE");
            calls++;
            return Task.FromResult<IReadOnlyDictionary<string, string>?>(
                new Dictionary<string, string> { [file.FilePath] = "public class Record { int replacement = 1; }" });
        });
        calls.Should().Be(1);
        result.JavaBuild!.Compiled.Should().BeTrue();
        result.Accepted.Should().BeFalse();
        var report = await ReadParityAsync();
        report.Programs.Should().ContainSingle().Which.Score.Should().Be(0);
        report.Programs.Single().Failed.Should().BeTrue();
        report.Programs.Single().LostAxes.Should().Contain("dataFields");
        (await File.ReadAllTextAsync(file.FilePath)).Should().Contain("replacement").And.NotContain("neededValue");
    }

    [Fact]
    public async Task Run_IncrementalCompileRepairMutatesCarriedJavaFile_RemeasuresParityFromDiskAndUpdatesConvertedIn()
    {
        var root = Path.GetFullPath(Path.Combine(".test-artifacts", $"validator-carried-repair-{Guid.NewGuid():N}"));
        var sourceRoot = Path.Combine(root, "source");
        var factsRoot = Path.Combine(root, "output", "rekt");
        var javaRoot = Path.Combine(root, "output", "java");
        Directory.CreateDirectory(sourceRoot);
        Directory.CreateDirectory(factsRoot);

        try
        {
            async Task<CobolFile> WriteProgramAsync(string name, string paragraph, string field)
            {
                var path = Path.Combine(sourceRoot, name);
                var cobol = $"       IDENTIFICATION DIVISION.\n       PROGRAM-ID. {Path.GetFileNameWithoutExtension(name)}.\n       DATA DIVISION.\n       WORKING-STORAGE SECTION.\n       01 WS-REC.\n          05 {field} PIC 9(4).\n       PROCEDURE DIVISION.\n       {paragraph}.\n           STOP RUN.\n";
                await File.WriteAllTextAsync(path, cobol);
                await File.WriteAllTextAsync(Path.Combine(factsRoot, $"flow-ast-{name}.json"),
                    JsonSerializer.Serialize(new { nodeType = "PARAGRAPH", name = paragraph, startLine = 8, endLine = 9 }));
                await File.WriteAllTextAsync(Path.Combine(factsRoot, $"flow-data-{name}.json"),
                    JsonSerializer.Serialize(new { children = new[] { new { name = field, level = 5, pic = "PIC 9(4)" } } }));
                DependencyEvidenceFixture.Write(root, sourceRoot, name);
                return new CobolFile { FileName = name, FilePath = path, Content = cobol };
            }

            var a = await WriteProgramAsync("A.cbl", "PROCESS-ALPHA", "ALPHA-AMOUNT");
            var b = await WriteProgramAsync("B.cbl", "PROCESS-BRAVO", "BRAVO-AMOUNT");

            var run1 = Path.Combine(javaRoot, "20261130-100000");
            ConversionEligibility.Select([a, b], sourceRoot, factsRoot, run1,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            var aPath1 = Path.Combine(run1, "com/example/A.java");
            var bPath1 = Path.Combine(run1, "com/example/B.java");
            Directory.CreateDirectory(Path.GetDirectoryName(aPath1)!);
            await File.WriteAllTextAsync(aPath1, "package com.example; public class A { void processAlpha() { int alphaAmount = brokenCarriedCall(); } }");
            await File.WriteAllTextAsync(bPath1, "package com.example; public class B { void processBravo() { int bravoAmount = 1; } }");
            var aFile1 = new CodeFile { FileName = "A.java", FilePath = aPath1, OriginalCobolFileName = "A.cbl", OriginalSourcePath = a.FilePath, TargetLanguage = "Java" };
            var bFile1 = new CodeFile { FileName = "B.java", FilePath = bPath1, OriginalCobolFileName = "B.cbl", OriginalSourcePath = b.FilePath, TargetLanguage = "Java" };
            await ConversionParityPostPass.RunAsync([aFile1, bFile1], run1, "Java",
                sourcePrograms: [a.FilePath, b.FilePath], repositoryRoot: root, sourceDirectory: sourceRoot, applyGate: false);
            AssistedRunOutcome.Record(AssistedConversionScope.Plan!, run1);
            AssistedConversionScope.Clear();

            // Run 2: B changes and reconverts cleanly; A is carried, but javac reports an error inside carried A.java.
            await File.AppendAllTextAsync(b.FilePath, "      * changed\n");
            b = new CobolFile { FileName = b.FileName, FilePath = b.FilePath, Content = await File.ReadAllTextAsync(b.FilePath) };
            DependencyEvidenceFixture.Write(root, sourceRoot, "B.cbl");

            var run2 = Path.Combine(javaRoot, "20261130-110000");
            var selected2 = ConversionEligibility.Select([a, b], sourceRoot, factsRoot, run2,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            selected2.Should().ContainSingle().Which.FileName.Should().Be("B.cbl");

            var bPath2 = Path.Combine(run2, "com/example/B.java");
            Directory.CreateDirectory(Path.GetDirectoryName(bPath2)!);
            await File.WriteAllTextAsync(bPath2, "package com.example; public class B { void processBravo() { int bravoAmount = 2; } }");
            var bFile2 = new CodeFile
            {
                FileName = "B.java", FilePath = bPath2, Content = await File.ReadAllTextAsync(bPath2),
                OriginalCobolFileName = "B.cbl", OriginalSourcePath = b.FilePath, TargetLanguage = "Java",
            };

            var fakeMaven = Path.Combine(run2, OperatingSystem.IsWindows() ? "fake-maven.cmd" : "fake-maven");
            await File.WriteAllTextAsync(fakeMaven, OperatingSystem.IsWindows()
                ? "@echo off\r\nfindstr brokenCarriedCall com\\example\\A.java >nul\r\nif errorlevel 1 exit /b 0\r\necho [ERROR] com/example/A.java:[1,1] cannot find symbol: method brokenCarriedCall()\r\nexit /b 1\r\n"
                : "#!/bin/sh\nif ! grep -q brokenCarriedCall com/example/A.java; then exit 0; fi\nprintf '[ERROR] com/example/A.java:[1,1] cannot find symbol: method brokenCarriedCall()\\n'\nexit 1\n");
            if (!OperatingSystem.IsWindows())
                File.SetUnixFileMode(fakeMaven, UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);

            var carriedA2Path = Path.Combine(run2, "com/example/A.java");
            var repairCalls = 0;
            var result = await GeneratedOutputValidator.RunAsync(
                [bFile2], [b], sourceRoot, run2, TargetLanguage.Java,
                new CompileGateSettings { MaxRepairRounds = 1 }, NullLogger.Instance,
                request =>
                {
                    repairCalls++;
                    request.CompilerDiagnostics.Should().ContainSingle();
                    request.Source.Should().Contain("ALPHA-AMOUNT");
                    return Task.FromResult<IReadOnlyDictionary<string, string>?>(new Dictionary<string, string>
                    {
                        // Compile fix removes brokenCarriedCall() and drops processAlpha/alphaAmount so live parity becomes 0.
                        [carriedA2Path] = "package com.example; public class A { int replacementOnly = 1; }"
                    });
                },
                new MigrationExecutionOptions { RepositoryRoot = root, MavenExecutable = fakeMaven });

            repairCalls.Should().Be(1);
            result.JavaBuild!.Compiled.Should().BeTrue();
            result.Accepted.Should().BeFalse();

            var parity2 = JsonSerializer.Deserialize<ConversionParityReport>(
                await File.ReadAllTextAsync(Path.Combine(run2, ConversionParityPostPass.ArtifactName)))!;
            var recheckedA = parity2.Programs.Single(p => p.Program == "A.cbl");
            recheckedA.Score.Should().Be(0);
            recheckedA.Failed.Should().BeTrue();
            recheckedA.EvidenceNotes.Should().NotContain(note => ConversionParityPostPass.IsCarryNote(note));
            parity2.Programs.Single(p => p.Program == "B.cbl").Score.Should().Be(1.0);
            parity2.BelowThresholdCount.Should().Be(1);

            AssistedRunOutcome.Record(AssistedConversionScope.Plan!, run2);
            var record2 = AssistedConversionRecord.Load(run2)!;
            record2.Programs["A.cbl"].ConvertedIn.Should().Be("20261130-110000");
            record2.Programs["B.cbl"].ConvertedIn.Should().Be("20261130-110000");
        }
        finally
        {
            AssistedConversionScope.Clear();
            if (Directory.Exists(root)) Directory.Delete(root, recursive: true);
        }
    }

    private async Task<(CobolFile Source, CodeFile File)> WriteAsync(string code)
    {
        var sourcePath = Path.Combine(SourceRoot, "RECORD.cpy");
        var content = "       01 RECORD.\n          05 NEEDED-VALUE PIC 9 VALUE 1.\n";
        await File.WriteAllTextAsync(sourcePath, content);
        var source = new CobolFile { FileName = "RECORD.cpy", FilePath = sourcePath, Content = content };
        var file = new JavaFile
        {
            FileName = "Record.java", ClassName = "Record", PackageName = "com.example", Content = code,
            OriginalCobolFileName = source.FileName, OriginalSourcePath = sourcePath
        };
        file.FilePath = await new FileHelper(NullLogger<FileHelper>.Instance).SaveJavaFileAsync(file, OutputRoot);
        return (source, file);
    }

    private Task<GeneratedOutputValidationResult> ValidateAsync(IReadOnlyList<CobolFile> sources,
        IReadOnlyList<CodeFile> files, string executable,
        Func<ParityRepairRequest, Task<IReadOnlyDictionary<string, string>?>>? repair = null) =>
        GeneratedOutputValidator.RunAsync(files, sources, SourceRoot, OutputRoot, TargetLanguage.Java,
            new CompileGateSettings { MaxRepairRounds = 1 }, NullLogger.Instance, repair,
            new MigrationExecutionOptions { RepositoryRoot = _root, MavenExecutable = executable });

    private async Task<ConversionParityReport> ReadParityAsync() =>
        JsonSerializer.Deserialize<ConversionParityReport>(
            await File.ReadAllTextAsync(Path.Combine(OutputRoot, ConversionParityPostPass.ArtifactName)))!;

    private async Task<string> MavenAsync(string unix, string windows)
    {
        var path = Path.Combine(OutputRoot, OperatingSystem.IsWindows() ? "fake-maven.cmd" : "fake-maven");
        await File.WriteAllTextAsync(path, OperatingSystem.IsWindows() ? "@echo off\r\n" + windows : "#!/bin/sh\n" + unix);
        if (!OperatingSystem.IsWindows())
            File.SetUnixFileMode(path, UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);
        return path;
    }

    public void Dispose()
    {
        Environment.ExitCode = _originalExit;
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", _originalGate);
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", _originalThreshold);
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", _originalRounds);
        if (Directory.Exists(_root)) Directory.Delete(_root, true);
    }
}
