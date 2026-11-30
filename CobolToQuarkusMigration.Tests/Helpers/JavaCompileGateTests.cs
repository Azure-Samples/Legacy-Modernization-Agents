using System.Text.Json;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

[Collection("EnvironmentSensitive")]
public sealed class JavaCompileGateTests : IDisposable
{
    private readonly string _root = Path.Combine(Path.GetTempPath(), $"java-gate-{Guid.NewGuid():N}");
    private readonly int _originalExit = Environment.ExitCode;

    [Fact]
    public void Parse_KeepsUniqueCompilerDiagnosticsAndSourceLocations()
    {
        var file = Path.Combine(_root, "com", "example", "Record.java");
        Directory.CreateDirectory(Path.GetDirectoryName(file)!);
        File.WriteAllText(file, "class Record {}");
        var output = $"[ERROR] {file}:[12,4] duplicate class: example.Record\n" +
            $"[ERROR] {file}:[12,4] duplicate class: example.Record\n";
        JavaCompileGate.Parse(output, _root).Should().Equal(
            new CompilerDiagnostic("com/example/Record.java", 12, 4, "javac", "duplicate class: example.Record"));
    }

    [Fact]
    public async Task Build_MissingProjectOrMavenIsNotAccepted()
    {
        Directory.CreateDirectory(_root);
        var missingProject = await JavaCompileGate.BuildAsync(_root, TimeSpan.FromSeconds(1));
        missingProject.Compiled.Should().BeFalse();
        missingProject.Measured.Should().BeFalse();
        missingProject.ExitCode.Should().BeNull();
        missingProject.FailureReason.Should().Be("No pom.xml in the generated project.");
        await File.WriteAllTextAsync(Path.Combine(_root, "pom.xml"), "<project/>");
        var missingMaven = await JavaCompileGate.BuildAsync(_root, TimeSpan.FromSeconds(1),
            Path.Combine(_root, "missing-maven"));
        missingMaven.Compiled.Should().BeFalse();
        missingMaven.FailureReason.Should().NotBeNullOrWhiteSpace();
    }

    [Theory]
    [InlineData(0, true)]
    [InlineData(9, false)]
    public async Task Build_UsesActualExitEvenWithoutJavacDiagnostics(int exitCode, bool compiles)
    {
        var executable = await FakeMavenAsync($"printf 'build output\\n'\nexit {exitCode}\n",
            $"echo build output\r\nexit /b {exitCode}\r\n");
        var result = await JavaCompileGate.BuildAsync(_root, TimeSpan.FromSeconds(5), executable);
        result.Compiled.Should().Be(compiles);
        result.Measured.Should().BeTrue();
        result.ExitCode.Should().Be(exitCode);
        result.Errors.Should().BeEmpty();
        (await File.ReadAllTextAsync(Path.Combine(_root, "java-build.log"))).Should().Contain("build output");
    }

    [Fact]
    public async Task Build_TimeoutAndCancellationDoNotBecomeSuccess()
    {
        var executable = await FakeMavenAsync("sleep 20\n", "ping -n 21 127.0.0.1 >nul\r\n");
        var timeout = await JavaCompileGate.BuildAsync(_root, TimeSpan.FromMilliseconds(100), executable);
        timeout.Compiled.Should().BeFalse();
        timeout.Measured.Should().BeFalse();
        timeout.FailureReason.Should().Contain("exceeded");
        using var cancellation = new CancellationTokenSource(TimeSpan.FromMilliseconds(100));
        await FluentActions.Awaiting(() => JavaCompileGate.RunAsync(_root, new(), NullLogger.Instance,
            cancellation.Token, executable)).Should().ThrowAsync<OperationCanceledException>();
        var persisted = JsonSerializer.Deserialize<JavaCompileResult>(
            await File.ReadAllTextAsync(Path.Combine(_root, "java-compile-status.json")))!;
        persisted.Compiled.Should().BeFalse();
        persisted.FailureReason.Should().Contain("cancelled");
        Environment.ExitCode.Should().Be(JavaCompileGate.FailureExitCode);
    }

    [Theory]
    [InlineData("package other; public class Record { public int getValue() { return 1; } }")]
    [InlineData("package example; class Record { public int getValue() { return 1; } }")]
    [InlineData("package example; public class Record { /* public int getValue() { return 1; } */ }")]
    public void Guard_RejectsPackageTypeOrApiLoss(string candidate)
    {
        JavaCompileGate.RejectCandidate(
            "package example; public class Record { public int getValue() { return 1; } }",
            candidate, preserveAllTypes: true).Should().NotBeNull();
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task Run_RemeasuresRepairsAndRollsBackWithoutCompilerImprovement(bool improves)
    {
        var original = "public class Record { int value = broken; }";
        var candidate = "public class Record { int value = 1; }";
        var executable = await FakeMavenAsync(
            (improves ? "if ! grep -q broken Record.java; then exit 0; fi\n" : "") +
            "printf '[ERROR] Record.java:[1,1] cannot find symbol: broken\\n'\nexit 1\n",
            (improves ? "findstr broken Record.java >nul\r\nif errorlevel 1 exit /b 0\r\n" : "") +
            "echo [ERROR] Record.java:[1,1] cannot find symbol: broken\r\nexit /b 1\r\n");
        var source = Path.Combine(_root, "source.cpy");
        var generated = Path.Combine(_root, "Record.java");
        await File.WriteAllTextAsync(source, "       01 RECORD.\n          05 VALUE PIC 9 VALUE 1.");
        await File.WriteAllTextAsync(generated, original);
        var calls = 0;
        var result = await JavaCompileGate.RunAsync(_root, new CompileGateSettings { MaxRepairRounds = 1 },
            NullLogger.Instance, executable: executable,
            generatedFiles: [new CodeFile { FilePath = generated, OriginalSourcePath = source, OriginalCobolFileName = "source.cpy" }],
            repair: request =>
            {
                request.Source.Should().Contain("VALUE 1");
                request.RelatedFiles.Should().ContainKey(Path.Combine(_root, "pom.xml"));
                request.CompilerDiagnostics.Should().ContainSingle()
                    .Which.Message.Should().Be("cannot find symbol: broken");
                calls++;
                return Task.FromResult<IReadOnlyDictionary<string, string>?>(
                    new Dictionary<string, string> { [generated] = candidate });
            });
        calls.Should().Be(1);
        result.Compiled.Should().Be(improves);
        result.Measured.Should().BeTrue();
        result.RepairRounds.Should().Be(1);
        (await File.ReadAllTextAsync(generated)).Should().Be(improves ? candidate : original);
        var persisted = JsonSerializer.Deserialize<JavaCompileResult>(
            await File.ReadAllTextAsync(Path.Combine(_root, "java-compile-status.json")))!;
        persisted.Compiled.Should().Be(improves);
        persisted.ExitCode.Should().Be(improves ? 0 : 1);
        persisted.Rounds.Should().HaveCount(2);
        persisted.Rounds[0].Errors.Should().ContainSingle()
            .Which.Message.Should().Be("cannot find symbol: broken");
        persisted.Rounds[1].RolledBack.Should().Be(!improves);
        (await File.ReadAllTextAsync(Path.Combine(_root, "java-build.round-0.log")))
            .Should().Contain("cannot find symbol: broken");
    }

    [Fact]
    public async Task Run_RevertsACandidateThatBreaksSyntax_AndKeepsTheOtherFixes()
    {
        // A syntax error stops javac before symbol checks, so a broken file would look like "1 error left".
        var executable = await FakeMavenAsync(
            "if grep -q SYNTAX A.java B.java; then printf \"[ERROR] B.java:[1,1] ';' expected\\n\"; exit 1; fi\n" +
            "n=0\nfor f in A.java B.java; do if grep -q broken $f; then printf \"[ERROR] $f:[1,1] cannot find symbol: broken\\n\"; n=1; fi; done\nexit $n\n",
            "findstr SYNTAX A.java B.java >nul\r\nif not errorlevel 1 (echo [ERROR] B.java:[1,1] ';' expected& exit /b 1)\r\n" +
            "set n=0\r\nfindstr broken A.java >nul\r\nif not errorlevel 1 (echo [ERROR] A.java:[1,1] cannot find symbol: broken& set n=1)\r\n" +
            "findstr broken B.java >nul\r\nif not errorlevel 1 (echo [ERROR] B.java:[1,1] cannot find symbol: broken& set n=1)\r\nexit /b %n%\r\n");
        var files = new List<CodeFile>();
        foreach (var name in new[] { "A", "B" })
        {
            var source = Path.Combine(_root, $"{name}.cbl");
            await File.WriteAllTextAsync(source, "       PROCEDURE DIVISION.");
            await File.WriteAllTextAsync(Path.Combine(_root, $"{name}.java"), $"public class {name} {{ int v = broken; }}");
            files.Add(new CodeFile { FilePath = Path.Combine(_root, $"{name}.java"), OriginalSourcePath = source, OriginalCobolFileName = $"{name}.cbl" });
        }
        var fixedA = "public class A { int v = 1; }";

        var result = await JavaCompileGate.RunAsync(_root, new CompileGateSettings { MaxRepairRounds = 1 },
            NullLogger.Instance, executable: executable, generatedFiles: files,
            repair: request => Task.FromResult<IReadOnlyDictionary<string, string>?>(
                request.Program == "A.cbl"
                    ? new Dictionary<string, string> { [files[0].FilePath] = fixedA }
                    : new Dictionary<string, string> { [files[1].FilePath] = "public class B { int v = 1 SYNTAX }" }));

        (await File.ReadAllTextAsync(files[0].FilePath)).Should().Be(fixedA);
        (await File.ReadAllTextAsync(files[1].FilePath)).Should().Be("public class B { int v = broken; }");
        result.Errors.Should().ContainSingle().Which.File.Should().Be("B.java");
        result.Errors[0].Message.Should().Be("cannot find symbol: broken");
        result.Rounds.Should().HaveCount(2);
        result.Rounds[1].RolledBack.Should().BeFalse();
    }

    [Theory]
    [InlineData("public class Record {}", "rejected because public or protected fields lost")]
    [InlineData("public class Record { public int value = broken + 1; }", "not fewer than the 1 before")]
    public async Task Run_ANotKeptRoundIsFollowedByAnotherThatIsToldWhy(string firstCandidate, string reason)
    {
        var executable = await FakeMavenAsync(
            "if ! grep -q broken Record.java; then exit 0; fi\n" +
            "printf '[ERROR] Record.java:[1,1] cannot find symbol: broken\\n'\nexit 1\n",
            "findstr broken Record.java >nul\r\nif errorlevel 1 exit /b 0\r\n" +
            "echo [ERROR] Record.java:[1,1] cannot find symbol: broken\r\nexit /b 1\r\n");
        var source = Path.Combine(_root, "RECORD.cpy");
        var generated = Path.Combine(_root, "Record.java");
        const string fixedRecord = "public class Record { public int value = 1; }";
        await File.WriteAllTextAsync(source, "       01 RECORD.\n          05 VALUE PIC 9 VALUE 1.");
        await File.WriteAllTextAsync(generated, "public class Record { public int value = broken; }");
        var requests = new List<ParityRepairRequest>();

        var result = await JavaCompileGate.RunAsync(_root, new CompileGateSettings { MaxRepairRounds = 3 },
            NullLogger.Instance, executable: executable,
            generatedFiles: [new CodeFile { FilePath = generated, OriginalSourcePath = source }],
            repair: request =>
            {
                requests.Add(request);
                return Task.FromResult<IReadOnlyDictionary<string, string>?>(
                    new Dictionary<string, string> { [generated] = requests.Count == 1 ? firstCandidate : fixedRecord });
            });

        result.Compiled.Should().BeTrue();
        requests.Should().HaveCount(2);
        requests[0].PreviousAttempt.Should().BeNull();
        requests[1].PreviousAttempt.Should().Contain(reason);
        (await File.ReadAllTextAsync(generated)).Should().Be(fixedRecord);
        result.Rounds.Should().HaveCount(3);
        result.Rounds[1].RolledBack.Should().BeTrue();
        result.Rounds[2].RolledBack.Should().BeFalse();
    }

    [Fact]
    public async Task Run_ShowsRepairTheTypeAMissingMemberWasLookedUpOn_EvenInAnotherPackage()
    {
        var executable = await FakeMavenAsync(
            "if ! grep -q getCommAccno app/Ui.java; then exit 0; fi\n" +
            "printf '[ERROR] app/Ui.java:[3,9] cannot find symbol\\n[ERROR]   symbol:   method getCommAccno()\\n" +
            "[ERROR]   location: variable src of type shared.Account\\n'\nexit 1\n",
            "findstr getCommAccno app\\Ui.java >nul\r\nif errorlevel 1 exit /b 0\r\n" +
            "echo [ERROR] app/Ui.java:[3,9] cannot find symbol\r\necho [ERROR]   symbol:   method getCommAccno()\r\n" +
            "echo [ERROR]   location: variable src of type shared.Account\r\nexit /b 1\r\n");
        Directory.CreateDirectory(Path.Combine(_root, "app"));
        Directory.CreateDirectory(Path.Combine(_root, "shared"));
        var account = Path.Combine(_root, "shared", "Account.java");
        await File.WriteAllTextAsync(account,
            "package shared;\npublic class Account {\n    private long accno;\n    public long getAccountAccno() {\n        return accno;\n    }\n}\n");
        var ui = Path.Combine(_root, "app", "Ui.java");
        var source = Path.Combine(_root, "UI.cbl");
        await File.WriteAllTextAsync(source, "       PROCEDURE DIVISION.");
        await File.WriteAllTextAsync(ui, "package app;\npublic class Ui {\n long a(shared.Account src) { return src.getCommAccno(); }\n}\n");
        ParityRepairRequest? seen = null;

        var result = await JavaCompileGate.RunAsync(_root, new CompileGateSettings { MaxRepairRounds = 1 },
            NullLogger.Instance, executable: executable,
            generatedFiles: [new CodeFile { FilePath = ui, OriginalSourcePath = source }],
            repair: request =>
            {
                seen = request;
                return Task.FromResult<IReadOnlyDictionary<string, string>?>(new Dictionary<string, string>
                {
                    [ui] = "package app;\npublic class Ui {\n long a(shared.Account src) { return src.getAccountAccno(); }\n}\n"
                });
            });

        result.Compiled.Should().BeTrue();
        seen!.CompilerDiagnostics.Should().ContainSingle().Which.Message.Should()
            .Be("cannot find symbol: method getCommAccno() (location: variable src of type shared.Account)");
        seen.RelatedFiles.Should().ContainKey(account);
        seen.RelatedFiles![account].Should().Contain("public long getAccountAccno()").And.NotContain("private long accno");
    }

    // A parse error hid a constructor mismatch until the last round fixed it, so repair never saw it;
    // and when it did, the message lacked javac's required/found lines and the shared class it named.
    [Fact]
    public async Task Run_ErrorsRevealedByClearingParseErrorsGetARound_WithTheNamedSharedClassConstructors()
    {
        var executable = await FakeMavenAsync(
            "if grep -q SYNTAX app/Ui.java; then printf \"[ERROR] app/Ui.java:[2,1] ';' expected\\n\"; exit 1; fi\n" +
            "if ! grep -q 'new shared.Token()' app/Ui.java; then exit 0; fi\n" +
            "for line in 3 4; do printf \"[ERROR] app/Ui.java:[$line,30] constructor Token in class shared.Token cannot be applied to given types;\\n" +
            "  required: long\\n  found:    no arguments\\n  reason: actual and formal argument lists differ in length\\n\"; done\nexit 1\n",
            "findstr SYNTAX app\\Ui.java >nul\r\nif not errorlevel 1 (echo [ERROR] app/Ui.java:[2,1] ';' expected& exit /b 1)\r\n" +
            "findstr /C:\"new shared.Token()\" app\\Ui.java >nul\r\nif errorlevel 1 exit /b 0\r\n" +
            "for %%l in (3 4) do (\r\necho [ERROR] app/Ui.java:[%%l,30] constructor Token in class shared.Token cannot be applied to given types;\r\n" +
            "echo [ERROR]   required: long\r\necho [ERROR]   found:    no arguments\r\n" +
            "echo [ERROR]   reason: actual and formal argument lists differ in length\r\n)\r\nexit /b 1\r\n");
        Directory.CreateDirectory(Path.Combine(_root, "app"));
        Directory.CreateDirectory(Path.Combine(_root, "shared"));
        var token = Path.Combine(_root, "shared", "Token.java");
        await File.WriteAllTextAsync(token, "package shared;\npublic final class Token {\n    private long value;\n" +
            "    private Token(long value) {\n        this.value = value;\n    }\n" +
            "    public static Token fromImage(String image) {\n        return new Token(image.length());\n    }\n}\n");
        var ui = Path.Combine(_root, "app", "Ui.java");
        var source = Path.Combine(_root, "UI.cbl");
        await File.WriteAllTextAsync(source, "       PROCEDURE DIVISION.");
        const string body = "\n Object a = new shared.Token();\n Object b = new shared.Token();\n}\n";
        await File.WriteAllTextAsync(ui, "package app;\npublic class Ui { SYNTAX" + body);
        var requests = new List<ParityRepairRequest>();

        var result = await JavaCompileGate.RunAsync(_root, new CompileGateSettings { MaxRepairRounds = 1 },
            NullLogger.Instance, executable: executable,
            generatedFiles: [new CodeFile { FilePath = ui, OriginalSourcePath = source }],
            repair: request =>
            {
                requests.Add(request);
                var candidate = requests.Count == 1
                    ? "package app;\npublic class Ui {" + body
                    : "package app;\npublic class Ui {\n Object a = shared.Token.fromImage(\"\");\n Object b = shared.Token.fromImage(\"\");\n}\n";
                return Task.FromResult<IReadOnlyDictionary<string, string>?>(new Dictionary<string, string> { [ui] = candidate });
            });

        result.Compiled.Should().BeTrue();
        result.RepairRounds.Should().Be(2);
        result.Rounds[1].RolledBack.Should().BeFalse("clearing the only parse error is progress even though javac then reports more errors");
        requests.Should().HaveCount(2);
        requests[1].CompilerDiagnostics![0].Message.Should().Be(
            "constructor Token in class shared.Token cannot be applied to given types; (required: long; found: no arguments; "
            + "reason: actual and formal argument lists differ in length)");
        requests[1].RelatedFiles![token].Should().Contain("private Token(long value)")
            .And.Contain("public static Token fromImage(String image)").And.NotContain("private long value");
    }

    // A garbled declaration (`record Name junk(`) is the parse error under repair; requiring its first
    // word as a type name rejected every correct fix.
    [Fact]
    public void Guard_DoesNotRequireAGarbledDeclarationsNameAndNamesWhatWasLost()
    {
        const string before = "package example; public class Svc { public record Birth junk(int day) {} public record Other(int x) {} }";

        JavaCompileGate.RejectCandidate(before,
            "package example; public class Svc { public record BirthJunk(int day) {} public record Other(int x) {} }",
            preserveAllTypes: true).Should().BeNull();
        JavaCompileGate.RejectCandidate(before,
            "package example; public class Svc { public record BirthJunk(int day) {} }",
            preserveAllTypes: true).Should().Be("type declarations lost: Other");
    }

    [Fact]
    public void Guard_RejectsRemovalOfPublicField()
    {
        JavaCompileGate.RejectCandidate("public class Record { public int value; }",
            "public class Record {}").Should().Be("public or protected fields lost");
    }

    [Fact]
    public async Task Run_CancellationDuringCandidateBuildRestoresOriginalAndPersistsCancellation()
    {
        var executable = await FakeMavenAsync(
            "if grep -q candidate Record.java; then printf started > candidate-started; sleep 20; fi\n" +
            "printf '[ERROR] Record.java:[1,1] original failure\\n'\nexit 1\n",
            "findstr candidate Record.java >nul\r\nif not errorlevel 1 (\r\necho started > candidate-started\r\n" +
            "ping -n 21 127.0.0.1 >nul\r\n)\r\necho [ERROR] Record.java:[1,1] original failure\r\nexit /b 1\r\n");
        var generated = Path.Combine(_root, "Record.java");
        var source = Path.Combine(_root, "RECORD.cpy");
        const string original = "public class Record {}";
        await File.WriteAllTextAsync(generated, original);
        await File.WriteAllTextAsync(source, "       01 RECORD.");
        using var cancellation = new CancellationTokenSource(TimeSpan.FromSeconds(10));
        var run = JavaCompileGate.RunAsync(_root, new CompileGateSettings { MaxRepairRounds = 1 },
            NullLogger.Instance, cancellation.Token, executable,
            repair: _ => Task.FromResult<IReadOnlyDictionary<string, string>?>(
                new Dictionary<string, string> { [generated] = "public class Record { int candidate; }" }),
            generatedFiles: [new CodeFile { FilePath = generated, OriginalSourcePath = source }]);
        while (!File.Exists(Path.Combine(_root, "candidate-started")))
        {
            cancellation.Token.ThrowIfCancellationRequested();
            await Task.Delay(20, cancellation.Token);
        }
        cancellation.Cancel();
        await FluentActions.Awaiting(() => run).Should().ThrowAsync<OperationCanceledException>();
        (await File.ReadAllTextAsync(generated)).Should().Be(original);
        var status = JsonSerializer.Deserialize<JavaCompileResult>(
            await File.ReadAllTextAsync(Path.Combine(_root, "java-compile-status.json")))!;
        status.Compiled.Should().BeFalse();
        status.FailureReason.Should().Contain("cancelled");
        status.RepairRounds.Should().Be(1);
        status.Rounds.Should().ContainSingle().Which.Errors.Should().ContainSingle()
            .Which.Message.Should().Be("original failure");
    }

    [Fact]
    public async Task Run_AFileWhosePromptIsTooLargeIsNotAskedAgainInLaterRounds()
    {
        var executable = await FakeMavenAsync("printf '[ERROR] Record.java:[1,1] original failure\\n'\nexit 1\n",
            "echo [ERROR] Record.java:[1,1] original failure\r\nexit /b 1\r\n");
        var generated = Path.Combine(_root, "Record.java");
        var source = Path.Combine(_root, "RECORD.cpy");
        await File.WriteAllTextAsync(generated, "public class Record {}");
        await File.WriteAllTextAsync(source, "       01 RECORD.");
        var asked = 0;

        var result = await JavaCompileGate.RunAsync(_root, new CompileGateSettings { MaxRepairRounds = 3 },
            NullLogger.Instance, executable: executable,
            generatedFiles: [new CodeFile { FilePath = generated, OriginalSourcePath = source }],
            repair: _ =>
            {
                asked++;
                throw new PromptTooLargeException("model-x", 292_525, 272_000, tokensEstimated: false, sentToProvider: true);
            });

        asked.Should().Be(1, "the same prompt would be rejected again");
        result.Compiled.Should().BeFalse();
        result.RepairRounds.Should().Be(1);
        (await File.ReadAllTextAsync(generated)).Should().Be("public class Record {}");
    }

    [Fact]
    public async Task Run_DependencyResolutionFailureIsNotRepairableOrSuccessful()
    {
        var executable = await FakeMavenAsync("printf 'Could not resolve dependencies\\n'\nexit 1\n",
            "echo Could not resolve dependencies\r\nexit /b 1\r\n");
        var result = await JavaCompileGate.RunAsync(_root, new(), NullLogger.Instance, executable: executable,
            repair: _ => throw new InvalidOperationException("Repair must not run for dependency resolution."));
        result.Compiled.Should().BeFalse();
        result.ExitCode.Should().Be(1);
        result.RepairRounds.Should().Be(0);
        Environment.ExitCode.Should().Be(JavaCompileGate.FailureExitCode);
    }

    private async Task<string> FakeMavenAsync(string unix, string windows)
    {
        Directory.CreateDirectory(_root);
        await File.WriteAllTextAsync(Path.Combine(_root, "pom.xml"), "<project/>");
        var executable = Path.Combine(_root, OperatingSystem.IsWindows() ? "fake-maven.cmd" : "fake-maven");
        await File.WriteAllTextAsync(executable, OperatingSystem.IsWindows()
            ? "@echo off\r\n" + windows : "#!/bin/sh\n" + unix);
        if (!OperatingSystem.IsWindows())
            File.SetUnixFileMode(executable, UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);
        return executable;
    }

    public void Dispose()
    {
        Environment.ExitCode = _originalExit;
        if (Directory.Exists(_root)) Directory.Delete(_root, true);
    }
}
