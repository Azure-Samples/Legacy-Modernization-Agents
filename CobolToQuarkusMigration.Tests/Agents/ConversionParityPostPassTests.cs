using System.Globalization;
using System.Text.Json;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Tests.Helpers;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents;

[Collection("EnvironmentSensitive")]
public class ConversionParityPostPassTests : IDisposable
{
    private readonly string? _originalThreshold = Environment.GetEnvironmentVariable("MIN_PROGRAM_SCORE");
    private readonly string? _originalGate = Environment.GetEnvironmentVariable("ON_LOW_SCORE");
    private readonly int _originalExitCode = Environment.ExitCode;
    private readonly string? _originalRepairRounds = Environment.GetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS");
    private readonly string? _originalRepairParallel = Environment.GetEnvironmentVariable(ConversionParityPostPass.MaxParallelRepairsVariable);

    public void Dispose()
    {
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", _originalThreshold);
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", _originalGate);
        Environment.ExitCode = _originalExitCode;
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", _originalRepairRounds);
        Environment.SetEnvironmentVariable(ConversionParityPostPass.MaxParallelRepairsVariable, _originalRepairParallel);
        AssistedConversionScope.Clear();
    }

    [Theory]
    [InlineData(1)]
    [InlineData(3)]
    public async Task RunAsync_RepairsProgramsConcurrentlyUpToTheLimitAndKeepsProgramOrder(int limit)
    {
        var root = Path.Combine(Path.GetTempPath(), $"parity-parallel-{Guid.NewGuid():N}");
        var sourceRoot = Path.Combine(root, "source");
        Directory.CreateDirectory(sourceRoot);
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "0.75");
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", "1");
        Environment.SetEnvironmentVariable(ConversionParityPostPass.MaxParallelRepairsVariable, limit.ToString(CultureInfo.InvariantCulture));
        string[] names = ["ALPHA", "BRAVO", "CHARLIE", "DELTA", "ECHO"];
        try
        {
            var files = new List<CobolToQuarkusMigration.Models.CodeFile>();
            foreach (var name in names)
            {
                var source = Path.Combine(sourceRoot, name + ".cpy");
                await File.WriteAllTextAsync(source, $"       01 RECORD.\n          05 {name}-AMOUNT PIC 9(4).\n");
                var output = Path.Combine(root, name + ".java");
                await File.WriteAllTextAsync(output, "package example; class Record { int unrelated; }");
                files.Add(new() { FilePath = output, OriginalSourcePath = source });
            }
            var inFlight = 0;
            var maxInFlight = 0;
            await ConversionParityPostPass.RunAsync(files, root, "Java",
                sourcePrograms: files.Select(file => file.OriginalSourcePath), repositoryRoot: root,
                sourceDirectory: sourceRoot, repair: async request =>
                {
                    var now = Interlocked.Increment(ref inFlight);
                    lock (names) maxInFlight = Math.Max(maxInFlight, now);
                    var name = Path.GetFileNameWithoutExtension(request.Program);
                    // Earlier programs finish last, so completion order differs from program order.
                    await Task.Delay(40 * (names.Length - Array.IndexOf(names, name)));
                    Interlocked.Decrement(ref inFlight);
                    var field = char.ToLowerInvariant(name[0]) + name[1..].ToLowerInvariant() + "Amount";
                    return request.Files.ToDictionary(pair => pair.Key,
                        _ => $"package example; class Record {{ int unrelated; int {field}; }}");
                });

            maxInFlight.Should().Be(limit);
            var report = await ReadReportAsync(root);
            report.Programs.Select(program => program.Program).Should().Equal(names.Select(name => name + ".cpy"));
            report.Programs.Should().OnlyContain(program => program.AcceptedRepairs == 1 && program.Score == 1);
            files.Should().OnlyContain(file => file.Content.Contains("Amount;"));
        }
        finally { Directory.Delete(root, true); }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public async Task Repair_RevalidatesCandidateAndPreservesOriginalWhenItDoesNotImprove(bool improves)
    {
        var path = Path.Combine(Path.GetTempPath(), $"parity-repair-{Guid.NewGuid():N}.java");
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", "2");
        var before = "package example; class Record { int existingValue; }";
        var candidate = improves
            ? "package example; class Record { int existingValue; int requiredValue; }"
            : "package example; class Record { int existingValue; /* REQUIRED-VALUE */ }";
        var context = new CobolToQuarkusMigration.Helpers.StructuralContext
        {
            Provenance = CobolToQuarkusMigration.Helpers.StructuralProvenance.SourceDeclared,
            Context = new()
            {
                IsCopybook = true,
                DataStructure = [new() { Level = 5, Name = "REQUIRED-VALUE" }]
            }
        };
        ProgramParityResult Evaluate(IReadOnlyDictionary<string, string> files) =>
            ConversionParityValidator.Evaluate("RECORD.cpy", path,
                string.Join("\n", files.Values), context, null);
        var current = new Dictionary<string, string> { [path] = before };
        var calls = 0;
        try
        {
            await File.WriteAllTextAsync(path, before);
            var result = await ConversionParityPostPass.RepairAsync(Evaluate(current), "05 REQUIRED-VALUE PIC 9.",
                current, "Java", 0.75, request =>
                {
                    request.Source.Should().Be("05 REQUIRED-VALUE PIC 9.");
                    calls++;
                    return Task.FromResult<IReadOnlyDictionary<string, string>?>(
                        new Dictionary<string, string> { [path] = candidate });
                }, Evaluate);
            (await File.ReadAllTextAsync(path)).Should().Be(improves ? candidate : before);
            result.AcceptedRepairs.Should().Be(improves ? 1 : 0);
            calls.Should().Be(improves ? 1 : 2);
            result.RepairAttempts.Should().Be(calls);
        }
        finally { File.Delete(path); }
    }

    [Fact]
    public async Task Repair_AnEmptyAnswerDoesNotEndRepair_AndTheNextRoundIsToldWhy()
    {
        var path = Path.Combine(Path.GetTempPath(), $"parity-repair-{Guid.NewGuid():N}.java");
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", "2");
        const string before = "package example; class Record { int existingValue; }";
        const string candidate = "package example; class Record { int existingValue; int requiredValue; }";
        var context = new CobolToQuarkusMigration.Helpers.StructuralContext
        {
            Provenance = CobolToQuarkusMigration.Helpers.StructuralProvenance.SourceDeclared,
            Context = new()
            {
                IsCopybook = true,
                DataStructure = [new() { Level = 5, Name = "REQUIRED-VALUE" }]
            }
        };
        ProgramParityResult Evaluate(IReadOnlyDictionary<string, string> files) =>
            ConversionParityValidator.Evaluate("RECORD.cpy", path, string.Join("\n", files.Values), context, null);
        var current = new Dictionary<string, string> { [path] = before };
        var requests = new List<ParityRepairRequest>();
        try
        {
            await File.WriteAllTextAsync(path, before);
            var result = await ConversionParityPostPass.RepairAsync(Evaluate(current), "05 REQUIRED-VALUE PIC 9.",
                current, "Java", 0.75, request =>
                {
                    requests.Add(request);
                    return Task.FromResult<IReadOnlyDictionary<string, string>?>(requests.Count == 1
                        ? null : new Dictionary<string, string> { [path] = candidate });
                }, Evaluate);
            result.AcceptedRepairs.Should().Be(1);
            result.RepairAttempts.Should().Be(2);
            requests[0].PreviousAttempt.Should().BeNull();
            requests[1].PreviousAttempt.Should().Be("Repair produced no usable candidate.");
            (await File.ReadAllTextAsync(path)).Should().Be(candidate);
        }
        finally { File.Delete(path); }
    }

    [Fact]
    public async Task Repair_APromptTooLargeForTheModelEndsRepairWithAPlainNote()
    {
        var path = Path.Combine(Path.GetTempPath(), $"parity-repair-{Guid.NewGuid():N}.java");
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", "3");
        const string before = "package example; class Record { int existingValue; }";
        var context = new CobolToQuarkusMigration.Helpers.StructuralContext
        {
            Provenance = CobolToQuarkusMigration.Helpers.StructuralProvenance.SourceDeclared,
            Context = new() { IsCopybook = true, DataStructure = [new() { Level = 5, Name = "REQUIRED-VALUE" }] }
        };
        ProgramParityResult Evaluate(IReadOnlyDictionary<string, string> files) =>
            ConversionParityValidator.Evaluate("RECORD.cpy", path, string.Join("\n", files.Values), context, null);
        var current = new Dictionary<string, string> { [path] = before };
        var asked = 0;
        try
        {
            await File.WriteAllTextAsync(path, before);
            var result = await ConversionParityPostPass.RepairAsync(Evaluate(current), "05 REQUIRED-VALUE PIC 9.",
                current, "Java", 0.75, _ =>
                {
                    asked++;
                    throw new CobolToQuarkusMigration.Agents.Infrastructure.PromptTooLargeException(
                        "model-x", 292_525, 272_000, tokensEstimated: false, sentToProvider: true);
                }, Evaluate);
            asked.Should().Be(1, "the next round would send the same prompt");
            result.RepairAttempts.Should().Be(1);
            result.RepairNote.Should().Be("Repair stopped: prompt too large for model-x: 292,525 tokens, limit 272,000. "
                + "The model did not run. Original output retained.");
            (await File.ReadAllTextAsync(path)).Should().Be(before);
        }
        finally { File.Delete(path); }
    }

    [Fact]
    public async Task Repair_RunsBatchesInOrderKeepingGoodOnesAndRollingBackABadOne()
    {
        var path = Path.Combine(Path.GetTempPath(), $"parity-repair-{Guid.NewGuid():N}.java");
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", "1");
        const string before = "package example; class Record { int existingValue; }";
        var context = new CobolToQuarkusMigration.Helpers.StructuralContext
        {
            Provenance = CobolToQuarkusMigration.Helpers.StructuralProvenance.SourceDeclared,
            Context = new()
            {
                IsCopybook = true,
                DataStructure =
                [
                    new() { Level = 5, Name = "FIRST-VALUE" }, new() { Level = 5, Name = "SECOND-VALUE" },
                    new() { Level = 5, Name = "THIRD-VALUE" }, new() { Level = 5, Name = "HUGE-VALUE" },
                ]
            }
        };
        ProgramParityResult Evaluate(IReadOnlyDictionary<string, string> files) =>
            ConversionParityValidator.Evaluate("RECORD.cpy", path, string.Join("\n", files.Values), context, null);
        var current = new Dictionary<string, string> { [path] = before };
        var start = Evaluate(current);
        string Key(string symbol) => ParityRepairFocus.GapKey(start.Gaps.Single(gap => gap.Symbol == symbol));
        var requests = new List<ParityRepairRequest>();
        var progress = new List<string>();
        try
        {
            await File.WriteAllTextAsync(path, before);
            var result = await ConversionParityPostPass.RepairAsync(start, "05 FIRST-VALUE PIC 9.", current, "Java", 0.99,
                request =>
                {
                    requests.Add(request);
                    var java = request.Files[path];
                    return request.Batch switch
                    {
                        null => throw new RepairBatchesRequiredException(
                            [[Key("FIRST-VALUE")], [Key("SECOND-VALUE")], [Key("THIRD-VALUE")]], [Key("HUGE-VALUE")], "too big"),
                        { Number: 1 } => Task.FromResult<IReadOnlyDictionary<string, string>?>(
                            new Dictionary<string, string> { [path] = java.Replace("}", " int firstValue; }") }),
                        // Not an improvement, so this batch is rolled back.
                        { Number: 2 } => Task.FromResult<IReadOnlyDictionary<string, string>?>(
                            new Dictionary<string, string> { [path] = java.Replace("}", " /* SECOND-VALUE */ }") }),
                        _ => Task.FromResult<IReadOnlyDictionary<string, string>?>(
                            new Dictionary<string, string> { [path] = java.Replace("}", " int thirdValue; }") }),
                    };
                }, Evaluate, progress: progress.Add);

            requests.Select(r => r.Batch?.Label).Should().Equal(null, "batch 1/3", "batch 2/3", "batch 3/3");
            requests[3].Files[path].Should().Contain("firstValue").And.NotContain("SECOND-VALUE", "each batch sees the files as kept so far");
            var saved = await File.ReadAllTextAsync(path);
            saved.Should().Contain("firstValue").And.Contain("thirdValue").And.NotContain("SECOND-VALUE");
            result.AcceptedRepairs.Should().Be(2);
            result.RepairAttempts.Should().Be(1);
            result.RepairBatches.Should().Be(3);
            result.TooLargeToRepair.Should().Equal(Key("HUGE-VALUE"));
            result.RepairNote.Should().Contain("2 of 3 batch(es) kept").And.Contain("Too large to repair even alone: " + Key("HUGE-VALUE"));
            progress.Should().Equal("Repairing RECORD.cpy batch 1/3 (1 gap(s))", "Repairing RECORD.cpy batch 2/3 (1 gap(s))",
                "Repairing RECORD.cpy batch 3/3 (1 gap(s))");
        }
        finally { File.Delete(path); }
    }

    [Fact]
    public async Task RunAsync_StrictGateRejectsPartiallyUnknownEvidenceAndArtifactWriteFailure()
    {
        var root = Path.Combine(Path.GetTempPath(), $"parity-strict-{Guid.NewGuid():N}");
        var sourceRoot = Path.Combine(root, "source");
        Directory.CreateDirectory(sourceRoot);
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "stop");
        Environment.ExitCode = 0;
        try
        {
            var knownSource = Path.Combine(sourceRoot, "KNOWN.cpy");
            await File.WriteAllTextAsync(knownSource, "       01 RECORD.\n          05 VALUE PIC 9.");
            var knownOutput = Path.Combine(root, "Known.java");
            var unknownOutput = Path.Combine(root, "Unknown.java");
            await File.WriteAllTextAsync(knownOutput, "class Known { int value; }");
            await File.WriteAllTextAsync(unknownOutput, "class Unknown { void run() {} }");
            var files = new[]
            {
                new CobolToQuarkusMigration.Models.CodeFile { FilePath = knownOutput, OriginalSourcePath = knownSource },
                new CobolToQuarkusMigration.Models.CodeFile
                    { FilePath = unknownOutput, OriginalSourcePath = Path.Combine(sourceRoot, "UNKNOWN.cbl") }
            };
            await ConversionParityPostPass.RunAsync(files, root, "Java",
                sourcePrograms: files.Select(file => file.OriginalSourcePath), repositoryRoot: root, sourceDirectory: sourceRoot);
            var report = await ReadReportAsync(root);
            report.EvaluatedCount.Should().Be(1);
            report.NotEvaluatedCount.Should().Be(1);
            report.BelowThresholdCount.Should().Be(0);
            Environment.ExitCode.Should().Be(ConversionParityPostPass.LowScoreExitCode);
            File.Delete(Path.Combine(root, ConversionParityPostPass.ArtifactName));
            Directory.CreateDirectory(Path.Combine(root, ConversionParityPostPass.ArtifactName));
            await FluentActions.Awaiting(() => ConversionParityPostPass.RunAsync(files, root, "Java",
                repositoryRoot: root, sourceDirectory: sourceRoot)).Should().ThrowAsync<Exception>()
                .Where(exception => exception is IOException || exception is UnauthorizedAccessException);
        }
        finally { Directory.Delete(root, true); }
    }

    [Fact]
    public async Task RunAsync_PathMetadataSeparatesSameNamedSourcesAndScoresCopybookFields()
    {
        var root = Path.Combine(Path.GetTempPath(), $"parity-identity-{Guid.NewGuid():N}");
        try
        {
            Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");
            var generated = new List<CobolToQuarkusMigration.Models.CodeFile>();
            foreach (var (directory, field) in new[] { ("first", "FIRST-VALUE"), ("second", "SECOND-VALUE") })
            {
                var source = Path.Combine(root, "source", directory, "SHARED.cpy");
                Directory.CreateDirectory(Path.GetDirectoryName(source)!);
                await File.WriteAllTextAsync(source, $"       01 RECORD.\n          05 {field} PIC 9(4).\n");
                var output = Path.Combine(root, directory + ".java");
                await File.WriteAllTextAsync(output, $"class Record {{ int {field.Replace("-", "")}; }}");
                generated.Add(new()
                {
                    FilePath = output,
                    OriginalCobolFileName = "SHARED.cpy",
                    OriginalSourcePath = source
                });
            }
            await ConversionParityPostPass.RunAsync(generated, root, "Java",
                sourcePrograms: generated.Select(f => f.OriginalSourcePath), repositoryRoot: root,
                sourceDirectory: Path.Combine(root, "source"));
            var report = await ReadReportAsync(root);
            report.Programs.Select(p => p.Program).Should().BeEquivalentTo("first/SHARED.cpy", "second/SHARED.cpy");
            report.Programs.Should().OnlyContain(p => p.Outcome == ParityOutcome.Evaluated && p.Score == 1);
            report.Programs.Should().OnlyContain(p => p.Axes.Single(a => a.Name == "procedures").Expected == 0);
            using var map = System.Text.Json.JsonDocument.Parse(
                await File.ReadAllTextAsync(Path.Combine(root, "generated-source-map.json")));
            map.RootElement.EnumerateArray().Select(row => row.GetProperty("source").GetString())
                .Should().BeEquivalentTo("first/SHARED.cpy", "second/SHARED.cpy");
            map.RootElement.EnumerateArray().Select(row => row.GetProperty("kind").GetString())
                .Should().OnlyContain(kind => kind == "copybook");
        }
        finally { if (Directory.Exists(root)) Directory.Delete(root, true); }
    }

    [Fact]
    public async Task RunAsync_RefusesToScoreOverwrittenOutputAgainstMultipleSources()
    {
        var root = Path.Combine(Path.GetTempPath(), $"parity-collision-{Guid.NewGuid():N}");
        Directory.CreateDirectory(root);
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");
        try
        {
            var output = Path.Combine(root, "Shared.java");
            await File.WriteAllTextAsync(output, "class Shared { int survivingValue; }");
            var files = new[]
            {
                new CobolToQuarkusMigration.Models.CodeFile { FilePath = output, OriginalSourcePath = Path.Combine(root, "first", "SHARED.cpy") },
                new CobolToQuarkusMigration.Models.CodeFile { FilePath = output, OriginalSourcePath = Path.Combine(root, "second", "SHARED.cpy") }
            };
            await ConversionParityPostPass.RunAsync(files, root, "Java",
                sourcePrograms: files.Select(file => file.OriginalSourcePath), repositoryRoot: root,
                sourceDirectory: root);
            var report = await ReadReportAsync(root);
            report.Programs.Should().HaveCount(2).And.OnlyContain(program =>
                program.Outcome == ParityOutcome.NotEvaluated && program.Score == null
                && program.NotEvaluatedReason!.Contains("multiple source identities"));
        }
        finally { Directory.Delete(root, true); }
    }

    [Fact]
    // Generated files record only the source basename, so two programs of the same name in
    // different folders merged into one entry and the second vanished from the report.
    public async Task RunAsync_RefusesToMergeProgramsSharingAFileName()
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");

        var dir = Path.Join(Path.GetTempPath(), $"parity-dupe-{Guid.NewGuid():N}");
        Directory.CreateDirectory(dir);
        try
        {
            var billing = Path.Join(dir, "BillingCustomer.java");
            var claims = Path.Join(dir, "ClaimsCustomer.java");
            await File.WriteAllTextAsync(billing, "class BillingCustomer { void billIt() {} }");
            await File.WriteAllTextAsync(claims, "class ClaimsCustomer { void claimIt() {} }");

            // Production passes cobolFiles.Select(f => f.FileName), and FileName is a basename,
            // so two programs in different folders arrive here as the same string twice.
            await ConversionParityPostPass.RunAsync(
                [Generated("BillingCustomer.java", billing, "CUSTOMER.cbl"),
                 Generated("ClaimsCustomer.java", claims, "CUSTOMER.cbl")],
                dir, "Java", null, ["CUSTOMER.cbl", "CUSTOMER.cbl"], repositoryRoot: dir);

            var program = (await ReadReportAsync(dir)).Programs.Should().ContainSingle().Subject;
            program.Outcome.Should().Be(ParityOutcome.NotEvaluated);
            program.NotEvaluatedReason.Should().Contain("2 source programs share the file name");
            program.Score.Should().BeNull();
        }
        finally
        {
            Directory.Delete(dir, true);
        }
    }

    [Fact]
    // Guards the test above: the same shape with one source program must still be measured,
    // or the collision check would be silently suppressing legitimate chunked splits.
    public async Task RunAsync_StillScoresOneProgramSplitAcrossFiles()
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");

        var dir = Path.Join(Path.GetTempPath(), $"parity-split-{Guid.NewGuid():N}");
        Directory.CreateDirectory(dir);
        try
        {
            var billing = Path.Join(dir, "BillingCustomer.java");
            var claims = Path.Join(dir, "ClaimsCustomer.java");
            await File.WriteAllTextAsync(billing, "class BillingCustomer { void billIt() {} }");
            await File.WriteAllTextAsync(claims, "class ClaimsCustomer { void claimIt() {} }");

            await ConversionParityPostPass.RunAsync(
                [Generated("BillingCustomer.java", billing, "CUSTOMER.cbl"),
                 Generated("ClaimsCustomer.java", claims, "CUSTOMER.cbl")],
                dir, "Java", null, ["CUSTOMER.cbl"], repositoryRoot: dir);

            var program = (await ReadReportAsync(dir)).Programs.Should().ContainSingle().Subject;
            program.NotEvaluatedReason.Should().NotContain("share the file name");
        }
        finally
        {
            Directory.Delete(dir, true);
        }
    }

    [Fact]
    public async Task RunAsync_StopGateFailsWhenNothingCouldBeEvaluated()
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "stop");
        Environment.ExitCode = 0;

        var dir = Path.Join(Path.GetTempPath(), $"parity-noeval-{Guid.NewGuid():N}");
        Directory.CreateDirectory(dir);
        try
        {
            var path = Path.Join(dir, "Thing.java");
            // Real output, but no structural context in a temp dir, so parity is unmeasurable.
            await File.WriteAllTextAsync(path, "public class Thing { void run() { } }");

            await ConversionParityPostPass.RunAsync(
                [new CobolToQuarkusMigration.Models.CodeFile
                {
                    FileName = "Thing.java", FilePath = path,
                    OriginalCobolFileName = "THING.cbl", Content = "x"
                }],
                dir, "Java", repositoryRoot: dir);

            var json = await File.ReadAllTextAsync(Path.Join(dir, ConversionParityPostPass.ArtifactName));
            json.Should().Contain("\"NotEvaluated\"", "the premise is that nothing was evaluable");

            Environment.ExitCode.Should().Be(
                ConversionParityPostPass.LowScoreExitCode,
                "exiting 0 would report no parity failures when parity was never measured");
        }
        finally
        {
            Directory.Delete(dir, recursive: true);
        }
    }

    [Theory]
    [InlineData("warn", 0)]
    [InlineData("stop", ConversionParityPostPass.LowScoreExitCode)]
    public async Task RunAsync_SetsExitCodeOnlyWhenGateIsStop(string gate, int expectedExitCode)
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", gate);
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "0.9");
        Environment.ExitCode = 0;

        var dir = Path.Join(Path.GetTempPath(), $"parity-gate-{Guid.NewGuid():N}");
        Directory.CreateDirectory(dir);
        try
        {
            var path = Path.Join(dir, "Thing.java");
            // A guard stub always scores 0, so it is below any non-zero threshold.
            await File.WriteAllTextAsync(path, "// CONVERSION DID NOT PRODUCE USABLE OUTPUT");

            await ConversionParityPostPass.RunAsync(
                [new CobolToQuarkusMigration.Models.CodeFile
                {
                    FileName = "Thing.java", FilePath = path,
                    OriginalCobolFileName = "THING.cbl", Content = "x"
                }],
                dir, "Java", repositoryRoot: dir);

            Environment.ExitCode.Should().Be(expectedExitCode);
            File.Exists(Path.Join(dir, ConversionParityPostPass.ArtifactName))
                .Should().BeTrue("the gate must not suppress the artifact");
        }
        finally
        {
            Directory.Delete(dir, recursive: true);
        }
    }

    [Fact]
    public void ReadThreshold_Unset_UsesDefault()
    {
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", null);

        ConversionParityPostPass.ReadThreshold().Should().Be(0.75);
    }

    [Theory]
    [InlineData("0.9", 0.9)]
    [InlineData("0", 0.0)]
    [InlineData("1", 1.0)]
    [InlineData("2.5", 1.0)]
    [InlineData("-3", 0.0)]
    public void ReadThreshold_ParsesAndClamps(string raw, double expected)
    {
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", raw);

        ConversionParityPostPass.ReadThreshold().Should().Be(expected);
    }

    [Fact]
    public void ReadThreshold_Unparseable_FallsBackToDefault()
    {
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "high");

        ConversionParityPostPass.ReadThreshold().Should().Be(0.75);
    }

    [Theory]
    [InlineData(null, ConversionParityPostPass.ParityGate.Warn)]
    [InlineData("warn", ConversionParityPostPass.ParityGate.Warn)]
    [InlineData("stop", ConversionParityPostPass.ParityGate.Stop)]
    [InlineData("STOP", ConversionParityPostPass.ParityGate.Stop)]
    [InlineData("abort", ConversionParityPostPass.ParityGate.Warn)]
    internal void ReadGate_ParsesKnownValuesAndDefaultsToWarn(
        string? raw, ConversionParityPostPass.ParityGate expected)
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", raw);

        ConversionParityPostPass.ReadGate().Should().Be(expected);
    }

    [Fact]
    public void BuildReport_NotEvaluatedProgramsAreExcludedFromTheAverage()
    {
        var report = ConversionParityPostPass.BuildReport(
            new List<ProgramParityResult>
            {
                Evaluated("A.cbl", 1.0),
                Evaluated("B.cbl", 0.5),
                new() { Program = "C.cbl", Outcome = ParityOutcome.NotEvaluated, NotEvaluatedReason = "no context" },
            },
            "Java", 0.75, ConversionParityPostPass.ParityGate.Warn);

        report.EvaluatedCount.Should().Be(2);
        report.NotEvaluatedCount.Should().Be(1);
        report.AverageScore.Should().Be(0.75);
        report.BelowThresholdCount.Should().Be(1);
    }

    [Fact]
    public void BuildMarkdown_ListsNotEvaluatedProgramsRatherThanImplyingSuccess()
    {
        var report = ConversionParityPostPass.BuildReport(
            new List<ProgramParityResult>
            {
                Evaluated("A.cbl", 1.0),
                new() { Program = "C.cbl", Outcome = ParityOutcome.NotEvaluated, NotEvaluatedReason = "no structural context" },
            },
            "Java", 0.75, ConversionParityPostPass.ParityGate.Warn);

        var markdown = ConversionParityPostPass.BuildMarkdown(report);

        markdown.Should().Contain("Not evaluated");
        markdown.Should().Contain("C.cbl");
        markdown.Should().Contain("no structural context");
        markdown.Should().Contain("not evidence of a good conversion");
    }

    [Fact]
    public void BuildMarkdown_NothingEvaluated_DoesNotClaimSuccess()
    {
        var report = ConversionParityPostPass.BuildReport(
            new List<ProgramParityResult>
            {
                new() { Program = "C.cbl", Outcome = ParityOutcome.NotEvaluated, NotEvaluatedReason = "no context" },
            },
            "Java", 0.75, ConversionParityPostPass.ParityGate.Warn);

        var markdown = ConversionParityPostPass.BuildMarkdown(report);

        markdown.Should().Contain("No program could be evaluated");
        markdown.Should().NotContain("meet the threshold");
        markdown.Should().Contain("doctor.sh rekt-full");
    }

    [Fact]
    public void BuildMarkdown_BelowThreshold_NamesTheMissingSymbols()
    {
        var low = new ProgramParityResult
        {
            Program = "B.cbl",
            Outcome = ParityOutcome.Evaluated,
            Score = 0.4,
            GeneratedFile = "/tmp/out/B.java",
            Gaps = new List<ParityGap>
            {
                new() { Axis = "procedures", Symbol = "2000-PROCESS-CUSTOMER", Kind = ParityGapKind.Missing },
                new() { Axis = "sqlTables", Symbol = "CUSTOMER_MASTER", Kind = ParityGapKind.Missing, Detail = "SELECT, UPDATE" },
                new() { Axis = "procedures", Symbol = "3000-EXIT", Kind = ParityGapKind.PossiblyRenamedOrMerged },
            },
        };

        var report = ConversionParityPostPass.BuildReport(
            new List<ProgramParityResult> { low }, "Java", 0.75, ConversionParityPostPass.ParityGate.Warn);

        var markdown = ConversionParityPostPass.BuildMarkdown(report);

        markdown.Should().Contain("2000-PROCESS-CUSTOMER");
        markdown.Should().Contain("CUSTOMER_MASTER");
        markdown.Should().Contain("SELECT, UPDATE");
        // Comment-only survivors are not losses, so they must not appear in the missing list.
        markdown.Should().NotContain("3000-EXIT");
    }

    [Fact]
    // The threshold the report prints is meant to be copied into MIN_PROGRAM_SCORE, which is
    // parsed invariantly. Under a comma-decimal culture a localised value would not round-trip.
    public void BuildMarkdown_FormatsNumbersInvariantlyUnderAnyCulture()
    {
        var original = CultureInfo.CurrentCulture;
        try
        {
            CultureInfo.CurrentCulture = new CultureInfo("de-DE");

            var report = ConversionParityPostPass.BuildReport(
                new List<ProgramParityResult> { Evaluated("A.cbl", 0.94) },
                "Java", 0.75, ConversionParityPostPass.ParityGate.Warn);

            var markdown = ConversionParityPostPass.BuildMarkdown(report);

            markdown.Should().Contain("MIN_PROGRAM_SCORE=0.75");
            markdown.Should().Contain("0.94");
            markdown.Should().NotContain("0,75");
            markdown.Should().NotContain("0,94");
        }
        finally
        {
            CultureInfo.CurrentCulture = original;
        }
    }

    [Fact]
    public void BuildMarkdown_StatesThatParityIsStructuralNotBehavioural()
    {
        var report = ConversionParityPostPass.BuildReport(
            new List<ProgramParityResult> { Evaluated("A.cbl", 1.0) },
            "Java", 0.75, ConversionParityPostPass.ParityGate.Warn);

        ConversionParityPostPass.BuildMarkdown(report)
            .Should().Contain("not behavioural equivalence");
    }

    [Fact]
    // Chunked assembly emits one file per generated class, all carrying the same source. Scoring
    // them individually reported a correct service/DTO split as several deficient conversions.
    public async Task RunAsync_ScoresAllFilesOfOneProgramTogether()
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "0.75");

        var dir = Path.Join(Path.GetTempPath(), $"parity-group-{Guid.NewGuid():N}");
        Directory.CreateDirectory(dir);
        try
        {
            var service = Path.Join(dir, "CustomerService.java");
            var dto = Path.Join(dir, "CustomerDto.java");
            await File.WriteAllTextAsync(service, "class CustomerService { void mainLogic() {} }");
            await File.WriteAllTextAsync(dto, "class CustomerDto { int customerTotal; }");

            await ConversionParityPostPass.RunAsync(
                [Generated("CustomerService.java", service, "CUSTOMER-INQUIRY.cbl"),
                 Generated("CustomerDto.java", dto, "CUSTOMER-INQUIRY.cbl")],
                dir, "Java", repositoryRoot: dir);

            var report = await ReadReportAsync(dir);
            report.Programs.Should().ContainSingle()
                .Which.Program.Should().Be("CUSTOMER-INQUIRY.cbl");
        }
        finally
        {
            Directory.Delete(dir, recursive: true);
        }
    }

    [Fact]
    // A source that produced no output at all is the worst parity failure there is, and it was
    // invisible while the report only walked generated files.
    public async Task RunAsync_ReportsSourceProgramsThatProducedNoOutput()
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "stop");
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "0.75");
        Environment.ExitCode = 0;

        var dir = Path.Join(Path.GetTempPath(), $"parity-missing-{Guid.NewGuid():N}");
        Directory.CreateDirectory(dir);
        try
        {
            var path = Path.Join(dir, "Converted.java");
            await File.WriteAllTextAsync(path, "class Converted {}");

            await ConversionParityPostPass.RunAsync(
                [Generated("Converted.java", path, "CONVERTED.cbl")],
                dir, "Java",
                sourcePrograms: new[] { "CONVERTED.cbl", "NEVER-CONVERTED.cbl" }, repositoryRoot: dir);

            var report = await ReadReportAsync(dir);
            var missing = report.Programs.Single(p => p.Program == "NEVER-CONVERTED.cbl");

            missing.Outcome.Should().Be(ParityOutcome.Evaluated);
            missing.Score.Should().Be(0);
            missing.Gaps.Should().ContainSingle()
                .Which.Detail.Should().Contain("no output file");

            Environment.ExitCode.Should().Be(ConversionParityPostPass.LowScoreExitCode);
        }
        finally
        {
            Directory.Delete(dir, recursive: true);
        }
    }

    [Theory]
    [InlineData("NaN")]
    [InlineData("Infinity")]
    // Every comparison against NaN is false, so an unparseable-but-accepted threshold silently
    // disabled the gate rather than falling back to the default.
    public void ReadThreshold_RejectsNonFiniteValues(string raw)
    {
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", raw);
        ConversionParityPostPass.ReadThreshold().Should().Be(0.75);
    }

    [Fact]
    public async Task RunAsync_IncrementalCarriesUnchangedParityAcrossMultipleHopsWithoutDuplicatingNotesAndRetainsSourceMap()
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "0.75");
        var root = Path.GetFullPath(Path.Combine(".test-artifacts", $"parity-carry-{Guid.NewGuid():N}"));
        var sourceRoot = Path.Combine(root, "source");
        var factsRoot = Path.Combine(root, "output", "rekt");
        var javaRoot = Path.Combine(root, "output", "java");
        Directory.CreateDirectory(sourceRoot);
        Directory.CreateDirectory(factsRoot);

        try
        {
            var sharedPath = Path.Combine(sourceRoot, "SHARED.cpy");
            await File.WriteAllTextAsync(sharedPath, "       01 SHARED-REC.\n          05 SHARED-AMOUNT PIC 9(4).\n");
            var copyDef = new DependencyDefinition
            {
                Kind = "COPY",
                Name = "SHARED.cpy",
                Path = Path.GetFullPath(sharedPath),
                Sha256 = DependencyEvidenceFixture.Hash(sharedPath),
            };
            DependencyEvidenceFixture.Write(root, sourceRoot, "SHARED.cpy");

            var a = await WriteRektProgramAsync(root, sourceRoot, factsRoot, "A.cbl", "PROCESS-ALPHA", ["ALPHA-AMOUNT"], copyDef);
            var b = await WriteRektProgramAsync(root, sourceRoot, factsRoot, "B.cbl", "PROCESS-BRAVO", ["BRAVO-FIRST", "BRAVO-SECOND"]);
            var shared = new CobolFile { FileName = "SHARED.cpy", FilePath = sharedPath, Content = await File.ReadAllTextAsync(sharedPath) };

            var run1 = Path.Combine(javaRoot, "20261130-100000");
            var selected1 = ConversionEligibility.Select([a, b, shared], sourceRoot, factsRoot, run1,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            selected1.Select(f => f.FileName).Should().BeEquivalentTo("A.cbl", "B.cbl", "SHARED.cpy");

            var aJava1 = await WriteJavaOutputAsync(run1, "com/example/A.java", a.FilePath,
                "package com.example; class A { void processAlpha() { int alphaAmount = 1; } }");
            var bJava1 = await WriteJavaOutputAsync(run1, "com/example/B.java", b.FilePath,
                "package com.example; class B { void processBravo() { int bravoFirst = 1; int bravoSecond = 2; } }");
            var sharedJava1 = await WriteJavaOutputAsync(run1, "com/shared/Shared.java", sharedPath,
                "package com.shared; class Shared { int sharedAmount; }");

            await ConversionParityPostPass.RunAsync([aJava1, bJava1, sharedJava1], run1, "Java",
                sourcePrograms: [a.FilePath, b.FilePath, sharedPath], repositoryRoot: root, sourceDirectory: sourceRoot);
            AssistedRunOutcome.Record(AssistedConversionScope.Plan!, run1);
            AssistedConversionScope.Clear();

            // Hop 1 -> 2: B changes and drops one field (score < 0.75); A and SHARED are carried unchanged.
            await File.AppendAllTextAsync(b.FilePath, "      * hop 2\n");
            b = new CobolFile { FileName = b.FileName, FilePath = b.FilePath, Content = await File.ReadAllTextAsync(b.FilePath) };
            DependencyEvidenceFixture.Write(root, sourceRoot, "B.cbl");

            var run2 = Path.Combine(javaRoot, "20261130-110000");
            var selected2 = ConversionEligibility.Select([a, b, shared], sourceRoot, factsRoot, run2,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            selected2.Should().ContainSingle().Which.FileName.Should().Be("B.cbl");

            var bJava2 = await WriteJavaOutputAsync(run2, "com/example/B.java", b.FilePath,
                "package com.example; class B { void processBravo() { int unrelated = 0; } }");
            var md2 = await ConversionParityPostPass.RunAsync([bJava2], run2, "Java",
                sourcePrograms: [b.FilePath], repositoryRoot: root, sourceDirectory: sourceRoot);

            GeneratedSourceMap.Read(run2).Select(e => e.Generated)
                .Should().BeEquivalentTo("com/example/A.java", "com/example/B.java", "com/shared/Shared.java");

            var report2 = await ReadReportAsync(run2);
            report2.EvaluatedCount.Should().Be(3);
            report2.NotEvaluatedCount.Should().Be(0);
            report2.BelowThresholdCount.Should().Be(1);
            // Only SourceDeclared SHARED.cpy has a reduced-evidence note; A.cbl's carry note is not reduced evidence.
            report2.ReducedEvidenceCount.Should().Be(1);
            var bScore2 = report2.Programs.Single(p => p.Program == "B.cbl").Score!.Value;
            bScore2.Should().BeLessThan(0.75);
            report2.AverageScore.Should().Be(Math.Round((1.0 + bScore2 + 1.0) / 3.0, 4));
            md2.Should().Contain("Evaluated: **3**").And.Contain("Failing parity: **1**");

            var carriedA2 = report2.Programs.Single(p => p.Program == "A.cbl");
            carriedA2.Score.Should().Be(1.0);
            carriedA2.EvidenceNotes.Should().Equal("Carried unchanged from 20261130-100000.");
            var carriedShared2 = report2.Programs.Single(p => p.Program == "SHARED.cpy");
            carriedShared2.Score.Should().Be(1.0);
            carriedShared2.EvidenceNotes.Where(note => ConversionParityPostPass.IsCarryNote(note))
                .Should().Equal("Carried unchanged from 20261130-100000.");

            AssistedRunOutcome.Record(AssistedConversionScope.Plan!, run2);
            AssistedConversionScope.Clear();

            // Hop 2 -> 3: B changes again; A and SHARED carry from run2 while keeping run1's single note.
            await File.AppendAllTextAsync(b.FilePath, "      * hop 3\n");
            b = new CobolFile { FileName = b.FileName, FilePath = b.FilePath, Content = await File.ReadAllTextAsync(b.FilePath) };
            DependencyEvidenceFixture.Write(root, sourceRoot, "B.cbl");

            var run3 = Path.Combine(javaRoot, "20261130-120000");
            var selected3 = ConversionEligibility.Select([a, b, shared], sourceRoot, factsRoot, run3,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            selected3.Should().ContainSingle().Which.FileName.Should().Be("B.cbl");

            var bJava3 = await WriteJavaOutputAsync(run3, "com/example/B.java", b.FilePath,
                "package com.example; class B { void processBravo() { int bravoFirst = 1; int bravoSecond = 2; } }");
            await ConversionParityPostPass.RunAsync([bJava3], run3, "Java",
                sourcePrograms: [b.FilePath], repositoryRoot: root, sourceDirectory: sourceRoot);

            var report3 = await ReadReportAsync(run3);
            report3.EvaluatedCount.Should().Be(3);
            report3.BelowThresholdCount.Should().Be(0);
            report3.AverageScore.Should().Be(1.0);
            report3.Programs.Single(p => p.Program == "A.cbl").EvidenceNotes
                .Should().Equal("Carried unchanged from 20261130-100000.");
            var carriedShared3 = report3.Programs.Single(p => p.Program == "SHARED.cpy");
            carriedShared3.EvidenceNotes.Where(note => ConversionParityPostPass.IsCarryNote(note))
                .Should().Equal("Carried unchanged from 20261130-100000.");
            carriedShared3.EvidenceNotes.Should().Contain(note => note.Contains("Direct copybook members only", StringComparison.Ordinal));
        }
        finally
        {
            AssistedConversionScope.Clear();
            if (Directory.Exists(root)) Directory.Delete(root, recursive: true);
        }
    }

    [Fact]
    public async Task RunAsync_CarriedProgramWithoutPriorParityArtifactEvaluatesFromDiskWithoutParityRepair()
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "0.75");
        Environment.SetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS", "1");
        var root = Path.GetFullPath(Path.Combine(".test-artifacts", $"parity-fallback-{Guid.NewGuid():N}"));
        var sourceRoot = Path.Combine(root, "source");
        var factsRoot = Path.Combine(root, "output", "rekt");
        var javaRoot = Path.Combine(root, "output", "java");
        Directory.CreateDirectory(sourceRoot);
        Directory.CreateDirectory(factsRoot);

        try
        {
            var a = await WriteRektProgramAsync(root, sourceRoot, factsRoot, "A.cbl", "PROCESS-ALPHA", ["ALPHA-AMOUNT"]);
            var b = await WriteRektProgramAsync(root, sourceRoot, factsRoot, "B.cbl", "PROCESS-BRAVO", ["BRAVO-AMOUNT"]);

            var run1 = Path.Combine(javaRoot, "20261130-100000");
            ConversionEligibility.Select([a, b], sourceRoot, factsRoot, run1,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            // A.java on disk lacks alphaAmount (below threshold), and run1 has no conversion-parity.json.
            await WriteJavaOutputAsync(run1, "com/example/A.java", a.FilePath,
                "package com.example; class A { void unrelated() {} }");
            await WriteJavaOutputAsync(run1, "com/example/B.java", b.FilePath,
                "package com.example; class B { void processBravo() { int bravoAmount = 1; } }");
            GeneratedSourceMap.Merge(run1, [
                new GeneratedFileEntry("A.cbl", "com/example/A.java", "program"),
                new GeneratedFileEntry("B.cbl", "com/example/B.java", "program"),
            ]);
            AssistedRunOutcome.Record(AssistedConversionScope.Plan!, run1);
            AssistedConversionScope.Clear();

            await File.AppendAllTextAsync(b.FilePath, "      * changed\n");
            b = new CobolFile { FileName = b.FileName, FilePath = b.FilePath, Content = await File.ReadAllTextAsync(b.FilePath) };
            DependencyEvidenceFixture.Write(root, sourceRoot, "B.cbl");

            var run2 = Path.Combine(javaRoot, "20261130-110000");
            ConversionEligibility.Select([a, b], sourceRoot, factsRoot, run2,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            var bJava2 = await WriteJavaOutputAsync(run2, "com/example/B.java", b.FilePath,
                "package com.example; class B { void processBravo() { int bravoAmount = 1; } }");

            var repairedPrograms = new List<string>();
            await ConversionParityPostPass.RunAsync([bJava2], run2, "Java",
                sourcePrograms: [b.FilePath], repositoryRoot: root, sourceDirectory: sourceRoot,
                repair: req =>
                {
                    repairedPrograms.Add(req.Program);
                    return Task.FromResult<IReadOnlyDictionary<string, string>?>(null);
                });

            repairedPrograms.Should().BeEmpty("untouched carried files must not trigger AI parity repair");
            var report2 = await ReadReportAsync(run2);
            var carriedA = report2.Programs.Single(p => p.Program == "A.cbl");
            carriedA.Outcome.Should().Be(ParityOutcome.Evaluated);
            carriedA.Score.Should().Be(0);
            carriedA.Failed.Should().BeTrue();
            carriedA.EvidenceNotes.Should().NotContain(note => ConversionParityPostPass.IsCarryNote(note));
            report2.BelowThresholdCount.Should().Be(1);
        }
        finally
        {
            AssistedConversionScope.Clear();
            if (Directory.Exists(root)) Directory.Delete(root, recursive: true);
        }
    }

    [Fact]
    public async Task RunAsync_CarriedProgramReevaluatesFromDiskWhenSharedCopybookOutputChanges()
    {
        Environment.SetEnvironmentVariable("ON_LOW_SCORE", "warn");
        Environment.SetEnvironmentVariable("MIN_PROGRAM_SCORE", "0.75");
        var root = Path.GetFullPath(Path.Combine(".test-artifacts", $"parity-shared-cb-{Guid.NewGuid():N}"));
        var sourceRoot = Path.Combine(root, "source");
        var factsRoot = Path.Combine(root, "output", "rekt");
        var javaRoot = Path.Combine(root, "output", "java");
        Directory.CreateDirectory(sourceRoot);
        Directory.CreateDirectory(factsRoot);

        try
        {
            var sharedPath = Path.Combine(sourceRoot, "SHARED.cpy");
            await File.WriteAllTextAsync(sharedPath, "       01 SHARED-REC.\n          05 SHARED-AMOUNT PIC 9(4).\n");
            var copyDef = new DependencyDefinition
            {
                Kind = "COPY",
                Name = "SHARED.cpy",
                Path = Path.GetFullPath(sharedPath),
                Sha256 = DependencyEvidenceFixture.Hash(sharedPath),
            };
            DependencyEvidenceFixture.Write(root, sourceRoot, "SHARED.cpy");

            var a = await WriteRektProgramAsync(root, sourceRoot, factsRoot, "A.cbl", "PROCESS-ALPHA", ["ALPHA-AMOUNT"], copyDef);
            var b = await WriteRektProgramAsync(root, sourceRoot, factsRoot, "B.cbl", "PROCESS-BRAVO", ["BRAVO-AMOUNT"], copyDef);
            var shared = new CobolFile { FileName = "SHARED.cpy", FilePath = sharedPath, Content = await File.ReadAllTextAsync(sharedPath) };

            var run1 = Path.Combine(javaRoot, "20261130-100000");
            ConversionEligibility.Select([a, b, shared], sourceRoot, factsRoot, run1,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            // A.java on disk lacks processAlpha/alphaAmount, while run1's cached parity claims 1.0 so cache reuse vs live evaluation is unmistakable.
            await WriteJavaOutputAsync(run1, "com/example/A.java", a.FilePath,
                "package com.example; class A { void missingSymbols() {} }");
            await WriteJavaOutputAsync(run1, "com/example/B.java", b.FilePath,
                "package com.example; class B { void processBravo() { int bravoAmount = 1; } }");
            await WriteJavaOutputAsync(run1, "com/shared/Shared.java", sharedPath,
                "package com.shared; class Shared { int sharedAmount = 1; }");
            GeneratedSourceMap.Merge(run1, [
                new GeneratedFileEntry("A.cbl", "com/example/A.java", "program"),
                new GeneratedFileEntry("B.cbl", "com/example/B.java", "program"),
                new GeneratedFileEntry("SHARED.cpy", "com/shared/Shared.java", "copybook"),
            ]);
            await File.WriteAllTextAsync(Path.Combine(run1, ConversionParityPostPass.ArtifactName),
                JsonSerializer.Serialize(ConversionParityPostPass.BuildReport(
                    [Evaluated("A.cbl", 1.0), Evaluated("B.cbl", 1.0), Evaluated("SHARED.cpy", 1.0)],
                    "Java", 0.75, ConversionParityPostPass.ParityGate.Warn)));
            AssistedRunOutcome.Record(AssistedConversionScope.Plan!, run1);
            AssistedConversionScope.Clear();

            // B changes, so B and its bound SHARED.cpy are selected; Shared.java gets regenerated with different bytes.
            await File.AppendAllTextAsync(b.FilePath, "      * changed\n");
            b = new CobolFile { FileName = b.FileName, FilePath = b.FilePath, Content = await File.ReadAllTextAsync(b.FilePath) };
            DependencyEvidenceFixture.Write(root, sourceRoot, "B.cbl", copyDef);

            var run2 = Path.Combine(javaRoot, "20261130-110000");
            var selected2 = ConversionEligibility.Select([a, b, shared], sourceRoot, factsRoot, run2,
                new ConversionSettings { ReconvertAll = false }, null, "Java/Quarkus");
            selected2.Select(f => f.FileName).Should().BeEquivalentTo("B.cbl", "SHARED.cpy");

            var bJava2 = await WriteJavaOutputAsync(run2, "com/example/B.java", b.FilePath,
                "package com.example; class B { void processBravo() { int bravoAmount = 2; } }");
            var sharedJava2 = await WriteJavaOutputAsync(run2, "com/shared/Shared.java", sharedPath,
                "package com.shared; public class Shared { public int sharedAmount = 99; }");

            await ConversionParityPostPass.RunAsync([bJava2, sharedJava2], run2, "Java",
                sourcePrograms: [b.FilePath, sharedPath], repositoryRoot: root, sourceDirectory: sourceRoot);

            var report2 = await ReadReportAsync(run2);
            var recheckedA = report2.Programs.Single(p => p.Program == "A.cbl");
            recheckedA.Score.Should().Be(0);
            recheckedA.EvidenceNotes.Should().NotContain(note => ConversionParityPostPass.IsCarryNote(note));

            AssistedRunOutcome.Record(AssistedConversionScope.Plan!, run2);
            // A.java itself was not edited, so ConvertedIn still points at run1 where A.java came from.
            AssistedConversionRecord.Load(run2)!.Programs["A.cbl"].ConvertedIn.Should().Be("20261130-100000");
        }
        finally
        {
            AssistedConversionScope.Clear();
            if (Directory.Exists(root)) Directory.Delete(root, recursive: true);
        }
    }

    private static async Task<CobolFile> WriteRektProgramAsync(
        string root,
        string sourceRoot,
        string factsRoot,
        string fileName,
        string paragraph,
        IReadOnlyList<string> fields,
        params DependencyDefinition[] definitions)
    {
        var path = Path.Combine(sourceRoot, fileName);
        var copyLines = string.Join("", definitions.Where(d => d.Kind == "COPY").Select(d => $"           COPY {Path.GetFileNameWithoutExtension(d.Name)}.\n"));
        var fieldLines = string.Join("", fields.Select(f => $"       05 {f} PIC 9(4).\n"));
        var content = $"       IDENTIFICATION DIVISION.\n       PROGRAM-ID. {Path.GetFileNameWithoutExtension(fileName)}.\n       DATA DIVISION.\n       WORKING-STORAGE SECTION.\n       01 WS-REC.\n{copyLines}{fieldLines}       PROCEDURE DIVISION.\n       {paragraph}.\n           STOP RUN.\n";
        await File.WriteAllTextAsync(path, content);
        await File.WriteAllTextAsync(Path.Combine(factsRoot, $"flow-ast-{fileName}.json"),
            JsonSerializer.Serialize(new { nodeType = "PARAGRAPH", name = paragraph, startLine = 8, endLine = 9 }));
        await File.WriteAllTextAsync(Path.Combine(factsRoot, $"flow-data-{fileName}.json"),
            JsonSerializer.Serialize(new
            {
                children = fields.Select(f => new { name = f, level = 5, pic = "PIC 9(4)" }).ToArray()
            }));
        DependencyEvidenceFixture.Write(root, sourceRoot, fileName, definitions);
        return new CobolFile { FileName = fileName, FilePath = path, Content = content };
    }

    private static async Task<CodeFile> WriteJavaOutputAsync(
        string runFolder, string relativeOutput, string originalSourcePath, string code)
    {
        var fullPath = Path.Combine(runFolder, relativeOutput);
        Directory.CreateDirectory(Path.GetDirectoryName(fullPath)!);
        await File.WriteAllTextAsync(fullPath, code);
        return new CodeFile
        {
            FileName = Path.GetFileName(fullPath),
            FilePath = fullPath,
            Content = code,
            OriginalCobolFileName = Path.GetFileName(originalSourcePath),
            OriginalSourcePath = originalSourcePath,
            TargetLanguage = "Java",
        };
    }

    private static CobolToQuarkusMigration.Models.CodeFile Generated(
        string name, string path, string program) => new()
    {
        FileName = name,
        FilePath = path,
        OriginalCobolFileName = program,
        Content = "x",
    };

    private static async Task<ConversionParityReport> ReadReportAsync(string dir)
    {
        var json = await System.IO.File.ReadAllTextAsync(
            Path.Join(dir, ConversionParityPostPass.ArtifactName));
        return System.Text.Json.JsonSerializer.Deserialize<ConversionParityReport>(json)!;
    }

    private static ProgramParityResult Evaluated(string program, double score) => new()
    {
        Program = program,
        Outcome = ParityOutcome.Evaluated,
        Score = score,
    };
}
