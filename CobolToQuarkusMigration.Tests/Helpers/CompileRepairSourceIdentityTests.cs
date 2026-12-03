using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;
using ChatMessage = Microsoft.Extensions.AI.ChatMessage;

namespace CobolToQuarkusMigration.Tests.Helpers;

public sealed class CompileRepairSourceIdentityTests : IDisposable
{
    private readonly string _root = Path.Combine(AppContext.BaseDirectory, "test-artifacts", "repair-identity-" + Guid.NewGuid().ToString("N"));

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task ActualRepairPromptsUseEachSavedFilesOriginalSourceDespiteIdenticalBasenames(bool reverse)
    {
        var (generated, originals, sources) = await CreateSources();
        if (reverse) originals.Reverse();
        var sourceIndex = new CompileRepairSourceIndex(_root, generated, originals);
        var tasks = CompileRepairPlanner.PlanWithSourceIdentity(
            sources.Keys.Select(file => new CompilerDiagnostic(file, 2, 1, "CS1002", "; expected")).ToArray(),
            GeneratedTypeIndex.FromSources(sources), sources, "Shared", new CompileGateSettings(), sourceIndex);
        tasks.Should().HaveCount(2);
        using var client = new RecordingClient();
        var agent = CompileRepairAgent.Create(null, client, NullLogger.Instance, "identity-test-" + Guid.NewGuid().ToString("N"));
        foreach (var task in tasks)
        {
            client.Response = sources[task.File];
            (await agent.RepairAsync(task, sources[task.File])).Should().Be(sources[task.File]);
            var prompt = client.Prompts[^1];
            var isLeft = task.File.StartsWith("Left/", StringComparison.Ordinal);
            prompt.Should().Contain(isLeft ? "LEFT-ONLY PIC X" : "RIGHT-ONLY PIC 9");
            prompt.Should().NotContain(isLeft ? "RIGHT-ONLY" : "LEFT-ONLY");
            prompt.Should().Contain(isLeft ? originals.Single(file => file.Content.Contains("LEFT-ONLY")).FilePath
                : originals.Single(file => file.Content.Contains("RIGHT-ONLY")).FilePath);
        }
        client.Prompts.Should().HaveCount(2);
    }

    [Fact]
    public async Task MissingTypeWithAmbiguousOriginalStemFailsBeforeAnyLayoutCanBecomeRepairInput()
    {
        var (generated, originals, sources) = await CreateSources();
        var errors = sources.Keys.Select(file => new CompilerDiagnostic(file, 2, 1, "CS0246",
            "The type or namespace name 'Same' could not be found")).ToArray();
        Action plan = () => CompileRepairPlanner.PlanWithSourceIdentity(
            errors, GeneratedTypeIndex.FromSources(sources), sources, "Shared", new CompileGateSettings(),
            new CompileRepairSourceIndex(_root, generated, originals));
        plan.Should().Throw<InvalidOperationException>().WithMessage("*Ambiguous COBOL source*");
    }

    [Fact]
    public async Task UnknownOriginalIdentityCannotFallBackToTheOnlyMatchingBasename()
    {
        var (generated, originals, _) = await CreateSources();
        generated[0].OriginalSourcePath = Path.Combine(_root, "source", "unknown", "SAME.cbl");
        Action index = () => new CompileRepairSourceIndex(_root, generated, originals);
        index.Should().Throw<InvalidOperationException>().WithMessage("*No authoritative COBOL source*");
    }

    [Fact]
    public async Task SourceRelativeIdentityResolvesAgainstExplicitSourceDirectoryNotCurrentCheckout()
    {
        var (generated, originals, sources) = await CreateSources();
        var sourceRoot = Path.Combine(_root, "source");
        foreach (var file in generated)
            file.OriginalSourcePath = Path.GetRelativePath(sourceRoot, file.OriginalSourcePath);
        var tasks = CompileRepairPlanner.PlanWithSourceIdentity(
            [new CompilerDiagnostic(sources.Keys.First(), 2, 1, "CS1002", "; expected")],
            GeneratedTypeIndex.FromSources(sources), sources, "Shared", new CompileGateSettings(),
            new CompileRepairSourceIndex(_root, generated, originals, sourceRoot));
        tasks.Should().ContainSingle().Which.Instructions.Should().ContainSingle().Which
            .Should().Contain("LEFT-ONLY").And.NotContain("RIGHT-ONLY");
    }

    [Fact]
    public async Task ScannedFilesFromRelativeSourceDirectoryMatchConverterRecordedOriginalPaths()
    {
        var (generated, originals, sources) = await CreateSources();
        foreach (var original in originals)
        {
            Directory.CreateDirectory(Path.GetDirectoryName(original.FilePath)!);
            await File.WriteAllTextAsync(original.FilePath, original.Content);
        }
        var relativeSourceRoot = Path.GetRelativePath(Environment.CurrentDirectory, Path.Combine(_root, "source"));
        Path.IsPathRooted(relativeSourceRoot).Should().BeFalse();
        var scanned = await new FileHelper(NullLogger<FileHelper>.Instance).ScanDirectoryForCobolFilesAsync(relativeSourceRoot);
        scanned.Should().HaveCount(2).And.OnlyContain(file => !Path.IsPathRooted(file.FilePath));
        foreach (var file in generated)
            file.OriginalSourcePath = SourcePathHelper.ForFile(
                scanned.Single(s => Path.GetFullPath(s.FilePath) == Path.GetFullPath(file.OriginalSourcePath)));

        var sourceIndex = new CompileRepairSourceIndex(_root, generated, scanned, relativeSourceRoot);

        var leftFile = sources.Keys.Single(file => file.StartsWith("Left/", StringComparison.Ordinal));
        var tasks = CompileRepairPlanner.PlanWithSourceIdentity(
            [new CompilerDiagnostic(leftFile, 2, 1, "CS1002", "; expected")],
            GeneratedTypeIndex.FromSources(sources), sources, "Shared", new CompileGateSettings(), sourceIndex);
        tasks.Should().ContainSingle().Which.Instructions.Should().ContainSingle().Which
            .Should().Contain("LEFT-ONLY").And.NotContain("RIGHT-ONLY");
    }

    [Fact]
    public void LegacyDictionaryCannotSilentlyCollapseNormalizedMemberNames()
    {
        var sources = new Dictionary<string, string> { ["A.cs"] = "class A {}" };
        Action plan = () => CompileRepairPlanner.Plan([], GeneratedTypeIndex.FromSources(sources), sources, "Shared",
            new CompileGateSettings(), new Dictionary<string, string> { ["SAME-NAME"] = "left", ["SAMENAME"] = "right" });
        plan.Should().Throw<InvalidOperationException>().WithMessage("*Ambiguous COBOL member names*");
    }

    [Fact]
    public async Task ARejectedRepairReportsWhy_SoTheNextRoundCanBeTold()
    {
        var task = new CompileRepairTask("A.cs", [new CompilerDiagnostic("A.cs", 2, 1, "CS1002", "; expected")], [], [], new HashSet<string>());
        using var client = new RecordingClient { Response = "namespace S;\npublic class Other { }\n" };
        var agent = CompileRepairAgent.Create(null, client, NullLogger.Instance, "reason-test-" + Guid.NewGuid().ToString("N"));

        var (repaired, rejection) = await agent.RepairWithReasonAsync(task, "namespace S;\npublic class Keep { }\n");

        repaired.Should().BeNull();
        rejection.Should().StartWith("it was rejected because").And.Contain("Keep");
    }

    [Fact]
    public async Task AFileWhoseErrorsDoNotFitTheLimitIsRepairedOneErrorGroupPerCall_MovingOnWhileOneIsUnfixed()
    {
        const string source = "namespace S;\npublic class Keep { }\n";
        var alpha = "CS0103: alpha " + new string('a', 6_000);
        var beta = "CS0103: beta " + new string('b', 6_000);
        var task = new CompileRepairTask("A.cs",
            [new CompilerDiagnostic("A.cs", 2, 1, "CS0103", alpha), new CompilerDiagnostic("A.cs", 2, 9, "CS0103", beta)],
            [], [], new HashSet<string>());
        using var probe = new RecordingClient { Response = source };
        await CompileRepairAgent.Create(null, probe, NullLogger.Instance, "probe-" + Guid.NewGuid().ToString("N")).RepairAsync(task, source);
        var whole = ContextWindowBudget.EstimateTokens(
            PromptLoader.LoadSectionValidated("CompileRepair", "System", new Dictionary<string, string>()), probe.Prompts.Single());
        // One error group fits; both together do not.
        var settings = new AppSettings { AISettings = new AISettings
        {
            ContextWindowSize = (int)Math.Ceiling((whole - ContextWindowBudget.EstimateTokens(alpha) / 2.0) / (1 - ContextWindowBudget.SafetyMargin)),
        } };
        using var client = new RecordingClient { Response = source };
        var agent = CompileRepairAgent.Create(null, client, NullLogger.Instance, "batch-" + Guid.NewGuid().ToString("N"), settings: settings);

        (await agent.RepairAsync(task, source)).Should().Be(source);
        await agent.RepairAsync(task, source);

        client.Prompts.Should().HaveCount(2);
        client.Prompts[0].Should().Contain("alpha aaa").And.NotContain("beta bbb").And.Contain("batch 1/2");
        client.Prompts[1].Should().Contain("beta bbb").And.NotContain("alpha aaa").And.Contain("batch 2/2");
    }

    private async Task<(List<CodeFile> Generated, List<CobolFile> Originals, Dictionary<string, string> Sources)> CreateSources()
    {
        var originals = new List<CobolFile>
        {
            new() { FileName = "SAME.cbl", FilePath = Path.Combine(_root, "source", "left", "SAME.cbl"), Content = "       01 LEFT-ONLY PIC X." },
            new() { FileName = "SAME.cbl", FilePath = Path.Combine(_root, "source", "right", "SAME.cbl"), Content = "       01 RIGHT-ONLY PIC 9." }
        };
        var generated = new List<CodeFile>();
        var sources = new Dictionary<string, string>(StringComparer.Ordinal);
        foreach (var (original, ns) in originals.Zip(new[] { "Left", "Right" }))
        {
            var file = new CodeFile
            {
                FileName = "Same.cs",
                NamespaceName = ns + ".Output",
                OriginalSourcePath = original.FilePath,
                Content = $"namespace {ns}.Output;\npublic class Service {{ }}"
            };
            await new FileHelper(NullLogger<FileHelper>.Instance).SaveCodeFileAsync(file, _root);
            generated.Add(file);
            sources.Add(Path.GetRelativePath(_root, file.FilePath).Replace('\\', '/'), await File.ReadAllTextAsync(file.FilePath));
        }
        return (generated, originals, sources);
    }

    private sealed class RecordingClient : IChatClient
    {
        public string Response { get; set; } = "";
        public List<string> Prompts { get; } = [];
        public Task<ChatResponse> GetResponseAsync(IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default)
        {
            Prompts.Add(messages.Last().Text);
            return Task.FromResult(new ChatResponse(new ChatMessage(ChatRole.Assistant, Response)) { FinishReason = ChatFinishReason.Stop });
        }

        public IAsyncEnumerable<ChatResponseUpdate> GetStreamingResponseAsync(IEnumerable<ChatMessage> messages,
            ChatOptions? options = null, CancellationToken cancellationToken = default) => throw new NotSupportedException();
        public object? GetService(Type serviceType, object? serviceKey = null) => null;
        public void Dispose() { }
    }

    public void Dispose()
    {
        if (Directory.Exists(_root)) Directory.Delete(_root, true);
    }
}
