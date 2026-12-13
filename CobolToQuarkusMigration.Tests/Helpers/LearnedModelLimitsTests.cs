using CobolToQuarkusMigration.Helpers;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

[Collection("EnvironmentSensitive")]
public sealed class LearnedModelLimitsTests : IDisposable
{
    private readonly string _root = Path.Combine(Path.GetTempPath(), "lml-" + Guid.NewGuid().ToString("N"));
    private readonly string? _priorRepoRoot = Environment.GetEnvironmentVariable("REPO_ROOT");
    private readonly int? _priorRunId = MetricsSink.CurrentRunId;

    public LearnedModelLimitsTests()
    {
        Directory.CreateDirectory(_root);
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        MetricsSink.CurrentRunId = null;
    }

    public void Dispose()
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _priorRepoRoot);
        MetricsSink.CurrentRunId = _priorRunId;
        LearnedModelLimits.ForgetLoaded();
        if (Directory.Exists(_root)) Directory.Delete(_root, recursive: true);
    }

    [Fact]
    public void Record_InsideARunSurvivesANewProcessAndTheLatestStatedLimitWins()
    {
        MetricsSink.CurrentRunId = 1;
        LearnedModelLimits.Record("Copilot", "model-a", 100_000);
        LearnedModelLimits.Record("Copilot", "model-a", 272_000);
        LearnedModelLimits.Record("Azure OpenAI", "model-a", 8_000);

        LearnedModelLimits.ForgetLoaded();

        LearnedModelLimits.Get("Copilot", "MODEL-A").Should().Be(272_000);
        LearnedModelLimits.Get("Azure OpenAI", "model-a").Should().Be(8_000);
        LearnedModelLimits.Get("Copilot", "other").Should().BeNull();
    }

    [Fact]
    public void Record_OutsideARunHoldsInMemoryButWritesNothingUnderOutput()
    {
        LearnedModelLimits.Record("Copilot", "model-a", 50_000);

        LearnedModelLimits.Get("Copilot", "model-a").Should().Be(50_000);
        File.Exists(LearnedModelLimits.StorePath()).Should().BeFalse();
        Directory.Exists(Path.Combine(_root, "output")).Should().BeFalse();
    }

    [Fact]
    public void Record_IgnoresBlankModelsAndNonPositiveLimits()
    {
        MetricsSink.CurrentRunId = 1;
        LearnedModelLimits.Record("Copilot", " ", 10_000);
        LearnedModelLimits.Record("Copilot", "model-a", 0);
        LearnedModelLimits.Record("Copilot", "model-b", -5);

        LearnedModelLimits.Get("Copilot", " ").Should().BeNull();
        LearnedModelLimits.Get("Copilot", "model-a").Should().BeNull();
        LearnedModelLimits.Get("Copilot", "model-b").Should().BeNull();
        File.Exists(LearnedModelLimits.StorePath()).Should().BeFalse();
    }

    [Fact]
    public void Get_WithAnUnreadableStoreStartsEmptyAndTheNextRecordReplacesIt()
    {
        var path = LearnedModelLimits.StorePath();
        Directory.CreateDirectory(Path.GetDirectoryName(path)!);
        File.WriteAllText(path, "{ not json");

        LearnedModelLimits.Get("Copilot", "model-a").Should().BeNull();

        MetricsSink.CurrentRunId = 1;
        LearnedModelLimits.Record("Copilot", "model-a", 64_000);
        LearnedModelLimits.ForgetLoaded();
        LearnedModelLimits.Get("Copilot", "model-a").Should().Be(64_000);
    }

    [Fact]
    public void Get_DropsNonPositiveLimitsFromAHandEditedStore()
    {
        var path = LearnedModelLimits.StorePath();
        Directory.CreateDirectory(Path.GetDirectoryName(path)!);
        File.WriteAllText(path, "{\"Copilot|bad\": 0, \"Copilot|good\": 4096}");

        LearnedModelLimits.Get("Copilot", "bad").Should().BeNull();
        LearnedModelLimits.Get("Copilot", "good").Should().Be(4096);
    }
}
