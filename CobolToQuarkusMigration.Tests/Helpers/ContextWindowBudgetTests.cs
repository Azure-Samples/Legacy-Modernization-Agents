using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Processes;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

// A program under the line/char thresholds produced a whole-program prompt larger than the model
// accepted, because routing never compared the prompt with the model's context window.
public sealed class ContextWindowBudgetTests
{
    private const string Model = "gpt-6.2-sol";

    // The thresholds Program.ConfigureSmartChunking uses for windows of 100k tokens or more.
    private static AppSettings Settings(int? contextWindowSize = null) => new()
    {
        AISettings = new AISettings { ModelId = Model, ContextWindowSize = contextWindowSize },
        ChunkingSettings = new ChunkingSettings { AutoChunkLineThreshold = 25_000, AutoChunkCharThreshold = 400_000 }
    };

    // 3,800 lines, 380k chars (~108k tokens): under both size thresholds.
    private static CobolFile LargeProgram() => new()
    {
        FileName = "BIGPROG.cbl",
        Content = string.Join("\n", Enumerable.Repeat(new string('X', 99), 3_800))
    };

    [Fact]
    public void TheConfiguredContextWindowOverridesTheModelDefault()
    {
        var detected = ContextWindowBudget.For(Settings());
        var configured = ContextWindowBudget.For(Settings(contextWindowSize: 60_000));

        detected.ContextWindowTokens.Should().Be(ModelCapabilities.Detect(Model).ContextWindowSize);
        detected.Source.Should().StartWith("model capabilities");
        configured.ContextWindowTokens.Should().Be(60_000);
        configured.Source.Should().Be("ContextWindowSize setting");
        configured.MaxPromptTokens.Should().Be(54_000);
    }

    // The setting is the provider's input limit, so the output reserve is not taken off it: a 272k
    // setting must not refuse a prompt between ~189k and 272k that the provider accepts.
    [Theory]
    [InlineData("gpt-6.2-sol")]
    [InlineData("gpt-5.3-codex")]
    public void TheConfiguredSizeIsTheInputLimitWithNoOutputReserveTakenOff(string model)
    {
        var budget = ContextWindowBudget.For(new AppSettings
        {
            AISettings = new AISettings { ModelId = model, ContextWindowSize = 272_000 }
        });

        budget.SendLimitTokens.Should().Be(272_000);
        budget.CertainlyTooLarge(250_000).Should().BeFalse();
        budget.CertainlyTooLarge(300_000).Should().BeTrue();
        budget.MaxPromptTokens.Should().Be(244_800);
    }

    // A 950,281-char Java repair prompt was 292,525 tokens to the provider; at 3.5 chars a token
    // the estimate said ~271.5k and the prompt was sent.
    [Fact]
    public void TheEstimateDoesNotUndercountACodeHeavyPrompt()
    {
        ContextWindowBudget.EstimateTokens("", new string('x', 950_281)).Should().BeGreaterThanOrEqualTo(292_000);
    }

    [Fact]
    public void AProgramUnderTheSizeThresholdsButOverTheBudgetIsChunked()
    {
        var settings = Settings(contextWindowSize: 100_000);
        var file = LargeProgram();
        settings.ChunkingSettings.RequiresChunking(file.Content.Length, 3_800).Should().BeFalse();

        var route = SmartMigrationOrchestrator.Categorize(
            file, settings.ChunkingSettings, ContextWindowBudget.For(settings));

        route.RequiresChunking.Should().BeTrue();
        route.ExceedsContextBudget.Should().BeTrue();
        route.EstimatedChunks.Should().BeGreaterThan(1);
    }

    [Fact]
    public void AProgramThatFitsIsStillConvertedWhole()
    {
        var settings = Settings();
        var file = new CobolFile { FileName = "SMALL.cbl", Content = "       PROCEDURE DIVISION.\n           GOBACK.\n" };

        var route = SmartMigrationOrchestrator.Categorize(
            file, settings.ChunkingSettings, ContextWindowBudget.For(settings));

        route.RequiresChunking.Should().BeFalse();
        route.ProcessingMethod.Should().Be("Direct");
    }

    [Fact]
    public void TheSameProgramFitsTheModelDefaultWindowAndStaysWhole()
    {
        var settings = Settings();

        var route = SmartMigrationOrchestrator.Categorize(
            LargeProgram(), settings.ChunkingSettings, ContextWindowBudget.For(settings));

        route.RequiresChunking.Should().BeFalse();
    }

    // The converters warned "should have been routed to ChunkedMigrationProcess" above a fixed 15k
    // tokens, so programs the router had kept whole because they fit the budget were reported as
    // misrouted. They now ask the router.
    [Fact]
    public void ConvertersAreToldAProgramWasMisroutedOnlyWhenTheRouterWouldHaveChunkedIt()
    {
        var file = LargeProgram();
        TokenHelper.EstimateTokens(file.Content).Should().BeGreaterThan(15_000);

        SmartMigrationOrchestrator.WouldChunk(file, Settings()).Should().BeFalse();
        SmartMigrationOrchestrator.WouldChunk(file, Settings(contextWindowSize: 100_000)).Should().BeTrue();
    }

    [Fact]
    public void ChunkSizesLeaveRoomForTheSharedContextInEveryChunk()
    {
        var budget = ContextWindowBudget.For(Settings(contextWindowSize: 60_000));
        var baseSettings = new ChunkingSettings();

        var chunking = budget.ChunkingFor(baseSettings, lineCount: 1_000, sourceTokens: 20_000, promptTokens: 40_000);

        chunking.Should().NotBeNull();
        var sourcePerChunk = (budget.MaxPromptTokens - 20_000) / 2;
        chunking!.MaxTokensPerChunk.Should().Be(sourcePerChunk);
        chunking.MaxLinesPerChunk.Should().Be((int)Math.Ceiling(1_000 / Math.Ceiling(20_000 / (double)sourcePerChunk)));
        chunking.OverlapLines.Should().BeLessThan(chunking.MaxLinesPerChunk);
        baseSettings.MaxLinesPerChunk.Should().Be(new ChunkingSettings().MaxLinesPerChunk, "the run-wide settings stay unchanged");
    }

    [Fact]
    public void NoChunkSizesWhenTheSharedContextAloneExceedsTheBudget()
    {
        var budget = ContextWindowBudget.For(Settings(contextWindowSize: 60_000));

        budget.ChunkingFor(new ChunkingSettings(), 1_000, sourceTokens: 5_000, promptTokens: budget.MaxPromptTokens + 5_000)
            .Should().BeNull();
    }
}
