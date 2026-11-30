using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Interfaces;
using CobolToQuarkusMigration.Chunking.Interfaces;
using CobolToQuarkusMigration.Chunking.Models;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents;

// The whole-program prompt is only known once system prompt, analysis and context are assembled,
// so the converters check it against the model's context budget before sending it.
public sealed class ConverterContextBudgetTests
{
    private const string Converted =
        "```java\npackage com.modernized.app;\n\npublic class SampleService {\n    public void run() { }\n}\n```";

    private sealed class CountingChatClient : IChatClient
    {
        public int Calls { get; private set; }

        public Task<ChatResponse> GetResponseAsync(
            IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default)
        {
            Calls++;
            return Task.FromResult(new ChatResponse(new ChatMessage(ChatRole.Assistant, Converted))
            {
                FinishReason = ChatFinishReason.Stop,
            });
        }

        public IAsyncEnumerable<ChatResponseUpdate> GetStreamingResponseAsync(
            IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default) => throw new NotSupportedException();

        public object? GetService(Type serviceType, object? serviceKey = null) => null;

        public void Dispose() { }
    }

    // 500 lines, ~35k chars (~10k tokens): the source alone fits a 60k window.
    private static readonly CobolFile Program = new()
    {
        FileName = "SAMPLE.cbl",
        Content = string.Join("\n", Enumerable.Repeat("           MOVE WS-AMOUNT TO WS-TOTAL." + new string(' ', 30), 500))
    };

    private static AppSettings Settings(int contextWindowSize) => new()
    {
        AISettings = new AISettings { ContextWindowSize = contextWindowSize }
    };

    private static async Task<(CodeFile File, int ModelCalls, ChunkingSettings? FallbackSizes)> Convert(
        int contextWindowSize, int analysisChars)
    {
        var client = new CountingChatClient();
        var agent = new JavaConverterAgent(client, NullLogger<JavaConverterAgent>.Instance, "model",
            settings: Settings(contextWindowSize));
        ChunkingSettings? fallbackSizes = null;
        agent.ChunkedConversionFallback = (file, sizes) =>
        {
            fallbackSizes = sizes;
            return Task.FromResult<CodeFile?>(new CodeFile
            {
                FileName = "SampleChunked.java",
                ClassName = "SampleChunked",
                Content = "package com.modernized.app;\n\npublic class SampleChunked { }\n"
            });
        };

        var result = await ((ICodeConverterAgent)agent).ConvertAsync(
            Program, new CobolAnalysis { FileName = Program.FileName, RawAnalysisData = new string('a', analysisChars) });
        return (result, client.Calls, fallbackSizes);
    }

    [Fact]
    public async Task AnAssembledPromptOverTheBudgetIsConvertedInChunksWithoutAModelCall()
    {
        // ~10k source + ~28k analysis tokens + prompt text > 37.6k (60k window - 16k output - 10%).
        var (file, modelCalls, sizes) = await Convert(contextWindowSize: 60_000, analysisChars: 100_000);

        modelCalls.Should().Be(0);
        sizes.Should().NotBeNull();
        sizes!.MaxLinesPerChunk.Should().BeLessThan(500);
        file.Should().BeOfType<JavaFile>();
        file.ClassName.Should().Be("SampleChunked");
        ((JavaFile)file).PackageName.Should().Be("com.modernized.app");
        file.OriginalCobolFileName.Should().Be(Program.FileName);
    }

    [Fact]
    public async Task AnAssembledPromptThatFitsIsSentWhole()
    {
        var (file, modelCalls, sizes) = await Convert(contextWindowSize: 200_000, analysisChars: 100_000);

        modelCalls.Should().Be(1);
        sizes.Should().BeNull();
        file.Content.Should().Contain("public class SampleService");
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public async Task AWholeProgramChunkOverTheBudgetIsReturnedUnsent(bool java)
    {
        var client = new CountingChatClient();
        var settings = Settings(contextWindowSize: 20_000);
        IChunkAwareConverter converter = java
            ? new ChunkAwareJavaConverter(client, NullLogger<ChunkAwareJavaConverter>.Instance, "model",
                new ConversionSettings(), settings: settings)
            : new ChunkAwareCSharpConverter(client, NullLogger<ChunkAwareCSharpConverter>.Instance, "model",
                new ConversionSettings(), settings: settings);
        var chunk = new ChunkResult
        {
            ChunkIndex = 0,
            TotalChunks = 1,
            Content = Program.Content,
            SourceFile = Program.FileName,
            StartLine = 1,
            EndLine = 500
        };

        var result = await converter.ConvertChunkAsync(
            chunk, new ChunkContext { TotalChunks = 1, RejectWhenOverContextBudget = true });

        client.Calls.Should().Be(0);
        result.Success.Should().BeFalse();
        result.PromptTokensOverBudget.Should().BeGreaterThan(10_000);
    }
}
