using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Interfaces;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents;

// Observed with a strict model: every program answered with a package line and a comment saying the
// conversion was blocked by "missing" CICS and LE semantics, so no class was written at all.
public sealed class ConverterRefusalRetryTests
{
    private const string Refusal =
        "package com.modernized.app;\n\n/*\n * ORDVALID conversion is blocked by two dependencies:\n * 1. CICS invocation contract.\n */\n";

    private const string Converted =
        "```java\npackage com.modernized.app;\n\npublic class OrdvalidService {\n    public void run() { }\n}\n```";

    private sealed class ScriptedChatClient(params string[] replies) : IChatClient
    {
        public List<string> Prompts { get; } = [];

        public Task<ChatResponse> GetResponseAsync(
            IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default)
        {
            Prompts.Add(messages.Last().Text);
            var text = replies[Math.Min(Prompts.Count, replies.Length) - 1];
            return Task.FromResult(new ChatResponse(new ChatMessage(ChatRole.Assistant, text))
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

    private static Task<CodeFile> Convert(IChatClient client) =>
        ((ICodeConverterAgent)new JavaConverterAgent(client, NullLogger<JavaConverterAgent>.Instance, "model"))
            .ConvertAsync(
                new CobolFile { FileName = "ORDVALID.cbl", Content = "       PROCEDURE DIVISION.\n           GOBACK.\n" },
                new CobolAnalysis { FileName = "ORDVALID.cbl", RawAnalysisData = "validation" });

    [Fact]
    public async Task ARefusalIsAskedOnceMoreWithItsReasonsQuotedBack()
    {
        var client = new ScriptedChatClient(Refusal, Converted);

        var file = await Convert(client);

        client.Prompts.Should().HaveCount(2);
        client.Prompts[1].Should().Contain("DECLINED TO CONVERT").And.Contain("blocked by two dependencies")
            .And.Contain("OPEN QUESTIONS");
        file.Content.Should().Contain("public class OrdvalidService").And.NotContain("CONVERSION DID NOT PRODUCE");
    }

    [Fact]
    public async Task ARepeatedRefusalBecomesAStubThatSaysTheModelDeclined()
    {
        var client = new ScriptedChatClient(Refusal, Refusal);

        var file = await Convert(client);

        client.Prompts.Should().HaveCount(2);
        file.Content.Should().Contain("MODEL_DECLINED").And.Contain("blocked by two dependencies");
    }

    [Fact]
    public async Task AConversionIsNotAskedAgain()
    {
        var client = new ScriptedChatClient(Converted);

        await Convert(client);

        client.Prompts.Should().ContainSingle();
    }
}
