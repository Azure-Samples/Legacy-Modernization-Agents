using System;
using System.Collections.Generic;
using System.IO;
using System.IO.Pipelines;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;
using System.Threading;
using System.Threading.Tasks;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Mcp;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Persistence;
using CobolToQuarkusMigration.Tests.Helpers;
using FluentAssertions;
using Microsoft.Data.Sqlite;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents.Infrastructure.Facts;

public sealed class EstateReadinessAndMcpTests : IDisposable
{
    private readonly string _root = Path.GetFullPath(Path.Combine(".test-artifacts", $"estate-readiness-{Guid.NewGuid():N}"));
    private string SourceRoot => Path.Combine(_root, "source");
    private string FactsRoot => Path.Combine(_root, "output", "rekt");

    [Fact]
    public async Task SnapshotRoundTripsWithoutMachinePathsRelocatesAndInvalidatesOnChange()
    {
        WriteProgram(_root, "demo/OK.cbl", withEvidence: true);
        WriteProgram(_root, "demo/BLOCKED.cbl", withEvidence: false);

        var live = await EstateReadiness.AssessAsync(SourceRoot, FactsRoot);
        live.Programs.Count(p => p.Status == "eligible").Should().Be(1);
        live.Programs.Count(p => p.Status == "blocked").Should().Be(1);
        live.Assisted!.Counts[AssistedLabels.Verified].Should().Be(1);
        live.Assisted.Counts[AssistedLabels.Blocked].Should().Be(1);

        EstateReadinessSnapshot.TrySave(_root, live).Should().BeTrue();
        var snapshotPath = EstateReadinessSnapshot.GetSnapshotPath(FactsRoot);
        var rawJson = await File.ReadAllTextAsync(snapshotPath);
        rawJson.Should().NotContain(_root);
        rawJson.Should().Contain("@repo/source");

        var loaded = EstateReadinessSnapshot.TryLoadValid(_root, SourceRoot, FactsRoot);
        loaded.Should().NotBeNull();
        loaded!.CheckedAt.Should().Be(live.CheckedAt);
        loaded.Programs.Should().BeEquivalentTo(live.Programs);
        loaded.Assisted!.Counts.Should().Equal(live.Assisted.Counts);

        // Relocating the entire tree proves @repo/ tokens hydrate cleanly on another machine path.
        var relocatedRoot = Path.GetFullPath(Path.Combine(".test-artifacts", $"estate-relocated-{Guid.NewGuid():N}"));
        try
        {
            CopyDirectory(_root, relocatedRoot);
            var relocated = EstateReadinessSnapshot.TryLoadValid(
                relocatedRoot,
                Path.Combine(relocatedRoot, "source"),
                Path.Combine(relocatedRoot, "output", "rekt"));
            relocated.Should().NotBeNull();
            relocated!.SourceFolder.Should().Be(Path.Combine(relocatedRoot, "source"));
            relocated.Programs.Should().HaveCount(2);
        }
        finally
        {
            if (Directory.Exists(relocatedRoot)) Directory.Delete(relocatedRoot, recursive: true);
        }

        // Editing a source file invalidates its file stamp and forces fresh SHA-256 verification.
        await File.AppendAllTextAsync(Path.Combine(SourceRoot, "demo", "OK.cbl"), "      * edited\n");
        EstateReadinessSnapshot.TryLoadValid(_root, SourceRoot, FactsRoot).Should().BeNull();

        var refreshed = await EstateReadinessSnapshot.LoadOrAssessAsync(_root, SourceRoot, FactsRoot);
        refreshed.Programs.Count(p => p.Status == "eligible").Should().Be(0);
        refreshed.Programs.Count(p => p.Status == "blocked").Should().Be(2);

        // Adding a brand-new program invalidates the program-set check even when existing stamps match.
        WriteProgram(_root, "demo/NEWPROG.cbl", withEvidence: true);
        EstateReadinessSnapshot.TryLoadValid(_root, SourceRoot, FactsRoot).Should().BeNull();
    }

    [Fact]
    public async Task McpServerServesEstateReadinessResourcesToolAndChatBeforeAnyConversionRun()
    {
        WriteProgram(_root, "demo/OK.cbl", withEvidence: true);
        WriteProgram(_root, "demo/BLOCKED.cbl", withEvidence: false);
        var assessed = await EstateReadinessSnapshot.LoadOrAssessAsync(_root, SourceRoot, FactsRoot);
        assessed.Programs.Should().HaveCount(2);

        var dbPath = Path.Combine(_root, "Data", "migration.db");
        Directory.CreateDirectory(Path.GetDirectoryName(dbPath)!);
        var repo = new SqliteMigrationRepository(dbPath, NullLogger<SqliteMigrationRepository>.Instance);
        await repo.InitializeAsync();

        var clientToServer = new Pipe();
        var serverToClient = new Pipe();
        var chatClient = new EchoPromptChatClient();

        using var cts = new CancellationTokenSource(TimeSpan.FromSeconds(30));
        var server = new McpServer(
            repo,
            runId: 0,
            NullLogger<McpServer>.Instance,
            aiSettings: new AISettings { ChatModelId = "test-model" },
            chatClient: chatClient,
            repoRoot: _root,
            inputStream: clientToServer.Reader.AsStream(),
            outputStream: serverToClient.Writer.AsStream());

        var serverTask = server.RunAsync(cts.Token);
        var writer = clientToServer.Writer.AsStream();
        var reader = serverToClient.Reader.AsStream();

        try
        {
            var init = await SendRpcAsync(writer, reader, 1, "initialize", new { }, cts.Token);
            init["result"]!["serverInfo"]!["name"]!.GetValue<string>().Should().Be("cobol-migration-insights");

            var list = await SendRpcAsync(writer, reader, 2, "resources/list", new { }, cts.Token);
            var uris = new List<string>();
            foreach (var item in list["result"]!["resources"]!.AsArray())
            {
                uris.Add(item!["uri"]!.GetValue<string>());
            }

            uris.Should().Contain("insights://estate/readiness");
            uris.Should().Contain("insights://estate/readiness/<program>");
            uris.Should().NotContain(u => u.StartsWith("insights://runs/0/", StringComparison.Ordinal));

            var summaryRead = await SendRpcAsync(writer, reader, 3, "resources/read", new
            {
                uri = "insights://estate/readiness"
            }, cts.Token);
            var summaryJson = JsonNode.Parse(summaryRead["result"]!["contents"]![0]!["text"]!.GetValue<string>())!;
            summaryJson["counts"]!["total"]!.GetValue<int>().Should().Be(2);
            summaryJson["counts"]!["verified"]!.GetValue<int>().Should().Be(1);
            summaryJson["counts"]!["blocked"]!.GetValue<int>().Should().Be(1);

            var programRead = await SendRpcAsync(writer, reader, 30, "resources/read", new
            {
                uri = "insights://estate/readiness/demo/BLOCKED.cbl"
            }, cts.Token);
            var programJson = JsonNode.Parse(programRead["result"]!["contents"]![0]!["text"]!.GetValue<string>())!;
            programJson["programs"]!.AsArray().Should().ContainSingle()
                .Which!["label"]!.GetValue<string>().Should().Be(AssistedLabels.Blocked);

            var toolCall = await SendRpcAsync(writer, reader, 4, "tools/call", new
            {
                name = "get_estate_readiness",
                arguments = new { label = "Blocked" }
            }, cts.Token);
            var toolPayload = JsonNode.Parse(toolCall["result"]!["content"]![0]!["text"]!.GetValue<string>())!;
            toolPayload["programs"]!.AsArray().Should().ContainSingle()
                .Which!["program"]!.GetValue<string>().Should().Be("demo/BLOCKED.cbl");

            var chat = await SendRpcAsync(writer, reader, 5, "messages/create", new
            {
                prompt = "Why is BLOCKED.cbl blocked right now?"
            }, cts.Token);
            var answer = chat["result"]!["content"]![0]!["text"]!.GetValue<string>();
            answer.Should().Contain("ESTATE CONVERSION READINESS");
            answer.Should().Contain("1 Verified");
            answer.Should().Contain("1 Blocked");
            answer.Should().Contain("demo/BLOCKED.cbl");
            answer.Should().Contain("[Estate Dependency Graph]");
        }
        finally
        {
            await clientToServer.Writer.CompleteAsync();
            await serverTask;
            SqliteConnection.ClearAllPools();
        }
    }

    [Fact]
    public async Task McpServerExposesEstateGraphAndAstCfgToolsPlusLocalNeo4jEnvFallback()
    {
        var sourceDir = Path.Combine(_root, "source", "demo");
        Directory.CreateDirectory(sourceDir);
        File.WriteAllText(Path.Combine(sourceDir, "CALLER.cbl"),
            "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. CALLER.\n       PROCEDURE DIVISION.\n           CALL 'CALLEE'.\n           STOP RUN.\n");
        File.WriteAllText(Path.Combine(sourceDir, "CALLEE.cbl"),
            "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. CALLEE.\n       PROCEDURE DIVISION.\n           STOP RUN.\n");
        DependencyEvidenceFixture.Write(_root, Path.Combine(_root, "source"), "demo/CALLER.cbl");
        DependencyEvidenceFixture.Write(_root, Path.Combine(_root, "source"), "demo/CALLEE.cbl");

        var configDir = Path.Combine(_root, "Config");
        Directory.CreateDirectory(configDir);
        File.WriteAllText(Path.Combine(configDir, "ai-config.local.env"),
            "# local settings\nNEO4J_BOLT_PORT=\"7699\"\nexport NEO4J_PASSWORD='test-local-secret'\n");

        var prevUri = Environment.GetEnvironmentVariable("NEO4J_URI");
        var prevAppUri = Environment.GetEnvironmentVariable("ApplicationSettings__Neo4j__Uri");
        var prevPort = Environment.GetEnvironmentVariable("NEO4J_BOLT_PORT");
        var prevPass = Environment.GetEnvironmentVariable("NEO4J_PASSWORD");
        var prevAppPass = Environment.GetEnvironmentVariable("ApplicationSettings__Neo4j__Password");
        try
        {
            Environment.SetEnvironmentVariable("NEO4J_URI", null);
            Environment.SetEnvironmentVariable("ApplicationSettings__Neo4j__Uri", null);
            Environment.SetEnvironmentVariable("NEO4J_BOLT_PORT", null);
            Environment.SetEnvironmentVariable("NEO4J_PASSWORD", null);
            Environment.SetEnvironmentVariable("ApplicationSettings__Neo4j__Password", null);

            var resolved = CobolToQuarkusMigration.Estate.LocalNeo4jSettings.Resolve(_root);
            resolved.Uri.Should().Be("bolt://localhost:7699");
            resolved.Password.Should().Be("test-local-secret");
        }
        finally
        {
            Environment.SetEnvironmentVariable("NEO4J_URI", prevUri);
            Environment.SetEnvironmentVariable("ApplicationSettings__Neo4j__Uri", prevAppUri);
            Environment.SetEnvironmentVariable("NEO4J_BOLT_PORT", prevPort);
            Environment.SetEnvironmentVariable("NEO4J_PASSWORD", prevPass);
            Environment.SetEnvironmentVariable("ApplicationSettings__Neo4j__Password", prevAppPass);
        }

        var dbPath = Path.Combine(_root, "Data", "migration.db");
        Directory.CreateDirectory(Path.GetDirectoryName(dbPath)!);
        var repo = new SqliteMigrationRepository(dbPath, NullLogger<SqliteMigrationRepository>.Instance);
        await repo.InitializeAsync();

        var clientToServer = new Pipe();
        var serverToClient = new Pipe();
        using var cts = new CancellationTokenSource(TimeSpan.FromSeconds(30));
        var server = new McpServer(
            repo,
            runId: 0,
            NullLogger<McpServer>.Instance,
            aiSettings: new AISettings { ChatModelId = "test-model" },
            chatClient: new EchoPromptChatClient(),
            repoRoot: _root,
            inputStream: clientToServer.Reader.AsStream(),
            outputStream: serverToClient.Writer.AsStream());

        var serverTask = server.RunAsync(cts.Token);
        var writer = clientToServer.Writer.AsStream();
        var reader = serverToClient.Reader.AsStream();

        try
        {
            var graphRes = await SendRpcAsync(writer, reader, 10, "resources/read", new
            {
                uri = "insights://estate/graph/CALLER"
            }, cts.Token);
            var nodePayload = JsonNode.Parse(graphRes["result"]!["contents"]![0]!["text"]!.GetValue<string>())!;
            nodePayload["nodes"]!.AsArray().Should().ContainSingle();
            nodePayload["nodes"]![0]!["outgoing"]!.AsArray().Should().NotBeEmpty();

            var estateTool = await SendRpcAsync(writer, reader, 11, "tools/call", new
            {
                name = "get_estate_graph",
                arguments = new { node = "CALLER" }
            }, cts.Token);
            var estateToolJson = JsonNode.Parse(estateTool["result"]!["content"]![0]!["text"]!.GetValue<string>())!;
            estateToolJson["counts"]!["program"]!.GetValue<int>().Should().Be(2);

            var astTool = await SendRpcAsync(writer, reader, 12, "tools/call", new
            {
                name = "get_ast_cfg_graph",
                arguments = new { program = "CALLER" }
            }, cts.Token);
            var astToolJson = JsonNode.Parse(astTool["result"]!["content"]![0]!["text"]!.GetValue<string>())!;
            astToolJson["connected"]!.GetValue<bool>().Should().BeFalse();

            var chat = await SendRpcAsync(writer, reader, 13, "messages/create", new
            {
                messages = new[]
                {
                    new
                    {
                        role = "user",
                        content = new[] { new { type = "text", text = "What does CALLER call in the dependency graph?" } }
                    }
                }
            }, cts.Token);
            var chatText = chat["result"]!["content"]![0]!["text"]!.GetValue<string>();
            chatText.Should().Contain("[Estate Dependency Graph]");
            chatText.Should().Contain("CALLER");
            chatText.Should().Contain("CALLEE");
        }
        finally
        {
            await clientToServer.Writer.CompleteAsync();
            await serverTask;
            SqliteConnection.ClearAllPools();
        }
    }

    private static void WriteProgram(string repoRoot, string relativePath, bool withEvidence)
    {
        var sourceRoot = Path.Combine(repoRoot, "source");
        var fullPath = Path.Combine(sourceRoot, relativePath.Replace('/', Path.DirectorySeparatorChar));
        Directory.CreateDirectory(Path.GetDirectoryName(fullPath)!);
        var id = Path.GetFileNameWithoutExtension(relativePath);
        File.WriteAllText(fullPath,
            $"       IDENTIFICATION DIVISION.\n       PROGRAM-ID. {id}.\n       PROCEDURE DIVISION.\n           STOP RUN.\n");
        if (withEvidence)
        {
            DependencyEvidenceFixture.Write(repoRoot, sourceRoot, relativePath);
        }
    }

    private static void CopyDirectory(string sourceDir, string destinationDir)
    {
        Directory.CreateDirectory(destinationDir);
        foreach (var file in Directory.EnumerateFiles(sourceDir, "*", SearchOption.AllDirectories))
        {
            var relative = Path.GetRelativePath(sourceDir, file);
            var target = Path.Combine(destinationDir, relative);
            Directory.CreateDirectory(Path.GetDirectoryName(target)!);
            File.Copy(file, target, overwrite: true);
        }
    }

    private static async Task<JsonNode> SendRpcAsync(
        Stream writer,
        Stream reader,
        int id,
        string method,
        object parameters,
        CancellationToken cancellationToken)
    {
        var body = Encoding.UTF8.GetBytes(JsonSerializer.Serialize(new
        {
            jsonrpc = "2.0",
            id,
            method,
            @params = parameters
        }));
        var header = Encoding.ASCII.GetBytes($"Content-Length: {body.Length}\r\n\r\n");
        await writer.WriteAsync(header, cancellationToken);
        await writer.WriteAsync(body, cancellationToken);
        await writer.FlushAsync(cancellationToken);

        var headers = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        while (true)
        {
            var line = await ReadAsciiLineAsync(reader, cancellationToken);
            if (string.IsNullOrEmpty(line))
            {
                break;
            }

            var colon = line.IndexOf(':');
            headers[line[..colon].Trim()] = line[(colon + 1)..].Trim();
        }

        var responseBytes = new byte[int.Parse(headers["Content-Length"])];
        await reader.ReadExactlyAsync(responseBytes, cancellationToken);
        return JsonNode.Parse(responseBytes)!;
    }

    private static async Task<string> ReadAsciiLineAsync(Stream stream, CancellationToken cancellationToken)
    {
        var bytes = new List<byte>();
        var single = new byte[1];
        while (true)
        {
            var read = await stream.ReadAsync(single.AsMemory(0, 1), cancellationToken);
            if (read == 0)
            {
                break;
            }

            if (single[0] == (byte)'\n')
            {
                break;
            }

            if (single[0] != (byte)'\r')
            {
                bytes.Add(single[0]);
            }
        }

        return Encoding.ASCII.GetString(bytes.ToArray());
    }

    public void Dispose()
    {
        SqliteConnection.ClearAllPools();
        if (Directory.Exists(_root))
        {
            try { Directory.Delete(_root, recursive: true); } catch (IOException) { }
        }
    }

    private sealed class EchoPromptChatClient : IChatClient
    {
        public ChatClientMetadata Metadata { get; } = new("echo-test");

        public Task<ChatResponse> GetResponseAsync(
            IEnumerable<ChatMessage> messages,
            ChatOptions? options = null,
            CancellationToken cancellationToken = default)
        {
            var joined = string.Join("\n---\n", messages);
            return Task.FromResult(new ChatResponse(new ChatMessage(ChatRole.Assistant, joined)));
        }

        public async IAsyncEnumerable<ChatResponseUpdate> GetStreamingResponseAsync(
            IEnumerable<ChatMessage> messages,
            ChatOptions? options = null,
            [EnumeratorCancellation] CancellationToken cancellationToken = default)
        {
            await Task.CompletedTask;
            yield break;
        }

        public object? GetService(Type serviceType, object? serviceKey = null) => null;

        public void Dispose() { }
    }
}
