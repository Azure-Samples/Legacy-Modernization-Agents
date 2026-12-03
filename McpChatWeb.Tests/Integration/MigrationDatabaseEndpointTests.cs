using System;
using System.IO;
using System.Net;
using System.Net.Http.Json;
using System.Text.Json.Nodes;
using System.Threading.Tasks;
using CobolToQuarkusMigration.Persistence;
using McpChatWeb.Configuration;
using McpChatWeb.Models;
using McpChatWeb.Services;
using McpChatWeb.Tests.Fixtures;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Mvc.Testing;
using Microsoft.Data.Sqlite;
using Microsoft.Extensions.DependencyInjection;
using Microsoft.Extensions.DependencyInjection.Extensions;
using Microsoft.Extensions.Logging.Abstractions;
using Microsoft.Extensions.Options;
using Xunit;

namespace McpChatWeb.Tests.Integration;

[Collection(SqlitePoolCollection.Name)]
public sealed class MigrationDatabaseEndpointTests : IDisposable
{
    private readonly DirectoryInfo _dir = Directory.CreateTempSubdirectory("portal-migration-db-");

    private string DbPath => Path.Join(_dir.FullName, "migration.db");

    public void Dispose()
    {
        SqliteConnection.ClearAllPools();
        try { _dir.Delete(recursive: true); } catch (IOException) { }
    }

    private async Task<SqliteMigrationRepository> CreateDatabaseAsync()
    {
        var repository = new SqliteMigrationRepository(DbPath, NullLogger<SqliteMigrationRepository>.Instance);
        await repository.InitializeAsync();
        return repository;
    }

    private WebApplicationFactory<Program> PortalOn(WebAppFactory factory, Action<IServiceCollection> services = null)
        => factory.WithWebHostBuilder(builder =>
        {
            builder.UseSetting("MIGRATION_DB_PATH", DbPath);
            if (services is not null) builder.ConfigureServices(services);
        });

    [Fact]
    public async Task HealthEndpoint_ReportsTheDatabaseNamedByMigrationDbPath()
    {
        var repository = await CreateDatabaseAsync();
        await repository.StartRunAsync("source", "output");
        await repository.StartRunAsync("source", "output");

        using var factory = new WebAppFactory();
        using var portal = PortalOn(factory);

        var body = await portal.CreateClient().GetFromJsonAsync<JsonObject>("/api/health/databases");

        var sqlite = body!["sqlite"]!;
        Assert.Equal(Path.GetFullPath(DbPath), sqlite["path"]!.GetValue<string>());
        Assert.True(sqlite["connected"]!.GetValue<bool>());
        Assert.Equal("Connected (2 runs)", sqlite["status"]!.GetValue<string>());
    }

    [Fact]
    public async Task RunSearchEndpoint_PointsAtTheDatabaseNamedByMigrationDbPath()
    {
        await CreateDatabaseAsync();

        using var factory = new WebAppFactory();
        using var portal = PortalOn(factory);

        var body = await portal.CreateClient().GetFromJsonAsync<JsonObject>("/api/search/run/1");

        var sqliteData = body!["sources"]!["sqlite"]!["data"]!;
        Assert.Equal(Path.GetFullPath(DbPath), sqliteData["database_path"]!.GetValue<string>());
        Assert.True(sqliteData["database_exists"]!.GetValue<bool>());
    }

    [Fact]
    public async Task ChatEndpoint_WithEmptyDatabase_StillSendsDatabaseContext()
    {
        await CreateDatabaseAsync();

        using var factory = new WebAppFactory();
        using var portal = PortalOn(factory);

        var response = await portal.CreateClient().PostAsJsonAsync("/api/chat", new ChatRequest("hello"));

        response.EnsureSuccessStatusCode();
        var payload = await response.Content.ReadFromJsonAsync<ChatResponse>();
        // The fake MCP client echoes the prompt it received, so this is the prompt the model would see.
        Assert.StartsWith("Echo: CONTEXT FROM DATABASE", payload!.Response);
        Assert.Contains("Total COBOL files: 0 (0 programs, 0 copybooks)", payload.Response);
    }

    [Fact]
    public async Task ChatEndpoint_WithEstateReadinessBeforeAnyRun_IncludesVerifiedAndBlockedDetails()
    {
        await CreateDatabaseAsync();

        using var factory = new WebAppFactory();
        var sourceRoot = Path.Combine(factory.ManagedRunRoot, "source");
        Directory.CreateDirectory(sourceRoot);
        await File.WriteAllTextAsync(
            Path.Combine(sourceRoot, "OK.cbl"),
            "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. OK.\n       PROCEDURE DIVISION.\n           STOP RUN.\n");
        await File.WriteAllTextAsync(
            Path.Combine(sourceRoot, "MISSING.cbl"),
            "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. MISSING.\n       PROCEDURE DIVISION.\n           STOP RUN.\n");
        CobolToQuarkusMigration.Tests.Helpers.DependencyEvidenceFixture.Write(factory.ManagedRunRoot, sourceRoot, "OK.cbl");

        using var portal = PortalOn(factory);
        var response = await portal.CreateClient().PostAsJsonAsync(
            "/api/chat",
            new ChatRequest("Why is MISSING.cbl blocked?"));

        response.EnsureSuccessStatusCode();
        var payload = await response.Content.ReadFromJsonAsync<ChatResponse>();
        Assert.Contains("ESTATE CONVERSION READINESS", payload!.Response);
        Assert.Contains("1 Verified", payload.Response);
        Assert.Contains("1 Blocked", payload.Response);
        Assert.Contains("MISSING.cbl", payload.Response);
    }

    [Fact]
    public async Task ChatEndpoint_WhenMcpServerHasNoRuns_SaysSoInsteadOfAnAiError()
    {
        if (OperatingSystem.IsWindows())
        {
            return;
        }

        await CreateDatabaseAsync();
        var script = Path.Join(_dir.FullName, "fake-mcp.sh");
        await File.WriteAllTextAsync(script,
            "echo 'No migration runs available in the database. Run the migration process first.' >&2\nexit 0\n");
        var options = Options.Create(new McpOptions
        {
            DotnetExecutable = "/bin/sh",
            AssemblyPath = script,
            ConfigPath = Path.Join(_dir.FullName, "unused.json"),
            WorkingDirectory = _dir.FullName
        });

        using var factory = new WebAppFactory();
        using var portal = PortalOn(factory, services =>
        {
            services.RemoveAll<IMcpClient>();
            services.AddSingleton<IMcpClient>(_ => new McpProcessClient(options));
        });

        var response = await portal.CreateClient().PostAsJsonAsync("/api/chat", new ChatRequest("hello"));

        Assert.Equal(HttpStatusCode.OK, response.StatusCode);
        var payload = await response.Content.ReadFromJsonAsync<ChatResponse>();
        Assert.StartsWith("There are no migration runs yet", payload!.Response);
        Assert.Contains("./doctor.sh run", payload.Response);
        Assert.DoesNotContain("copilot login", payload.Response);
    }
}
