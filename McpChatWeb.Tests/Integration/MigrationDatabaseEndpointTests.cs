using System;
using System.IO;
using System.Net.Http.Json;
using System.Text.Json.Nodes;
using System.Threading.Tasks;
using CobolToQuarkusMigration.Persistence;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Mvc.Testing;
using Microsoft.Data.Sqlite;
using Microsoft.Extensions.DependencyInjection;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace McpChatWeb.Tests.Integration;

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
}
