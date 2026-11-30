using System;
using System.IO;
using System.Threading.Tasks;
using McpChatWeb.Services;
using McpChatWeb.Tests.Fixtures;
using Microsoft.Data.Sqlite;
using Xunit;

namespace McpChatWeb.Tests.Services;

// Portal startup cancelled every run older than an hour, so restarting the portal during a long
// conversion marked the live run Cancelled. A run that still writes its metrics file is kept.
[Collection(SqlitePoolCollection.Name)]
public class StaleRunCleanupTests : IDisposable
{
    private readonly string _root = Path.Combine(Path.GetTempPath(), "stale-runs-" + Guid.NewGuid().ToString("N"));
    private readonly DateTime _now = new(2026, 11, 30, 15, 0, 0, DateTimeKind.Utc);

    public StaleRunCleanupTests() => Directory.CreateDirectory(Path.Combine(_root, "output", ".metrics"));

    public void Dispose()
    {
        SqliteConnection.ClearAllPools();
        try { Directory.Delete(_root, recursive: true); } catch (IOException) { }
    }

    private void Metrics(int runId, TimeSpan age)
    {
        var path = Path.Combine(_root, "output", ".metrics", runId + ".jsonl");
        File.WriteAllText(path, "{}\n");
        File.SetLastWriteTimeUtc(path, _now - age);
    }

    private async Task<SqliteConnection> SeedAsync(params (int Id, string Status, TimeSpan Age)[] runs)
    {
        var connection = new SqliteConnection($"Data Source={Path.Combine(_root, "migration.db")}");
        await connection.OpenAsync();
        await using (var create = connection.CreateCommand())
        {
            create.CommandText = "CREATE TABLE runs (id INTEGER PRIMARY KEY, status TEXT, started_at TEXT, completed_at TEXT)";
            await create.ExecuteNonQueryAsync();
        }
        foreach (var (id, status, age) in runs)
        {
            await using var insert = connection.CreateCommand();
            insert.CommandText = "INSERT INTO runs (id, status, started_at) VALUES ($id, $status, $started)";
            insert.Parameters.AddWithValue("$id", id);
            insert.Parameters.AddWithValue("$status", status);
            insert.Parameters.AddWithValue("$started", (_now - age).ToString("yyyy-MM-ddTHH:mm:ss.fffffffZ", System.Globalization.CultureInfo.InvariantCulture));
            await insert.ExecuteNonQueryAsync();
        }
        return connection;
    }

    private static async Task<string?> StatusAsync(SqliteConnection connection, int id)
    {
        await using var select = connection.CreateCommand();
        select.CommandText = "SELECT status FROM runs WHERE id = $id";
        select.Parameters.AddWithValue("$id", id);
        return (string?)await select.ExecuteScalarAsync();
    }

    [Fact]
    public async Task OnlyLongQuietRunsAreCancelled()
    {
        Metrics(1, TimeSpan.FromMinutes(2));   // long run, still writing
        Metrics(2, TimeSpan.FromHours(2));     // long run, quiet: the process is gone
        Metrics(4, TimeSpan.FromHours(3));     // already finished
        await using var connection = await SeedAsync(
            (1, "Running", TimeSpan.FromHours(3)),
            (2, "Running", TimeSpan.FromHours(3)),
            (3, "Running", TimeSpan.FromHours(2)),     // no metrics file at all
            (4, "Completed", TimeSpan.FromHours(4)),
            (5, "Running", TimeSpan.FromMinutes(20))); // too young to judge

        var cancelled = await StaleRunCleanup.CancelStaleAsync(connection, _root, _now, StaleRunCleanup.QuietFor);

        Assert.Equal(2, cancelled);
        Assert.Equal("Running", await StatusAsync(connection, 1));
        Assert.Equal("Cancelled", await StatusAsync(connection, 2));
        Assert.Equal("Cancelled", await StatusAsync(connection, 3));
        Assert.Equal("Completed", await StatusAsync(connection, 4));
        Assert.Equal("Running", await StatusAsync(connection, 5));
    }
}
