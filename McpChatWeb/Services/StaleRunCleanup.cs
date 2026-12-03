using Microsoft.Data.Sqlite;

namespace McpChatWeb.Services;

// Marks runs left in 'Running' by a crashed process as 'Cancelled'. A long run that still writes its
// metrics file (output/.metrics/<id>.jsonl) is alive, so it is left alone however long it has been going.
public static class StaleRunCleanup
{
    public static readonly TimeSpan MinimumAge = TimeSpan.FromHours(1);

    // The AI Loop's default for calling a quiet run interrupted (AiLoopOptions.StaleRunMinutes).
    public static readonly TimeSpan QuietFor = TimeSpan.FromMinutes(30);

    public static bool StillActive(string repoRoot, long runId, DateTime nowUtc, TimeSpan quietFor)
    {
        var metrics = Path.Join(repoRoot, "output", ".metrics", runId + ".jsonl");
        return File.Exists(metrics) && nowUtc - File.GetLastWriteTimeUtc(metrics) < quietFor;
    }

    public static async Task<int> CancelStaleAsync(SqliteConnection connection, string repoRoot, DateTime nowUtc, TimeSpan quietFor)
    {
        var candidates = new List<long>();
        await using (var select = connection.CreateCommand())
        {
            select.CommandText = @"SELECT id FROM runs WHERE status = 'Running' AND datetime(started_at) < datetime($cutoff)";
            select.Parameters.AddWithValue("$cutoff", (nowUtc - MinimumAge).ToString("yyyy-MM-dd HH:mm:ss", System.Globalization.CultureInfo.InvariantCulture));
            await using var reader = await select.ExecuteReaderAsync();
            while (await reader.ReadAsync()) candidates.Add(reader.GetInt64(0));
        }

        var cancelled = 0;
        foreach (var id in candidates.Where(id => !StillActive(repoRoot, id, nowUtc, quietFor)))
        {
            await using var update = connection.CreateCommand();
            update.CommandText = "UPDATE runs SET status = 'Cancelled', completed_at = datetime('now') WHERE id = $id AND status = 'Running'";
            update.Parameters.AddWithValue("$id", id);
            cancelled += await update.ExecuteNonQueryAsync();
        }
        return cancelled;
    }
}
