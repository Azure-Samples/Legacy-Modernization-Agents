using McpChatWeb.Services;

namespace McpChatWeb.Endpoints;

public static class TokenUsageEndpoints
{
    public static void MapTokenUsageEndpoints(this WebApplication app)
    {
        // tzOffsetMinutes is the person's offset from UTC (local = UTC + offset), so hour, day and week buckets match their clock.
        app.MapGet("/api/token-usage", async (string? window, string? runId, int? tzOffsetMinutes, TokenUsageReader reader,
                HttpContext context, CancellationToken ct) =>
            {
                context.Response.Headers.CacheControl = "no-store";
                var selected = string.IsNullOrWhiteSpace(window) ? "7d" : window.Trim().ToLowerInvariant();
                if (!TokenUsageReader.Windows.ContainsKey(selected))
                    return Results.BadRequest(new { error = $"Unknown window. Use one of: {string.Join(", ", TokenUsageReader.Windows.Keys)}." });
                if (runId is not null && !TokenUsageReader.IsValidRunId(runId))
                    return Results.BadRequest(new { error = "Invalid run id." });
                return Results.Ok(await reader.GetReportAsync(selected, runId, tzOffsetMinutes ?? 0, ct));
            })
            .WithTags("Token usage")
            .WithName("GetTokenUsage")
            .WithSummary("Token counts the AI providers reported, per run, per agent and per hour, day and week. Calls without a reported count are listed separately and never estimated.");
    }
}
