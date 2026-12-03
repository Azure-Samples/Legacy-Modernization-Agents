namespace McpChatWeb.Services;

// Wording shown by the portal's Neo4j status dot. It matches the CLI's message
// ("Neo4j is not reachable at ... Start it with 'docker compose up -d neo4j'") so a
// user sees the same fix wherever the graph is missing.
public static class Neo4jHealth
{
    public const string NotReachableHint =
        "Start it with 'docker compose up -d neo4j' after loading Config/ai-config.local.env " +
        "(it needs NEO4J_PASSWORD); './doctor.sh rekt-full' also starts it. " +
        "If Neo4j runs on other ports, set NEO4J_BOLT_PORT and NEO4J_HTTP_PORT in " +
        "Config/ai-config.local.env and start the portal with './doctor.sh portal', " +
        "so doctor.sh and the portal use the same ports.";

    // The probe is an HTTP request to the browser port, which is not part of the Bolt URI,
    // so both are named.
    public static string NotReachableStatus(string boltUri, string httpPort, Exception ex)
    {
        var host = Uri.TryCreate(boltUri, UriKind.Absolute, out var parsed) ? parsed.Host : "localhost";
        return $"Not reachable at {WithoutCredentials(boltUri)} (HTTP check on {host}:{httpPort} failed: {ex.GetType().Name}).";
    }

    // A URI may carry user:password; the status is shown in the browser, so it is dropped.
    public static string WithoutCredentials(string uri)
    {
        if (!Uri.TryCreate(uri, UriKind.Absolute, out var parsed) || parsed.UserInfo.Length == 0)
            return uri;
        return new UriBuilder(parsed) { UserName = "", Password = "" }.Uri.ToString().TrimEnd('/');
    }
}
