using Neo4j.Driver;

namespace McpChatWeb.Services;

// The single Neo4j instance, which holds the REKT graph next to the migration graph. It is
// reached on the same settings as the migration repository. Each web host owns its own driver
// instance so stopping a test host never disposes a driver another host is still using.
public sealed class RektNeo4j : IAsyncDisposable
{
    public const string DefaultUser = "neo4j";

    public static RektNeo4j Disabled { get; } = new(isConfigured: false);

    public static string DefaultUri =>
        $"bolt://localhost:{FirstSet("NEO4J_BOLT_PORT") ?? "7687"}";

    private readonly object _gate = new();
    private IDriver? _driver;

    public RektNeo4j() : this(isConfigured: true) { }

    private RektNeo4j(bool isConfigured) => IsConfigured = isConfigured;

    public static string Uri =>
        FirstSet("ApplicationSettings__Neo4j__Uri", "NEO4J_URI") ?? DefaultUri;

    private static string User =>
        FirstSet("ApplicationSettings__Neo4j__Username", "NEO4J_USER") ?? DefaultUser;

    private static string? Password =>
        FirstSet("ApplicationSettings__Neo4j__Password", "NEO4J_PASSWORD");

    private static string? FirstSet(params string[] names) =>
        names.Select(Environment.GetEnvironmentVariable).FirstOrDefault(v => !string.IsNullOrEmpty(v));

    // A password is not required: a local graph may run with auth disabled, which is a normal
    // development setup. Isolated test hosts inject Disabled so unit tests never dial localhost.
    public bool IsConfigured { get; }

    public const string NotConfiguredNote =
        "REKT graph is not reachable. Start it with ./doctor.sh rekt-full, and set " +
        "NEO4J_PASSWORD if the instance requires authentication.";

    // Host-wide driver. Never dispose per request.
    public IDriver Driver
    {
        get
        {
            if (!IsConfigured)
                throw new InvalidOperationException("REKT graph driver is disabled for this host.");
            if (_driver is not null) return _driver;
            lock (_gate)
            {
                if (_driver is not null) return _driver;

                var password = Password;
                var auth = string.IsNullOrEmpty(password)
                    ? AuthTokens.None
                    : AuthTokens.Basic(User, password);

                _driver = GraphDatabase.Driver(
                    Uri,
                    auth,
                    o => o
                        .WithMaxConnectionPoolSize(50)
                        // Fail fast: the default is 60s, long enough to look like a hang.
                        .WithConnectionAcquisitionTimeout(TimeSpan.FromSeconds(15))
                        .WithMaxConnectionLifetime(TimeSpan.FromMinutes(30))
                        .WithConnectionTimeout(TimeSpan.FromSeconds(15)));

                return _driver;
            }
        }
    }

    public async ValueTask DisposeAsync()
    {
        IDriver? driver;
        lock (_gate) { driver = _driver; _driver = null; }
        if (driver is not null) await driver.DisposeAsync();
    }
}
