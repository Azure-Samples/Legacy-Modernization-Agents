using Xunit;

namespace McpChatWeb.Tests.Fixtures;

// SqliteConnection.ClearAllPools is process-wide: run in parallel, it disposed a connection another
// test class was still opening (ObjectDisposedException in InitializeAsync, about 1 run in 5).
[CollectionDefinition(Name, DisableParallelization = true)]
public sealed class SqlitePoolCollection
{
    public const string Name = "SQLite connection pools";
}
