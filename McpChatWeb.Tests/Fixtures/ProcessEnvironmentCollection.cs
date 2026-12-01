using Xunit;

namespace McpChatWeb.Tests.Fixtures;

// Process-wide environment variables (REPO_ROOT, JAVA_OUTPUT_FOLDER) are read by WebApplicationFactory
// and endpoint readers, so tests that mutate them must not run alongside parallel collections.
[CollectionDefinition(Name, DisableParallelization = true)]
public sealed class ProcessEnvironmentCollection
{
    public const string Name = "Process environment";
}
