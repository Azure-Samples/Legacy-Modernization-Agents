using System.Net.Http;
using McpChatWeb.Services;
using Xunit;

namespace McpChatWeb.Tests.Services;

public class Neo4jHealthTests
{
    [Fact]
    public void NotReachableStatus_NamesBoltUriAndProbedHttpPort()
    {
        var status = Neo4jHealth.NotReachableStatus("bolt://localhost:7697", "7484", new HttpRequestException());

        Assert.Equal(
            "Not reachable at bolt://localhost:7697 (HTTP check on localhost:7484 failed: HttpRequestException).",
            status);
    }

    [Fact]
    public void NotReachableStatus_NeverShowsCredentialsFromTheUri()
    {
        var status = Neo4jHealth.NotReachableStatus("bolt://neo4j:s3cret@graph-host:7687", "7474", new System.TimeoutException());

        Assert.DoesNotContain("s3cret", status);
        Assert.StartsWith("Not reachable at bolt://graph-host:7687 (HTTP check on graph-host:7474", status);
    }
}
