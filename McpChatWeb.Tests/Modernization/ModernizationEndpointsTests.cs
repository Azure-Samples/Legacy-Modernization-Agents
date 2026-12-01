using System.Net;
using System.Net.Http.Json;
using System.Text.Json;
using System.Threading.Tasks;
using Xunit;

namespace McpChatWeb.Tests.Modernization;

public class ModernizationEndpointsTests : IClassFixture<Integration.WebAppFactory>
{
    private readonly Integration.WebAppFactory _factory;

    public ModernizationEndpointsTests(Integration.WebAppFactory factory) => _factory = factory;

    [Theory]
    [InlineData("/api/modernization/dependency-health")]
    [InlineData("/api/modernization/topology")]
    [InlineData("/api/modernization/service-chain")]
    [InlineData("/api/modernization/conversion-parity")]
    [InlineData("/api/modernization/flow/CUSTOMER.cbl")]
    [InlineData("/api/graph/rekt/runs")]
    public async Task Endpoints_AreMappedAndReturnJson(string url)
    {
        var client = _factory.CreateClient();

        var response = await client.GetAsync(url);

        Assert.Equal(HttpStatusCode.OK, response.StatusCode);
        Assert.Equal("application/json", response.Content.Headers.ContentType?.MediaType);
    }

    [Fact]
    public async Task DependencyHealth_ExposesFidelityBuckets()
    {
        var client = _factory.CreateClient();

        var payload = await client.GetFromJsonAsync<JsonElement>("/api/modernization/dependency-health");

        Assert.True(payload.TryGetProperty("totalPrograms", out _));
        Assert.True(payload.TryGetProperty("readinessScore", out _));
        Assert.True(payload.TryGetProperty("programs", out var programs));
        Assert.Equal(JsonValueKind.Array, programs.ValueKind);
    }

    [Fact]
    public async Task RektGraph_WithoutNeo4j_DegradesWithNote()
    {
        var client = _factory.CreateClient();

        var payload = await client.GetFromJsonAsync<JsonElement>("/api/graph/rekt/runs");

        Assert.Equal(JsonValueKind.Array, payload.GetProperty("runs").ValueKind);
        Assert.True(payload.TryGetProperty("note", out _));
    }

    [Fact]
    public async Task ConversionParity_ReportsWhichTargetsWereFound()
    {
        var client = _factory.CreateClient();

        var payload = await client.GetFromJsonAsync<JsonElement>("/api/modernization/conversion-parity");

        Assert.Equal(JsonValueKind.Array, payload.GetProperty("reports").ValueKind);
        // Absence must be explicit — an empty reports array alone reads as "everything passed".
        Assert.Equal(JsonValueKind.Array, payload.GetProperty("missingTargets").ValueKind);
        Assert.Equal(JsonValueKind.Array, payload.GetProperty("unreadableTargets").ValueKind);
    }

    [Fact]
    public async Task Flow_AcceptsSourceRelativeIdentityWithSlashes()
    {
        var client = _factory.CreateClient();

        // The route is a catch-all so nested identities survive routing.
        var response = await client.GetAsync("/api/modernization/flow/billing/CUSTOMER.cbl");

        Assert.Equal(HttpStatusCode.OK, response.StatusCode);
        var payload = await response.Content.ReadFromJsonAsync<JsonElement>();
        Assert.Equal("billing/CUSTOMER.cbl", payload.GetProperty("identity").GetString());
    }

    [Fact]
    public async Task AiLoopTeachEndpoints_AcceptCanonicalColonAndLegacyHashIds()
    {
        const string sessionName = "teach-20261130-181424-bb693a";
        var dir = System.IO.Directory.CreateTempSubdirectory("lma-teach-http-");
        try
        {
            var teachDir = System.IO.Path.Combine(dir.FullName, "output", "teach-parser", sessionName);
            System.IO.Directory.CreateDirectory(teachDir);
            await System.IO.File.WriteAllTextAsync(
                System.IO.Path.Combine(teachDir, "teach.json"),
                JsonSerializer.Serialize(new
                {
                    schemaVersion = 1,
                    activityKind = "teach-parser",
                    name = sessionName,
                    status = "completed",
                    startedAt = "2026-11-30T18:14:24Z",
                    finishedAt = "2026-11-30T18:15:00Z",
                    groups = System.Array.Empty<object>(),
                }));

            using var factory = _factory.WithWebHostBuilder(builder =>
                builder.ConfigureServices(services =>
                {
                    Microsoft.Extensions.DependencyInjection.Extensions.ServiceCollectionDescriptorExtensions.RemoveAll<McpChatWeb.Services.AiLoopReader>(services);
                    Microsoft.Extensions.DependencyInjection.ServiceCollectionServiceExtensions.AddSingleton(services, sp =>
                        new McpChatWeb.Services.AiLoopReader(
                            Microsoft.Extensions.DependencyInjection.ServiceProviderServiceExtensions.GetRequiredService<Microsoft.Extensions.Logging.ILogger<McpChatWeb.Services.AiLoopReader>>(sp),
                            dir.FullName));
                }));
            var client = factory.CreateClient();

            foreach (var id in new[] { sessionName, "teach:" + sessionName, "teach-6be00f6203e59cce49f15043" })
            {
                var response = await client.GetAsync($"/api/ai-loop/{System.Uri.EscapeDataString(id)}");
                Assert.Equal(HttpStatusCode.OK, response.StatusCode);
                var payload = await response.Content.ReadFromJsonAsync<JsonElement>();
                Assert.Equal(sessionName, payload.GetProperty("summary").GetProperty("runId").GetString());
            }
        }
        finally
        {
            dir.Delete(recursive: true);
        }
    }
}
