#nullable enable
using System;
using System.Collections.Generic;
using System.IO;
using System.Net;
using System.Net.Http.Json;
using System.Text.Json;
using System.Threading.Tasks;
using McpChatWeb.Services;
using McpChatWeb.Tests.Integration;
using Microsoft.AspNetCore.Builder;
using Microsoft.Extensions.Configuration;
using Xunit;

namespace McpChatWeb.Tests.Services;

public sealed class PortalConfigurationTests
{
    private static readonly Func<string, string?> EmptyEnv = _ => null;

    [Fact]
    public void PortalModelConfig_ResolvesRepoLocalEnvWithVariableExpansionWithoutExposingSecrets()
    {
        var repoDir = Directory.CreateTempSubdirectory("lma-model-cfg-");
        try
        {
            var cfgDir = Path.Join(repoDir.FullName, "Config");
            Directory.CreateDirectory(cfgDir);
            File.WriteAllText(Path.Join(cfgDir, "ai-config.local.env"), """
                _PROVIDER="GitHubCopilot"
                _CHAT_MODEL="claude-opus-4.6"
                _CODE_MODEL="gpt-5.3-codex"
                export AI_SERVICE_TYPE="GitHubCopilotSDK"
                export AI_CHAT_MODEL="${_CHAT_MODEL}"
                export AI_CODE_MODEL="${_CODE_MODEL}"
                export COPILOT_GITHUB_TOKEN="ghu_super_secret_do_not_expose"
                """);

            var config = new ConfigurationBuilder().Build();
            var resolver = new PortalModelConfig(config, new PortalState(), repoDir.FullName, EmptyEnv, [repoDir.FullName]);

            var snapshot = resolver.Resolve();

            Assert.True(snapshot.Connected);
            Assert.Equal("Configured", snapshot.Status);
            Assert.Equal("GitHubCopilotSDK", snapshot.ServiceType);
            Assert.Equal("claude-opus-4.6", snapshot.ModelId);
            Assert.Equal("gpt-5.3-codex", snapshot.CodexModelId);
            var serialized = JsonSerializer.Serialize(snapshot);
            Assert.DoesNotContain("ghu_super_secret_do_not_expose", serialized, StringComparison.Ordinal);
        }
        finally
        {
            repoDir.Delete(recursive: true);
        }
    }

    [Fact]
    public void PortalModelConfig_ResolvesAzureOpenAiAndCopilotEnvironmentVariables()
    {
        var azureEnv = new Dictionary<string, string?>(StringComparer.Ordinal)
        {
            ["AZURE_OPENAI_ENDPOINT"] = "https://demo-resource.openai.azure.com/",
            ["AZURE_OPENAI_DEPLOYMENT_NAME"] = "gpt-5-chat",
            ["AZURE_OPENAI_CODE_MODEL"] = "gpt-5.2-codex",
        };
        var azureResolver = new PortalModelConfig(
            new ConfigurationBuilder().Build(),
            new PortalState(),
            string.Empty,
            key => azureEnv.GetValueOrDefault(key),
            []);

        var azure = azureResolver.Resolve();
        Assert.True(azure.Connected);
        Assert.Equal("AzureOpenAI", azure.ServiceType);
        Assert.Equal("gpt-5-chat", azure.ModelId);
        Assert.Equal("gpt-5.2-codex", azure.CodexModelId);
        Assert.Equal("https://demo-resource.openai.azure.com/", azure.Endpoint);

        var copilotEnv = new Dictionary<string, string?>(StringComparer.Ordinal)
        {
            ["AI_SERVICE_TYPE"] = "GitHubCopilotSDK",
            ["COPILOT_MODEL"] = "claude-sonnet-4.6",
        };
        var copilotResolver = new PortalModelConfig(
            new ConfigurationBuilder().Build(),
            new PortalState(),
            string.Empty,
            key => copilotEnv.GetValueOrDefault(key),
            []);

        var copilot = copilotResolver.Resolve();
        Assert.True(copilot.Connected);
        Assert.Equal("GitHubCopilotSDK", copilot.ServiceType);
        Assert.Equal("claude-sonnet-4.6", copilot.ModelId);
        Assert.Equal("claude-sonnet-4.6", copilot.CodexModelId);
    }

    [Fact]
    public void PortalModelConfig_IgnoresTemplatePlaceholdersAndReportsNeedsSetup()
    {
        var repoDir = Directory.CreateTempSubdirectory("lma-model-placeholder-");
        try
        {
            var cfgDir = Path.Join(repoDir.FullName, "Config");
            Directory.CreateDirectory(cfgDir);
            File.WriteAllText(Path.Join(cfgDir, "appsettings.json"), """
                {
                  "AISettings": {
                    "ServiceType": "OpenAI",
                    "Endpoint": "https://your-resource.openai.azure.com/",
                    "ModelId": "gpt-5-mini",
                    "CodexModelId": "gpt-5.3-codex"
                  }
                }
                """);

            var resolver = new PortalModelConfig(new ConfigurationBuilder().Build(), new PortalState(), repoDir.FullName, EmptyEnv, [repoDir.FullName]);
            var snapshot = resolver.Resolve();

            Assert.False(snapshot.Connected);
            Assert.True(snapshot.NeedsSetup);
            Assert.Equal("Not configured", snapshot.Status);
        }
        finally
        {
            repoDir.Delete(recursive: true);
        }
    }

    [Fact]
    public async Task HealthDatabasesEndpoint_ReportsConfiguredChatAndCodeModelsInsteadOfUnknown()
    {
        using var factory = new WebAppFactory().WithWebHostBuilder(builder =>
        {
            builder.UseSetting("AISettings:ServiceType", "GitHubCopilotSDK");
            builder.UseSetting("AISettings:ChatModelId", "claude-opus-4.6");
            builder.UseSetting("AISettings:CobolAnalyzerModelId", "gpt-5.3-codex");
        });
        var client = factory.CreateClient();

        var response = await client.GetAsync("/api/health/databases");
        Assert.Equal(HttpStatusCode.OK, response.StatusCode);

        var payload = await response.Content.ReadFromJsonAsync<JsonElement>();
        var aiModel = payload.GetProperty("aiModel");
        Assert.True(aiModel.GetProperty("connected").GetBoolean());
        Assert.Equal("Configured", aiModel.GetProperty("status").GetString());
        Assert.Equal("claude-opus-4.6", aiModel.GetProperty("modelId").GetString());
        Assert.Equal("gpt-5.3-codex", aiModel.GetProperty("codexModelId").GetString());

        var active = await client.GetFromJsonAsync<JsonElement>("/api/models/active");
        Assert.Equal("GitHubCopilotSDK", active.GetProperty("serviceType").GetString());
        Assert.Equal("claude-opus-4.6", active.GetProperty("activeModelId").GetString());
        Assert.Equal("gpt-5.3-codex", active.GetProperty("codexModelId").GetString());
    }

    [Fact]
    public void PortalHostBinding_RespectsMcpWebPortThenAspNetCoreUrlsThenDefault()
    {
        var defaultResolution = PortalHostBinding.Resolve(EmptyEnv, null);
        Assert.Equal(PortalBindMode.DefaultUrl, defaultResolution.Mode);
        Assert.Equal(5028, defaultResolution.Port);
        Assert.Equal(PortalHostBinding.DefaultUrl, defaultResolution.Url);

        var aspNetUrls = PortalHostBinding.Resolve(key => key == "ASPNETCORE_URLS" ? "http://127.0.0.1:5099" : null, null);
        Assert.Equal(PortalBindMode.AspNetCoreEnvironment, aspNetUrls.Mode);
        Assert.Null(aspNetUrls.Port);
        Assert.Equal("http://127.0.0.1:5099", aspNetUrls.Url);

        var aspNetHttpPorts = PortalHostBinding.Resolve(key => key == "ASPNETCORE_HTTP_PORTS" ? "5088" : null, null);
        Assert.Equal(PortalBindMode.AspNetCoreEnvironment, aspNetHttpPorts.Mode);
        Assert.Null(aspNetHttpPorts.Port);

        var cliUrls = PortalHostBinding.Resolve(EmptyEnv, "http://127.0.0.1:5077");
        Assert.Equal(PortalBindMode.AspNetCoreEnvironment, cliUrls.Mode);
        Assert.Equal("http://127.0.0.1:5077", cliUrls.Url);

        var mcpPortWins = PortalHostBinding.Resolve(
            key => key switch
            {
                "MCP_WEB_PORT" => "5044",
                "ASPNETCORE_URLS" => "http://127.0.0.1:5099",
                "ASPNETCORE_HTTP_PORTS" => "5088",
                _ => null,
            },
            "http://127.0.0.1:5077");
        Assert.Equal(PortalBindMode.ExplicitMcpPort, mcpPortWins.Mode);
        Assert.Equal(5044, mcpPortWins.Port);
        Assert.Null(mcpPortWins.Url);

        var builderWithUrls = WebApplication.CreateBuilder();
        builderWithUrls.WebHost.UseSetting("urls", "http://127.0.0.1:5099");
        var configured = PortalHostBinding.Configure(builderWithUrls, key => key == "ASPNETCORE_URLS" ? "http://127.0.0.1:5099" : null);
        Assert.Equal(PortalBindMode.AspNetCoreEnvironment, configured.Mode);
        Assert.Equal("http://127.0.0.1:5099", builderWithUrls.WebHost.GetSetting("urls"));
    }
}
