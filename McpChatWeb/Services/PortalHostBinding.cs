using System.Globalization;
using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Server.Kestrel.Core;

namespace McpChatWeb.Services;

public enum PortalBindMode
{
    ExplicitMcpPort,
    AspNetCoreEnvironment,
    DefaultUrl
}

public sealed record PortalBindDecision(PortalBindMode Mode, int? Port, string? Url);

public static class PortalHostBinding
{
    public const string DefaultUrl = "http://localhost:5028";

    public static PortalBindDecision Resolve(Func<string, string?>? getEnvironment = null, string? commandLineUrls = null)
    {
        getEnvironment ??= Environment.GetEnvironmentVariable;

        var mcpPortRaw = getEnvironment("MCP_WEB_PORT")?.Trim();
        if (!string.IsNullOrEmpty(mcpPortRaw) &&
            int.TryParse(mcpPortRaw, NumberStyles.None, CultureInfo.InvariantCulture, out var webPort) &&
            webPort is >= 1 and <= 65535)
        {
            return new PortalBindDecision(PortalBindMode.ExplicitMcpPort, webPort, null);
        }

        var aspNetUrls = getEnvironment("ASPNETCORE_URLS")?.Trim();
        var aspNetHttpPorts = getEnvironment("ASPNETCORE_HTTP_PORTS")?.Trim();
        var cliUrls = commandLineUrls?.Trim();
        if (!string.IsNullOrEmpty(aspNetUrls) ||
            !string.IsNullOrEmpty(aspNetHttpPorts) ||
            !string.IsNullOrEmpty(cliUrls))
        {
            return new PortalBindDecision(PortalBindMode.AspNetCoreEnvironment, null, aspNetUrls ?? cliUrls);
        }

        return new PortalBindDecision(PortalBindMode.DefaultUrl, 5028, DefaultUrl);
    }

    public static PortalBindDecision Configure(WebApplicationBuilder builder, Func<string, string?>? getEnvironment = null)
    {
        var decision = Resolve(getEnvironment, builder.Configuration["urls"]);

        // Calling ListenAnyIP unconditionally overrides ASPNETCORE_URLS in Kestrel; only do so when MCP_WEB_PORT wins.
        builder.WebHost.ConfigureKestrel(serverOptions =>
        {
            serverOptions.ConfigureEndpointDefaults(listenOptions =>
            {
                listenOptions.UseConnectionLogging();
            });

            if (decision.Mode == PortalBindMode.ExplicitMcpPort && decision.Port is { } port)
            {
                serverOptions.ListenAnyIP(port, listenOptions =>
                {
                    listenOptions.Protocols = HttpProtocols.Http1;
                });
            }
        });

        if (decision.Mode == PortalBindMode.DefaultUrl && decision.Url is { } defaultUrl)
        {
            builder.WebHost.UseUrls(defaultUrl);
        }

        return decision;
    }
}
