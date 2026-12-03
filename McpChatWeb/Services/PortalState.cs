using McpChatWeb.Models;

namespace McpChatWeb.Services;

public sealed class PortalState
{
    public string? ActiveModelId { get; set; }

    public string? ActiveCodeModelId { get; set; }

    public List<ModelInfo> DiscoveredModels { get; } = new();

    public string? ConnectedServiceType { get; set; }

    public string? ConnectedEndpoint { get; set; }

    public bool ConnectedViaDefaultCredential { get; set; }
}
