using System.Text.Json;
using System.Text.RegularExpressions;
using Microsoft.Extensions.Configuration;
using Microsoft.Extensions.Configuration.EnvironmentVariables;

namespace McpChatWeb.Services;

public sealed record PortalModelSnapshot(
    bool Connected,
    string Status,
    string ServiceType,
    string ModelId,
    string CodexModelId,
    string? Endpoint,
    bool NeedsSetup);

public sealed partial class PortalModelConfig
{
    private readonly IConfiguration _configuration;
    private readonly PortalState _portalState;
    private readonly string _contentRootPath;
    private readonly Func<string, string?> _getEnvironment;
    private readonly IReadOnlyList<string>? _explicitConfigRoots;

    public PortalModelConfig(
        IConfiguration configuration,
        PortalState portalState,
        string contentRootPath,
        Func<string, string?>? getEnvironment = null,
        IReadOnlyList<string>? explicitConfigRoots = null)
    {
        _configuration = configuration;
        _portalState = portalState;
        _contentRootPath = contentRootPath;
        _getEnvironment = getEnvironment ?? Environment.GetEnvironmentVariable;
        _explicitConfigRoots = explicitConfigRoots;
    }

    [GeneratedRegex(@"^(?:export\s+)?([A-Za-z_][A-Za-z0-9_]*)\s*=\s*(.*)$")]
    private static partial Regex EnvAssignment();

    [GeneratedRegex(@"\$\{([A-Za-z_][A-Za-z0-9_]*)\}|\$([A-Za-z_][A-Za-z0-9_]*)")]
    private static partial Regex VariableReference();

    public PortalModelSnapshot Resolve()
    {
        var roots = CandidateRoots();
        var envFileValues = LoadLocalEnvFiles(roots);
        var appSettingsValues = LoadAppSettingsFiles(roots);

        string? FromEnvOrFiles(params string[] keys)
        {
            foreach (var key in keys)
            {
                if (CleanValue(GetDirectValue(key)) is { } direct)
                    return direct;
            }
            foreach (var key in keys)
            {
                if (envFileValues.TryGetValue(key, out var fromEnvFile) && CleanValue(fromEnvFile) is { } clean)
                    return clean;
            }
            return null;
        }

        string? FromAppSettings(params string[] keys)
        {
            foreach (var key in keys)
            {
                if (appSettingsValues.TryGetValue(key, out var val) && CleanValue(val) is { } clean)
                    return clean;
            }
            return null;
        }

        var explicitEndpoint = CleanEndpoint(_portalState.ConnectedEndpoint)
            ?? CleanEndpoint(FromEnvOrFiles(
                "AI_ENDPOINT",
                "AZURE_OPENAI_ENDPOINT",
                "AISETTINGS__ENDPOINT",
                "AISettings:Endpoint",
                "AZURE_OPENAI_CHAT_ENDPOINT",
                "AISETTINGS__CHATENDPOINT",
                "AISettings:ChatEndpoint",
                "_MAIN_ENDPOINT"));
        var appSettingsEndpoint = CleanEndpoint(FromAppSettings("AISettings:Endpoint", "AISettings:ChatEndpoint"));
        var endpoint = explicitEndpoint ?? appSettingsEndpoint;

        var explicitServiceType = CleanValue(_portalState.ConnectedServiceType)
            ?? FromEnvOrFiles(
                "AI_SERVICE_TYPE",
                "AI_PROVIDER",
                "AZURE_OPENAI_SERVICE_TYPE",
                "AISETTINGS__SERVICETYPE",
                "AISettings:ServiceType");

        if (explicitServiceType is null && explicitEndpoint is null && HasCopilotSignal(envFileValues))
            explicitServiceType = "GitHubCopilot";

        var appSettingsServiceType = FromAppSettings("AISettings:ServiceType");
        var serviceType = explicitServiceType ?? appSettingsServiceType ?? "AzureOpenAI";

        var isCopilot = IsCopilotService(serviceType);
        var isOpenAi = serviceType.Equals("OpenAI", StringComparison.OrdinalIgnoreCase);

        // Config/appsettings.json ships with placeholder Azure endpoints alongside sample model names;
        // only fall back to its model defaults when a non-placeholder provider/endpoint is actually configured.
        var hasOpenAiKey = HasNonPlaceholderSecret(envFileValues, appSettingsValues,
            "OPENAI_API_KEY", "AZURE_OPENAI_API_KEY", "AISETTINGS__APIKEY", "AISettings:ApiKey", "_MAIN_API_KEY");
        var useAppSettingsModels = isCopilot
            || (isOpenAi && hasOpenAiKey)
            || endpoint is not null;

        string? ResolveKeySet(string[] keys)
            => FromEnvOrFiles(keys) ?? (useAppSettingsModels ? FromAppSettings(keys) : null);

        var codeKeys = new[]
        {
            "AI_CODE_MODEL",
            "COPILOT_CODE_MODEL",
            "AZURE_OPENAI_CODE_MODEL",
            "AZURE_OPENAI_CODEX_MODEL",
            "AZURE_OPENAI_CODEX_DEPLOYMENT_NAME",
            "AISETTINGS__CODEXMODELID",
            "AISettings:CodexModelId",
            "AISETTINGS__MODELID",
            "AISettings:ModelId",
            "AZURE_OPENAI_JAVA_CONVERTER_MODEL",
            "AZURE_OPENAI_COBOL_ANALYZER_MODEL",
            "AISETTINGS__JAVACONVERTERMODELID",
            "AISettings:JavaConverterModelId",
            "AISETTINGS__COBOLANALYZERMODELID",
            "AISettings:CobolAnalyzerModelId",
            "_CODE_MODEL",
            "AZURE_OPENAI_MODEL_ID",
            "AZURE_OPENAI_MODEL",
            "AZURE_OPENAI_DEPLOYMENT_NAME",
            "AISETTINGS__DEPLOYMENTNAME",
            "AISettings:DeploymentName",
            "COPILOT_MODEL",
            "AI_MODEL"
        };

        var chatKeys = new[]
        {
            "AI_CHAT_MODEL",
            "COPILOT_CHAT_MODEL",
            "AZURE_OPENAI_CHAT_MODEL_ID",
            "AZURE_OPENAI_CHAT_MODEL",
            "AISETTINGS__CHATMODELID",
            "AISettings:ChatModelId",
            "AZURE_OPENAI_CHAT_DEPLOYMENT_NAME",
            "AISETTINGS__CHATDEPLOYMENTNAME",
            "AISettings:ChatDeploymentName",
            "_CHAT_MODEL",
            "COPILOT_MODEL",
            "AI_MODEL",
            "AZURE_OPENAI_MODEL_ID",
            "AZURE_OPENAI_MODEL",
            "AZURE_OPENAI_DEPLOYMENT_NAME"
        };

        var rawCodeModel = CleanValue(_portalState.ActiveCodeModelId) ?? ResolveKeySet(codeKeys);
        var rawChatModel = CleanValue(_portalState.ActiveModelId) ?? ResolveKeySet(chatKeys);

        var codexModelId = rawCodeModel ?? rawChatModel;
        var chatModelId = rawChatModel ?? codexModelId;

        var hasModels = !string.IsNullOrWhiteSpace(chatModelId) || !string.IsNullOrWhiteSpace(codexModelId);
        var connected = hasModels || _portalState.DiscoveredModels.Count > 0;
        var needsSetup = !connected && endpoint is null && !isCopilot;

        return new PortalModelSnapshot(
            Connected: connected,
            Status: connected ? "Configured" : "Not configured",
            ServiceType: serviceType,
            ModelId: chatModelId ?? "Unknown",
            CodexModelId: codexModelId ?? "Unknown",
            Endpoint: endpoint,
            NeedsSetup: needsSetup);
    }

    public static bool IsCopilotService(string? serviceType) =>
        serviceType is not null &&
        (serviceType.Equals("GitHubCopilot", StringComparison.OrdinalIgnoreCase) ||
         serviceType.Equals("GitHubCopilotSDK", StringComparison.OrdinalIgnoreCase));

    private bool HasCopilotSignal(IReadOnlyDictionary<string, string> envFileValues)
    {
        foreach (var key in new[] { "COPILOT_MODEL", "COPILOT_CHAT_MODEL", "COPILOT_CODE_MODEL", "COPILOT_AUTH", "COPILOT_GITHUB_TOKEN" })
        {
            if (CleanValue(GetDirectValue(key)) is not null)
                return true;
            if (envFileValues.TryGetValue(key, out var v) && CleanValue(v) is not null)
                return true;
        }
        return false;
    }

    private bool HasNonPlaceholderSecret(
        IReadOnlyDictionary<string, string> envFileValues,
        IReadOnlyDictionary<string, string> appSettingsValues,
        params string[] keys)
    {
        foreach (var key in keys)
        {
            if (CleanValue(GetDirectValue(key)) is not null)
                return true;
            if (envFileValues.TryGetValue(key, out var fromEnv) && CleanValue(fromEnv) is not null)
                return true;
            if (appSettingsValues.TryGetValue(key, out var fromJson) && CleanValue(fromJson) is not null)
                return true;
        }
        return false;
    }

    private string? GetDirectValue(string key)
    {
        // In-memory test overrides registered after EnvironmentVariablesConfigurationProvider must win over host env.
        if (_configuration is IConfigurationRoot root)
        {
            var providers = root.Providers.ToList();
            for (var i = providers.Count - 1; i >= 0; i--)
            {
                if (providers[i] is EnvironmentVariablesConfigurationProvider)
                    break;
                if (providers[i].TryGet(key, out var overrideVal) && !string.IsNullOrWhiteSpace(overrideVal))
                    return overrideVal;
                if (key.Contains("__", StringComparison.Ordinal) &&
                    providers[i].TryGet(key.Replace("__", ":", StringComparison.Ordinal), out var colonOverride) &&
                    !string.IsNullOrWhiteSpace(colonOverride))
                    return colonOverride;
            }
        }

        if (_getEnvironment(key) is { Length: > 0 } envVal && !string.IsNullOrWhiteSpace(envVal))
            return envVal;

        if (key.Contains(':', StringComparison.Ordinal))
        {
            var envKey = key.Replace(":", "__", StringComparison.Ordinal);
            if (_getEnvironment(envKey) is { Length: > 0 } mapped && !string.IsNullOrWhiteSpace(mapped))
                return mapped;
            if (_getEnvironment(envKey.ToUpperInvariant()) is { Length: > 0 } upperMapped && !string.IsNullOrWhiteSpace(upperMapped))
                return upperMapped;
        }

        var cfgVal = _configuration[key];
        if (!string.IsNullOrWhiteSpace(cfgVal))
            return cfgVal;

        if (key.Contains("__", StringComparison.Ordinal))
        {
            var sectionKey = key.Replace("__", ":", StringComparison.Ordinal);
            var sectionVal = _configuration[sectionKey];
            if (!string.IsNullOrWhiteSpace(sectionVal))
                return sectionVal;
        }

        return null;
    }

    private IReadOnlyList<string> CandidateRoots()
    {
        if (_explicitConfigRoots is not null)
            return _explicitConfigRoots.Where(d => !string.IsNullOrWhiteSpace(d)).Select(Path.GetFullPath).Distinct(StringComparer.Ordinal).ToList();

        var candidates = new List<string>();
        var configuredRepoRoot = GetDirectValue(RepositoryRoot.Variable);
        if (!string.IsNullOrWhiteSpace(configuredRepoRoot) && Directory.Exists(configuredRepoRoot))
            candidates.Add(Path.GetFullPath(configuredRepoRoot));
        else
            candidates.Add(Path.GetFullPath(RepositoryRoot.Resolve(_contentRootPath)));

        if (!string.IsNullOrWhiteSpace(_contentRootPath))
        {
            candidates.Add(Path.GetFullPath(_contentRootPath));
            var parent = Directory.GetParent(_contentRootPath)?.FullName;
            if (!string.IsNullOrWhiteSpace(parent))
                candidates.Add(Path.GetFullPath(parent));
        }

        candidates.Add(Path.GetFullPath(Directory.GetCurrentDirectory()));
        return candidates.Distinct(StringComparer.Ordinal).ToList();
    }

    private Dictionary<string, string> LoadLocalEnvFiles(IReadOnlyList<string> roots)
    {
        var merged = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        foreach (var root in roots)
        {
            var envPath = Path.Combine(root, "Config", "ai-config.local.env");
            if (!File.Exists(envPath))
                continue;
            try
            {
                var info = new FileInfo(envPath);
                if ((info.Attributes & FileAttributes.ReparsePoint) != 0 || info.Length > 1024 * 1024)
                    continue;
                var fileVars = ParseEnvLines(File.ReadLines(envPath));
                foreach (var (key, value) in fileVars)
                    merged.TryAdd(key, value);
            }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException)
            {
            }
        }
        return merged;
    }

    internal Dictionary<string, string> ParseEnvLines(IEnumerable<string> lines)
    {
        var fileVars = new Dictionary<string, string>(StringComparer.Ordinal);
        foreach (var rawLine in lines)
        {
            var trimmed = rawLine.TrimEnd('\r').Trim();
            if (trimmed.Length == 0 || trimmed.StartsWith('#'))
                continue;
            var match = EnvAssignment().Match(trimmed);
            if (!match.Success)
                continue;

            var key = match.Groups[1].Value;
            var rawValue = Unquote(match.Groups[2].Value.Trim());
            var expanded = VariableReference().Replace(rawValue, m =>
            {
                var refName = m.Groups[1].Success ? m.Groups[1].Value : m.Groups[2].Value;
                if (GetDirectValue(refName) is { } direct)
                    return direct;
                return fileVars.TryGetValue(refName, out var local) ? local : string.Empty;
            });
            fileVars[key] = expanded;
        }
        return fileVars;
    }

    private static Dictionary<string, string> LoadAppSettingsFiles(IReadOnlyList<string> roots)
    {
        var merged = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        foreach (var root in roots)
        {
            var settingsPath = Path.Combine(root, "Config", "appsettings.json");
            if (!File.Exists(settingsPath))
                continue;
            try
            {
                var info = new FileInfo(settingsPath);
                if ((info.Attributes & FileAttributes.ReparsePoint) != 0 || info.Length > 2 * 1024 * 1024)
                    continue;
                using var stream = File.OpenRead(settingsPath);
                using var doc = JsonDocument.Parse(stream);
                if (doc.RootElement.ValueKind != JsonValueKind.Object)
                    continue;
                if (doc.RootElement.TryGetProperty("AISettings", out var ai) && ai.ValueKind == JsonValueKind.Object)
                {
                    foreach (var prop in ai.EnumerateObject())
                    {
                        if (prop.Name.StartsWith('_') || prop.Value.ValueKind != JsonValueKind.String)
                            continue;
                        if (prop.Value.GetString() is { Length: > 0 } str)
                            merged.TryAdd($"AISettings:{prop.Name}", str);
                    }
                }
            }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException)
            {
            }
        }
        return merged;
    }

    private static string Unquote(string value)
    {
        if (value.Length >= 2 &&
            ((value[0] == '"' && value[^1] == '"') || (value[0] == '\'' && value[^1] == '\'')))
            return value[1..^1];
        return value;
    }

    private static string? CleanValue(string? value)
    {
        if (string.IsNullOrWhiteSpace(value))
            return null;
        var trimmed = value.Trim();
        return IsPlaceholder(trimmed) ? null : trimmed;
    }

    private static string? CleanEndpoint(string? value)
    {
        var clean = CleanValue(value);
        if (clean is null || !Uri.TryCreate(clean, UriKind.Absolute, out var uri))
            return null;
        if (uri.Scheme is not ("http" or "https"))
            return null;
        return clean;
    }

    private static bool IsPlaceholder(string value) =>
        value.Contains("your-", StringComparison.OrdinalIgnoreCase) ||
        value.Contains("placeholder", StringComparison.OrdinalIgnoreCase) ||
        value.Contains("<your", StringComparison.OrdinalIgnoreCase) ||
        value.Equals("changeme", StringComparison.OrdinalIgnoreCase);
}
