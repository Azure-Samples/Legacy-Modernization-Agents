using System.IO;
using System.Net.Http;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Estate;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using CobolToQuarkusMigration.Persistence;
using Neo4j.Driver;

namespace CobolToQuarkusMigration.Mcp;

// Minimal Model Context Protocol server that exposes migration insights, estate readiness, and graph data.
public sealed class McpServer
{
    private readonly IMigrationRepository _repository;
    private readonly int _runId;
    private readonly string _repoRoot;
    private readonly bool _allowAutoNeo4j;
    private readonly bool _ownsRektDriver;
    private IDriver? _rektDriver;
    private readonly ILogger<McpServer> _logger;
    private readonly StreamReader _reader;
    private bool _inputClosed;
    private readonly StreamWriter _writer;
    private readonly Stream _outputStream;
    private readonly JsonSerializerOptions _jsonOptions = new(JsonSerializerDefaults.Web)
    {
        WriteIndented = false
    };
    private readonly AISettings? _aiSettings;
    private readonly IChatClient? _chatClient;
    private readonly ResponsesApiClient? _responsesClient;
    private readonly string? _modelId;
    // Portal chat runs outside any conversion run, so its usage is kept apart from the run metrics.
    private readonly AiUsageLog _usageLog = AiUsageLog.ForRepository();
    // messages/create is how the portal's POST /api/chat reaches the model.
    private const string PortalChatEndpoint = "POST /api/chat";
    private readonly BusinessLogicExtractorAgent? _extractorAgent;
    private readonly ProfileManager _profileManager;

    // Used only when the caller does not send maxOutputTokens (the portal sends PortalChat.MaxAnswerTokens).
    private const int DefaultChatMaxOutputTokens = 4000;
    private MigrationRunSummary? _runSummaryCache;
    private DependencyMap? _dependencyMapCache;
    private IReadOnlyList<CobolAnalysis>? _analysisCache;
    private EstateGraph? _estateGraphCache;
    private DateTimeOffset _estateGraphCachedAt;

    public McpServer(
        IMigrationRepository repository,
        int runId,
        ILogger<McpServer> logger,
        AISettings? aiSettings = null,
        IChatClient? chatClient = null,
        ResponsesApiClient? responsesClient = null,
        string? repoRoot = null,
        Stream? inputStream = null,
        Stream? outputStream = null,
        IDriver? rektDriver = null,
        bool allowAutoNeo4j = false)
    {
        _repository = repository;
        _runId = runId;
        _repoRoot = Path.GetFullPath(string.IsNullOrWhiteSpace(repoRoot) ? Directory.GetCurrentDirectory() : repoRoot);
        _rektDriver = rektDriver;
        _allowAutoNeo4j = allowAutoNeo4j;
        _ownsRektDriver = rektDriver is null;
        _logger = logger;
        _aiSettings = aiSettings;
        _chatClient = chatClient;
        _responsesClient = responsesClient;
        
        _profileManager = new ProfileManager(Path.Combine(AppDomain.CurrentDomain.BaseDirectory, "Config", "GenerationProfiles.json"));

        // Use provided IChatClient or create one from settings
        if (_chatClient != null)
        {
            _modelId = _aiSettings?.ChatDeploymentName ?? _aiSettings?.ChatModelId ?? _aiSettings?.DeploymentName ?? _aiSettings?.ModelId ?? "chat-model";
            _logger.LogInformation("IChatClient provided for custom Q&A with model {ModelId}", _modelId);
        }
        else
        {
            // Prefer chat-specific settings for portal/Q&A; fall back to general model settings
            var chatEndpoint = _aiSettings?.ChatEndpoint;
            var chatApiKey = _aiSettings?.ChatApiKey;
            var chatDeployment = _aiSettings?.ChatDeploymentName;

            if (string.IsNullOrWhiteSpace(chatEndpoint)) chatEndpoint = _aiSettings?.Endpoint;
            if (string.IsNullOrWhiteSpace(chatApiKey)) chatApiKey = _aiSettings?.ApiKey;
            if (string.IsNullOrWhiteSpace(chatDeployment)) chatDeployment = _aiSettings?.ChatModelId;
            if (string.IsNullOrWhiteSpace(chatDeployment)) chatDeployment = _aiSettings?.DeploymentName;
            if (string.IsNullOrWhiteSpace(chatDeployment)) chatDeployment = _aiSettings?.ModelId;

            if (!string.IsNullOrEmpty(chatDeployment))
            {
                try
                {
                    // Build a chat-specific AISettings so CreateChatClientFromSettings
                    // picks the right provider (Azure OpenAI vs GitHub Copilot vs OpenAI).
                    // Note: chatApiKey may be null/empty for Entra ID (DefaultAzureCredential) auth.
                    var chatSettings = new AISettings
                    {
                        ServiceType = _aiSettings?.ServiceType ?? "AzureOpenAI",
                        Endpoint = chatEndpoint ?? string.Empty,
                        ApiKey = chatApiKey,
                        ModelId = chatDeployment,
                        DeploymentName = chatDeployment,
                        ChatEndpoint = chatEndpoint ?? string.Empty,
                        ChatApiKey = chatApiKey,
                        ChatModelId = chatDeployment,
                        ChatDeploymentName = chatDeployment
                    };
                    _chatClient = ChatClientFactory.CreateChatClientFromSettings(chatSettings, _logger);
                    _modelId = chatDeployment;
                    _logger.LogInformation("IChatClient initialized for custom Q&A with model {ModelId} (ServiceType={ServiceType})", _modelId, chatSettings.ServiceType);
                }
                catch (Exception ex)
                {
                    _logger.LogWarning(ex, "Failed to initialize IChatClient for custom Q&A (ServiceType={ServiceType})", _aiSettings?.ServiceType);
                }
            }
        }

        // Initialize Agents - Prefer ResponsesApiClient if available
        ILogger<BusinessLogicExtractorAgent> extractorLogger;
        if (logger is ILogger<BusinessLogicExtractorAgent> existingExtractorLogger)
        {
            extractorLogger = existingExtractorLogger;
        }
        else
        {
            using var loggerFactory = new LoggerFactory();
            extractorLogger = loggerFactory.CreateLogger<BusinessLogicExtractorAgent>();
        }
        
        if (_responsesClient != null)
        {
            _extractorAgent = new BusinessLogicExtractorAgent(_responsesClient, extractorLogger, _aiSettings?.ModelId ?? "extractor-model");
            _logger.LogInformation("Agents initialized with ResponsesApiClient");
        }
        else if (_chatClient != null)
        {
             _extractorAgent = new BusinessLogicExtractorAgent(_chatClient, extractorLogger, _modelId ?? "extractor-model");
             _logger.LogInformation("Agents initialized with IChatClient");
        }
        else
        {
            _extractorAgent = null;
            _logger.LogWarning("AI Client not available, Agents will not be functional.");
        }

        var effectiveInput = inputStream ?? Console.OpenStandardInput();
        _outputStream = outputStream ?? Console.OpenStandardOutput();
        _reader = new StreamReader(effectiveInput, new UTF8Encoding(false), detectEncodingFromByteOrderMarks: false, bufferSize: 1024, leaveOpen: inputStream is not null);
        _writer = new StreamWriter(_outputStream, new UTF8Encoding(false), bufferSize: 1024, leaveOpen: outputStream is not null)
        {
            AutoFlush = true
        };
    }

    public async Task RunAsync(CancellationToken cancellationToken)
    {
        _logger.LogInformation("MCP server started for migration run {RunId}", _runId);

        try
        {
            while (!cancellationToken.IsCancellationRequested)
            {
                var request = await ReadRequestAsync(cancellationToken);
                if (request is null)
                {
                    // EOF means the parent process is gone; looping on a closed pipe orphans this server.
                    if (_inputClosed)
                    {
                        _logger.LogInformation("MCP input closed; shutting down");
                        return;
                    }
                    await Task.Delay(25, cancellationToken);
                    continue;
                }

                using (request)
                {
                    if (request.Method is null)
                    {
                        await WriteErrorAsync(request.Id, -32600, "Invalid request");
                        continue;
                    }

                    try
                    {
                        switch (request.Method)
                        {
                            case "initialize":
                                await HandleInitializeAsync(request);
                                break;
                            case "ping":
                                await WriteResultAsync(request.Id, new JsonObject());
                                break;
                            case "shutdown":
                                await WriteResultAsync(request.Id, new JsonObject());
                                _logger.LogInformation("Shutdown requested via MCP");
                                return;
                            case "resources/list":
                                await HandleResourcesListAsync(request);
                                break;
                            case "resources/read":
                                await HandleResourceReadAsync(request);
                                break;
                            case "messages/create":
                                await HandleMessagesCreateAsync(request);
                                break;
                            case "tools/call":
                                await HandleToolsCallAsync(request);
                                break;
                            case "tools/list":
                                await HandleToolsListAsync(request);
                                break;
                            default:
                                if (request.Id.HasValue)
                                {
                                    await WriteErrorAsync(request.Id, -32601, $"Method '{request.Method}' not found");
                                }
                                _logger.LogDebug("Ignored MCP notification for method {Method}", request.Method);
                                break;
                        }
                    }
                    catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
                    {
                        throw;
                    }
                    catch (Exception ex)
                    {
                        _logger.LogError(ex, "Error handling MCP method {Method}", request.Method);
                        if (request.Id.HasValue)
                        {
                            await WriteErrorAsync(request.Id, -32603, ex.Message);
                        }
                    }
                }
            }
        }
        finally
        {
            if (_ownsRektDriver && _rektDriver is not null)
            {
                await _rektDriver.DisposeAsync();
                _rektDriver = null;
            }
        }
    }

    private async Task HandleInitializeAsync(JsonRpcRequest request)
    {
        var result = new JsonObject
        {
            ["serverInfo"] = new JsonObject
            {
                ["name"] = "cobol-migration-insights",
                ["version"] = "0.2.0"  // Bumped version for AF migration
            },
            ["capabilities"] = new JsonObject
            {
                ["tools"] = new JsonObject
                {
                    ["list"] = true,
                    ["call"] = true
                },
                ["resources"] = new JsonObject
                {
                    ["list"] = true,
                    ["read"] = true
                },
                ["messages"] = new JsonObject
                {
                    ["create"] = new JsonObject
                    {
                        ["contentTypes"] = new JsonArray("text")
                    }
                }
            }
        };

        await WriteResultAsync(request.Id, result);
    }

    private async Task HandleResourcesListAsync(JsonRpcRequest request)
    {
        var resources = new JsonArray();
        if (_runId > 0)
        {
            resources.Add(BuildResource($"insights://runs/{_runId}/summary", "application/json", "High-level metrics for the migration run"));
            resources.Add(BuildResource($"insights://runs/{_runId}/dependencies", "application/json", "Dependency map and Mermaid diagram"));
            resources.Add(BuildResource($"insights://runs/{_runId}/analyses", "application/json", "Index of analyzed COBOL programs"));
            resources.Add(BuildResource($"insights://runs/{_runId}/analyses/<program>", "application/json", "Structured analysis for a specific COBOL file"));
            resources.Add(BuildResource($"insights://runs/{_runId}/graph", "application/json", "Dependency graph visualization data (Neo4j)"));
            resources.Add(BuildResource($"insights://runs/{_runId}/circular-dependencies", "application/json", "Circular dependency cycles detected in codebase"));
            resources.Add(BuildResource($"insights://runs/{_runId}/critical-files", "application/json", "Files with highest dependency connections"));
            resources.Add(BuildResource($"insights://runs/{_runId}/impact/<filename>", "application/json", "Impact analysis for a specific file"));

            // Smart Chunking resources
            resources.Add(BuildResource($"insights://runs/{_runId}/chunks", "application/json", "Chunk processing status for all files in the run"));
            resources.Add(BuildResource($"insights://runs/{_runId}/chunks/<filename>", "application/json", "Detailed chunk metadata for a specific file"));
            resources.Add(BuildResource($"insights://runs/{_runId}/signatures", "application/json", "All method signatures across the run for consistency tracking"));
            resources.Add(BuildResource($"insights://runs/{_runId}/signatures/<filename>", "application/json", "Method signatures for a specific file"));
            resources.Add(BuildResource($"insights://runs/{_runId}/source/<filename>", "text/x-cobol", "Original COBOL source code"));
        }

        if (HasEstateReadiness())
        {
            resources.Add(BuildResource("insights://estate/readiness", "application/json", "Estate Mission Control readiness (Verified, Converted with assumptions, Blocked, Skipped: low confidence)"));
            resources.Add(BuildResource("insights://estate/readiness/<program>", "application/json", "Conversion readiness, blockers and assumptions for a specific COBOL program"));
        }

        if (HasEstateGraph())
        {
            resources.Add(BuildResource("insights://estate/graph", "application/json", "Estate Dependency Graph across programs, copybooks, transactions, Db2 tables, VSAM, JCL jobs, clusters, waves, and hubs"));
            resources.Add(BuildResource("insights://estate/graph/<node>", "application/json", "Estate Dependency Graph incoming and outgoing edges for a specific node or program"));
        }

        if (_rektDriver is not null || _allowAutoNeo4j)
        {
            resources.Add(BuildResource("insights://rekt/graph", "application/json", "Neo4j AST, Control-Flow (CFG), DataStructure, and JCL graph overview across scanned COBOL programs and JCL jobs"));
            resources.Add(BuildResource("insights://rekt/graph/<program>", "application/json", "Neo4j AST nodes, CFG edges (FOLLOWED_BY, JUMPS_TO), DataStructure fields, or JCL graph details for a specific program or job"));
        }

        var result = new JsonObject
        {
            ["resources"] = resources
        };

        await WriteResultAsync(request.Id, result);
    }

    private async Task HandleResourceReadAsync(JsonRpcRequest request)
    {
        if (!request.Params.HasValue)
        {
            await WriteErrorAsync(request.Id, -32602, "Missing params");
            return;
        }

        var uri = ExtractUri(request.Params.Value);
        if (uri is null)
        {
            await WriteErrorAsync(request.Id, -32602, "Missing resource uri");
            return;
        }

        var contents = new JsonArray();
        switch (uri)
        {
            case var readinessUri when string.Equals(readinessUri, "insights://estate/readiness", StringComparison.OrdinalIgnoreCase):
                contents.Add(await BuildContentAsync(uri, await BuildEstateReadinessPayloadAsync(programFilter: null, estateFilter: null, labelFilter: null, forceRefresh: false)));
                break;
            case var estateGraphUri when string.Equals(estateGraphUri, "insights://estate/graph", StringComparison.OrdinalIgnoreCase):
                contents.Add(await BuildContentAsync(uri, EstateGraphChatFormatter.BuildPayload(LoadEstateGraph(), nodeFilter: null, kindFilter: null)));
                break;
            case var rektGraphUri when string.Equals(rektGraphUri, "insights://rekt/graph", StringComparison.OrdinalIgnoreCase):
                contents.Add(await BuildContentAsync(uri, await Neo4jGraphChatReader.BuildPayloadAsync(GetOrCreateRektDriver(), ResolveRektNeo4jUri(), programFilter: null, scanRunId: null, CancellationToken.None)));
                break;
            case var summaryUri when summaryUri.EndsWith("/summary", StringComparison.OrdinalIgnoreCase):
                contents.Add(await BuildContentAsync(uri, await BuildSummaryPayloadAsync()));
                break;
            case var dependenciesUri when dependenciesUri.EndsWith("/dependencies", StringComparison.OrdinalIgnoreCase):
                contents.Add(await BuildContentAsync(uri, await BuildDependencyPayloadAsync()));
                break;
            case var analysesUri when analysesUri.EndsWith("/analyses", StringComparison.OrdinalIgnoreCase):
                contents.Add(await BuildContentAsync(uri, await BuildAnalysesIndexPayloadAsync()));
                break;
            case var graphUri when graphUri.EndsWith("/graph", StringComparison.OrdinalIgnoreCase):
                {
                    _logger.LogInformation("🔍 Processing graph request for URI: {Uri}", uri);
                    var runIdFromUri = ExtractRunIdFromUri(uri);
                    _logger.LogInformation("🔍 Extracted runId: {RunId} from URI: {Uri}", runIdFromUri, uri);
                    contents.Add(await BuildContentAsync(uri, (await BuildGraphPayloadAsync(runIdFromUri))!));
                }
                break;
            case var circularUri when circularUri.EndsWith("/circular-dependencies", StringComparison.OrdinalIgnoreCase):
                contents.Add(await BuildContentAsync(uri, (await BuildCircularDependenciesPayloadAsync())!));
                break;
            case var criticalUri when criticalUri.EndsWith("/critical-files", StringComparison.OrdinalIgnoreCase):
                contents.Add(await BuildContentAsync(uri, (await BuildCriticalFilesPayloadAsync())!));
                break;
            default:
                if (uri.StartsWith("insights://estate/readiness/", StringComparison.OrdinalIgnoreCase))
                {
                    var program = Uri.UnescapeDataString(uri["insights://estate/readiness/".Length..]);
                    var payload = await BuildEstateReadinessPayloadAsync(program, estateFilter: null, labelFilter: null, forceRefresh: false);
                    if (payload["programs"] is JsonArray matched && matched.Count == 0)
                    {
                        await WriteErrorAsync(request.Id, -32001, $"Readiness for '{program}' not found");
                        return;
                    }
                    contents.Add(await BuildContentAsync(uri, payload));
                }
                else if (uri.StartsWith("insights://estate/graph/", StringComparison.OrdinalIgnoreCase))
                {
                    var node = Uri.UnescapeDataString(uri["insights://estate/graph/".Length..]);
                    var payload = EstateGraphChatFormatter.BuildPayload(LoadEstateGraph(), nodeFilter: node, kindFilter: null);
                    if (payload["nodes"] is JsonArray matchedNodes && matchedNodes.Count == 0)
                    {
                        await WriteErrorAsync(request.Id, -32001, $"Estate graph node '{node}' not found");
                        return;
                    }
                    contents.Add(await BuildContentAsync(uri, payload));
                }
                else if (uri.StartsWith("insights://rekt/graph/", StringComparison.OrdinalIgnoreCase))
                {
                    var target = Uri.UnescapeDataString(uri["insights://rekt/graph/".Length..]);
                    var payload = await Neo4jGraphChatReader.BuildPayloadAsync(GetOrCreateRektDriver(), ResolveRektNeo4jUri(), programFilter: target, scanRunId: null, CancellationToken.None);
                    if (payload["connected"]?.GetValue<bool>() != true)
                    {
                        await WriteErrorAsync(request.Id, -32002, payload["note"]?.GetValue<string>() ?? "Neo4j REKT graph is not reachable");
                        return;
                    }
                    var astNodes = payload["astNodeCount"]?.GetValue<long>() ?? 0;
                    var dataNodes = payload["dataStructureCount"]?.GetValue<long>() ?? 0;
                    if (astNodes == 0 && dataNodes == 0)
                    {
                        await WriteErrorAsync(request.Id, -32001, $"Neo4j AST/CFG graph program '{target}' not found");
                        return;
                    }
                    contents.Add(await BuildContentAsync(uri, payload));
                }
                else if (uri.Contains("/analyses/", StringComparison.OrdinalIgnoreCase))
                {
                    var program = uri[(uri.LastIndexOf('/') + 1)..];
                    var payload = await BuildAnalysisPayloadAsync(Uri.UnescapeDataString(program));
                    if (payload is null)
                    {
                        await WriteErrorAsync(request.Id, -32001, $"Analysis for '{program}' not found");
                        return;
                    }

                    contents.Add(await BuildContentAsync(uri, payload));
                }
                else if (uri.Contains("/impact/", StringComparison.OrdinalIgnoreCase))
                {
                    var fileName = uri[(uri.LastIndexOf('/') + 1)..];
                    var payload = await BuildImpactAnalysisPayloadAsync(Uri.UnescapeDataString(fileName));
                    if (payload is null)
                    {
                        await WriteErrorAsync(request.Id, -32001, $"Impact analysis for '{fileName}' not available");
                        return;
                    }

                    contents.Add(await BuildContentAsync(uri, payload));
                }
                // Smart Chunking resources
                else if (uri.EndsWith("/chunks", StringComparison.OrdinalIgnoreCase))
                {
                    contents.Add(await BuildContentAsync(uri, (await BuildChunkStatusPayloadAsync())!));
                }
                else if (uri.Contains("/chunks/", StringComparison.OrdinalIgnoreCase))
                {
                    var fileName = uri[(uri.LastIndexOf('/') + 1)..];
                    var payload = await BuildChunkDetailsPayloadAsync(Uri.UnescapeDataString(fileName));
                    if (payload is null)
                    {
                        await WriteErrorAsync(request.Id, -32001, $"No chunks found for '{fileName}'");
                        return;
                    }
                    contents.Add(await BuildContentAsync(uri, payload));
                }
                else if (uri.EndsWith("/signatures", StringComparison.OrdinalIgnoreCase))
                {
                    contents.Add(await BuildContentAsync(uri, (await BuildAllSignaturesPayloadAsync())!));
                }
                else if (uri.Contains("/signatures/", StringComparison.OrdinalIgnoreCase))
                {
                    var fileName = uri[(uri.LastIndexOf('/') + 1)..];
                    var payload = await BuildFileSignaturesPayloadAsync(Uri.UnescapeDataString(fileName));
                    if (payload is null)
                    {
                        await WriteErrorAsync(request.Id, -32001, $"No signatures found for '{fileName}'");
                        return;
                    }
                    contents.Add(await BuildContentAsync(uri, payload));
                }
                else if (uri.Contains("/source/", StringComparison.OrdinalIgnoreCase))
                {
                    var fileName = uri[(uri.LastIndexOf('/') + 1)..];
                    var sourceCode = await GetCobolSourceAsync(Uri.UnescapeDataString(fileName));
                    
                    if (sourceCode is null)
                    {
                         await WriteErrorAsync(request.Id, -32001, $"Source code for '{fileName}' not found");
                         return;
                    }

                    contents.Add(new JsonObject 
                    {
                        ["uri"] = uri,
                        ["mimeType"] = "text/x-cobol",
                        ["text"] = sourceCode
                    });
                }
                else
                {
                    await WriteErrorAsync(request.Id, -32602, $"Unknown resource '{uri}'");
                    return;
                }
                break;
        }

        var result = new JsonObject
        {
            ["contents"] = contents
        };

        await WriteResultAsync(request.Id, result);
    }

    private async Task HandleToolsListAsync(JsonRpcRequest request)
    {
        var tools = new JsonArray
        {
            new JsonObject
            {
                ["name"] = "get_estate_readiness",
                ["description"] = "Get Estate Mission Control conversion readiness (Verified, Converted with assumptions, Blocked, Skipped: low confidence), optionally filtered by estate, readiness label, or COBOL program.",
                ["inputSchema"] = new JsonObject
                {
                    ["type"] = "object",
                    ["properties"] = new JsonObject
                    {
                        ["program"] = new JsonObject
                        {
                            ["type"] = "string",
                            ["description"] = "Optional program stem or relative path (for example ORDBATCH or quickstart/cbl/ORDBATCH.cbl)."
                        },
                        ["estate"] = new JsonObject
                        {
                            ["type"] = "string",
                            ["description"] = "Optional estate folder name under source/ (for example bank-of-z or carddemo)."
                        },
                        ["label"] = new JsonObject
                        {
                            ["type"] = "string",
                            ["description"] = "Optional assisted readiness label filter: Verified, Converted with assumptions, Blocked, or Skipped: low confidence."
                        },
                        ["refresh"] = new JsonObject
                        {
                            ["type"] = "boolean",
                            ["description"] = "When true, bypass the disk snapshot and re-verify SHA-256 hashes from disk."
                        }
                    }
                }
            },
            new JsonObject
            {
                ["name"] = "get_estate_graph",
                ["description"] = "Get the Estate Dependency Graph (programs, copybooks, transactions, Db2 tables, VSAM files, JCL jobs, BMS maps, clusters, migration waves, and top hubs), optionally filtered to a specific node or node kind.",
                ["inputSchema"] = new JsonObject
                {
                    ["type"] = "object",
                    ["properties"] = new JsonObject
                    {
                        ["node"] = new JsonObject
                        {
                            ["type"] = "string",
                            ["description"] = "Optional node name, stem, or id (for example BNK1TFN, XFRFUN, or program:BNK1TFN) to inspect incoming and outgoing graph edges."
                        },
                        ["kind"] = new JsonObject
                        {
                            ["type"] = "string",
                            ["description"] = "Optional node kind filter (program, copybook, job, transaction, dataset, table, map, api, file, missing)."
                        },
                        ["refresh"] = new JsonObject
                        {
                            ["type"] = "boolean",
                            ["description"] = "When true, rebuild the estate dependency graph from source and output/rekt."
                        }
                    }
                }
            },
            new JsonObject
            {
                ["name"] = "get_ast_cfg_graph",
                ["description"] = "Query the Neo4j AST, Control-Flow (CFG: FOLLOWED_BY and JUMPS_TO), DataStructure, and JCL graph populated by rekt-full, optionally inspecting a specific COBOL program or JCL job.",
                ["inputSchema"] = new JsonObject
                {
                    ["type"] = "object",
                    ["properties"] = new JsonObject
                    {
                        ["program"] = new JsonObject
                        {
                            ["type"] = "string",
                            ["description"] = "Optional COBOL program stem or relative path (for example BNK1TFN or bank-of-z/cobol/BNK1TFN.cbl) or JCL job name."
                        },
                        ["runId"] = new JsonObject
                        {
                            ["type"] = "string",
                            ["description"] = "Optional Neo4j scan runId (defaults to the latest ingested scan)."
                        }
                    }
                }
            }
        };

        await WriteResultAsync(request.Id, new JsonObject { ["tools"] = tools });
    }

    private async Task HandleToolsCallAsync(JsonRpcRequest request)
    {
        if (!request.Params.HasValue)
        {
            await WriteErrorAsync(request.Id, -32602, "Missing params");
            return;
        }

        var name = request.Params.Value.GetProperty("name").GetString();

        switch (name)
        {
            case "get_estate_readiness":
                {
                    string? program = null, estate = null, label = null;
                    var refresh = false;
                    if (request.Params.Value.TryGetProperty("arguments", out var args) && args.ValueKind == JsonValueKind.Object)
                    {
                        if (args.TryGetProperty("program", out var p) && p.ValueKind == JsonValueKind.String) program = p.GetString();
                        if (args.TryGetProperty("estate", out var e) && e.ValueKind == JsonValueKind.String) estate = e.GetString();
                        if (args.TryGetProperty("label", out var l) && l.ValueKind == JsonValueKind.String) label = l.GetString();
                        if (args.TryGetProperty("refresh", out var r) && r.ValueKind is JsonValueKind.True or JsonValueKind.False) refresh = r.GetBoolean();
                    }
                    var payload = await BuildEstateReadinessPayloadAsync(program, estate, label, refresh);
                    await WriteResultAsync(request.Id, new JsonObject
                    {
                        ["content"] = new JsonArray
                        {
                            new JsonObject
                            {
                                ["type"] = "text",
                                ["text"] = JsonSerializer.Serialize(payload, _jsonOptions)
                            }
                        }
                    });
                }
                break;
            case "get_estate_graph":
                {
                    string? node = null, cluster = null, kind = null;
                    var refresh = false;
                    if (request.Params.Value.TryGetProperty("arguments", out var args) && args.ValueKind == JsonValueKind.Object)
                    {
                        if (args.TryGetProperty("node", out var n) && n.ValueKind == JsonValueKind.String) node = n.GetString();
                        if (args.TryGetProperty("cluster", out var c) && c.ValueKind == JsonValueKind.String) cluster = c.GetString();
                        if (args.TryGetProperty("kind", out var k) && k.ValueKind == JsonValueKind.String) kind = k.GetString();
                        if (args.TryGetProperty("refresh", out var r) && r.ValueKind is JsonValueKind.True or JsonValueKind.False) refresh = r.GetBoolean();
                    }
                    var payload = EstateGraphChatFormatter.BuildPayload(LoadEstateGraph(refresh), nodeFilter: node, clusterFilter: cluster, kindFilter: kind);
                    await WriteResultAsync(request.Id, new JsonObject
                    {
                        ["content"] = new JsonArray
                        {
                            new JsonObject
                            {
                                ["type"] = "text",
                                ["text"] = JsonSerializer.Serialize(payload, _jsonOptions)
                            }
                        }
                    });
                }
                break;
            case "get_ast_cfg_graph":
                {
                    string? program = null;
                    long? scanRunId = null;
                    if (request.Params.Value.TryGetProperty("arguments", out var args) && args.ValueKind == JsonValueKind.Object)
                    {
                        if (args.TryGetProperty("program", out var p) && p.ValueKind == JsonValueKind.String) program = p.GetString();
                        if (args.TryGetProperty("runId", out var r))
                        {
                            if (r.ValueKind == JsonValueKind.Number && r.TryGetInt64(out var parsedNum))
                                scanRunId = parsedNum;
                            else if (r.ValueKind == JsonValueKind.String && long.TryParse(r.GetString(), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out var parsedStr))
                                scanRunId = parsedStr;
                        }
                    }
                    var payload = await Neo4jGraphChatReader.BuildPayloadAsync(GetOrCreateRektDriver(), ResolveRektNeo4jUri(), program, scanRunId, CancellationToken.None);
                    await WriteResultAsync(request.Id, new JsonObject
                    {
                        ["content"] = new JsonArray
                        {
                            new JsonObject
                            {
                                ["type"] = "text",
                                ["text"] = JsonSerializer.Serialize(payload, _jsonOptions)
                            }
                        }
                    });
                }
                break;
            default:
                await WriteErrorAsync(request.Id, -32601, $"Tool '{name}' not found");
                break;
        }
    }

    private async Task HandleMessagesCreateAsync(JsonRpcRequest request)
    {
        if (!request.Params.HasValue)
        {
            await WriteErrorAsync(request.Id, -32602, "Missing params");
            return;
        }

        var prompt = ExtractUserPrompt(request.Params.Value);
        string responseText;

        if (IsReportContext(request.Params.Value))
        {
            // The portal sent the report sections with the question. Run context would only pull
            // the answer toward the run, and a report can be asked about before any run exists.
            if (_chatClient is null || string.IsNullOrEmpty(_modelId))
            {
                await WriteErrorAsync(request.Id, -32003, "No chat model is configured, so the report cannot be queried. Set the chat model in Config/ai-config.local.env.");
                return;
            }
            try
            {
                responseText = await GetReportAnswerAsync(prompt, ReadMaxOutputTokens(request.Params.Value));
            }
            catch (Exception ex)
            {
                _logger.LogError(ex, "Report chat failed");
                await WriteErrorAsync(request.Id, -32004, $"The model could not answer from the report: {ex.Message}");
                return;
            }
        }
        else
        {
            var summary = _runId > 0 ? await EnsureRunSummaryAsync() : await _repository.GetLatestRunAsync();
            var readiness = HasEstateReadiness() ? await LoadEstateReadinessAsync() : null;
            if (summary is null && readiness is null)
            {
                await WriteErrorAsync(request.Id, -32002, "No migration runs have been recorded yet");
                return;
            }

            if (summary is null)
            {
                responseText = await BuildReadinessOnlyChatResponseAsync(prompt, readiness!, ReadMaxOutputTokens(request.Params.Value));
            }
            else
            {
                var dependencyMap = await EnsureDependencyMapAsync();
                var analyses = await EnsureAnalysesAsync();
                responseText = await BuildChatResponseAsync(prompt, summary, dependencyMap, analyses, readiness, ReadMaxOutputTokens(request.Params.Value));
            }
        }

        var result = new JsonObject
        {
            ["content"] = new JsonArray
            {
                new JsonObject
                {
                    ["type"] = "text",
                    ["text"] = responseText
                }
            }
        };

        await WriteResultAsync(request.Id, result);
    }

    private async Task<JsonRpcRequest?> ReadRequestAsync(CancellationToken cancellationToken)
    {
        var headers = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        string? line;

        while ((line = await _reader.ReadLineAsync()) != null)
        {
            cancellationToken.ThrowIfCancellationRequested();

            if (line.Length == 0)
            {
                break;
            }

            var separatorIndex = line.IndexOf(':');
            if (separatorIndex <= 0)
            {
                continue;
            }

            var name = line[..separatorIndex].Trim();
            var value = line[(separatorIndex + 1)..].Trim();
            headers[name] = value;
        }

        if (line is null)
        {
            _inputClosed = true;
            return null;
        }

        if (!headers.TryGetValue("Content-Length", out var lengthValue) || !int.TryParse(lengthValue, out var contentLength))
        {
            return null;
        }

        var buffer = new char[contentLength];
        var totalRead = 0;
        while (totalRead < contentLength)
        {
            var read = await _reader.ReadAsync(buffer, totalRead, contentLength - totalRead);
            if (read == 0)
            {
                _inputClosed = true;
                return null;
            }
            totalRead += read;
        }

        var payload = new string(buffer, 0, contentLength);
        var document = JsonDocument.Parse(payload);
        var root = document.RootElement;

        JsonElement? id = root.TryGetProperty("id", out var idElement) ? idElement : null;
        string? method = root.TryGetProperty("method", out var methodElement) ? methodElement.GetString() : null;
        JsonElement? parameters = root.TryGetProperty("params", out var paramsElement) ? paramsElement : null;

        return new JsonRpcRequest(document, id, method, parameters);
    }

    private async Task WriteResultAsync(JsonElement? id, JsonObject result)
    {
        var response = new JsonObject
        {
            ["jsonrpc"] = "2.0",
            ["result"] = result
        };

        if (id.HasValue)
        {
            response["id"] = ConvertId(id.Value);
        }

        await WriteMessageAsync(response);
    }

    private async Task WriteResultAsync(JsonElement? id, JsonArray result)
    {
        var response = new JsonObject
        {
            ["jsonrpc"] = "2.0",
            ["result"] = result
        };

        if (id.HasValue)
        {
            response["id"] = ConvertId(id.Value);
        }

        await WriteMessageAsync(response);
    }

    private async Task WriteErrorAsync(JsonElement? id, int code, string message)
    {
        if (!id.HasValue)
        {
            return;
        }

        var error = new JsonObject
        {
            ["code"] = code,
            ["message"] = message
        };

        var response = new JsonObject
        {
            ["jsonrpc"] = "2.0",
            ["id"] = ConvertId(id.Value),
            ["error"] = error
        };

        await WriteMessageAsync(response);
    }

    private async Task WriteMessageAsync(JsonObject payload)
    {
        var json = payload.ToJsonString(_jsonOptions);
        var bytes = Encoding.UTF8.GetBytes(json);
        await _writer.WriteAsync($"Content-Length: {bytes.Length}\r\n\r\n");
        await _writer.WriteAsync(json);
        await _writer.FlushAsync();
    }

    private static JsonNode ConvertId(JsonElement id)
    {
        return id.ValueKind switch
        {
            JsonValueKind.String => JsonValue.Create(id.GetString())!,
            JsonValueKind.Number when id.TryGetInt64(out var longValue) => JsonValue.Create(longValue)!,
            JsonValueKind.Number => JsonValue.Create(id.GetDouble())!,
            _ => JsonNode.Parse(id.GetRawText()) ?? JsonValue.Create<string?>(null)!
        };
    }

    private static string? ExtractUri(JsonElement parameters)
    {
        if (parameters.TryGetProperty("uri", out var singleUri) && singleUri.ValueKind == JsonValueKind.String)
        {
            return singleUri.GetString();
        }

        if (parameters.TryGetProperty("uris", out var uriArray) && uriArray.ValueKind == JsonValueKind.Array)
        {
            foreach (var element in uriArray.EnumerateArray())
            {
                if (element.ValueKind == JsonValueKind.String)
                {
                    return element.GetString();
                }
            }
        }

        return null;
    }

    private static string ExtractUserPrompt(JsonElement parameters)
    {
        if (!parameters.TryGetProperty("messages", out var messagesElement) || messagesElement.ValueKind != JsonValueKind.Array)
        {
            return string.Empty;
        }

        foreach (var message in messagesElement.EnumerateArray().Reverse())
        {
            if (!message.TryGetProperty("role", out var roleElement) || !string.Equals(roleElement.GetString(), "user", StringComparison.OrdinalIgnoreCase))
            {
                continue;
            }

            if (!message.TryGetProperty("content", out var contentElement) || contentElement.ValueKind != JsonValueKind.Array)
            {
                continue;
            }

            foreach (var contentItem in contentElement.EnumerateArray())
            {
                if (contentItem.TryGetProperty("type", out var typeElement) && string.Equals(typeElement.GetString(), "text", StringComparison.OrdinalIgnoreCase) &&
                    contentItem.TryGetProperty("text", out var textElement))
                {
                    return textElement.GetString() ?? string.Empty;
                }
            }
        }

        return string.Empty;
    }

    private async Task<JsonObject> BuildSummaryPayloadAsync()
    {
        var summary = await EnsureRunSummaryAsync() ?? throw new InvalidOperationException("No migration run summary available");

        var node = new JsonObject
        {
            ["runId"] = summary.RunId,
            ["status"] = summary.Status,
            ["startedAt"] = summary.StartedAt,
            ["completedAt"] = summary.CompletedAt,
            ["cobolSourcePath"] = summary.CobolSourcePath,
            ["javaOutputPath"] = summary.JavaOutputPath,
            ["notes"] = summary.Notes
        };

        if (summary.Metrics is not null)
        {
            node["metrics"] = JsonNode.Parse(JsonSerializer.Serialize(summary.Metrics, _jsonOptions));
        }

        if (!string.IsNullOrWhiteSpace(summary.AnalysisInsights))
        {
            node["analysisInsights"] = summary.AnalysisInsights;
        }

        if (!string.IsNullOrWhiteSpace(summary.MermaidDiagram))
        {
            node["mermaidDiagram"] = summary.MermaidDiagram;
        }

        return node;
    }

    private async Task<JsonObject> BuildDependencyPayloadAsync()
    {
        var dependencyMap = await EnsureDependencyMapAsync() ?? new DependencyMap();
        return JsonNode.Parse(JsonSerializer.Serialize(dependencyMap, _jsonOptions))!.AsObject();
    }

    private async Task<JsonObject> BuildAnalysesIndexPayloadAsync()
    {
        var analyses = await EnsureAnalysesAsync();
        var items = new JsonArray();

        foreach (var analysis in analyses)
        {
            items.Add(new JsonObject
            {
                ["fileName"] = analysis.FileName,
                ["programDescription"] = analysis.ProgramDescription,
                ["copybooks"] = JsonNode.Parse(JsonSerializer.Serialize(analysis.CopybooksReferenced, _jsonOptions)),
                ["paragraphCount"] = analysis.Paragraphs.Count,
                ["variableCount"] = analysis.Variables.Count
            });
        }

        return new JsonObject
        {
            ["analyses"] = items
        };
    }

    private async Task<JsonObject?> BuildAnalysisPayloadAsync(string program)
    {
        var analyses = await EnsureAnalysesAsync();
        var match = analyses.FirstOrDefault(a => string.Equals(a.FileName, program, StringComparison.OrdinalIgnoreCase));
        if (match is null)
        {
            return null;
        }

        return JsonNode.Parse(JsonSerializer.Serialize(match, _jsonOptions))!.AsObject();
    }

    private async Task<JsonObject> BuildContentAsync(string uri, JsonObject payload)
    {
        await Task.Yield();
        return new JsonObject
        {
            ["uri"] = uri,
            ["mimeType"] = "application/json",
            ["text"] = JsonSerializer.Serialize(payload, _jsonOptions)
        };
    }

    private JsonObject BuildResource(string uri, string mimeType, string description)
    {
        return new JsonObject
        {
            ["uri"] = uri,
            ["name"] = uri,
            ["description"] = description,
            ["mimeType"] = mimeType
        };
    }

    // The model's answer is returned on its own. Run statistics, insights and dependency lists used
    // to be wrapped around every answer, so any question read as a summary of the latest run; they
    // now appear only when there is no model answer to give.
    private async Task<string> BuildChatResponseAsync(string prompt, MigrationRunSummary summary, DependencyMap? dependencyMap, IReadOnlyList<CobolAnalysis> analyses, EstateReadiness? readiness, int maxOutputTokens)
    {
        var builder = new StringBuilder();

        if (!string.IsNullOrWhiteSpace(prompt) && _chatClient != null && !string.IsNullOrEmpty(_modelId))
        {
            try
            {
                return await GetAIResponseAsync(prompt, summary, dependencyMap, analyses, readiness, maxOutputTokens);
            }
            catch (Exception ex)
            {
                _logger.LogError(ex, "Failed to get AI response for question: {Prompt}", prompt);
                builder.AppendLine($"The chat model could not answer ({ex.Message}). This is what the migration database holds:");
            }
        }
        else
        {
            builder.AppendLine("No chat model is configured. This is what the migration database holds:");
        }

        builder.AppendLine();
        builder.AppendLine($"Run {summary.RunId} ({summary.Status})");
        if (summary.Metrics is not null)
        {
            builder.AppendLine($"• Programs: {summary.Metrics.TotalPrograms}, Copybooks: {summary.Metrics.TotalCopybooks}, Dependencies: {summary.Metrics.TotalDependencies}");
            if (!string.IsNullOrWhiteSpace(summary.Metrics.MostUsedCopybook))
            {
                builder.AppendLine($"• Most used copybook: {summary.Metrics.MostUsedCopybook} ({summary.Metrics.MostUsedCopybookCount} references)");
            }
        }

        if (readiness is not null)
        {
            builder.AppendLine();
            builder.Append(EstateReadinessChatFormatter.FormatContext(readiness, prompt));
        }

        if (!string.IsNullOrWhiteSpace(prompt))
        {
            AppendFallbackResponse(builder, prompt, analyses, dependencyMap);
        }

        if (dependencyMap is not null && dependencyMap.Dependencies.Count > 0)
        {
            builder.AppendLine();
            builder.AppendLine("Top dependencies:");
            foreach (var dep in dependencyMap.Dependencies.Take(5))
            {
                builder.AppendLine($"- {dep.SourceFile} -> {dep.TargetFile} ({dep.DependencyType})");
            }
        }

        builder.AppendLine();
        builder.AppendLine("Explore richer data via resources:");
        builder.AppendLine($"• Run summary: insights://runs/{_runId}/summary");
        builder.AppendLine($"• Dependency graph: insights://runs/{_runId}/dependencies");
        builder.AppendLine($"• Analyses index: insights://runs/{_runId}/analyses");
        builder.AppendLine($"• Specific analysis: insights://runs/{_runId}/analyses/<program>");

        return builder.ToString();
    }

    internal static int ReadMaxOutputTokens(JsonElement parameters) =>
        parameters.TryGetProperty("maxOutputTokens", out var value)
        && value.ValueKind == JsonValueKind.Number
        && value.TryGetInt32(out var tokens) && tokens > 0
            ? tokens
            : DefaultChatMaxOutputTokens;

    internal static bool IsReportContext(JsonElement parameters) =>
        parameters.TryGetProperty("context", out var context)
        && context.ValueKind == JsonValueKind.String
        && string.Equals(context.GetString(), "report", StringComparison.OrdinalIgnoreCase);

    private async Task<string> GetReportAnswerAsync(string prompt, int maxOutputTokens)
    {
        var messages = new List<Microsoft.Extensions.AI.ChatMessage>
        {
            new(ChatRole.System, "You answer questions about a reverse-engineering report, using only the report text in the user message. Answer only the question asked; do not summarise the report unless asked."),
            new(ChatRole.User, prompt)
        };

        var response = await _usageLog.RecordAsync(AiUsageLog.Chat, null, "ReportChat", _modelId ?? "unknown", _chatClient!,
            messages, new ChatOptions { MaxOutputTokens = maxOutputTokens }, endpoint: PortalChatEndpoint);
        var text = ExtractResponseText(response);
        return string.IsNullOrWhiteSpace(text) ? $"Unable to generate response. FinishReason: {response.FinishReason}" : text;
    }

    private void AppendFallbackResponse(StringBuilder builder, string prompt, IReadOnlyList<CobolAnalysis> analyses, DependencyMap? dependencyMap)
    {
        var matches = analyses
            .Where(a => prompt.Contains(a.FileName, StringComparison.OrdinalIgnoreCase) ||
                        prompt.Contains(Path.GetFileNameWithoutExtension(a.FileName), StringComparison.OrdinalIgnoreCase))
            .Take(5)
            .ToList();

        if (matches.Count > 0)
        {
            builder.AppendLine();
            builder.AppendLine("Relevant COBOL files:");
            foreach (var match in matches)
            {
                builder.AppendLine($"- {match.FileName}: {match.ProgramDescription}");
                if (match.CopybooksReferenced.Count > 0)
                {
                    builder.AppendLine($"  Copybooks: {string.Join(", ", match.CopybooksReferenced)}");
                }
            }
        }
    }


    private string ExtractResponseText(ChatResponse response)
    {
        if (response == null)
            return string.Empty;

        var sb = new StringBuilder();
        
        Console.Error.WriteLine($"[Debug] ChatResponse: Messages={response.Messages.Count}, FinishReason={response.FinishReason}");

        foreach (var message in response.Messages)
        {
            Console.Error.WriteLine($"[Debug] Message: Role={message.Role}, TextLen={message.Text?.Length ?? 0}, Contents={message.Contents?.Count ?? 0}");
            
            if (message.Role == ChatRole.Assistant)
            {
                if (!string.IsNullOrEmpty(message.Text))
                {
                    sb.Append(message.Text);
                }
                else if (message.Contents != null)
                {
                    foreach (var content in message.Contents)
                    {
                        Console.Error.WriteLine($"[Debug] Content Type: {content.GetType().Name}");
                        if (content is TextContent textContent)
                        {
                            sb.Append(textContent.Text);
                        }
                    }
                }
            }
        }
        
        var result = sb.ToString();
        Console.Error.WriteLine($"[Debug] Extracted text length: {result.Length}");
        return result;
    }

    private async Task<string> GetAIResponseAsync(string prompt, MigrationRunSummary summary, DependencyMap? dependencyMap, IReadOnlyList<CobolAnalysis> analyses, EstateReadiness? readiness, int maxOutputTokens)
    {
        // Build context for the AI
        var contextBuilder = new StringBuilder();
        contextBuilder.AppendLine($"Migration Run {summary.RunId} Context:");
        contextBuilder.AppendLine($"Status: {summary.Status}");

        if (summary.Metrics != null)
        {
            contextBuilder.AppendLine($"Programs: {summary.Metrics.TotalPrograms}, Copybooks: {summary.Metrics.TotalCopybooks}, Dependencies: {summary.Metrics.TotalDependencies}");
        }

        if (readiness is not null && !prompt.Contains(EstateReadinessChatFormatter.Marker, StringComparison.Ordinal))
        {
            contextBuilder.AppendLine();
            contextBuilder.Append(EstateReadinessChatFormatter.FormatContext(readiness, prompt));
        }

        if (HasEstateGraph() && !prompt.Contains(EstateGraphChatFormatter.Marker, StringComparison.Ordinal))
        {
            var estateGraphText = EstateGraphChatFormatter.FormatContext(LoadEstateGraph(), prompt);
            if (!string.IsNullOrWhiteSpace(estateGraphText))
            {
                contextBuilder.AppendLine();
                contextBuilder.Append(estateGraphText);
            }
        }

        if (!prompt.Contains(Neo4jGraphChatReader.Marker, StringComparison.Ordinal) && GetOrCreateRektDriver() is { } rektDriver)
        {
            var neo4jText = await Neo4jGraphChatReader.QueryContextAsync(rektDriver, ResolveRektNeo4jUri(), prompt, CancellationToken.None);
            if (!string.IsNullOrWhiteSpace(neo4jText))
            {
                contextBuilder.AppendLine();
                contextBuilder.Append(neo4jText);
            }
        }

        if (!string.IsNullOrEmpty(summary.AnalysisInsights))
        {
            contextBuilder.AppendLine("Dependency Insights:");
            contextBuilder.AppendLine(summary.AnalysisInsights.Length > 2000 ? summary.AnalysisInsights[..2000] + "..." : summary.AnalysisInsights);
        }

        if (dependencyMap != null && dependencyMap.Dependencies.Count > 0)
        {
            contextBuilder.AppendLine($"\nTop Dependencies ({dependencyMap.Dependencies.Count} total):");
            foreach (var dep in dependencyMap.Dependencies.Take(10))
            {
                contextBuilder.AppendLine($"- {dep.SourceFile} -> {dep.TargetFile} ({dep.DependencyType})");
            }
        }

        if (analyses.Count > 0)
        {
            contextBuilder.AppendLine($"\nCOBOL Files ({analyses.Count} total):");
            foreach (var analysis in analyses.Take(5))
            {
                contextBuilder.AppendLine($"- {analysis.FileName}: {analysis.ProgramDescription}");
            }
        }

        // Use IChatClient for the response
        var messages = new List<Microsoft.Extensions.AI.ChatMessage>
        {
            new(ChatRole.System, "You are an expert COBOL migration assistant. Answer only the question asked, using the context below as reference. Do not summarise the run, its statistics or the estate unless the question asks for a summary. Be concise and specific."),
            new(ChatRole.User, $"Context:\n{contextBuilder}\n\nUser Question: {prompt}")
        };

        var chatOptions = new ChatOptions
        {
            MaxOutputTokens = maxOutputTokens
        };

        var response = await _usageLog.RecordAsync(AiUsageLog.Chat, null, "PortalChat", _modelId ?? "unknown", _chatClient!,
            messages, chatOptions, endpoint: PortalChatEndpoint);
        var messageContent = ExtractResponseText(response);
        
        if (string.IsNullOrWhiteSpace(messageContent))
        {
            return $"Unable to generate response. FinishReason: {response.FinishReason}";
        }
        
        return messageContent;
    }

    private string ResolveSourceRoot()
    {
        var env = Environment.GetEnvironmentVariable("COBOL_SOURCE_FOLDER");
        if (string.IsNullOrWhiteSpace(env)) return Path.Combine(_repoRoot, "source");
        return Path.IsPathRooted(env) ? Path.GetFullPath(env) : Path.GetFullPath(Path.Combine(_repoRoot, env));
    }

    private string ResolveFactsRoot()
    {
        var env = Environment.GetEnvironmentVariable("REKT_FACTS_FOLDER");
        if (string.IsNullOrWhiteSpace(env)) return Path.Combine(_repoRoot, "output", "rekt");
        return Path.IsPathRooted(env) ? Path.GetFullPath(env) : Path.GetFullPath(Path.Combine(_repoRoot, env));
    }

    private bool HasEstateReadiness() => EstateReadinessSnapshot.HasEvidence(ResolveFactsRoot());

    private bool HasEstateGraph() =>
        Directory.Exists(ResolveSourceRoot()) || Directory.Exists(ResolveFactsRoot());

    private EstateGraph LoadEstateGraph(bool forceRefresh = false)
    {
        var now = DateTimeOffset.UtcNow;
        if (!forceRefresh && _estateGraphCache is not null && now - _estateGraphCachedAt < TimeSpan.FromSeconds(30))
            return _estateGraphCache;

        _estateGraphCache = EstateGraphBuilder.Build(ResolveSourceRoot(), ResolveFactsRoot());
        _estateGraphCachedAt = now;
        return _estateGraphCache;
    }

    private string ResolveRektNeo4jUri() => LocalNeo4jSettings.Resolve(_repoRoot).Uri;

    private IDriver? GetOrCreateRektDriver()
    {
        if (_rektDriver is not null) return _rektDriver;
        if (!_allowAutoNeo4j) return null;

        var settings = LocalNeo4jSettings.Resolve(_repoRoot);
        var auth = string.IsNullOrEmpty(settings.Password)
            ? AuthTokens.None
            : AuthTokens.Basic(settings.User, settings.Password);
        _rektDriver = GraphDatabase.Driver(
            settings.Uri,
            auth,
            o => o
                .WithMaxConnectionPoolSize(10)
                .WithConnectionTimeout(TimeSpan.FromSeconds(5))
                .WithConnectionAcquisitionTimeout(TimeSpan.FromSeconds(5)));
        return _rektDriver;
    }

    private Task<EstateReadiness> LoadEstateReadinessAsync(bool forceRefresh = false) =>
        EstateReadinessSnapshot.LoadOrAssessAsync(_repoRoot, ResolveSourceRoot(), ResolveFactsRoot(), CancellationToken.None, forceRefresh);

    private async Task<string> BuildReadinessOnlyChatResponseAsync(string prompt, EstateReadiness readiness, int maxOutputTokens)
    {
        var extraContext = new StringBuilder();
        if (!prompt.Contains(EstateReadinessChatFormatter.Marker, StringComparison.Ordinal))
            extraContext.Append(EstateReadinessChatFormatter.FormatContext(readiness, prompt));
        if (HasEstateGraph() && !prompt.Contains(EstateGraphChatFormatter.Marker, StringComparison.Ordinal))
        {
            var graphText = EstateGraphChatFormatter.FormatContext(LoadEstateGraph(), prompt);
            if (!string.IsNullOrWhiteSpace(graphText))
            {
                if (extraContext.Length > 0 && extraContext[^1] != '\n') extraContext.AppendLine();
                extraContext.Append(graphText);
            }
        }
        if (!prompt.Contains(Neo4jGraphChatReader.Marker, StringComparison.Ordinal) && GetOrCreateRektDriver() is { } rektDriver)
        {
            var neo4jText = await Neo4jGraphChatReader.QueryContextAsync(rektDriver, ResolveRektNeo4jUri(), prompt, CancellationToken.None);
            if (!string.IsNullOrWhiteSpace(neo4jText))
            {
                if (extraContext.Length > 0 && extraContext[^1] != '\n') extraContext.AppendLine();
                extraContext.Append(neo4jText);
            }
        }
        var readinessContext = extraContext.ToString();

        if (!string.IsNullOrWhiteSpace(prompt) && _chatClient != null && !string.IsNullOrEmpty(_modelId))
        {
            try
            {
                var userContent = string.IsNullOrEmpty(readinessContext)
                    ? prompt
                    : $"Context (no conversion run has been executed yet; answer from Estate Mission Control readiness and graph data):\n{readinessContext}\n\nUser Question: {prompt}";
                var messages = new List<Microsoft.Extensions.AI.ChatMessage>
                {
                    new(ChatRole.System, "You are an expert COBOL migration assistant. Answer only the question asked, using the Estate Mission Control readiness and graph context provided. No conversion run has been executed yet unless stated in the context. Be concise and specific."),
                    new(ChatRole.User, userContent)
                };
                var response = await _usageLog.RecordAsync(AiUsageLog.Chat, null, "PortalChat", _modelId ?? "unknown", _chatClient,
                    messages, new ChatOptions { MaxOutputTokens = maxOutputTokens }, endpoint: PortalChatEndpoint);
                var messageContent = ExtractResponseText(response);
                if (!string.IsNullOrWhiteSpace(messageContent)) return messageContent;
                return $"Unable to generate response. FinishReason: {response.FinishReason}";
            }
            catch (Exception ex)
            {
                _logger.LogError(ex, "Failed to get AI readiness response for question: {Prompt}", prompt);
                return $"The chat model could not answer ({ex.Message}). Current estate readiness and graph summary:\n\n{readinessContext}";
            }
        }

        return $"No chat model is configured. Current estate readiness and graph summary (no conversion runs recorded yet):\n\n{readinessContext}";
    }

    private async Task<JsonObject> BuildEstateReadinessPayloadAsync(
        string? programFilter, string? estateFilter, string? labelFilter, bool forceRefresh)
    {
        var readiness = await LoadEstateReadinessAsync(forceRefresh);
        var assistedByProgram = (readiness.Assisted?.Programs ?? [])
            .ToDictionary(p => p.Program, StringComparer.OrdinalIgnoreCase);

        static string EstateOf(string identity)
        {
            var slash = identity.IndexOf('/');
            return slash > 0 ? identity[..slash] : "(root)";
        }

        bool MatchesProgram(string identity)
        {
            if (string.IsNullOrWhiteSpace(programFilter)) return true;
            var filter = programFilter.Trim().Replace('\\', '/');
            if (string.Equals(identity, filter, StringComparison.OrdinalIgnoreCase)) return true;
            if (identity.EndsWith("/" + filter, StringComparison.OrdinalIgnoreCase)) return true;
            var fileName = Path.GetFileName(identity);
            var stem = Path.GetFileNameWithoutExtension(identity);
            return string.Equals(fileName, filter, StringComparison.OrdinalIgnoreCase)
                || string.Equals(stem, filter, StringComparison.OrdinalIgnoreCase)
                || string.Equals(stem, Path.GetFileNameWithoutExtension(filter), StringComparison.OrdinalIgnoreCase);
        }

        var filtered = readiness.Programs
            .Where(p => MatchesProgram(p.Program))
            .Where(p => string.IsNullOrWhiteSpace(estateFilter) || string.Equals(EstateOf(p.Program), estateFilter.Trim(), StringComparison.OrdinalIgnoreCase))
            .Where(p =>
            {
                if (string.IsNullOrWhiteSpace(labelFilter)) return true;
                assistedByProgram.TryGetValue(p.Program, out var assisted);
                if (assisted is null) return false;
                var needle = labelFilter.Trim();
                return assisted.Label.Contains(needle, StringComparison.OrdinalIgnoreCase)
                    || AssistedLabels.Title(assisted.Label).Contains(needle, StringComparison.OrdinalIgnoreCase);
            })
            .ToList();

        var counts = new JsonObject
        {
            ["total"] = filtered.Count,
            ["verified"] = filtered.Count(p => assistedByProgram.TryGetValue(p.Program, out var a) && a.Label == AssistedLabels.Verified),
            ["withAssumptions"] = filtered.Count(p => assistedByProgram.TryGetValue(p.Program, out var a) && a.Label == AssistedLabels.Assumptions),
            ["blocked"] = filtered.Count(p => assistedByProgram.TryGetValue(p.Program, out var a) && a.Label == AssistedLabels.Blocked),
            ["skippedLowConfidence"] = filtered.Count(p => assistedByProgram.TryGetValue(p.Program, out var a) && a.Label == AssistedLabels.Skipped),
            ["strictEligible"] = filtered.Count(p => p.Status == "eligible"),
        };

        var programsArray = new JsonArray();
        foreach (var plan in filtered)
        {
            assistedByProgram.TryGetValue(plan.Program, out var assisted);
            var labelCode = assisted?.Label ?? (plan.Status == "eligible" ? AssistedLabels.Verified : AssistedLabels.Blocked);
            programsArray.Add(new JsonObject
            {
                ["program"] = plan.Program,
                ["estate"] = EstateOf(plan.Program),
                ["strictStatus"] = plan.Status,
                ["label"] = labelCode,
                ["labelTitle"] = AssistedLabels.Title(labelCode),
                ["assisted"] = assisted is null ? null : JsonNode.Parse(JsonSerializer.Serialize(assisted, _jsonOptions)),
                ["blockers"] = JsonNode.Parse(JsonSerializer.Serialize(plan.Blockers, _jsonOptions)),
            });
        }

        return new JsonObject
        {
            ["checkedAt"] = readiness.CheckedAt,
            ["counts"] = counts,
            ["programs"] = programsArray,
        };
    }

    private async Task<MigrationRunSummary?> EnsureRunSummaryAsync()
    {
        if (_runSummaryCache is not null)
        {
            return _runSummaryCache;
        }

        _runSummaryCache = await _repository.GetRunAsync(_runId) ?? await _repository.GetLatestRunAsync();
        return _runSummaryCache;
    }

    private async Task<DependencyMap?> EnsureDependencyMapAsync()
    {
        if (_dependencyMapCache is not null)
        {
            return _dependencyMapCache;
        }

        _dependencyMapCache = await _repository.GetDependencyMapAsync(_runId);
        return _dependencyMapCache;
    }

    private async Task<IReadOnlyList<CobolAnalysis>> EnsureAnalysesAsync()
    {
        if (_analysisCache is not null)
        {
            return _analysisCache;
        }

        _analysisCache = await _repository.GetAnalysesAsync(_runId);
        return _analysisCache;
    }

    private async Task<JsonObject?> BuildGraphPayloadAsync(int? requestedRunId = null)
    {
        Console.WriteLine($"🚀 BuildGraphPayloadAsync called with requestedRunId={requestedRunId}");

        var runId = requestedRunId ?? _runId;
        Console.WriteLine($"🔍 Using runId={runId}, default _runId={_runId}");
        _logger.LogInformation("🔍 BuildGraphPayloadAsync: requestedRunId={RequestedRunId}, using runId={RunId}, default _runId={DefaultRunId}",
            requestedRunId, runId, _runId);

        if (_repository is not HybridMigrationRepository hybridRepo)
        {
            return new JsonObject
            {
                ["error"] = "Graph database not available - Neo4j integration required",
                ["nodes"] = new JsonArray(),
                ["edges"] = new JsonArray()
            };
        }

        var graphData = await hybridRepo.GetDependencyGraphDataAsync(runId);
        if (graphData is null || (graphData.Nodes.Count == 0 && graphData.Edges.Count == 0))
        {
            _logger.LogWarning("No graph data found for run {RunId}", runId);
            return new JsonObject
            {
                ["error"] = $"No graph data available for run {runId}",
                ["nodes"] = new JsonArray(),
                ["edges"] = new JsonArray()
            };
        }

        _logger.LogInformation("Returning graph data for run {RunId}: {NodeCount} nodes, {EdgeCount} edges",
            runId, graphData.Nodes.Count, graphData.Edges.Count);

        var nodesArray = new JsonArray();
        foreach (var node in graphData.Nodes)
        {
            nodesArray.Add(new JsonObject
            {
                ["id"] = node.Id,
                ["label"] = node.Label,
                ["isCopybook"] = node.IsCopybook,
                ["lineCount"] = node.LineCount
            });
        }

        var edgesArray = new JsonArray();
        foreach (var edge in graphData.Edges)
        {
            var edgeObj = new JsonObject
            {
                ["source"] = edge.Source,
                ["target"] = edge.Target,
                ["type"] = edge.Type
            };

            if (edge.LineNumber.HasValue)
            {
                edgeObj["lineNumber"] = edge.LineNumber.Value;
            }

            if (!string.IsNullOrEmpty(edge.Context))
            {
                edgeObj["context"] = edge.Context;
            }

            edgesArray.Add(edgeObj);
        }

        return new JsonObject
        {
            ["nodes"] = nodesArray,
            ["edges"] = edgesArray
        };
    }

    private async Task<JsonObject?> BuildCircularDependenciesPayloadAsync()
    {
        if (_repository is not HybridMigrationRepository hybridRepo)
        {
            return new JsonObject
            {
                ["error"] = "Graph database not available",
                ["cycles"] = new JsonArray()
            };
        }

        var cycles = await hybridRepo.GetCircularDependenciesAsync(_runId);
        var cyclesArray = new JsonArray();

        foreach (var cycle in cycles)
        {
            var pathArray = new JsonArray();
            foreach (var file in cycle.Files)
            {
                pathArray.Add(file);
            }

            cyclesArray.Add(new JsonObject
            {
                ["length"] = cycle.Length,
                ["path"] = pathArray
            });
        }

        return new JsonObject
        {
            ["count"] = cycles.Count,
            ["cycles"] = cyclesArray
        };
    }

    private async Task<JsonObject?> BuildCriticalFilesPayloadAsync()
    {
        if (_repository is not HybridMigrationRepository hybridRepo)
        {
            return new JsonObject
            {
                ["error"] = "Graph database not available",
                ["files"] = new JsonArray()
            };
        }

        var criticalFiles = await hybridRepo.GetCriticalFilesAsync(_runId);
        var filesArray = new JsonArray();

        foreach (var file in criticalFiles)
        {
            filesArray.Add(new JsonObject
            {
                ["fileName"] = file.FileName,
                ["incomingDependencies"] = file.IncomingDependencies,
                ["outgoingDependencies"] = file.OutgoingDependencies,
                ["totalConnections"] = file.TotalConnections
            });
        }

        return new JsonObject
        {
            ["count"] = criticalFiles.Count,
            ["files"] = filesArray
        };
    }

    private async Task<JsonObject?> BuildImpactAnalysisPayloadAsync(string fileName)
    {
        if (_repository is not HybridMigrationRepository hybridRepo)
        {
            return new JsonObject
            {
                ["error"] = "Graph database not available",
                ["fileName"] = fileName
            };
        }

        var impact = await hybridRepo.GetImpactAnalysisAsync(_runId, fileName);
        if (impact is null)
        {
            return null;
        }

        var downstreamArray = new JsonArray();
        foreach (var (file, distance) in impact.AffectedFiles)
        {
            downstreamArray.Add(new JsonObject
            {
                ["fileName"] = file,
                ["distance"] = distance
            });
        }

        var upstreamArray = new JsonArray();
        foreach (var (file, distance) in impact.Dependencies)
        {
            upstreamArray.Add(new JsonObject
            {
                ["fileName"] = file,
                ["distance"] = distance
            });
        }

        return new JsonObject
        {
            ["fileName"] = impact.TargetFile,
            ["downstreamFiles"] = downstreamArray,
            ["upstreamDependencies"] = upstreamArray,
            ["totalImpactedFiles"] = impact.TotalAffected,
            ["totalDependencies"] = impact.TotalDependencies
        };
    }

    private int? ExtractRunIdFromUri(string uri)
    {
        var match = System.Text.RegularExpressions.Regex.Match(uri, @"runs/(\d+)/");
        if (match.Success && int.TryParse(match.Groups[1].Value, out var runId))
        {
            _logger.LogDebug("Extracted runId {RunId} from URI: {Uri}", runId, uri);
            return runId;
        }

        _logger.LogWarning("Could not extract runId from URI: {Uri}, using default {DefaultRunId}", uri, _runId);
        return null;
    }

    private async Task<string?> GetCobolSourceAsync(string fileName)
    {
        try
        {
            var summary = await EnsureRunSummaryAsync();
            var sourcePath = summary?.CobolSourcePath;
            
            // Default to "source" if not set in summary
            if (string.IsNullOrEmpty(sourcePath)) sourcePath = "source";
            
            Console.Error.WriteLine($"[McpServer] DEBUG: Request to read file '{fileName}' (configured source path: '{sourcePath}')");

            // Define search candidates
            var candidates = new List<string>();
            
            // Case 1: Absolute path from summary
            if (Path.IsPathRooted(sourcePath))
            {
                candidates.Add(sourcePath);
            }
            else
            {
                // Case 2: Relative path from current directory
                candidates.Add(Path.Combine(Directory.GetCurrentDirectory(), sourcePath));
            }
            
            // Case 3: Fallback "source" in current directory (if different)
            var fallback = Path.Combine(Directory.GetCurrentDirectory(), "source");
            if (!candidates.Contains(fallback)) candidates.Add(fallback);

            foreach (var dir in candidates)
            {
                if (!Directory.Exists(dir)) continue;

                try 
                {
                    // 1. Try case-insensitive fuzzy search for fileName*
                    // This handles Ordda10i -> ORDDA10I.cpy or Ordda10i.cbl
                    var matches = Directory.GetFiles(dir, $"{fileName}*", new EnumerationOptions 
                    { 
                        MatchCasing = MatchCasing.CaseInsensitive,
                        RecurseSubdirectories = false 
                    });

                    foreach (var matchPath in matches)
                    {
                        var name = Path.GetFileName(matchPath);
                        // Check exact match (case-insensitive)
                        if (name.Equals(fileName, StringComparison.OrdinalIgnoreCase)) 
                        {
                            return await ReadFileSafeAsync(matchPath);
                        }
                        
                        // Check common extensions
                        var extensions = new[] { ".cbl", ".cpy", ".dcl", ".cob", ".pl1", ".jcl" };
                        foreach (var ext in extensions)
                        {
                             if (name.Equals(fileName + ext, StringComparison.OrdinalIgnoreCase))
                             {
                                 return await ReadFileSafeAsync(matchPath);
                             }
                        }
                    }
                }
                catch (Exception ex)
                {
                    Console.Error.WriteLine($"[McpServer] Scan error in {dir}: {ex.Message}");
                }
            }
            
            Console.Error.WriteLine($"[McpServer] File {fileName} not found in any candidate directory.");
        }
        catch (Exception ex)
        {
            _logger.LogError(ex, "Error reading source file {FileName}", fileName);
            Console.Error.WriteLine($"[McpServer] FATAL ERROR reading source file {fileName}: {ex}");
        }
        return null;
    }

    private async Task<string> ReadFileSafeAsync(string path)
    {
        Console.Error.WriteLine($"[McpServer] Reading file: {path}");
        var info = new FileInfo(path);
        if (info.Length > 5_000_000) 
            return "File too large to view via MCP (Start of file only):\n" + await ReadHeadAsync(path);
        return await File.ReadAllTextAsync(path);
    }

    private async Task<string> ReadHeadAsync(string path)
    {
        var buffer = new char[5000];
        using var reader = new StreamReader(path);
        var read = await reader.ReadAsync(buffer, 0, buffer.Length);
        return new string(buffer, 0, read) + "\n... (truncated)";
    }

    // ============================================================
    // SMART CHUNKING PAYLOAD BUILDERS
    // ============================================================

    private async Task<JsonObject?> BuildChunkStatusPayloadAsync()
    {
        if (_repository is not HybridMigrationRepository hybridRepo)
        {
            return new JsonObject
            {
                ["error"] = "Chunking data not available - requires HybridMigrationRepository",
                ["files"] = new JsonArray()
            };
        }

        try
        {
            var analyses = await hybridRepo.GetAnalysesAsync(_runId);
            var totalFiles = analyses.Count;

            var statusList = await hybridRepo.GetChunkProcessingStatusAsync(_runId);
            var filesArray = new JsonArray();

            foreach (var status in statusList)
            {
                filesArray.Add(new JsonObject
                {
                    ["sourceFile"] = status.SourceFile,
                    ["totalChunks"] = status.TotalChunks,
                    ["completedChunks"] = status.CompletedChunks,
                    ["failedChunks"] = status.FailedChunks,
                    ["pendingChunks"] = status.PendingChunks,
                    ["progressPercentage"] = Math.Round(status.ProgressPercentage, 2),
                    ["totalProcessingTimeMs"] = status.TotalProcessingTimeMs,
                    ["totalTokensUsed"] = status.TotalTokensUsed
                });
            }

            // Calculate Smart Migration stats
            var chunkedFilesCount = statusList.Count;
            // Files that are analyzed but not in chunk list are considered "Small Files" (processed directly)
            var smallFilesCount = Math.Max(0, totalFiles - chunkedFilesCount);
            
            // Heuristic: If we have ANY chunk records, Smart Migration was likely enabled/active.
            // If totalFiles > 0 and chunkedFiles == 0, it might mean all files were small OR chunking step hasn't run.
            // But we'll represent what we see in the DB.
            var smartMigrationActive = chunkedFilesCount > 0;

            return new JsonObject
            {
                ["runId"] = _runId,
                ["smartMigrationActive"] = smartMigrationActive,
                ["totalFiles"] = totalFiles,
                ["chunkedFiles"] = chunkedFilesCount,
                ["smallFiles"] = smallFilesCount,
                ["files"] = filesArray
            };
        }
        catch (Exception ex)
        {
            _logger.LogError(ex, "Error building chunk status payload");
            return new JsonObject
            {
                ["error"] = $"Failed to retrieve chunk status: {ex.Message}",
                ["files"] = new JsonArray()
            };
        }
    }

    private async Task<JsonObject?> BuildChunkDetailsPayloadAsync(string fileName)
    {
        if (_repository is not HybridMigrationRepository hybridRepo)
        {
            return null;
        }

        try
        {
            var chunks = await hybridRepo.GetChunksForFileAsync(_runId, fileName);
            if (chunks.Count == 0)
            {
                return null;
            }

            var chunksArray = new JsonArray();
            foreach (var chunk in chunks)
            {
                var chunkObj = new JsonObject
                {
                    ["chunkIndex"] = chunk.ChunkIndex,
                    ["startLine"] = chunk.StartLine,
                    ["endLine"] = chunk.EndLine,
                    ["status"] = chunk.Status,
                    ["tokensUsed"] = chunk.TokensUsed,
                    ["processingTimeMs"] = chunk.ProcessingTimeMs
                };

                if (chunk.SemanticUnits.Count > 0)
                {
                    var unitsArray = new JsonArray();
                    foreach (var unit in chunk.SemanticUnits)
                    {
                        unitsArray.Add(unit);
                    }
                    chunkObj["semanticUnits"] = unitsArray;
                }

                if (chunk.CompletedAt.HasValue)
                {
                    chunkObj["completedAt"] = chunk.CompletedAt.Value.ToString("O");
                }

                chunksArray.Add(chunkObj);
            }

            var completedChunks = chunks.Count(c => c.Status == "Completed");
            var totalLines = chunks.Max(c => c.EndLine) - chunks.Min(c => c.StartLine) + 1;

            return new JsonObject
            {
                ["runId"] = _runId,
                ["sourceFile"] = fileName,
                ["totalChunks"] = chunks.Count,
                ["completedChunks"] = completedChunks,
                ["progressPercentage"] = chunks.Count > 0 ? Math.Round((double)completedChunks / chunks.Count * 100, 2) : 0,
                ["totalLines"] = totalLines,
                ["totalTokensUsed"] = chunks.Sum(c => c.TokensUsed),
                ["totalProcessingTimeMs"] = chunks.Sum(c => c.ProcessingTimeMs),
                ["chunks"] = chunksArray
            };
        }
        catch (Exception ex)
        {
            _logger.LogError(ex, "Error building chunk details payload for {FileName}", fileName);
            return null;
        }
    }

    private async Task<JsonObject?> BuildAllSignaturesPayloadAsync()
    {
        if (_repository is not HybridMigrationRepository hybridRepo)
        {
            return new JsonObject
            {
                ["error"] = "Signature data not available - requires HybridMigrationRepository",
                ["signatures"] = new JsonArray()
            };
        }

        try
        {
            var signatures = await hybridRepo.GetAllSignaturesAsync(_runId);
            var signaturesArray = new JsonArray();

            var byFile = signatures.GroupBy(s => s.SourceFile);
            var fileCount = byFile.Count();

            foreach (var sig in signatures)
            {
                signaturesArray.Add(new JsonObject
                {
                    ["sourceFile"] = sig.SourceFile,
                    ["legacyName"] = sig.LegacyName,
                    ["targetMethodName"] = sig.TargetMethodName,
                    ["targetSignature"] = sig.TargetSignature,
                    ["returnType"] = sig.ReturnType,
                    ["definedInChunk"] = sig.DefinedInChunk
                });
            }

            return new JsonObject
            {
                ["runId"] = _runId,
                ["totalSignatures"] = signatures.Count,
                ["filesWithSignatures"] = fileCount,
                ["signatures"] = signaturesArray
            };
        }
        catch (Exception ex)
        {
            _logger.LogError(ex, "Error building all signatures payload");
            return new JsonObject
            {
                ["error"] = $"Failed to retrieve signatures: {ex.Message}",
                ["signatures"] = new JsonArray()
            };
        }
    }

    private async Task<JsonObject?> BuildFileSignaturesPayloadAsync(string fileName)
    {
        if (_repository is not HybridMigrationRepository hybridRepo)
        {
            return null;
        }

        try
        {
            var signatures = await hybridRepo.GetSignaturesForFileAsync(_runId, fileName);
            if (signatures.Count == 0)
            {
                return null;
            }

            var signaturesArray = new JsonArray();
            foreach (var sig in signatures)
            {
                signaturesArray.Add(new JsonObject
                {
                    ["legacyName"] = sig.LegacyName,
                    ["targetMethodName"] = sig.TargetMethodName,
                    ["targetSignature"] = sig.TargetSignature,
                    ["returnType"] = sig.ReturnType,
                    ["definedInChunk"] = sig.DefinedInChunk
                });
            }

            return new JsonObject
            {
                ["runId"] = _runId,
                ["sourceFile"] = fileName,
                ["totalSignatures"] = signatures.Count,
                ["signatures"] = signaturesArray
            };
        }
        catch (Exception ex)
        {
            _logger.LogError(ex, "Error building file signatures payload for {FileName}", fileName);
            return null;
        }
    }

    private sealed class JsonRpcRequest : IDisposable
    {
        public JsonRpcRequest(JsonDocument document, JsonElement? id, string? method, JsonElement? parameters)
        {
            Document = document;
            Id = id;
            Method = method;
            Params = parameters;
        }

        public JsonDocument Document { get; }
        public JsonElement? Id { get; }
        public string? Method { get; }
        public JsonElement? Params { get; }

        public void Dispose() => Document.Dispose();
    }
}
