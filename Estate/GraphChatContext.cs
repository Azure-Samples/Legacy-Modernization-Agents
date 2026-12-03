using System.Globalization;
using System.Runtime.CompilerServices;
using System.Text;
using System.Text.Json.Nodes;
using System.Text.RegularExpressions;
using Neo4j.Driver;

namespace CobolToQuarkusMigration.Estate;

public sealed record LocalNeo4jConfig(string Uri, string User, string? Password);

// Resolves Neo4j connection settings from process environment first, falling back to
// Config/ai-config.local.env so direct portal/MCP launches behave identically to doctor.sh.
public static class LocalNeo4jSettings
{
    public const string DefaultUser = "neo4j";

    public static LocalNeo4jConfig Resolve(string? repoRoot)
    {
        var fileValues = ReadLocalEnvFile(repoRoot);

        string? Lookup(params string[] keys)
        {
            foreach (var key in keys)
            {
                var env = Environment.GetEnvironmentVariable(key);
                if (!string.IsNullOrEmpty(env)) return env;
            }
            foreach (var key in keys)
            {
                if (fileValues.TryGetValue(key, out var fromFile) && !string.IsNullOrEmpty(fromFile))
                    return fromFile;
            }
            return null;
        }

        var boltPort = Lookup("NEO4J_BOLT_PORT") ?? "7687";
        var uri = Lookup("ApplicationSettings__Neo4j__Uri", "NEO4J_URI") ?? $"bolt://localhost:{boltPort}";
        var user = Lookup("ApplicationSettings__Neo4j__Username", "NEO4J_USER") ?? DefaultUser;
        var password = Lookup("ApplicationSettings__Neo4j__Password", "NEO4J_PASSWORD");
        return new LocalNeo4jConfig(uri, user, password);
    }

    private static Dictionary<string, string> ReadLocalEnvFile(string? repoRoot)
    {
        var result = new Dictionary<string, string>(StringComparer.Ordinal);
        if (string.IsNullOrWhiteSpace(repoRoot)) return result;

        var envPath = Path.Combine(repoRoot, "Config", "ai-config.local.env");
        if (!File.Exists(envPath)) return result;

        try
        {
            foreach (var rawLine in File.ReadLines(envPath))
            {
                var line = rawLine.Trim();
                if (line.Length == 0 || line.StartsWith('#')) continue;
                if (line.StartsWith("export ", StringComparison.Ordinal))
                    line = line["export ".Length..].TrimStart();

                var eq = line.IndexOf('=');
                if (eq <= 0) continue;

                var key = line[..eq].Trim();
                var value = line[(eq + 1)..].Trim();
                if (value.Length >= 2 &&
                    ((value.StartsWith('"') && value.EndsWith('"')) ||
                     (value.StartsWith('\'') && value.EndsWith('\''))))
                {
                    value = value[1..^1];
                }
                result[key] = value;
            }
        }
        catch (IOException)
        {
        }
        catch (UnauthorizedAccessException)
        {
        }

        return result;
    }
}

// Formats the deterministic Estate Dependency Graph (programs, copybooks, CICS transactions,
// Db2 tables, VSAM datasets, BMS maps, JCL jobs, clusters and edges) for Chat and MCP tools.
public static partial class EstateGraphChatFormatter
{
    public const string Marker = "[Estate Dependency Graph]";

    [GeneratedRegex(@"[A-Za-z0-9_./-]{3,}", RegexOptions.CultureInvariant)]
    private static partial Regex PromptTokenPattern();

    public static string FormatContext(EstateGraph graph, string prompt)
    {
        if (graph.Nodes.Count == 0 && graph.Edges.Count == 0)
            return string.Empty;

        var sb = new StringBuilder();
        sb.AppendLine(Marker);

        var countParts = graph.Counts
            .OrderBy(kv => kv.Key, StringComparer.Ordinal)
            .Select(kv => string.Create(CultureInfo.InvariantCulture, $"{kv.Key}={kv.Value}"));
        sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
            $"Nodes: {graph.Nodes.Count} ({string.Join(", ", countParts)}) | Edges: {graph.Edges.Count} | Clusters: {graph.Clusters.Count} | Waves: {graph.Waves.Count}"));

        var edgeByKind = graph.Edges
            .GroupBy(e => e.Kind, StringComparer.Ordinal)
            .OrderByDescending(g => g.Count())
            .ThenBy(g => g.Key, StringComparer.Ordinal)
            .Select(g => string.Create(CultureInfo.InvariantCulture, $"{g.Key}={g.Count()}"));
        sb.AppendLine($"Edge kinds: {string.Join(", ", edgeByKind)}");

        if (graph.Hubs.Count > 0)
        {
            var topHubs = graph.Hubs
                .Take(8)
                .Select(h => string.Create(CultureInfo.InvariantCulture, $"{h.NodeId} (fanIn={h.FanIn}, fanOut={h.FanOut})"));
            sb.AppendLine($"Top hubs: {string.Join("; ", topHubs)}");
        }

        if (graph.Clusters.Count > 0)
        {
            var clusterSummaries = graph.Clusters
                .Take(10)
                .Select(c => string.Create(CultureInfo.InvariantCulture,
                    $"{c.Id} \"{c.Label}\" (wave={c.Wave}, programs={c.Programs.Count}, carveScore={c.CarveScore:0.##})"));
            sb.AppendLine($"Clusters: {string.Join("; ", clusterSummaries)}");
        }

        var matchedNodes = MatchNodes(graph, prompt, maxCount: 5);
        var matchedClusters = MatchClusters(graph, prompt, maxCount: 2);

        foreach (var cluster in matchedClusters)
        {
            sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
                $"Cluster detail {cluster.Id} (\"{cluster.Label}\", wave {cluster.Wave}): programs=[{string.Join(", ", cluster.Programs.Take(20))}], jobs=[{string.Join(", ", cluster.Jobs.Take(10))}], tables=[{string.Join(", ", cluster.Tables.Take(10))}], dependsOn=[{string.Join(", ", cluster.DependsOn)}], dependedOnBy=[{string.Join(", ", cluster.DependedOnBy)}]"));
        }

        if (matchedNodes.Count > 0)
        {
            sb.AppendLine("Matched graph nodes & edges:");
            foreach (var node in matchedNodes)
            {
                var clusterId = graph.Clusters.FirstOrDefault(c => c.Programs.Contains(node.Id, StringComparer.OrdinalIgnoreCase))?.Id;
                sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
                    $"- {node.Id} (kind={node.Kind}, inSource={node.InSource}{(node.File is not null ? $", file={node.File}" : "")}{(clusterId is not null ? $", cluster={clusterId}" : "")}):"));

                var outgoing = graph.Edges.Where(e => string.Equals(e.From, node.Id, StringComparison.OrdinalIgnoreCase)).Take(25).ToList();
                foreach (var edge in outgoing)
                    sb.AppendLine($"    -> {edge.To} [{edge.Kind}]{FormatEvidenceSuffix(edge)}");

                var incoming = graph.Edges.Where(e => string.Equals(e.To, node.Id, StringComparison.OrdinalIgnoreCase)).Take(25).ToList();
                foreach (var edge in incoming)
                    sb.AppendLine($"    <- {edge.From} [{edge.Kind}]{FormatEvidenceSuffix(edge)}");
            }
        }
        else
        {
            var sampleEdges = graph.Edges
                .Where(e => e.Kind is EstateEdgeKind.Calls or EstateEdgeKind.Links or EstateEdgeKind.Starts or EstateEdgeKind.Runs or EstateEdgeKind.Reads or EstateEdgeKind.Writes)
                .Take(12)
                .ToList();
            if (sampleEdges.Count > 0)
            {
                sb.AppendLine("Representative estate graph edges (live EstateGraphService — ask about any program, copybook, transaction, table, dataset, map, or JCL job to query its full incoming/outgoing edges):");
                foreach (var edge in sampleEdges)
                    sb.AppendLine($"- {edge.From} -[{edge.Kind}]-> {edge.To}{FormatEvidenceSuffix(edge)}");
            }
        }

        return sb.ToString();
    }

    public static JsonObject BuildPayload(EstateGraph graph, string? nodeFilter = null, string? clusterFilter = null, string? kindFilter = null)
    {
        var countsObj = new JsonObject();
        foreach (var kv in graph.Counts)
            countsObj[kv.Key] = kv.Value;

        var edgeCountsObj = new JsonObject();
        foreach (var g in graph.Edges.GroupBy(e => e.Kind, StringComparer.Ordinal).OrderByDescending(x => x.Count()))
            edgeCountsObj[g.Key] = g.Count();

        if (!string.IsNullOrWhiteSpace(nodeFilter))
        {
            var matches = graph.Nodes
                .Where(n => NodeMatchesFilter(n, nodeFilter))
                .Where(n => string.IsNullOrWhiteSpace(kindFilter) || string.Equals(n.Kind, kindFilter.Trim(), StringComparison.OrdinalIgnoreCase))
                .Take(20)
                .ToList();

            var nodesArray = new JsonArray();
            foreach (var node in matches)
            {
                var clusterId = graph.Clusters.FirstOrDefault(c => c.Programs.Contains(node.Id, StringComparer.OrdinalIgnoreCase))?.Id;
                var outgoing = new JsonArray(graph.Edges
                    .Where(e => string.Equals(e.From, node.Id, StringComparison.OrdinalIgnoreCase))
                    .Take(100)
                    .Select(EdgeToJson)
                    .ToArray());
                var incoming = new JsonArray(graph.Edges
                    .Where(e => string.Equals(e.To, node.Id, StringComparison.OrdinalIgnoreCase))
                    .Take(100)
                    .Select(EdgeToJson)
                    .ToArray());

                nodesArray.Add(new JsonObject
                {
                    ["id"] = node.Id,
                    ["kind"] = node.Kind,
                    ["name"] = node.Name,
                    ["file"] = node.File,
                    ["inSource"] = node.InSource,
                    ["cluster"] = clusterId,
                    ["outgoing"] = outgoing,
                    ["incoming"] = incoming,
                });
            }

            return new JsonObject
            {
                ["generatedAtUtc"] = graph.GeneratedAtUtc,
                ["totalNodes"] = graph.Nodes.Count,
                ["totalEdges"] = graph.Edges.Count,
                ["counts"] = countsObj,
                ["edgeCounts"] = edgeCountsObj,
                ["nodes"] = nodesArray,
            };
        }

        var clusters = graph.Clusters
            .Where(c => string.IsNullOrWhiteSpace(clusterFilter)
                || string.Equals(c.Id, clusterFilter.Trim(), StringComparison.OrdinalIgnoreCase)
                || c.Label.Contains(clusterFilter.Trim(), StringComparison.OrdinalIgnoreCase))
            .Select(c => (JsonNode)new JsonObject
            {
                ["id"] = c.Id,
                ["label"] = c.Label,
                ["wave"] = c.Wave,
                ["carveScore"] = c.CarveScore,
                ["programCount"] = c.Programs.Count,
                ["programs"] = new JsonArray(c.Programs.Select(p => (JsonNode)JsonValue.Create(p)!).ToArray()),
                ["jobs"] = new JsonArray(c.Jobs.Select(j => (JsonNode)JsonValue.Create(j)!).ToArray()),
                ["tables"] = new JsonArray(c.Tables.Select(t => (JsonNode)JsonValue.Create(t)!).ToArray()),
                ["dependsOn"] = new JsonArray(c.DependsOn.Select(d => (JsonNode)JsonValue.Create(d)!).ToArray()),
                ["dependedOnBy"] = new JsonArray(c.DependedOnBy.Select(d => (JsonNode)JsonValue.Create(d)!).ToArray()),
            })
            .ToArray();

        var hubs = graph.Hubs
            .Take(20)
            .Select(h => (JsonNode)new JsonObject
            {
                ["nodeId"] = h.NodeId,
                ["kind"] = h.Kind,
                ["name"] = h.Name,
                ["fanIn"] = h.FanIn,
                ["fanOut"] = h.FanOut,
            })
            .ToArray();

        return new JsonObject
        {
            ["generatedAtUtc"] = graph.GeneratedAtUtc,
            ["totalNodes"] = graph.Nodes.Count,
            ["totalEdges"] = graph.Edges.Count,
            ["counts"] = countsObj,
            ["edgeKinds"] = edgeCountsObj,
            ["hubs"] = new JsonArray(hubs),
            ["clusters"] = new JsonArray(clusters),
        };
    }

    private static JsonNode EdgeToJson(EstateEdge edge)
    {
        var ev = edge.Evidence.FirstOrDefault();
        return new JsonObject
        {
            ["from"] = edge.From,
            ["to"] = edge.To,
            ["kind"] = edge.Kind,
            ["via"] = edge.Via,
            ["file"] = ev?.File,
            ["line"] = ev?.Line,
        };
    }

    private static string FormatEvidenceSuffix(EstateEdge edge)
    {
        var via = !string.IsNullOrWhiteSpace(edge.Via) ? $" via {edge.Via}" : string.Empty;
        var ev = edge.Evidence.FirstOrDefault();
        var loc = ev is not null ? string.Create(CultureInfo.InvariantCulture, $" ({ev.File}:{ev.Line})") : string.Empty;
        return via + loc;
    }

    private static List<EstateNode> MatchNodes(EstateGraph graph, string prompt, int maxCount)
    {
        if (string.IsNullOrWhiteSpace(prompt)) return [];
        var tokens = ExtractTokens(prompt);
        if (tokens.Count == 0) return [];

        return graph.Nodes
            .Where(n => MatchesTokens(n, tokens, prompt))
            .OrderBy(n => KindPriority(n.Kind))
            .ThenByDescending(n => n.InSource)
            .ThenBy(n => n.Id, StringComparer.OrdinalIgnoreCase)
            .Take(maxCount)
            .ToList();
    }

    private static List<EstateCluster> MatchClusters(EstateGraph graph, string prompt, int maxCount)
    {
        if (string.IsNullOrWhiteSpace(prompt)) return [];
        var tokens = ExtractTokens(prompt);
        return graph.Clusters
            .Where(c => tokens.Contains(c.Id) || prompt.Contains(c.Id, StringComparison.OrdinalIgnoreCase))
            .Take(maxCount)
            .ToList();
    }

    private static int KindPriority(string kind) => kind switch
    {
        EstateNodeKind.Program => 0,
        EstateNodeKind.Job => 1,
        EstateNodeKind.Table => 2,
        EstateNodeKind.Transaction => 3,
        EstateNodeKind.Copybook => 4,
        _ => 5,
    };

    private static HashSet<string> ExtractTokens(string prompt)
    {
        var set = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        foreach (Match match in PromptTokenPattern().Matches(prompt))
        {
            var val = match.Value.Trim('.', '/', '-');
            if (val.Length >= 3)
            {
                set.Add(val);
                var stem = Path.GetFileNameWithoutExtension(val);
                if (stem.Length >= 3) set.Add(stem);
            }
        }
        return set;
    }

    private static bool MatchesTokens(EstateNode node, HashSet<string> tokens, string prompt)
    {
        if (node.Name.Length >= 3 && tokens.Contains(node.Name)) return true;
        if (tokens.Contains(node.Id) || prompt.Contains(node.Id, StringComparison.OrdinalIgnoreCase)) return true;
        if (!string.IsNullOrEmpty(node.File))
        {
            var fileName = Path.GetFileName(node.File);
            var stem = Path.GetFileNameWithoutExtension(node.File);
            if ((fileName.Length >= 3 && tokens.Contains(fileName)) || (stem.Length >= 3 && tokens.Contains(stem)))
                return true;
        }
        return false;
    }

    private static bool NodeMatchesFilter(EstateNode node, string filter)
    {
        var f = filter.Trim().Replace('\\', '/');
        if (string.Equals(node.Id, f, StringComparison.OrdinalIgnoreCase)) return true;
        if (string.Equals(node.Name, f, StringComparison.OrdinalIgnoreCase)) return true;
        if (!string.IsNullOrEmpty(node.File))
        {
            var normalized = node.File.Replace('\\', '/');
            if (string.Equals(normalized, f, StringComparison.OrdinalIgnoreCase)
                || normalized.EndsWith("/" + f, StringComparison.OrdinalIgnoreCase)
                || string.Equals(Path.GetFileName(normalized), f, StringComparison.OrdinalIgnoreCase)
                || string.Equals(Path.GetFileNameWithoutExtension(normalized), Path.GetFileNameWithoutExtension(f), StringComparison.OrdinalIgnoreCase))
            {
                return true;
            }
        }
        return false;
    }
}

// Queries Neo4j for REKT / Starforge AST, CFG (FOLLOWED_BY, JUMPS_TO), DataStructure and JCL
// graph facts using bounded indexed Cypher and a short-lived per-driver overview cache.
public static partial class Neo4jGraphChatReader
{
    public const string Marker = "[Neo4j AST, CFG & JCL Graph]";
    private static readonly TimeSpan OverviewTtl = TimeSpan.FromSeconds(30);
    private static readonly ConditionalWeakTable<IDriver, OverviewCacheSlot> OverviewCache = new();

    [GeneratedRegex(@"[A-Za-z0-9_./-]{3,}", RegexOptions.CultureInvariant)]
    private static partial Regex PromptTokenPattern();

    private sealed class OverviewCacheSlot
    {
        public readonly SemaphoreSlim Gate = new(1, 1);
        public DateTime ExpiresAtUtc;
        public Neo4jGraphOverview? Overview;
    }

    public sealed record SampleAstNode(string Program, string NodeType, string Name, int StartLine, int EndLine);

    public sealed record JclJobEntry(string Program, string Name);

    public sealed record Neo4jGraphOverview(
        long LatestAstRunId,
        long LatestJclRunId,
        long CobolFileCount,
        long AstNodeCount,
        long ContainsEdgeCount,
        long FollowedByEdgeCount,
        long JumpsToEdgeCount,
        long DataStructureCount,
        long JclNodeCount,
        long DependsOnEdgeCount,
        IReadOnlyList<string> AstPrograms,
        IReadOnlyList<JclJobEntry> JclJobs,
        IReadOnlyList<SampleAstNode> SampleAstNodes);

    public static async Task<string> QueryContextAsync(IDriver? driver, string uri, string prompt, CancellationToken ct = default)
    {
        if (driver is null)
            return string.Empty;

        try
        {
            var overview = await GetOverviewAsync(driver, ct);
            if (overview.AstNodeCount == 0 && overview.JclNodeCount == 0 && overview.CobolFileCount == 0)
            {
                return MentionsGraphOrAst(prompt)
                    ? $"{Marker}\nNeo4j is connected ({uri}), but no AST or JCL scan nodes have been ingested yet. Run ./doctor.sh rekt-full or ./doctor.sh rekt-ingest to populate AST/CFG nodes.\n"
                    : string.Empty;
            }

            var sb = new StringBuilder();
            sb.AppendLine(Marker);
            sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
                $"Live Neo4j graph ({uri}, queried on each chat turn) — latest AST scan run: {overview.LatestAstRunId}, latest JCL scan run: {overview.LatestJclRunId}"));
            sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
                $"Totals in Neo4j: ASTNode={overview.AstNodeCount}, CONTAINS(AST tree edges)={overview.ContainsEdgeCount}, FOLLOWED_BY(CFG sequential edges)={overview.FollowedByEdgeCount}, JUMPS_TO(CFG branch/PERFORM/GO TO edges)={overview.JumpsToEdgeCount}, DataStructure={overview.DataStructureCount}, JclNode={overview.JclNodeCount}, CobolFile={overview.CobolFileCount}, DEPENDS_ON={overview.DependsOnEdgeCount}"));
            sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
                $"Latest scan inventory: {overview.AstPrograms.Count} COBOL program(s) with AST/CFG in Neo4j, {overview.JclJobs.Count} JCL job(s) in Neo4j."));

            if (overview.AstPrograms.Count > 0)
            {
                var shownPrograms = overview.AstPrograms.Take(20);
                var more = overview.AstPrograms.Count > 20
                    ? string.Create(CultureInfo.InvariantCulture, $" (+{overview.AstPrograms.Count - 20} more)")
                    : string.Empty;
                sb.AppendLine($"Programs with AST/CFG in Neo4j: {string.Join(", ", shownPrograms)}{more}");
            }

            var matchedPrograms = MatchPrograms(overview.AstPrograms, prompt, maxCount: 3);
            var matchedJobs = MatchJclJobs(overview.JclJobs, prompt, maxCount: 2);

            if (matchedPrograms.Count > 0 && overview.LatestAstRunId > 0)
            {
                foreach (var program in matchedPrograms)
                {
                    var detail = await QueryProgramAstDetailAsync(driver, program, overview.LatestAstRunId, ct);
                    sb.Append(detail);
                }
            }
            else if (overview.SampleAstNodes.Count > 0)
            {
                var samples = overview.SampleAstNodes.Select(s =>
                    string.Create(CultureInfo.InvariantCulture,
                        $"{s.Program}:{s.StartLine}-{s.EndLine} {s.NodeType}{(string.IsNullOrEmpty(s.Name) ? "" : $"({s.Name})")}"));
                sb.AppendLine($"Representative AST nodes from live Neo4j (ask about any COBOL program or JCL job above to query its full AST breakdown, CFG JUMPS_TO edges, DataStructure fields, or JCL steps): {string.Join("; ", samples)}");
            }

            if (matchedJobs.Count > 0 && overview.LatestJclRunId > 0)
            {
                foreach (var job in matchedJobs)
                {
                    var jclDetail = await QueryJclDetailAsync(driver, job.Program, overview.LatestJclRunId, ct);
                    sb.Append(jclDetail);
                }
            }

            return sb.ToString();
        }
        catch (OperationCanceledException) when (ct.IsCancellationRequested)
        {
            throw;
        }
        catch (Exception ex)
        {
            return MentionsGraphOrAst(prompt)
                ? $"{Marker}\nNeo4j graph at {uri} could not be queried ({ex.GetType().Name}: {ex.Message}).\n"
                : string.Empty;
        }
    }

    public static async Task<JsonObject> BuildPayloadAsync(
        IDriver? driver, string uri, string? programFilter, long? scanRunId, CancellationToken ct = default)
    {
        if (driver is null)
        {
            return new JsonObject
            {
                ["connected"] = false,
                ["uri"] = uri,
                ["note"] = "Neo4j driver is not configured for this host."
            };
        }

        try
        {
            var overview = await GetOverviewAsync(driver, ct);
            var runId = scanRunId ?? overview.LatestAstRunId;

            if (!string.IsNullOrWhiteSpace(programFilter))
            {
                var matched = overview.AstPrograms
                    .FirstOrDefault(p => ProgramMatchesFilter(p, programFilter))
                    ?? programFilter.Trim();

                return await QueryProgramAstJsonAsync(driver, uri, matched, runId, ct);
            }

            return new JsonObject
            {
                ["connected"] = true,
                ["uri"] = uri,
                ["latestAstRunId"] = overview.LatestAstRunId,
                ["latestJclRunId"] = overview.LatestJclRunId,
                ["counts"] = new JsonObject
                {
                    ["cobolFiles"] = overview.CobolFileCount,
                    ["astNodes"] = overview.AstNodeCount,
                    ["containsEdges"] = overview.ContainsEdgeCount,
                    ["followedByEdges"] = overview.FollowedByEdgeCount,
                    ["jumpsToEdges"] = overview.JumpsToEdgeCount,
                    ["dataStructures"] = overview.DataStructureCount,
                    ["jclNodes"] = overview.JclNodeCount,
                    ["dependsOnEdges"] = overview.DependsOnEdgeCount,
                    ["programsInLatestScan"] = overview.AstPrograms.Count,
                    ["jclJobsInLatestScan"] = overview.JclJobs.Count,
                },
                ["programs"] = new JsonArray(overview.AstPrograms.Select(p => (JsonNode)JsonValue.Create(p)!).ToArray()),
                ["jclJobs"] = new JsonArray(overview.JclJobs.Select(j => (JsonNode)new JsonObject
                {
                    ["program"] = j.Program,
                    ["jobName"] = j.Name,
                }).ToArray()),
            };
        }
        catch (OperationCanceledException) when (ct.IsCancellationRequested)
        {
            throw;
        }
        catch (Exception ex)
        {
            return new JsonObject
            {
                ["connected"] = false,
                ["uri"] = uri,
                ["note"] = $"Neo4j REKT graph is not reachable: {ex.Message}"
            };
        }
    }

    private static async Task<Neo4jGraphOverview> GetOverviewAsync(IDriver driver, CancellationToken ct)
    {
        var slot = OverviewCache.GetOrCreateValue(driver);
        if (slot.Overview is { } cached && DateTime.UtcNow < slot.ExpiresAtUtc)
            return cached;

        await slot.Gate.WaitAsync(ct);
        try
        {
            if (slot.Overview is { } again && DateTime.UtcNow < slot.ExpiresAtUtc)
                return again;

            Action<TransactionConfigBuilder> txTimeout = b => b.WithTimeout(TimeSpan.FromSeconds(6));
            await using var session = driver.AsyncSession();

            var countsCursor = await session.RunAsync(@"
                OPTIONAL MATCH (f:CobolFile)-[:HAS_AST]->(:ASTNode)
                WITH max(f.runId) AS latestAstRun
                OPTIONAL MATCH (j:JclNode {nodeType: 'JCL_JOB'})
                WITH latestAstRun, max(j.runId) AS latestJclRun
                RETURN coalesce(latestAstRun, 0) AS latestAstRun,
                       coalesce(latestJclRun, 0) AS latestJclRun,
                       COUNT { (:CobolFile) } AS cobolFiles,
                       COUNT { (:ASTNode) } AS astNodes,
                       COUNT { ()-[:CONTAINS]->() } AS containsEdges,
                       COUNT { ()-[:FOLLOWED_BY]->() } AS followedByEdges,
                       COUNT { ()-[:JUMPS_TO]->() } AS jumpsToEdges,
                       COUNT { (:DataStructure) } AS dataStructures,
                       COUNT { (:JclNode) } AS jclNodes,
                       COUNT { (:CobolFile)-[:DEPENDS_ON]->(:CobolFile) } AS dependsOnEdges",
                null, txTimeout);

            long latestAstRun = 0, latestJclRun = 0, cobolFiles = 0, astNodes = 0, containsEdges = 0,
                followedByEdges = 0, jumpsToEdges = 0, dataStructures = 0, jclNodes = 0, dependsOnEdges = 0;

            if (await countsCursor.FetchAsync())
            {
                var r = countsCursor.Current;
                latestAstRun = r["latestAstRun"].As<long>();
                latestJclRun = r["latestJclRun"].As<long>();
                cobolFiles = r["cobolFiles"].As<long>();
                astNodes = r["astNodes"].As<long>();
                containsEdges = r["containsEdges"].As<long>();
                followedByEdges = r["followedByEdges"].As<long>();
                jumpsToEdges = r["jumpsToEdges"].As<long>();
                dataStructures = r["dataStructures"].As<long>();
                jclNodes = r["jclNodes"].As<long>();
                dependsOnEdges = r["dependsOnEdges"].As<long>();
            }

            var programs = new List<string>();
            if (latestAstRun > 0)
            {
                var progCursor = await session.RunAsync(@"
                    MATCH (f:CobolFile {runId: $runId})-[:HAS_AST]->(root:ASTNode)
                    RETURN DISTINCT coalesce(root.program, f.fileName) AS program
                    ORDER BY program",
                    new Dictionary<string, object> { ["runId"] = latestAstRun }, txTimeout);
                await foreach (var r in progCursor.WithCancellation(ct))
                {
                    if (r["program"].As<string?>() is { Length: > 0 } p)
                        programs.Add(p);
                }
            }

            var jclJobs = new List<JclJobEntry>();
            if (latestJclRun > 0)
            {
                var jclCursor = await session.RunAsync(@"
                    MATCH (j:JclNode {nodeType: 'JCL_JOB', runId: $runId})
                    RETURN DISTINCT j.program AS program, coalesce(j.name, '') AS name
                    ORDER BY program",
                    new Dictionary<string, object> { ["runId"] = latestJclRun }, txTimeout);
                await foreach (var r in jclCursor.WithCancellation(ct))
                {
                    if (r["program"].As<string?>() is { Length: > 0 } p)
                        jclJobs.Add(new JclJobEntry(p, r["name"].As<string?>() ?? string.Empty));
                }
            }

            var samples = new List<SampleAstNode>();
            if (latestAstRun > 0 && programs.Count > 0)
            {
                var sampleProgram = programs[0];
                var sampleCursor = await session.RunAsync(@"
                    MATCH (a:ASTNode {program: $program, runId: $runId})
                    WHERE a.nodeType IS NOT NULL AND a.nodeType <> 'COMPILATION_UNIT'
                    RETURN a.nodeType AS nodeType,
                           coalesce(a.name, a.label, '') AS name,
                           coalesce(a.startLine, 0) AS startLine,
                           coalesce(a.endLine, 0) AS endLine
                    ORDER BY startLine
                    LIMIT 8",
                    new Dictionary<string, object> { ["program"] = sampleProgram, ["runId"] = latestAstRun }, txTimeout);
                await foreach (var r in sampleCursor.WithCancellation(ct))
                {
                    samples.Add(new SampleAstNode(
                        sampleProgram,
                        r["nodeType"].As<string?>() ?? string.Empty,
                        r["name"].As<string?>() ?? string.Empty,
                        r["startLine"].As<int?>() ?? 0,
                        r["endLine"].As<int?>() ?? 0));
                }
            }

            var overview = new Neo4jGraphOverview(
                latestAstRun, latestJclRun, cobolFiles, astNodes, containsEdges,
                followedByEdges, jumpsToEdges, dataStructures, jclNodes, dependsOnEdges,
                programs, jclJobs, samples);

            slot.Overview = overview;
            slot.ExpiresAtUtc = DateTime.UtcNow + OverviewTtl;
            return overview;
        }
        finally
        {
            slot.Gate.Release();
        }
    }

    private static async Task<string> QueryProgramAstDetailAsync(IDriver driver, string program, long runId, CancellationToken ct)
    {
        Action<TransactionConfigBuilder> txTimeout = b => b.WithTimeout(TimeSpan.FromSeconds(6));
        await using var session = driver.AsyncSession();
        var args = new Dictionary<string, object> { ["program"] = program, ["runId"] = runId };

        var summaryCursor = await session.RunAsync(@"
            MATCH (a:ASTNode {program: $program, runId: $runId})
            WITH count(a) AS astCount
            RETURN astCount,
                   COUNT { MATCH (:ASTNode {program: $program, runId: $runId})-[:FOLLOWED_BY]->() } AS followedBy,
                   COUNT { MATCH (:ASTNode {program: $program, runId: $runId})-[:JUMPS_TO]->() } AS jumpsTo,
                   COUNT { MATCH (d:DataStructure {program: $program}) WHERE coalesce(d.runId, $runId) = $runId } AS dataCount",
            args, txTimeout);

        long astCount = 0, followedBy = 0, jumpsTo = 0, dataCount = 0;
        if (await summaryCursor.FetchAsync())
        {
            astCount = summaryCursor.Current["astCount"].As<long>();
            followedBy = summaryCursor.Current["followedBy"].As<long>();
            jumpsTo = summaryCursor.Current["jumpsTo"].As<long>();
            dataCount = summaryCursor.Current["dataCount"].As<long>();
        }
        if (astCount == 0) return string.Empty;

        var typeCursor = await session.RunAsync(@"
            MATCH (a:ASTNode {program: $program, runId: $runId})
            WHERE a.nodeType IS NOT NULL
            RETURN a.nodeType AS nodeType, count(*) AS cnt
            ORDER BY cnt DESC, nodeType ASC
            LIMIT 12",
            args, txTimeout);
        var typeCounts = new List<string>();
        await foreach (var r in typeCursor.WithCancellation(ct))
        {
            typeCounts.Add(string.Create(CultureInfo.InvariantCulture,
                $"{r["nodeType"].As<string>()}={r["cnt"].As<long>()}"));
        }

        var paraCursor = await session.RunAsync(@"
            MATCH (a:ASTNode {program: $program, runId: $runId})
            WHERE a.nodeType IN ['SECTION', 'PARAGRAPH'] AND a.name IS NOT NULL AND a.name <> ''
            RETURN a.nodeType AS nodeType, a.name AS name, coalesce(a.startLine, 0) AS startLine, coalesce(a.endLine, 0) AS endLine
            ORDER BY startLine
            LIMIT 25",
            args, txTimeout);
        var paragraphs = new List<string>();
        await foreach (var r in paraCursor.WithCancellation(ct))
        {
            paragraphs.Add(string.Create(CultureInfo.InvariantCulture,
                $"{r["nodeType"].As<string>()} {r["name"].As<string>()} (L{r["startLine"].As<int>()}-{r["endLine"].As<int>()})"));
        }

        var jumpCursor = await session.RunAsync(@"
            MATCH (s:ASTNode {program: $program, runId: $runId})-[:JUMPS_TO]->(t:ASTNode {program: $program, runId: $runId})
            RETURN coalesce(s.paragraph, s.section, s.name, s.nodeType, '') AS fromScope,
                   coalesce(s.nodeType, '') AS stmtType,
                   coalesce(s.startLine, 0) AS fromLine,
                   coalesce(t.name, t.paragraph, t.section, t.nodeType, '') AS toTarget,
                   coalesce(t.startLine, 0) AS toLine
            ORDER BY fromLine
            LIMIT 20",
            args, txTimeout);
        var jumps = new List<string>();
        await foreach (var r in jumpCursor.WithCancellation(ct))
        {
            jumps.Add(string.Create(CultureInfo.InvariantCulture,
                $"{r["fromScope"].As<string>()} [{r["stmtType"].As<string>()}@L{r["fromLine"].As<int>()}] -> {r["toTarget"].As<string>()}@L{r["toLine"].As<int>()}"));
        }

        var sb = new StringBuilder();
        sb.AppendLine(string.Create(CultureInfo.InvariantCulture,
            $"Neo4j AST/CFG detail for {program} (scan {runId}): ASTNode={astCount}, FOLLOWED_BY={followedBy}, JUMPS_TO={jumpsTo}, DataStructure={dataCount}"));
        if (typeCounts.Count > 0)
            sb.AppendLine($"  AST node types: {string.Join(", ", typeCounts)}");
        if (paragraphs.Count > 0)
            sb.AppendLine($"  Sections & paragraphs: {string.Join("; ", paragraphs)}");
        if (jumps.Count > 0)
            sb.AppendLine($"  CFG JUMPS_TO edges: {string.Join("; ", jumps)}");
        return sb.ToString();
    }

    private static async Task<JsonObject> QueryProgramAstJsonAsync(
        IDriver driver, string uri, string program, long runId, CancellationToken ct)
    {
        Action<TransactionConfigBuilder> txTimeout = b => b.WithTimeout(TimeSpan.FromSeconds(6));
        await using var session = driver.AsyncSession();
        var args = new Dictionary<string, object> { ["program"] = program, ["runId"] = runId };

        var summaryCursor = await session.RunAsync(@"
            MATCH (a:ASTNode {program: $program, runId: $runId})
            WITH count(a) AS astCount
            RETURN astCount,
                   COUNT { MATCH (:ASTNode {program: $program, runId: $runId})-[:FOLLOWED_BY]->() } AS followedBy,
                   COUNT { MATCH (:ASTNode {program: $program, runId: $runId})-[:JUMPS_TO]->() } AS jumpsTo,
                   COUNT { MATCH (d:DataStructure {program: $program}) WHERE coalesce(d.runId, $runId) = $runId } AS dataCount",
            args, txTimeout);

        long astCount = 0, followedBy = 0, jumpsTo = 0, dataCount = 0;
        if (await summaryCursor.FetchAsync())
        {
            astCount = summaryCursor.Current["astCount"].As<long>();
            followedBy = summaryCursor.Current["followedBy"].As<long>();
            jumpsTo = summaryCursor.Current["jumpsTo"].As<long>();
            dataCount = summaryCursor.Current["dataCount"].As<long>();
        }

        var nodeTypes = new JsonObject();
        var typeCursor = await session.RunAsync(@"
            MATCH (a:ASTNode {program: $program, runId: $runId})
            WHERE a.nodeType IS NOT NULL
            RETURN a.nodeType AS nodeType, count(*) AS cnt
            ORDER BY cnt DESC, nodeType ASC
            LIMIT 30",
            args, txTimeout);
        await foreach (var r in typeCursor.WithCancellation(ct))
            nodeTypes[r["nodeType"].As<string>()] = r["cnt"].As<long>();

        var units = new JsonArray();
        var paraCursor = await session.RunAsync(@"
            MATCH (a:ASTNode {program: $program, runId: $runId})
            WHERE a.nodeType IN ['SECTION', 'PARAGRAPH'] AND a.name IS NOT NULL AND a.name <> ''
            RETURN a.nodeType AS nodeType, a.name AS name, coalesce(a.startLine, 0) AS startLine, coalesce(a.endLine, 0) AS endLine
            ORDER BY startLine
            LIMIT 100",
            args, txTimeout);
        await foreach (var r in paraCursor.WithCancellation(ct))
        {
            units.Add(new JsonObject
            {
                ["type"] = r["nodeType"].As<string>(),
                ["name"] = r["name"].As<string>(),
                ["startLine"] = r["startLine"].As<int>(),
                ["endLine"] = r["endLine"].As<int>(),
            });
        }

        var jumps = new JsonArray();
        var jumpCursor = await session.RunAsync(@"
            MATCH (s:ASTNode {program: $program, runId: $runId})-[:JUMPS_TO]->(t:ASTNode {program: $program, runId: $runId})
            RETURN coalesce(s.paragraph, s.section, s.name, s.nodeType, '') AS fromScope,
                   coalesce(s.nodeType, '') AS stmtType,
                   coalesce(s.startLine, 0) AS fromLine,
                   coalesce(t.name, t.paragraph, t.section, t.nodeType, '') AS toTarget,
                   coalesce(t.startLine, 0) AS toLine
            ORDER BY fromLine
            LIMIT 100",
            args, txTimeout);
        await foreach (var r in jumpCursor.WithCancellation(ct))
        {
            jumps.Add(new JsonObject
            {
                ["from"] = r["fromScope"].As<string>(),
                ["statementType"] = r["stmtType"].As<string>(),
                ["fromLine"] = r["fromLine"].As<int>(),
                ["to"] = r["toTarget"].As<string>(),
                ["toLine"] = r["toLine"].As<int>(),
            });
        }

        return new JsonObject
        {
            ["connected"] = true,
            ["uri"] = uri,
            ["program"] = program,
            ["scanRunId"] = runId,
            ["astNodeCount"] = astCount,
            ["followedByEdges"] = followedBy,
            ["jumpsToEdges"] = jumpsTo,
            ["dataStructureCount"] = dataCount,
            ["nodeTypes"] = nodeTypes,
            ["sectionsAndParagraphs"] = units,
            ["jumpsTo"] = jumps,
        };
    }

    private static async Task<string> QueryJclDetailAsync(IDriver driver, string jclProgram, long runId, CancellationToken ct)
    {
        Action<TransactionConfigBuilder> txTimeout = b => b.WithTimeout(TimeSpan.FromSeconds(6));
        await using var session = driver.AsyncSession();
        var args = new Dictionary<string, object> { ["program"] = jclProgram, ["runId"] = runId };

        var nodeCursor = await session.RunAsync(@"
            MATCH (n:JclNode {program: $program, runId: $runId})
            RETURN n.nodeType AS nodeType, coalesce(n.name, n.label, '') AS name, coalesce(n.startLine, 0) AS line
            ORDER BY line
            LIMIT 25",
            args, txTimeout);
        var nodes = new List<string>();
        await foreach (var r in nodeCursor.WithCancellation(ct))
        {
            nodes.Add(string.Create(CultureInfo.InvariantCulture,
                $"{r["nodeType"].As<string>()} {r["name"].As<string>()} (L{r["line"].As<int>()})"));
        }
        if (nodes.Count == 0) return string.Empty;

        var edgeCursor = await session.RunAsync(@"
            MATCH (a:JclNode {program: $program, runId: $runId})-[r]->(b:JclNode {program: $program, runId: $runId})
            RETURN coalesce(a.name, a.nodeType, '') AS src, type(r) AS rel, coalesce(b.name, b.nodeType, '') AS dst
            LIMIT 25",
            args, txTimeout);
        var edges = new List<string>();
        await foreach (var r in edgeCursor.WithCancellation(ct))
        {
            edges.Add($"{r["src"].As<string>()} -[{r["rel"].As<string>()}]-> {r["dst"].As<string>()}");
        }

        var sb = new StringBuilder();
        sb.AppendLine(string.Create(CultureInfo.InvariantCulture, $"Neo4j JCL graph detail for {jclProgram} (scan {runId}):"));
        sb.AppendLine($"  JCL nodes: {string.Join("; ", nodes)}");
        if (edges.Count > 0)
            sb.AppendLine($"  JCL edges: {string.Join("; ", edges)}");
        return sb.ToString();
    }

    private static bool MentionsGraphOrAst(string prompt) =>
        prompt.Contains("ast", StringComparison.OrdinalIgnoreCase)
        || prompt.Contains("cfg", StringComparison.OrdinalIgnoreCase)
        || prompt.Contains("graph", StringComparison.OrdinalIgnoreCase)
        || prompt.Contains("neo4j", StringComparison.OrdinalIgnoreCase)
        || prompt.Contains("node", StringComparison.OrdinalIgnoreCase)
        || prompt.Contains("control flow", StringComparison.OrdinalIgnoreCase);

    private static List<string> MatchPrograms(IReadOnlyList<string> programs, string prompt, int maxCount)
    {
        if (string.IsNullOrWhiteSpace(prompt) || programs.Count == 0) return [];
        var tokens = ExtractTokens(prompt);
        return programs
            .Where(p =>
            {
                if (prompt.Contains(p, StringComparison.OrdinalIgnoreCase)) return true;
                var file = Path.GetFileName(p);
                var stem = Path.GetFileNameWithoutExtension(p);
                return (file.Length >= 3 && tokens.Contains(file)) || (stem.Length >= 3 && tokens.Contains(stem));
            })
            .Take(maxCount)
            .ToList();
    }

    private static List<JclJobEntry> MatchJclJobs(IReadOnlyList<JclJobEntry> jobs, string prompt, int maxCount)
    {
        if (string.IsNullOrWhiteSpace(prompt) || jobs.Count == 0) return [];
        var tokens = ExtractTokens(prompt);
        return jobs
            .Where(j =>
            {
                if (prompt.Contains(j.Program, StringComparison.OrdinalIgnoreCase)) return true;
                if (j.Name.Length >= 3 && tokens.Contains(j.Name)) return true;
                var stem = Path.GetFileNameWithoutExtension(j.Program);
                return stem.Length >= 3 && tokens.Contains(stem);
            })
            .Take(maxCount)
            .ToList();
    }

    private static HashSet<string> ExtractTokens(string prompt)
    {
        var set = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        foreach (Match match in PromptTokenPattern().Matches(prompt))
        {
            var val = match.Value.Trim('.', '/', '-');
            if (val.Length >= 3)
            {
                set.Add(val);
                var stem = Path.GetFileNameWithoutExtension(val);
                if (stem.Length >= 3) set.Add(stem);
            }
        }
        return set;
    }

    private static bool ProgramMatchesFilter(string program, string filter)
    {
        var f = filter.Trim().Replace('\\', '/');
        if (string.Equals(program, f, StringComparison.OrdinalIgnoreCase)) return true;
        if (program.EndsWith("/" + f, StringComparison.OrdinalIgnoreCase)) return true;
        return string.Equals(Path.GetFileName(program), f, StringComparison.OrdinalIgnoreCase)
            || string.Equals(Path.GetFileNameWithoutExtension(program), Path.GetFileNameWithoutExtension(f), StringComparison.OrdinalIgnoreCase);
    }
}
