using McpChatWeb.Services;
using Neo4j.Driver;

namespace McpChatWeb.Endpoints;

// The graph only exists after ./doctor.sh rekt-ingest. When unreachable these endpoints
// return an empty projection with a note, so the portal explains itself rather than breaking.
public static class RektGraphEndpoints
{
    public static void MapRektGraphEndpoints(this WebApplication app)
    {
        var group = app.MapGroup("/api/graph/rekt").WithTags("REKT Graph");
        var logger = app.Services.GetRequiredService<ILoggerFactory>().CreateLogger("RektGraph");
        var rektNeo4j = app.Services.GetRequiredService<RektNeo4j>();

        group.MapGet("/runs", async (
            CancellationToken cancellationToken) =>
        {
            if (!rektNeo4j.IsConfigured)
                return Results.Ok(new { runs = Array.Empty<object>(), note = RektNeo4j.NotConfiguredNote });

            try
            {
                await using var session = rektNeo4j.Driver.AsyncSession();
                // A named scan may hold only JCL jobs, so the catalogue is the union of AST runs,
                // scan records and JCL runs; fileCount still counts COBOL files with AST only.
                var cursor = await session.RunAsync(@"
                    CALL {
                        MATCH (f:CobolFile)-[:HAS_AST]->(:ASTNode)
                        WHERE f.runId IS NOT NULL
                        RETURN DISTINCT f.runId AS runId
                        UNION
                        MATCH (s:RektScan)
                        WHERE s.id IS NOT NULL
                        RETURN s.id AS runId
                        UNION
                        MATCH (j:JclNode {nodeType: 'JCL_JOB'})
                        WHERE j.runId IS NOT NULL
                        RETURN DISTINCT j.runId AS runId
                    }
                    OPTIONAL MATCH (f:CobolFile {runId: runId})-[:HAS_AST]->(:ASTNode)
                    WITH runId,
                         count(DISTINCT f.fileName) AS fileCount,
                         max(COALESCE(f.lineCount, 0)) AS maxLines
                    OPTIONAL MATCH (job:JclNode {nodeType: 'JCL_JOB', runId: runId})
                    WITH runId, fileCount, maxLines, count(DISTINCT job.program) AS jclJobCount
                    OPTIONAL MATCH (scan:RektScan {id: runId})
                    RETURN runId, fileCount, maxLines, jclJobCount, scan.name AS name,
                           scan.ingestionStatus AS ingestionStatus, scan.evidenceNote AS evidenceNote,
                           scan.expectedProgramCount AS expectedProgramCount,
                           scan.astProgramCount AS astProgramCount, scan.structuralGaps AS structuralGaps
                    ORDER BY runId DESC");

                var runs = new List<object>();
                await foreach (var r in cursor.WithCancellation(cancellationToken))
                {
                    runs.Add(new
                    {
                        runId = r["runId"].As<long>(),
                        fileCount = r["fileCount"].As<int>(),
                        maxLines = r["maxLines"].As<int?>() ?? 0,
                        jclJobCount = r["jclJobCount"].As<int>(),
                        name = r["name"].As<string?>(),
                        ingestionStatus = r["ingestionStatus"].As<string?>(),
                        evidenceNote = r["evidenceNote"].As<string?>(),
                        expectedProgramCount = r["expectedProgramCount"].As<int?>(),
                        astProgramCount = r["astProgramCount"].As<int?>(),
                        structuralGaps = r["structuralGaps"].As<List<string>?>(),
                    });
                }

                return Results.Ok(new { runs, note = (string?)null });
            }
            catch (Exception ex)
            {
                logger.LogWarning(ex, "REKT graph unavailable while listing scan runs.");
                return Results.Ok(new { runs = Array.Empty<object>(), note = Unavailable });
            }
        })
        .WithName("GetRektScanRuns")
        .WithSummary("Scan runs present in the REKT graph, newest first.");

        // Programs the graph holds AST for, which is the inventory the explorer offers.
        group.MapGet("/files", async (long? scanRunId, CancellationToken cancellationToken) =>
        {
            if (!rektNeo4j.IsConfigured)
                return Results.Ok(Array.Empty<object>());
            try
            {

                var driver = rektNeo4j.Driver;
                await using var session = driver.AsyncSession();

                // Use file/root links instead of scanning every statement in every snapshot.
                // EXISTS stops on the first CFG edge instead of expanding and counting them all.
                Action<TransactionConfigBuilder> timeout = config => config.WithTimeout(TimeSpan.FromSeconds(12));
                var result = scanRunId.HasValue
                    ? await session.RunAsync(@"
                        MATCH (f:CobolFile {runId: $runId})-[:HAS_AST]->(root:ASTNode)
                        WITH DISTINCT f, coalesce(root.program, f.fileName) AS program
                        RETURN program AS name, EXISTS {
                            MATCH (cfg:ASTNode {program: program, runId: $runId})-[:FOLLOWED_BY|JUMPS_TO]->()
                        } AS hasCfg, $runId AS runId,
                            f.dependencyDiagnostics AS diagnostics,
                            f.dependencyEvidenceAvailable AS dependencyEvidenceAvailable
                        ORDER BY program",
                        new Dictionary<string, object> { ["runId"] = scanRunId.Value }, timeout)
                    : await session.RunAsync(@"
                        MATCH (file:CobolFile)-[:HAS_AST]->(:ASTNode)
                        WITH max(file.runId) AS latestRun
                        MATCH (f:CobolFile {runId: latestRun})-[:HAS_AST]->(root:ASTNode)
                        WITH DISTINCT f, coalesce(root.program, f.fileName) AS program, latestRun
                        RETURN program AS name, EXISTS {
                            MATCH (cfg:ASTNode {program: program, runId: latestRun})-[:FOLLOWED_BY|JUMPS_TO]->()
                        } AS hasCfg, latestRun AS runId,
                            f.dependencyDiagnostics AS diagnostics,
                            f.dependencyEvidenceAvailable AS dependencyEvidenceAvailable
                        ORDER BY program", null, timeout);

                var files = new List<object>();
                await result.ForEachAsync(r =>
                {
                    var diagnostics = r["diagnostics"].As<List<string>?>() ?? [];
                    var reportAvailable = r["dependencyEvidenceAvailable"].As<bool?>() == true;
                    files.Add(new
                    {
                        name = r["name"].As<string>(),
                        hasAst = true,
                        hasCfg = r["hasCfg"].As<bool>(),
                        runId = r["runId"].As<long>(),
                        diagnostics,
                        dependencyEvidenceAvailable = reportAvailable,
                        evidence = AstEvidenceSummary.FromRecorded(reportAvailable, diagnostics),
                        kind = "cobol",
                        job = (string?)null,
                    });
                });

                // JCL jobs are a graph of their own (JclNode), so they are listed beside the programs
                // rather than mixed into the AST queries every COBOL view relies on.
                var jobs = await session.RunAsync($@"
                    {JclRunScope}
                    MATCH (j:JclNode {{nodeType: 'JCL_JOB'}}) WHERE j.runId = _r
                    RETURN j.program AS name, j.name AS job, j.runId AS runId
                    ORDER BY j.program",
                    new Dictionary<string, object> { ["runId"] = scanRunId.GetValueOrDefault(0) }, timeout);
                await jobs.ForEachAsync(r => files.Add(new
                {
                    name = r["name"].As<string>(),
                    hasAst = true,
                    hasCfg = false,
                    kind = "jcl",
                    job = r["job"].As<string?>(),
                    runId = r["runId"].As<long>(),
                }));

                return Results.Ok(files);
            }
            // Cancellation is the caller's decision, not a graph failure.
            catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
            {
                throw;
            }
            catch (Exception ex) when (
                ex is Neo4j.Driver.Neo4jException      // driver and server-side errors
                or IOException                        // connection torn down mid-read
                or InvalidOperationException)
            {
                Console.WriteLine($"⚠️ Rekt files endpoint: {ex.Message}");
                return Results.Problem("REKT graph is unavailable. Check the graph connection and retry.", statusCode: 503);
            }
        });

        // Structural nodes only; statement counts are unavailable, not zero.
        group.MapGet("/structure", async (string file, long? scanRunId, CancellationToken cancellationToken) =>
        {
            if (!rektNeo4j.IsConfigured)
                return Results.Ok(new { nodes = Array.Empty<object>(), edges = Array.Empty<object>(), note = RektNeo4j.NotConfiguredNote });
            try
            {

                var driver = rektNeo4j.Driver;
                await using var session = driver.AsyncSession();

                // Server-side ceiling on every Cypher call — without this, a large
                // rekt graph (300K+ nodes) can stall the unbounded CONTAINS* walks
                // for minutes, holding the HTTP request hostage. 12s is enough for
                // healthy programs and ensures the UI's 15s fetch timeout always
                // wins before the connection drops.
                Action<Neo4j.Driver.TransactionConfigBuilder> txTimeout = b => b.WithTimeout(TimeSpan.FromSeconds(12));

                // Resolve file name (exact, flow-ast- prefix, stripped)
                var candidates = new[] { file, $"flow-ast-{file}", file.Replace("flow-ast-", "") };
                string? matchedProgram = null;
                var sections = new List<object>();

                foreach (var candidate in candidates)
                {
                    // Use pinned scanRunId if provided, otherwise auto-select the latest run for this file.
                    var structRunId = scanRunId.GetValueOrDefault(0);
                    var structRunInit = scanRunId.HasValue
                        ? "WITH $runId AS _r"
                        : "MATCH (a0:ASTNode {program: $file}) WITH max(coalesce(a0.runId, 0)) AS _r";
                    // PARAGRAPHS is a container, not a section. Only expose it separately
                    // for paragraphs directly under the procedure division (no SECTION).
                    var result = await session.RunAsync($@"
                        {structRunInit}
                        MATCH (sec:ASTNode {{program: $file}})
                        WHERE coalesce(sec.runId, 0) = _r
                          AND (sec.nodeType = 'SECTION' OR
                            (sec.nodeType = 'PARAGRAPHS' AND EXISTS {{
                              MATCH (root:ASTNode {{program: $file, nodeType: 'PROCEDURE_DIVISION_BODY'}})-[:CONTAINS]->(sec)
                              WHERE coalesce(root.runId, 0) = _r
                            }}))
                        OPTIONAL MATCH (sec)-[:CONTAINS*1..2]->(para:ASTNode)
                        WHERE para.nodeType = 'PARAGRAPH'
                          AND para.program = $file
                          AND coalesce(para.runId, 0) = _r
                        WITH DISTINCT sec, para
                        WHERE para IS NOT NULL OR sec.nodeType = 'SECTION'
                        RETURN sec.id AS sectionId, sec.name AS sectionName, sec.nodeType AS sectionType,
                               sec.startLine AS secStart, sec.endLine AS secEnd,
                               para.id AS paraId, para.name AS paraName, para.nodeType AS paraType,
                               para.startLine AS paraStart, para.endLine AS paraEnd
                        ORDER BY sec.name, para.name",
                        new Dictionary<string, object> { ["file"] = candidate, ["runId"] = structRunId },
                        txTimeout);

                    await result.ForEachAsync(r => sections.Add(new
                    {
                        sectionId = r["sectionId"].As<string?>() ?? "",
                        sectionName = r["sectionName"].As<string?>() ?? "UNNAMED",
                        sectionType = r["sectionType"].As<string?>() ?? "",
                        secStart = r["secStart"].As<int?>() ?? -1,
                        secEnd = r["secEnd"].As<int?>() ?? -1,
                        paraId = r["paraId"].As<string?>() ?? "",
                        paraName = r["paraName"].As<string?>() ?? "",
                        paraType = r["paraType"].As<string?>() ?? "",
                        paraStart = r["paraStart"].As<int?>() ?? -1,
                        paraEnd = r["paraEnd"].As<int?>() ?? -1,
                        stmtCount = (int?)null,
                        sqlCount = (int?)null,
                        performCount = (int?)null,
                        moveCount = (int?)null,
                        branchCount = (int?)null,
                        callCount = (int?)null
                    }));

                    if (sections.Count > 0) { matchedProgram = candidate; break; }
                }

                if (matchedProgram == null)
                    return Results.NotFound(new { error = $"No structure data for {file}" });

                // PERFORM edges between paragraphs (control flow) — latest-run-per-program.
                // CONTAINS depth bounded to keep the query under the 12s ceiling on
                // large rekt graphs (300K+ nodes). Wrapped in its own try/catch so a
                // CFG timeout still returns the sections payload with empty edges
                // rather than failing the whole request.
                var performEdges = new List<object>();
                try
                {
                    var cfgRunInit = scanRunId.HasValue
                        ? "WITH $runId AS _r"
                        : "MATCH (a0:ASTNode {program: $file}) WITH max(coalesce(a0.runId, 0)) AS _r";
                    var cfgResult = await session.RunAsync($@"
                        {cfgRunInit}
                        MATCH (p:ASTNode {{program: $file, nodeType: 'PERFORM'}})
                        WHERE coalesce(p.runId, 0) = _r AND p.name IS NOT NULL AND p.name <> ''
                        MATCH (caller:ASTNode {{program: $file}})-[c:CONTAINS*1..6]->(p)
                        WHERE coalesce(caller.runId, 0) = _r
                          AND caller.nodeType IN ['PARAGRAPH', 'PARAGRAPHS', 'SECTION']
                          AND caller.name IS NOT NULL AND caller.name <> '' AND caller.name <> 'para-group:'
                        WITH p, caller.name AS callerName, size(c) AS dist
                        ORDER BY dist ASC
                        WITH p, head(collect(callerName)) AS caller
                        RETURN DISTINCT caller AS caller, p.name AS target, p.label AS label
                        ORDER BY caller
                        LIMIT 800",
                        new Dictionary<string, object> { ["file"] = matchedProgram!, ["runId"] = scanRunId.GetValueOrDefault(0) },
                        txTimeout);

                    await cfgResult.ForEachAsync(r => performEdges.Add(new
                    {
                        from = r["caller"].As<string?>() ?? "MAIN",
                        to = r["target"].As<string?>() ?? "",
                        label = r["label"].As<string?>() ?? "PERFORM"
                    }));
                }
                catch (Neo4j.Driver.Neo4jException cfgEx) when (cfgEx.Message.Contains("timeout", StringComparison.OrdinalIgnoreCase) || cfgEx.Message.Contains("transaction has been terminated", StringComparison.OrdinalIgnoreCase))
                {
                    Console.WriteLine($"⏱ CFG sub-query timed out for {matchedProgram} — returning sections without performEdges.");
                }

                return Results.Ok(new { program = matchedProgram, sections, performEdges, statementCountsAvailable = false });
            }
            catch (Neo4j.Driver.Neo4jException nex) when (nex.Message.Contains("timeout", StringComparison.OrdinalIgnoreCase) || nex.Message.Contains("transaction has been terminated", StringComparison.OrdinalIgnoreCase))
            {
                // Server-side 12s ceiling hit — let the UI fall back to deps-only.
                Console.WriteLine($"⏱ Structure endpoint timeout for {file}: {nex.Message}");
                return Results.Json(new { error = "structure_query_timeout", file, message = "Cypher exceeded 12s ceiling — graph is large or query plan suboptimal." }, statusCode: 504);
            }
            // Cancellation is the caller's decision, not a graph failure.
            catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
            {
                throw;
            }
            catch (Exception ex) when (
                ex is Neo4j.Driver.Neo4jException      // driver and server-side errors
                or IOException                        // connection torn down mid-read
                or InvalidOperationException)
            {
                Console.WriteLine($"⚠️ Structure endpoint: {ex.Message}");
                return Results.Problem(ex.Message);
            }
        });

        // The raw AST as stored, for reading what the parser actually produced rather than a projection of it.
        group.MapGet("/ast", async (string file, long? scanRunId, CancellationToken cancellationToken) =>
        {
            if (!rektNeo4j.IsConfigured)
                return Results.Ok(new { nodes = Array.Empty<object>(), edges = Array.Empty<object>(), note = RektNeo4j.NotConfiguredNote });
            try
            {

                var driver = rektNeo4j.Driver;
                await using var session = driver.AsyncSession();

                // Try exact match first, then with flow-ast- prefix (rekt naming convention)
                var candidates = new[] { file, $"flow-ast-{file}", file.Replace("flow-ast-", "") };
                var nodes = new List<object>();
                var edges = new List<object>();
                string? matchedProgram = null;
                var astRunId = scanRunId.GetValueOrDefault(0);
                var astRunInit = scanRunId.HasValue
                    ? "WITH $runId AS _r"
                    : "MATCH (a0:ASTNode {program: $file}) WITH max(coalesce(a0.runId, 0)) AS _r";

                foreach (var candidate in candidates)
                {
                    var nodeResult = await session.RunAsync($@"
                        {astRunInit}
                        MATCH (a:ASTNode {{program: $file}})
                        WHERE coalesce(a.runId, 0) = _r
                        RETURN a.id AS id, a.nodeType AS nodeType, a.label AS label,
                               a.originalText AS originalText, a.startLine AS startLine,
                               a.endLine AS endLine, a.name AS name,
                               a.section AS section, a.paragraph AS paragraph",
                        new { file = candidate, runId = astRunId });

                    await nodeResult.ForEachAsync(r => nodes.Add(new
                    {
                        id = r["id"].As<string>(),
                        nodeType = r["nodeType"].As<string?>() ?? "",
                        label = r["label"].As<string?>() ?? r["nodeType"].As<string?>() ?? "",
                        originalText = r["originalText"].As<string?>() ?? "",
                        startLine = r["startLine"].As<int?>() ?? 0,
                        endLine = r["endLine"].As<int?>() ?? 0,
                        name = r["name"].As<string?>() ?? "",
                        section = r["section"].As<string?>() ?? "",
                        paragraph = r["paragraph"].As<string?>() ?? ""
                    }));

                    if (nodes.Count > 0) { matchedProgram = candidate; break; }
                }

                if (matchedProgram != null)
                {
                    var edgeResult = await session.RunAsync($@"
                        {astRunInit}
                        MATCH (a:ASTNode {{program: $file}})-[r:CONTAINS|FOLLOWED_BY|JUMPS_TO]->(b:ASTNode {{program: $file}})
                        WHERE coalesce(a.runId, 0) = _r AND coalesce(b.runId, 0) = _r
                        RETURN a.id AS source, b.id AS target, type(r) AS type",
                        new { file = matchedProgram, runId = astRunId });

                    await edgeResult.ForEachAsync(r => edges.Add(new
                    {
                        source = r["source"].As<string>(),
                        target = r["target"].As<string>(),
                        type = r["type"].As<string>()
                    }));
                }

                if (nodes.Count == 0 && await JclGraph(session, file, astRunId, nodes, edges))
                    return Results.Ok(new { nodes, edges, kind = "jcl" });

                if (nodes.Count == 0)
                    return Results.NotFound(new { error = $"No AST data for {file}. Run: ./doctor.sh rekt" });

                return Results.Ok(new { nodes, edges });
            }
            // Cancellation is the caller's decision, not a graph failure.
            catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
            {
                throw;
            }
            catch (Exception ex) when (
                ex is Neo4j.Driver.Neo4jException      // driver and server-side errors
                or IOException                        // connection torn down mid-read
                or InvalidOperationException)
            {
                Console.WriteLine($"⚠️ AST endpoint: {ex.Message}");
                return Results.Problem(ex.Message);
            }
        });

    }

    // The run a JCL query reads: the one asked for, or else the latest that ingested JCL. JCL has
    // its own latest run because a scan can carry COBOL without JCL, and the reverse.
    private const string JclRunScope = @"
        OPTIONAL MATCH (l:JclNode {nodeType: 'JCL_JOB'})
        WITH CASE WHEN $runId > 0 THEN $runId ELSE max(l.runId) END AS _r";

    private static async Task<bool> JclGraph(IAsyncSession session, string file, long runId, List<object> nodes, List<object> edges)
    {
        var nodeResult = await session.RunAsync($@"
            {JclRunScope}
            MATCH (n:JclNode {{program: $file}}) WHERE n.runId = _r
            RETURN n.id AS id, n.nodeType AS nodeType, n.label AS label, n.originalText AS originalText,
                   n.startLine AS startLine, n.endLine AS endLine, n.name AS name",
            new { file, runId });
        await nodeResult.ForEachAsync(r => nodes.Add(new
        {
            id = r["id"].As<string>(),
            nodeType = r["nodeType"].As<string?>() ?? "",
            label = r["label"].As<string?>() ?? "",
            originalText = r["originalText"].As<string?>() ?? "",
            startLine = r["startLine"].As<int?>() ?? 0,
            endLine = r["endLine"].As<int?>() ?? 0,
            name = r["name"].As<string?>() ?? "",
            section = "",
            paragraph = "",
        }));
        if (nodes.Count == 0) return false;

        var edgeResult = await session.RunAsync($@"
            {JclRunScope}
            MATCH (a:JclNode {{program: $file}})-[r]->(b:JclNode {{program: $file}})
            WHERE a.runId = _r AND b.runId = _r
            RETURN a.id AS source, b.id AS target, type(r) AS type, r.label AS label",
            new { file, runId });
        await edgeResult.ForEachAsync(r => edges.Add(new
        {
            source = r["source"].As<string>(),
            target = r["target"].As<string>(),
            type = r["type"].As<string>(),
            label = r["label"].As<string?>() ?? "",
        }));
        return true;
    }

    private const string Unavailable =
        "REKT graph is unavailable. Start it with ./doctor.sh rekt-full and confirm Neo4j is reachable (NEO4J_BOLT_PORT, default 7687).";
}
