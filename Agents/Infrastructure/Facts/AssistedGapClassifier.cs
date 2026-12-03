using System.Text.RegularExpressions;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

// What one program's evidence says, attributed to the program or to the callee it came from.
public sealed class AssistedProgramContext
{
    public required string Program { get; init; }
    public required CobolSourceSites Sites { get; init; }
    public HashSet<string> OwnDiagnostics { get; init; } = new(StringComparer.Ordinal);
    // Diagnostic → the direct callee whose subtree reported it.
    public Dictionary<string, string> CalleeDiagnostics { get; init; } = new(StringComparer.Ordinal);
    public List<string> DirectCallees { get; init; } = [];
    // Exported CICS / SQL / file statements the parser could not bind, as (kind, operation, text, line).
    public List<(string Kind, string Operation, string Text, int Line)> UnboundStatements { get; init; } = [];
    // Statement kinds (EXEC_CICS, EXEC_SQL, FILE_IO) the evidence says were left out of the export.
    public HashSet<string> NotExportedKinds { get; init; } = new(StringComparer.Ordinal);
    public string SourceRelative => Program;
}

public sealed record AssistedFinding(
    IReadOnlyList<ConversionAssumption> Assumptions, HardBlock? Block, bool Consequence = false)
{
    public bool Accepted => Block is null;
    public static AssistedFinding Of(params ConversionAssumption[] assumptions) => new(assumptions, null);
    public static AssistedFinding Blocks(HardBlock block) => new([], block);
    public static readonly AssistedFinding Follows = new([], null, true);
}

public static class AssistedGapClassifier
{
    // IBM CICS application programming command verbs. A verb outside this list is not a CICS command.
    internal static readonly HashSet<string> CicsVerbs = new(StringComparer.OrdinalIgnoreCase)
    {
        "ABEND", "ACQUIRE", "ADD", "ADDRESS", "ALLOCATE", "ASKTIME", "ASSIGN", "BIF", "BUILD", "CANCEL", "CHANGE",
        "CHECK", "CONNECT", "CONVERSE", "CONVERTTIME", "CREATE", "DEFINE", "DELAY", "DELETE", "DELETEQ", "DEQ",
        "DISABLE", "DISCARD", "DOCUMENT", "DUMP", "ENABLE", "ENDBR", "ENQ", "ENTER", "EXTRACT", "FETCH", "FORCE",
        "FORMATTIME", "FREE", "FREEMAIN", "GET", "GETMAIN", "GETNEXT", "HANDLE", "IGNORE", "INQUIRE", "INVOKE",
        "ISSUE", "JOURNAL", "LINK", "LOAD", "MONITOR", "MOVE", "PERFORM", "POINT", "POP", "POST", "PURGE", "PUSH",
        "PUT", "QUERY", "READ", "READNEXT", "READPREV", "READQ", "RECEIVE", "RELEASE", "REMOVE", "RESETBR",
        "RESUME", "RETRIEVE", "RETURN", "REWIND", "REWRITE", "ROUTE", "RUN", "SEND", "SET", "SIGNAL", "SIGNOFF",
        "SIGNON", "SOAPFAULT", "SPOOLCLOSE", "SPOOLOPEN", "SPOOLREAD", "SPOOLWRITE", "START", "STARTBR",
        "SUSPEND", "SYNCPOINT", "TEST", "TRANSFORM", "UNLOCK", "UPDATE", "VERIFY", "WAIT", "WAITCICS", "WEB",
        "WRITE", "WRITEQ", "XCTL", "COLLECT", "CSD", "DISCONNECT", "GDS", "REQUEST", "RESYNC",
        "STARTBROWSE", "ENDBROWSE", "WSACONTEXT", "WSAEPR", "XAFFINITY",
    };

    // Common IBM CICS command options and conditions. An option the parser rejects that is not one
    // of these is treated as an invalid command, not an unmapped one.
    internal static readonly HashSet<string> CicsOptions = new(StringComparer.OrdinalIgnoreCase)
    {
        "ABCODE", "ABSTIME", "ACTIVITY", "AID", "ALARM", "ANYKEY", "APPLID", "AS", "ASIS", "ATTACHID", "AUXILIARY",
        "BUFFER", "CANCEL", "CHANNEL", "CLEAR", "COMMAREA", "CONSISTENT", "CONTAINER", "CONVID", "COUNTER", "CTLCHAR",
        "CURSOR", "CWALENG", "DATA", "DATAONLY", "DATASET", "DATATYPE", "DATE", "DATESEP", "DAYCOUNT", "DDMMYY",
        "DDMMYYYY", "DEFRESP", "DELETE", "DFHRESP", "DUMPCODE", "EIB", "END", "ENDFILE", "ENQBUSY", "EQUAL", "ERASE",
        "ERASEAUP", "ERROR", "EXCEPTION", "FILE", "FLENGTH", "FMH", "FREEKB", "FROM", "FROMCCSID", "FROMCODEPAGE",
        "FRSET", "GENERIC", "GTEQ", "HOLD", "HOURS", "IGNORE", "IMMEDIATE", "INCREMENT", "INTERVAL", "INTO",
        "INVOKINGPROG", "INVREQ", "IOERR", "ITEM", "ITEMERR", "KEYLENGTH", "LABEL", "LAST", "LENGERR", "LENGTH",
        "LINKLEVEL", "MAIN", "MAP", "MAPFAIL", "MAPONLY", "MAPSET", "MASSINSERT", "MAXFLENGTH", "MILLISECONDS",
        "MINUTES", "MMDDYY", "MMDDYYYY", "NEXT", "NOCHECK", "NODATA", "NOHANDLE", "NOQUEUE", "NOSPACE", "NOSUSPEND",
        "NOTAUTH", "NOTFND", "NOTOPEN", "NOTRUNCATE", "NUMITEMS", "NUMROUTES", "OPCLASS", "PA1", "PA2", "PA3",
        "PGMIDERR", "POOL", "PROGRAM", "PROTECT", "QIDERR", "QNAME", "QUEUE", "RBA", "REQID", "RESOURCE", "RESP",
        "RESP2", "RETCODE", "REWRITE", "RIDFLD", "RPROCESS", "RRN", "RTERMID", "RTRANSID", "SECONDS", "SET",
        "STARTCODE", "SYNCONRETURN", "SYSID", "TASK", "TD", "TERMCODE", "TERMID", "TERMINAL", "TEXT", "TIME",
        "TIMESEP", "TOKEN", "TRANSID", "TS", "UNCOMMITTED", "UPDATE", "USERID", "VALUE", "WAIT", "YEAR", "YYDDD",
        "YYDDMM", "YYMMDD", "YYYYDDD", "YYYYDDMM", "YYYYMMDD", "ROLLBACK", "INPUTMSG", "INPUTMSGLEN", "ENDACTIVITY",
        "PF1", "PF2", "PF3", "PF4", "PF5", "PF6", "PF7", "PF8", "PF9", "PF10", "PF11", "PF12", "PF13", "PF14",
        "PF15", "PF16", "PF17", "PF18", "PF19", "PF20", "PF21", "PF22", "PF23", "PF24", "ENTER", "CONDITION",
        "WRAP", "MINIMUM", "MAXIMUM", "COMPAREMIN", "COMPAREMAX", "REDUCE", "NOCC", "PRINT", "L40", "L64", "L80",
        "HONEOM", "ACCUM", "PAGING", "CURRENT", "NOEDIT", "LDC", "OUTPARTN", "ACTPARTN", "MSR", "FIELD", "DUPKEY",
        "DUPREC", "ILLOGIC", "DISABLED", "SYSIDERR", "TERMERR", "TRANSIDERR", "QBUSY", "QZERO", "ENQ", "ABEND",
    };

    private static readonly HashSet<string> SqlVerbs = new(StringComparer.OrdinalIgnoreCase)
    {
        "SELECT", "INSERT", "UPDATE", "DELETE", "DECLARE", "OPEN", "FETCH", "CLOSE", "SET", "VALUES", "CALL",
        "LOCK", "COMMIT", "ROLLBACK", "MERGE", "PREPARE", "EXECUTE", "DESCRIBE", "INCLUDE", "WHENEVER",
        "CONNECT", "SAVEPOINT", "RELEASE", "GET", "SIGNAL", "TRUNCATE",
    };

    public static AssistedFinding Classify(AssistedProgramContext ctx, string issue)
    {
        var value = issue.StartsWith(ctx.Program + ": ", StringComparison.Ordinal) ? issue[(ctx.Program.Length + 2)..] : issue;
        if (value.StartsWith("unresolved dependency: ", StringComparison.Ordinal))
            return Diagnostic(ctx, value["unresolved dependency: ".Length..], issue);
        if (Regex.IsMatch(value, @"^(COPY|CALL|EXEC_SQL|EXEC_CICS|FILE_IO) coverage is ")
            || value.StartsWith("existing program facts carry the same unresolved dependency gaps", StringComparison.Ordinal))
            return AssistedFinding.Follows;
        if (value.Contains("missing dependency-evidence.json", StringComparison.Ordinal))
            return Stale(ctx, "No parser evidence for this program.", issue);
        if (value.StartsWith("original source missing or SHA256 mismatch", StringComparison.Ordinal))
            return Stale(ctx, "The source changed after it was parsed.", issue);
        var definition = Regex.Match(value, @"^(COPY|CALL) (.+?) has no hash-bound resolved definition");
        if (definition.Success)
            return definition.Groups[1].Value == "COPY"
                ? MissingCopybook(ctx, definition.Groups[2].Value, issue)
                : Callee(ctx, definition.Groups[2].Value, issue, "No source for this called program was found.");
        // Terminal commands the gate cannot bind are valid CICS: a boundary call when they are in this
        // program; otherwise they sit in a callee, which is judged on its own.
        var terminal = Regex.Match(value, @"^(\w+) (has unsupported or inconsistent terminal binding evidence|terminal operands lack exact native declaration/context bindings|has unexpected terminal resource bindings|program inquiry lacks a finite, source-backed target proof)\.");
        if (terminal.Success)
            return ctx.Sites.Cics(terminal.Groups[1].Value).Any()
                ? Cics(ctx, terminal.Groups[1].Value, "terminal-binding", issue) : AssistedFinding.Follows;
        var map = Regex.Match(value, @"^(\w+) map lacks a source-backed, matching BMS layout\.");
        if (map.Success)
            return MissingCopybook(ctx, $"map used by EXEC CICS {map.Groups[1].Value}", issue, "BMS map");
        // A statement the parser left out of the export is already classified via its own diagnostic.
        var shape = Regex.Match(value, @"^(EXEC_CICS|EXEC_SQL|FILE_IO) source evidence cannot be represented by this dependency export shape");
        if (shape.Success && ctx.NotExportedKinds.Contains(shape.Groups[1].Value))
            return AssistedFinding.Follows;
        if (value.Contains("SHA256 mismatch", StringComparison.Ordinal))
            return AssistedFinding.Blocks(new(BlockCategories.StaleEvidence, value.Split(" missing or SHA256", 2)[0],
                ctx.Program, "A file the evidence depends on changed or is gone since the last parse.",
                "Run ./doctor.sh rekt-parse to refresh the evidence, then plan again.", issue));
        return Inconsistent(ctx, value, issue);
    }

    private static AssistedFinding Diagnostic(AssistedProgramContext ctx, string diagnostic, string issue)
    {
        if (diagnostic.StartsWith("native:", StringComparison.Ordinal))
        {
            var inner = diagnostic["native:".Length..];
            if (!ctx.OwnDiagnostics.Contains(inner) && ctx.CalleeDiagnostics.TryGetValue(inner, out var owner))
                return Callee(ctx, owner, issue, "The called program has its own gaps; they are judged on that program.");
            return Native(ctx, inner, issue);
        }
        var parts = diagnostic.Split(':');
        var code = parts[0];
        var item = parts.Length > 1 ? parts[^1] : null;
        switch (code)
        {
            case "native-incomplete-callee" or "incomplete-callee" or "callee":
                return Callee(ctx, item!, issue, "The called program has its own gaps; they are judged on that program.");
            case "native-absence-proof-missing" or "native-analysis-incomplete":
                return Unbound(ctx, item ?? "", issue);
            case "original-operation-not-exported" when parts.Length >= 3:
                return parts[1] == "EXEC_SQL"
                    ? Sql(ctx, parts[2], "operation", issue)
                    : Cics(ctx, parts[2], "verb", issue);
            case "dynamic-call-target-unresolved":
                return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.DynamicCall, $"dynamic:{item}",
                    $"CALL {item} — the program to call is only known at run time.",
                    ctx.Sites.DynamicCalls(item ?? "").ToList(), $"CALL {item}", issue));
            case "source-not-found" when item is not null && item.StartsWith("MQ", StringComparison.OrdinalIgnoreCase):
                return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.PlatformOperation, $"mq:{item.ToUpperInvariant()}",
                    $"IBM MQ call {item.ToUpperInvariant()} has no contract yet.",
                    ctx.Sites.CallsTo(item).ToList(), $"CALL '{item.ToUpperInvariant()}'", issue));
            case "source-not-found":
                return Callee(ctx, item ?? diagnostic, issue, "No source for this called program was found.");
            case "parser-diagnostic":
                return ParserDiagnostic(ctx, diagnostic, issue);
            case "unresolved-copybook" or "unreadable-copybook" or "copy-not-exported" or "nested-copy-not-exported"
                or "definition-resolution-not-exported" or "unverified-staged-copybook" or "missing-copybook":
                return MissingCopybook(ctx, item ?? diagnostic, issue);
            case "cics-map-definition-not-found":
                return MissingCopybook(ctx, item ?? diagnostic, issue, "BMS map");
            case "cics-declaration-not-found" or "cics-control-transfer-requires-runtime-mapping"
                or "partial-derived-bms-layout":
                return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.PlatformOperation, $"cics:{code}:{item}",
                    $"CICS resource {item} has no definition or mapping yet.", ctx.Sites.Sites
                        .Where(s => s.Kind == "CICS" && item is not null && s.Text.Contains(item, StringComparison.OrdinalIgnoreCase)).ToList(),
                    $"CICS {item}", issue));
            case "sql-declaration-not-found" or "unresolved-EXEC_SQL":
                return Sql(ctx, "DECLARE", "relation:" + (item ?? ""), issue);
            case "starforge-unsupported":
                return Native(ctx, diagnostic, issue);
        }
        if (code.StartsWith("platform-contract-", StringComparison.Ordinal))
            return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.PlatformOperation, $"platform:{item}",
                $"Platform contract {item} is not available yet.", [], $"platform {item}", issue));
        return Inconsistent(ctx, diagnostic, issue);
    }

    private static AssistedFinding Native(AssistedProgramContext ctx, string inner, string issue)
    {
        var parts = inner.Split(':');
        if (parts[0] != "starforge-unsupported") return Diagnostic(ctx, inner, issue);
        if (parts.Length >= 3 && parts[1] == "cics")
            return parts.Length >= 4 ? Cics(ctx, parts[2], string.Join(':', parts.Skip(3)), issue) : Cics(ctx, parts[2], "verb", issue);
        if (parts.Length >= 3 && parts[1] == "sql")
            return parts[2] == "parse" ? Unreadable(ctx, "EXEC SQL statement the parser could not read.", null, issue)
                : Sql(ctx, parts[2], parts.Length >= 4 ? string.Join(':', parts.Skip(3)) : "operation", issue);
        if (parts.Length >= 3 && parts[1] == "cics-value")
        {
            var value = string.Join(':', parts.Skip(2));
            var verb = value.Split('(')[0];
            return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.PlatformOperation, $"cics-value:{value}",
                $"CICS value {value} has no mapping yet.", ctx.Sites.Sites
                    .Where(s => s.Kind == "CICS" && s.Text.Contains(value.Split('(').Last().TrimEnd(')'), StringComparison.OrdinalIgnoreCase)).ToList(),
                value, issue));
        }
        if (parts.Length >= 2 && parts[1] == "platform-copy")
            return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.PlatformOperation, $"platform-copy:{parts[^1]}",
                $"Platform copybook {parts[^1]} has no contract yet.", [], $"COPY {parts[^1]}", issue));
        if (parts.Length >= 3 && parts[1] == "taught-exec")
            return TaughtExec(ctx, parts[2], issue);
        if (parts.Length >= 3 && parts[1] == "taught-statement")
            return TaughtStatement(ctx, parts[2], issue);
        if (parts.Length >= 3 && parts[1] == "other")
            return Unreadable(ctx, $"EXEC {parts[2].ToUpperInvariant()} is not a known EXEC interface.",
                Where(ctx, ctx.Sites.Exec(parts[2]).ToList()), issue);
        if (parts.Length >= 2 && parts[1] is "recursive-call" or "recursive-link")
            return Callee(ctx, ctx.Program, issue, "The program calls itself; the recursive call goes through its own interface.");
        return Inconsistent(ctx, inner, issue);
    }

    private static AssistedFinding Cics(AssistedProgramContext ctx, string verb, string message, string issue)
    {
        verb = verb.ToUpperInvariant();
        if (!CicsVerbs.Contains(verb))
            return AssistedFinding.Blocks(new(BlockCategories.InvalidCics, $"EXEC CICS {verb}",
                Where(ctx, ctx.Sites.Cics(verb).ToList()),
                $"{verb} is not an IBM CICS command, so there is nothing to convert it to.",
                $"Correct the command in the source (or the preprocessor that produced it), then run ./doctor.sh rekt-parse.", issue));
        var kind = message.Split(':')[0];
        var operand = message.Contains(':') ? message[(message.IndexOf(':') + 1)..] : null;
        if (kind is "tokens" or "block")
            return Unreadable(ctx, $"EXEC CICS {verb} could not be read.", Where(ctx, ctx.Sites.Cics(verb).ToList()), issue);
        if (kind is "option-syntax" or "unbalanced"
            || kind == "option" && operand is not null && !CicsOptions.Contains(operand))
            return AssistedFinding.Blocks(new(BlockCategories.InvalidCics,
                $"EXEC CICS {verb}{(operand is null ? "" : " " + operand)}", Where(ctx, ctx.Sites.Cics(verb, operand).ToList()),
                kind == "option" ? $"{operand} is not a CICS option of {verb}." : $"The options of EXEC CICS {verb} are not well formed.",
                "Correct the command options in the source, then run ./doctor.sh rekt-parse.", issue));
        // Only a named resource gets its own boundary method; other operand problems share the verb's.
        var resource = kind.StartsWith("queue", StringComparison.Ordinal) || kind.StartsWith("transaction", StringComparison.Ordinal)
            || kind.StartsWith("program", StringComparison.Ordinal) || kind.StartsWith("file", StringComparison.Ordinal)
            || kind.StartsWith("dataset", StringComparison.Ordinal)
            ? operand : null;
        var sites = ctx.Sites.Cics(verb, operand).ToList();
        var detail = kind switch
        {
            "verb" => $"EXEC CICS {verb} has no contract yet.",
            _ when resource is not null => $"EXEC CICS {verb} on {resource} has no contract or definition yet ({Plain(kind)}).",
            _ => $"EXEC CICS {verb} uses {(operand is null ? "an option" : operand)} the parser does not map yet ({Plain(kind)}).",
        };
        var operation = sites.FirstOrDefault()?.Text ?? $"EXEC CICS {verb}{(resource is null ? "" : " " + resource)}";
        return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.PlatformOperation,
            resource is null ? $"cics:{verb}" : $"cics:{verb}:{resource.ToUpperInvariant()}", detail, sites, operation, issue));
    }

    private static string Plain(string kind) => kind.Replace('-', ' ');

    private static AssistedFinding Sql(AssistedProgramContext ctx, string operation, string message, string issue)
    {
        operation = operation.ToUpperInvariant();
        var kind = message.Split(':')[0];
        var item = message.Contains(':') ? message[(message.IndexOf(':') + 1)..] : null;
        if (kind is "parse" or "tokens" || !SqlVerbs.Contains(operation))
            return Unreadable(ctx, $"EXEC SQL {operation} could not be read.", Where(ctx, ctx.Sites.Sql(operation).ToList()), issue);
        if (kind == "relation" && !string.IsNullOrWhiteSpace(item))
        {
            var table = item.ToUpperInvariant();
            var sites = ctx.Sites.Sql(table: table).ToList();
            return AssistedFinding.Of(new ConversionAssumption(AssumptionKinds.InferredDb2, $"db2:{table}",
                $"Db2 table {table} has no CREATE TABLE DDL or DCLGEN.", Where(ctx, sites),
                "Columns are inferred from this program's SQL and host variables; keep the SQL as written.")
            {
                Operation = $"Db2 table {table}",
                Lines = sites.Sum(s => s.Lines),
                SiteLines = Covered(sites),
                InferredColumns = Db2Inference.Columns(table, sites, ctx.Sites.DataNames),
                Raw = [issue],
            });
        }
        if (kind == "host-variable" && item is not null && !ctx.Sites.DataNames.ContainsKey(item))
            return AssistedFinding.Blocks(new(BlockCategories.InconsistentEvidence, $"Host variable :{item}",
                Where(ctx, ctx.Sites.Sql(operation).Where(s => s.Text.Contains(item, StringComparison.OrdinalIgnoreCase)).ToList()),
                $"The SQL uses :{item}, but no data item of that name is declared in the program or its copybooks.",
                $"Declare {item} (or supply the copybook that does), then run ./doctor.sh rekt-parse.", issue));
        var statementSites = ctx.Sites.Sql(operation).ToList();
        var what = kind switch
        {
            "host-variable" => $"EXEC SQL {operation} host variable :{item} is not bound by the parser.",
            "operation" => $"EXEC SQL {operation} statement is not checked by the parser.",
            _ => $"EXEC SQL {operation} {Plain(kind)}{(item is null ? "" : " " + item)} is not checked by the parser.",
        };
        return AssistedFinding.Of(new ConversionAssumption(AssumptionKinds.UncheckedSql, $"sql:{operation}", what,
            Where(ctx, statementSites), "The SQL is converted as written.")
        {
            Operation = $"EXEC SQL {operation}",
            Lines = statementSites.Sum(s => s.Lines),
            SiteLines = Covered(statementSites),
            Raw = [issue],
        });
    }

    private static AssistedFinding Unbound(AssistedProgramContext ctx, string domain, string issue)
    {
        var statements = ctx.UnboundStatements.Where(s => s.Kind == domain || domain == "FILE_IO" && s.Kind == "EXEC_CICS").ToList();
        if (statements.Count == 0) return AssistedFinding.Follows;
        var assumptions = statements.Select(statement =>
        {
            var kind = statement.Kind == "EXEC_SQL" ? "SQL" : "CICS";
            // LINK/XCTL to a named program is a call edge (judged as a callee); only a data-name target is unknown.
            if (statement.Kind == "EXEC_CICS" && statement.Operation.ToUpperInvariant() is "LINK" or "XCTL")
            {
                var target = Regex.Match(statement.Text, @"PROGRAM\s*\(\s*(['""]?)([\w#@$-]+)\1\s*\)", RegexOptions.IgnoreCase);
                if (!target.Success || target.Groups[1].Value.Length > 0
                    || ctx.DirectCallees.Contains(target.Groups[2].Value, StringComparer.OrdinalIgnoreCase))
                    return null;
                var name = target.Groups[2].Value.ToUpperInvariant();
                var linkSites = ctx.Sites.Statement(kind, statement.Text).ToList();
                return Boundary(ctx, AssumptionKinds.DynamicCall, $"dynamic:{name}",
                    $"EXEC CICS {statement.Operation.ToUpperInvariant()} PROGRAM({name}) — the program to call is only known at run time.",
                    linkSites, linkSites.FirstOrDefault()?.Text ?? $"EXEC CICS {statement.Text}", issue);
            }
            var sites = ctx.Sites.Statement(kind, statement.Text).ToList();
            if (sites.Count == 0 && statement.Line > 0)
                sites = ctx.Sites.Sites.Where(s => s.Kind == kind && s.Verb == statement.Operation.ToUpperInvariant()).ToList();
            var text = sites.FirstOrDefault()?.Text ?? $"EXEC {kind} {statement.Text}";
            if (statement.Kind == "EXEC_SQL")
                return new ConversionAssumption(AssumptionKinds.UncheckedSql, $"sql:{statement.Operation.ToUpperInvariant()}",
                    $"EXEC SQL {statement.Operation} is not bound to a table definition.", Where(ctx, sites),
                    "The SQL is converted as written.")
                { Operation = text, Lines = sites.Sum(s => s.Lines), SiteLines = Covered(sites), Raw = [issue] };
            // DFHRESP/DFHVALUE are value lookups, not commands; they share one method per value.
            if (statement.Operation.StartsWith("DFH", StringComparison.OrdinalIgnoreCase))
            {
                var name = Regex.Match(statement.Text, @"DFH\w+\s*\(\s*[\w-]+\s*\)", RegexOptions.IgnoreCase).Value;
                name = name.Length > 0 ? Regex.Replace(name.ToUpperInvariant(), @"\s+", "") : statement.Operation.ToUpperInvariant();
                return Boundary(ctx, AssumptionKinds.PlatformOperation, $"cics-value:{name}",
                    $"CICS value {name} has no mapping yet.", sites, name, issue);
            }
            var first = Regex.Match(statement.Text, @"^\s*\S+\s+(\w+)").Groups[1].Value.ToUpperInvariant();
            var key = $"cics:{statement.Operation.ToUpperInvariant()}" + (first.Length > 0 && !first.Contains('(') ? ":" + first : "");
            return Boundary(ctx, AssumptionKinds.PlatformOperation, key,
                $"EXEC CICS {statement.Operation} ({Shorten(text)}) is valid CICS that the parser does not map yet.", sites, text, issue);
        }).OfType<ConversionAssumption>().ToArray();
        return assumptions.Length == 0 ? AssistedFinding.Follows : AssistedFinding.Of(assumptions);
    }

    private static AssistedFinding ParserDiagnostic(AssistedProgramContext ctx, string diagnostic, string issue)
    {
        var message = diagnostic["parser-diagnostic:".Length..];
        if (message.StartsWith("missing copybook", StringComparison.OrdinalIgnoreCase))
            return MissingCopybook(ctx, message.Split(':').Last().Trim(), issue);
        var taughtStmt = Regex.Match(message, @"^taught statement:\s*([A-Z0-9][A-Z0-9-]*)\b", RegexOptions.IgnoreCase);
        if (taughtStmt.Success)
            return TaughtStatement(ctx, taughtStmt.Groups[1].Value, issue);
        var taughtExec = Regex.Match(message, @"^taught exec:\s*(?:EXEC\s+)?([A-Z0-9][A-Z0-9-]*)\b", RegexOptions.IgnoreCase);
        if (taughtExec.Success)
            return TaughtExec(ctx, taughtExec.Groups[1].Value, issue);
        var at = Regex.Match(message, @" at (\S+) line (\d+)");
        // A PROGRAM-ID without its closing period makes the parser fail on the following lines;
        // point at the real cause instead of where the parser noticed it.
        if (ctx.Sites.ProgramId is { Closed: false } id && at.Success
            && int.Parse(at.Groups[2].Value, System.Globalization.CultureInfo.InvariantCulture) is var line
            && line >= id.Line && line <= id.Line + 3)
        {
            var file = at.Groups[1].Value;
            return AssistedFinding.Blocks(new(BlockCategories.UnreadableCode, $"PROGRAM-ID. {id.Name} has no closing period",
                $"{file}:{id.Line.ToString(System.Globalization.CultureInfo.InvariantCulture)}",
                "The PROGRAM-ID line must end with a period. Without it the parser cannot tell where the program name ends, "
                + "so it cannot read the lines after it.",
                $"Add the missing period at line {id.Line.ToString(System.Globalization.CultureInfo.InvariantCulture)} "
                + $"(PROGRAM-ID. {id.Name}.), then run ./doctor.sh rekt-parse.", issue));
        }
        var where = at.Success ? $"{at.Groups[1].Value}:{at.Groups[2].Value}" : ctx.Program;
        var what = at.Success ? message[..at.Index] : message;
        if (what.StartsWith("preprocessor error:", StringComparison.OrdinalIgnoreCase)
            || what.StartsWith("preprocessor-error:", StringComparison.OrdinalIgnoreCase)
            || what.StartsWith("library directive:", StringComparison.OrdinalIgnoreCase)
            || what.StartsWith("unknown directive:", StringComparison.OrdinalIgnoreCase))
        {
            var colon = what.IndexOf(':');
            var detail = (colon >= 0 ? what[(colon + 1)..] : what).Trim().Replace('-', ' ');
            return AssistedFinding.Blocks(new(BlockCategories.PreprocessorDirective,
                $"Preprocessor directive: {detail}", where,
                "The source uses a library or preprocessor directive whose expansion semantics Starforge does not execute.",
                "Expand or normalize the library directive before scanning (or register a simple copyAlias rule if it is a plain include), then run ./doctor.sh rekt-parse.",
                issue));
        }

        return Unreadable(ctx, what.Replace("syntax error:", "Syntax error: ", StringComparison.Ordinal).Replace('-', ' '), where, issue);
    }

    private static AssistedFinding Unreadable(AssistedProgramContext ctx, string what, string? where, string issue) =>
        AssistedFinding.Blocks(new(BlockCategories.UnreadableCode, what, where ?? ctx.Program,
            "The parser could not read this code, so nothing can say what it does.",
            "Fix the source at this line (or teach Starforge the construct with ./doctor.sh teach-parser), then run ./doctor.sh rekt-parse.",
            issue));

    private static AssistedFinding MissingCopybook(AssistedProgramContext ctx, string name, string issue, string kind = "Copybook")
    {
        var sites = ctx.Sites.Sites.Where(s => s.Text.Contains(name, StringComparison.OrdinalIgnoreCase)).ToList();
        return AssistedFinding.Blocks(new(BlockCategories.MissingCopybook, $"{kind} {name}", Where(ctx, sites),
            $"{kind} {name} is not in the source folder; its fields and layout cannot be guessed.",
            $"Add {name} to the source folder (or an include path), then run ./doctor.sh rekt-parse.", issue));
    }

    private static AssistedFinding Stale(AssistedProgramContext ctx, string what, string issue) =>
        AssistedFinding.Blocks(new(BlockCategories.StaleEvidence, what, ctx.Program,
            "Conversion only uses evidence that matches the current source bytes.",
            "Run ./doctor.sh rekt-parse to re-parse, then plan again.", issue));

    private static AssistedFinding Inconsistent(AssistedProgramContext ctx, string value, string issue)
    {
        var described = DependencyBlockerDescriptions.Describe(ctx.Program, issue);
        return AssistedFinding.Blocks(new(BlockCategories.InconsistentEvidence, value, ctx.Program,
            described.Reason, described.Action, issue));
    }

    private static AssistedFinding TaughtExec(AssistedProgramContext ctx, string kind, string issue)
    {
        kind = kind.ToUpperInvariant();
        var sites = ctx.Sites.Exec(kind).ToList();
        var operation = sites.FirstOrDefault()?.Text ?? $"EXEC {kind}";
        return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.PlatformOperation, $"exec:{kind}",
            $"Taught EXEC {kind} interface has unknown runtime effects.", sites, operation, issue));
    }

    private static AssistedFinding TaughtStatement(AssistedProgramContext ctx, string verb, string issue)
    {
        verb = verb.ToUpperInvariant();
        var sites = ctx.Sites.TaughtVerb(verb).ToList();
        var operation = sites.FirstOrDefault()?.Text ?? verb;
        return AssistedFinding.Of(Boundary(ctx, AssumptionKinds.PlatformOperation, $"statement:{verb}",
            $"Taught statement {verb} has unknown runtime effects.", sites, operation, issue));
    }

    internal static AssistedFinding Callee(AssistedProgramContext ctx, string callee, string issue, string why)
    {
        callee = callee.ToUpperInvariant();
        var sites = ctx.Sites.CallsTo(callee).ToList();
        return AssistedFinding.Of(new ConversionAssumption(AssumptionKinds.CalleeNotConverted, $"callee:{callee}",
            $"{callee} is not converted yet. {why}", Where(ctx, sites),
            $"Calls {callee} through its call-target interface; {callee}'s own behaviour is not converted here.")
        {
            Boundary = CallTargetName(callee),
            Operation = $"call {callee}",
            Lines = sites.Sum(s => s.Lines),
            SiteLines = Covered(sites),
            Raw = [issue],
        });
    }

    private static IReadOnlyList<int> Covered(IEnumerable<CobolSite> sites) =>
        sites.SelectMany(s => Enumerable.Range(s.StartLine, s.Lines)).Distinct().Order().ToList();

    internal static string CallTargetName(string target) =>
        "I" + Pascal(target) + "Service";

    internal static string BoundaryName(string program) =>
        "I" + Pascal(Path.GetFileNameWithoutExtension(program)) + "PlatformBoundary";

    private static ConversionAssumption Boundary(AssistedProgramContext ctx, string kind, string key, string what,
        IReadOnlyList<CobolSite> sites, string operation, string issue) =>
        new(kind, key, what, Where(ctx, sites),
            "Calls the generated boundary method; the behaviour is not invented.")
        {
            Boundary = BoundaryName(ctx.Program),
            BoundaryMethod = MethodName(key),
            Operation = Shorten(operation, 160),
            Lines = sites.Sum(s => s.Lines),
            SiteLines = Covered(sites),
            Raw = [issue],
        };

    internal static string MethodName(string key)
    {
        var words = Regex.Split(key, "[^A-Za-z0-9]+").Where(w => w.Length > 0).ToList();
        var name = string.Concat(words.Select((w, i) => i == 0 ? w.ToLowerInvariant() : Pascal(w)));
        return char.IsDigit(name.FirstOrDefault()) ? "op" + name : name;
    }

    private static string Pascal(string value) => string.Concat(Regex.Split(value, "[^A-Za-z0-9]+")
        .Where(w => w.Length > 0).Select(w => char.ToUpperInvariant(w[0]) + w[1..].ToLowerInvariant()));

    private static string Shorten(string text, int length = 80) =>
        text.Length <= length ? text : text[..(length - 1)] + "…";

    internal static string? Where(AssistedProgramContext ctx, IReadOnlyList<CobolSite> sites) =>
        sites.Count == 0 ? ctx.Program
        : $"{ctx.Program}:{string.Join(",", sites.Select(s => s.StartLine).Distinct().Take(5))}{(sites.Count > 5 ? ",…" : "")}";
}

// Columns of a Db2 table with no DDL, read from the program's own SQL: INSERT column lists, SELECT
// INTO pairs and SET / WHERE comparisons with host variables.
internal static class Db2Inference
{
    public static IReadOnlyList<string> Columns(string table, IReadOnlyList<CobolSite> sites,
        IReadOnlyDictionary<string, string?> data)
    {
        var pairs = new Dictionary<string, string?>(StringComparer.OrdinalIgnoreCase);
        void Add(string column, string? host)
        {
            column = column.Trim().Split('.').Last();
            if (!Regex.IsMatch(column, "^[A-Za-z][A-Za-z0-9_]*$")) return;
            host = host?.Trim().TrimStart(':').Split(' ')[0];
            if (!pairs.TryGetValue(column, out var known) || known is null) pairs[column] = host;
        }
        foreach (var site in sites)
        {
            var text = site.Text;
            var insert = Regex.Match(text, $@"INSERT\s+INTO\s+{Regex.Escape(table)}\s*\(([^)]*)\)\s*VALUES\s*\((.*)\)", RegexOptions.IgnoreCase);
            if (insert.Success)
            {
                var columns = insert.Groups[1].Value.Split(',');
                var values = SplitTop(insert.Groups[2].Value);
                for (var i = 0; i < columns.Length; i++)
                    Add(columns[i], i < values.Count && values[i].TrimStart().StartsWith(':') ? values[i] : null);
            }
            var select = Regex.Match(text, @"SELECT\s+(.*?)\s+INTO\s+(.*?)\s+FROM\s+(.*?)(?:\s+WHERE|$)", RegexOptions.IgnoreCase);
            if (select.Success && Regex.IsMatch(select.Groups[3].Value, $@"\b{Regex.Escape(table)}\b", RegexOptions.IgnoreCase)
                && !select.Groups[3].Value.Contains(',') && !Regex.IsMatch(select.Groups[3].Value, @"\bJOIN\b", RegexOptions.IgnoreCase))
            {
                var columns = SplitTop(select.Groups[1].Value);
                var hosts = Regex.Matches(select.Groups[2].Value, @":([A-Z0-9-]+)", RegexOptions.IgnoreCase).Select(m => m.Value).ToList();
                for (var i = 0; i < columns.Count; i++)
                    if (Regex.IsMatch(columns[i].Trim(), @"^[A-Za-z][\w.]*$")) Add(columns[i], i < hosts.Count ? hosts[i] : null);
            }
            if (Regex.IsMatch(text, $@"\b(UPDATE\s+{Regex.Escape(table)}|FROM\s+{Regex.Escape(table)})\b", RegexOptions.IgnoreCase))
                foreach (Match pair in Regex.Matches(text, @"\b([A-Za-z][\w.]*)\s*=\s*(:[A-Z0-9-]+)", RegexOptions.IgnoreCase))
                    Add(pair.Groups[1].Value, pair.Groups[2].Value);
        }
        return pairs.OrderBy(p => p.Key, StringComparer.OrdinalIgnoreCase).Take(60).Select(p =>
            p.Value is null ? $"{p.Key.ToUpperInvariant()} (type unknown)"
            : $"{p.Key.ToUpperInvariant()} ← :{p.Value.ToUpperInvariant()}"
              + (data.TryGetValue(p.Value, out var pic) && pic is not null ? $" ({pic})" : "")).ToList();
    }

    private static List<string> SplitTop(string text)
    {
        var parts = new List<string>();
        var depth = 0;
        var start = 0;
        for (var i = 0; i < text.Length; i++)
        {
            if (text[i] == '(') depth++;
            else if (text[i] == ')') depth--;
            else if (text[i] == ',' && depth == 0)
            {
                parts.Add(text[start..i]);
                start = i + 1;
            }
        }
        parts.Add(text[start..]);
        return parts;
    }
}
