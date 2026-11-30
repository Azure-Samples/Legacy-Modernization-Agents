using System.Text;
using System.Text.Json.Nodes;
using System.Text.RegularExpressions;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Rekt;

// Native CICS statements count as bound only when their recorded syntax, resource bindings and operand proofs agree.
public static partial class RektEvidence
{
    internal static readonly Dictionary<string, string> CicsLocalOperations = new()
    {
        ["Cics_assignContext"] = "ASSIGN", ["Cics_abendContext"] = "ABEND", ["Cics_syncpointContext"] = "SYNCPOINT",
        ["Cics_asktimeContext"] = "ASKTIME", ["Cics_formattimeContext"] = "FORMATTIME",
        ["Cics_handleContext"] = "HANDLE", ["Cics_linkContext"] = "LINK",
        ["Cics_enqContext"] = "ENQ", ["Cics_deqContext"] = "DEQ",
        ["Cics_delayContext"] = "DELAY", ["Cics_getContext"] = "GET", ["Cics_putContext"] = "PUT",
        ["Cics_fetchContext"] = "FETCH", ["Cics_runContext"] = "RUN", ["Cics_xctlContext"] = "XCTL",
        ["Cics_sendContext"] = "SEND", ["Cics_receiveContext"] = "RECEIVE", ["Cics_returnContext"] = "RETURN",
        ["Cics_inquireContext"] = "INQUIRE", ["Cics_set_terminalContext"] = "SET", ["Cics_bifContext"] = "BIF",
        ["Cics_writeqContext"] = "WRITEQ", ["Cics_readqContext"] = "READQ", ["Cics_deleteqContext"] = "DELETEQ",
        ["Cics_defineContext"] = "DEFINE", ["Cics_queryContext"] = "QUERY", ["Cics_updateContext"] = "UPDATE",
        ["Cics_rewindContext"] = "REWIND", ["Cics_startContext"] = "START",
    };

    internal static readonly Dictionary<string, string[]> CicsFileOperations = new()
    {
        ["Cics_readContext"] = ["READ"], ["Cics_readnextContext"] = ["READNEXT", "READPREV"],
        ["Cics_writeContext"] = ["WRITE"], ["Cics_rewriteContext"] = ["REWRITE"], ["Cics_deleteContext"] = ["DELETE"],
        ["Cics_startbrContext"] = ["STARTBR"], ["Cics_endbrContext"] = ["ENDBR"], ["Cics_unlockContext"] = ["UNLOCK"],
    };

    // Keyed VSAM access only; matches the native parser's unsupported file options.
    private static readonly HashSet<string> CicsFileUnsupported =
    [
        "SYSID", "RBA", "RRN", "RBN", "XRBA", "SET", "TOKEN", "MASSINSERT", "REQID",
        "DEBKEY", "DEBREC", "UNCOMMITTED", "CONSISTENT", "REPEATABLE", "REPETABLE",
    ];

    private static readonly Dictionary<string, string> CicsFileServices = new()
    {
        ["READNEXT"] = "browse", ["READPREV"] = "browse", ["STARTBR"] = "browse", ["ENDBR"] = "browse",
        ["WRITE"] = "add", ["REWRITE"] = "update", ["UNLOCK"] = "update", ["DELETE"] = "delete",
    };

    private static readonly HashSet<string> CicsTerminalOperations =
    [
        "Cics_sendContext", "Cics_receiveContext", "Cics_returnContext",
        "Cics_inquireContext", "Cics_set_terminalContext", "Cics_bifContext",
    ];

    private static readonly HashSet<string> PlainSendTail =
    [
        "Cics_send_from_waitContext", "Cics_send_defaultmaxContext", "Cics_send_lu23Context",
        "Cics_send_from_ctlcharContext", "Cics_send_3560_3270Context", "Cics_send_eraseContext",
    ];

    private static List<string> UpperTokens(JsonNode? syntax) =>
        SyntaxNodes(syntax).Where(node => node.ContainsKey("token")).Select(node => PyJson.Str(node["token"])!.ToUpperInvariant()).ToList();

    internal static bool NativeCicsStatementBound(JsonNode? statement)
    {
        var syntax = Get(statement, "syntax");
        if (syntax is not JsonObject || Str(statement, "bindingStatus") != "complete" || Str(statement, "sourceText") is null)
            return false;
        var ruleText = StatementRule(statement);
        if (NativeProducer.IsStarforge ? ruleText is null : !PyJson.PyEquals(Get(syntax, "rule"), Get(statement, "grammarRule")))
            return false;
        var nodes = SyntaxNodes(syntax);
        var tokens = Tokens(nodes);
        if (ruleText == "Cics_returnContext" && tokens.Select(token => token.ToUpperInvariant()).SequenceEqual(["RETURN"]))
            return Str(statement, "operation") == "RETURN" && Items(syntax, "children").Count() == 1
                && Str(statement, "sourceText")!.Trim().ToUpperInvariant() == "RETURN"
                && !PyJson.Truthy(Get(statement, "resourceBindings")) && !PyJson.Truthy(Get(statement, "bindingDiagnostics"));
        if (ruleText is "CicsDfhRespLiteralContext" or "CicsDfhValueLiteralContext")
        {
            var operation = ruleText == "CicsDfhRespLiteralContext" ? "DFHRESP" : "DFHVALUE";
            string[] symbols = operation == "DFHRESP"
                ? ["NORMAL", "INVREQ", "MAPFAIL", "NOTFINISHED", "NOTFND", "ENDFILE", "DUPREC", "DUPKEY", "QIDERR", "ITEMERR"]
                : ["NORMAL", "ABEND", "SECERROR", "UCTRAN", "TRANIDONLY", "NOUCTRAN"];
            return Str(statement, "operation") == operation && tokens.Count == 4
                && tokens[0].ToUpperInvariant() == operation && tokens[1] == "(" && tokens[3] == ")"
                && symbols.Contains(tokens[2].ToUpperInvariant())
                && Full(operation + @"\s*\(\s*" + Regex.Escape(tokens[2]) + @"\s*\)", Str(statement, "sourceText")!.Trim(), true) is not null;
        }
        if (ruleText is not null && (CicsLocalOperations.ContainsKey(ruleText)
                || CicsFileOperations.ContainsKey(ruleText) && Str(statement, "bindingBasis") == "parsed-cics-file-operation"
                || ruleText == "Cics_deleteContext" && Str(statement, "bindingBasis") == "parsed-cics-counter-operation"))
            return NativeCicsLocalBound(statement!, syntax, nodes, tokens);
        if (ruleText != "Cics_writeContext" || Str(statement, "operation") != "WRITE") return false;
        var files = nodes.Where(node => IsRule(node, "Cics_file_nameContext")).ToList();
        if (files.Count != 1 || !nodes.Any(node => IsRule(node, "Cics_write_fileContext"))
            || tokens.Any(token => token.ToUpperInvariant() == "SYSID")
            || Get(statement, "resourceBindings") is not JsonArray { Count: 1 } bindings || bindings[0] is not JsonObject binding)
            return false;
        var fileTokens = Tokens(SyntaxNodes(files[0]));
        if (fileTokens.Count != 4 || fileTokens[0].ToUpperInvariant() is not ("FILE" or "DATASET")
            || fileTokens[1] != "(" || fileTokens[3] != ")")
            return false;
        var operand = fileTokens[2];
        if (operand.Length < 2 || operand[0] is not ('\'' or '"') || operand[^1] != operand[0]) return false;
        var attributes = Get(binding, "attributes");
        return Str(binding, "kind") == "CICS_FILE" && Str(binding, "name") == operand[1..^1]
            && IsAbsolute(Str(binding, "sourcePath")) && Str(binding, "sourceSha256") is { } sha && Full("[0-9a-f]{64}", sha) is not null
            && attributes is JsonObject && Str(attributes, "dsname") is { } dsname && dsname.Trim().Length > 0
            && IsInt(Get(attributes, "recordsize"), out var recordSize) && IsInt(Get(attributes, "keylength"), out var keyLength)
            && 0 <= keyLength && keyLength <= recordSize && recordSize > 0;
    }

    // Command words and option names directly under a CICS command.
    private static List<string> CommandWords(JsonNode syntax)
    {
        var words = new List<string>();
        foreach (var child in Items(syntax, "children"))
            if (Has(child, "token")) words.Add(PyJson.PyStr(Get(child, "token")).ToUpperInvariant());
            else if (NativeProducer.IsStarforge && Str(child, "node") == "CicsOption" && Arr(child, "children") is { Count: > 0 } parts
                     && Str(parts[0], "token") is { } name)
                words.Add(name.ToUpperInvariant());
        return words;
    }

    private static List<string> CicsFileOptions(JsonNode syntax)
    {
        if (NativeProducer.IsStarforge) return CommandWords(syntax);
        string[] parents = ["Cics_write_fileContext", "Cics_delete_fileContext", "Cics_delete_ridfldContext", "Cics_intoContext"];
        var options = new List<string>();
        void Visit(JsonNode node, string? parentRule)
        {
            foreach (var child in Items(node, "children"))
            {
                if (Has(child, "token") && (ReferenceEquals(node, syntax) || parents.Contains(parentRule)))
                    options.Add(PyJson.PyStr(Get(child, "token")).ToUpperInvariant());
                else if (HasRule(child))
                    Visit(child!, RuleOf(child));
            }
        }
        Visit(syntax, RuleOf(syntax));
        return options;
    }

    // TS queue options per verb, each with whether it takes an operand; matches the native parser's table.
    private static readonly Dictionary<string, Dictionary<string, bool>> CicsTsOptions = new()
    {
        ["WRITEQ"] = new()
        {
            ["TS"] = false, ["QUEUE"] = true, ["QNAME"] = true, ["FROM"] = true, ["LENGTH"] = true, ["NUMITEMS"] = true,
            ["ITEM"] = true, ["REWRITE"] = false, ["MAIN"] = false, ["AUXILIARY"] = false, ["NOSUSPEND"] = false,
            ["RESP"] = true, ["RESP2"] = true, ["NOHANDLE"] = false,
        },
        ["READQ"] = new()
        {
            ["TS"] = false, ["QUEUE"] = true, ["QNAME"] = true, ["INTO"] = true, ["SET"] = true, ["LENGTH"] = true,
            ["NUMITEMS"] = true, ["ITEM"] = true, ["NEXT"] = false, ["RESP"] = true, ["RESP2"] = true, ["NOHANDLE"] = false,
        },
        ["DELETEQ"] = new()
        {
            ["TS"] = false, ["QUEUE"] = true, ["QNAME"] = true, ["RESP"] = true, ["RESP2"] = true, ["NOHANDLE"] = false,
        },
    };

    // WRITEQ/READQ/DELETEQ TS on a queue named by a literal or a runtime data item; CICS needs no definition.
    private static bool NativeCicsTsqueueBound(JsonNode syntax, string operation, JsonNode? binding)
    {
        if (!NativeProducer.IsStarforge || !IsRule(syntax, "Cics_" + operation.ToLowerInvariant() + "_tsContext")
            || !CicsTsOptions.TryGetValue(operation, out var allowed))
            return false;
        var words = CommandWords(syntax).Skip(1).ToList();
        if (words.Distinct().Count() != words.Count
            || words.Any(word => !allowed.TryGetValue(word, out var operand) || CicsOperands(syntax, word).Count != (operand ? 1 : 0))
            || operation == "WRITEQ" && (!words.Contains("FROM") || words.Contains("REWRITE") && !words.Contains("ITEM"))
            || operation == "READQ" && words.Count(word => word is "INTO" or "SET") != 1
            || words.Contains("ITEM") && words.Contains("NEXT") || words.Contains("MAIN") && words.Contains("AUXILIARY"))
            return false;
        var names = words.Where(word => word is "QUEUE" or "QNAME").ToList();
        if (names.Count != 1 || Str(binding, "kind") != "CICS_TSQUEUE" || Str(binding, "definitionScope") != "cics-dynamic-storage"
            || !KeysAre(binding, "kind", "name", "definitionScope", "targetResolution"))
            return false;
        var queue = CicsOperands(syntax, names[0])[0];
        var resolution = Get(binding, "targetResolution");
        if (IsLiteralResolution(resolution) && resolution is not null)
            return CicsLiteral(queue, 1, names[0] == "QNAME" ? 16 : 8) is { } literal && Str(binding, "name") == literal;
        var text = SyntaxText(queue);
        return KeysAre(resolution, "kind", "operand") && Str(resolution, "kind") == "runtime-data-item"
            && text.Length > 2 && Str(resolution, "operand") == text[1..^1].ToUpperInvariant() && Str(binding, "name") == Str(resolution, "operand")
            && SyntaxNodes(queue).Any(node => IsRule(node, "VariableNameUsageContext"));
    }

    // Named counter options per verb beyond COUNTER/DCOUNTER, POOL, NOSUSPEND and RESP; matches the native parser.
    private static readonly Dictionary<string, string[]> CicsCounterOptions = new()
    {
        ["DEFINE"] = ["VALUE", "MINIMUM", "MAXIMUM"],
        ["GET"] = ["VALUE", "INCREMENT", "REDUCE", "WRAP", "COMPAREMIN", "COMPAREMAX"],
        ["QUERY"] = ["VALUE", "MINIMUM", "MAXIMUM"],
        ["UPDATE"] = ["VALUE", "COMPAREMIN", "COMPAREMAX"],
        ["REWIND"] = [],
        ["DELETE"] = [],
    };

    // DEFINE/GET/QUERY/UPDATE/REWIND/DELETE COUNTER|DCOUNTER on the named counter server; no CSD definition.
    private static bool NativeCicsCounterBound(JsonNode syntax, string operation, JsonNode? binding)
    {
        if (!NativeProducer.IsStarforge || !IsRule(syntax, "Cics_counterContext") || !CicsCounterOptions.TryGetValue(operation, out var extra))
            return false;
        var words = CommandWords(syntax).Skip(1).ToList();
        string[] common = ["COUNTER", "DCOUNTER", "POOL", "NOSUSPEND", "RESP", "RESP2", "NOHANDLE"];
        var types = words.Where(word => word is "COUNTER" or "DCOUNTER").ToList();
        if (words.Distinct().Count() != words.Count || types.Count != 1
            || words.Any(word => !(common.Contains(word) || extra.Contains(word))
                || CicsOperands(syntax, word).Count != (word is "NOSUSPEND" or "NOHANDLE" or "WRAP" or "REDUCE" ? 0 : 1))
            || operation is "GET" or "UPDATE" && !words.Contains("VALUE")
            || operation == "DEFINE" && words.Contains("MINIMUM") && !words.Contains("VALUE"))
            return false;
        var pool = Get(binding, "pool");
        var pools = CicsOperands(syntax, "POOL");
        var poolBound = pools.Count == 0
            ? PyJson.PyEquals(pool, new JsonObject { ["selection"] = "default" })
            : KeysAre(pool, "selection", "name", "targetResolution") && Str(pool, "selection") == "named"
              && CicsCounterName(pools[0], Get(pool, "targetResolution"), 8) is { } poolName && Str(pool, "name") == poolName;
        return poolBound && Str(binding, "kind") == "CICS_COUNTER" && Str(binding, "counterType") == types[0]
            && Str(binding, "definitionScope") == "cics-named-counter-server"
            && KeysAre(binding, "kind", "name", "counterType", "definitionScope", "pool", "targetResolution")
            && CicsCounterName(CicsOperands(syntax, types[0])[0], Get(binding, "targetResolution"), 16) is { } name
            && Str(binding, "name") == name;
    }

    // A counter or pool name: a literal or read-only constant in IBM's name alphabet, or a runtime data item.
    private static string? CicsCounterName(JsonNode operand, JsonNode? resolution, int maximum)
    {
        if (Str(resolution, "kind") == "runtime-data-item")
        {
            var text = SyntaxText(operand);
            return KeysAre(resolution, "kind", "operand") && text.Length > 2 && Str(resolution, "operand") == text[1..^1].ToUpperInvariant()
                && SyntaxNodes(operand).Any(node => IsRule(node, "VariableNameUsageContext")) ? Str(resolution, "operand") : null;
        }
        var value = CicsConstantOperand(operand, resolution, 1, maximum);
        return value is not null && Full("[A-Z@$#][A-Z0-9@$#_]*", value) is not null ? value : null;
    }

    private static readonly Dictionary<string, bool> CicsStartOptions = new()
    {
        ["TRANSID"] = true, ["INTERVAL"] = true, ["TIME"] = true, ["AFTER"] = false, ["AT"] = false, ["HOURS"] = true,
        ["MINUTES"] = true, ["SECONDS"] = true, ["RESP"] = true, ["RESP2"] = true, ["NOHANDLE"] = false,
    };

    // START TRANSID with an optional INTERVAL, TIME, or AFTER/AT HOURS/MINUTES/SECONDS; no data, terminal or remote options.
    private static bool NativeCicsStartBound(JsonNode syntax, List<JsonNode?> transactions)
    {
        var words = CommandWords(syntax).Skip(1).ToList();
        var relative = words.Contains("AFTER") || words.Contains("AT");
        return NativeProducer.IsStarforge && words.Distinct().Count() == words.Count
            && words.All(word => CicsStartOptions.TryGetValue(word, out var operand) && CicsOperands(syntax, word).Count == (operand ? 1 : 0))
            && words.Count(word => word is "INTERVAL" or "TIME" or "AFTER" or "AT") <= 1
            && relative == words.Any(word => word is "HOURS" or "MINUTES" or "SECONDS")
            && words.Contains("TRANSID") && NativeCicsContinuationBound(syntax, transactions, "interval-start");
    }

    // TD queues CICS supplies in group DFHDCTG; the estate's CSD need not define them.
    private const string CicsTdQueueDocumentation = "https://www.ibm.com/docs/en/cics-ts/6.x?topic=resources-required-tdqueue-definitions";
    internal static readonly HashSet<string> CicsSuppliedTdQueues = ["CESE", "CESO", "CSML", "CSMT", "CSSL"];

    internal static bool CicsSuppliedTdQueueValid(string name, JsonNode? definition) =>
        CicsSuppliedTdQueues.Contains(name)
        && KeysAre(definition, "kind", "platform", "documentation", "supplyingGroup", "purpose", "targetSemantics")
        && Str(definition, "kind") == "cics-supplied-td-queue" && Str(definition, "platform") == "IBM CICS Transaction Server for z/OS"
        && Str(definition, "supplyingGroup") == "DFHDCTG"
        && Items(definition, "documentation").Any(item => PyJson.Str(item) == CicsTdQueueDocumentation)
        && PyJson.Truthy(Get(definition, "purpose")) && PyJson.Truthy(Get(definition, "targetSemantics"));

    // WRITEQ TD QUEUE(name) FROM(area) [LENGTH(n)] to a local fixed-record extrapartition output queue,
    // or to a CICS-supplied queue documented in the configured profile.
    private static bool NativeCicsTdqueueBound(JsonNode syntax, JsonNode? binding)
    {
        var children = Items(syntax, "children").ToList();
        var queues = CicsOperands(syntax, "QUEUE");
        var form = NativeProducer.IsStarforge ? IsRule(syntax, "Cics_writeq_tdContext")
            : children.Count == 2 && IsRule(children[1], "Cics_writeq_tdContext");
        if (!form || queues.Count != 1
            || CicsOperands(syntax, "FROM").Count != 1 || CicsOperands(syntax, "LENGTH").Count > 1
            || CicsOperands(syntax, "SYSID").Count > 0)
            return false;
        var name = CicsConstantOperand(queues[0], Get(binding, "targetResolution"), 1, 4);
        if (Str(binding, "definitionScope") == "cics-supplied")
            return name is not null && Str(binding, "name") == name
                && KeysAre(binding, "kind", "name", "definitionScope", "profileKind", "profileName", "sourcePath", "sourceSha256",
                    "definition", "targetResolution")
                && NativeProfileReference(binding) && CicsSuppliedTdQueueValid(name, Get(binding, "definition"));
        var attributes = Get(binding, "attributes");
        return name is not null && Str(binding, "name") == name
            && KeysAre(binding, "kind", "name", "sourcePath", "sourceSha256", "attributes", "targetResolution")
            && IsAbsolute(Str(binding, "sourcePath")) && IsHex64(Get(binding, "sourceSha256"))
            && KeysAre(attributes, "type", "typefile", "ddname", "recordsize", "recordformat")
            && StrEquals(Get(attributes, "type"), "EXTRA") && StrEquals(Get(attributes, "typefile"), "OUTPUT")
            && StrEquals(Get(attributes, "recordformat"), "FIXED")
            && Full("[A-Z@$#][A-Z0-9@$#]{0,7}", Str(attributes, "ddname")) is not null
            && IsInt(Get(attributes, "recordsize"), out var size) && size > 0;
    }

    private static bool NativeCicsFileBound(JsonNode syntax, string operation, JsonNode? binding)
    {
        var names = SyntaxNodes(syntax).Where(node => IsRule(node, "Cics_file_nameContext")).ToList();
        var options = CicsFileOptions(syntax);
        if (names.Count != 1 || Items(names[0], "children").Count() != 2
            || !IsRule(Arr(names[0], "children")![1], "Cics_nameContext")
            || options.Any(CicsFileUnsupported.Contains)
            || !NativeProducer.IsStarforge && IsRule(syntax, "Cics_deleteContext") && Items(syntax, "children").Count() != 2)
            return false;
        // A generic key search compares the leading KEYLENGTH bytes of RIDFLD; Starforge records both options.
        if (options.Contains("GENERIC") && !(NativeProducer.IsStarforge && operation is "READ" or "STARTBR" or "DELETE"
                && CicsOperands(syntax, "KEYLENGTH").Count == 1 && CicsOperands(syntax, "RIDFLD").Count == 1))
            return false;
        var name = CicsConstantOperand(Arr(names[0], "children")![1], Get(binding, "targetResolution"), 1, 8);
        var attributes = Get(binding, "attributes") as JsonObject;
        if (name is null || Str(binding, "kind") != "CICS_FILE" || Str(binding, "name") != name
            || !IsAbsolute(Str(binding, "sourcePath")) || !IsHex64(Get(binding, "sourceSha256"))
            || attributes is null || Str(attributes, "dsname") is not { } dsname || dsname.Trim().Length == 0
            || !IsInt(Get(attributes, "recordsize"), out var recordSize) || !IsInt(Get(attributes, "keylength"), out var keyLength)
            || !(0 <= keyLength && keyLength <= recordSize && recordSize > 0))
            return false;
        if (!attributes.ContainsKey("services"))
            return KeysAre(attributes, "dsname", "recordsize", "keylength") && !Has(binding, "datasetDefinitions");
        var services = attributes["services"];
        var sources = Get(binding, "datasetDefinitions");
        var service = operation == "READ" ? options.Contains("UPDATE") ? "update" : "read" : CicsFileServices[operation];
        var path = Str(attributes, "accessPath");
        if (!KeysAre(attributes, "dsname", "organization", "accessPath", "recordsize", "keylength", "keyOffset",
                "uniqueKeys", "services", "lengthProvenance")
            || !StrEquals(attributes["organization"], "KSDS") || !StrEquals(attributes["lengthProvenance"], "idcams-define")
            || !KeysAre(services, "add", "browse", "delete", "read", "update")
            || !((JsonObject)services!).All(pair => PyJson.Str(pair.Value) is "YES" or "NO") || !StrEquals(services![service], "YES")
            || !IsInt(attributes["keyOffset"], out var keyOffset) || !PyJson.IsBool(attributes["uniqueKeys"])
            || keyOffset + keyLength > recordSize
            || path is not ("base-cluster" or "alternate-index-path")
            || sources is not JsonArray { Count: > 0 } list)
            return false;
        foreach (var source in list)
        {
            if (!KeysAre(source, "type", "name", "sourcePath", "sourceSha256", "command")
                || Str(source, "type") is not ("CLUSTER" or "ALTERNATEINDEX" or "PATH") || !IsAbsolute(Str(source, "sourcePath"))
                || !IsHex64(Get(source, "sourceSha256")) || Str(source, "command") is not { } command)
                return false;
            var type = Str(source, "type")!;
            if (Start(@"DEFINE\s+(?:" + (type == "ALTERNATEINDEX" ? "AIX|" : "") + type + @")\s*\(\s*NAME\s*\("
                    + Regex.Escape(PyJson.PyStr(Get(source, "name"))) + @"\)", command, true) is null)
                return false;
        }
        var types = list.Select(source => Str(source, "type")!).ToHashSet();
        return types.SetEquals(path == "base-cluster" ? ["CLUSTER"] : ["CLUSTER", "ALTERNATEINDEX", "PATH"])
            && list.Any(source => Str(source, "type") == (path == "base-cluster" ? "CLUSTER" : "PATH")
                && PyJson.PyEquals(Get(source, "name"), attributes["dsname"]));
    }

    internal static List<JsonNode> CicsOperands(JsonNode? syntax, string option)
    {
        var operands = new List<JsonNode>();
        foreach (var node in SyntaxNodes(syntax))
        {
            var children = Items(node, "children").ToList();
            for (var index = 1; index < children.Count; index++)
            {
                if ((Str(children[index - 1], "token") ?? "").ToUpperInvariant() != option || !HasRule(children[index])) continue;
                operands.Add(option == "MAP" && IsRule(children[index], "Cics_receive_mapContext")
                    ? Arr(children[index], "children")![0]! : children[index]!);
            }
        }
        return operands;
    }

    // Ordered distinct program names a PROGRAM operand can denote, or null.
    internal static List<string>? CicsProgramTargets(JsonNode? operand, JsonNode? resolution, int minimum, int maximum)
    {
        var value = CicsConstantOperand(operand, resolution, minimum, maximum);
        if (value is not null) return [value];
        var values = CicsTableOperand(operand, resolution, minimum, maximum) is { Count: > 0 } table ? table
            : CicsReachingOperand(operand, resolution, minimum, maximum) is { Count: > 0 } reaching ? reaching
            : CicsSlotOperand(operand, resolution, minimum, maximum);
        return values is { Count: > 0 } ? values.Where(item => !string.IsNullOrEmpty(item)).Select(item => item!).Distinct().ToList() : null;
    }

    private static bool CicsProgramTargetsBound(JsonNode syntax, List<JsonNode?> programs, string effect)
    {
        var operands = CicsOperands(syntax, "PROGRAM");
        if (operands.Count != 1 || programs.Count == 0
            || programs.Any(binding => !PyJson.PyEquals(Get(binding, "targetResolution"), Get(programs[0], "targetResolution"))))
            return false;
        var proof = Get(programs[0], "targetResolution");
        var targets = proof is JsonObject && (effect == "transfer-control"
                || Str(proof, "kind") is not ("structured-reaching-assignments" or "flow-insensitive-slot-writes" or "closed-world-commarea-slot"))
            ? CicsProgramTargets(operands[0], proof, 1, 8) : null;
        return targets is not null && programs.Select(binding => Get(binding, "name")).Count() == targets.Count
            && programs.Select(binding => Get(binding, "name")).Zip(targets).All(pair => StrEquals(pair.First, pair.Second))
            && programs.All(binding => Str(binding, "controlEffect") == effect
                && CicsProgramAttributesValid(Get(binding, "attributes"))
                && new[] { "sourcePath", "programSourcePath" }.All(key => IsAbsolute(Str(binding, key)))
                && new[] { "sourceSha256", "programSourceSha256" }.All(key => Full("[0-9a-f]{64}", Str(binding, key)) is not null));
    }

    // SEND FROM(area) LENGTH|FLENGTH(n) [WAIT] [ERASE] [RESP/NOHANDLE]: a raw write to the principal facility.
    private static bool CicsPlainSend(JsonNode syntax)
    {
        if (NativeProducer.IsStarforge) return NativeProducer.PlainSend(CommandWords(syntax));
        static bool Tail(JsonNode? node)
        {
            if (IsRule(node, "Cics_handle_responseContext")) return true;
            if (Has(node, "token")) return PyJson.PyStr(Get(node, "token")).ToUpperInvariant() is "WAIT" or "ERASE";
            return RuleOf(node) is { } rule && PlainSendTail.Contains(rule)
                && (rule != "Cics_send_eraseContext" || Items(node, "children").Count() == 1)
                && Items(node, "children").All(Tail);
        }
        var children = Items(syntax, "children").ToList();
        var group = children.Count == 2 ? children[1] : null;
        var parts = IsRule(group, "Cics_send_groupContext") ? Items(group, "children").ToList() : [];
        return parts.Count == 2 && IsRule(parts[0], "Cics_send_fromContext") && Tail(parts[1]);
    }

    // RECEIVE without MAP under Starforge: the option words and each option's operand count.
    private static bool CicsPlainReceive(JsonNode syntax)
    {
        var words = CommandWords(syntax);
        return NativeProducer.PlainReceive(words)
            && words.Skip(1).All(word => CicsOperands(syntax, word).Count == (NativeProducer.PlainReceiveOptions[word] ? 1 : 0));
    }

    private static bool CicsTerminalVariant(JsonNode syntax)
    {
        var nodes = SyntaxNodes(syntax);
        var rules = nodes.SelectMany(Rules).ToHashSet();
        var tokens = UpperTokens(syntax);
        var supported = RuleOf(syntax) switch
        {
            "Cics_sendContext" => rules.Overlaps(["Cics_send_control_minContext", "Cics_send_map_minContext", "Cics_send_text_stdContext"])
                || CicsPlainSend(syntax),
            "Cics_receiveContext" => rules.Contains("Cics_receive_mapContext") && !rules.Contains("Cics_receive_mappingdevContext")
                && CicsOperands(syntax, "INPARTN").Count == 0
                || NativeProducer.IsStarforge && CicsPlainReceive(syntax),
            "Cics_returnContext" => !rules.Contains("Cics_return_inputmsgContext") && !tokens.Any(token => token is "CHANNEL" or "ENDACTIVITY"),
            "Cics_inquireContext" => rules.Contains("Cics_inquire_programContext") && CicsOperands(syntax, "PROGRAM").Count == 1
                || rules.Contains("Cics_inquire_terminalContext")
                || rules.Contains("Cics_inquire_associationContext") && CicsOperands(syntax, "ASSOCIATION").Count == 1,
            "Cics_set_terminalContext" => true,
            "Cics_bifContext" => rules.Contains("Cics_bif_deeditContext") && CicsOperands(syntax, "FIELD").Count == 1,
            _ => false,
        };
        return supported && new[]
        {
            "TRANSID", "MAP", "MAPSET", "TERMINAL", "UCTRANST", "COMMAREA", "LENGTH", "FROM", "INTO", "FIELD", "RESP", "RESP2",
            "PROGRAM", "ASSOCIATION", "ODAPPLID", "ODUSERID", "ODFACILNAME", "ODNETWORKID", "ODFACILTYPE",
        }.All(option => CicsOperands(syntax, option).Count <= 1);
    }

    internal static string CicsCompact(string text) =>
        string.Concat(Rx("""'(?:''|[^'])*'|"(?:""|[^"])*"|\S""").Matches(text).Select(match => match.Value)).ToUpperInvariant();

    private static bool NativeCicsMapBound(JsonNode syntax, JsonNode? binding)
    {
        var maps = CicsOperands(syntax, "MAP");
        var mapsets = CicsOperands(syntax, "MAPSET");
        if (maps.Count != 1 || mapsets.Count > 1) return false;
        var resolution = Get(binding, "targetResolution");
        if (resolution is not null && !(mapsets.Count > 0 ? KeysAre(resolution, "map", "mapset") : KeysAre(resolution, "map")))
            return false;
        string? Screen(JsonNode operand, JsonNode? proof)
        {
            var value = CicsConstantOperand(operand, proof, 1, 7);
            if (value is null && Str(proof, "kind") == "structured-reaching-assignments")
            {
                // One SEND names one screen: only a reaching proof with a single possible name binds it.
                var reaching = IsRule(syntax, "Cics_sendContext") ? CicsReachingOperand(operand, proof, 1, 7) : null;
                value = reaching is { Count: 1 } ? reaching[0] : null;
            }
            return value;
        }
        var name = Screen(maps[0], Get(resolution, "map"));
        var mapset = mapsets.Count > 0 ? Screen(mapsets[0], Get(resolution, "mapset")) : name;
        var definition = Has(binding, "definition") ? Get(binding, "definition") : new JsonObject();
        string[] modes = IsRule(syntax, "Cics_receiveContext") ? ["IN", "INOUT"] : ["OUT", "INOUT"];
        return name is not null && mapset is not null && Str(binding, "kind") == "CICS_MAP"
            && StrEquals(Get(binding, "name"), name) && StrEquals(Get(binding, "mapset"), mapset)
            && definition is JsonObject && StrEquals(Get(definition, "name"), name) && StrEquals(Get(definition, "mapset"), mapset)
            && modes.Contains(Str(definition, "mode"))
            && new[] { "sourcePath", "layoutPath", "outputPath" }.All(key => IsAbsolute(Str(binding, key)))
            && new[] { "sourceSha256", "layoutSha256", "outputSha256" }.All(key => IsHex64(Get(binding, key)));
    }

    private static bool NativeCicsContinuationBound(JsonNode syntax, List<JsonNode?> transactions, string effect = "transaction-continuation")
    {
        var operands = CicsOperands(syntax, "TRANSID");
        if (operands.Count == 0) return transactions.Count == 0;
        if (operands.Count != 1 || transactions.Count != 1) return false;
        var transaction = transactions[0];
        var name = Get(transaction, "targetResolution") is JsonObject proof ? CicsConstantOperand(operands[0], proof, 4, 4) : null;
        var attributes = Has(transaction, "attributes") ? Get(transaction, "attributes") : new JsonObject();
        var program = Has(transaction, "programBinding") ? Get(transaction, "programBinding") : new JsonObject();
        return name is not null && StrEquals(Get(transaction, "name"), name)
            && Str(transaction, "controlEffect") == effect
            && CicsTransactionAttributesValid(attributes)
            && program is JsonObject && Str(program, "kind") == "CICS_PROGRAM"
            && PyJson.PyEquals(Get(program, "name"), Get(attributes, "program"))
            && CicsProgramAttributesValid(Get(program, "attributes"))
            && IsAbsolute(Str(transaction, "sourcePath")) && IsAbsolute(Str(program, "sourcePath"))
            && IsHex64(Get(transaction, "sourceSha256")) && IsHex64(Get(program, "sourceSha256"))
            && IsAbsolute(Str(program, "programSourcePath")) && IsHex64(Get(program, "programSourceSha256"));
    }

    private static string? EntryName(JsonNode? syntax, string? none)
    {
        var entries = SyntaxNodes(syntax).Where(node => IsRule(node, "EntryNameContext")).ToList();
        return entries.Count == 1 ? SyntaxText(entries[0]).ToUpperInvariant() : entries.Count == 0 ? none : null;
    }

    private static List<string> FirstTokens(JsonArray path) =>
        path.Select(item => SyntaxNodes(item).Select(node => Str(node, "token")).FirstOrDefault(token => token is not null) ?? "").ToList();

    private static bool LevelsValid(List<string> levels) =>
        levels.All(level => PyCompat.IsDigits(level) && int.TryParse(level, out var value) && value is >= 1 and <= 49)
        && levels.Zip(levels.Skip(1)).All(pair => int.Parse(pair.First) < int.Parse(pair.Second));

    internal static bool NativeCicsDataBound(JsonNode? binding, JsonNode? reference)
    {
        var tokens = UpperTokens(reference);
        // LENGTH OF is a special register over the named item; LENGTH is reserved, never a data name.
        if (tokens.Count > 2 && tokens[0] == "LENGTH" && tokens[1] == "OF") tokens = tokens[2..];
        if (tokens.Count == 4 && tokens[1] == "(" && tokens[3] == ")") return NativeCicsSubscriptedBound(binding, tokens);
        if (tokens.Count == 0 || tokens.Count % 2 == 0
            || tokens.Select((token, index) => index % 2 == 0 ? Full("[A-Z][A-Z0-9_-]*", token) is null : token is not ("OF" or "IN")).Any(bad => bad))
            return false;
        var names = tokens.Where((_, index) => index % 2 == 0).ToList();
        var definition = Get(binding, "definitionSyntax");
        if (EntryName(definition, "FILLER") != names[0]) return false;
        if (names.Count == 1) return true;
        if (Get(binding, "qualificationPath") is not JsonArray { Count: >= 2 } path || !PyJson.PyEquals(path[^1], definition)
            || path.Any(item => item is not JsonObject || !IsRule(item, "DataDescriptionEntryFormat1Context") || SyntaxNodes(item).Count == 0))
            return false;
        if (!LevelsValid(FirstTokens(path))
            || path.Take(path.Count - 1).Any(item => SyntaxNodes(item).Any(node => IsRule(node, "DataPictureClauseContext"))))
            return false;
        var ancestors = path.Take(path.Count - 1).Reverse().Select(item => EntryName(item, "FILLER")).ToList();
        var cursor = 0;
        foreach (var qualifier in names.Skip(1))
        {
            while (cursor < ancestors.Count && ancestors[cursor] != qualifier) cursor++;
            if (cursor >= ancestors.Count) return false;
            cursor++;
        }
        return true;
    }

    // NAME(SUBSCRIPT): NAME sits under exactly one OCCURS entry; an identifier subscript is a declared item.
    private static bool NativeCicsSubscriptedBound(JsonNode? binding, List<string> tokens)
    {
        var definition = Get(binding, "definitionSyntax");
        if (Full("[A-Z][A-Z0-9_-]*", tokens[0]) is null || Full("[A-Z][A-Z0-9_-]*|[1-9][0-9]{0,3}", tokens[2]) is null
            || EntryName(definition, null) != tokens[0] || Get(binding, "qualificationPath") is not JsonArray { Count: > 0 } path
            || !PyJson.PyEquals(path[^1], definition)
            || path.Any(item => item is not JsonObject || !IsRule(item, "DataDescriptionEntryFormat1Context"))
            || path.Count(item => SyntaxNodes(item).Any(node => IsRule(node, "DataOccursClauseContext"))) != 1)
            return false;
        var levels = FirstTokens(path);
        if (!LevelsValid(levels) || int.Parse(levels[0]) != 1) return false;
        if (PyCompat.IsDigits(tokens[2])) return !Has(binding, "subscriptSyntax");
        var subscript = Get(binding, "subscriptSyntax");
        return RuleOf(subscript) is "DataDescriptionEntryFormat1Context" or "DataDescriptionEntryFormat1Level77Context"
            && EntryName(subscript, null) == tokens[2];
    }
}
