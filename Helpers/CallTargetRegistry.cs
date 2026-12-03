// Decides who declares the interface for a called program, and what it looks like.
//
// The converter prompt asked each program to "generate a service interface (e.g. IDateService)"
// for every CALL it makes, and specified neither the name nor the shape. Seven programs calling
// the same module produced seven declarations of IOrdmainService — and the three examined declared
// three different methods on it: ExecuteAsync, ReportAsync and ErrorCodemeldAsync. While every
// program had its own package that merely duplicated; once a service shares one namespace it does
// not compile.
//
// A COBOL program has one entry point, so its interface has one method. Naming both, and naming a
// single program responsible for declaring it, removes the thing the callers were disagreeing
// about rather than asking them to agree.

namespace CobolToQuarkusMigration.Helpers;

using System.Text;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;

/// <summary>
/// One area the called program receives, in USING order. <see cref="TypeName"/> is the copybook type
/// its LINKAGE record copies, or <c>null</c> when the record is written out in the program itself.
/// </summary>
public sealed record CallParameter(string CobolName, string Name, string? TypeName);

public sealed record CallTargetContract(
    string Target,
    string InterfaceName,
    string MethodName,
    string DeclaredBy,
    IReadOnlyList<string> Callers)
{
    /// <summary>Known only when the called program is in the source; empty otherwise.</summary>
    public IReadOnlyList<CallParameter> Parameters { get; init; } = [];

    /// <summary>True when <paramref name="program"/> is the one that must declare the interface.</summary>
    public bool IsDeclaredBy(string program, bool isCopybook = false) =>
        isCopybook == DeclaredByCopybook
        && string.Equals(DeclaredBy, program, StringComparison.OrdinalIgnoreCase);

    // A program and a copybook may share a stem (INQACCS.cbl copying INQACCS.cpy), so callers
    // and the declarer are identified by kind as well as name.
    internal bool DeclaredByCopybook { get; init; }
    internal IReadOnlySet<string> CallerPrograms { get; init; } = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
    internal IReadOnlySet<string> CallerCopybooks { get; init; } = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

    internal bool IsCalledBy(string stem, bool isCopybook) =>
        (isCopybook ? CallerCopybooks : CallerPrograms).Contains(stem);
}

public sealed class CallTargetRegistry
{
    public const string EntryPointMethod = "ExecuteAsync";

    // CALL 'NAME' and CALL NAME both occur; a CALL through a data name cannot be resolved
    // statically and is left alone.
    private static readonly Regex CallDirective = new(
        @"\bCALL\s+['""]([A-Za-z][A-Za-z0-9_-]*)['""]",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    // EXEC CICS LINK runs another program and returns, so it is a call like CALL. PROGRAM may name
    // the program as a literal or through a data name; the data name is resolved by its VALUE clause.
    // One that is only set at run time cannot be resolved and is left alone.
    private static readonly Regex CicsLink = new(
        @"\bEXEC\s+CICS\s+LINK\b(?<options>.*?)\bEND-EXEC\b", RegexOptions.IgnoreCase | RegexOptions.Singleline | RegexOptions.Compiled);

    private static readonly Regex LinkProgram = new(
        @"\bPROGRAM\s*\(\s*(?:['""](?<literal>[A-Za-z][A-Za-z0-9_-]*)\s*['""]|(?<data>[A-Za-z][A-Za-z0-9-]*))\s*\)",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    private readonly Dictionary<string, CallTargetContract> _byTarget =
        new(StringComparer.OrdinalIgnoreCase);

    public IReadOnlyCollection<CallTargetContract> Contracts => _byTarget.Values;

    private readonly HashSet<string> _programStems = new(StringComparer.OrdinalIgnoreCase);
    private readonly HashSet<string> _copybookStems = new(StringComparer.OrdinalIgnoreCase);

    /// <summary>Source files that could not be read, so their CALL statements were not seen.</summary>
    public int UnreadableSources { get; private set; }

    public static CallTargetRegistry Build(string sourceFolder)
    {
        var registry = new CallTargetRegistry();
        if (!Directory.Exists(sourceFolder)) return registry;

        // Programs are what a CALL can name; copybooks are read as callers only. A copybook
        // containing a CALL becomes a converted file that would otherwise invent its own
        // interface for the callee, which is where most of the duplicate service interfaces in
        // the measured output came from.
        var programs = Read(ConversionSourceScope.Filter(SourceTypeRegistry.EnumerateProgramFiles(sourceFolder)), registry);
        var copybooks = Read(ConversionSourceScope.Filter(SourceTypeRegistry.EnumerateCopybookFiles(sourceFolder)), registry);
        registry._programStems.UnionWith(programs.Keys);
        registry._copybookStems.UnionWith(copybooks.Keys);

        // Every (callee, caller) pair the source states, grouped by callee. Programs and copybooks
        // are kept apart because they can share a stem; merging them by name threw, and took the
        // contracts for every program with it. A file calling itself is dropped: recursion needs
        // no interface, and handing a program one for itself would have it declare and inject a
        // service that is already the class being written.
        var programCallers = CallersByTarget(programs);
        var copybookCallers = CallersByTarget(copybooks);
        var empty = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

        // The called program knows its own contract, so it declares it. When the target is not in
        // this source drop there is no such program, and the first caller in a stable order is
        // made responsible — an arbitrary choice, but the same arbitrary choice on every run and
        // for every caller, which is what stops the duplicate. Programs come before copybooks.
        var recordTypes = RecordTypes(copybooks);
        var contracts = programCallers.Keys
            .Union(copybookCallers.Keys, StringComparer.OrdinalIgnoreCase)
            .Select(target =>
            {
                var byPrograms = programCallers.GetValueOrDefault(target) ?? empty;
                var byCopybooks = copybookCallers.GetValueOrDefault(target) ?? empty;
                var orderedPrograms = byPrograms.OrderBy(c => c, StringComparer.OrdinalIgnoreCase).ToList();
                var orderedCopybooks = byCopybooks.OrderBy(c => c, StringComparer.OrdinalIgnoreCase).ToList();
                var targetInSource = programs.ContainsKey(target);
                var declaredByCopybook = !targetInSource && orderedPrograms.Count == 0;
                var declaredBy = targetInSource ? target
                    : declaredByCopybook ? orderedCopybooks[0] : orderedPrograms[0];

                return new CallTargetContract(
                    Target: target,
                    InterfaceName: "I" + ToPascalCase(target) + "Service",
                    MethodName: EntryPointMethod,
                    DeclaredBy: declaredBy,
                    Callers: orderedPrograms.Union(orderedCopybooks, StringComparer.OrdinalIgnoreCase)
                        .OrderBy(c => c, StringComparer.OrdinalIgnoreCase).ToList())
                {
                    DeclaredByCopybook = declaredByCopybook,
                    CallerPrograms = byPrograms,
                    CallerCopybooks = byCopybooks,
                    Parameters = programs.TryGetValue(target, out var source)
                        ? TypedByCallers(UsingParameters(source, recordTypes), target,
                            orderedPrograms.Select(c => programs[c]), recordTypes)
                        : AgreedCallSiteParameters(
                            target,
                            orderedPrograms.Select(c => programs[c]).Concat(orderedCopybooks.Select(c => copybooks[c])),
                            recordTypes),
                };
            });

        foreach (var contract in contracts)
            registry._byTarget[contract.Target] = contract;

        return registry;
    }

    private static IReadOnlyList<CallParameter> TypedByCallers(
        IReadOnlyList<CallParameter> parameters, string target, IEnumerable<string> callerTexts,
        IReadOnlyDictionary<string, string> recordTypes)
    {
        if (parameters.Count != 1 || parameters[0].TypeName is not null
            || !parameters[0].CobolName.Equals("DFHCOMMAREA", StringComparison.OrdinalIgnoreCase))
            return parameters;
        var type = AgreedLinkCommareaType(target, callerTexts, recordTypes);
        return type is null ? parameters : [parameters[0] with { TypeName = type }];
    }

    private static readonly Regex ProcedureDivision = new(
        @"\bPROCEDURE\s+DIVISION\s*\.", RegexOptions.IgnoreCase | RegexOptions.Compiled);

    private static readonly Regex CommareaRecord = new(
        @"(?:^|\s)01\s+DFHCOMMAREA\b", RegexOptions.IgnoreCase | RegexOptions.Compiled);

    private static readonly Regex ProcedureUsing = new(
        @"\bPROCEDURE\s+DIVISION\s+USING\s+(?<args>[^.]*)\.", RegexOptions.IgnoreCase | RegexOptions.Compiled);

    private static readonly Regex LinkageRecord = new(
        @"(?:^|\s)01\s+(?<name>[A-Za-z0-9][A-Za-z0-9-]*)\s*\.(?<body>.*?)(?=\s(?:01|77)\s+[A-Za-z0-9]|\s[A-Za-z0-9-]+\s+SECTION\s*\.|\sPROCEDURE\s+DIVISION\b|\z)",
        RegexOptions.IgnoreCase | RegexOptions.Singleline | RegexOptions.Compiled);

    private static readonly Regex OnlyACopy = new(
        @"^\s*COPY\s+[""']?(?<copybook>[A-Za-z0-9][A-Za-z0-9_-]*)[""']?[^.]*\.\s*$",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    private static readonly Regex LinkageCopy = new(
        @"\bCOPY\s+[""']?(?<copybook>[A-Za-z0-9][A-Za-z0-9_-]*)[""']?\s*\.",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    private static readonly Regex CopyRenamingRecord = new(
        @"\bCOPY\s+[""']?(?<copybook>[A-Za-z0-9][A-Za-z0-9_-]*)[""']?\s+REPLACING\s+[A-Za-z0-9][A-Za-z0-9-]*\s+BY\s+(?<name>[A-Za-z0-9][A-Za-z0-9-]*)\s*\.",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    /// <summary>
    /// The entry point's parameters: the USING list, each typed by the copybook its LINKAGE record
    /// consists of. Callers and callee both read them from here, so neither invents a signature.
    /// </summary>
    public static IReadOnlyList<CallParameter> UsingParameters(
        string programText, IReadOnlyDictionary<string, string>? recordTypes = null)
    {
        var code = CodeArea(programText);
        var procedure = ProcedureUsing.Match(code);
        // A CICS program reaches its COMMAREA as DFHCOMMAREA without naming it in USING.
        var implicitCommarea = !procedure.Success ? ProcedureDivision.Match(code) : null;
        if (!procedure.Success && implicitCommarea is not { Success: true }) return [];
        var procedureIndex = procedure.Success ? procedure.Index : implicitCommarea!.Index;

        var linkageStart = code.IndexOf("LINKAGE SECTION", StringComparison.OrdinalIgnoreCase);
        var linkage = linkageStart < 0 || linkageStart > procedureIndex ? "" : code[linkageStart..procedureIndex];
        if (!procedure.Success && !CommareaRecord.IsMatch(linkage)) return [];
        var records = RecordsThatAreOnlyACopy(linkage);
        // COPY X REPLACING <record> BY <parameter> makes the copybook's record the parameter.
        foreach (Match renamed in CopyRenamingRecord.Matches(linkage))
            records.TryAdd(renamed.Groups["name"].Value, ToPascalCase(renamed.Groups["copybook"].Value));

        // A bare COPY X in LINKAGE whose copybook starts with 01 <record> makes that record the parameter.
        if (recordTypes is not null)
        {
            var copied = LinkageCopy.Matches(linkage).Select(m => ToPascalCase(m.Groups["copybook"].Value))
                .ToHashSet(StringComparer.OrdinalIgnoreCase);
            foreach (var (record, type) in recordTypes)
                if (copied.Contains(type)) records.TryAdd(record, type);
        }

        var arguments = procedure.Success ? Arguments(procedure.Groups["args"].Value) : ["DFHCOMMAREA"];
        return arguments
            .Select(a => Parameter(a, records.GetValueOrDefault(a)))
            .ToList();
    }

    private static readonly Regex FirstRecord = new(
        @"^\s*01\s+(?<name>[A-Za-z0-9][A-Za-z0-9-]*)", RegexOptions.IgnoreCase | RegexOptions.Compiled);

    private static readonly HashSet<string> EndOfCallArguments = new(StringComparer.OrdinalIgnoreCase)
    {
        "END-CALL", "ON", "NOT", "RETURNING", "MOVE", "IF", "PERFORM", "EVALUATE", "CALL", "DISPLAY",
        "COMPUTE", "ADD", "SUBTRACT", "MULTIPLY", "DIVIDE", "SET", "INITIALIZE", "GO", "GOBACK", "EXIT",
        "CONTINUE", "STRING", "UNSTRING", "READ", "WRITE", "OPEN", "CLOSE", "ELSE", "END-IF", "WHEN",
        "END-EVALUATE", "EXEC", "INSPECT", "ACCEPT", "STOP",
    };

    // A copybook whose first entry is an 01 record gives that record its type wherever it is copied.
    private static Dictionary<string, string> RecordTypes(IReadOnlyDictionary<string, string> copybooks)
    {
        var types = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        foreach (var (stem, text) in copybooks)
        {
            var first = CodeArea(text).TrimStart();
            var record = FirstRecord.Match(first);
            if (record.Success)
                types.TryAdd(record.Groups["name"].Value, ToPascalCase(stem));
        }
        return types;
    }

    // A callee outside the source drop states no signature, but its callers do. Asserted only when every
    // argument is a copybook record and all calls agree; a caller's own field could be of any type.
    private static IReadOnlyList<CallParameter> AgreedCallSiteParameters(
        string target, IEnumerable<string> callerTexts, IReadOnlyDictionary<string, string> recordTypes)
    {
        var callTo = new Regex(@"\bCALL\s+['""]" + Regex.Escape(target) + @"['""]\s+USING\s+(?<args>[^.]*)",
            RegexOptions.IgnoreCase);
        List<CallParameter>? agreed = null;
        foreach (var text in callerTexts)
        {
            var code = CodeArea(text);
            var local = RecordsThatAreOnlyACopy(code);
            foreach (Match call in callTo.Matches(code))
            {
                var site = Arguments(call.Groups["args"].Value)
                    .Select(a => Parameter(a, local.GetValueOrDefault(a) ?? recordTypes.GetValueOrDefault(a)))
                    .ToList();
                if (site.Count == 0 || site.Any(p => p.TypeName is null)) return [];
                if (agreed is null) agreed = site;
                else if (!agreed.Select(p => p.TypeName).SequenceEqual(site.Select(p => p.TypeName)))
                    return [];
            }
        }
        return agreed ?? [];
    }

    private static Dictionary<string, string> RecordsThatAreOnlyACopy(string code)
    {
        var records = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        foreach (Match record in LinkageRecord.Matches(code))
        {
            var copy = OnlyACopy.Match(record.Groups["body"].Value);
            if (copy.Success) records.TryAdd(record.Groups["name"].Value, ToPascalCase(copy.Groups["copybook"].Value));
        }
        return records;
    }

    private static IEnumerable<string> Arguments(string clause) => clause
        .Split((char[]?)null, StringSplitOptions.RemoveEmptyEntries)
        .TakeWhile(a => !EndOfCallArguments.Contains(a))
        .Where(a => !a.Equals("BY", StringComparison.OrdinalIgnoreCase)
                    && !a.Equals("REFERENCE", StringComparison.OrdinalIgnoreCase)
                    && !a.Equals("CONTENT", StringComparison.OrdinalIgnoreCase)
                    && !a.Equals("VALUE", StringComparison.OrdinalIgnoreCase));

    private static CallParameter Parameter(string cobolName, string? typeName)
    {
        var pascal = ToPascalCase(cobolName);
        return new CallParameter(cobolName, char.ToLowerInvariant(pascal[0]) + pascal[1..], typeName);
    }

    private static string CodeArea(string text) => string.Join(' ', StripComments(text).Split('\n')
        .Select(l => l.TrimEnd('\r'))
        .Select(l => !l.Take(6).All(c => char.IsDigit(c) || c == ' ') ? l
            : l.Length > 7 ? l[7..Math.Min(l.Length, 72)]
            : ""));

    // With the signature known, the interface is written with the build scaffolding rather than by a
    // model: models told only to reference an interface were observed declaring it with another shape,
    // and a Java program told to declare one could only nest it in its own class, out of its callers' reach.
    public static bool IsGenerated(CallTargetContract contract, string targetLanguage) =>
        contract.Parameters.Count > 0;

    public IReadOnlyList<CallTargetContract> GeneratedInterfaces(string targetLanguage) => _byTarget.Values
        .Where(c => IsGenerated(c, targetLanguage))
        .OrderBy(c => c.InterfaceName, StringComparer.Ordinal)
        .ToList();

    /// <summary>One Java source per generated interface, keyed by file name (Java allows one public type per file).</summary>
    public IReadOnlyDictionary<string, string> RenderJavaInterfaces(string sharedPackage,
        IReadOnlyCollection<CicsRuntimeService>? cicsRuntime = null)
    {
        var files = GeneratedInterfaces("Java").ToDictionary(
            contract => contract.InterfaceName + ".java",
            contract =>
                "// Generated from the COBOL: the entry point of " + contract.Target + ".\n" +
                "// Regenerated with the build scaffolding; declarations of this name elsewhere are removed.\n" +
                $"package {sharedPackage};\n\n" +
                $"public interface {contract.InterfaceName} {{\n" +
                $"    {Signature(contract, "Java")};\n" +
                "}\n",
            StringComparer.Ordinal);
        // Assisted runs add one boundary interface per program with platform operations of unknown behaviour.
        foreach (var boundary in AssistedConversionScope.Boundaries())
            files[boundary.InterfaceName + ".java"] = boundary.RenderJava(sharedPackage);
        foreach (var (file, content) in CicsRuntimeServices.RenderJava(sharedPackage, cicsRuntime))
            files[file] = content;
        return files;
    }

    public IReadOnlyList<string> GeneratedInterfaceNames(string targetLanguage,
        IReadOnlyCollection<CicsRuntimeService>? cicsRuntime = null) => GeneratedInterfaces(targetLanguage)
        .Select(c => c.InterfaceName).Concat(AssistedConversionScope.Boundaries().Select(b => b.InterfaceName))
        .Concat(CicsRuntimeServices.TypeNames(cicsRuntime)).ToList();

    public string RenderCSharpInterfaces(string sharedNamespace, IReadOnlyCollection<CicsRuntimeService>? cicsRuntime = null)
    {
        var sb = new StringBuilder();
        sb.AppendLine("// Generated from the COBOL: one interface per called program whose parameters the source states.");
        sb.AppendLine("// Regenerated with the build scaffolding; declarations of these names elsewhere are removed.");
        sb.AppendLine("using System.Threading;");
        sb.AppendLine("using System.Threading.Tasks;");
        sb.AppendLine();
        sb.AppendLine($"namespace {sharedNamespace}");
        sb.AppendLine("{");
        foreach (var contract in GeneratedInterfaces("C#"))
        {
            sb.AppendLine($"    public interface {contract.InterfaceName}");
            sb.AppendLine("    {");
            sb.AppendLine($"        {Signature(contract, "C#")};");
            sb.AppendLine("    }");
        }
        foreach (var boundary in AssistedConversionScope.Boundaries())
            boundary.RenderCSharp(sb);
        CicsRuntimeServices.RenderCSharp(sb, cicsRuntime);
        sb.AppendLine("}");
        return sb.ToString();
    }

    private static bool OnlyCalledByItsDeclarer(CallTargetContract contract) =>
        contract.Callers.All(c => c.Equals(contract.DeclaredBy, StringComparison.OrdinalIgnoreCase));

    private static string Signature(CallTargetContract contract, string targetLanguage)
    {
        var cs = ConversionNamespacePolicy.IsCSharp(targetLanguage);
        var parameters = contract.Parameters
            // COBOL passes USING areas by reference: the callee changes the caller's storage. A record
            // with no copybook type travels as its character image in a mutable StringBuilder, since an
            // immutable string parameter would silently drop every change the callee makes.
            .Select(p => (p.TypeName ?? (cs ? "System.Text.StringBuilder" : "StringBuilder")) + " " + p.Name)
            .ToList();
        if (cs) parameters.Add("CancellationToken cancellationToken = default");
        return (cs ? "Task " : "void ") + contract.MethodName + "(" + string.Join(", ", parameters) + ")";
    }

    /// <summary>
    /// The contract block for one file: what it must declare, and what it must only reference.
    /// Pass the file name with its extension, since a program and a copybook can share a stem.
    /// A bare stem is read as a copybook only when no program has that name.
    /// </summary>
    public string ToPromptBlock(string file, string targetLanguage)
    {
        var name = Path.GetFileName(file);
        var programStem = Path.GetFileNameWithoutExtension(name);
        var isCopybook = SourceTypeRegistry.IsKnown(name)
            ? SourceTypeRegistry.IsCopybook(name)
            : _copybookStems.Contains(programStem) && !_programStems.Contains(programStem);

        var relevant = _byTarget.Values
            .Where(c => c.IsDeclaredBy(programStem, isCopybook) || c.IsCalledBy(programStem, isCopybook))
            .OrderBy(c => c.Target, StringComparer.OrdinalIgnoreCase)
            .ToList();

        if (relevant.Count == 0) return string.Empty;

        var sharedNamespace = ConversionNamespacePolicy.ForSharedTypes(targetLanguage);

        var declares = new StringBuilder();
        var references = new StringBuilder();

        foreach (var contract in relevant)
        {
            if (IsGenerated(contract, targetLanguage))
            {
                var role = contract.IsDeclaredBy(programStem, isCopybook) ? "implement it" : "inject it";
                references.AppendLine(
                    $"  • {contract.InterfaceName}.{contract.MethodName} — already generated in the shared namespace; {role}.");
                references.AppendLine($"      {Signature(contract, targetLanguage)}");
            }
            else if (contract.IsDeclaredBy(programStem, isCopybook))
            {
                declares.AppendLine(
                    $"  • {contract.InterfaceName} — one method, {contract.MethodName}, "
                    + $"for the single entry point of {contract.Target}. "
                    + $"Called by {contract.Callers.Count} program(s).");
                // A Java conversion is one file with one top-level type, so an interface "in the shared
                // package" was imported from there but never written. Only this program uses it.
                if (!ConversionNamespacePolicy.IsCSharp(targetLanguage) && OnlyCalledByItsDeclarer(contract))
                    declares.AppendLine(
                        $"      Only this program calls it: declare it as a public static interface nested in "
                        + "your own class, not in the shared package, and do not import it.");
                if (contract.Parameters.Count > 0)
                    declares.AppendLine($"      {Signature(contract, targetLanguage)}");
            }
            else
            {
                references.AppendLine(
                    $"  • {contract.InterfaceName}.{contract.MethodName} — declared by {contract.DeclaredBy}.");
                if (contract.Parameters.Count > 0)
                    references.AppendLine($"      {Signature(contract, targetLanguage)}");
            }
        }

        return Environment.NewLine + PromptLoader.LoadSectionValidated(
            "RektContext", "CallTargetContracts", new Dictionary<string, string>
            {
                ["SharedNamespace"] = sharedNamespace,
                ["Declares"] = declares.Length == 0 ? "  (none)" : declares.ToString().TrimEnd(),
                ["References"] = references.Length == 0 ? "  (none)" : references.ToString().TrimEnd(),
            });
    }

    private static Dictionary<string, string> Read(
        IEnumerable<string> paths, CallTargetRegistry registry)
    {
        var map = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        foreach (var path in CobolSourceReader.RequireUniqueStems(paths))
        {
            try
            {
                map[Stem(path)] = CobolSourceReader.Read(path);
            }
            catch (IOException)
            {
                // A file that cannot be read contributes no CALL edges, so a callee it alone
                // calls may be assigned a different declarer than it would otherwise have been.
                // Counted rather than swallowed, because the effect is not local to this file.
                registry.UnreadableSources++;
            }
        }
        return map;
    }

    private static Dictionary<string, HashSet<string>> CallersByTarget(Dictionary<string, string> files) =>
        files
            .SelectMany(file => Targets(file.Value).Select(target => (Target: target, Caller: file.Key)))
            .Where(edge => !string.Equals(edge.Target, edge.Caller, StringComparison.OrdinalIgnoreCase))
            .GroupBy(edge => edge.Target, StringComparer.OrdinalIgnoreCase)
            .ToDictionary(
                group => group.Key,
                group => group.Select(e => e.Caller).ToHashSet(StringComparer.OrdinalIgnoreCase),
                StringComparer.OrdinalIgnoreCase);

    private static IEnumerable<string> Targets(string text)
    {
        foreach (Match call in CallDirective.Matches(StripComments(text)))
            yield return call.Groups[1].Value;
        foreach (var link in LinkSites(CodeArea(text)))
            yield return link.Target;
    }

    private static readonly Regex LinkCommarea = new(
        @"\bCOMMAREA\s*\(\s*(?<name>[A-Za-z][A-Za-z0-9-]*)\s*\)", RegexOptions.IgnoreCase | RegexOptions.Compiled);

    private static IEnumerable<(string Target, string? Commarea)> LinkSites(string code)
    {
        foreach (Match link in CicsLink.Matches(code))
        {
            var options = link.Groups["options"].Value;
            var program = LinkProgram.Match(options);
            if (!program.Success) continue;
            var target = program.Groups["literal"].Success
                ? program.Groups["literal"].Value
                : ValueOf(code, program.Groups["data"].Value);
            var commarea = LinkCommarea.Match(options);
            if (target is not null) yield return (target, commarea.Success ? commarea.Groups["name"].Value : null);
        }
    }

    // A callee whose COMMAREA is written out inline has no type of its own. When every LINK to it
    // passes a record of the same copybook, that copybook is the type both sides agree on.
    private static string? AgreedLinkCommareaType(
        string target, IEnumerable<string> callerTexts, IReadOnlyDictionary<string, string> recordTypes)
    {
        string? agreed = null;
        foreach (var text in callerTexts)
        {
            var code = CodeArea(text);
            var local = RecordsThatAreOnlyACopy(code);
            foreach (var site in LinkSites(code).Where(l => l.Target.Equals(target, StringComparison.OrdinalIgnoreCase)))
            {
                var type = site.Commarea is null ? null
                    : local.GetValueOrDefault(site.Commarea) ?? recordTypes.GetValueOrDefault(site.Commarea);
                if (type is null || (agreed is not null && agreed != type)) return null;
                agreed = type;
            }
        }
        return agreed;
    }

    private static string? ValueOf(string code, string dataName)
    {
        var declared = Regex.Match(code,
            @"(?:^|\s)\d{1,2}\s+" + Regex.Escape(dataName) + @"\s+PIC(?:TURE)?\s+[^.]*?\bVALUE\s+['""](?<name>[A-Za-z][A-Za-z0-9_-]*)\s*['""]",
            RegexOptions.IgnoreCase);
        return declared.Success ? declared.Groups["name"].Value : null;
    }

    private static string Stem(string path) =>
        Path.GetFileNameWithoutExtension(Path.GetFileName(path));

    private static string StripComments(string text) => string.Join('\n',
        text.Split('\n').Where(line =>
            !(line.Length > 6 && (line[6] == '*' || line[6] == '/'))
            && !line.TrimStart().StartsWith("*", StringComparison.Ordinal)));

    private static string ToPascalCase(string name)
    {
        var parts = name.Split(new[] { '-', '_' }, StringSplitOptions.RemoveEmptyEntries);
        var sb = new StringBuilder();
        foreach (var part in parts)
        {
            sb.Append(char.ToUpperInvariant(part[0]));
            if (part.Length > 1) sb.Append(part[1..].ToLowerInvariant());
        }
        return sb.Length == 0 ? name : sb.ToString();
    }
}

public static class CallTargetRegistryHolder
{
    private static readonly object Lock = new();
    private static readonly Dictionary<string, CallTargetRegistry> Cache =
        new(StringComparer.OrdinalIgnoreCase);

    // The same registry the converter prompts were built from, located the way RektPromptInjector does.
    public static CallTargetRegistry? ForRunningRepository()
    {
        var root = RepositoryRootLocator.Find();
        return root is null
            ? null
            : GetOrBuild(root, Environment.GetEnvironmentVariable("COBOL_SOURCE_FOLDER") ?? "source");
    }

    public static CallTargetRegistry GetOrBuild(string repoRoot, string sourceFolder)
    {
        // An absolute source folder replaces the repository root rather than being appended to
        // it. Written as a test so the cache key cannot quietly become a path that exists
        // nowhere — a miss here is silent, which is the worst place for an implicit rule.
        var folder = Path.IsPathRooted(sourceFolder) ? sourceFolder : Path.Join(repoRoot, sourceFolder);
        var key = folder + "#" + ConversionSourceScope.Key;
        lock (Lock)
        {
            if (Cache.TryGetValue(key, out var existing)) return existing;
            return Cache[key] = CallTargetRegistry.Build(folder);
        }
    }
}
