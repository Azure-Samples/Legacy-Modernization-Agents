using System.Text;
using System.Text.RegularExpressions;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

public sealed record CobolSite(string Kind, string Verb, int StartLine, int EndLine, string Text)
{
    public int Lines => EndLine - StartLine + 1;
}

// The PROGRAM-ID paragraph; Closed is false when its closing period is missing.
public sealed record ProgramIdLine(int Line, string Name, bool Closed);

// A light, read-only scan of one COBOL source used only to point at the lines an assumption
// touches. It is not a parser: the gate decides labels from parser evidence, never from this.
public sealed class CobolSourceSites
{
    private static readonly Regex ExecStart = new(@"\bEXEC(?:UTE)?\s+([A-Z0-9][A-Z0-9-]*)\b", RegexOptions.IgnoreCase);
    private static readonly Regex ExecEnd = new(@"\bEND-EXEC\b\.?", RegexOptions.IgnoreCase);
    private static readonly Regex Call = new(@"\bCALL\s+(?:'([^']+)'|""([^""]+)""|([A-Z0-9][A-Z0-9-]*))", RegexOptions.IgnoreCase);
    private static readonly Regex Procedure = new(@"\bPROCEDURE\s+DIVISION\b", RegexOptions.IgnoreCase);
    private static readonly Regex StatementBoundaryWord = new(
        @"^\s*(?:[A-Z0-9][A-Z0-9-]*\s*\.\s*$|END-[A-Z0-9-]+\b|ELSE\b|WHEN\b|EXEC(?:UTE)?\b|MOVE\b|COMPUTE\b|ADD\b|SUBTRACT\b|MULTIPLY\b|DIVIDE\b|IF\b|EVALUATE\b|PERFORM\b|GO\b|CALL\b|CANCEL\b|EXIT\b|GOBACK\b|STOP\b|CONTINUE\b|NEXT\b|INITIALIZE\b|INSPECT\b|STRING\b|UNSTRING\b|SET\b|SEARCH\b|OPEN\b|CLOSE\b|READ\b|WRITE\b|REWRITE\b|DELETE\b|START\b|RETURN\b|RELEASE\b|ACCEPT\b|DISPLAY\b|SORT\b|MERGE\b|ENTRY\b|ALTER\b|READY\b|RESET\b)",
        RegexOptions.IgnoreCase);
    private static readonly Regex DataEntry = new(
        @"^\s*(?:0?[1-9]|[1-4][0-9]|77)\s+([A-Z0-9][A-Z0-9-]*)\b(.*)$", RegexOptions.IgnoreCase);
    private static readonly Regex ProgramIdRegex = new(
        @"\bPROGRAM-ID\s*\.?\s*(?:'([^']+)'|""([^""]+)""|([A-Z0-9][A-Z0-9-]*))(.*)$", RegexOptions.IgnoreCase);
    private static readonly Regex ProgramIdContinuation = new(@"^\s*(\.|IS\b|INITIAL\b|COMMON\b|RECURSIVE\b)", RegexOptions.IgnoreCase);
    private static readonly Regex Pic = new(@"\bPIC(?:TURE)?\s+(?:IS\s+)?(\S+)(\s+(?:COMP(?:UTATIONAL)?(?:-\d)?|BINARY|PACKED-DECIMAL))?", RegexOptions.IgnoreCase);

    private readonly IReadOnlyList<(int Line, string Text)> _procedureLines;

    public string FileName { get; }
    public IReadOnlyList<CobolSite> Sites { get; }
    public int ProcedureLines { get; }
    public IReadOnlyDictionary<string, string?> DataNames { get; }
    public ProgramIdLine? ProgramId { get; private init; }

    private CobolSourceSites(string fileName, IReadOnlyList<CobolSite> sites, int procedureLines,
        IReadOnlyDictionary<string, string?> dataNames, IReadOnlyList<(int Line, string Text)>? procLines = null)
    {
        FileName = fileName;
        Sites = sites;
        ProcedureLines = procedureLines;
        DataNames = dataNames;
        _procedureLines = procLines ?? [];
    }

    public static CobolSourceSites Empty(string fileName) =>
        new(fileName, [], 0, new Dictionary<string, string?>(StringComparer.OrdinalIgnoreCase));

    public static CobolSourceSites Read(string path, IEnumerable<string>? copybooks = null)
    {
        if (!File.Exists(path)) return Empty(Path.GetFileName(path));
        var rawLines = VerificationCache.Current is { } cache ? cache.ReadAllLinesLatin1(path) : File.ReadAllLines(path, Encoding.Latin1);
        var code = CodeLines(rawLines);
        var sites = new List<CobolSite>();
        var procedureStart = code.FindIndex(line => Procedure.IsMatch(line));
        var procedureLines = procedureStart < 0 ? 0
            : code.Skip(procedureStart + 1).Count(line => !string.IsNullOrWhiteSpace(line));

        for (var i = 0; i < code.Count; i++)
        {
            var start = ExecStart.Match(code[i]);
            if (start.Success)
            {
                var text = new StringBuilder(code[i][start.Index..]);
                var end = i;
                while (!ExecEnd.IsMatch(code[end]) && end + 1 < code.Count)
                {
                    end++;
                    text.Append(' ').Append(code[end]);
                }
                var normalized = Regex.Replace(ExecEnd.Replace(text.ToString(), ""), @"\s+", " ").Trim();
                var body = Regex.Replace(normalized, @"^EXEC\s+\S+\s*", "", RegexOptions.IgnoreCase);
                var verb = body.Split(' ', 2)[0].ToUpperInvariant();
                sites.Add(new(start.Groups[1].Value.ToUpperInvariant(), verb, i + 1, end + 1, normalized));
                i = end;
                continue;
            }
            if (procedureStart >= 0 && i > procedureStart)
                foreach (Match call in Call.Matches(code[i]))
                {
                    var literal = call.Groups[1].Success ? call.Groups[1].Value
                        : call.Groups[2].Success ? call.Groups[2].Value : null;
                    sites.Add(new(literal is null ? "CALL-DYNAMIC" : "CALL",
                        (literal ?? call.Groups[3].Value).ToUpperInvariant(), i + 1, i + 1, code[i].Trim()));
                }
        }

        var data = new Dictionary<string, string?>(StringComparer.OrdinalIgnoreCase);
        void AddData(IEnumerable<string> lines)
        {
            foreach (var line in lines)
            {
                var entry = DataEntry.Match(line);
                if (!entry.Success || entry.Groups[1].Value.Equals("FILLER", StringComparison.OrdinalIgnoreCase)) continue;
                var pic = Pic.Match(entry.Groups[2].Value);
                data.TryAdd(entry.Groups[1].Value,
                    pic.Success ? ("PIC " + pic.Groups[1].Value.TrimEnd('.') + pic.Groups[2].Value.TrimEnd('.')).Trim() : null);
            }
        }
        AddData(procedureStart < 0 ? code : code.Take(procedureStart));
        foreach (var copybook in copybooks ?? [])
        {
            if (!File.Exists(copybook)) continue;
            if (VerificationCache.Current is { } copyCache)
            {
                var copyData = copyCache.GetOrAddCopybookData(copybook, p =>
                {
                    var parsed = new Dictionary<string, string?>(StringComparer.OrdinalIgnoreCase);
                    foreach (var line in CodeLines(copyCache.ReadAllLinesLatin1(p)))
                    {
                        var entry = DataEntry.Match(line);
                        if (!entry.Success || entry.Groups[1].Value.Equals("FILLER", StringComparison.OrdinalIgnoreCase)) continue;
                        var pic = Pic.Match(entry.Groups[2].Value);
                        parsed.TryAdd(entry.Groups[1].Value,
                            pic.Success ? ("PIC " + pic.Groups[1].Value.TrimEnd('.') + pic.Groups[2].Value.TrimEnd('.')).Trim() : null);
                    }
                    return parsed;
                });
                foreach (var pair in copyData) data.TryAdd(pair.Key, pair.Value);
            }
            else
            {
                AddData(CodeLines(File.ReadAllLines(copybook, Encoding.Latin1)));
            }
        }

        var procLines = procedureStart < 0 ? []
            : code.Select((line, index) => (Line: index + 1, Text: line))
                .Skip(procedureStart + 1)
                .Where(item => !string.IsNullOrWhiteSpace(item.Text))
                .ToList();

        return new(Path.GetFileName(path), sites, procedureLines, data, procLines) { ProgramId = ReadProgramId(code) };
    }

    private static ProgramIdLine? ReadProgramId(List<string> code)
    {
        for (var i = 0; i < code.Count; i++)
        {
            var match = ProgramIdRegex.Match(code[i]);
            if (!match.Success) continue;
            var name = match.Groups[1].Success ? match.Groups[1].Value : match.Groups[2].Success ? match.Groups[2].Value : match.Groups[3].Value;
            var closed = match.Groups[4].Value.TrimEnd().EndsWith('.');
            // A name can be followed by IS INITIAL / COMMON / RECURSIVE or a lone period on the next line.
            if (!closed && code.Skip(i + 1).FirstOrDefault(line => !string.IsNullOrWhiteSpace(line)) is { } next
                && ProgramIdContinuation.IsMatch(next))
                closed = next.TrimEnd().EndsWith('.');
            return new(i + 1, name.ToUpperInvariant(), closed);
        }
        return null;
    }

    // Fixed-format reference text: columns 8-72, with comment and debug lines dropped.
    private static List<string> CodeLines(string[] lines) => lines.Select(line =>
        line.Length > 6 && line[6] is '*' or '/' ? ""
        : line.Length > 7 ? line[7..Math.Min(line.Length, 72)]
        : "").ToList();

    public IEnumerable<CobolSite> Cics(string verb, string? operand = null)
    {
        var byVerb = Sites.Where(site => site.Kind == "CICS" && site.Verb == verb.ToUpperInvariant()).ToList();
        if (operand is null) return byVerb;
        var withOperand = byVerb.Where(site => Mentions(site.Text, operand)).ToList();
        return withOperand.Count > 0 ? withOperand : byVerb;
    }

    public IEnumerable<CobolSite> Sql(string? verb = null, string? table = null) =>
        Sites.Where(site => site.Kind == "SQL"
            && (verb is null || site.Verb == verb.ToUpperInvariant())
            && (table is null || Mentions(site.Text, table)));

    public IEnumerable<CobolSite> Exec(string kind) =>
        Sites.Where(site => site.Kind == kind.ToUpperInvariant());

    public IEnumerable<CobolSite> TaughtVerb(string verb)
    {
        var upper = verb.ToUpperInvariant();
        var pattern = new Regex($@"(?<![\w-])({Regex.Escape(upper)})(?![\w-])", RegexOptions.IgnoreCase);
        for (var i = 0; i < _procedureLines.Count; i++)
        {
            var match = pattern.Match(StripLiterals(_procedureLines[i].Text));
            if (!match.Success) continue;
            var startLine = _procedureLines[i].Line;
            var endLine = startLine;
            var text = new StringBuilder(_procedureLines[i].Text[match.Index..].Trim());
            var closed = _procedureLines[i].Text.TrimEnd().EndsWith('.');
            while (!closed && i + 1 < _procedureLines.Count
                && !StatementBoundaryWord.IsMatch(_procedureLines[i + 1].Text)
                && !pattern.IsMatch(StripLiterals(_procedureLines[i + 1].Text)))
            {
                i++;
                endLine = _procedureLines[i].Line;
                text.Append(' ').Append(_procedureLines[i].Text.Trim());
                closed = _procedureLines[i].Text.TrimEnd().EndsWith('.');
            }
            yield return new("TAUGHT", upper, startLine, endLine, Regex.Replace(text.ToString().TrimEnd('.'), @"\s+", " ").Trim());
        }
    }

    private static string StripLiterals(string line) =>
        Regex.Replace(line, @"'[^']*'|""[^""]*""", m => new string(' ', m.Length));

    public IEnumerable<CobolSite> CallsTo(string target) =>
        Sites.Where(site => site.Kind == "CALL" && site.Verb == target.ToUpperInvariant()
            || site.Kind == "CICS" && site.Verb is "LINK" or "XCTL" or "RUN" or "START" && Mentions(site.Text, target));

    public IEnumerable<CobolSite> DynamicCalls(string identifier) =>
        Sites.Where(site => site.Kind == "CALL-DYNAMIC" && site.Verb == identifier.ToUpperInvariant());

    // Finds the site that holds a statement the parser recorded, by the start of its text.
    public IEnumerable<CobolSite> Statement(string kind, string sourceText)
    {
        var wanted = Regex.Replace(sourceText, @"\s+", " ").Trim();
        if (wanted.Length > 40) wanted = wanted[..40];
        return Sites.Where(site => site.Kind == kind
            && Regex.Replace(site.Text, @"^EXEC\s+\S+\s*", "", RegexOptions.IgnoreCase)
                .StartsWith(wanted, StringComparison.OrdinalIgnoreCase));
    }

    private static bool Mentions(string text, string word) =>
        Regex.IsMatch(text, $@"(?<![A-Z0-9-]){Regex.Escape(word)}(?![A-Z0-9-])", RegexOptions.IgnoreCase);
}
