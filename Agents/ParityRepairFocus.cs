using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Agents;

// A smaller parity-repair prompt: the measured gaps, only the COBOL they name, and a Java view
// with full bodies only for related methods. The reply adds or replaces members, and Merge folds
// it back into whole files, so the post-pass still checks and writes complete files.
internal static class ParityRepairFocus
{
    internal const int DefaultMinimumPromptTokens = 15_000;
    internal const string OmittedBody = "{ /* body omitted */ }";
    internal const string InitializerReply = "the reply contains an initializer block";
    private const string OmittedInitializer = "/* initializer omitted */";
    private const int SourceBudgetChars = 40_000;
    private const int MethodBudgetChars = 60_000;
    private const int FieldDisplayLimit = 600;
    private const int MaxCallersPerSymbol = 2;

    internal sealed record FocusedPrompt(
        string Request, int FullTokens, int FocusedTokens,
        IReadOnlyList<string> Paragraphs, IReadOnlyList<string> FullMethods)
    {
        // Gaps whose COBOL did not fit the excerpt budget; batching sends them in a request of their own.
        public IReadOnlyList<ParityGap> LeftOut { get; init; } = [];
    }

    internal sealed record FocusedRequest(
        string Program, string Language, string Mode, double? Score,
        IReadOnlyList<string> LostAxes, IReadOnlyList<ParityGap> Gaps,
        string SourceExcerpt, IReadOnlyDictionary<string, string> Files,
        IReadOnlyList<RuntimeImplementationRequirement>? RuntimeRequirements,
        string? PreviousAttempt, string? Batch = null);

    internal static string GapKey(ParityGap gap) => gap.Axis + "|" + gap.Symbol;

    // Every gap names code that can be sliced out, so the gaps can be repaired a few at a time.
    internal static bool CanBatch(ParityRepairRequest request) =>
        request.CompilerDiagnostics is not { Count: > 0 }
        && request.Evidence is { Outcome: ParityOutcome.Evaluated, IsDiagnosticStub: false, Gaps.Count: > 0 }
        && request.Evidence.Gaps.All(gap => IsSliceableAxis(gap.Axis));

    // The request narrowed to the gaps of one batch, in the order the planner chose.
    internal static ParityRepairRequest ForGaps(ParityRepairRequest request, IReadOnlyList<ParityGap> gaps) =>
        request with { Evidence = request.Evidence with { Gaps = gaps } };

    internal static FocusedPrompt? TryBuild(
        ParityRepairRequest request, string fullRequest, int minimumTokens, out string reason)
    {
        var fullTokens = TokenHelper.EstimateTokens(fullRequest);
        if (!request.Language.Equals("Java", StringComparison.OrdinalIgnoreCase))
            return Skip("only Java output can be merged from a focused reply", out reason);
        if (request.CompilerDiagnostics is { Count: > 0 })
            return Skip("compile repair needs whole files", out reason);
        if (fullTokens < minimumTokens)
            return Skip($"whole-file prompt is small (~{fullTokens} tokens)", out reason);
        var evidence = request.Evidence;
        if (evidence.Outcome != ParityOutcome.Evaluated || evidence.IsDiagnosticStub || evidence.Gaps.Count == 0)
            return Skip("no measured gaps to focus on", out reason);
        if (evidence.Gaps.Any(gap => !IsSliceableAxis(gap.Axis)))
            return Skip("a gap covers the whole file", out reason);

        var focused = BuildFocused(request, null, out reason);
        if (focused is null) return null;
        var focusedTokens = TokenHelper.EstimateTokens(focused.Request);
        if (focusedTokens * 10 > fullTokens * 7)
            return Skip($"focused prompt (~{focusedTokens} tokens) is not much smaller than ~{fullTokens}", out reason);
        return focused with { FullTokens = fullTokens, FocusedTokens = focusedTokens };
    }

    // The focused prompt for a batch: no size floor and no savings check, since the whole prompt does not fit.
    // Null when the Java cannot be read member by member; the batch then carries whole files.
    internal static FocusedPrompt? TryBuildBatch(ParityRepairRequest request, Dictionary<string, JavaType?>? types,
        out string reason)
    {
        if (!request.Language.Equals("Java", StringComparison.OrdinalIgnoreCase))
            return Skip("only Java output can be merged from a focused reply", out reason);
        return BuildFocused(request, types, out reason);
    }

    // A batch for output that cannot be merged member by member (C#, or Java the focus cannot read):
    // whole files with only the COBOL the batch's gaps refer to.
    internal static (string Request, IReadOnlyList<ParityGap> LeftOut) BuildWholeFileBatch(ParityRepairRequest request)
    {
        var slice = SliceCobol(request.Source, request.Evidence.Gaps, SourceBudgetChars);
        return (JsonSerializer.Serialize(request with { Source = slice.Excerpt }), slice.LeftOut);
    }

    private static FocusedPrompt? BuildFocused(ParityRepairRequest request, Dictionary<string, JavaType?>? types,
        out string reason)
    {
        var evidence = request.Evidence;
        var slice = SliceCobol(request.Source, OrderGaps(evidence), SourceBudgetChars);
        if (slice.Excerpt.Length == 0)
            return Skip("none of the gaps could be found in the COBOL source", out reason);

        var mapped = slice.Paragraphs
            .Concat(evidence.Gaps.Where(g => g.Axis == ConversionParityValidator.ProceduresAxis).Select(g => g.Symbol))
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .Select(name => new ConversionParityValidator.ExpectedSymbol(name))
            .ToList();
        var views = new Dictionary<string, string>(StringComparer.Ordinal);
        var fullMethods = new List<string>();
        var budget = MethodBudgetChars;
        foreach (var (path, content) in request.Files)
        {
            JavaType? type;
            if (types is null) type = ParsePrimaryType(content);
            else if (!types.TryGetValue(path, out type)) types[path] = type = ParsePrimaryType(content);
            if (type is null)
                return Skip($"could not read the class structure of {Path.GetFileName(path)}", out reason);
            views[path] = BuildView(content, type, member => member.Kind == MemberKind.Method
                && (Maps(member.Name, mapped) || MentionsAny(LeadingText(content, member), mapped)), fullMethods, ref budget);
        }

        var focused = JsonSerializer.Serialize(new FocusedRequest(
            request.Program, request.Language, "focused", evidence.Score, evidence.LostAxes, evidence.Gaps,
            slice.Excerpt, views, request.RuntimeRequirements, request.PreviousAttempt, request.Batch?.Label));
        var tokens = TokenHelper.EstimateTokens(focused);
        reason = "";
        return new FocusedPrompt(focused, tokens, tokens, slice.Paragraphs, fullMethods) { LeftOut = slice.LeftOut };
    }

    // ── Focused compile repair ─────────────────────────────────────────────

    internal sealed record LocatedError(CompilerDiagnostic Error, string Key, string Member);

    internal sealed record CompileFocus(string Path, string Content, JavaType Type, IReadOnlyList<LocatedError> Errors);

    internal const string HeaderKey = "header";

    // Each compile error with the member it sits in, so errors can be repaired a member group at a time.
    internal static CompileFocus? ReadCompileFocus(ParityRepairRequest request)
    {
        if (!request.Language.Equals("Java", StringComparison.OrdinalIgnoreCase) || request.Files.Count != 1
            || request.CompilerDiagnostics is not { Count: > 0 } errors)
            return null;
        var (path, content) = request.Files.Single();
        var type = ParsePrimaryType(content);
        if (type is null) return null;
        var lineStarts = new List<int> { 0 };
        for (var i = 0; i < content.Length; i++)
            if (content[i] == '\n') lineStarts.Add(i + 1);
        var located = errors.Select(error =>
        {
            var offset = error.Line >= 1 && error.Line <= lineStarts.Count ? lineStarts[error.Line - 1] : -1;
            var member = offset < 0 ? null : type.Members.FirstOrDefault(m =>
                m.Kind is MemberKind.Method or MemberKind.Type && LineStart(content, m.Start) <= offset && offset < m.End);
            return member is null
                ? new LocatedError(error, HeaderKey, "class header, imports or fields")
                : new LocatedError(error, MemberKey(member), Regex.Replace(content[member.Start..member.HeaderEnd], @"\s+", " ").Trim());
        }).ToList();
        return new CompileFocus(path, content, type, located);
    }

    private static string MemberKey(JavaMember member) => $"{member.Kind}:{member.Name}({member.Parameters})";

    // Package, imports, fields and signatures, with full bodies only for the members the keys name.
    internal static string BuildCompileRequest(ParityRepairRequest request, CompileFocus focus, IReadOnlyCollection<string> keys)
    {
        var budget = int.MaxValue;
        var view = BuildView(focus.Content, focus.Type, member => keys.Contains(MemberKey(member)), [], ref budget);
        var errors = focus.Errors.Where(e => keys.Contains(e.Key))
            .Select(e => new { e.Error.Line, e.Error.Column, e.Error.Code, e.Error.Message, e.Member })
            .ToList();
        return JsonSerializer.Serialize(new
        {
            request.Program, request.Language, Mode = "focused-compile", CompilerDiagnostics = errors,
            Files = new Dictionary<string, string> { [focus.Path] = view },
            request.RelatedFiles, request.RuntimeRequirements, request.PreviousAttempt, Batch = request.Batch?.Label,
        });
    }

    private static FocusedPrompt? Skip(string why, out string reason)
    {
        reason = why;
        return null;
    }

    private static bool IsSliceableAxis(string axis) => axis is ConversionParityValidator.ProceduresAxis
        or ConversionParityValidator.DataFieldsAxis or ConversionParityValidator.CallTargetsAxis
        or ConversionParityValidator.SqlTablesAxis;

    // Lost axes first, then names missing from code, then names that survive only in comments.
    internal static List<ParityGap> OrderGaps(ProgramParityResult evidence)
    {
        var lost = evidence.LostAxes.ToHashSet(StringComparer.Ordinal);
        return evidence.Gaps
            .Select((gap, index) => (gap, index))
            .OrderBy(x => lost.Contains(x.gap.Axis) ? 0 : 1)
            .ThenBy(x => x.gap.Kind == ParityGapKind.Missing ? 0 : 1)
            .ThenBy(x => x.index)
            .Select(x => x.gap)
            .ToList();
    }

    // ── COBOL slice ────────────────────────────────────────────────────────

    internal sealed record CobolSlice(string Excerpt, IReadOnlyList<string> Paragraphs)
    {
        public IReadOnlyList<ParityGap> LeftOut { get; init; } = [];
    }

    private sealed record Block(string Name, int Start, int End, string Code);

    private static readonly Regex Header = new(
        @"^ {0,3}([A-Z0-9][A-Z0-9-]*)(?:\s+SECTION)?\s*\.\s*$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
    private static readonly Regex Declaration = new(
        @"^\s*(\d{1,2})\s+([A-Z0-9][A-Z0-9-]*)(?![A-Z0-9-])", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
    private static readonly HashSet<string> NotParagraphs = new(StringComparer.OrdinalIgnoreCase)
    {
        "EXIT", "GOBACK", "CONTINUE", "DECLARATIVES", "END-IF", "END-EXEC", "END-PERFORM", "END-EVALUATE",
    };

    internal static CobolSlice SliceCobol(string source, IReadOnlyList<ParityGap> gaps, int budgetChars)
    {
        var raw = source.Replace("\r", "").Split('\n');
        var code = raw.Select(Normalize).ToArray();
        var procedure = Array.FindIndex(code, line =>
            Regex.IsMatch(line, @"\bPROCEDURE\s+DIVISION\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant));
        var dataEnd = procedure >= 0 ? procedure : raw.Length;

        var blocks = new List<Block>();
        if (procedure >= 0)
        {
            var (name, start) = ("", procedure);
            for (var i = procedure + 1; i <= raw.Length; i++)
            {
                var match = i < raw.Length ? Header.Match(code[i]) : Match.Empty;
                if (i < raw.Length && (!match.Success || NotParagraphs.Contains(match.Groups[1].Value))) continue;
                blocks.Add(new Block(name, start, i, string.Join(' ', code[start..i])));
                if (i < raw.Length) (name, start) = (match.Groups[1].Value.ToUpperInvariant(), i);
            }
        }

        var selected = new SortedSet<int>();
        var paragraphs = new List<string>();
        var leftOut = new List<ParityGap>();
        var used = 0;
        var complete = true;

        bool Take(int start, int end)
        {
            var cost = Enumerable.Range(start, end - start).Where(i => !selected.Contains(i)).Sum(i => raw[i].Length + 1);
            if (cost == 0) return true;
            if (used + cost > budgetChars && selected.Count > 0) return complete = false;
            for (var i = start; i < end; i++) selected.Add(i);
            used += cost;
            return true;
        }

        void TakeBlock(Block block)
        {
            if (Take(block.Start, block.End) && block.Name.Length > 0
                && !paragraphs.Contains(block.Name, StringComparer.OrdinalIgnoreCase))
                paragraphs.Add(block.Name);
        }

        var copybookFieldsMissing = false;
        foreach (var gap in gaps)
        {
            complete = true;
            var symbol = gap.Symbol.Trim();
            var word = $@"(?<![A-Z0-9-]){Regex.Escape(symbol)}(?![A-Z0-9-])";
            switch (gap.Axis)
            {
                case ConversionParityValidator.ProceduresAxis:
                    foreach (var block in blocks.Where(b => b.Name.Equals(symbol, StringComparison.OrdinalIgnoreCase)))
                        TakeBlock(block);
                    foreach (var block in Matching(blocks, $@"\b(?:PERFORM|THRU|THROUGH|GO\s+TO)\s+{word}").Take(MaxCallersPerSymbol))
                        TakeBlock(block);
                    break;
                case ConversionParityValidator.DataFieldsAxis:
                    if (!TakeDeclaration(code, dataEnd, symbol, Take)) copybookFieldsMissing = true;
                    foreach (var block in Matching(blocks, word).Take(1)) TakeBlock(block);
                    break;
                case ConversionParityValidator.CallTargetsAxis:
                    var program = ProgramStem(symbol);
                    foreach (var block in Matching(blocks,
                                 $@"(?:\bCALL\s+|\bPROGRAM\s*\(\s*)['""]?{Regex.Escape(program)}(?![A-Z0-9-])").Take(MaxCallersPerSymbol))
                        TakeBlock(block);
                    break;
                case ConversionParityValidator.SqlTablesAxis:
                    foreach (var block in Matching(blocks, $@"\bEXEC\s+SQL\b.*?{word}").Take(MaxCallersPerSymbol))
                        TakeBlock(block);
                    break;
            }
            if (!complete) leftOut.Add(gap);
        }

        // Fields not declared in the program itself come from its copybooks, so the COPY lines say where.
        if (copybookFieldsMissing)
            for (var i = 0; i < dataEnd; i++)
                if (Regex.IsMatch(code[i], @"^\s*(?:COPY\s|EXEC\s+SQL\s+INCLUDE\s)", RegexOptions.IgnoreCase))
                    Take(i, i + 1);

        return new CobolSlice(Render(raw, selected), paragraphs) { LeftOut = leftOut };
    }

    private static IEnumerable<Block> Matching(List<Block> blocks, string pattern)
    {
        var regex = new Regex(pattern, RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        return blocks.Where(block => regex.IsMatch(block.Code));
    }

    // The declaration, its continuation lines and the group items above it.
    private static bool TakeDeclaration(string[] code, int dataEnd, string symbol, Func<int, int, bool> take)
    {
        for (var i = 0; i < dataEnd; i++)
        {
            var match = Declaration.Match(code[i]);
            if (!match.Success || !match.Groups[2].Value.Equals(symbol, StringComparison.OrdinalIgnoreCase)) continue;
            var end = i;
            while (end + 1 < dataEnd && end - i < 6 && !code[end].TrimEnd().EndsWith('.')) end++;
            take(i, end + 1);
            var level = int.Parse(match.Groups[1].Value, System.Globalization.CultureInfo.InvariantCulture);
            for (var k = i - 1; k >= 0 && level > 1; k--)
            {
                var parent = Declaration.Match(code[k]);
                if (!parent.Success) continue;
                var parentLevel = int.Parse(parent.Groups[1].Value, System.Globalization.CultureInfo.InvariantCulture);
                if (parentLevel is 66 or 77 or 88 || parentLevel >= level) continue;
                take(k, k + 1);
                level = parentLevel;
            }
            return true;
        }
        return false;
    }

    private static string ProgramStem(string name)
    {
        var trimmed = name.Trim().Trim('\'', '"').Replace('\\', '/');
        var segment = trimmed[(trimmed.LastIndexOf('/') + 1)..];
        var dot = segment.LastIndexOf('.');
        return dot > 0 ? segment[..dot] : segment;
    }

    private static string Render(string[] raw, SortedSet<int> selected)
    {
        var sb = new StringBuilder();
        var previous = -2;
        foreach (var i in selected)
        {
            if (i != previous + 1)
            {
                var end = i;
                while (selected.Contains(end + 1)) end++;
                sb.Append("--- lines ").Append(i + 1).Append('-').Append(end + 1).Append(" ---\n");
            }
            sb.Append(raw[i]).Append('\n');
            previous = i;
        }
        return sb.ToString();
    }

    // Fixed format: columns 1-6 sequence, column 7 indicator, code in 8-72. Free format passes through.
    private static string Normalize(string line)
    {
        if (line.Length < 7) return line.Trim().Length == 0 ? "" : line;
        if (line[..6].Any(c => !char.IsDigit(c) && c != ' ')) return line;
        if (line[6] is '*' or '/' or 'D' or 'd') return "";
        return line[7..Math.Min(line.Length, 72)].TrimEnd();
    }

    // ── Java structure ─────────────────────────────────────────────────────

    internal enum MemberKind { Field, Method, Type, Initializer }

    // Start is the first code character (annotations included); TriviaStart is where the gap
    // before it, which can hold comments, begins.
    internal sealed record JavaMember(MemberKind Kind, string Name, string Parameters, int Arity,
        int TriviaStart, int Start, int HeaderEnd, int End)
    {
        public IReadOnlyList<string> Variables { get; init; } = [];
    }

    internal sealed record JavaType(string Name, int DeclarationStart, int BodyOpen, int BodyClose,
        IReadOnlyList<JavaMember> Members);

    private static readonly Regex TypeDeclaration = new(
        @"\b(class|interface|enum|record)\s+([A-Za-z_$][\w$]*)", RegexOptions.CultureInvariant);
    private static readonly Regex Identifier = new(@"[A-Za-z_$][\w$]*", RegexOptions.CultureInvariant);

    internal static JavaType? ParsePrimaryType(string source)
    {
        var masked = JavaSourceLexical.MaskNonCode(source);
        var depth = new int[masked.Length + 1];
        for (var i = 0; i < masked.Length; i++)
            depth[i + 1] = depth[i] + (masked[i] == '{' ? 1 : masked[i] == '}' ? -1 : 0);
        var declarations = TypeDeclaration.Matches(masked).Where(m => depth[m.Index] == 0).ToList();
        var primary = declarations.FirstOrDefault(m => IsPublic(masked, m.Index)) ?? declarations.FirstOrDefault();
        // Enum constants are not members, so an enum body cannot be merged member by member.
        if (primary is null || primary.Groups[1].Value == "enum") return null;
        var open = masked.IndexOf('{', primary.Index);
        if (open < 0) return null;
        var close = MatchBrace(masked, open);
        if (close < 0) return null;
        var members = ScanMembers(masked, open + 1, close);
        if (members is null) return null;
        return new JavaType(primary.Groups[2].Value, LineStart(source, primary.Index), open, close, members);
    }

    private static bool IsPublic(string masked, int index)
    {
        var lineStart = LineStart(masked, index);
        return Regex.IsMatch(masked[lineStart..index], @"\bpublic\b");
    }

    private static int MatchBrace(string masked, int open)
    {
        var depth = 0;
        for (var i = open; i < masked.Length; i++)
        {
            if (masked[i] == '{') depth++;
            else if (masked[i] == '}' && --depth == 0) return i;
        }
        return -1;
    }

    private static List<JavaMember>? ScanMembers(string masked, int from, int to)
    {
        var members = new List<JavaMember>();
        var previousEnd = from;
        var i = from;
        while (true)
        {
            while (i < to && (char.IsWhiteSpace(masked[i]) || masked[i] == ';')) i++;
            if (i >= to) return members;
            var start = i;
            var paren = 0;
            var isField = false;
            int headerEnd = -1, end = -1;
            for (var j = start; j < to; j++)
            {
                var ch = masked[j];
                if (ch == '(') paren++;
                else if (ch == ')') paren--;
                else if (ch == '=' && paren == 0 && !isField && IsAssignment(masked, j)) isField = true;
                else if (ch == '{')
                {
                    var close = MatchBrace(masked, j);
                    if (close < 0 || close >= to) return null;
                    if (paren > 0 || isField) { j = close; continue; }
                    (headerEnd, end) = (j, close + 1);
                    break;
                }
                else if (ch == ';' && paren == 0)
                {
                    (headerEnd, end) = (j, j + 1);
                    break;
                }
            }
            if (end < 0) return null;
            members.Add(Describe(masked, previousEnd, start, headerEnd, end, isField, masked[headerEnd] == '{'));
            previousEnd = end;
            i = end;
        }
    }

    private static bool IsAssignment(string masked, int j) =>
        !(j + 1 < masked.Length && masked[j + 1] == '=')
        && !(j > 0 && masked[j - 1] is '=' or '!' or '<' or '>');

    private static JavaMember Describe(string masked, int trivia, int start, int headerEnd, int end, bool isField, bool hasBody)
    {
        var header = masked[start..headerEnd];
        var withoutAnnotations = StripAnnotations(header);
        if (!isField)
        {
            var type = TypeDeclaration.Match(withoutAnnotations);
            if (type.Success && hasBody)
                return new(MemberKind.Type, type.Groups[2].Value, "", 0, trivia, start, headerEnd, end);
            var open = withoutAnnotations.IndexOf('(');
            if (open > 0)
            {
                var name = Identifier.Matches(withoutAnnotations[..open]).LastOrDefault()?.Value ?? "";
                var close = withoutAnnotations.LastIndexOf(')');
                var parameters = close > open ? SplitTopLevel(withoutAnnotations[(open + 1)..close]) : [];
                var types = parameters.Select(ParameterType).ToList();
                return new(MemberKind.Method, name, string.Join(',', types), types.Count, trivia, start, headerEnd, end);
            }
            if (hasBody)
                return new(MemberKind.Initializer, "", "", 0, trivia, start, headerEnd, end);
        }
        // "int a, b = 2;" declares a and b; a reply for one of them must not drop the other.
        var variables = SplitTopLevel(withoutAnnotations)
            .Select(part => FindAssignment(part) is var assign and >= 0 ? part[..assign] : part)
            .Select(part => Identifier.Matches(Regex.Replace(part, @"\[\s*\]", "")).LastOrDefault()?.Value ?? "")
            .Where(name => name.Length > 0)
            .ToList();
        return new(MemberKind.Field, variables.FirstOrDefault() ?? "", "", 0, trivia, start, headerEnd, end)
            { Variables = variables };
    }

    private static int FindAssignment(string text)
    {
        var paren = 0;
        for (var i = 0; i < text.Length; i++)
        {
            if (text[i] == '(') paren++;
            else if (text[i] == ')') paren--;
            else if (text[i] == '=' && paren == 0 && IsAssignment(text, i)) return i;
        }
        return -1;
    }

    private static string StripAnnotations(string header)
    {
        var sb = new StringBuilder();
        for (var i = 0; i < header.Length; i++)
        {
            if (header[i] != '@' || (i + 9 < header.Length && header.AsSpan(i).StartsWith("@interface")))
            {
                sb.Append(header[i]);
                continue;
            }
            i++;
            while (i < header.Length && (char.IsLetterOrDigit(header[i]) || header[i] is '_' or '$' or '.')) i++;
            var k = i;
            while (k < header.Length && char.IsWhiteSpace(header[k])) k++;
            if (k < header.Length && header[k] == '(')
            {
                var depth = 0;
                for (; k < header.Length; k++)
                {
                    if (header[k] == '(') depth++;
                    else if (header[k] == ')' && --depth == 0) break;
                }
                i = k;
            }
            else i--;
            sb.Append(' ');
        }
        return sb.ToString();
    }

    private static List<string> SplitTopLevel(string text)
    {
        var parts = new List<string>();
        var depth = 0;
        var start = 0;
        for (var i = 0; i < text.Length; i++)
        {
            if (text[i] is '(' or '<' or '[' or '{') depth++;
            else if (text[i] is ')' or '>' or ']' or '}') depth--;
            else if (text[i] == ',' && depth == 0)
            {
                parts.Add(text[start..i]);
                start = i + 1;
            }
        }
        if (text[start..].Trim().Length > 0) parts.Add(text[start..]);
        return parts.Select(p => p.Trim()).Where(p => p.Length > 0).ToList();
    }

    private static string ParameterType(string parameter)
    {
        var text = Regex.Replace(parameter, @"\bfinal\b", " ").Trim();
        var name = Identifier.Matches(text).LastOrDefault();
        if (name is not null) text = text[..name.Index] + text[(name.Index + name.Length)..];
        return Regex.Replace(text, @"\s+", "");
    }

    private static int LineStart(string text, int index)
    {
        var newline = index > 0 ? text.LastIndexOf('\n', index - 1) : -1;
        return newline + 1;
    }

    // ── Java view ──────────────────────────────────────────────────────────

    private static string BuildView(string source, JavaType type,
        Func<JavaMember, bool> showBody, List<string> fullMethods, ref int budget)
    {
        var masked = JavaSourceLexical.MaskNonCode(source);
        var sb = new StringBuilder();
        foreach (var line in Lines(source[..type.DeclarationStart], masked[..type.DeclarationStart]))
            if (Regex.IsMatch(line.Code, @"^\s*(?:package|import)\s")) sb.AppendLine(line.Text.TrimEnd());
        sb.AppendLine();
        sb.AppendLine(source[type.DeclarationStart..(type.BodyOpen + 1)].TrimEnd());
        foreach (var member in type.Members)
        {
            var indent = Indent(source, member.Start);
            var leading = LeadingText(source, member);
            switch (member.Kind)
            {
                case MemberKind.Field:
                    var text = source[member.Start..member.End];
                    if (text.Length > FieldDisplayLimit && FindAssignment(masked[member.Start..member.End]) is var assign and >= 0)
                        text = source[member.Start..(member.Start + assign)].TrimEnd() + " = " + OmittedInitializer + ";";
                    sb.Append(indent).AppendLine(text);
                    break;
                case MemberKind.Method or MemberKind.Type when member.End - member.Start <= budget && showBody(member):
                    budget -= member.End - member.Start;
                    fullMethods.Add(member.Name);
                    if (leading.Length > 0) sb.Append(indent).AppendLine(leading.Trim());
                    sb.Append(indent).AppendLine(source[member.Start..member.End]);
                    break;
                default:
                    var header = Regex.Replace(source[member.Start..member.HeaderEnd], @"\s+", " ").Trim();
                    sb.Append(indent).Append(header).Append(' ').AppendLine(OmittedBody);
                    break;
            }
        }
        sb.AppendLine("}");
        return sb.ToString();
    }

    private static IEnumerable<(string Text, string Code)> Lines(string text, string masked)
    {
        var start = 0;
        while (start < text.Length)
        {
            var end = text.IndexOf('\n', start);
            if (end < 0) end = text.Length;
            yield return (text[start..end], masked[start..end]);
            start = end + 1;
        }
    }

    private static string Indent(string text, int index)
    {
        var lineStart = LineStart(text, index);
        var k = lineStart;
        while (k < index && text[k] is ' ' or '\t') k++;
        return text[lineStart..k];
    }

    private static string LeadingText(string source, JavaMember member) =>
        source[member.TriviaStart..member.Start].Trim();

    private static bool Maps(string method, IReadOnlyList<ConversionParityValidator.ExpectedSymbol> symbols)
    {
        var compact = string.Concat(ConversionParityValidator.Tokenizer.SplitIdentifier(method)
            .Where(part => !part.All(char.IsDigit)));
        if (compact.Length == 0) return false;
        return symbols.Any(symbol => symbol.Compact.Length > 0
            && (compact == symbol.Compact || compact == symbol.CompactCore
                || (symbol.CompactCore.Length >= 6 && compact.Contains(symbol.CompactCore, StringComparison.Ordinal))));
    }

    private static bool MentionsAny(string comment, IReadOnlyList<ConversionParityValidator.ExpectedSymbol> symbols) =>
        comment.Length > 0 && symbols.Any(symbol => Regex.IsMatch(comment,
            $@"(?<![A-Za-z0-9-]){Regex.Escape(symbol.Original)}(?![A-Za-z0-9-])", RegexOptions.IgnoreCase));

    // ── Merge ──────────────────────────────────────────────────────────────

    // Folds each reply value (imports plus member declarations) into the matching whole file.
    // Returns null when a reply cannot be merged safely; files not in the reply keep their content.
    internal static Dictionary<string, string>? Merge(
        IReadOnlyDictionary<string, string> files, IReadOnlyDictionary<string, string> reply, out string reason)
    {
        var merged = files.ToDictionary(pair => pair.Key, pair => pair.Value, StringComparer.Ordinal);
        if (reply.Count == 0) return Fail("the reply changed no file", out reason);
        foreach (var (path, patch) in reply)
        {
            if (!files.TryGetValue(path, out var original))
                return Fail($"the reply names a file that was not supplied: {path}", out reason);
            var result = MergeFile(original, patch ?? "", out reason);
            if (result is null) return null;
            merged[path] = result;
        }
        reason = "";
        return merged;
    }

    private static Dictionary<string, string>? Fail(string why, out string reason)
    {
        reason = why;
        return null;
    }

    internal static string? MergeFile(string original, string patch, out string reason)
    {
        reason = "";
        if (string.IsNullOrWhiteSpace(patch)) return Reject("the reply for a file is empty", out reason);
        if (patch.Contains("body omitted", StringComparison.Ordinal) || patch.Contains(OmittedInitializer, StringComparison.Ordinal))
            return Reject("the reply repeats an omitted body", out reason);
        var target = ParsePrimaryType(original);
        if (target is null) return Reject("the original class structure could not be read", out reason);

        var patchMasked = JavaSourceLexical.MaskNonCode(patch);
        // A whole file came back after all; the post-pass checks it like any other candidate.
        if (Regex.IsMatch(patchMasked, @"^\s*package\s", RegexOptions.Multiline)) return patch;

        var imports = new List<string>();
        var body = new StringBuilder(patchMasked);
        var text0 = new StringBuilder(patch);
        foreach (Match import in Regex.Matches(patchMasked, @"^\s*import\s+[^;]+;", RegexOptions.Multiline))
        {
            imports.Add(Regex.Replace(patch.Substring(import.Index, import.Length).Trim(), @"\s+", " "));
            for (var i = import.Index; i < import.Index + import.Length; i++)
                if (body[i] is not '\n' and not '\r') body[i] = text0[i] = ' ';
        }
        patch = text0.ToString();
        var members = ScanMembers(body.ToString(), 0, patchMasked.Length);
        if (members is null) return Reject("the reply is not a list of complete member declarations", out reason);
        if (members.Count == 0 && imports.Count == 0) return Reject("the reply changed nothing", out reason);

        var edits = new List<(int Start, int End, string Text)>();
        var memberIndent = target.Members.Count > 0
            ? Indent(original, target.Members[0].Start)
            : Indent(original, target.BodyClose) + "    ";
        var replaced = new HashSet<JavaMember>();
        var additions = new List<string>();
        // An initializer block has no name to match, so merging it could only duplicate or drop code.
        if (members.Any(member => member.Kind == MemberKind.Initializer))
            return Reject(InitializerReply, out reason);
        foreach (var member in members)
        {
            if (member.Kind == MemberKind.Field && target.Members.Any(existing => existing.Kind == MemberKind.Field
                    && existing.Variables.Intersect(member.Variables).Any()
                    && !existing.Variables.ToHashSet().SetEquals(member.Variables)))
                return Reject($"the reply redeclares only part of the field declaration with {member.Name}", out reason);
            var leadingStart = FirstNonWhitespace(patch, member.TriviaStart, member.Start);
            var text = Reindent(patch[LineStart(patch, leadingStart)..member.End], memberIndent);
            if (member.Kind == MemberKind.Type && member.Name == target.Name)
            {
                if (members.Count != 1) return Reject("the reply mixes a whole class with separate members", out reason);
                edits.Add((target.DeclarationStart, target.BodyClose + 1, Reindent(patch[LineStart(patch, leadingStart)..member.End], "")));
                continue;
            }
            var existing = FindExisting(target, member, members);
            if (existing is null)
            {
                additions.Add(text);
                continue;
            }
            if (!replaced.Add(existing)) return Reject($"the reply declares {member.Name} twice", out reason);
            var start = leadingStart < member.Start
                ? FirstNonWhitespace(original, existing.TriviaStart, existing.Start)
                : existing.Start;
            var lineStart = LineStart(original, start);
            if (lineStart >= existing.TriviaStart && original[lineStart..start].Trim().Length == 0) start = lineStart;
            else text = text.TrimStart();
            edits.Add((start, existing.End, text));
        }

        if (additions.Count > 0)
        {
            var closeLine = LineStart(original, target.BodyClose);
            var insertAt = original[closeLine..target.BodyClose].Trim().Length == 0 ? closeLine : target.BodyClose;
            var block = "\n" + string.Join("\n\n", additions) + "\n";
            if (insertAt == target.BodyClose) block += Indent(original, target.BodyClose);
            edits.Add((insertAt, insertAt, block));
        }

        var newImports = imports.Where(import => !HasImport(original, import)).Distinct(StringComparer.Ordinal).ToList();
        if (newImports.Count > 0) edits.Add(ImportEdit(original, target, newImports));

        var result = new StringBuilder(original);
        var ordered = edits.OrderByDescending(edit => edit.Start).ToList();
        for (var i = 1; i < ordered.Count; i++)
            if (ordered[i].End > ordered[i - 1].Start)
                return Reject("the reply's changes overlap", out reason);
        foreach (var edit in ordered)
            result.Remove(edit.Start, edit.End - edit.Start).Insert(edit.Start, edit.Text);
        return result.ToString();
    }

    private static string? Reject(string why, out string reason)
    {
        reason = why;
        return null;
    }

    // Same name and parameter types first; types that differ only by qualification (List<X> vs
    // java.util.List<X>) also count when unambiguous. Any other overload is added, never replaced.
    private static JavaMember? FindExisting(JavaType target, JavaMember member, List<JavaMember> reply)
    {
        switch (member.Kind)
        {
            case MemberKind.Field:
                return member.Variables.Count == 0 ? null : target.Members.FirstOrDefault(m =>
                    m.Kind == MemberKind.Field && m.Variables.ToHashSet().SetEquals(member.Variables));
            case MemberKind.Type:
                return target.Members.FirstOrDefault(m => m.Kind == member.Kind && m.Name == member.Name);
            case MemberKind.Method:
                var exact = target.Members.FirstOrDefault(m =>
                    m.Kind == MemberKind.Method && m.Name == member.Name && m.Parameters == member.Parameters);
                if (exact is not null) return exact;
                var unqualified = Unqualified(member.Parameters);
                var byTypes = target.Members.Where(m => m.Kind == MemberKind.Method && m.Name == member.Name
                    && Unqualified(m.Parameters) == unqualified).ToList();
                var replyByTypes = reply.Count(m => m.Kind == MemberKind.Method && m.Name == member.Name
                    && Unqualified(m.Parameters) == unqualified);
                return byTypes.Count == 1 && replyByTypes == 1 ? byTypes[0] : null;
            default:
                return null;
        }
    }

    private static string Unqualified(string parameters) =>
        Regex.Replace(parameters, @"(?<![\w$])(?:[A-Za-z_$][\w$]*\.)+(?=[A-Za-z_$])", "");

    private static int FirstNonWhitespace(string text, int from, int to)
    {
        for (var i = from; i < to; i++)
            if (!char.IsWhiteSpace(text[i])) return i;
        return to;
    }

    private static string Reindent(string text, string indent)
    {
        var lines = text.Replace("\r", "").TrimEnd().Split('\n');
        var common = lines.Where(l => l.Trim().Length > 0)
            .Select(l => l.Length - l.TrimStart(' ', '\t').Length)
            .DefaultIfEmpty(0).Min();
        return string.Join("\n", lines.Select(l => l.Trim().Length == 0 ? "" : indent + l[common..]));
    }

    private static bool HasImport(string original, string import)
    {
        var normalized = Regex.Replace(import, @"\s+", "");
        return Regex.Matches(JavaSourceLexical.MaskNonCode(original), @"^\s*import\s+[^;]+;", RegexOptions.Multiline)
            .Any(m => Regex.Replace(m.Value, @"\s+", "") == normalized);
    }

    private static (int, int, string) ImportEdit(string original, JavaType target, List<string> imports)
    {
        var head = JavaSourceLexical.MaskNonCode(original)[..target.DeclarationStart];
        var last = Regex.Matches(head, @"^\s*(?:import|package)\s+[^;]+;", RegexOptions.Multiline).LastOrDefault();
        var text = string.Join("\n", imports) + "\n";
        if (last is null) return (0, 0, text + "\n");
        var lineEnd = original.IndexOf('\n', last.Index + last.Length);
        var at = lineEnd < 0 ? original.Length : lineEnd + 1;
        return last.Value.TrimStart().StartsWith("package", StringComparison.Ordinal)
            ? (at, at, "\n" + text)
            : (at, at, text);
    }
}
