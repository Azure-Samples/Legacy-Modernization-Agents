namespace Starforge.Cobol.Preprocessing;

public enum LibraryFamily
{
    Cobol,
    Panvalet,
    Librarian,
    Customer,
    Unknown,
}

public enum LibraryDirectiveSupport
{
    Supported,
    RecognizedUnsupported,
    UnknownSuspected,
}

public enum LibraryDirectiveKind
{
    Include,
    Comment,
    ControlOrDeck,
    Unknown,
}

// One library or preprocessor directive detected in its original raw source coordinates before column slicing.
public sealed record LibraryDirective(
    int Line,
    int StartColumn,
    int EndColumn,
    string RawDirective,
    string? MemberName,
    LibraryFamily Family,
    LibraryDirectiveKind Kind,
    LibraryDirectiveSupport Support,
    string? DiagnosticCode = null,
    string? DiagnosticMessage = null,
    bool HandledByExpander = false);

// Non-destructive raw-line detector for Panvalet, CA Librarian, and registered customer library directives.
// Runs before COBOL sequence-number stripping so column-1 cards are never sliced into bogus indicator/syntax tokens.
public static class LibraryDirectiveScanner
{
    private const int FixedProgramAreaEnd = 72;

    private static readonly HashSet<string> KnownPanvaletDirectives = new(StringComparer.OrdinalIgnoreCase)
    {
        "++ADD", "++UPDATE", "++DELETE", "++REPLACE", "++CONTROL", "++OPTION", "++PARAM",
        "++WRITE", "++SELECT", "++RENAME", "++STATUS", "++LEVEL", "++FORMAT", "++PASS",
        "++USER", "++EXEC", "++C", "++ID", "++PRINT", "++PUNCH", "++COPY", "++ALLOCATE",
        "++ATTACH", "++INSERT", "++RESTORE", "++DUMP", "++AUDIT", "++COMMENT", "++SUPPRESS",
        "++UNLOCK", "++LOCK", "++TRANSFER", "++ATTRIBUTE",
    };

    private static readonly HashSet<string> KnownLibrarianDirectives = new(StringComparer.OrdinalIgnoreCase)
    {
        "-OPT", "-ADD", "-UPD", "-DEL", "-REP", "-SEL", "-EMOD", "-END", "-DESC",
        "-PGMR", "-HST", "-LANG", "-PUNCH", "-AUX", "-INS", "-DLM", "-EDIT", "-SCAN", "-COPYR",
    };

    public static IReadOnlyList<LibraryDirective> Scan(
        IReadOnlyList<string> rawLines,
        bool fixedFormat = true,
        IReadOnlySet<string>? registeredIncludeWords = null)
    {
        var list = new List<LibraryDirective>();
        var openQuote = '\0';
        for (var i = 0; i < rawLines.Count; i++)
        {
            var raw = rawLines[i];
            var isContinuation = fixedFormat && raw.Length >= 7 && raw[6] == '-';
            if (openQuote != '\0' && isContinuation)
            {
                openQuote = AdvanceQuote(raw, 7, Math.Min(raw.Length, FixedProgramAreaEnd), openQuote);
                continue;
            }

            openQuote = '\0';
            if (InspectLine(i + 1, raw, fixedFormat, registeredIncludeWords) is { } directive)
            {
                list.Add(directive);
                continue;
            }

            if (fixedFormat)
            {
                if (raw.Length >= 7 && raw[6] is not ('*' or '/'))
                {
                    openQuote = AdvanceQuote(raw, 7, Math.Min(raw.Length, FixedProgramAreaEnd), '\0');
                }
            }
            else
            {
                openQuote = AdvanceQuote(raw, 0, raw.Length, '\0');
            }
        }

        return list;
    }

    public static LibraryDirective? InspectLine(
        int lineNumber,
        string rawLine,
        bool fixedFormat = true,
        IReadOnlySet<string>? registeredIncludeWords = null)
    {
        var areaEnd = fixedFormat ? Math.Min(rawLine.Length, FixedProgramAreaEnd) : rawLine.Length;
        var first = FirstNonBlank(rawLine, 0, areaEnd);
        if (first < 0)
        {
            return null;
        }

        // Panvalet comment cards start at column 1 with *++ and may hold any character in column 7.
        if (first == 0 && areaEnd >= 3 && rawLine.AsSpan(0, 3).Equals("*++", StringComparison.Ordinal))
        {
            return new LibraryDirective(
                lineNumber, 1, areaEnd, "*++", null,
                LibraryFamily.Panvalet, LibraryDirectiveKind.Comment, LibraryDirectiveSupport.Supported);
        }

        if (fixedFormat)
        {
            if (first < 6)
            {
                if (InspectAt(lineNumber, rawLine, first, areaEnd, inSequenceArea: true, registeredIncludeWords) is { } col1)
                {
                    return col1;
                }

                // Ordinary sequence area in columns 1-6: respect column 7 comment/continuation indicators before checking Area A/B.
                if (rawLine.Length < 7 || rawLine[6] is '*' or '/' or '-')
                {
                    return null;
                }

                var areaStart = FirstNonBlank(rawLine, 7, areaEnd);
                return areaStart < 0
                    ? null
                    : InspectAt(lineNumber, rawLine, areaStart, areaEnd, inSequenceArea: false, registeredIncludeWords);
            }

            // Column 7 (index 6) holds COBOL indicators; '-' in column 7 is always COBOL continuation, never CA Librarian.
            if (first == 6)
            {
                if (rawLine[6] is '*' or '/' or '-' or '>')
                {
                    return null;
                }

                var areaStart = FirstNonBlank(rawLine, 7, areaEnd);
                return areaStart < 0
                    ? null
                    : InspectAt(lineNumber, rawLine, areaStart, areaEnd, inSequenceArea: false, registeredIncludeWords);
            }

            return InspectAt(lineNumber, rawLine, first, areaEnd, inSequenceArea: false, registeredIncludeWords);
        }

        if (rawLine.AsSpan(first, areaEnd - first).StartsWith("*>", StringComparison.Ordinal))
        {
            return null;
        }

        return InspectAt(lineNumber, rawLine, first, areaEnd, inSequenceArea: first == 0, registeredIncludeWords);
    }

    private static LibraryDirective? InspectAt(
        int lineNumber,
        string rawLine,
        int start,
        int areaEnd,
        bool inSequenceArea,
        IReadOnlySet<string>? registeredIncludeWords)
    {
        var effectiveEnd = StripInlineComment(rawLine, start, areaEnd);
        var tokenEnd = ScanTokenEnd(rawLine, start, effectiveEnd);
        if (tokenEnd <= start)
        {
            return null;
        }

        var token = rawLine.Substring(start, tokenEnd - start);
        var startCol = start + 1;
        var endCol = TrimTrailingBlankColumn(rawLine, start, effectiveEnd);

        // 1. Registered customer-specific library include aliases (DialectRules.CopyAlias) in col 1-6 or Area A/B.
        if (registeredIncludeWords is not null && registeredIncludeWords.Contains(token))
        {
            var upperAlias = token.ToUpperInvariant();
            if (TryParseIncludeOperand(rawLine, tokenEnd, effectiveEnd, out var aliasMember, out var aliasHasParams))
            {
                return new LibraryDirective(
                    lineNumber, startCol, endCol, upperAlias, aliasMember,
                    LibraryFamily.Customer, LibraryDirectiveKind.Include, LibraryDirectiveSupport.Supported);
            }

            if (inSequenceArea || aliasHasParams)
            {
                return new LibraryDirective(
                    lineNumber, startCol, endCol, upperAlias, aliasMember,
                    LibraryFamily.Customer, LibraryDirectiveKind.Include, LibraryDirectiveSupport.RecognizedUnsupported,
                    aliasHasParams ? "unsupported-library-directive" : "malformed-include-directive",
                    aliasHasParams
                        ? $"Library directive {upperAlias} parameter substitution is not supported"
                        : $"Library directive {upperAlias} requires a single member name");
            }

            return null;
        }

        // 2. CA Panvalet directives (++INCLUDE, ++CONTROL, ++OPTION, ...).
        if (token.StartsWith("++", StringComparison.Ordinal) && token.Length > 2 && char.IsAsciiLetterOrDigit(token[2]))
        {
            var upper = token.ToUpperInvariant();
            if (upper == "++INCLUDE")
            {
                if (TryParseIncludeOperand(rawLine, tokenEnd, effectiveEnd, out var member, out var hasParams))
                {
                    return new LibraryDirective(
                        lineNumber, startCol, endCol, "++INCLUDE", member,
                        LibraryFamily.Panvalet, LibraryDirectiveKind.Include, LibraryDirectiveSupport.Supported);
                }

                return new LibraryDirective(
                    lineNumber, startCol, endCol, "++INCLUDE", member,
                    LibraryFamily.Panvalet, LibraryDirectiveKind.Include, LibraryDirectiveSupport.RecognizedUnsupported,
                    hasParams ? "unsupported-library-directive" : "malformed-include-directive",
                    hasParams
                        ? "Panvalet ++INCLUDE parameter substitution is not supported; expand library parameters before scanning"
                        : "Panvalet ++INCLUDE requires a single member name");
            }

            if (KnownPanvaletDirectives.Contains(upper))
            {
                return new LibraryDirective(
                    lineNumber, startCol, endCol, upper, null,
                    LibraryFamily.Panvalet, LibraryDirectiveKind.ControlOrDeck, LibraryDirectiveSupport.RecognizedUnsupported,
                    "unsupported-library-directive",
                    $"Panvalet directive {upper} is not supported; preprocess or strip library control cards before scanning");
            }

            return new LibraryDirective(
                lineNumber, startCol, endCol, upper, null,
                LibraryFamily.Panvalet, LibraryDirectiveKind.Unknown, LibraryDirectiveSupport.UnknownSuspected,
                "unknown-library-directive",
                $"Suspected Panvalet directive {upper} is not recognized");
        }

        // 3. CA Librarian include directives (-INC and -COPY) in col 1-6 or Area A/B.
        if (token.Equals("-INC", StringComparison.OrdinalIgnoreCase))
        {
            if (TryParseIncludeOperand(rawLine, tokenEnd, effectiveEnd, out var member, out var hasParams))
            {
                return new LibraryDirective(
                    lineNumber, startCol, endCol, "-INC", member,
                    LibraryFamily.Librarian, LibraryDirectiveKind.Include, LibraryDirectiveSupport.Supported);
            }

            return new LibraryDirective(
                lineNumber, startCol, endCol, "-INC", member,
                LibraryFamily.Librarian, LibraryDirectiveKind.Include, LibraryDirectiveSupport.RecognizedUnsupported,
                hasParams ? "unsupported-library-directive" : "malformed-include-directive",
                hasParams
                    ? "CA Librarian -INC parameter operands are not supported"
                    : "CA Librarian -INC requires a single member name");
        }

        if (token.Equals("-COPY", StringComparison.OrdinalIgnoreCase))
        {
            return InspectDashCopy(lineNumber, rawLine, tokenEnd, effectiveEnd, startCol, endCol);
        }

        // 4. CA Librarian deck/control cards (-OPT, -ADD, -EMOD, ...) in library card position.
        if (inSequenceArea && KnownLibrarianDirectives.Contains(token))
        {
            var upper = token.ToUpperInvariant();
            return new LibraryDirective(
                lineNumber, startCol, endCol, upper, null,
                LibraryFamily.Librarian, LibraryDirectiveKind.ControlOrDeck, LibraryDirectiveSupport.RecognizedUnsupported,
                "unsupported-library-directive",
                $"CA Librarian directive {upper} is not supported; preprocess or strip library control cards before scanning");
        }

        // 5. Suspected unknown directives: '%' preprocessor directives anywhere at statement start, or column-1 '-'/'+'
        // cards that cannot be a 6-character COBOL sequence tag.
        if (token.Length >= 2 && token[0] == '%' && char.IsAsciiLetter(token[1]))
        {
            var upper = token.ToUpperInvariant();
            return new LibraryDirective(
                lineNumber, startCol, endCol, upper, null,
                LibraryFamily.Unknown, LibraryDirectiveKind.Unknown, LibraryDirectiveSupport.UnknownSuspected,
                "unknown-library-directive",
                $"Suspected preprocessor directive {upper} is not recognized");
        }

        if (inSequenceArea && start == 0 && token.Length >= 3 && token[0] is '-' or '+' && char.IsAsciiLetter(token[1]) && char.IsAsciiLetter(token[2])
            && LooksLikeColumnOneDirectiveCard(rawLine, tokenEnd, effectiveEnd))
        {
            var upper = token.ToUpperInvariant();
            var family = token[0] == '-' ? LibraryFamily.Librarian : LibraryFamily.Unknown;
            return new LibraryDirective(
                lineNumber, startCol, endCol, upper, null,
                family, LibraryDirectiveKind.Unknown, LibraryDirectiveSupport.UnknownSuspected,
                "unknown-library-directive",
                $"Suspected column-1 library directive {upper} is not recognized");
        }

        return null;
    }

    private static LibraryDirective InspectDashCopy(int lineNumber, string rawLine, int afterWord, int effectiveEnd, int startCol, int endCol)
    {
        var rest = TrimTrailingPeriod(rawLine.AsSpan(afterWord, effectiveEnd - afterWord).Trim());
        if (rest.IsEmpty)
        {
            return new LibraryDirective(
                lineNumber, startCol, endCol, "-COPY", null,
                LibraryFamily.Librarian, LibraryDirectiveKind.Include, LibraryDirectiveSupport.RecognizedUnsupported,
                "malformed-include-directive", "-COPY requires a member name");
        }

        var parts = SplitSimpleWords(rest);
        if (parts.Count == 1 && IsValidMemberToken(parts[0]))
        {
            return new LibraryDirective(
                lineNumber, startCol, endCol, "-COPY", Unquote(parts[0]),
                LibraryFamily.Librarian, LibraryDirectiveKind.Include, LibraryDirectiveSupport.Supported);
        }

        if (parts.Count == 3 && IsValidMemberToken(parts[0]) && parts[1].Equals("-PRE", StringComparison.OrdinalIgnoreCase))
        {
            var member = Unquote(parts[0]);
            return new LibraryDirective(
                lineNumber, startCol, endCol, "-COPY", member,
                LibraryFamily.Librarian, LibraryDirectiveKind.Include, LibraryDirectiveSupport.RecognizedUnsupported,
                "copy-prefix-unsupported",
                $"-COPY {member.ToUpperInvariant()} -PRE {parts[2]} needs this site's prefix rule; the copybook was not expanded",
                HandledByExpander: true);
        }

        return new LibraryDirective(
            lineNumber, startCol, endCol, "-COPY", parts.Count > 0 ? Unquote(parts[0]) : null,
            LibraryFamily.Librarian, LibraryDirectiveKind.Include, LibraryDirectiveSupport.RecognizedUnsupported,
            "malformed-include-directive", "-COPY has unsupported operands");
    }

    private static bool TryParseIncludeOperand(
        string rawLine,
        int afterDirective,
        int effectiveEnd,
        out string? memberName,
        out bool hasParameters)
    {
        memberName = null;
        hasParameters = false;
        var span = TrimTrailingPeriod(rawLine.AsSpan(afterDirective, effectiveEnd - afterDirective).Trim());
        if (span.IsEmpty)
        {
            return false;
        }

        if (span[0] is '\'' or '"')
        {
            var quote = span[0];
            var close = span[1..].IndexOf(quote);
            if (close <= 0)
            {
                return false;
            }

            memberName = span.Slice(1, close).ToString();
            var tail = span[(close + 2)..].Trim();
            if (!tail.IsEmpty)
            {
                hasParameters = tail[0] == ',';
                return false;
            }

            return true;
        }

        var comma = span.IndexOf(',');
        if (comma >= 0)
        {
            memberName = comma > 0 ? span[..comma].Trim().ToString() : null;
            hasParameters = true;
            return false;
        }

        for (var i = 0; i < span.Length; i++)
        {
            if (char.IsWhiteSpace(span[i]) || span[i] is '(' or ')' or ':' or ';')
            {
                return false;
            }
        }

        memberName = span.ToString();
        return memberName.Length > 0;
    }

    // Distinguishes a column-1 directive card (e.g. "+INCLUDE MYCOPY", "-MYCARD OPT", "-END") from a 6-column sequence
    // tag on an ordinary COBOL line (e.g. "-CHG01 MOVE A TO B." where token fits in cols 1-6 and col 7 is a valid indicator).
    private static bool LooksLikeColumnOneDirectiveCard(string rawLine, int tokenEnd, int effectiveEnd)
    {
        if (tokenEnd > 6)
        {
            return true;
        }

        if (FirstNonBlank(rawLine, 6, effectiveEnd) < 0)
        {
            return true;
        }

        return rawLine.Length >= 7 && rawLine[6] is not (' ' or '*' or '/' or '-' or 'D' or 'd');
    }

    private static ReadOnlySpan<char> TrimTrailingPeriod(ReadOnlySpan<char> span)
        => span.Length > 0 && span[^1] == '.' ? span[..^1].TrimEnd() : span;

    private static bool IsValidMemberToken(string token)
    {
        if (token.Length >= 3 && token[0] is '\'' or '"' && token[^1] == token[0])
        {
            return true;
        }

        return token.Length > 0 && !token.Any(c => c is ',' or '(' or ')' or ':' or ';' or '\'' or '"');
    }

    private static string Unquote(string token)
        => token.Length >= 2 && token[0] is '\'' or '"' && token[^1] == token[0] ? token[1..^1] : token;

    private static List<string> SplitSimpleWords(ReadOnlySpan<char> span)
    {
        var list = new List<string>(3);
        var i = 0;
        while (i < span.Length)
        {
            while (i < span.Length && char.IsWhiteSpace(span[i]))
            {
                i++;
            }

            if (i >= span.Length)
            {
                break;
            }

            if (span[i] is '\'' or '"')
            {
                var q = span[i];
                var close = span[(i + 1)..].IndexOf(q);
                var end = close < 0 ? span.Length : i + close + 2;
                list.Add(span[i..end].ToString());
                i = end;
                continue;
            }

            var j = i;
            while (j < span.Length && !char.IsWhiteSpace(span[j]))
            {
                j++;
            }

            list.Add(span[i..j].ToString());
            i = j;
        }

        return list;
    }

    private static int ScanTokenEnd(string text, int start, int end)
    {
        var i = start;
        while (i < end)
        {
            var c = text[i];
            if (char.IsWhiteSpace(c) || c is ',' or ';' or '(' or ')' or ':' or '\'' or '"')
            {
                break;
            }

            if (c == '.' && (i + 1 >= end || char.IsWhiteSpace(text[i + 1])))
            {
                break;
            }

            i++;
        }

        return i;
    }

    private static int StripInlineComment(string text, int start, int end)
    {
        var quote = '\0';
        for (var i = start; i < end; i++)
        {
            var c = text[i];
            if (quote != '\0')
            {
                if (c == quote)
                {
                    if (i + 1 < end && text[i + 1] == quote)
                    {
                        i++;
                    }
                    else
                    {
                        quote = '\0';
                    }
                }
            }
            else if (c is '\'' or '"')
            {
                quote = c;
            }
            else if (c == '*' && i + 1 < end && text[i + 1] == '>' && (i == start || char.IsWhiteSpace(text[i - 1])))
            {
                return i;
            }
        }

        return end;
    }

    private static int TrimTrailingBlankColumn(string text, int start, int end)
    {
        var last = end;
        while (last > start + 1 && char.IsWhiteSpace(text[last - 1]))
        {
            last--;
        }

        return Math.Max(start + 1, last);
    }

    private static int FirstNonBlank(string text, int from, int to)
    {
        var limit = Math.Min(text.Length, to);
        for (var i = from; i < limit; i++)
        {
            if (text[i] != ' ')
            {
                return i;
            }
        }

        return -1;
    }

    private static char AdvanceQuote(string text, int from, int to, char quote)
    {
        var limit = Math.Min(text.Length, to);
        for (var i = from; i < limit; i++)
        {
            var c = text[i];
            if (quote != '\0')
            {
                if (c == quote)
                {
                    if (i + 1 < limit && text[i + 1] == quote)
                    {
                        i++;
                    }
                    else
                    {
                        quote = '\0';
                    }
                }
            }
            else if (c is '\'' or '"')
            {
                quote = c;
            }
            else if (c == '*' && i + 1 < limit && text[i + 1] == '>' && (i == from || text[i - 1] == ' '))
            {
                break;
            }
        }

        return quote;
    }
}
