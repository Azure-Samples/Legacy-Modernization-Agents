namespace CobolToQuarkusMigration.Agents;

using CobolToQuarkusMigration.Helpers;
using System.Text;
using System.Text.RegularExpressions;

internal static class ConversionOutputGuard
{
    // A type declaration at the start of a line. Checking for the text "class " alone treats a
    // complete copybook conversion that is only an enum and a record as truncated.
    private static readonly Regex TypeDeclaration = new(
        @"^[ \t]*(?:(?:public|internal|private|protected|file|static|sealed|abstract|partial|readonly|ref|unsafe|new|final|strictfp|non-sealed)[ \t]+)*" +
        @"(?:record[ \t]+(?:class|struct)|class|record|struct|interface|enum|@interface)[ \t]+[A-Za-z_][A-Za-z0-9_]*",
        RegexOptions.Multiline | RegexOptions.Compiled);

    internal static bool DeclaresType(string? code) =>
        !string.IsNullOrEmpty(code) && TypeDeclaration.IsMatch(code);

    // How a strict model words a refusal: "conversion is blocked by missing runtime contracts",
    // "ORDVALID conversion is blocked by two dependencies".
    private static readonly Regex RefusalStatement = new(
        @"\bconversion\s+(?:is\s+|was\s+|remains\s+)?blocked\b",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    /// <summary>The reply says, in so many words, that the model declined to convert.</summary>
    internal static bool StatesRefusal(string? reply) =>
        !string.IsNullOrWhiteSpace(reply) && RefusalStatement.IsMatch(reply);

    private const int QuotedRefusalLimit = 4000;

    /// <summary>
    /// The follow-up appended to the original request when the model declined to convert. A chunk is
    /// asked for the fragment its chunk instructions describe, not for a complete compilation unit.
    /// </summary>
    internal static string RefusalRetryPrompt(string language, string reply, bool chunk = false) =>
        Environment.NewLine + PromptLoader.LoadSectionValidated("RektContext", "ConversionRefusalRetry",
            new Dictionary<string, string>
            {
                ["Subject"] = chunk ? "THIS CHUNK" : "THIS PROGRAM",
                ["Deliverable"] = chunk
                    ? $"the {language} code this chunk requires, exactly as the chunk instructions above describe,"
                    : $"the complete {language} compilation unit",
                ["OpenQuestionsPlacement"] = chunk
                    ? "directly above the class declaration, or at the start of the fragment when this chunk has no class declaration"
                    : "directly above the class declaration",
                ["Reply"] = reply.Length <= QuotedRefusalLimit ? reply.Trim() : reply[..QuotedRefusalLimit].TrimEnd() + " …",
            });

    internal const string ChunkDeclinedReason =
        "MODEL_DECLINED — the model refused to convert this chunk, also when asked a second time; its reasons are kept in the raw response.";

    internal static string ExtractFencedCode(string input, params string[] languageMarkers)
    {
        foreach (var marker in languageMarkers)
        {
            var startIndex = input.IndexOf(marker, StringComparison.OrdinalIgnoreCase);
            if (startIndex < 0)
            {
                continue;
            }

            startIndex += marker.Length;
            var endIndex = input.IndexOf("```", startIndex, StringComparison.Ordinal);
            return (endIndex >= 0
                    ? input[startIndex..endIndex]
                    : input[startIndex..])
                .Trim();
        }

        return input;
    }

    internal static bool IsUsableChunk(
        string? code,
        string primaryStructure,
        string secondaryStructure,
        string language,
        bool requireStructure,
        out string reason)
    {
        if (string.IsNullOrWhiteSpace(code))
        {
            reason = "EMPTY_LLM_RESPONSE — model returned no usable output (likely provider timeout / 0-token response). Re-run with ENABLE_REKT_CONTEXT=true and a smaller chunk threshold.";
            return false;
        }

        if (requireStructure)
        {
            var hasPrimaryStructure = code.Contains(primaryStructure, StringComparison.Ordinal);
            var hasSecondaryStructure = code.Contains(secondaryStructure, StringComparison.Ordinal);
            var opens = code.Count(c => c == '{');
            var closes = code.Count(c => c == '}');

            if ((!hasPrimaryStructure && !hasSecondaryStructure) || (opens == 0 && closes == 0))
            {
                var reasonLanguage = language.Equals("C#", StringComparison.OrdinalIgnoreCase)
                    ? "CSHARP"
                    : language.ToUpperInvariant();
                reason = $"NO_{reasonLanguage}_STRUCTURE — model emitted prose or non-{language} content. Re-run with full REKT context enabled.";
                return false;
            }
        }

        reason = string.Empty;
        return true;
    }

    internal static string EscapeBlockCommentContent(string? content)
    {
        return string.IsNullOrWhiteSpace(content)
            ? "(no output)"
            : content.Replace("*/", "* /", StringComparison.Ordinal);
    }

    internal static bool ShouldCreateWholeFileStub(
        string code,
        bool hasClass,
        int openingBraces,
        int closingBraces)
    {
        return !hasClass
            || code.Trim().Length < 40
            || openingBraces != closingBraces;
    }

    internal static string BuildChunkDiagnosticStub(
        string language,
        string sourceFile,
        int chunkIndex,
        int totalChunks,
        int startLine,
        int endLine,
        string reason)
    {
        var reportStem = Path.GetFileNameWithoutExtension(sourceFile);
        var stub = new StringBuilder();
        stub.AppendLine("// ═════════════════════════════════════════════════════════════════════");
        stub.AppendLine($"// ⚠ CHUNK CONVERSION DID NOT PRODUCE USABLE {language}");
        stub.AppendLine("// ═════════════════════════════════════════════════════════════════════");
        stub.AppendLine($"// Source COBOL: {sourceFile}");
        stub.AppendLine($"// Chunk: {chunkIndex + 1}/{totalChunks} (lines {startLine}-{endLine})");
        stub.AppendLine($"// Reason: {reason}");
        stub.AppendLine("//");
        stub.AppendLine("// What to do");
        stub.AppendLine("// ──────────");
        stub.AppendLine("// 1. Verify ENABLE_REKT_CONTEXT=true in the environment.");
        stub.AppendLine("// 2. Confirm full-fidelity REKT artifacts exist under");
        stub.AppendLine($"//    output/rekt/{reportStem}.cbl.report/");
        stub.AppendLine("// 3. Re-run the conversion for just this program.");
        stub.AppendLine("// ═════════════════════════════════════════════════════════════════════");
        return stub.ToString();
    }

    internal static string BuildWholeFileDiagnosticStub(
        string language,
        string reason,
        string originalOutput)
    {
        var stub = new StringBuilder();
        stub.AppendLine("// ═════════════════════════════════════════════════════════════════════");
        stub.AppendLine($"// ⚠ CONVERSION DID NOT PRODUCE USABLE {language}");
        stub.AppendLine("// ═════════════════════════════════════════════════════════════════════");
        stub.AppendLine($"// This file is a placeholder because the model did not return a usable {language} class.");
        stub.AppendLine("// The pipeline keeps this file so the failed conversion remains visible.");
        stub.AppendLine("//");
        stub.AppendLine($"// Reason: {reason}");
        stub.AppendLine("//");
        stub.AppendLine("// What to do");
        stub.AppendLine("// ──────────");
        stub.AppendLine("// 1. Check the 'Unusable Conversions' table in migration-report.md.");
        stub.AppendLine("// 2. Resolve any missing copybooks, run './doctor.sh rekt-full', and re-convert.");
        stub.AppendLine("// 3. For 0-token responses, retry with chunking or a provider with a higher output budget.");
        stub.AppendLine("// 4. Review migration-conversation-log.md for the raw prompt and response.");
        stub.AppendLine("// ═════════════════════════════════════════════════════════════════════");
        stub.AppendLine();
        stub.AppendLine("// Original output is preserved below for debugging.");
        stub.AppendLine("/*");
        stub.AppendLine(EscapeBlockCommentContent(originalOutput));
        stub.AppendLine("*/");
        return stub.ToString();
    }
}
