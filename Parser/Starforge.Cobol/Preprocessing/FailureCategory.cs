namespace Starforge.Cobol.Preprocessing;

// Explicit four-class failure taxonomy shared across preprocessing, resolution, parsing, and semantic analysis.
// Kept free of COBOL lexer/AST types so it can move unchanged into a shared Starforge.Preprocessing assembly.
public enum FailureCategory
{
    Preprocessor,
    Resolution,
    Parser,
    Semantic,
}

public static class FailureClassifier
{
    private static readonly HashSet<string> PreprocessorCodes = new(StringComparer.Ordinal)
    {
        "unsupported-library-directive",
        "unknown-library-directive",
        "malformed-include-directive",
        "copy-prefix-unsupported",
        "malformed-copy-statement",
        "malformed-replace-statement",
        "copy-period-expected",
        "copy-idms-level-unsupported",
        "replacing-no-match",
        "cbl-process-statement",
    };

    private static readonly HashSet<string> ResolutionCodes = new(StringComparer.Ordinal)
    {
        "missing-copybook",
        "copy-cycle",
        "copy-depth-exceeded",
        "copybook-read-error",
    };

    private static readonly HashSet<string> SemanticCodes = new(StringComparer.Ordinal)
    {
        "fd-without-select",
        "redefines-target-not-found",
        "picture-on-group",
        "missing-picture",
        "usage-picture-mismatch",
        "redefines-larger",
        "redefines-not-adjacent",
        "binary-too-many-digits",
        "missing-renames",
        "renames-target-not-found",
        "renames-order",
        "unresolved-file-name",
        "ambiguous-data-name",
        "unresolved-data-name",
        "unresolved-procedure-name",
        "ambiguous-procedure-name",
        "cics-unknown-option",
        "cics-option-missing-argument",
        "cics-option-unexpected-argument",
        "cics-duplicate-option",
        "dli-unknown-option",
    };

    public static FailureCategory Classify(string code)
    {
        if (PreprocessorCodes.Contains(code))
        {
            return FailureCategory.Preprocessor;
        }

        if (ResolutionCodes.Contains(code))
        {
            return FailureCategory.Resolution;
        }

        if (SemanticCodes.Contains(code))
        {
            return FailureCategory.Semantic;
        }

        return FailureCategory.Parser;
    }
}
