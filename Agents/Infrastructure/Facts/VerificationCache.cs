using System.Collections.Concurrent;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

// Per-assessment memoization shared across strict, assisted and input-inventory passes.
// Never outlives a single assessment, so file edits between assessments are always observed.
internal sealed class VerificationCache
{
    private static readonly AsyncLocal<VerificationCache?> Scope = new();

    private readonly ConcurrentDictionary<string, (string Sha256, bool Placeholder, byte[] Bytes)> _files = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, string[]> _utf8Lines = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, string[]> _latin1Lines = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, IReadOnlyDictionary<string, string?>> _copybookData = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, JsonElement> _jsonRoots = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, DependencyEvidence?> _rawEvidence = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, DependencyEvidence?> _resolvedEvidence = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, string?> _closureParticipantProblems = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, string> _inventoryHashes = new(StringComparer.Ordinal);

    public static VerificationCache? Current => Scope.Value;

    // Reuses an outer assessment cache when nested calls run inside EstateReadiness, otherwise scopes a fresh one.
    public static IDisposable EnsureScope()
    {
        if (Scope.Value is not null) return NoopDisposable.Instance;
        Scope.Value = new VerificationCache();
        return new ClearScope();
    }

    public (string Hash, bool Placeholder) FileHashAndPlaceholder(string path)
    {
        var entry = ReadFile(path);
        return (entry.Sha256, entry.Placeholder);
    }

    public byte[] ReadAllBytes(string path) => ReadFile(path).Bytes;

    private (string Sha256, bool Placeholder, byte[] Bytes) ReadFile(string path)
    {
        var full = Path.GetFullPath(path);
        return _files.GetOrAdd(full, static p =>
        {
            var bytes = File.ReadAllBytes(p);
            var hash = Convert.ToHexString(SHA256.HashData(bytes));
            var text = Encoding.UTF8.GetString(bytes);
            return (hash, DependencyEvidenceGate.ContainsPlaceholderText(text, p), bytes);
        });
    }

    public string[] ReadAllLinesUtf8(string path) =>
        _utf8Lines.GetOrAdd(Path.GetFullPath(path), static p => File.ReadAllLines(p));

    public string[] ReadAllLinesLatin1(string path) =>
        _latin1Lines.GetOrAdd(Path.GetFullPath(path), static p => File.ReadAllLines(p, Encoding.Latin1));

    public IReadOnlyDictionary<string, string?> GetOrAddCopybookData(
        string path, Func<string, IReadOnlyDictionary<string, string?>> factory) =>
        _copybookData.GetOrAdd(Path.GetFullPath(path), factory);

    public JsonElement ParseJsonRoot(string path) =>
        _jsonRoots.GetOrAdd(Path.GetFullPath(path), p =>
        {
            using var document = JsonDocument.Parse(ReadFile(p).Bytes);
            return document.RootElement.Clone();
        });

    public DependencyEvidence? GetOrAddRawEvidence(string path, Func<string, DependencyEvidence?> loader) =>
        _rawEvidence.GetOrAdd(Path.GetFullPath(path), loader);

    public DependencyEvidence? GetOrAddResolvedEvidence(
        string factsDirectory, string relativePath, string? sourceRoot, Func<DependencyEvidence?> loader) =>
        _resolvedEvidence.GetOrAdd(
            $"{Path.GetFullPath(factsDirectory)}\0{relativePath}\0{(sourceRoot is null ? "" : Path.GetFullPath(sourceRoot))}",
            _ => loader());

    public string? GetOrAddClosureParticipantsProblem(
        string closurePath, string estate, string sourceRoot, Func<string?> evaluator) =>
        _closureParticipantProblems.GetOrAdd(
            $"{Path.GetFullPath(closurePath)}\0{estate}\0{Path.GetFullPath(sourceRoot)}",
            _ => evaluator());

    public string GetOrAddInventoryHash(string key, Func<string> compute) =>
        _inventoryHashes.GetOrAdd(key, _ => compute());

    private sealed class ClearScope : IDisposable
    {
        public void Dispose() => Scope.Value = null;
    }

    private sealed class NoopDisposable : IDisposable
    {
        public static readonly NoopDisposable Instance = new();
        public void Dispose() { }
    }
}
