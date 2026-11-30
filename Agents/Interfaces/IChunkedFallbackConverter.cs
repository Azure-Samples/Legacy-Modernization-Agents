using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Agents.Interfaces;

/// <summary>
/// A whole-program converter that hands a program to chunked conversion when its assembled
/// prompt exceeds the model's context budget (<see cref="Helpers.ContextWindowBudget"/>).
/// </summary>
public interface IChunkedFallbackConverter
{
    /// <summary>
    /// Converts one program in chunks of the given sizes and returns the assembled file, or null on failure.
    /// When unset, an over-budget program is sent whole as before.
    /// </summary>
    Func<CobolFile, ChunkingSettings, Task<CodeFile?>>? ChunkedConversionFallback { get; set; }
}
