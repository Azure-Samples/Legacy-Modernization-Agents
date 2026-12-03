using System.IO;
using System.Text.Json.Serialization;

namespace CobolToQuarkusMigration.Models;

/// <summary>
/// Represents the target language for code conversion.
/// </summary>
[JsonConverter(typeof(JsonStringEnumConverter))]
public enum TargetLanguage
{
    /// <summary>
    /// Java with Quarkus framework.
    /// </summary>
    Java,

    /// <summary>
    /// C# with .NET.
    /// </summary>
    CSharp
}

/// <summary>
/// Represents the application settings.
/// </summary>
public class AppSettings
{
    /// <summary>
    /// Gets or sets the AI settings.
    /// </summary>
    public AISettings AISettings { get; set; } = new AISettings();

    /// <summary>
    /// Gets or sets the application-specific settings.
    /// </summary>
    public ApplicationSettings ApplicationSettings { get; set; } = new ApplicationSettings();

    /// <summary>
    /// Gets or sets the chunking settings for large file processing.
    /// </summary>
    public ChunkingSettings ChunkingSettings { get; set; } = new ChunkingSettings();

    /// <summary>
    /// Gets or sets the conversion settings for naming and consistency.
    /// </summary>
    public ConversionSettings ConversionSettings { get; set; } = new ConversionSettings();

    /// <summary>
    /// Gets or sets the chat logging settings.
    /// </summary>
    public ChatLoggingSettings ChatLogging { get; set; } = new ChatLoggingSettings();

    /// <summary>
    /// Gets or sets the API call logging settings.
    /// </summary>
    public ApiCallLoggingSettings ApiCallLogging { get; set; } = new ApiCallLoggingSettings();

    /// <summary>
    /// Gets or sets the assembly settings for file organization, namespaces, and class splitting.
    /// Controls how converted code is organized into files, packages/namespaces, and classes.
    /// </summary>
    public AssemblySettings AssemblySettings { get; set; } = new AssemblySettings();

    /// <summary>
    /// Gets or sets the compile gate settings: building generated C# and repairing compiler errors.
    /// </summary>
    public CompileGateSettings CompileGate { get; set; } = new CompileGateSettings();

    /// <summary>
    /// Gets or sets how programs that fail conversion parity are repaired.
    /// </summary>
    public ParityRepairSettings ParityRepair { get; set; } = new ParityRepairSettings();

    /// <summary>
    /// Gets or sets how jobs are generated from the JCL in the source: .NET jobs for C#, Spring Batch for Java.
    /// </summary>
    public JclJobsSettings JclJobs { get; set; } = new JclJobsSettings();

    /// <summary>
    /// Gets or sets the model profile for code-conversion agents (all model families).
    /// Loaded from appsettings.json "ModelProfile" section.
    /// </summary>
    public ModelProfileSettings ModelProfile { get; set; } = new ModelProfileSettings();

    /// <summary>
    /// Gets or sets the model profile for Chat Completions API models.
    /// Loaded from appsettings.json "ChatProfile" section.
    /// </summary>
    public ModelProfileSettings ChatProfile { get; set; } = new ModelProfileSettings();
}

/// <summary>
/// Represents the AI-specific settings.
/// Supports multiple providers: AzureOpenAI, GitHubCopilot (Copilot SDK), OpenAI.
/// </summary>
public class AISettings
{
    /// <summary>
    /// Gets or sets the service type. Supported values:
    /// "AzureOpenAI"   — Azure OpenAI Service (existing)
    /// "GitHubCopilot" — GitHub Copilot SDK via the Copilot CLI (alias: "GitHubCopilotSDK")
    /// "OpenAI"        — Direct OpenAI API
    /// </summary>
    public string ServiceType { get; set; } = "AzureOpenAI";

    /// <summary>
    /// Gets or sets the endpoint for the AI service.
    /// For AzureOpenAI: https://your-resource.openai.azure.com/
    /// For GitHubCopilot: not used (the Copilot CLI picks the endpoint)
    /// For OpenAI: https://api.openai.com/v1 (auto-set when ServiceType=OpenAI)
    /// </summary>
    public string Endpoint { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the API key / token for the AI service.
    /// For AzureOpenAI: Azure API key (leave empty for Entra ID).
    /// For GitHubCopilot: not used; sign in with copilot login or COPILOT_GITHUB_TOKEN.
    /// For OpenAI: OpenAI API key.
    /// </summary>
    public string ApiKey { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the model ID for general use (code agents).
    /// Examples: "gpt-5.1-codex-mini", "claude-sonnet-4", "grok-3", "codex-mini-latest"
    /// </summary>
    public string ModelId { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the model ID for the COBOL analyzer.
    /// Falls back to ModelId when empty.
    /// </summary>
    public string CobolAnalyzerModelId { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the model ID for the Java converter.
    /// </summary>
    public string JavaConverterModelId { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the model ID for the dependency mapper.
    /// </summary>
    public string? DependencyMapperModelId { get; set; }

    /// <summary>
    /// Gets or sets the model ID for the unit test generator.
    /// Falls back to ModelId when empty.
    /// </summary>
    public string UnitTestModelId { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the deployment name for Azure OpenAI.
    /// Only used when ServiceType=AzureOpenAI. Ignored for other providers.
    /// </summary>
    public string DeploymentName { get; set; } = string.Empty;

    // Optional chat-specific settings (used for portal/chat/report); falls back to main settings when not set
    public string ChatDeploymentName { get; set; } = string.Empty;
    public string ChatModelId { get; set; } = string.Empty;
    public string ChatEndpoint { get; set; } = string.Empty;
    public string ChatApiKey { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the maximum number of tokens for AI responses.
    /// </summary>
    public int MaxTokens { get; set; } = 4000;

    /// <summary>
    /// Optional: The estimated context window size of the model (e.g., 128000 for gpt-4o).
    /// Used to intelligently configure chunking thresholds and as the input limit (prompt tokens; the
    /// output is not counted) that decides whether a program is converted whole or in chunks (see
    /// ContextWindowBudget). Use the provider's input limit when it publishes one.
    /// If not present, the system will auto-detect from ModelCapabilities.
    /// </summary>
    public int? ContextWindowSize { get; set; }

    /// <summary>
    /// Resolves a per-agent model override against its fallback.
    ///
    /// The per-agent and chat model IDs are all documented as optional, but the settings
    /// binder produces an empty string for an absent key rather than null, so a
    /// null-coalescing fallback never fires. Treating whitespace as unset is what makes
    /// "defaults to ModelId if not set" actually true.
    /// </summary>
    private static string Resolve(string? preferred, string fallback) =>
        string.IsNullOrWhiteSpace(preferred) ? fallback : preferred;

    public string ResolveCobolAnalyzerModelId() => Resolve(CobolAnalyzerModelId, ModelId);

    public string ResolveJavaConverterModelId() => Resolve(JavaConverterModelId, ModelId);

    public string ResolveUnitTestModelId() => Resolve(UnitTestModelId, ModelId);

    public string ResolveDependencyMapperModelId() =>
        Resolve(DependencyMapperModelId, ResolveCobolAnalyzerModelId());

    /// <summary>
    /// The chat model falls back to the code model, not to a deployment name: a deployment
    /// name is an Azure concept and is meaningless to the Copilot SDK, which resolves models
    /// by catalogue id.
    /// </summary>
    public string ResolveChatModelId() => Resolve(ChatModelId, ModelId);
}

/// <summary>
/// Represents chat logging settings.
/// </summary>
public class ChatLoggingSettings
{
    /// <summary>
    /// Gets or sets whether chat logging is enabled.
    /// </summary>
    public bool Enabled { get; set; } = true;
}

/// <summary>
/// Represents API call logging settings.
/// </summary>
public class ApiCallLoggingSettings
{
    /// <summary>
    /// Gets or sets whether API call logging is enabled.
    /// </summary>
    public bool Enabled { get; set; } = true;
}

/// <summary>
/// Represents the application-specific settings.
/// </summary>
public class ApplicationSettings
{
    /// <summary>
    /// Gets or sets the folder containing COBOL source files.
    /// </summary>
    public string CobolSourceFolder { get; set; } = string.Empty;

    /// <summary>
    /// Program identities to convert. Empty means the whole estate. Copybooks are never excluded
    /// by a selection: a program without its record layouts is converted against layouts the model
    /// invents instead.
    /// </summary>
    public List<string> ProgramSelection { get; set; } = new();

    /// <summary>
    /// Gets or sets the folder for Java output files.
    /// </summary>
    public string JavaOutputFolder { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the folder for C# output files.
    /// </summary>
    public string CSharpOutputFolder { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the folder for test output files.
    /// </summary>
    public string TestOutputFolder { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the target language for code conversion.
    /// </summary>
    public TargetLanguage TargetLanguage { get; set; } = TargetLanguage.Java;

    /// <summary>
    /// Gets or sets the path to the migration insights database.
    /// </summary>
    public string MigrationDatabasePath { get; set; } = Path.Combine("Data", "migration.db");

    /// <summary>
    /// Gets or sets the Neo4j graph database settings.
    /// </summary>
    public Neo4jSettings? Neo4j { get; set; }
}

/// <summary>
/// Represents Neo4j graph database settings.
/// </summary>
public class Neo4jSettings
{
    /// <summary>
    /// Gets or sets whether Neo4j integration is enabled.
    /// </summary>
    public bool Enabled { get; set; } = false;

    /// <summary>
    /// Gets or sets the Neo4j connection URI (e.g., bolt://localhost:7687).
    /// </summary>
    public string Uri { get; set; } = "bolt://localhost:7687";

    /// <summary>
    /// Gets or sets the Neo4j username.
    /// </summary>
    public string Username { get; set; } = "neo4j";

    /// <summary>
    /// Gets or sets the Neo4j password.
    /// </summary>
    public string Password { get; set; } = string.Empty;

    /// <summary>
    /// Gets or sets the database name (default is "neo4j").
    /// </summary>
    public string Database { get; set; } = "neo4j";

    /// <summary>
    /// Gets or sets how long the startup connection check waits before continuing without the graph.
    /// </summary>
    public int ConnectTimeoutSeconds { get; set; } = 10;
}

// ============================================================================
// Three-Tier Content-Aware Reasoning — Model Profile Settings
// ============================================================================

/// <summary>
/// A single complexity indicator: a regex pattern with a weight.
/// Matched against COBOL source to calculate a complexity score.
/// Loaded from appsettings.json ModelProfile.ComplexityIndicators array.
/// </summary>
public class ComplexityIndicator
{
    /// <summary>
    /// Regex pattern to match in the COBOL source (case-insensitive).
    /// Example: "EXEC\\s+SQL", "EXEC\\s+CICS", "PERFORM\\s+VARYING"
    /// </summary>
    public string Pattern { get; set; } = string.Empty;

    /// <summary>
    /// Weight added to complexity score per match.
    /// Typical range: 1-5. Higher = more complex.
    /// </summary>
    public int Weight { get; set; } = 1;
}

/// <summary>
/// Model profile settings for content-aware reasoning effort and token management.
/// One instance per API type (Codex vs Chat). No hardcoded model names —
/// all tuning comes from appsettings.json / env vars.
/// 
/// C# defaults are a conservative safety net. appsettings.json provides
/// the actual model-appropriate values.
/// </summary>
public class ModelProfileSettings
{
    // ── Reasoning effort labels ──────────────────────────────────────────
    /// <summary>Reasoning effort string for LOW complexity. e.g. "low" or "medium".</summary>
    public string LowReasoningEffort { get; set; } = "medium";

    /// <summary>Reasoning effort string for MEDIUM complexity.</summary>
    public string MediumReasoningEffort { get; set; } = "medium";

    /// <summary>Reasoning effort string for HIGH complexity.</summary>
    public string HighReasoningEffort { get; set; } = "high";

    // ── Complexity score thresholds ──────────────────────────────────────
    /// <summary>Score at or above which we jump from low → medium tier.</summary>
    public int MediumThreshold { get; set; } = 5;

    /// <summary>Score at or above which we jump from medium → high tier.</summary>
    public int HighThreshold { get; set; } = 15;

    // ── Token multipliers per tier ───────────────────────────────────────
    /// <summary>Output-token multiplier for LOW complexity (relative to estimated input).</summary>
    public double LowMultiplier { get; set; } = 1.5;

    /// <summary>Output-token multiplier for MEDIUM complexity.</summary>
    public double MediumMultiplier { get; set; } = 2.0;

    /// <summary>Output-token multiplier for HIGH complexity.</summary>
    public double HighMultiplier { get; set; } = 3.0;

    // ── Token limits ─────────────────────────────────────────────────────
    /// <summary>Minimum max_output_tokens regardless of estimation.</summary>
    public int MinOutputTokens { get; set; } = 16384;

    /// <summary>Maximum max_output_tokens cap.</summary>
    public int MaxOutputTokens { get; set; } = 65536;

    // ── Operational limits ───────────────────────────────────────────────
    /// <summary>HTTP timeout in seconds for this model profile.</summary>
    public int TimeoutSeconds { get; set; } = 600;

    /// <summary>Tokens-per-minute rate limit.</summary>
    public int TokensPerMinute { get; set; } = 300_000;

    /// <summary>Requests-per-minute rate limit.</summary>
    public int RequestsPerMinute { get; set; } = 1_000;

    /// <summary>
    /// Longest Retry-After, in seconds, an agent will wait out after a 429. When the provider
    /// asks for longer, the call gives up and the program is reported as a fallback.
    /// </summary>
    public int RateLimitMaxWaitSeconds { get; set; } = 120;

    // ── Structural baseline floors ───────────────────────────────────────
    /// <summary>
    /// PIC density floor: if (PIC count / meaningful lines) exceeds this,
    /// add +3 to complexity score. Catches data-heavy programs.
    /// </summary>
    public double PicDensityFloor { get; set; } = 0.25;

    /// <summary>
    /// Level-number density floor: if (level-number count / meaningful lines) exceeds this,
    /// add +2 to complexity score.
    /// </summary>
    public double LevelDensityFloor { get; set; } = 0.30;

    // ── COPY/EXEC amplifiers ─────────────────────────────────────────────
    /// <summary>Enable COPY/EXEC amplifier bonuses.</summary>
    public bool EnableAmplifiers { get; set; } = true;

    /// <summary>Bonus added when COPY appears near WORKING-STORAGE/LINKAGE data.</summary>
    public int CopyNearStorageBonus { get; set; } = 3;

    /// <summary>Bonus added for EXEC SQL or EXEC DLI presence.</summary>
    public int ExecSqlDliBonus { get; set; } = 4;

    // ── Reasoning exhaustion retry ───────────────────────────────────────
    /// <summary>Max retries when reasoning exhaustion is detected.</summary>
    public int ReasoningExhaustionMaxRetries { get; set; } = 2;

    /// <summary>Multiplier for max_output_tokens on each retry (e.g. 2.0 = double).</summary>
    public double ReasoningExhaustionRetryMultiplier { get; set; } = 2.0;

    // ── Complexity indicators (config-driven regex) ──────────────────────
    /// <summary>
    /// List of regex patterns + weights for complexity scoring.
    /// Loaded from appsettings.json. Empty list = no content-based scoring (baseline only).
    /// </summary>
    public List<ComplexityIndicator> ComplexityIndicators { get; set; } = new();
}

/// <summary>
/// Controls the compile gate that builds generated C# and repairs compiler errors per file.
/// </summary>
public class CompileGateSettings
{
    // Gates both generated Java and C# with their actual build tools.
    public bool Enabled { get; set; } = true;

    /// <summary>Repair rounds after the first build; 0 only measures. Override: COMPILE_REPAIR_MAX_ROUNDS.</summary>
    public int MaxRepairRounds { get; set; } = 3;

    /// <summary>Files repaired concurrently within a round.</summary>
    public int MaxConcurrentRepairs { get; set; } = 4;

    // Bound each generated-project build independently from provider request timeouts.
    public int BuildTimeoutSeconds { get; set; } = 300;

    /// <summary>Declarations from other files included in one repair prompt.</summary>
    public int MaxDeclarationsPerRepair { get; set; } = 6;

    /// <summary>Lines of one included declaration before it is truncated.</summary>
    public int MaxDeclarationLines { get; set; } = 120;

    /// <summary>Source lines shown as uses of a type that must be declared as an external contract.</summary>
    public int MaxUsesShown { get; set; } = 20;

    /// <summary>Remaining compiler errors listed in the migration report.</summary>
    public int MaxErrorsInReport { get; set; } = 50;
}

/// <summary>
/// Controls the repair of programs that score below the conversion parity threshold.
/// </summary>
public class ParityRepairSettings
{
    /// <summary>Programs repaired at the same time; 1 repairs one at a time. Override: PARITY_REPAIR_MAX_PARALLEL.</summary>
    public int MaxConcurrentRepairs { get; set; } = 4;

    /// <summary>
    /// Whole-file prompts at or above this estimated token count are replaced by a prompt holding
    /// only the gaps and the code they refer to. Smaller programs keep the whole-file prompt.
    /// Override: PARITY_REPAIR_FOCUS_MIN_TOKENS.
    /// </summary>
    public int FocusedPromptMinTokens { get; set; } = 15_000;

    /// <summary>
    /// Reasoning tier for parity repair calls: "low", "medium" or "high" use that tier of the model
    /// profile (effort and output-token multiplier); "auto" picks it from source complexity like
    /// other agents. Compile repair is not affected. Override: PARITY_REPAIR_REASONING_EFFORT.
    /// </summary>
    public string ReasoningEffort { get; set; } = "medium";

    /// <summary>
    /// Most batches one repair round sends for a program whose repair prompt does not fit the model;
    /// gaps beyond them wait for the next round. Override: PARITY_REPAIR_MAX_BATCHES.
    /// </summary>
    public int MaxBatches { get; set; } = 6;
}

/// <summary>
/// Controls the jobs generated from the estate's JCL after conversion.
/// </summary>
public class JclJobsSettings
{
    /// <summary>Whether a job is generated per JCL job found in the source.</summary>
    public bool Enabled { get; set; } = true;

    /// <summary>Where the JCL, procedures and INCLUDE members are. Empty means the COBOL source folder.</summary>
    public string? SourceFolder { get; set; }
}
