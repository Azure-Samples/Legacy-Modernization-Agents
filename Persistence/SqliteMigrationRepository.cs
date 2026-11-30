using System.IO;
using System.Text.Json;
using Microsoft.Data.Sqlite;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Persistence;

/// <summary>
/// SQLite-backed implementation of <see cref="IMigrationRepository"/>.
/// </summary>
public class SqliteMigrationRepository : IMigrationRepository
{
    private static readonly JsonSerializerOptions JsonOptions = new(JsonSerializerDefaults.Web)
    {
        WriteIndented = false
    };

    private readonly string _databasePath;
    private readonly string _connectionString;
    private readonly ILogger<SqliteMigrationRepository> _logger;

    public SqliteMigrationRepository(string databasePath, ILogger<SqliteMigrationRepository> logger)
    {
        _databasePath = databasePath;
        _connectionString = $"Data Source={_databasePath};Cache=Shared";
        _logger = logger;
    }

    public async Task InitializeAsync(CancellationToken cancellationToken = default)
    {
        var directory = Path.GetDirectoryName(_databasePath);
        if (!string.IsNullOrEmpty(directory) && !Directory.Exists(directory))
        {
            Directory.CreateDirectory(directory);
        }

        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
CREATE TABLE IF NOT EXISTS runs (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    started_at TEXT NOT NULL,
    completed_at TEXT,
    status TEXT NOT NULL,
    cobol_source TEXT,
    java_output TEXT,
    notes TEXT
);
CREATE TABLE IF NOT EXISTS cobol_files (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    file_name TEXT NOT NULL,
    file_path TEXT NOT NULL,
    is_copybook INTEGER NOT NULL,
    content TEXT,
    FOREIGN KEY(run_id) REFERENCES runs(id)
);
CREATE TABLE IF NOT EXISTS analyses (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    cobol_file_id INTEGER NOT NULL,
    program_description TEXT,
    raw_analysis TEXT,
    data_divisions_json TEXT,
    procedure_divisions_json TEXT,
    variables_json TEXT,
    paragraphs_json TEXT,
    copybooks_json TEXT,
    FOREIGN KEY(cobol_file_id) REFERENCES cobol_files(id)
);
CREATE TABLE IF NOT EXISTS dependencies (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    source_file TEXT NOT NULL,
    target_file TEXT NOT NULL,
    dependency_type TEXT,
    line_number INTEGER,
    context TEXT,
    FOREIGN KEY(run_id) REFERENCES runs(id)
);
CREATE TABLE IF NOT EXISTS copybook_usage (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    program TEXT NOT NULL,
    copybook TEXT NOT NULL,
    FOREIGN KEY(run_id) REFERENCES runs(id)
);
CREATE TABLE IF NOT EXISTS metrics (
    run_id INTEGER PRIMARY KEY,
    total_programs INTEGER,
    total_copybooks INTEGER,
    total_dependencies INTEGER,
    avg_dependencies_per_program REAL,
    most_used_copybook TEXT,
    most_used_copybook_count INTEGER,
    circular_dependencies_json TEXT,
    analysis_insights TEXT,
    mermaid_diagram TEXT,
    FOREIGN KEY(run_id) REFERENCES runs(id)
);

-- Smart Chunking tables (Phase 1)
CREATE TABLE IF NOT EXISTS signatures (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    source_file TEXT NOT NULL,
    chunk_index INTEGER NOT NULL,
    legacy_name TEXT NOT NULL,
    target_method_name TEXT NOT NULL,
    target_signature TEXT NOT NULL,
    return_type TEXT NOT NULL,
    parameters TEXT,
    created_at TEXT DEFAULT CURRENT_TIMESTAMP,
    FOREIGN KEY (run_id) REFERENCES runs(id),
    UNIQUE(run_id, source_file, legacy_name)
);

CREATE TABLE IF NOT EXISTS type_mappings (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    source_file TEXT NOT NULL,
    legacy_variable TEXT NOT NULL,
    legacy_type TEXT NOT NULL,
    target_type TEXT NOT NULL,
    target_field_name TEXT NOT NULL,
    is_nullable INTEGER DEFAULT 0,
    default_value TEXT,
    created_at TEXT DEFAULT CURRENT_TIMESTAMP,
    FOREIGN KEY (run_id) REFERENCES runs(id),
    UNIQUE(run_id, source_file, legacy_variable)
);

CREATE TABLE IF NOT EXISTS chunk_metadata (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    source_file TEXT NOT NULL,
    chunk_index INTEGER NOT NULL,
    start_line INTEGER NOT NULL,
    end_line INTEGER NOT NULL,
    status TEXT NOT NULL,
    semantic_units TEXT,
    tokens_used INTEGER,
    processing_time_ms INTEGER,
    error_message TEXT,
    converted_code TEXT,
    created_at TEXT DEFAULT CURRENT_TIMESTAMP,
    completed_at TEXT,
    FOREIGN KEY (run_id) REFERENCES runs(id),
    UNIQUE(run_id, source_file, chunk_index)
);

CREATE TABLE IF NOT EXISTS forward_references (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    source_file TEXT NOT NULL,
    caller_method TEXT NOT NULL,
    caller_chunk_index INTEGER NOT NULL,
    target_method TEXT NOT NULL,
    predicted_signature TEXT,
    resolved INTEGER DEFAULT 0,
    actual_signature TEXT,
    resolution_chunk_index INTEGER,
    created_at TEXT DEFAULT CURRENT_TIMESTAMP,
    resolved_at TEXT,
    FOREIGN KEY (run_id) REFERENCES runs(id)
);

-- Indexes for chunking tables
CREATE INDEX IF NOT EXISTS idx_signatures_run_file ON signatures(run_id, source_file);
CREATE INDEX IF NOT EXISTS idx_signatures_legacy_name ON signatures(run_id, legacy_name);
CREATE INDEX IF NOT EXISTS idx_type_mappings_run_file ON type_mappings(run_id, source_file);
CREATE INDEX IF NOT EXISTS idx_type_mappings_variable ON type_mappings(run_id, legacy_variable);
CREATE INDEX IF NOT EXISTS idx_chunk_metadata_run_file ON chunk_metadata(run_id, source_file);
CREATE INDEX IF NOT EXISTS idx_forward_refs_run_file ON forward_references(run_id, source_file);
CREATE INDEX IF NOT EXISTS idx_forward_refs_target ON forward_references(run_id, target_method);

-- Specification Layer Tables
CREATE TABLE IF NOT EXISTS spec_provenance (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    source_file TEXT NOT NULL,
    start_line INTEGER NOT NULL,
    end_line INTEGER NOT NULL,
    context_name TEXT,
    content_hash TEXT,
    FOREIGN KEY(run_id) REFERENCES runs(id)
);

CREATE TABLE IF NOT EXISTS spec_rosetta_dictionary (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    legacy_term TEXT NOT NULL,
    canonical_term TEXT NOT NULL,
    context TEXT,
    definition TEXT,
    is_approved INTEGER DEFAULT 0,
    confidence REAL,
    FOREIGN KEY(run_id) REFERENCES runs(id)
);

CREATE TABLE IF NOT EXISTS spec_data_entities (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    name TEXT NOT NULL,
    description TEXT,
    provenance_id INTEGER,
    FOREIGN KEY(run_id) REFERENCES runs(id),
    FOREIGN KEY(provenance_id) REFERENCES spec_provenance(id)
);

CREATE TABLE IF NOT EXISTS spec_data_fields (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    data_entity_id INTEGER NOT NULL,
    name TEXT NOT NULL,
    legacy_name TEXT,
    data_type INTEGER NOT NULL,
    length INTEGER,
    scale INTEGER,
    is_nullable INTEGER DEFAULT 0,
    is_collection INTEGER DEFAULT 0,
    collection_size INTEGER,
    default_value TEXT,
    FOREIGN KEY(data_entity_id) REFERENCES spec_data_entities(id)
);

CREATE TABLE IF NOT EXISTS spec_business_rules (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    rule_id TEXT NOT NULL,
    title TEXT,
    description TEXT,
    logic_definition TEXT,
    priority INTEGER DEFAULT 0,
    provenance_id INTEGER,
    FOREIGN KEY(run_id) REFERENCES runs(id),
    FOREIGN KEY(provenance_id) REFERENCES spec_provenance(id)
);

CREATE TABLE IF NOT EXISTS spec_rule_entities (
    rule_id INTEGER NOT NULL,
    entity_id INTEGER NOT NULL,
    PRIMARY KEY(rule_id, entity_id),
    FOREIGN KEY(rule_id) REFERENCES spec_business_rules(id),
    FOREIGN KEY(entity_id) REFERENCES spec_data_entities(id)
);

CREATE TABLE IF NOT EXISTS spec_service_definitions (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    name TEXT NOT NULL,
    description TEXT,
    status INTEGER DEFAULT 0,
    provenance_id INTEGER,
    FOREIGN KEY(run_id) REFERENCES runs(id),
    FOREIGN KEY(provenance_id) REFERENCES spec_provenance(id)
);

CREATE TABLE IF NOT EXISTS spec_service_operations (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    service_id INTEGER NOT NULL,
    name TEXT NOT NULL,
    output_entity_id INTEGER,
    FOREIGN KEY(service_id) REFERENCES spec_service_definitions(id),
    FOREIGN KEY(output_entity_id) REFERENCES spec_data_entities(id)
);

CREATE TABLE IF NOT EXISTS spec_operation_inputs (
    operation_id INTEGER NOT NULL,
    field_id INTEGER NOT NULL,
    PRIMARY KEY(operation_id, field_id),
    FOREIGN KEY(operation_id) REFERENCES spec_service_operations(id),
    FOREIGN KEY(field_id) REFERENCES spec_data_fields(id)
);

CREATE TABLE IF NOT EXISTS spec_operation_rules (
    operation_id INTEGER NOT NULL,
    rule_id INTEGER NOT NULL,
    PRIMARY KEY(operation_id, rule_id),
    FOREIGN KEY(operation_id) REFERENCES spec_service_operations(id),
    FOREIGN KEY(rule_id) REFERENCES spec_business_rules(id)
);

-- Reverse engineering business logic (persisted for cross-run reuse)
CREATE TABLE IF NOT EXISTS business_logic (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL,
    file_name TEXT NOT NULL,
    file_path TEXT NOT NULL,
    is_copybook INTEGER NOT NULL DEFAULT 0,
    business_purpose TEXT,
    user_stories_json TEXT,
    features_json TEXT,
    business_rules_json TEXT,
    created_at TEXT DEFAULT CURRENT_TIMESTAMP,
    FOREIGN KEY(run_id) REFERENCES runs(id) ON DELETE CASCADE,
    UNIQUE(run_id, file_path)
);
CREATE INDEX IF NOT EXISTS idx_business_logic_run ON business_logic(run_id);";
        await command.ExecuteNonQueryAsync(cancellationToken);
        await UpgradeBusinessLogicKeyAsync(connection, cancellationToken);
        _logger.LogInformation("SQLite database ready at {DatabasePath}", _databasePath);
    }

    /// <summary>
    /// Databases created before the key moved to file_path have UNIQUE(run_id, file_name), which
    /// failed the whole reverse-engineering save when two folders held a copybook of the same name.
    /// SQLite cannot drop a table constraint, so the table is rebuilt once with its rows kept.
    /// </summary>
    private async Task UpgradeBusinessLogicKeyAsync(SqliteConnection connection, CancellationToken cancellationToken)
    {
        await using (var check = connection.CreateCommand())
        {
            check.CommandText = "SELECT sql FROM sqlite_master WHERE type = 'table' AND name = 'business_logic'";
            var sql = await check.ExecuteScalarAsync(cancellationToken) as string;
            if (sql is null || !sql.Replace(" ", "").Contains("UNIQUE(run_id,file_name)", StringComparison.OrdinalIgnoreCase))
                return;
        }

        // SQLite's documented table rebuild: foreign keys off outside the transaction, so rows
        // whose run was removed earlier are carried over instead of aborting the upgrade.
        await using (var pragma = connection.CreateCommand())
        {
            pragma.CommandText = "PRAGMA foreign_keys = OFF";
            await pragma.ExecuteNonQueryAsync(cancellationToken);
        }

        try
        {
            await using var transaction = (SqliteTransaction)await connection.BeginTransactionAsync(cancellationToken);
            await using (var rebuild = connection.CreateCommand())
            {
                rebuild.Transaction = transaction;
                rebuild.CommandText = @"
    CREATE TABLE business_logic_upgrade (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        run_id INTEGER NOT NULL,
        file_name TEXT NOT NULL,
        file_path TEXT NOT NULL,
        is_copybook INTEGER NOT NULL DEFAULT 0,
        business_purpose TEXT,
        user_stories_json TEXT,
        features_json TEXT,
        business_rules_json TEXT,
        created_at TEXT DEFAULT CURRENT_TIMESTAMP,
        FOREIGN KEY(run_id) REFERENCES runs(id) ON DELETE CASCADE,
        UNIQUE(run_id, file_path)
    );
    INSERT INTO business_logic_upgrade
        (id, run_id, file_name, file_path, is_copybook, business_purpose, user_stories_json, features_json, business_rules_json, created_at)
    SELECT id, run_id, file_name, file_path, is_copybook, business_purpose, user_stories_json, features_json, business_rules_json, created_at
    FROM business_logic;
    DROP TABLE business_logic;
    ALTER TABLE business_logic_upgrade RENAME TO business_logic;
    CREATE INDEX IF NOT EXISTS idx_business_logic_run ON business_logic(run_id);";
                await rebuild.ExecuteNonQueryAsync(cancellationToken);
            }
            await transaction.CommitAsync(cancellationToken);
        }
        finally
        {
            await using var pragma = connection.CreateCommand();
            pragma.CommandText = "PRAGMA foreign_keys = ON";
            await pragma.ExecuteNonQueryAsync(cancellationToken);
        }
        _logger.LogInformation("Upgraded business_logic to one row per file path per run");
    }

    public async Task CleanupStaleRunsAsync(CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
UPDATE runs
SET status = 'Terminated', completed_at = $completedAt, notes = 'Terminated automatically on startup due to improper shutdown.'
WHERE status = 'Running'";
        command.Parameters.AddWithValue("$completedAt", DateTime.UtcNow.ToString("O"));

        var count = await command.ExecuteNonQueryAsync(cancellationToken);
        if (count > 0)
        {
            _logger.LogWarning("Cleaned up {Count} stale migration runs (marked as Terminated)", count);
        }
    }

    public async Task<int> StartRunAsync(string cobolSourcePath, string javaOutputPath, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
INSERT INTO runs (started_at, status, cobol_source, java_output)
VALUES ($startedAt, $status, $cobolSource, $javaOutput);
SELECT last_insert_rowid();";
        command.Parameters.AddWithValue("$startedAt", DateTime.UtcNow.ToString("O"));
        command.Parameters.AddWithValue("$status", "Running");
        command.Parameters.AddWithValue("$cobolSource", cobolSourcePath);
        command.Parameters.AddWithValue("$javaOutput", javaOutputPath);

        var result = await command.ExecuteScalarAsync(cancellationToken);
        var runId = Convert.ToInt32(result);
        _logger.LogInformation("Started migration run {RunId}", runId);
        return runId;
    }

    public async Task CompleteRunAsync(int runId, string status, string? notes = null, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
UPDATE runs
SET completed_at = $completedAt, status = $status, notes = $notes
WHERE id = $runId";
        command.Parameters.AddWithValue("$completedAt", DateTime.UtcNow.ToString("O"));
        command.Parameters.AddWithValue("$status", status);
        command.Parameters.AddWithValue("$notes", notes ?? (object)DBNull.Value);
        command.Parameters.AddWithValue("$runId", runId);
        await command.ExecuteNonQueryAsync(cancellationToken);
        _logger.LogInformation("Marked migration run {RunId} as {Status}", runId, status);
    }

    public async Task SaveCobolFilesAsync(int runId, IEnumerable<CobolFile> cobolFiles, CancellationToken cancellationToken = default)
    {
        var files = cobolFiles.ToList();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var transaction = await connection.BeginTransactionAsync(cancellationToken);
        var sqliteTransaction = (SqliteTransaction)transaction;

        await using (var deleteCommand = connection.CreateCommand())
        {
            deleteCommand.Transaction = sqliteTransaction;
            deleteCommand.CommandText = "DELETE FROM cobol_files WHERE run_id = $runId";
            deleteCommand.Parameters.AddWithValue("$runId", runId);
            await deleteCommand.ExecuteNonQueryAsync(cancellationToken);
        }

        foreach (var file in files)
        {
            await using var insertCommand = connection.CreateCommand();
            insertCommand.Transaction = sqliteTransaction;
            insertCommand.CommandText = @"
INSERT INTO cobol_files (run_id, file_name, file_path, is_copybook, content)
VALUES ($runId, $fileName, $filePath, $isCopybook, $content);";
            insertCommand.Parameters.AddWithValue("$runId", runId);
            insertCommand.Parameters.AddWithValue("$fileName", file.FileName);
            insertCommand.Parameters.AddWithValue("$filePath", file.FilePath);
            insertCommand.Parameters.AddWithValue("$isCopybook", file.IsCopybook ? 1 : 0);
            insertCommand.Parameters.AddWithValue("$content", file.Content);
            await insertCommand.ExecuteNonQueryAsync(cancellationToken);
        }

        await transaction.CommitAsync(cancellationToken);
        _logger.LogInformation("Persisted {Count} COBOL files for run {RunId}", files.Count, runId);
    }

    public async Task SaveAnalysesAsync(int runId, IEnumerable<CobolAnalysis> analyses, CancellationToken cancellationToken = default)
    {
        var analysisList = analyses.ToList();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var transaction = await connection.BeginTransactionAsync(cancellationToken);
        var sqliteTransaction = (SqliteTransaction)transaction;

        await using (var deleteCommand = connection.CreateCommand())
        {
            deleteCommand.Transaction = sqliteTransaction;
            deleteCommand.CommandText = @"
DELETE FROM analyses
WHERE cobol_file_id IN (SELECT id FROM cobol_files WHERE run_id = $runId)";
            deleteCommand.Parameters.AddWithValue("$runId", runId);
            await deleteCommand.ExecuteNonQueryAsync(cancellationToken);
        }

        foreach (var analysis in analysisList)
        {
            var cobolFileId = await GetCobolFileIdAsync(connection, sqliteTransaction, runId, analysis.FileName, cancellationToken);
            if (cobolFileId == null)
            {
                _logger.LogWarning("Missing COBOL file entry for analysis {FileName} in run {RunId}. Creating placeholder record.", analysis.FileName, runId);
                cobolFileId = await InsertPlaceholderCobolFileAsync(connection, sqliteTransaction, runId, analysis, cancellationToken);
            }

            await using var insertCommand = connection.CreateCommand();
            insertCommand.Transaction = sqliteTransaction;
            insertCommand.CommandText = @"
INSERT INTO analyses (
    cobol_file_id,
    program_description,
    raw_analysis,
    data_divisions_json,
    procedure_divisions_json,
    variables_json,
    paragraphs_json,
    copybooks_json)
VALUES (
    $cobolFileId,
    $programDescription,
    $rawAnalysis,
    $dataDivisions,
    $procedureDivisions,
    $variables,
    $paragraphs,
    $copybooks);";
            insertCommand.Parameters.AddWithValue("$cobolFileId", cobolFileId.Value);
            insertCommand.Parameters.AddWithValue("$programDescription", analysis.ProgramDescription ?? string.Empty);
            insertCommand.Parameters.AddWithValue("$rawAnalysis", analysis.RawAnalysisData ?? string.Empty);
            insertCommand.Parameters.AddWithValue("$dataDivisions", SerializeOrNull(analysis.DataDivisions) ?? (object)DBNull.Value);
            insertCommand.Parameters.AddWithValue("$procedureDivisions", SerializeOrNull(analysis.ProcedureDivisions) ?? (object)DBNull.Value);
            insertCommand.Parameters.AddWithValue("$variables", SerializeOrNull(analysis.Variables) ?? (object)DBNull.Value);
            insertCommand.Parameters.AddWithValue("$paragraphs", SerializeOrNull(analysis.Paragraphs) ?? (object)DBNull.Value);
            insertCommand.Parameters.AddWithValue("$copybooks", SerializeOrNull(analysis.CopybooksReferenced) ?? (object)DBNull.Value);
            await insertCommand.ExecuteNonQueryAsync(cancellationToken);
        }

        await transaction.CommitAsync(cancellationToken);
        _logger.LogInformation("Persisted {Count} COBOL analyses for run {RunId}", analysisList.Count, runId);
    }

    public async Task SaveDependencyMapAsync(int runId, DependencyMap dependencyMap, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var transaction = await connection.BeginTransactionAsync(cancellationToken);
        var sqliteTransaction = (SqliteTransaction)transaction;

        await using (var deleteDependencies = connection.CreateCommand())
        {
            deleteDependencies.Transaction = sqliteTransaction;
            deleteDependencies.CommandText = "DELETE FROM dependencies WHERE run_id = $runId";
            deleteDependencies.Parameters.AddWithValue("$runId", runId);
            await deleteDependencies.ExecuteNonQueryAsync(cancellationToken);
        }

        await using (var deleteCopybooks = connection.CreateCommand())
        {
            deleteCopybooks.Transaction = sqliteTransaction;
            deleteCopybooks.CommandText = "DELETE FROM copybook_usage WHERE run_id = $runId";
            deleteCopybooks.Parameters.AddWithValue("$runId", runId);
            await deleteCopybooks.ExecuteNonQueryAsync(cancellationToken);
        }

        await using (var deleteMetrics = connection.CreateCommand())
        {
            deleteMetrics.Transaction = sqliteTransaction;
            deleteMetrics.CommandText = "DELETE FROM metrics WHERE run_id = $runId";
            deleteMetrics.Parameters.AddWithValue("$runId", runId);
            await deleteMetrics.ExecuteNonQueryAsync(cancellationToken);
        }

        foreach (var dependency in dependencyMap.Dependencies)
        {
            await using var insertDependency = connection.CreateCommand();
            insertDependency.Transaction = sqliteTransaction;
            insertDependency.CommandText = @"
INSERT INTO dependencies (run_id, source_file, target_file, dependency_type, line_number, context)
VALUES ($runId, $source, $target, $type, $line, $context);";
            AddParameter(insertDependency, "$runId", runId);
            AddParameter(insertDependency, "$source", string.IsNullOrWhiteSpace(dependency.SourceFile) ? null : dependency.SourceFile);
            AddParameter(insertDependency, "$target", string.IsNullOrWhiteSpace(dependency.TargetFile) ? null : dependency.TargetFile);
            AddParameter(insertDependency, "$type", string.IsNullOrWhiteSpace(dependency.DependencyType) ? null : dependency.DependencyType);
            AddParameter(insertDependency, "$line", dependency.LineNumber > 0 ? dependency.LineNumber : null);
            AddParameter(insertDependency, "$context", string.IsNullOrWhiteSpace(dependency.Context) ? null : dependency.Context);
            await insertDependency.ExecuteNonQueryAsync(cancellationToken);
        }

        foreach (var kvp in dependencyMap.CopybookUsage)
        {
            foreach (var copybook in kvp.Value)
            {
                await using var insertUsage = connection.CreateCommand();
                insertUsage.Transaction = sqliteTransaction;
                insertUsage.CommandText = @"
INSERT INTO copybook_usage (run_id, program, copybook)
VALUES ($runId, $program, $copybook);";
                AddParameter(insertUsage, "$runId", runId);
                AddParameter(insertUsage, "$program", string.IsNullOrWhiteSpace(kvp.Key) ? null : kvp.Key);
                AddParameter(insertUsage, "$copybook", string.IsNullOrWhiteSpace(copybook) ? null : copybook);
                await insertUsage.ExecuteNonQueryAsync(cancellationToken);
            }
        }

        await using (var insertMetrics = connection.CreateCommand())
        {
            insertMetrics.Transaction = sqliteTransaction;
            insertMetrics.CommandText = @"
INSERT INTO metrics (
    run_id,
    total_programs,
    total_copybooks,
    total_dependencies,
    avg_dependencies_per_program,
    most_used_copybook,
    most_used_copybook_count,
    circular_dependencies_json,
    analysis_insights,
    mermaid_diagram)
VALUES (
    $runId,
    $totalPrograms,
    $totalCopybooks,
    $totalDependencies,
    $avgDependencies,
    $mostUsedCopybook,
    $mostUsedCopybookCount,
    $circularDependencies,
    $analysisInsights,
    $mermaidDiagram);";
            AddParameter(insertMetrics, "$runId", runId);
            AddParameter(insertMetrics, "$totalPrograms", dependencyMap.Metrics.TotalPrograms);
            AddParameter(insertMetrics, "$totalCopybooks", dependencyMap.Metrics.TotalCopybooks);
            AddParameter(insertMetrics, "$totalDependencies", dependencyMap.Metrics.TotalDependencies);
            AddParameter(insertMetrics, "$avgDependencies", dependencyMap.Metrics.AverageDependenciesPerProgram);
            AddParameter(insertMetrics, "$mostUsedCopybook", string.IsNullOrWhiteSpace(dependencyMap.Metrics.MostUsedCopybook) ? null : dependencyMap.Metrics.MostUsedCopybook);
            AddParameter(insertMetrics, "$mostUsedCopybookCount", dependencyMap.Metrics.MostUsedCopybookCount);
            AddParameter(insertMetrics, "$circularDependencies", SerializeOrNull(dependencyMap.Metrics.CircularDependencies));
            AddParameter(insertMetrics, "$analysisInsights", string.IsNullOrWhiteSpace(dependencyMap.AnalysisInsights) ? null : dependencyMap.AnalysisInsights);
            AddParameter(insertMetrics, "$mermaidDiagram", string.IsNullOrWhiteSpace(dependencyMap.MermaidDiagram) ? null : dependencyMap.MermaidDiagram);
            await insertMetrics.ExecuteNonQueryAsync(cancellationToken);
        }

        await transaction.CommitAsync(cancellationToken);
        _logger.LogInformation("Persisted dependency map for run {RunId} ({DependencyCount} dependencies)", runId, dependencyMap.Dependencies.Count);
    }

    public async Task<MigrationRunSummary?> GetLatestRunAsync(CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
SELECT id, started_at, completed_at, status, cobol_source, java_output, notes
FROM runs
ORDER BY started_at DESC
LIMIT 1";

        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        if (!await reader.ReadAsync(cancellationToken))
        {
            return null;
        }

        var summary = await MapRunSummaryAsync(connection, reader, cancellationToken);
        _logger.LogInformation("Fetched latest run {RunId}", summary.RunId);
        return summary;
    }

    public async Task<MigrationRunSummary?> GetRunAsync(int runId, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
SELECT id, started_at, completed_at, status, cobol_source, java_output, notes
FROM runs
WHERE id = $runId";
        command.Parameters.AddWithValue("$runId", runId);

        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        if (!await reader.ReadAsync(cancellationToken))
        {
            return null;
        }

        return await MapRunSummaryAsync(connection, reader, cancellationToken);
    }

    public async Task<IReadOnlyList<CobolAnalysis>> GetAnalysesAsync(int runId, CancellationToken cancellationToken = default)
    {
        var result = new List<CobolAnalysis>();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
SELECT cf.file_name,
       cf.file_path,
       a.program_description,
       a.raw_analysis,
       a.data_divisions_json,
       a.procedure_divisions_json,
       a.variables_json,
       a.paragraphs_json,
       a.copybooks_json
FROM analyses a
JOIN cobol_files cf ON a.cobol_file_id = cf.id
WHERE cf.run_id = $runId";
        command.Parameters.AddWithValue("$runId", runId);

        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            var analysis = new CobolAnalysis
            {
                FileName = reader.GetString(0),
                FilePath = reader.GetString(1),
                ProgramDescription = reader.IsDBNull(2) ? string.Empty : reader.GetString(2),
                RawAnalysisData = reader.IsDBNull(3) ? string.Empty : reader.GetString(3),
                DataDivisions = DeserializeList<string>(reader, 4) ?? new List<string>(),
                ProcedureDivisions = DeserializeList<string>(reader, 5) ?? new List<string>(),
                Variables = DeserializeList<CobolVariable>(reader, 6) ?? new List<CobolVariable>(),
                Paragraphs = DeserializeList<CobolParagraph>(reader, 7) ?? new List<CobolParagraph>(),
                CopybooksReferenced = DeserializeList<string>(reader, 8) ?? new List<string>()
            };
            result.Add(analysis);
        }

        return result;
    }

    public async Task<DependencyMap?> GetDependencyMapAsync(int runId, CancellationToken cancellationToken = default)
    {
        var dependencyMap = new DependencyMap();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);

        // Dependencies
        await using (var dependencyCommand = connection.CreateCommand())
        {
            dependencyCommand.CommandText = @"SELECT source_file, target_file, dependency_type, line_number, context FROM dependencies WHERE run_id = $runId";
            dependencyCommand.Parameters.AddWithValue("$runId", runId);
            await using var reader = await dependencyCommand.ExecuteReaderAsync(cancellationToken);
            while (await reader.ReadAsync(cancellationToken))
            {
                dependencyMap.Dependencies.Add(new DependencyRelationship
                {
                    SourceFile = reader.GetString(0),
                    TargetFile = reader.GetString(1),
                    DependencyType = reader.IsDBNull(2) ? string.Empty : reader.GetString(2),
                    LineNumber = reader.IsDBNull(3) ? 0 : reader.GetInt32(3),
                    Context = reader.IsDBNull(4) ? string.Empty : reader.GetString(4)
                });
            }
        }

        // Copybook usage
        await using (var usageCommand = connection.CreateCommand())
        {
            usageCommand.CommandText = @"SELECT program, copybook FROM copybook_usage WHERE run_id = $runId";
            usageCommand.Parameters.AddWithValue("$runId", runId);
            await using var reader = await usageCommand.ExecuteReaderAsync(cancellationToken);
            while (await reader.ReadAsync(cancellationToken))
            {
                var program = reader.GetString(0);
                var copybook = reader.GetString(1);
                if (!dependencyMap.CopybookUsage.TryGetValue(program, out var list))
                {
                    list = new List<string>();
                    dependencyMap.CopybookUsage[program] = list;
                }

                if (!list.Contains(copybook))
                {
                    list.Add(copybook);
                }
            }
        }

        foreach (var kvp in dependencyMap.CopybookUsage)
        {
            foreach (var copybook in kvp.Value)
            {
                if (!dependencyMap.ReverseDependencies.TryGetValue(copybook, out var list))
                {
                    list = new List<string>();
                    dependencyMap.ReverseDependencies[copybook] = list;
                }

                if (!list.Contains(kvp.Key))
                {
                    list.Add(kvp.Key);
                }
            }
        }

        // Metrics
        await using (var metricsCommand = connection.CreateCommand())
        {
            metricsCommand.CommandText = @"SELECT total_programs, total_copybooks, total_dependencies, avg_dependencies_per_program, most_used_copybook, most_used_copybook_count, circular_dependencies_json, analysis_insights, mermaid_diagram FROM metrics WHERE run_id = $runId";
            metricsCommand.Parameters.AddWithValue("$runId", runId);
            await using var reader = await metricsCommand.ExecuteReaderAsync(cancellationToken);
            if (await reader.ReadAsync(cancellationToken))
            {
                dependencyMap.Metrics.TotalPrograms = reader.IsDBNull(0) ? 0 : reader.GetInt32(0);
                dependencyMap.Metrics.TotalCopybooks = reader.IsDBNull(1) ? 0 : reader.GetInt32(1);
                dependencyMap.Metrics.TotalDependencies = reader.IsDBNull(2) ? 0 : reader.GetInt32(2);
                dependencyMap.Metrics.AverageDependenciesPerProgram = reader.IsDBNull(3) ? 0 : reader.GetDouble(3);
                dependencyMap.Metrics.MostUsedCopybook = reader.IsDBNull(4) ? string.Empty : reader.GetString(4);
                dependencyMap.Metrics.MostUsedCopybookCount = reader.IsDBNull(5) ? 0 : reader.GetInt32(5);
                dependencyMap.Metrics.CircularDependencies = DeserializeJson<List<string>>(reader.IsDBNull(6) ? null : reader.GetString(6)) ?? new List<string>();
                dependencyMap.AnalysisInsights = reader.IsDBNull(7) ? string.Empty : reader.GetString(7);
                dependencyMap.MermaidDiagram = reader.IsDBNull(8) ? string.Empty : reader.GetString(8);
            }
        }

        dependencyMap.CreatedAt = DateTime.UtcNow;
        return dependencyMap;
    }

    public async Task<IReadOnlyList<DependencyRelationship>> GetDependenciesAsync(int runId, CancellationToken cancellationToken = default)
    {
        var result = new List<DependencyRelationship>();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"SELECT source_file, target_file, dependency_type, line_number, context FROM dependencies WHERE run_id = $runId";
        command.Parameters.AddWithValue("$runId", runId);
        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            result.Add(new DependencyRelationship
            {
                SourceFile = reader.GetString(0),
                TargetFile = reader.GetString(1),
                DependencyType = reader.IsDBNull(2) ? string.Empty : reader.GetString(2),
                LineNumber = reader.IsDBNull(3) ? 0 : reader.GetInt32(3),
                Context = reader.IsDBNull(4) ? string.Empty : reader.GetString(4)
            });
        }

        return result;
    }

    public async Task<IReadOnlyList<CobolFile>> SearchCobolFilesAsync(int runId, string? searchTerm, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();

        if (string.IsNullOrWhiteSpace(searchTerm))
        {
            command.CommandText = @"SELECT file_name, file_path, is_copybook, content FROM cobol_files WHERE run_id = $runId";
            command.Parameters.AddWithValue("$runId", runId);
        }
        else
        {
            command.CommandText = @"
SELECT file_name, file_path, is_copybook, content
FROM cobol_files
WHERE run_id = $runId AND (file_name LIKE $term OR content LIKE $term)";
            command.Parameters.AddWithValue("$runId", runId);
            command.Parameters.AddWithValue("$term", $"%{searchTerm}%");
        }

        var result = new List<CobolFile>();
        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            result.Add(new CobolFile
            {
                FileName = reader.GetString(0),
                FilePath = reader.GetString(1),
                IsCopybook = reader.GetInt32(2) == 1,
                Content = reader.IsDBNull(3) ? string.Empty : reader.GetString(3)
            });
        }

        return result;
    }

    public async Task SaveBusinessLogicAsync(int runId, IEnumerable<BusinessLogic> businessLogicExtracts, CancellationToken cancellationToken = default)
    {
        var list = businessLogicExtracts.ToList();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var transaction = await connection.BeginTransactionAsync(cancellationToken);
        var sqliteTransaction = (SqliteTransaction)transaction;

        // Replace any existing data for this run
        await using (var deleteCmd = connection.CreateCommand())
        {
            deleteCmd.Transaction = sqliteTransaction;
            deleteCmd.CommandText = "DELETE FROM business_logic WHERE run_id = $runId";
            deleteCmd.Parameters.AddWithValue("$runId", runId);
            await deleteCmd.ExecuteNonQueryAsync(cancellationToken);
        }

        foreach (var bl in list)
        {
            await using var cmd = connection.CreateCommand();
            cmd.Transaction = sqliteTransaction;
            cmd.CommandText = @"
INSERT INTO business_logic (run_id, file_name, file_path, is_copybook, business_purpose, user_stories_json, features_json, business_rules_json)
VALUES ($runId, $fileName, $filePath, $isCopybook, $businessPurpose, $userStories, $features, $businessRules)";
            cmd.Parameters.AddWithValue("$runId", runId);
            cmd.Parameters.AddWithValue("$fileName", bl.FileName);
            cmd.Parameters.AddWithValue("$filePath", bl.FilePath);
            cmd.Parameters.AddWithValue("$isCopybook", bl.IsCopybook ? 1 : 0);
            cmd.Parameters.AddWithValue("$businessPurpose", bl.BusinessPurpose ?? (object)DBNull.Value);
            cmd.Parameters.AddWithValue("$userStories", SerializeOrNull(bl.UserStories) ?? (object)DBNull.Value);
            cmd.Parameters.AddWithValue("$features", SerializeOrNull(bl.Features) ?? (object)DBNull.Value);
            cmd.Parameters.AddWithValue("$businessRules", SerializeOrNull(bl.BusinessRules) ?? (object)DBNull.Value);
            await cmd.ExecuteNonQueryAsync(cancellationToken);
        }

        await transaction.CommitAsync(cancellationToken);
        _logger.LogInformation("Persisted business logic for {Count} files in run {RunId}", list.Count, runId);
    }

    public async Task<int?> GetLatestRunIdWithBusinessLogicAsync(string? cobolSourcePath = null, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var cmd = connection.CreateCommand();
        cmd.CommandText = @"
SELECT DISTINCT bl.run_id, r.cobol_source
FROM business_logic bl
LEFT JOIN runs r ON r.id = bl.run_id
ORDER BY bl.run_id DESC";

        await using var reader = await cmd.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            var runId = reader.GetInt32(0);
            if (cobolSourcePath is null)
            {
                return runId;
            }

            var storedSource = reader.IsDBNull(1) ? null : reader.GetString(1);
            if (BusinessLogicReuse.SamePath(storedSource, cobolSourcePath))
            {
                return runId;
            }
        }

        return null;
    }

    public async Task<IReadOnlyList<BusinessLogic>> GetBusinessLogicAsync(int runId, CancellationToken cancellationToken = default)
    {        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var cmd = connection.CreateCommand();
        cmd.CommandText = @"
SELECT file_name, file_path, is_copybook, business_purpose, user_stories_json, features_json, business_rules_json
FROM business_logic WHERE run_id = $runId ORDER BY file_name";
        cmd.Parameters.AddWithValue("$runId", runId);

        var result = new List<BusinessLogic>();
        await using var reader = await cmd.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            result.Add(new BusinessLogic
            {
                FileName = reader.GetString(0),
                FilePath = reader.GetString(1),
                IsCopybook = reader.GetInt32(2) == 1,
                BusinessPurpose = reader.IsDBNull(3) ? string.Empty : reader.GetString(3),
                UserStories = DeserializeList<UserStory>(reader, 4) ?? new List<UserStory>(),
                Features = DeserializeList<FeatureDescription>(reader, 5) ?? new List<FeatureDescription>(),
                BusinessRules = DeserializeList<BusinessRule>(reader, 6) ?? new List<BusinessRule>()
            });
        }

        return result;
    }

    public async Task DeleteBusinessLogicAsync(int runId, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var cmd = connection.CreateCommand();
        cmd.CommandText = "DELETE FROM business_logic WHERE run_id = $runId";
        cmd.Parameters.AddWithValue("$runId", runId);
        var deleted = await cmd.ExecuteNonQueryAsync(cancellationToken);
        _logger.LogInformation("Deleted business logic for {Count} files in run {RunId}", deleted, runId);
    }

    public SqliteConnection CreateConnection() => new(_connectionString);

    private static string? SerializeOrNull<T>(IEnumerable<T>? value)
    {
        if (value == null)
        {
            return null;
        }

        var list = value.ToList();
        if (list.Count == 0)
        {
            return null;
        }

        return JsonSerializer.Serialize(list, JsonOptions);
    }

    private static List<T>? DeserializeList<T>(SqliteDataReader reader, int ordinal)
    {
        if (reader.IsDBNull(ordinal))
        {
            return null;
        }

        var json = reader.GetString(ordinal);
        return DeserializeJson<List<T>>(json);
    }

    private static T? DeserializeJson<T>(string? json)
    {
        if (string.IsNullOrWhiteSpace(json))
        {
            return default;
        }

        try
        {
            return JsonSerializer.Deserialize<T>(json, JsonOptions);
        }
        catch
        {
            return default;
        }
    }

    private static async Task<int?> GetCobolFileIdAsync(SqliteConnection connection, SqliteTransaction transaction, int runId, string fileName, CancellationToken cancellationToken)
    {
        await using var command = connection.CreateCommand();
        command.Transaction = transaction;
        command.CommandText = "SELECT id FROM cobol_files WHERE run_id = $runId AND file_name = $fileName LIMIT 1";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$fileName", fileName);
        var result = await command.ExecuteScalarAsync(cancellationToken);
        return result == null ? null : Convert.ToInt32(result);
    }

    private static async Task<int> InsertPlaceholderCobolFileAsync(SqliteConnection connection, SqliteTransaction transaction, int runId, CobolAnalysis analysis, CancellationToken cancellationToken)
    {
        await using var command = connection.CreateCommand();
        command.Transaction = transaction;
        command.CommandText = @"
INSERT INTO cobol_files (run_id, file_name, file_path, is_copybook, content)
VALUES ($runId, $fileName, $filePath, 0, $content);
SELECT last_insert_rowid();";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$fileName", analysis.FileName);
        command.Parameters.AddWithValue("$filePath", analysis.FilePath ?? analysis.FileName);
        command.Parameters.AddWithValue("$content", string.Empty);
        var result = await command.ExecuteScalarAsync(cancellationToken);
        return Convert.ToInt32(result);
    }

    private static void AddParameter(SqliteCommand command, string name, object? value)
    {
        var parameter = command.CreateParameter();
        parameter.ParameterName = name;

        switch (value)
        {
            case null:
                parameter.Value = DBNull.Value;
                break;
            case double d when double.IsNaN(d) || double.IsInfinity(d):
                parameter.Value = DBNull.Value;
                break;
            default:
                parameter.Value = value;
                break;
        }

        command.Parameters.Add(parameter);
    }

    private async Task<MigrationRunSummary> MapRunSummaryAsync(SqliteConnection connection, SqliteDataReader reader, CancellationToken cancellationToken)
    {
        var runId = reader.GetInt32(0);
        var summary = new MigrationRunSummary
        {
            RunId = runId,
            StartedAt = DateTime.Parse(reader.GetString(1)),
            CompletedAt = reader.IsDBNull(2) ? null : DateTime.Parse(reader.GetString(2)),
            Status = reader.GetString(3),
            CobolSourcePath = reader.IsDBNull(4) ? string.Empty : reader.GetString(4),
            JavaOutputPath = reader.IsDBNull(5) ? string.Empty : reader.GetString(5),
            Notes = reader.IsDBNull(6) ? null : reader.GetString(6)
        };

        await using var metricsCommand = connection.CreateCommand();
        metricsCommand.CommandText = @"SELECT total_programs, total_copybooks, total_dependencies, avg_dependencies_per_program, most_used_copybook, most_used_copybook_count, circular_dependencies_json, analysis_insights, mermaid_diagram FROM metrics WHERE run_id = $runId";
        metricsCommand.Parameters.AddWithValue("$runId", runId);
        await using var metricsReader = await metricsCommand.ExecuteReaderAsync(cancellationToken);
        if (await metricsReader.ReadAsync(cancellationToken))
        {
            summary.Metrics = new DependencyMetrics
            {
                TotalPrograms = metricsReader.IsDBNull(0) ? 0 : metricsReader.GetInt32(0),
                TotalCopybooks = metricsReader.IsDBNull(1) ? 0 : metricsReader.GetInt32(1),
                TotalDependencies = metricsReader.IsDBNull(2) ? 0 : metricsReader.GetInt32(2),
                AverageDependenciesPerProgram = metricsReader.IsDBNull(3) ? 0 : metricsReader.GetDouble(3),
                MostUsedCopybook = metricsReader.IsDBNull(4) ? string.Empty : metricsReader.GetString(4),
                MostUsedCopybookCount = metricsReader.IsDBNull(5) ? 0 : metricsReader.GetInt32(5),
                CircularDependencies = DeserializeJson<List<string>>(metricsReader.IsDBNull(6) ? null : metricsReader.GetString(6)) ?? new List<string>()
            };
            summary.AnalysisInsights = metricsReader.IsDBNull(7) ? null : metricsReader.GetString(7);
            summary.MermaidDiagram = metricsReader.IsDBNull(8) ? null : metricsReader.GetString(8);
        }

        return summary;
    }

    public async Task<GraphVisualizationData?> GetDependencyGraphDataAsync(int runId)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync();

        // Get all dependencies for this run
        var query = @"
            SELECT DISTINCT source_file, target_file, dependency_type 
            FROM dependencies 
            WHERE run_id = $runId";

        await using var command = connection.CreateCommand();
        command.CommandText = query;
        command.Parameters.AddWithValue("$runId", runId);

        var nodes = new HashSet<string>();
        var edges = new List<GraphEdge>();

        await using var reader = await command.ExecuteReaderAsync();
        while (await reader.ReadAsync())
        {
            var source = reader.GetString(0);
            var target = reader.GetString(1);
            var depType = reader.IsDBNull(2) ? "DEPENDS_ON" : reader.GetString(2);

            nodes.Add(source);
            nodes.Add(target);

            edges.Add(new GraphEdge
            {
                Source = source,
                Target = target,
                Type = depType
            });
        }

        if (nodes.Count == 0 && edges.Count == 0)
        {
            _logger.LogWarning("No dependencies found in SQLite for run {RunId}", runId);
            return null;
        }

        var graphNodes = nodes.Select(n => new GraphNode
        {
            Id = n,
            Label = n,
            IsCopybook = CobolToQuarkusMigration.Helpers.SourceTypeRegistry.IsCopybook(n)
        }).ToList();

        _logger.LogInformation("Built graph from SQLite for run {RunId}: {NodeCount} nodes, {EdgeCount} edges",
            runId, graphNodes.Count, edges.Count);

        return new GraphVisualizationData
        {
            Nodes = graphNodes,
            Edges = edges
        };
    }

    // ============================================================
    // CHUNKING SUPPORT METHODS
    // ============================================================

    /// <summary>
    /// Saves chunk metadata to the database.
    /// </summary>
    public async Task SaveChunkMetadataAsync(int runId, string sourceFile, int chunkIndex,
        int startLine, int endLine, string status, List<string> semanticUnits,
        CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
            INSERT INTO chunk_metadata (run_id, source_file, chunk_index, start_line, end_line, status, semantic_units, created_at)
            VALUES ($runId, $sourceFile, $chunkIndex, $startLine, $endLine, $status, $semanticUnits, $createdAt)
            ON CONFLICT(run_id, source_file, chunk_index) DO UPDATE SET
                start_line = $startLine,
                end_line = $endLine,
                status = $status,
                semantic_units = $semanticUnits";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$sourceFile", sourceFile);
        command.Parameters.AddWithValue("$chunkIndex", chunkIndex);
        command.Parameters.AddWithValue("$startLine", startLine);
        command.Parameters.AddWithValue("$endLine", endLine);
        command.Parameters.AddWithValue("$status", status);
        command.Parameters.AddWithValue("$semanticUnits", JsonSerializer.Serialize(semanticUnits, JsonOptions));
        command.Parameters.AddWithValue("$createdAt", DateTime.UtcNow.ToString("O"));
        await command.ExecuteNonQueryAsync(cancellationToken);
    }

    /// <summary>
    /// Gets all chunk metadata for a file.
    /// </summary>
    public async Task<IReadOnlyList<ChunkMetadataDto>> GetChunkMetadataAsync(int runId, string sourceFile,
        CancellationToken cancellationToken = default)
    {
        var result = new List<ChunkMetadataDto>();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
            SELECT id, source_file, chunk_index, start_line, end_line, status,
                   semantic_units, tokens_used, processing_time_ms, error_message,
                   converted_code, created_at, completed_at
            FROM chunk_metadata
            WHERE run_id = $runId AND source_file = $sourceFile
            ORDER BY chunk_index";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$sourceFile", sourceFile);

        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            result.Add(new ChunkMetadataDto
            {
                Id = reader.GetInt32(0),
                SourceFile = reader.GetString(1),
                ChunkIndex = reader.GetInt32(2),
                StartLine = reader.GetInt32(3),
                EndLine = reader.GetInt32(4),
                Status = reader.GetString(5),
                SemanticUnits = DeserializeJson<List<string>>(reader.IsDBNull(6) ? null : reader.GetString(6)) ?? new(),
                TokensUsed = reader.IsDBNull(7) ? 0 : reader.GetInt32(7),
                ProcessingTimeMs = reader.IsDBNull(8) ? 0 : reader.GetInt64(8),
                ErrorMessage = reader.IsDBNull(9) ? null : reader.GetString(9),
                ConvertedCode = reader.IsDBNull(10) ? null : reader.GetString(10),
                CreatedAt = reader.IsDBNull(11) ? DateTime.MinValue : DateTime.Parse(reader.GetString(11)),
                CompletedAt = reader.IsDBNull(12) ? null : DateTime.Parse(reader.GetString(12))
            });
        }
        return result;
    }

    /// <summary>
    /// Saves a method signature to the database.
    /// </summary>
    public async Task SaveSignatureAsync(int runId, string sourceFile, int chunkIndex,
        string legacyName, string targetMethodName, string targetSignature,
        string returnType, string? parameters, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
            INSERT INTO signatures (run_id, source_file, chunk_index, legacy_name, target_method_name, target_signature, return_type, parameters, created_at)
            VALUES ($runId, $sourceFile, $chunkIndex, $legacyName, $targetMethodName, $targetSignature, $returnType, $parameters, $createdAt)
            ON CONFLICT(run_id, source_file, legacy_name) DO UPDATE SET
                chunk_index = $chunkIndex,
                target_method_name = $targetMethodName,
                target_signature = $targetSignature,
                return_type = $returnType,
                parameters = $parameters";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$sourceFile", sourceFile);
        command.Parameters.AddWithValue("$chunkIndex", chunkIndex);
        command.Parameters.AddWithValue("$legacyName", legacyName);
        command.Parameters.AddWithValue("$targetMethodName", targetMethodName);
        command.Parameters.AddWithValue("$targetSignature", targetSignature);
        command.Parameters.AddWithValue("$returnType", returnType);
        command.Parameters.AddWithValue("$parameters", parameters ?? (object)DBNull.Value);
        command.Parameters.AddWithValue("$createdAt", DateTime.UtcNow.ToString("O"));
        await command.ExecuteNonQueryAsync(cancellationToken);
    }

    /// <summary>
    /// Gets all signatures for a file.
    /// </summary>
    public async Task<IReadOnlyList<SignatureNode>> GetSignaturesForFileAsync(int runId, string sourceFile,
        CancellationToken cancellationToken = default)
    {
        var result = new List<SignatureNode>();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
            SELECT source_file, legacy_name, target_method_name, target_signature, return_type, chunk_index
            FROM signatures
            WHERE run_id = $runId AND source_file = $sourceFile
            ORDER BY chunk_index, legacy_name";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$sourceFile", sourceFile);

        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            result.Add(new SignatureNode
            {
                Id = $"{runId}:{reader.GetString(0)}:{reader.GetString(1)}",
                SourceFile = reader.GetString(0),
                LegacyName = reader.GetString(1),
                TargetMethodName = reader.GetString(2),
                TargetSignature = reader.GetString(3),
                ReturnType = reader.GetString(4),
                DefinedInChunk = reader.GetInt32(5)
            });
        }
        return result;
    }

    /// <summary>
    /// Gets all signatures across all files for a run.
    /// </summary>
    public async Task<IReadOnlyList<SignatureNode>> GetAllSignaturesAsync(int runId,
        CancellationToken cancellationToken = default)
    {
        var result = new List<SignatureNode>();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
            SELECT source_file, legacy_name, target_method_name, target_signature, return_type, chunk_index
            FROM signatures
            WHERE run_id = $runId
            ORDER BY source_file, chunk_index, legacy_name";
        command.Parameters.AddWithValue("$runId", runId);

        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            result.Add(new SignatureNode
            {
                Id = $"{runId}:{reader.GetString(0)}:{reader.GetString(1)}",
                SourceFile = reader.GetString(0),
                LegacyName = reader.GetString(1),
                TargetMethodName = reader.GetString(2),
                TargetSignature = reader.GetString(3),
                ReturnType = reader.GetString(4),
                DefinedInChunk = reader.GetInt32(5)
            });
        }
        return result;
    }

    /// <summary>
    /// Gets chunk processing status for all files in a run.
    /// </summary>
    public async Task<IReadOnlyList<ChunkProcessingStatus>> GetChunkProcessingStatusAsync(int runId,
        CancellationToken cancellationToken = default)
    {
        var result = new List<ChunkProcessingStatus>();
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
            SELECT source_file,
                   COUNT(*) as total_chunks,
                   SUM(CASE WHEN status = 'Completed' THEN 1 ELSE 0 END) as completed_chunks,
                   SUM(CASE WHEN status = 'Failed' THEN 1 ELSE 0 END) as failed_chunks,
                   SUM(CASE WHEN status IN ('Pending', 'Processing') THEN 1 ELSE 0 END) as pending_chunks,
                   COALESCE(SUM(processing_time_ms), 0) as total_processing_time_ms,
                   COALESCE(SUM(tokens_used), 0) as total_tokens_used
            FROM chunk_metadata
            WHERE run_id = $runId
            GROUP BY source_file
            ORDER BY source_file";
        command.Parameters.AddWithValue("$runId", runId);

        await using var reader = await command.ExecuteReaderAsync(cancellationToken);
        while (await reader.ReadAsync(cancellationToken))
        {
            var totalChunks = reader.GetInt32(1);
            var completedChunks = reader.GetInt32(2);
            result.Add(new ChunkProcessingStatus
            {
                SourceFile = reader.GetString(0),
                TotalChunks = totalChunks,
                CompletedChunks = completedChunks,
                FailedChunks = reader.GetInt32(3),
                PendingChunks = reader.GetInt32(4),
                ProgressPercentage = totalChunks > 0 ? (double)completedChunks / totalChunks * 100 : 0,
                TotalProcessingTimeMs = reader.GetInt64(5),
                TotalTokensUsed = reader.GetInt32(6)
            });
        }
        return result;
    }

    /// <summary>
    /// Updates chunk status in the database.
    /// </summary>
    public async Task UpdateChunkStatusAsync(int runId, string sourceFile, int chunkIndex,
        string status, int? tokensUsed = null, long? processingTimeMs = null,
        string? errorMessage = null, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        
        var setClauses = new List<string> { "status = $status" };
        command.Parameters.AddWithValue("$status", status);
        
        if (status == "Completed")
        {
            setClauses.Add("completed_at = $completedAt");
            command.Parameters.AddWithValue("$completedAt", DateTime.UtcNow.ToString("O"));
        }
        
        if (tokensUsed.HasValue)
        {
            setClauses.Add("tokens_used = $tokensUsed");
            command.Parameters.AddWithValue("$tokensUsed", tokensUsed.Value);
        }
        
        if (processingTimeMs.HasValue)
        {
            setClauses.Add("processing_time_ms = $processingTimeMs");
            command.Parameters.AddWithValue("$processingTimeMs", processingTimeMs.Value);
        }
        
        if (errorMessage != null)
        {
            setClauses.Add("error_message = $errorMessage");
            command.Parameters.AddWithValue("$errorMessage", errorMessage);
        }
        
        command.CommandText = $@"
            UPDATE chunk_metadata
            SET {string.Join(", ", setClauses)}
            WHERE run_id = $runId AND source_file = $sourceFile AND chunk_index = $chunkIndex";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$sourceFile", sourceFile);
        command.Parameters.AddWithValue("$chunkIndex", chunkIndex);
        
        await command.ExecuteNonQueryAsync(cancellationToken);
    }

    /// <summary>
    /// Saves converted code for a chunk.
    /// </summary>
    public async Task SaveChunkConvertedCodeAsync(int runId, string sourceFile, int chunkIndex,
        string convertedCode, CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
            UPDATE chunk_metadata
            SET converted_code = $convertedCode
            WHERE run_id = $runId AND source_file = $sourceFile AND chunk_index = $chunkIndex";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$sourceFile", sourceFile);
        command.Parameters.AddWithValue("$chunkIndex", chunkIndex);
        command.Parameters.AddWithValue("$convertedCode", convertedCode);
        await command.ExecuteNonQueryAsync(cancellationToken);
    }

    /// <summary>
    /// Gets the last completed chunk index for resumability.
    /// </summary>
    public async Task<int> GetLastCompletedChunkIndexAsync(int runId, string sourceFile,
        CancellationToken cancellationToken = default)
    {
        await using var connection = CreateConnection();
        await connection.OpenAsync(cancellationToken);
        await using var command = connection.CreateCommand();
        command.CommandText = @"
            SELECT MAX(chunk_index)
            FROM chunk_metadata
            WHERE run_id = $runId AND source_file = $sourceFile AND status = 'Completed'";
        command.Parameters.AddWithValue("$runId", runId);
        command.Parameters.AddWithValue("$sourceFile", sourceFile);
        
        var result = await command.ExecuteScalarAsync(cancellationToken);
        return result == null || result == DBNull.Value ? -1 : Convert.ToInt32(result);
    }
}

/// <summary>
/// DTO for chunk metadata from SQLite.
/// </summary>
public class ChunkMetadataDto
{
    public int Id { get; set; }
    public string SourceFile { get; set; } = string.Empty;
    public int ChunkIndex { get; set; }
    public int StartLine { get; set; }
    public int EndLine { get; set; }
    public string Status { get; set; } = string.Empty;
    public List<string> SemanticUnits { get; set; } = new();
    public int TokensUsed { get; set; }
    public long ProcessingTimeMs { get; set; }
    public string? ErrorMessage { get; set; }
    public string? ConvertedCode { get; set; }
    public DateTime CreatedAt { get; set; }
    public DateTime? CompletedAt { get; set; }
}
