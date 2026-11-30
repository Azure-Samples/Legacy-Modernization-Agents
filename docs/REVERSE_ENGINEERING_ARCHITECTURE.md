**Last updated**: 2026-11-30

# Reverse Engineering Process Architecture

## Overview

The reverse engineering process extracts business logic from COBOL source code, generating comprehensive documentation. Version 0.2 introduces **Smart Chunking** for large files (>150K chars or >3000 lines), enabling analysis of enterprise-scale codebases.

## Reverse engineering reports

**Reverse Engineering (RE)** extracts business knowledge from COBOL code **before** any conversion happens. This is the "understand first" phase.

### What It Does

The `BusinessLogicExtractorAgent` analyzes COBOL source code and produces human-readable documentation that captures:

| Output | Description | Example |
|--------|-------------|---------|
| **Business Purpose** | What problem does this program solve? | "Processes monthly customer billing statements" |
| **Use Cases** | CRUD operations identified | CREATE customer, UPDATE balance, VALIDATE account |
| **Business Rules** | Validation logic as requirements | "Account number must be 10 digits" |
| **Data Dictionary** | Field meanings in business terms | `WS-CUST-BAL` → "Customer Current Balance" |
| **Dependencies** | What other programs/copybooks it needs | CALLS: PAYMENT.cbl, COPIES: COMMON.cpy |

### Parser facts (Starforge)

Step 2 of a reverse-engineering run reads the Starforge parser evidence for the selected programs (`output/rekt/`, or `REKT_FACTS_FOLDER`). Evidence is reused when its recorded source hash matches the current file. Programs with missing or out-of-date evidence are parsed with `./doctor.sh rekt-parse`, limited to those programs, when they are under `source/`; set `RE_PARSER_STEP=off` to skip the parse. This parse runs with `STARFORGE_TEACH=off` and no input, so it never asks a question or calls your AI endpoint to teach the parser; run `./doctor.sh teach-parser` yourself for that. The step shows in the progress output and in the AI Loop (sub-stage **Starforge parse**; a fallback is recorded when no facts are available).

The report gets a **Parser Facts (Starforge)** section with no model call:

| Section | Content |
|---------|---------|
| Program Inventory | Each program, its read status (Full, Partial, Low) and whether its evidence is verified, not verified, stale or not parsed |
| Call Map | CALL, CICS LINK and XCTL targets |
| Data Access | SQL tables with operations, CICS and COBOL files with organization, TD queues, copybooks |
| CICS Transactions and Screens | Transaction IDs and BMS maps (with mapset) |
| Batch Jobs (JCL) | Jobs from the JCL facts and the programs each step runs |
| Platform Contracts | Runtime services and platform copybooks the program uses |
| Gaps | Programs not parsed, out of date, partly read, missing copybooks and evidence issues |

Every fact is marked **parser** (verified against the current source), **parser (partial)** (current evidence that did not pass every check) or **AI-inferred** (from the model only). Parser edges are authoritative: when the full dependency check does not pass, the dependency map keeps the verified parser edges and adds the model's copybooks only for programs the parser could not verify. `BusinessLogicExtractorAgent` receives a short block (at most 1,500 characters) of each program's parser facts. When no evidence can be read or made, the run continues with AI-only analysis and the report says why.

### Why This Helps

| Benefit | How |
|---------|-----|
| **Knowledge Preservation** | Documents tribal knowledge before COBOL experts retire |
| **Migration Planning** | Understand complexity before estimating conversion effort |
| **Validation** | Business team can verify extracted rules match expectations |
| **Onboarding** | New developers understand legacy systems without reading COBOL |
| **Compliance** | Audit trail of business rules for regulatory requirements |

### Running Reverse Engineering Only

```bash
./doctor.sh reverse-eng    # Extract business logic, persist to DB, launch portal
```

This generates `output/reverse-engineering-details.md` and persists the extracted business logic to the SQLite database. Results can be reused in a later `convert-only` run (see [Business Logic Persistence and --reuse-re](doctor-commands.md#business-logic-persistence-and---reuse-re)).

### Sample Output

```markdown
# Reverse Engineering Report: CUSTOMER.cbl

## Business Purpose
Manages customer account lifecycle including creation, 
balance updates, and account closure with audit trail.

## Use Cases

### Use Case 1: Create Customer Account
**Trigger:** New customer registration request
**Key Steps:**
1. Validate customer data (name, address, tax ID)
2. Generate unique account number
3. Initialize balance to zero
4. Write audit record

### Use Case 2: Update Balance
**Trigger:** Transaction posted to account
**Business Rules:**
- Balance cannot go negative without overdraft flag
- Transactions > $10,000 require manager approval code

## Business Rules
| Rule ID | Description | Field |
|---------|-------------|-------|
| BR-001 | Account number must be exactly 10 digits | WS-ACCT-NUM |
| BR-002 | Customer name is required (non-blank) | WS-CUST-NAME |
```

### Glossary Integration

Add business terms to `Data/glossary.json` for better translations:

```json
{
  "terms": [
    { "term": "WS-CUST-BAL", "translation": "Customer Current Balance" },
    { "term": "CALC-INT-RT", "translation": "Calculate Interest Rate" },
    { "term": "PRCS-PMT", "translation": "Process Payment" }
  ]
}
```

The extractor uses these translations to produce more readable reports.

## AI Models Used

| Component | Model | Purpose |
|-----------|-------|---------|
| COBOL Analyzer | `gpt-5.1-codex-mini` | Technical structure analysis (divisions, paragraphs, data) |
| Business Logic Extractor | `gpt-5.1-codex-mini` | Extraction of business rules, features, and use cases |
| Portal Chat | `gpt-5.1-chat` | Interactive Q&A about migration results |

**Configuration:** `Config/appsettings.json`
```json
{
  "AISettings": {
    "CobolAnalyzerModelId": "gpt-5.1-codex-mini",
    "ChatModelId": "gpt-5.1-chat",
    "MaxTokens": 16384
  }
}
```

## High-Level Flow

```mermaid
flowchart TB
    Start([User Runs Reverse Engineering]) --> Input[/COBOL Source Files/]
    Input --> SizeCheck{File Size Check}
    
    SizeCheck -->|"< 150K chars<br/>< 3000 lines"| Direct[Direct Processing<br/>ReverseEngineeringProcess]
    SizeCheck -->|">= 150K chars<br/>or >= 3000 lines"| Chunked[Smart Chunking<br/>ChunkedReverseEngineeringProcess]
    
    Direct --> Step1[CobolAnalyzerAgent]
    Chunked --> Chunk[ChunkingOrchestrator]
    Chunk --> ParallelAnalysis[Parallel Chunk Analysis<br/>Up to 6 workers]
    ParallelAnalysis --> Step1
    
    Step1 --> Step2[BusinessLogicExtractorAgent]
    Step2 --> Merge[Merge & Deduplicate Results]
    Merge --> Generate[Generate Documentation]
    
    Generate --> Output1[/reverse-engineering-details.md/]
    Generate --> Output2[(business_logic table<br/>SQLite migration.db)]
    
    Output1 --> End([Complete])
    Output2 --> End
    
    style SizeCheck fill:#fff4e1,stroke:#333,stroke-width:2px,color:#000
    style Chunked fill:#e1f5ff,stroke:#333,stroke-width:2px,color:#000
    style Direct fill:#e8f5e9,stroke:#333,stroke-width:2px,color:#000
    style ParallelAnalysis fill:#e1f5ff,stroke:#333,stroke-width:2px,color:#000
    style Output1 fill:#f3e5f5,stroke:#333,stroke-width:2px,color:#000
```

## Detailed Architecture

```mermaid
graph TB
    subgraph "Input Layer"
        COBOL[COBOL Source Files<br/>*.cbl, *.cpy]
    end
    
    subgraph "Orchestration Layer"
        FileHelper[FileHelper<br/>Scans directories]
        SizeRouter{Size Router<br/>>150K chars or >3K lines?}
        REProcess[ReverseEngineeringProcess<br/>Small files]
        ChunkedRE[ChunkedReverseEngineeringProcess<br/>Large files]
        ChunkOrch[ChunkingOrchestrator<br/>Creates semantic chunks]
    end
    
    subgraph "AI Agent Layer"
        CobolAnalyzer[CobolAnalyzerAgent<br/>gpt-5.1-codex-mini]
        BusinessLogic[BusinessLogicExtractorAgent<br/>gpt-5.1-codex-mini]
    end
    
    subgraph "AI Service Layer"
        SK[Semantic Kernel]
        Azure[Azure OpenAI<br/>gpt-5.1-codex-mini]
    end
    
    subgraph "Data Models"
        CobolFile[CobolFile]
        CobolAnalysis[CobolAnalysis]
        BusinessLogicModel[BusinessLogic<br/>- Use Cases<br/>- Features<br/>- BusinessRules]
    end
    
    subgraph "Chunking Infrastructure"
        ChunkPlan[ChunkingPlan]
        ChunkMeta[chunk_metadata table]
        SigRegistry[SignatureRegistry<br/>Cross-chunk consistency]
    end
    
    subgraph "Output Layer"
        DetailsMD[reverse-engineering-details.md<br/>Business logic & technical analysis]
        DB[(SQLite<br/>migration.db<br/><br/>• chunk_metadata<br/>• business_logic)]
    end
    
    COBOL --> FileHelper
    FileHelper --> SizeRouter
    SizeRouter -->|Small| REProcess
    SizeRouter -->|Large| ChunkedRE
    ChunkedRE --> ChunkOrch
    ChunkOrch --> ChunkPlan
    ChunkPlan --> ChunkMeta
    
    REProcess --> CobolAnalyzer
    ChunkedRE --> CobolAnalyzer
    ChunkedRE --> SigRegistry
    
    CobolAnalyzer --> SK
    BusinessLogic --> SK
    SK --> Azure
    
    CobolAnalyzer --> CobolAnalysis
    BusinessLogic --> BusinessLogicModel
    
    CobolAnalysis --> BusinessLogic
    
    BusinessLogicModel --> DetailsMD
    BusinessLogicModel --> DB
    CobolAnalysis --> DetailsMD
    ChunkMeta --> DB
    
    style ChunkedRE fill:#4fc3f7,stroke:#333,stroke-width:2px,color:#000
    style ChunkOrch fill:#4fc3f7,stroke:#333,stroke-width:2px,color:#000
    style CobolAnalyzer fill:#81c784,stroke:#333,stroke-width:2px,color:#000
    style BusinessLogic fill:#81c784,stroke:#333,stroke-width:2px,color:#000
    style Azure fill:#ff9800,stroke:#333,stroke-width:2px,color:#000
    style DetailsMD fill:#ba68c8,stroke:#333,stroke-width:2px,color:#000
```

## Smart Chunking (v0.2)

### When Chunking is Triggered

Files are automatically routed to `ChunkedReverseEngineeringProcess` when:
- Character count >= 150,000 chars, OR
- Line count >= 3,000 lines

### Chunking Configuration

From `Config/appsettings.json`:
```json
{
  "ChunkingSettings": {
    "MaxTokensPerChunk": 28000,
    "MaxLinesPerChunk": 1500,
    "OverlapLines": 300,
    "MinSemanticUnitSize": 50,
    "EnableChunking": true,
    "EnableParallelProcessing": true,
    "MaxParallelAnalysis": 6,
    "ParallelStaggerDelayMs": 2000
  }
}
```

### Chunking Process

```mermaid
sequenceDiagram
    participant Process as ChunkedReverseEngineeringProcess
    participant Orch as ChunkingOrchestrator
    participant DB as SQLite (chunk_metadata)
    participant Agent as CobolAnalyzerAgent
    participant AI as Azure OpenAI (gpt-5.1-codex-mini)
    
    Process->>Orch: AnalyzeFileAsync(largeFile)
    Orch->>Orch: Detect semantic boundaries<br/>(paragraphs, sections)
    Orch-->>Process: ChunkingPlan (N chunks)
    
    Process->>DB: SeedPendingChunksAsync()
    Note over DB: Stores chunk metadata<br/>for portal visibility
    
    par Parallel Processing (up to 6 workers)
        Process->>Agent: AnalyzeChunk(chunk_1)
        Agent->>AI: Technical analysis prompt
        AI-->>Agent: YAML structure
    and
        Process->>Agent: AnalyzeChunk(chunk_2)
        Agent->>AI: Technical analysis prompt
        AI-->>Agent: YAML structure
    and
        Process->>Agent: AnalyzeChunk(chunk_N)
        Agent->>AI: Technical analysis prompt
        AI-->>Agent: YAML structure
    end
    
    Process->>Process: MergeChunkAnalysesAsync()<br/>Deduplicate & order results
    Process->>DB: UpdateChunkStatus("Completed")
```

### Semantic Boundary Detection

Chunks are split at COBOL semantic boundaries to preserve context:

1. **Division boundaries** (IDENTIFICATION, DATA, PROCEDURE)
2. **Section boundaries** (INPUT-OUTPUT SECTION, WORKING-STORAGE, etc.)
3. **Paragraph boundaries** (named paragraphs in PROCEDURE DIVISION)
4. **COPY statement boundaries**

Overlap lines (default: 300) ensure context is maintained across chunks.

## Step-by-Step Process Flow

```mermaid
sequenceDiagram
    participant User
    participant Process as ReverseEngineeringProcess
    participant FileHelper
    participant SizeRouter as Size Router
    participant ChunkedProcess as ChunkedReverseEngineeringProcess
    participant CobolAgent as CobolAnalyzerAgent
    participant BusinessAgent as BusinessLogicExtractorAgent
    participant AI as Azure OpenAI (gpt-5.1-codex-mini)
    participant FS as File System
    
    User->>Process: Run reverse-engineer command
    
    rect rgba(255, 183, 77, 0.3)
    Note over Process,FileHelper: Step 1: File Discovery
    Process->>FileHelper: ScanDirectoryForCobolFilesAsync()
    FileHelper->>FS: Read *.cbl, *.cpy files
    FS-->>FileHelper: File list
    FileHelper-->>Process: List<CobolFile>
    end
    
    rect rgba(129, 199, 132, 0.3)
    Note over Process,FS: Parser Facts (no model)
    Process->>FS: Read output/rekt evidence; parse missing or stale programs (doctor.sh rekt-parse)
    FS-->>Process: Parser facts per program
    end

    rect rgba(100, 181, 246, 0.3)
    Note over Process,ChunkedProcess: Step 2: Size-Based Routing
    Process->>SizeRouter: Categorize files by size
    SizeRouter-->>Process: smallFiles[], largeFiles[]
    
    alt Large files (>150K chars or >3K lines)
        Process->>ChunkedProcess: ProcessLargeFileWithChunkingAsync()
        ChunkedProcess->>ChunkedProcess: Create chunks with overlap
        ChunkedProcess->>AI: Parallel analysis (max 6 workers)
        AI-->>ChunkedProcess: Chunk analyses
        ChunkedProcess->>ChunkedProcess: Merge & deduplicate
        ChunkedProcess-->>Process: Merged CobolAnalysis
    end
    end
    
    rect rgba(255, 183, 77, 0.3)
    Note over Process,AI: Step 3: Technical Analysis (Small Files)
    Process->>CobolAgent: AnalyzeCobolFilesAsync()
    loop For each small COBOL file
        CobolAgent->>AI: Analyze structure (YAML format)
        AI-->>CobolAgent: Program description, divisions, paragraphs
    end
    CobolAgent-->>Process: List<CobolAnalysis>
    end
    
    rect rgba(186, 104, 200, 0.3)
    Note over Process,AI: Step 4: Business Logic Extraction
    Process->>BusinessAgent: ExtractBusinessLogicAsync()
    loop For each COBOL file (all sizes)
        BusinessAgent->>AI: Extract business rules & purpose
        AI-->>BusinessAgent: Business purpose, rules, features
    end
    BusinessAgent-->>Process: List<BusinessLogic>
    end
    
    rect rgba(129, 199, 132, 0.3)
    Note over Process,FS: Generate Documentation & Persist
    Process->>Process: GenerateReverseEngineeringDetailsMarkdown()
    Process->>FS: Write reverse-engineering-details.md
    Process->>DB: SaveBusinessLogicAsync(runId, businessLogicExtracts)
    Note over DB: Stored in business_logic table<br/>for reuse via --reuse-re
    end
    
    Process-->>User: ✅ Complete with statistics
```

## Agent Responsibilities

```mermaid
mindmap
  root((Reverse Engineering))
    CobolAnalyzerAgent
      Technical Structure
        Data Divisions
        Procedure Divisions
        Variables & Paragraphs
        Copybook References
      Model: gpt-5.1-codex-mini
      Output Format: YAML
    BusinessLogicExtractorAgent
      Business Purpose
        What the code does
      Business Rules
        IF/WHEN conditions
        Validations
        Calculations
      Features
        Inputs/Outputs
        Processing steps
      Model: gpt-5.1-codex-mini
      Output: Simple markdown
    ChunkingOrchestrator
      Semantic Chunking
        Division boundaries
        Paragraph boundaries
        Section boundaries
      Overlap Management
        300 lines default
        Context preservation
      Parallel Coordination
        Up to 6 workers
        Rate limit aware
```

## Data Flow

```mermaid
flowchart LR
    subgraph Input
        F1[COBOL File 1<br/>2,000 lines]
        F2[COBOL File 2<br/>50,000 lines]
        F3[COBOL File N<br/>500 lines]
    end
    
    subgraph "Size Classification"
        Small[Small Files<br/>Direct Processing]
        Large[Large Files<br/>Smart Chunking]
    end
    
    subgraph "Chunking (Large Files Only)"
        C1[Chunk 1<br/>Lines 1-1500]
        C2[Chunk 2<br/>Lines 1200-2700]
        C3[Chunk N<br/>Lines ...]
    end
    
    subgraph "Analysis"
        A1[Analysis 1]
        A2[Analysis 2]
        A3[Analysis N]
        Merge[Merge & Dedupe]
    end
    
    subgraph "Business Logic"
        B1[BusinessLogic 1]
        B2[BusinessLogic 2]
        B3[BusinessLogic N]
    end
    
    subgraph "Output"
        BL[reverse-engineering-details.md]
        DB[(SQLite<br/>chunk_metadata<br/>business_logic)]
    end
    
    F1 --> Small --> A1
    F3 --> Small --> A3
    F2 --> Large --> C1 & C2 & C3
    C1 & C2 & C3 --> Merge --> A2
    
    A1 --> B1 --> BL
    A2 --> B2 --> BL
    A3 --> B3 --> BL
    
    B1 & B2 & B3 --> DB
    C1 & C2 & C3 --> DB
    
    style Large fill:#e1f5ff,stroke:#333,stroke-width:2px,color:#000
    style Merge fill:#e1f5ff,stroke:#333,stroke-width:2px,color:#000
    style BL fill:#e1bee7,stroke:#333,stroke-width:2px,color:#000
```

## Key Design Decisions

### 1. **Automatic Size-Based Routing**
- Files are categorized based on character count (150K) and line count (3K)
- No manual chunking flags required - detection is automatic
- `SmartMigrationOrchestrator` handles routing for full migrations

### 2. **Parallel Processing**
- Large files: chunks processed in parallel (up to 6 workers)
- Multiple large files: also processed in parallel
- Rate limiting prevents API throttling (model profile `TokensPerMinute`, shared by every agent)

### 3. **Semantic Boundary Detection**
- Chunks split at COBOL paragraph/section boundaries
- Overlap lines (300) maintain cross-chunk context
- Preserves COBOL structure semantics

### 4. **Simplified Prompts**
- Direct, actionable instructions to AI
- Removed complex classification systems
- Focus on extraction over categorization

### 5. **Unified Output**
- Single markdown file: `reverse-engineering-details.md`
- Combines business logic and technical analysis
- Focus on actionable documentation

### 6. **Agent Specialization**
- **CobolAnalyzerAgent**: Technical structure (what's in the code)
- **BusinessLogicExtractorAgent**: Business intent (what it means)

### 7. **Progress Visibility**
- Chunk metadata stored in SQLite for portal dashboard
- Real-time progress tracking via SSE updates
- Portal available at `http://localhost:5028`

### 8. **Business Logic Persistence**
- Extracted `BusinessLogic` records are persisted to the `business_logic` SQLite table via `IMigrationRepository.SaveBusinessLogicAsync`
- Enables reuse in subsequent conversion runs without re-running RE
- Business logic is not injected into conversion prompts unless `--reuse-re` is passed, in a full run too. On IBM Bank-of-Z, converters given it followed the summary instead of translating every paragraph
- Pass `--skip-reverse-engineering --reuse-re` (or answer **Y** in `./doctor.sh convert-only`) to inject persisted results into conversion prompts
- Reuse is limited to the latest run over the same source folder; files changed since that run, by content, get no business logic. Files are matched by path, and by name only when the name is unique
- The converter prompts rank the report below the COBOL source and the REKT facts
- Persisted results are visible per run in the portal via the **🔬 RE Results** button and can be deleted there

## Performance Characteristics

### Small File (~1,000 lines)
- **File Discovery**: < 1 second
- **Technical Analysis**: ~30 seconds, ~3,000 tokens
- **Business Logic**: ~10 seconds, ~1,300 tokens
- **Documentation**: < 1 second
- **Total**: ~40 seconds per file

### Large File (~50,000 lines, chunked)
- **Chunking**: ~2 seconds
- **Parallel Analysis**: ~3-5 minutes (6 workers)
- **Merge & Dedupe**: ~2 seconds
- **Business Logic**: ~30 seconds
- **Total**: ~5-6 minutes per file

### Parallelization Benefits
| Workers | 50K LOC File | Speedup |
|---------|--------------|---------|
| 1 | ~30 min | 1x |
| 3 | ~12 min | 2.5x |
| 6 | ~6 min | 5x |

## Token Usage Pattern

```mermaid
pie title Token Distribution per Small File
    "CobolAnalyzer (Input)" : 11734
    "CobolAnalyzer (Output)" : 3122
    "BusinessLogic (Input)" : 12071
    "BusinessLogic (Output)" : 1285
```

### Rate Limiting Configuration
Limits come from the model profile (`ModelProfile` or `ChatProfile`). Every agent calling the same deployment shares one `LlmRateLimiter`, so the budget and any 429 cooldown apply to the whole run.
```json
{
  "ModelProfile": {
    "TokensPerMinute": 500000,
    "RequestsPerMinute": 1000,
    "RateLimitMaxWaitSeconds": 120
  },
  "ChunkingSettings": {
    "RateLimitSafetyFactor": 0.7
  }
}
```

## Database Schema (Chunking)

### business_logic Table
```sql
CREATE TABLE business_logic (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    run_id INTEGER NOT NULL REFERENCES runs(id) ON DELETE CASCADE,
    file_name TEXT NOT NULL,
    file_path TEXT,
    is_copybook INTEGER NOT NULL DEFAULT 0,
    business_purpose TEXT,
    user_stories_json TEXT,   -- JSON array
    features_json TEXT,       -- JSON array
    business_rules_json TEXT, -- JSON array
    created_at TEXT NOT NULL DEFAULT (datetime('now')),
    UNIQUE(run_id, file_name)
);
CREATE INDEX idx_business_logic_run ON business_logic(run_id);
```

### chunk_metadata Table
```sql
CREATE TABLE chunk_metadata (
    id INTEGER PRIMARY KEY,
    run_id INTEGER,
    source_file TEXT,
    chunk_index INTEGER,
    start_line INTEGER,
    end_line INTEGER,
    content_hash TEXT,
    status TEXT,  -- Pending, Processing, Completed, Failed
    tokens_used INTEGER,
    processing_time_ms INTEGER,
    created_at TEXT,
    completed_at TEXT
);
```

### signatures Table
```sql
CREATE TABLE signatures (
    id INTEGER PRIMARY KEY,
    run_id INTEGER,
    source_file TEXT,
    signature_type TEXT,  -- Class, Method, Interface
    signature_name TEXT,
    chunk_index INTEGER
);
```

## Portal Integration

The web portal at `http://localhost:5028` provides:

- **Chunks Tab**: Real-time progress of chunk processing
- **RE Report Tab**: Generated business logic documentation
- **Reverse Engineering Results Tab**: Mermaid diagrams from analysis
- **Chat**: Interactive Q&A about results (using `gpt-5.1-chat`)
- **🔬 RE Results button** (per run card): View persisted business logic extracts (per-file story/feature/rule counts) and delete results that need to be regenerated

## Future Enhancements

1. **Incremental Analysis**: Cache results, only re-analyze changed files
2. **Domain Glossary Integration**: Add business term definitions to improve accuracy
3. **Pattern Library**: Build reusable patterns from successful analyses
4. **Quality Metrics**: Score completeness and confidence of extractions
5. **Cross-File Analysis**: Detect patterns across multiple COBOL files
6. **Cost Tracking**: Per-run token usage and API cost reporting

## CLI Commands

```bash
# Run reverse engineering only (persists results to DB, launches portal)
./doctor.sh reverse-eng

# Convert only, reusing persisted RE results (interactive prompt)
./doctor.sh convert-only
# → answer Y to inject business logic from last RE run

# Check chunking infrastructure health
./doctor.sh chunking-health

# Start portal to view results and manage RE data
./doctor.sh portal
```

## Troubleshooting

### Large File Not Chunking
- Check file size: `wc -l yourfile.cbl`
- Threshold: 150K chars OR 3000 lines
- Verify ChunkingSettings.EnableChunking = true

### Chunk Processing Slow
- Increase MaxParallelAnalysis (default: 6)
- Check the model profile's `TokensPerMinute` matches your Azure quota
- Monitor rate limiting in logs

### Incomplete Results
- Check chunk_metadata table for Failed status
- Review Logs/ folder for error details
- Run `./doctor.sh chunking-health` for diagnostics
