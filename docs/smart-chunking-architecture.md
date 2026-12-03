# Smart Chunking & Token Strategy Architecture

> **Last updated**: 2026-11-30  
> This document describes the token management and smart chunking architecture used by the Legacy Modernization Agents to process COBOL source files for migration to Java/C#.

---

## Automatic chunking

Large COBOL files (>3,000 lines or >150K characters) are automatically split at semantic boundaries (DIVISION → SECTION → paragraph) and processed with content-aware reasoning effort. A three-tier complexity scoring system analyzes each file's COBOL patterns (EXEC SQL, CICS, REDEFINES, etc.) to dynamically allocate reasoning effort and output tokens — simple files get fast processing while complex files get thorough analysis.

> [!NOTE]
> **Chunking is fully automatic. You do not choose chunks, sizes or boundaries.** Each file is measured and planned before any model call to keep requests within the configured line and token budgets. Token counts are estimates, so treat this as a target rather than a hard size guarantee.
>
> | Step | What the framework does automatically | Default (`Config/appsettings.json` → `ChunkingSettings`) |
> |---|---|---|
> | **1. Decide** | Measures each file and chunks it only when it is too large for one request; smaller files go through whole. A file under the thresholds is also chunked when its whole-program prompt would not fit the model's context budget (see below) | `AutoChunkLineThreshold` 3,000 lines · `AutoChunkCharThreshold` 150,000 chars · `AISettings.ContextWindowSize` |
> | **2. Split on meaning** | Finds DIVISIONs, SECTIONs and paragraphs and cuts at the highest-level boundary that fits, so logic is never cut mid-paragraph | Priority DIVISION > SECTION > paragraph |
> | **3. Bound each chunk** | Caps every chunk by both lines and estimated tokens | `MaxLinesPerChunk` 1,500 · `MaxTokensPerChunk` 28,000 |
> | **4. Fall back safely** | If a single unit is still too large, it switches to line-based chunks with overlap so no statement loses its surroundings | `OverlapLines` 300 |
> | **5. Carry context, not the whole file** | Keeps the last chunks in full, compresses older ones, and passes signatures and type mappings forward | `FullDetailChunkWindow` 3 · `CompressionRatio` 0.3 |
> | **6. Size the answer** | Scores COBOL complexity (SQL, CICS, REDEFINES…) to pick reasoning effort and output-token budget per file | Low / medium / high tiers |
> | **7. Pace and reassemble** | Converts different files in parallel within the TPM/RPM budget; one file's chunks run in order, each seeing the end of the previous chunk's output. Then reassembles them in order and checks for gaps, duplicates and syntax errors | `MaxParallelChunks` 6 |
>
> Run `./doctor.sh chunking-health` to see which files will be chunked. To tune, change the settings above; the split itself stays automatic.

### Context budget routing

The size thresholds do not see what a whole-program prompt adds to the source: the system prompt, analysis, business logic, REKT structural context and copybook contracts. A program under the thresholds can therefore still exceed what the model accepts. Routing also checks a context budget, which is the model's input limit minus a 10% margin for the token estimate:

- **Input limit:** `AISettings.ContextWindowSize` (or `AZURE_OPENAI_CONTEXT_WINDOW_SIZE`) when set. Otherwise a limit the provider stated when it rejected a prompt (see below). Otherwise the family default from `ModelCapabilities`, which is 200,000 for gpt-5 and later, including gpt-6.x variants. The repo does not record a provider-published limit for those models, so 200,000 is a conservative default. The value is the input limit: the most prompt tokens the provider accepts, with the output not counted. When a provider publishes an input limit, set `ContextWindowSize` to it.
- **Checks:** before conversion, a program whose source alone exceeds the budget goes to chunking. The whole-program converters check the fully assembled prompt again just before sending it. If it is over budget, the program is converted in chunks sized to fit and the prompt is never sent.
- **Log:** each re-route writes one `📐 Context budget:` line with the program name and token counts, never source.
- **When chunking cannot help:** if the shared context alone leaves no room for source, chunking is not possible. The program is sent whole as before, with a warning.
- **Token estimate:** prompt sizes are estimated at 3.25 characters a token. Code-heavy prompts have short tokens: in one run a 950,281-character repair prompt was 292,525 tokens to the provider, and the old 3.5 estimate (~271.5k) let it be sent. Estimates are now about 8% higher. Only programs within 8% of the budget are routed differently, and they now go to chunking; normal-sized programs are unaffected. The rate limiter's `TokenHelper` estimate is unchanged.
- **Prompts that cannot fit:** every model call checks its prompt before sending. Only a known limit can stop a call: a configured `ContextWindowSize` or a limit the provider stated. The call is stopped only when the estimate is over that limit by more than the 10% margin. The family default is a guess, so it never stops a call. A stopped prompt is not sent and writes `llm_call_skipped`. When the provider itself refuses a prompt as too large (for example "exceeds the model's prompt budget"), the call is recorded as `outcome: rejected` and is not retried.
- **Learned limits:** when a rejection states a limit ("… (292525 tokens; limit 272000)"), that number is kept for the provider and model for the rest of the process. A run also saves it in `output/.metrics/model-limits.json`, so later runs start with it. The latest stated value wins. OpenAI's "maximum context length is N" covers the prompt and the output together, so it is learned as N minus the call's output limit, and only when that is known. Delete the file to forget the learned limits.
- **Repairs that do not fit:** parity repair and compile repair split the work into batches that each fit, instead of stopping. See [Conversion parity](conversion-parity-validation.md#repairs-too-large-for-one-prompt). A gap or error group that does not fit even alone is reported as too large to repair and is never sent.

## Mermaid Diagram

```mermaid
flowchart TD
    subgraph INPUT["📥 FILE INTAKE"]
        A[COBOL Source File] --> B{File Size Check}
        B -->|"≤ 3,000 lines<br>≤ 150,000 chars"| C[Single-File Processing]
        B -->|"> 3,000 lines<br>> 150,000 chars"| D[Smart Chunking Required]
    end

    subgraph TOKEN_EST["🔢 TOKEN ESTIMATION"]
        C --> E[TokenHelper.EstimateCobolTokens]
        D --> E
        E -->|"COBOL: chars ÷ 3.0"| F[Estimated Input Tokens]
        E -->|"General: chars ÷ 3.5"| F
    end

    subgraph COMPLEXITY["THREE-TIER COMPLEXITY SCORING"]
        F --> G[Complexity Score Calculation]
        G -->|"Σ regex×weight + density bonuses"| H{Score Threshold}
        H -->|"< 5"| I["🟢 LOW<br>effort: low<br>multiplier: 1.5×"]
        H -->|"5 – 14"| J["🟡 MEDIUM<br>effort: medium<br>multiplier: 2.5×"]
        H -->|"≥ 15"| K["🔴 HIGH<br>effort: high<br>multiplier: 3.5×"]
    end

    subgraph OUTPUT_CALC["📐 OUTPUT TOKEN CALCULATION"]
        I --> L[estimatedOutput = input × multiplier]
        J --> L
        K --> L
        L --> M["clamp(estimated, minTokens, maxTokens)"]
        M -->|"Codex: 32,768 – 100,000"| N[Final maxOutputTokens]
        M -->|"Chat: 16,384 – 65,536"| N
    end

    subgraph CHUNKING["✂️ SMART CHUNKING"]
        D --> O[CobolAdapter.IdentifySemanticUnits]
        O --> P[Divisions / Sections / Paragraphs]
        P --> Q[SemanticUnitChunker.ChunkFileAsync]
        Q --> R{Chunking Decision}
        R -->|"≤ MaxLinesPerChunk"| S[Single Chunk]
        R -->|"Semantic units found"| T["Semantic Boundary Split<br>Priority: DIVISION > SECTION > Paragraph"]
        R -->|"No units / oversized units"| U["Line-Based Fallback<br>overlap: 300 lines"]
    end

    subgraph CONTEXT["📋 CONTEXT WINDOW MANAGEMENT"]
        T --> V[ChunkContextManager]
        U --> V
        S --> V
        V --> W["Full Detail Window<br>(last 3 chunks)"]
        V --> X["Compressed History<br>(older → 30% size)"]
        V --> Y["Cross-Chunk State<br>signatures + type mappings"]
        W --> Z[ChunkContext]
        X --> Z
        Y --> Z
    end

    subgraph RATE_LIMIT["⏱️ RATE LIMITING"]
        direction TB
        Z --> AA["LlmRateLimiter<br>(one per deployment, shared by all agents)<br>Sliding window TPM/RPM + 429 cooldown"]
        
        AA --> AC{Capacity Check}
        AC -->|"Budget: profile TPM/RPM × RateLimitSafetyFactor"| AD[Wait / Proceed]
        AC -->|"Concurrency: max 3 parallel"| AD
        AC -->|"Stagger: 2,000ms between workers"| AD
    end

    subgraph API_CALL["🤖 API CALL + ESCALATION"]
        AD --> AE{Provider Routing}
        AE -->|"Azure Codex<br>(ResponsesApiClient)"| AE1[Responses API Call]
        AE -->|"GitHub/Claude/Grok/GPT<br>(IChatClient)"| AE2["Chat Completions Call<br>+ ApplyModelSpecificOptions"]
        AE1 --> AF{Response Status}
        AE2 --> AF2{Truncation Check}
        AF2 -->|"FinishReason=Stop<br>No truncation signals"| AG[✅ Success]
        AF2 -->|"FinishReason=Length<br>or text signals<br>or unclosed code blocks"| AH2["OutputTruncationException<br>① Double maxTokens<br>② Promote effort<br>③ Thrash guard"]
        AH2 -->|"Max 2 retries"| AE2
        AH2 -->|"All retries failed"| AI["Adaptive Re-Chunking<br>Split at semantic midpoint<br>50-line overlap"]
        AF -->|"Complete"| AG
        AF -->|"Reasoning Exhaustion<br>reasoning ≥ 90% of output"| AH["Escalation Loop<br>① Double maxTokens<br>② Promote effort<br>③ Thrash guard"]
        AH -->|"Max 2 retries"| AE1
        AH -->|"All retries failed"| AI
        AI --> AE
        AF -->|"429 Rate Limited"| AJ["Shared cooldown for all agents<br>wait Retry-After (≤ RateLimitMaxWaitSeconds)<br>or back off 8s → 16s"]
        AJ --> AE1
    end

    subgraph RECONCILE["🔗 RECONCILIATION"]
        AG --> AK[Record Chunk Result]
        AK --> AL[Validate Chunk Output]
        AL --> AM{More Chunks?}
        AM -->|Yes| V
        AM -->|No| AN[Reconciliation Pass]
        AN --> AO["Merge Results<br>Resolve forward references<br>Deduplicate imports"]
    end

    subgraph FINAL["📤 FINAL OUTPUT"]
        AO --> AP[Converted Java/C# Code]
        AP --> AQ[Write to Output Directory]
    end

    classDef low fill:#d4edda,stroke:#28a745,color:#000
    classDef medium fill:#fff3cd,stroke:#ffc107,color:#000
    classDef high fill:#f8d7da,stroke:#dc3545,color:#000
    classDef process fill:#d1ecf1,stroke:#17a2b8,color:#000
    classDef rate fill:#e2d5f1,stroke:#6f42c1,color:#000

    class I low
    class J medium
    class K high
    class AA,AB,AC,AD rate
    class AE,AF,AG,AH,AI,AJ process
```

---

## ASCII Diagram

```
╔══════════════════════════════════════════════════════════════════════════════════════╗
║                        SMART CHUNKING & TOKEN STRATEGY                             ║
║                        Legacy Modernization Agents                                 ║
╚══════════════════════════════════════════════════════════════════════════════════════╝

┌─────────────────────────────────────────────────────────────────────────────────────┐
│  📥 FILE INTAKE                                                                    │
│                                                                                     │
│  COBOL Source File ──► File Size Check                                              │
│                          │                                                          │
│              ┌───────────┴───────────┐                                              │
│              │                       │                                              │
│           ≤ 3,000 lines           > 3,000 lines                                     │
│           ≤ 150,000 chars         > 150,000 chars                                   │
│              │                       │                                              │
│         Single-File             Smart Chunking                                      │
│         Processing              Required ──────────────────────────────────┐        │
│              │                                                             │        │
└──────────────┼─────────────────────────────────────────────────────────────┼────────┘
               │                                                             │
               ▼                                                             ▼
┌─────────────────────────────────────┐    ┌──────────────────────────────────────────┐
│  🔢 TOKEN ESTIMATION               │    │  ✂️  SMART CHUNKING                       │
│                                     │    │                                          │
│  TokenHelper.EstimateCobolTokens    │    │  CobolAdapter                            │
│  ┌─────────────────────────────┐    │    │    ├── IdentifySemanticUnits             │
│  │ COBOL:   chars ÷ 3.0       │    │    │    ├── ExtractVariables                  │
│  │ General: chars ÷ 3.5       │    │    │    ├── ExtractCallDependencies           │
│  │ Safety:  0.5 (truncation)  │    │    │    └── ExtractExternalReferences         │
│  └─────────────────────────────┘    │    │                │                         │
│              │                      │    │                ▼                         │
│    Estimated Input Tokens           │    │  SemanticUnitChunker.ChunkFileAsync      │
│              │                      │    │         │                                │
└──────────────┼──────────────────────┘    │    ┌────┴────┬────────────┐              │
               │                           │    │         │            │              │
               ▼                           │  ≤ Max    Semantic     No units/         │
┌─────────────────────────────────────┐    │  Lines    Units OK     Oversized         │
│  THREE-TIER COMPLEXITY SCORING      │    │    │         │            │              │
│                                     │    │  Single   Semantic    Line-Based         │
│  Score = Σ(regex × weight)          │    │  Chunk    Boundary    Fallback           │
│        + PIC density bonus (+3)     │    │    │      Split         │               │
│        + Level density bonus (+2)   │    │    │         │       overlap:            │
│        + COPY near WS/LINKAGE (+3)  │    │    │         │       300 lines           │
│        + EXEC SQL/DLI bonus (+4)    │    │    │         │            │              │
│                                     │    │    └────┬────┘            │              │
│  ┌──────────────────────────────┐   │    │         │                 │              │
│  │ Weighted Indicators:        │   │    │         ▼                 │              │
│  │  EXEC SQL ......... wt 3    │   │    │  ┌─────────────────┐     │              │
│  │  EXEC CICS ........ wt 4    │   │    │  │ Split Priority: │     │              │
│  │  EXEC DLI ......... wt 4    │   │    │  │ 1. DIVISION     │     │              │
│  │  PERFORM VARYING .. wt 2    │   │    │  │ 2. SECTION      │     │              │
│  │  EVALUATE TRUE .... wt 2    │   │    │  │ 3. Paragraph    │     │              │
│  │  SEARCH ALL ....... wt 2    │   │    │  │ 4. Any unit     │     │              │
│  │  REDEFINES ........ wt 2    │   │    │  └─────────────────┘     │              │
│  │  OCCURS DEPENDING . wt 3    │   │    │         │                 │              │
│  │  UNSTRING ......... wt 2    │   │    └─────────┼─────────────────┼──────────────┘
│  │  ALTER ............ wt 3    │   │              │                 │
│  │  GO TO DEPENDING .. wt 3    │   │              ▼                 ▼
│  │  CALL ............. wt 2    │   │  ┌──────────────────────────────────────────────┐
│  └──────────────────────────────┘   │  │  📋 CONTEXT WINDOW MANAGEMENT               │
│                                     │  │                                              │
│     Score ──► Tier Assignment       │  │  ChunkContextManager (SQLite-backed)         │
│      │                              │  │                                              │
│  ┌───┴──────┬──────────┐            │  │  ┌──────────────────────────────────────┐    │
│  │          │          │            │  │  │ Full Detail Window (last 3 chunks)   │    │
│  ▼          ▼          ▼            │  │  │  → Complete semantic unit listing    │    │
│ ┌────┐  ┌──────┐  ┌──────┐         │  │  ├──────────────────────────────────────┤    │
│ │LOW │  │MEDIUM│  │ HIGH │         │  │  │ Compressed History (older chunks)    │    │
│ │< 5 │  │ 5-14 │  │ ≥ 15 │         │  │  │  → 30% compression ratio            │    │
│ │1.5×│  │ 2.5× │  │ 3.5× │         │  │  │  → 1-line summary per chunk         │    │
│ │low │  │medium│  │ high │         │  │  ├──────────────────────────────────────┤    │
│ └──┬─┘  └──┬───┘  └──┬───┘         │  │  │ Cross-Chunk State                   │    │
│    │        │         │             │  │  │  → Method signatures (legacy→target) │    │
│    └────────┼─────────┘             │  │  │  → Type mappings (COBOL→Java/C#)    │    │
│             │                       │  │  │  → Forward reference tracking        │    │
└─────────────┼───────────────────────┘  │  └──────────────────────────────────────┘    │
              │                          │              │                                │
              ▼                          │              │  Output: ChunkContext           │
┌─────────────────────────────────────┐  └──────────────┼────────────────────────────────┘
│  📐 OUTPUT TOKEN CALCULATION        │                 │
│                                     │                 │
│  estimated = inputTokens × mult     │                 │
│                                     │                 │
│  ┌──────────────────────────────┐   │                 │
│  │ Codex Profile:              │   │                 │
│  │   min: 32,768  max: 100,000 │   │                 │
│  │   timeout: 900s (15 min)    │   │                 │
│  ├──────────────────────────────┤   │                 │
│  │ Chat Profile:               │   │                 │
│  │   min: 16,384  max: 65,536  │   │                 │
│  │   timeout: 600s (10 min)    │   │                 │
│  └──────────────────────────────┘   │                 │
│                                     │                 │
│  Floor Gate:                        │                 │
│    IF score ≥ 5 OR input ≥ min/2:   │                 │
│      enforce MinOutputTokens floor  │                 │
│    ELSE:                            │                 │
│      floor = max(4096, estimated)   │                 │
│                                     │                 │
│  Final = clamp(est, floor, max)     │                 │
│              │                      │                 │
└──────────────┼──────────────────────┘                 │
               │                                        │
               ▼                                        ▼
┌─────────────────────────────────────────────────────────────────────────────────────┐
│  ⏱️  RATE LIMITING (LlmRateLimiter)                                                 │
│                                                                                     │
│  One limiter per deployment, shared by analyzer, converters and Responses client    │
│  Budget: profile TokensPerMinute/RequestsPerMinute × RateLimitSafetyFactor          │
│  Window: 60-second sliding; a reservation counts as soon as it is granted           │
│                                                                                     │
│  Flow:                                                                              │
│   1. AcquireAsync(estimatedTokens): wait out any 429 cooldown, then for room        │
│   2. Call the model                                                                 │
│   3. Commit(actualTokens), or release the reservation on failure                    │
│   4. On 429: shared cooldown = Retry-After (default 15s) for every caller           │
│                                                                                     │
│  Speed Profiles:                                                                    │
│  ┌──────────┬───────────┬────────────┬─────────────┬────────────┬───────────┐       │
│  │ Profile  │ Reasoning │ MaxOutput  │ Par.Workers │ Stagger    │ Safety    │       │
│  ├──────────┼───────────┼────────────┼─────────────┼────────────┼───────────┤       │
│  │ TURBO    │ low (all) │ 65,536     │ 4           │ 200ms      │ 0.85      │       │
│  │ FAST     │ low/med   │ 32,768     │ 3           │ 500ms      │ —         │       │
│  │ BALANCED │ adaptive  │ 100,000    │ 2           │ 1,000ms    │ 0.70      │       │
│  │ THOROUGH │ med/high  │ 100,000    │ 2           │ 1,500ms    │ —         │       │
│  └──────────┴───────────┴────────────┴─────────────┴────────────┴───────────┘       │
│              │                                                                      │
└──────────────┼──────────────────────────────────────────────────────────────────────┘
               │
               ▼
┌─────────────────────────────────────────────────────────────────────────────────────┐
│  🤖 API CALL + ESCALATION                                                          │
│                                                                                     │
│  ┌──────────────────────────────────────────────────────────────┐                   │
│  │                Azure OpenAI Responses API                    │                   │
│  │                (gpt-5.1-codex-mini)                          │                   │
│  └──────────────────────────┬───────────────────────────────────┘                   │
│                             │                                                       │
│                    ┌────────┴────────┬──────────────────┐                           │
│                    │                 │                  │                            │
│                    ▼                 ▼                  ▼                            │
│               ✅ Complete    Reasoning Exhaustion   429 Rate Limited                │
│                    │         (reason ≥ 90% output)      │                           │
│                    │              │                      │                           │
│                    │              ▼                      ▼                           │
│                    │     ┌─────────────────┐    ┌─────────────────┐                 │
│                    │     │ Escalation Loop │    │ Exp. Backoff    │                 │
│                    │     │                 │    │ 5s → 60s max    │                 │
│                    │     │ ① 2× tokens    │    │ up to 5 retries │                 │
│                    │     │ ② ↑ effort     │    └────────┬────────┘                 │
│                    │     │    low→med→high │             │                           │
│                    │     │ ③ thrash guard  │             │                           │
│                    │     │ max 2 retries   │        ┌────┘                          │
│                    │     └───────┬─────────┘        │                               │
│                    │             │                   │                               │
│                    │        ┌────┴────┐              │                               │
│                    │     Success?  All failed        │                               │
│                    │        │         │              │                               │
│                    │        │         ▼              │                               │
│                    │        │  ┌──────────────┐      │                               │
│                    │        │  │ Adaptive     │      │                               │
│                    │        │  │ Re-Chunking  │      │                               │
│                    │        │  │              │      │                               │
│                    │        │  │ Split at     │      │                               │
│                    │        │  │ semantic     │      │                               │
│                    │        │  │ midpoint     │      │                               │
│                    │        │  │ 50-line      │      │                               │
│                    │        │  │ overlap      │      │                               │
│                    │        │  └──────┬───────┘      │                               │
│                    │        │         │              │                               │
│                    ◄────────┴─────────┴──────────────┘                              │
│                    │                                                                 │
└────────────────────┼────────────────────────────────────────────────────────────────┘
                     │
                     ▼
┌─────────────────────────────────────────────────────────────────────────────────────┐
│  🔗 RECONCILIATION & OUTPUT                                                        │
│                                                                                     │
│  ┌────────────────────────────────────────────────────────────────┐                 │
│  │ Per-Chunk Pipeline:                                           │                 │
│  │   Record Result → Validate Chunk → Store in SQLite            │                 │
│  │     └─ signatures, type_mappings, forward_references          │                 │
│  └────────────────────────────────────────────────────────────────┘                 │
│                             │                                                       │
│                    More chunks? ──Yes──► Back to Context Management                 │
│                             │                                                       │
│                            No                                                       │
│                             │                                                       │
│                             ▼                                                       │
│  ┌────────────────────────────────────────────────────────────────┐                 │
│  │ Reconciliation Pass:                                          │                 │
│  │   ├── Merge all chunk outputs                                 │                 │
│  │   ├── Resolve forward references                              │                 │
│  │   ├── Deduplicate imports/package declarations                │                 │
│  │   └── Final validation                                        │                 │
│  └────────────────────────────────────────────────────────────────┘                 │
│                             │                                                       │
│                             ▼                                                       │
│  ┌────────────────────────────────────────────────────────────────┐                 │
│  │ 📤 FINAL OUTPUT                                               │                 │
│  │   Converted Java/C# Code → output/ directory                  │                 │
│  └────────────────────────────────────────────────────────────────┘                 │
│                                                                                     │
└─────────────────────────────────────────────────────────────────────────────────────┘
```

---

## Key Constants Reference

| Constant | Value | Source |
|---|---|---|
| COBOL chars/token | 3.0 | `TokenHelper.cs` |
| General chars/token | 3.5 | `TokenHelper.cs` |
| Context budget chars/token | 3.25 | `ContextWindowBudget.cs` |
| Safety margin (truncation) | 0.5 | `TokenHelper.cs` |
| Auto-chunk char threshold | 150,000 | `appsettings.json` |
| Auto-chunk line threshold | 3,000 | `appsettings.json` |
| Max tokens per chunk | 28,000 | `appsettings.json` |
| Max lines per chunk | 1,500 | `appsettings.json` |
| Overlap lines | 300 | `appsettings.json` |
| Min semantic unit size | 50 lines | `appsettings.json` |
| Full detail chunk window | 3 chunks | `appsettings.json` |
| Compression ratio | 0.3 (30%) | `appsettings.json` |
| Max parallel chunks | 6 | `appsettings.json` |
| Parallel stagger delay | 2,000ms | `appsettings.json` |
| Token budget per minute | 300,000 | `appsettings.json` |
| Rate limit safety factor | 0.7 | `appsettings.json` |
| LOW threshold | score < 5 | `appsettings.json` |
| MEDIUM threshold | score ≥ 5 | `appsettings.json` |
| HIGH threshold | score ≥ 15 | `appsettings.json` |
| LOW multiplier | 1.5× | `appsettings.json` |
| MEDIUM multiplier | 2.5× | `appsettings.json` |
| HIGH multiplier | 3.5× | `appsettings.json` |
| Codex min output tokens | 32,768 | `appsettings.json` |
| Codex max output tokens | 100,000 | `appsettings.json` |
| Codex timeout | 900s (15 min) | `appsettings.json` |
| Escalation retries (Codex) | 2 | `appsettings.json` |
| Escalation multiplier (Codex) | 2.0× | `appsettings.json` |
| Re-chunk overlap | 50 lines | `AgentBase.cs` |
| 429 wait | `Retry-After`, else 8s then 16s | `LlmErrorClassifier.cs` |
| Longest 429 wait | 120s | `RateLimitMaxWaitSeconds` in `appsettings.json` |
| Transient retry delays | 2s, 4s, 8s | `LlmErrorClassifier.cs` |

---

## Complexity Scoring Indicators

| COBOL Pattern | Weight | Notes |
|---|---|---|
| `EXEC SQL` | 3 | Embedded SQL |
| `EXEC CICS` | 4 | CICS transactions |
| `EXEC DLI` | 4 | IMS/DB2 |
| `PERFORM VARYING` | 2 | Loop with counter |
| `PERFORM UNTIL` | 1 | Conditional loop |
| `EVALUATE TRUE` | 2 | Switch/case equivalent |
| `SEARCH ALL` | 2 | Binary search |
| `REDEFINES` | 2 | Memory overlay |
| `OCCURS n DEPENDING` | 3 | Variable-length arrays |
| `OCCURS n` | 1 | Fixed arrays |
| `COMPUTE` | 1 | Arithmetic expression |
| `INSPECT` | 1 | String inspection |
| `STRING` | 1 | String concatenation |
| `UNSTRING` | 2 | String parsing |
| `CALL 'program'` | 2 | External program call |
| `ALTER` | 3 | Dynamic GO TO (legacy) |
| `GO TO DEPENDING` | 3 | Computed GO TO |
| `COPY` | 1 | Copybook include |
| `REPLACE` | 2 | Text substitution |

**Bonus scores:**
- PIC density > 25%: +3
- Level number density > 30%: +2
- COPY near WORKING-STORAGE/LINKAGE: +3
- EXEC SQL/DLI present: +4
