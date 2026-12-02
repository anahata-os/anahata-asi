Anahata ASI Session Summary & Architecture Handover (2026-12-02)

### A. Executive Summary
This session delivered a major architectural leap across **`anahata-asi-core`**, **`anahata-asi-ide`**, **`anahata-asi-anthropic`**, **`anahata-asi-gemini`**, and **`anahata-asi-swing`**. It established the **4-Zone Prompt Topology & Volatility Caching Engine**, replaced legacy `ContextPosition` with clean `ResourceRole` and `PromptZonePreference`, introduced live **`DirectoryTreeContextProvider`** with subtree containment, built the dual-table **`ResourceManagerPanel`** console, solved the **268x Gemini tool attachment token inflation bug**, integrated **Apache PDFBox** for model-accurate PDF token calculations, and upgraded Google GenAI SDK to **`2.6.0`**.

A total of **21 atomic Git commits** (`646e717` through `de5adc6`) were verified and applied, leaving the working tree completely clean with **zero compiler alerts** across all 15 Maven modules.

---

### B. Core 4-Zone Prompt Topology & Volatility Caching Engine

#### 1. The 4-Zone Layout
```
┌────────────────────────────────────────────────────────┐
│ ZONE 0: System Instructions (Immutable Directives)     │
│ - Mission-critical core persona, rules, tool wrappers  │
│ - Project guidelines (anahata.md via SYSTEM_INSTRUCTION)│
├────────────────────────────────────────────────────────┤
│ ZONE 1: Prompt Prefix (Before History)                 │
│ - High-stability workspace context providers           │
│ - Sorted by turnsUnchanged DESC (most stable first)    │
│ - 100% cached across turns (maximizing LLM prefix hit) │
├────────────────────────────────────────────────────────┤
│ ZONE 2: Conversation History                           │
│ - Chronological User & Assistant turns                 │
│ - Managed by Context Window Garbage Collector (CwGC)   │
│   (AUTO, PINNED, PRUNED depth-based sinking stack)     │
├────────────────────────────────────────────────────────┤
│ ZONE 3: Prompt Suffix (Live Turn Telemetry - After)    │
│ - Just-in-Time, volatile execution telemetry           │
│ - Real-time metrics: mouse coords, open windows, time  │
│ - Terminal Context Provider Execution Telemetry table  │
└────────────────────────────────────────────────────────┘
```

#### 2. Cache Poisoning Elimination & The Terminal Telemetry Table
- **Problem**: Previously, `(Provider X took: 12ms, Tokens: 4,120)` was appended directly to the text of every provider. Because durations vary on every turn, this introduced micro-mutations throughout the prompt, invalidating preceding KV-cache blocks.
- **Solution**: Completely removed timing suffixes from provider bodies. All execution durations are consolidated into a single **Terminal Provider Execution Telemetry Table** at the absolute tail of Zone 3. Timing fluctuations never invalidate any preceding tokens in the prompt!

#### 3. Volatility Engine (`ProviderVolatilityRecord.java`)
- Tracks `turnsUnchanged`, `lastContentHash` (64-bit FNV-1a), `lastDurationMillis`, and `lastTokenCount`.
- Providers evaluate fresh JIT during `AWAKENING_KUNDALINI`.
- If content remains unchanged for $\ge 3$ consecutive turns (`AgiConfig.stabilityPromotionTurns`), the provider is automatically promoted from Zone 3 (Suffix) to **Zone 1 (Prefix)**!
- If a provider's content mutates, its hash changes, stability resets to 0, and it drops to Zone 3 until it stabilizes.

#### 4. Clean Governance: `ResourceRole` & `PromptZonePreference`
- **`ContextPosition.java` Deleted**: Legacy enum completely removed.
- **`ResourceRole.java` (`uno.anahata.asi.agi.resource`)**:
  * `SYSTEM_INSTRUCTION` (Zone 0 System Directives)
  * `WORKSPACE_CONTEXT` (RAG Context)
- **`PromptZonePreference.java` (`uno.anahata.asi.agi.context`)**:
  * `AUTO`: Volatility engine dynamically routes based on stability counter.
  * `BEFORE_HISTORY`: Force pinned to Zone 1 (Prefix).
  * `AFTER_HISTORY`: Force pinned to Zone 3 (Suffix).
- **Polymorphic `ContextManager.java`**: Purged of all `instanceof Resource` checks; treats all `ContextProvider`s uniformly.
- **`ResourceManager.java`**: Emits the sortable **`Managed Resources Catalog`** table and system instruction headers block in `populateMessage()`.
- **`CoreContextProvider.java`**: Pinned to `AFTER_HISTORY`, documents 4-zone prompt topology and `AgiStatus` turn lifecycle.

---

### C. Live `DirectoryTreeContextProvider` & Subtree Containment Normalization

1. **`DirectoryTreeContextProvider.java` (`uno.anahata.asi.agi.resource`)**:
   - High-performance, depth-bounded (default 6) live directory tree context provider.
   - Built-in noise filters: ignores `.git`, `node_modules`, `target`, `.idea`, `.gradle`, `__pycache__`, `.DS_Store`.
   - Symlink-aware (`🔗 link -> target`), avoiding circular loops.
   - Token-optimized compact format: `[Size, LastModified, MIME]` (~15 tokens per file).
   - Defaults to `PromptZonePreference.AUTO`: promotes to Zone 1 after 3 turns unchanged!
2. **Subtree Containment Normalization (`ResourceManager.java`)**:
   - If `/home/pablo/Anahata Legal` is registered, adding `Anahata Legal/Contracts` skips registration as redundant.
   - If `Anahata Legal/Contracts` was previously loaded, adding `Anahata Legal` automatically collapses and replaces the child with the root parent.
3. **Tools in `Resources.java`**:
   - `loadDirectoryTree(directoryPath, maxDepth, globFilter)`
   - `updateDirectoryTree(directoryPath, maxDepth, globFilter)`
   - `unloadDirectoryTree(directoryPath)`
   - *(Note: `listDirectoryTrees` was omitted as redundant since trees are already visible in prompt and UI).*
4. **Drag & Drop in `InputPanel.java`**:
   - Dropping folders automatically registers directory trees and displays `ExceptionDialog` on failure.

---

### D. UI & Observability Overhaul in Swing

1. **`ContextTreeTableModel.java` & `ContextPanel.java`**:
   - Added instant hierarchical search filter bar: `[ 🔍 Filter context... ]`. Matching nodes expand automatically; non-matching branches are hidden.
   - Added dedicated columns: **`Zone`** (`Z0`, `Z1`, `Z3`), **`Turns`** (`turnsUnchanged`), and **`Duration`** (`lastDurationMillis`) with numerical sorting.
2. **`ContextProviderDetailsPanel.java`**:
   - Reusable header card showing Provider Name, FQN, Canonical ID, Description, `[x] Providing Context`, `● Effectively Providing: Yes/No`, interactive `Prompt Zone` combobox, and live volatility telemetry (`Active Zone`, `Turns Unchanged`, `Hash`, `Duration`, `Tokens`).
   - Embedded in `ContextProviderPanel` and `ResourcePanel`.
3. **`ResourceNode.java`**:
   - Status column displays role awareness: `live (Workspace)` vs. `live (System)`.
4. **`ResourcePanel.java`**:
   - Disables `zoneCombo` with explanatory tooltip when `role == ResourceRole.SYSTEM_INSTRUCTION`.
5. **`ResourceManagerPanel.java`**:
   - Dedicated dual-table console replacing generic provider panel when `Resource Manager` is selected in context tree.
   - Toggled tables for **`Resources (X)`** and **`Directory Trees (Y)`** with real-time row filtering and truncated view warning highlighters.
6. **`StatusPanel.java` & `SwingAgiConfig.java`**:
   - `audioFeedbackEnabled` has an explicit reactive setter with `propertyChangeSupport`.
   - Bell toggle button binds directly to `agiConfig.isAudioFeedbackEnabled()`, persisting across session saves and restarts.
7. **`InputPanel.java`**:
   - Permanent status bar chip: `<toolsIcon> 12 (2) | <resourcesIcon> 6 (1) | ⚠️ X truncated | 📁 1`. Uses theme-adaptive `getMutedFg()`.

---

### E. Token Accounting & Multimodal Billing Findings

#### 1. The 268x Gemini Tool Attachment Token Inflation Bug (Solved!)
- **Symptom**: Calling `Screens.takeScreenshot(0)` caused the model message and context panel to report **298,255 tokens** for a single 311 KB PNG!
- **Root Cause**: In `GeminiModel.countTokens(AbstractToolResponse)`:
  It called `Part googlePart = GeminiPartAdapter.toGoogleFunctionResponsePart(toolResponse);` and then `getLocalTokenizer().countTokens(googlePart.toJson())`.
  `FunctionResponsePart` serialized the 311 KB image into a **425,382-character Base64 string** inside `toJson()`.
  Google's `LocalTokenizer` is a **pure text BPE tokenizer**. It saw 425,382 characters of Base64 and tokenized it into **297,223 text tokens**! Line 293 then added 1,032 tile tokens on top $\to 298,255$ tokens!
- **Resolution**: Overloaded `GeminiPartAdapter.toGoogleFunctionResponsePart(anahataResponse, boolean includeAttachments)`.
  When counting tokens, `includeAttachments = false`: Google's `LocalTokenizer` tokenizes only the text response (function name, args, status, logs $\approx 80$ tokens). Then multimodal tokens are added via `countTokens(att.getData(), att.getMimeType())` ($1,032$ tokens).
  **Token count dropped from 298,255 down to ~1,112 tokens!**

#### 2. Model-Accurate PDF Token Calculation
- Added **Apache PDFBox 2.0.24** to `anahata-asi-core/pom.xml` and managed in parent POM via `<pdfbox.version>2.0.24</pdfbox.version>` (upgradeable to `2.0.33`).
- In `AbstractModel.java`: Added `getPdfPageCount(byte[] data)` and `countPdfTokens(byte[] data)`:
  * **Google Gemini**: $560\text{ tokens/page}$ (official default medium resolution).
  * **Anthropic Claude**: $1{,}600\text{ tokens/page}$ (official document rasterization rate).
  * **OpenAI**: $1{,}000\text{ tokens/page}$ (Vision tile average).
- Eliminates the old bug where `BlobPart` estimated PDFs as `length / 4` (millions of tokens) and `GeminiModel` estimated flat 258 tokens regardless of page count.

#### 3. Anthropic Alternating-Role Normalization Pass
- Added strict message alternation pass in `AnthropicModel.java`. Consecutive same-role messages are merged into a single payload message, preventing HTTP 400 rejection.

#### 4. Google GenAI SDK 2.x Upgrade (`2.6.0`)
- Upgraded `google-genai` from `1.69.0` to **`2.6.0`** in parent POM.
- Supported features:
  * `PartMediaResolution`: Granular per-item resolution levels (`low`, `medium`, `high`, `ultra_high`).
  * `partMetadata`: Attaches resource UUIDs directly to parts.
  * `mediaProcessingMode`: `STATIC` vs `AGENTIC`.

---

### F. Master Task Ledger for Next Session

```
┌────────────────────────────────────────────────────────────────────────────────────────┐
│ 🔄 NEXT IN QUEUE (Immediate Execution after Reload)                                    │
├────────────────────────────────────────────────────────────────────────────────────────┤
│ 1. MediaResolution Integration across Core & Gemini:                                   │
│    - Define MediaResolution enum (LOW, MEDIUM, HIGH, ULTRA_HIGH) in core provider     │
│    - Add defaultMediaResolution to RequestConfig (editable in RequestConfigPanel)     │
│    - Add per-item mediaResolution override in Resource / MediaView / Part              │
│    - Map to Google PartMediaResolution in GeminiPartAdapter                            │
│ 2. Desktop MIME & Folder Icons:                                                        │
│    - Create DirectoryTreeNode using FlatLaf UIManager FileView.directoryIcon           │
│    - Map PDF, image, audio, video in DefaultIconProvider                               │
│    - Create AudioModalityIcon in uno.anahata.asi.swing.icons for naming symmetry        │
│ 3. ResourceManagerPanel Table Enhancements:                                            │
│    - Add right-click JPopupMenu on table rows (Open in Editor, Select in Context Tree, │
│      Open in System, Set Full View, Toggle Providing, Remove from Context)             │
│    - Single vs. multi-selection action enablement rules                                │
└────────────────────────────────────────────────────────────────────────────────────────┘

┌────────────────────────────────────────────────────────────────────────────────────────┐
│ 📋 BACKLOGGED FOR LATER                                                                │
├────────────────────────────────────────────────────────────────────────────────────────┤
│ - WebM EBML duration header parsing in MediaMetadataUtils (video billed at 263 tok/s)  │
│ - Deprecating Flexmark in favor of Atlassian commonmark-java                           │
└────────────────────────────────────────────────────────────────────────────────────────┘
```

---

### G. Verification & Build Command
All 21 Git commits are cleanly applied. Working tree is clean:
```bash
mvn clean install -DskipTests
```
After building, run **`nbmreload`** or restart NetBeans to launch on the complete 1.6.0 runtime!

Força Barça!
