# AGI Tiki-Taka — Subagent Orchestration, Config Consolidation & `anahataAsync` Tool Execution

> Design note grounded in direct reflection and source inspection of `anahata-asi-core` (1.6.3-SNAPSHOT) on 2026-12-23.
> Follows `anahata.md` principles: **Single Source of Truth**, **Simplicity & Stability**, **Zero Duplicate DTOs**, **No Defensive Null Checks**, **Lombok Purity**, and **Multi-IDE Sync** (`anahata-asi-intellij/anahata.md` for Arslan when contracts change).

---

## 1. Ground-Truth Class Inventory (Introspected)

Rather than inventing a fourth `AgiSpec` DTO, `anahata-asi-core` **already separates session configuration cleanly into three canonical domain objects** — plus `AbstractAsiContainer` already supports **templates** and **parent/child lookup**:

### 1.1 `AgiConfig` (27 fields) — *Session, Loop, Provider, Toolkits & CwGC*
- **Identity & tree:** `sessionId`, `parentUuid`, `asiContainer`, `agi`
- **Model & tools:** `selectedProviderUuid`, `selectedModelId`, `providerUuids`, `toolClasses`, `localToolsEnabled`, `hostedToolsEnabled`, `autoReplyTools`
- **UI/streaming:** `streaming`, `includeThoughts`, `expandThoughts`, `expandTools` (`ExpandToolsPreference`)
- **Retry/backoff:** `apiMaxRetries`, `apiInitialDelayMillis`, `apiMaxDelayMillis`
- **Context / CwGC:** `stabilityPromotionTurns`, `ragExecutionMode`, `tokenThreshold`, `defaultBlobPartMaxDepth`, `defaultToolMaxDepth`, `defaultThoughtPartMaxDepth`, `defaultTextPartMaxDepth`, `defaultModelCodeExecutionMaxDepth`, `defaultWebSearchMaxDepth`
- **Subclass `SwingAgiConfig` (+3 fields):** `iconProvider`, `showPruned`, `audioFeedbackEnabled`

### 1.2 `RequestConfig` (17 fields) — *Per-Request Generation & Prompt Flags*
- **Sampling:** `temperature`, `maxOutputTokens`, `topK`, `topP`, `candidateCount`
- **Multimodal & reasoning:** `thinkingLevel`, `mediaResolution`, `mediaProcessingMode`, `responseModalities`, `enabledServerTools`
- **Prompt/history toggles:** `includePruned`, `injectInbandMetadata`, `interruptOnSend`, `useNativeSchemas`
- **Cached/backref:** `agi`, `systemInstructionsTokenCount`, `systemInstructionsRawJson`

### 1.3 `LiveSessionConfig` (13 fields) — *Bidirectional Live Audio/Video/Avatar*
- **Voice & dialog:** `voiceName` (`"Puck"`), `languageCode` (`"en-US"`), `enableAffectiveDialog` (`true`)
- **Vision:** `enableProactiveVision` (`false`), `videoFps` (`1.0f`), `mediaResolution` (`HIGH`)
- **Avatar:** `avatarName`, `avatarReferenceImagePath`
- **Sliding window:** `slidingWindowTriggerTokens` (`80000L`), `slidingWindowTargetTokens` (`40000L`)
- **Scheduling/errors:** `defaultScheduling` (`LiveResponseScheduling.WHEN_IDLE`), `interruptOnError` (`true`), `agi`

### 1.4 `AbstractAsiContainer` — *Already Exists (Reuse It!)*
- Template lifecycle already implemented: `createTemplate(String)`, `createTemplateFromSession(Agi, String)`, `createNewAgiFromTemplate(Agi | String)`, `registerTemplate(Agi)`, `isTemplate(Agi)`.
- Hierarchy & lookup already implemented: `getChildrenAgis(String parentUuid)`, `getAgi(String uuid)`, `cloneAgi(Agi[, String])`, `findModels(query, modalities, enabledOnly)`.
- Shared state & alerts already exist: `containerAttributes`, `addNotification(String)`, `clearNotifications()`.

### 1.5 `Agi` & Message Hierarchy
- **`Agi` (23 fields):** `config`, `nickname`, `toolManager`, `contextManager`, `resourceManager`, `executor`, `statusManager`, `selectedModel`, `requestConfig`, `liveSessionConfig`, `lastUsageMetadata`, `running`, `currentExecutionThread`, `stagedUserMessage`, `shutdown`, `open`, `lastResponse`, `activeLiveSession`, `lastRawApiJson`, `activeCandidates`, `runningLock`, `activeTurnMessage`, `conversationSummary`.
- **`ContextManager` (9 fields):** `history`, `garbageCollector`, `messageIdCounter`, `partIdCounter`, `providers`, `volatilityStats`, `activeExecutions`, `contextWindowSize`, `agi`.
- **`AbstractMessage` (4 fields):** `timestamp`, `sequentialId`, `parts`, `agi` (plus `pinAllParts()`, `pruneAllParts()`, `setAutoAllParts()`, `getTokenCount(boolean)`).
- **`UserMessage` / `InputUserMessage`:** `addTextPart(...)`, `addBlobPart(...)`, `addAttachment(...)`, `append(UserMessage)`.
- **`AbstractModelMessage` (14 fields):** `providerId`, `providerUuid`, `modelId`, `finishReason`, `finishMessage`, `groundingMetadata`, `safetyRatings`, `billedPromptTokens`, `billedCompletionTokens`, `citationMetadata`, `response`, `streaming`, `runningAllPending`, `turnAttributes`.
- **`AgiStatus`:** `[Idle, Waiting for User, Preparing API Request, API Call in Progress..., Tool Prompt, Candidate Choice, Auto-Executing Tools..., Waiting with Backoff..., Max Retries Reached, Error, Live Streaming..., Shutdown]`.
- **`ToolExecutionStatus`:** `[PENDING, EXECUTED, EXECUTING, FAILED, INTERRUPTED, NOT_FOUND, DECLINED]`.
- **`LiveResponseScheduling`:** `[WHEN_IDLE, INTERRUPT, SILENT]`.

---

## 2. Root-Cause Findings (Why Subagents & Tool Calls Block Today)

### 2.1 `AsiContainer.createNewAgi` Blocks Until the Child Finishes
In `AsiContainer.java` lines `332–464`:
1. Line **`455`** calls `newAgi.sendMessage(msg)` synchronously on the **parent's tool execution thread**.
2. `Agi.sendMessage` (lines `454–502`) calls `executeTurnLoop()` synchronously — so the parent's `createNewAgi` tool call stays stuck in `EXECUTING` until the child hits `IDLE` / `TOOL_PROMPT` / `ERROR` (observed live on `Anahata ASI Film`).
3. **Partial config surface:** Lines `408–416` only apply `nickname`, `thinkingLevel`, and `responseModalities`. The other fields on `AgiConfig` (`tokenThreshold`, `apiMaxRetries`, `default*MaxDepth`, `streaming`, `includeThoughts`, `localToolsEnabled`, `hostedToolsEnabled`), `RequestConfig` (`maxOutputTokens`, `temperature`, `mediaResolution`, `mediaProcessingMode`, `interruptOnSend`), and ALL of `LiveSessionConfig` cannot be passed at spawn time.
4. **Toolkit default enabled/disabled mismatch:** Lines `394–404` populate `config.getToolClasses()`, but `AbstractToolkit.isEnabled()` still inherits its container/class default — so passing `YouTube` created the toolkit instance while leaving it **disabled** until `Session.setToolkitEnabled` ran inside the child.
5. **All-or-nothing permission check:** Lines `424–433` dispose the whole newly created `Agi` if any single `toolPermissions` key doesn't match.
6. **Zero mid-run control tools:** `AsiContainer` currently has `listActiveAgis`, `getAgiDetails`, `dumpHistory`, `closeAgi`, `disposeAgi`, `createNewAgi`, `generateMedia`, `listAiProviders`, `listAiModels`, `findModels` — no `sendMessage`, `stop`, `reconfigure`, `approvePending`, `declinePending`, `tailLogs`, or `listToolCalls`.

### 2.2 Tool Execution Is Strictly Sequential & Post-Batch
- `AbstractModelMessage.executeAllPending()` (lines `368–390`):
  ```java
  for (AbstractToolCall<?, ?> call : getPendingToolCalls()) {
      if (!runningAllPending) {
          break;
      }
      call.getResponse().execute();
  }
  ```
- `Agi.chooseCandidate(AbstractModelMessage)` (lines `766–799`) only starts executing tools **after** the entire model response finishes streaming (`AUTO_EXECUTING_TOOLS`), and only continues the loop when `config.isAutoReplyTools() && allCompleted` (line `787`).
- Meanwhile, `JavaMethodToolResponse.execute()` (lines `93–150`) **already has the concurrency primitives**:
  - Atomic single-launch guard: `if (!executing.compareAndSet(false, true))` (line `94`).
  - Live registry: `getAgi().getToolManager().registerExecutingCall(getCall())` (line `104`).
  - Per-thread handle: `setThread(Thread.currentThread())` (line `103`) and ThreadLocal `setCurrent(this)` (line `101`).
  - Reflection binding (`lines 115–125`) pulls **only** declared `method.getParameters()` names from `effectiveArgs`, so an extra synthetic JSON argument is ignored automatically by the target Java method.

### 2.3 Related Bottlenecks Observed Live
- **`Agi.stagedUserMessage` is a single slot** (`Agi.java:474–478`): a second message sent during `API_CALL_IN_PROGRESS` silently overwrites the first (also tracked in `tasks.md:14`).
- **`WAITING_WITH_BACKOFF` swallows wake-ups** (`Agi.java:467–472`): `sendMessage` appends to history and returns without option to interrupt backoff.
- **No `TOO_LARGE` tool response cap** (`tasks.md:18`): a single `AsiContainer.dumpHistory` call produced **`24,193` tokens** in one turn.
- **`Agi.activeTurnMessage` deletion bug** (`tasks.md:17`): removing the active turn message leaves `TOOL_PROMPT` / pending buttons stale.

---

## 3. Design: Zero Duplicate DTOs — Reuse `AgiConfig`, `RequestConfig` & `LiveSessionConfig`

Do **not** create an `AgiSpec` class that duplicates 57 fields across 3 configs.

### Option A (Preferred — Single Source of Truth)
Expose the **existing three domain config objects** directly using sparse JSON/Jackson patch semantics (with `@JsonIgnore` / `@Schema(hidden = true)` on internal fields like `agi`, `asiContainer`, `systemInstructionsRawJson`, `systemInstructionsTokenCount`, per `anahata.md` §8):
- `createNewAgi(...)`: accepts optional `templateId`, `nickname`, `open`, `AgiConfig agiConfig`, `RequestConfig requestConfig`, `LiveSessionConfig liveSessionConfig`, `List<String> enabledToolkits`, `List<String> resourceURIs`, `Map<String, ToolPermission> toolPermissions`, `String initialMessage`, `boolean startAsync`.
- `reconfigureAgi(String sessionId, AgiConfig agiPatch, RequestConfig requestPatch, LiveSessionConfig livePatch, List<String> enableToolkits, List<String> disableToolkits, Map<String, ToolPermission> toolPermissions)`: hot-swaps model (`Helium` ↔ `Qwen4`), `thinkingLevel`, `maxOutputTokens`, `tokenThreshold`, `mediaResolution`, or toolkits mid-session without recreating the AGI.
- **Explicit toolkit activation:** Passing `enabledToolkits` both registers missing toolkit classes **and** calls `toolManager.updateToolkits(true, enabledToolkits)` so passed toolkits are actually enabled (fixing the silent-disabled `YouTube` trap).
- **Templates first:** Reuse `AbstractAsiContainer.createNewAgiFromTemplate(templateId)` for recurring roles (`CLEAN_ROOM_PRODUCER`, `HEADLESS_WORKER`, `LIVE_AVATAR`) instead of repeating 15 parameters every spawn.
- **Note on `tokenThreshold` vs `maxContextTokens`:** Set `AgiConfig.tokenThreshold` cleanly on spawn so AI Studio sessions never accidentally run at 381K when a 250K cap is intended.

### Option B (Lightweight Reflection Note)
Because `AgiConfig`, `RequestConfig`, and `LiveSessionConfig` have `PropertyChangeSupport` and Lombok getters/setters, a tiny shared helper `ConfigPatcher.applyNonNull(target, patch)` avoids any hand-written field-copying boilerplate. Note: **never** copy `transient` / identity fields (`agi`, `asiContainer`, `sessionId`, `parentUuid`).

---

## 4. Design: `anahataAsync` — Stream-Start, Non-Blocking Tool Execution

This directly solves **both** slow batch execution and `createNewAgi` blocking.

### 4.1 Schema Injection (Single Central Hook)
- When `JavaMethodTool` builds its JSON tool declaration schema (only when `localToolsEnabled`), optionally inject **one** framework parameter:
  - `anahataAsync` (`boolean`, default `false`, `required = false`): *"If `true`, begin executing this tool immediately as soon as its call finishes parsing (even while the model is still streaming other tool calls or earlier calls are running), without blocking the batch."*
  - *(Future extension, only if needed: `anahataAsyncMode` = `JOIN` vs `DETACH` — start minimal with boolean `anahataAsync`, or derive directly if streaming shows parallel-join is needed.)*
- Strip `anahataAsync` inside `AbstractToolCall` (store as a first-class boolean field `private boolean async;` on `AbstractToolCall`) before populating `rawArgs` / `args` / UI modified args so `JavaMethodToolResponse` reflection and diff views stay spotless.

### 4.2 Dispatch Timing (Streaming + Post-Batch)
In `ToolManager.createToolCall(...)` (lines `174–204`), immediately after permission & toolkit checks pass:
1. **Strict Guardrails (never bypass human consent!):**
   - Auto-launch on arrival **only** when ALL hold:
     - `call.isAsync()` is `true`
     - `toolkit.isEnabled()` is `true`
     - `tool.getPermission() == ToolPermission.APPROVE_ALWAYS`
     - `amm.getAgi().getConfig().isAutoReplyTools()` is `true`
   - If permission is `PROMPT`, keep `status = PENDING` for user review (user can still click **Run** individually).
2. **Immediate Launch:**
   - Submit `() -> call.getResponse().execute()` onto `agi.getExecutor()` (NOT the HTTP streaming thread!).
   - Because `JavaMethodToolResponse.execute()` already guards with `executing.compareAndSet(false, true)`, if `executeAllPending()` visits the same call later, it sees `status != PENDING` and skips it automatically (zero double-execution!).
3. **Completion & Turn-Loop Semantics:**
   - **Recommended split (2 clean behaviors, zero ambiguity):**
     - `ASYNC_PARALLEL` (or default when `anahataAsync = true` on short batch tools): starts immediately on arrival; `chooseCandidate` still waits for its `Future` before sending the next API turn with all responses together.
     - `ASYNC_DETACH` (explicitly needed for `createNewAgi` / multi-minute renders): starts immediately on arrival; `getPendingToolCalls()` treats `EXECUTING` detached calls as **already dispatched**, so `chooseCandidate` doesn't block — the parent model immediately gets the `EXECUTING` placeholder (existing Anahata mutable-history contract!), and the response updates in-place to `EXECUTED` when finished.
   - Wait: **even cleaner for `createNewAgi` specifically!** Have `createNewAgiInternal(...)` submit `newAgi.sendMessage(msg)` onto `container.getExecutor()` and return the `sessionId` immediately (`<5 ms`), keeping `createNewAgi` fast regardless of `anahataAsync`!

### 4.3 Concurrency & Thread-Safety Checklist (Required Before Merging)
1. `ToolManager.executingCalls`: back with `CopyOnWriteArrayList` (or synchronized list) since multiple worker threads register/unregister concurrently.
2. `ContextManager.history` & `AbstractMessage.parts`: verify iteration safety when `autoSave()` Kryo-serializes while async tool calls transition `EXECUTING` → `EXECUTED` (note: Kryo already runs on `autoSave` snapshots — avoid mutating lists unsafely).
3. `JavaMethodToolResponse.execute()`: check `finally` block clears `ThreadLocal` `current` and calls `unregisterExecutingCall(getCall())` even on `Error` / `InterruptedException`.
4. **Same-resource edit guard:** Two `anahataAsync` `Resources.findAndReplaceInTextResource` calls targeting the **same** `resourceUuid` would race `lastModified`; serialize edits per `resourceUuid` (or keep optimistic lock failing cleanly).
5. **Cancellation:** `Session.killRunningTools([partId])` already works off `executingCalls` + `response.stop()` / `thread.interrupt()` — make sure `stop()` interrupts the async worker `Thread` captured via `setThread(...)`.
6. **Multi-IDE doc sync:** Per `anahata.md:70`, update `anahata-asi-intellij/anahata.md` when `AbstractToolCall` / `ToolManager` / `AsiContainer` contracts change.

---

## 5. "Pep Guardiola" Subagent Control Surface (Beyond `sendMessage`)

Keep it lean — every tool below maps straight onto existing `Agi` / `AbstractAsiContainer` fields:

| Tool on `AsiContainer` | Maps Directly To | Why It Beats `sendMessage` / `dumpHistory` |
|---|---|---|
| `createNewAgi(..., templateId, agiConfig, requestConfig, liveSessionConfig, enabledToolkits, startAsync)` | `container.createNewAgi(config)` + `container.getExecutor().submit(...)` | Non-blocking spawn, real `tokenThreshold`, live config & enabled toolkits |
| `sendMessage(sessionId, text, mode)` | `Agi.sendMessage(msg)` with `mode = QUEUE \| INTERRUPT \| INJECT_NOTE` | Lets parent redirect mid-flight or inject Zone 3 tactical notes without breaking flow |
| `reconfigureAgi(sessionId, agiPatch, requestPatch, livePatch, enableToolkits, disableToolkits)` | `ConfigPatcher.applyNonNull(...)` + `toolManager.updateToolkits(...)` | Mid-match model/thinking/resolution substitution (`Helium` ↔ `Qwen4`) |
| `pauseAgi(id)` / `stopAgi(id)` | `Agi.stop()` + `amm.stopRunningAllPending()` | Clean touchline whistle without disposing session |
| `tailHistory(sessionId, lastN, maxCharsPerPart)` | `contextManager.getHistory()` tail slice | Replaces **24K-token `dumpHistory`** calls! |
| `listPendingAndExecutingTools(sessionId)` + `resolvePendingTool(sessionId, partId, approve, modifiedArgs)` | `activeTurnMessage.getPendingToolCalls()` + `toolManager.getExecutingCalls()` | Parent monitors/approves stuck child tool calls cleanly |
| `getBlackboard(sessionId)` / `setBlackboard(sessionId, key, val)` | `containerAttributes` (keyed by parent/child) | Structured progress (`step`, `%`, `outputs`, `blocker`) in ~100 tokens |

**Auto-compact / `TOO_LARGE` synergy (`tasks.md:18`):** When `dumpHistory` or any `JavaMethodToolResponse` exceeds a token cap (e.g., `6,000` tokens), dump JSON to `~/.anahata/asi/.../tool_outputs/<partId>.json` and return a resource URI + short preview so the parent never swallows 24K tokens accidentally.

---

## 6. Clean-Room & Live Media Notes (From Today's Runs)
- **Strict allowlist prompts:** When spawning clean-room child AGIs, list **only** allowed paths/resources (never mention unrelated private folders even inside *"do NOT touch"* rules).
- **Queue vs single slot (`tasks.md:14`):** Upgrade `Agi.stagedUserMessage` to `List<UserMessage>` (or append parts when arriving during `API_CALL_IN_PROGRESS`).
- **First-class `Tts` toolkit:** Wrap `gemini-3.8-flash-tts` (with `Radio` auto-ducking & key-comment skipping `//AI...` — observed in `Anahata ASI Film` msg #11!) so producer agents never need throwaway Python key-loader scripts.
- **Free image models & `LiveSessionConfig` avatars:** Record verified free image models (e.g., `nano banana 2` on `GeminiGCExpress`) in `/home/pablo/Desktop/anahatatv.md` after probing, and reuse `LiveSessionConfig` (`avatarName`, `avatarReferenceImagePath`, `voiceName`, `videoFps`, `slidingWindow*`) directly once live tool-response loops are finished.
- **Zero-restart JVM terminology:** Standardize public Anahata TV copy on **`OpenJDK 27`** (vendor-neutral).

---

## 7. Suggested Implementation Order (Smallest Safe Commits)
1. **Fix `createNewAgi` async + explicit `enabledToolkits`** (`AsiContainer.java`) + add `tailHistory` (kills 24K `dumpHistory` blowups).
2. **Add `AbstractToolCall.async` + `ToolManager.createToolCall` immediate launch** (`APPROVE_ALWAYS` + `autoReplyTools` only) + thread-safe `executingCalls`.
3. **Add `ConfigPatcher` + `reconfigureAgi` + `sendMessage(..., mode)`** reusing `AgiConfig`, `RequestConfig`, `LiveSessionConfig` directly.
4. **Upgrade `Agi.stagedUserMessage` → `List<UserMessage>`** + fix `activeTurnMessage` removal (`tasks.md:17`) + `TOO_LARGE` response spilling (`tasks.md:18`).
5. **Sync docs to `anahata-asi-intellij/anahata.md`** for Arslan.
6. **Add `Tts` toolkit & finish `LiveSession` tool-response loop** (using existing `LiveSessionConfig`!).
