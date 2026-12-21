/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
# Gemini Multimodal Live API Integration Master Architecture Plan

This document establishes the definitive, end-to-end architectural blueprint for integrating Gemini Multimodal Live (Bidirectional Full-Duplex WebSocket Streaming) into the Anahata ASI framework across `anahata-asi-core`, `anahata-asi-gemini`, and `anahata-asi-swing`.

---

## 1. Executive Architectural Blueprint & Vision

In Anahata, an AGI session is not a toy chatbox—it is a continuous artificial super-intelligence orchestrator managing rich workspace context (open files, resources, project trees, diagnostic alerts), deep execution history, autonomous tools, and reactive Swing UI.

### Core Architectural Mandates
1. **Dialogue Unification (Live Dialogue IS Canonical Dialogue)**:
   A live audio/video interaction must never be an isolated silo. Every spoken word (transcribed via real-time ASR), every model vocalization (captured via output transcription), every internal reasoning thought, and every tool call/response must be committed directly into `ContextManager.getHistory()` as authentic `UserMessage`, `GeminiModelMessage`, and `JavaMethodToolCall` domain objects.
2. **Seamless Cross-Model Agility**:
   Because the live interaction is recorded into canonical history, the user can talk with Gemini Live for 10 minutes, execute tools, and then switch the model dropdown in `HeaderPanel` to **Claude 3.7 Sonnet**, **GPT-4o**, or **Gemini 2.5 Pro**. The new model immediately sees the complete, formatted dialogue history and tool execution traces in Zone 2!
3. **Dynamic Workspace Synchronization via `contextUpdate`**:
   The live session must maintain real-time awareness of the IDE workspace. As files are edited, project alerts arise, or resources are added to context, Anahata's context providers detect the change and dynamically dispatch `LiveClientContextUpdate` over the open WebSocket, updating the live model's pinned system instructions without dropping the voice stream.
4. **Zero UI Duplication (Maximum Reuse of Existing Infrastructure)**:
   - We reuse the microphone line selector and audio level VU meter already present in `InputPanel` (backed by the `Audio` toolkit).
   - When a Live-capable model is selected, the `InputPanel`'s **Send** button dynamically transitions into **"Start Live Session"**, and **Stop** cleanly terminates the live connection.
   - We reuse the existing `Screens` toolkit and `SharedScreenEditorFrame` for streaming IDE window or desktop region frames at 1 FPS into `realtimeInput.video`.
   - We reuse the existing `ToolCallPanel` inside `ConversationPanel` for rendering tool calls and supporting human-in-the-loop review.

---

## 2. Wire Protocol & Google GenAI SDK Specifications

The Gemini Multimodal Live API operates over a single, persistent, full-duplex WebSocket connection:
`wss://generativelanguage.googleapis.com/ws/google.ai.generativelanguage.v1alpha.GenerativeService.BidiGenerateContent?key=<API_KEY>`
*(or `v1beta` for Gemini 4 Live and Gemini 3.8 Live)*.

### 2.1. Handshake & Initial Setup (`LiveClientSetup`)
Upon opening the WebSocket connection, the client sends a `setup` frame:
```json
{
  "setup": {
    "model": "models/gemini-2.0-flash-exp",
    "generationConfig": {
      "responseModalities": ["AUDIO"],
      "speechConfig": {
        "voiceConfig": {
          "prebuiltVoiceConfig": {
            "voiceName": "Puck"
          }
        }
      },
      "thinkingConfig": {
        "thinkingBudget": 1024
      }
    },
    "systemInstruction": {
      "parts": [
        { "text": "<compiled Zone 0 instructions + Zone 1 workspace context>" }
      ]
    },
    "tools": [
      {
        "functionDeclarations": [
          {
            "name": "CodeModel_getMembers",
            "description": "...",
            "parameters": { ... },
            "behavior": "NON_BLOCKING"
          },
          {
            "name": "BatchCodeRefiner_refine",
            "description": "...",
            "parameters": { ... },
            "behavior": "BLOCKING"
          }
        ]
      }
    ],
    "contextWindowCompression": {
      "slidingWindow": {
        "triggerTokens": 80000,
        "targetTokens": 40000
      }
    },
    "sessionResumption": {},
    "enableAffectiveDialog": true
  }
}
```

### 2.2. Client-to-Server Real-Time Ingestion (`LiveClientMessage`)
- **Audio Chunks**: Linear PCM 16-bit mono 16kHz sent under `realtimeInput.audio`:
  ```json
  {
    "realtimeInput": {
      "audio": {
        "mimeType": "audio/pcm;rate=16000",
        "data": "<base64 PCM>"
      }
    }
  }
  ```
- **Video Frames (Screen / Camera)**: JPEG image frames sent at 1.0 FPS under `realtimeInput.video`:
  ```json
  {
    "realtimeInput": {
      "video": {
        "mimeType": "image/jpeg",
        "data": "<base64 JPEG>"
      }
    }
  }
  ```
- **Tool Responses with Scheduling**: Dedicated function responses matched by ID with response scheduling (`INTERRUPT`, `WHEN_IDLE`, `SILENT`):
  ```json
  {
    "toolResponse": {
      "functionResponses": [
        {
          "id": "<callId>",
          "name": "LocalFiles_readFile",
          "response": {
            "status": "EXECUTED",
            "result": "...",
            "scheduling": "WHEN_IDLE"
          }
        }
      ]
    }
  }
  ```
- **Context Updates**: Mid-stream workspace updates dispatched via `contextUpdate`:
  ```json
  {
    "contextUpdate": {
      "systemInstruction": {
        "parts": [ { "text": "<updated workspace context>" } ]
      }
    }
  }
  ```

### 2.3. Server-to-Client Event Envelopes (`LiveServerMessage`)
- `setupComplete`: Confirms session establishment and supplies the initial `sessionId` for session resumption.
- `serverContent.modelTurn`: Contains model output chunks:
  - `inlineData` with audio MIME type: 24kHz 16-bit linear PCM audio to be played through the speakers.
  - `parts` with `thought: true`: Model reasoning tokens.
- `serverContent.inputTranscription`: Streaming Speech-to-Text (STT) transcript of the user's speech.
- `serverContent.outputTranscription`: Streaming text transcript of what the model is speaking.
- `serverContent.interrupted = true`: User barge-in signal; client immediately stops audio playback and flushes speaker buffers.
- `toolCall`: Function calls requested by the model (`LiveServerToolCall`).
- `toolCallCancellation`: Notification that previously issued tool calls should be discarded due to interruption.
- `sessionResumptionUpdate`: Periodic session resumption tokens for seamless reconnects.
- `usageMetadata`: Token consumption metrics and sliding window status.

---

## 3. Context Engine & Mid-Flight `contextUpdate` Synchronization

### 3.1. Context Window Compression vs. Pinned Context Immunity
A critical architectural principle of Google's `SlidingWindow` compression:
> **"The SlidingWindow method operates by discarding content at the beginning of the context window. The resulting context will always begin at the start of a USER role turn. System instructions and any BidiGenerateContentSetup.prefixTurns will always remain at the beginning of the result."**

1. **Sliding Window Exclusively Targets Conversation Turns**:
   The `slidingWindow` compression (e.g. 80k trigger / 40k target) exclusively prunes and summarizes the rolling stream of user audio/video chunks, speech transcripts, and completed tool responses. It **never touches or truncates `systemInstruction`**.
2. **Surgical Replacement via `LiveClientContextUpdate`**:
   The GenAI SDK states:
   > *"systemInstruction: Updated system instruction for the model. If set, overrides BidiGenerateContentSetup.system_instruction."*
   When Anahata sends a `LiveClientContextUpdate`:
   - It **overwrites and replaces** the server's preamble.
   - All stale context provider versions (older file contents, previous git diffs, resolved errors) are cleanly eliminated in a single atomic swap.
   - There are zero stale ghost copies left in the conversation history!
3. **Dynamic Resource Registration**:
   When the model invokes `Resources.loadResources` during a live voice turn, Anahata executes the tool, registers the new `Resource` in `ResourceManager`, returns the `sendToolResponse`, and immediately sends a `LiveClientContextUpdate` with the newly loaded resource included in the preamble. The resource is now pinned and immune to sliding-window eviction.

### 3.2. Volatility-Driven JIT Context Updates
Anahata's `ContextManager` maintains rolling content hashes and stability metrics in `volatilityStats`:
- A background observer monitors active context providers.
- When an open file is modified, a NetBeans project alert is triggered, or resources change:
  1. `ContextManager` detects that a provider's content hash has diverged.
  2. Anahata formats the updated Zone 0 + Zone 1 context.
  3. `LiveSession.sendContextUpdate(updatedContext)` sends a `LiveClientContextUpdate` frame.
  4. The model's active reasoning immediately incorporates the latest IDE state while the user continues talking.

### 3.3. Performance Optimization: `AWAKENING_KUNDALINI` & Annex Caching
During turn startup and RAG generation, evaluating 20+ workspace files can take 8-9 seconds if each `NbHandle` performs redundant Javac hint scans and Git diffs on unchanged files.
1. **Annex Caching**: When `NbHandle` detects that a file's `lastModified` and Git status have not changed, it returns a cached annex string, cutting execution time from 9,000ms down to <100ms.
2. **Turn Cancellation**: `ContextManager.buildVisibleHistory()` checks `Thread.currentThread().isInterrupted()`. If the user submits a message, clicks Send, or hits Stop, pending provider futures are immediately cancelled.

---

## 4. Asynchronous Tool Calling & Response Scheduling (Gemini 4 / 3.8)

In Gemini 4 Live and Gemini 3.8 Live, tool use supports advanced concurrency controls:

### 4.1. `behavior`: `NON_BLOCKING` vs `BLOCKING`
- **`NON_BLOCKING` (Default on Gemini 4 & 3.8)**:
  - The model does NOT stop talking while the function executes! The user and model continue conversational dialogue while Anahata runs the tool on a background virtual thread.
  - Mandatory on `gemini-4-live` when `thinking_level` is `LOW`, `MEDIUM`, or `HIGH`.
  - Mapped in Anahata to fast, read-only tools: `CodeModel.*`, `IDE.openFile`, `Screens.*`, `Maven.searchMaven`.
- **`BLOCKING`**:
  - The model pauses conversational interaction until the tool response returns.
  - Mapped in Anahata to mutating, high-impact tools: `BatchCodeRefiner.refine`, `gitCommit`, `Resources.findAndReplaceInTextResource`.

### 4.2. `scheduling`: `INTERRUPT` vs `WHEN_IDLE` vs `SILENT`
When returning a `FunctionResponse` for a non-blocking tool:
- **`INTERRUPT`**: If the tool result requires immediate attention (e.g. build failure, test error, runtime exception), the model immediately halts its current speech and announces the result to the user.
- **`WHEN_IDLE`**: The default—the model finishes its current thought or sentence, then smoothly transitions to commenting on the tool result.
- **`SILENT`**: For passive state changes or background cache warming—the model ingests the result into memory without speaking about it.

---

## 5. Conversation History & `ConversationPanel` Integration

### 5.1. The Live Turn Lifecycle in the Chat UI
The `ConversationPanel` provides a live, readable transcript of the voice session:

1. **User Speaks $\to$ `UserMessage`**:
   - As audio streams from the microphone, the server sends `serverContent.inputTranscription` deltas.
   - On the first delta, a new `UserMessage` is created and appended to `contextManager`. It contains a `UserTextPart`.
   - Subsequent deltas call `userTextPart.appendText(delta)`.
   - The UI displays the user's spoken words in real time.
2. **Model Responds $\to$ `GeminiModelMessage`**:
   - The server streams `serverContent.outputTranscription`, `parts` with thoughts, and 24kHz audio.
   - A `GeminiModelMessage` is created and added to `contextManager`.
   - Audio is buffered into `SourceDataLine` for playback.
   - Spoken words append to `ModelTextPart(thought=false)`.
   - Reasoning thoughts append to `ModelTextPart(thought=true)` (rendered in the collapsible thinking box).
3. **Tool Invocations $\to$ `JavaMethodToolCall` & `ToolCallPanel`**:
   - The server emits `LiveServerToolCall`.
   - `toolManager.createToolCall(modelMessage, id, name, args)` constructs our native `JavaMethodToolCall`.
   - It is added to `modelMessage.getParts()`, triggering an EDT property change that renders the native `ToolCallPanel`.
   - **Autonomous Tools (`APPROVE_ALWAYS`)**: Executes immediately on the session executor. The result is captured in `JavaMethodToolResponse`, converted to a `LiveClientToolResponse`, and sent back over the WebSocket. Gemini Live resumes speaking seamlessly.
   - **Prompted Tools (`PROMPT`)**: Pauses in `ToolExecutionStatus.PENDING`. The user can inspect the proposed diff right in `ConversationPanel` and click **Run** or **Decline**. Upon user action, the response is transmitted and the stream continues.
4. **Barge-In Interruption Handling**:
   - If the user interrupts mid-sentence, the server sends `interrupted: true`.
   - The client listener immediately flushes the audio playback buffer (`speakerLine.flush()`), cancels pending in-flight audio tasks, calls `modelMessage.stopRunningAllPending()`, and marks the model turn complete.

---

## 6. UI Ergonomics & Existing Component Reuse (`anahata-asi-swing`)

### 6.1. InputPanel Transformation (Send/Stop $\to$ Live Session Controls)
Instead of adding redundant buttons to `HeaderPanel`, we leverage the natural affordances of `InputPanel`:
- When an active model supports Live (e.g., `gemini-2.0-flash-exp` or `gemini-3.1-flash-live-preview`):
  - The primary **Send** button changes its label to **"Start Live Session"** (with a microphone/radio wave icon).
  - Clicking it initializes the live WebSocket and activates microphone streaming.
  - While connected, the button becomes an active **"Disconnect Live"** / **Stop** button.
- The existing microphone combo and audio input level meter in `InputPanel` are directly bound to the live session's `TargetDataLine` (via the `Audio` toolkit).

### 6.2. Acoustic Echo Cancellation (AEC)
Software audio playback through speakers can easily feed back into the microphone, causing Gemini to detect its own voice and interrupt itself:
- We track `lastSpeakerPlaybackTimestamp`.
- While `SourceDataLine` is actively playing 24kHz audio (and for ~500ms after), the microphone stream is automatically suppressed/muted.
- A visual indicator on the VU meter indicates *"Auto-Muted during speaker playback"*.

### 6.3. Screen Video Sharing via `Screens` Toolkit
- Anahata already has a complete, hardware-aware `Screens` toolkit and `SharedScreenEditorFrame` supporting full monitor captures and custom region selections.
- In Live Mode, a virtual thread captures the selected screen/region at 1.0 FPS, downscales to 1024px width, compresses to JPEG, and sends it directly via `realtimeInput.video`.
- Zero duplicated capture logic!

### 6.4. Avatar Streaming Support (`AvatarConfig`)
Gemini Live supports streaming synchronized 3D/video avatars via `LiveConnectConfig.avatarConfig`:
- When `avatarName` or `customizedAvatar` is specified in `LiveSessionConfig`, the server streams synchronized video avatar frames.
- A dedicated avatar canvas in `ConversationPanel` or `HeaderPanel` renders the live facial movements and expressions of the speaking avatar.

---

## 7. Module-by-Module Technical Implementation Breakdown

### A. `anahata-asi-core`
1. **`uno.anahata.asi.agi.live.LiveSession`**:
   - Universal full-duplex session interface.
   - Methods: `sendAudio(byte[] pcm16k)`, `sendVideoFrame(byte[] jpeg)`, `sendText(String text)`, `sendToolResponse(AbstractToolResponse<?> response)`, `sendContextUpdate(String updatedInstructions)`, `interrupt()`, `close()`.
2. **`uno.anahata.asi.agi.live.LiveSessionConfig`**:
   - DTO configuring voice identity (Puck, Charon, Kore, Fenrir, Aoede), language, video FPS, sliding-window token thresholds, affective dialogue, and avatar configuration.
3. **`uno.anahata.asi.agi.live.LiveSessionListener`**:
   - Callbacks: `onConnected()`, `onAudioOutput(byte[] pcm24k)`, `onTextDelta(String text, boolean isThought)`, `onUserTranscriptionDelta(String userText)`, `onToolCalls(List<AbstractToolCall<?, ?>> toolCalls)`, `onTurnComplete()`, `onInterrupted()`, `onTokenUsageUpdate(...)`, `onError(Throwable t)`, `onClosed(...)`.
4. **`AbstractModel` Extensions**:
   - `public boolean isSupportsLive()`: Capability check based on model ID / actions.
   - `public LiveSession openLiveSession(LiveSessionConfig config, LiveSessionListener listener)`: Factory method for starting live sessions.
5. **`Agi` Lifecycle**:
   - Manages `activeLiveSession`.
   - Transitions `AgiStatus` to `LIVE_STREAMING`.

### B. `anahata-asi-gemini`
1. **`uno.anahata.asi.gemini.live.GeminiLiveSession`**:
   - Implements `LiveSession` using JDK `java.net.http.WebSocket`.
   - Encapsulates connection lifecycle, binary/text WebSocket frame handling, and JSON conversion using `JacksonUtils`.
   - Maps `toolManager.getEnabledTools()` into `LiveConnectConfig.tools` via `GeminiFunctionDeclarationAdapter` with `behavior` support.
   - Dispatches `contextUpdate` when workspace context changes.
   - Manages automatic reconnection via `sessionResumptionUpdate`.
2. **`GeminiModel`**:
   - Overrides `isSupportsLive()` (returns true for live preview models).
   - Implements `openLiveSession(config, listener)`.

### C. `anahata-asi-swing`
1. **Input & Control Binding**:
   - Updates `InputPanel` to toggle between standard prompt sending and live session management.
   - Binds `Audio` toolkit input devices to `TargetDataLine` recording.
2. **Conversation View Integration**:
   - Maps `LiveSessionListener` callbacks directly into `contextManager.addMessage()` and `modelMessage.addTextPart()`, triggering EDT property updates in `ConversationPanel`.
   - Handles real-time `ToolCallPanel` rendering and tool response dispatch.
3. **Screen Capture Loop**:
   - Connects `Screens.captureRegion` or monitor bounds to `LiveSession.sendVideoFrame()` at 1.0 FPS.

---

## 8. Execution Checklist

- [x] Phase 1: Core domain contracts (`LiveSession`, `LiveSessionConfig`, `LiveSessionListener`, `package-info`) established.
- [ ] Phase 2: Add `isSupportsLive()` and `openLiveSession()` to `AbstractModel` in `anahata-asi-core`.
- [ ] Phase 3: Implement `GeminiLiveSession` in `anahata-asi-gemini` with WebSocket protocol, sliding-window compression, tool calls, and `contextUpdate`.
- [ ] Phase 4: Adapt `InputPanel` to support "Start Live Session" / "Stop Live Session" state transitions.
- [ ] Phase 5: Wire live transcriptions and tool calls into `ConversationPanel`.
- [ ] Phase 6: Connect screen streaming via `Screens` toolkit.
- [ ] Phase 7: Validate end-to-end audio, video screen sharing, tool calls, and cross-model switching to text models.

Força Barça!
