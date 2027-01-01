/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
# Anahata ASI Release Notes

Human-readable changelog summarizing what ships in each Anahata ASI release (Desktop, NetBeans Studio, and IntelliJ Studio) so users know what they are getting before upgrading.

---

## v1.6.4 (In Progress — Road to Singularity)

> **Upgrade & Session Safety Note:** Starting with this release, every AGI session is stored in its own dedicated directory (`sessions/active/<uuid>/`) alongside a parallel, version-immune plain-text backup (`<uuid>-just-in-case.txt`). Legacy flat `<uuid>.kryo` sessions migrate automatically on first boot. If a serialized `.kryo` file cannot be restored across versions, Anahata now performs **in-place same-UUID crash recovery**—archiving the unloadable Kryo and crashed backup without touching your session directory and opening a recovered session with your full plain-text transcript attached.

### Full-Duplex Multimodal Live Models (Beta)
- **Bidirectional Live Architecture (`anahata-asi-core` + `anahata-asi-gemini`):** Moved all Live turn, message, part, and tool-call orchestration into `AbstractLiveSession` so Swing, JavaFX, and future UIs stay thin adapters.
- **Event-Driven Live Tool Calls:** Both `APPROVE_ALWAYS` and manually approved/declined `PROMPT` tool calls stream typed `FunctionResponse` scheduling (`WHEN_IDLE`, `INTERRUPT`, `SILENT`) back over the live WebSocket with at-most-once dispatch and server-side `toolCallCancellation` support.
- **Prior Conversation History Replay (Token Budgeted):** Seed trailing conversation turns into fresh Live sessions walking backwards from the most recent message up to `historyReplayMaxTokens` (with toggles for tool calls, thoughts, and media blobs).
- **Unified `RequestConfig` & `AvatarMode`:** Live setup forwards `RequestConfig` (`temperature`, `topP`, `topK`, `maxOutputTokens`, `mediaResolution`, `thinkingLevel`) directly, supports `AvatarMode` (`NONE`, `PREBUILT`, `CUSTOM_IMAGE`) with bundled `/anahata-avatar.png`, and defaults `enableAffectiveDialog` to `false` for `models/gemini-4-live` compatibility.
- **Acoustic Echo Cancellation (AEC) & Live VU Telemetry:** Replaced blind hard-muting with configurable RMS barge-in gating (`echoCancellationEnabled` + `bargeInRmsThreshold`) and a real-time 20 Hz `LIVE` / `AEC Muted` / `Barge-In!` meter on `MicrophonePanel`.
- **Live Context Provider Loop & Telemetry:** Added FNV-1a hash-diffing, `Context Update Frequency (Hz)` pacing, sliding-window compression auto-resync with cooldown, a manual **Re-sync Context** button, full 4-modality `UsageMetadata` breakdown (`Prompt`, `Candidates`, `Cached`, `Thoughts`, `Tools`), and clickable **`ProviderLedStripPanel`** LEDs that inspect any provider's UI in a dedicated frame.
- **Model-Aware Context Window Bar:** `AgiConfig.tokenThreshold` now defaults to `0` (*Model Default*), automatically reflecting the active model's real input window (e.g., `/ 131,072` on `models/gemini-4-live`, `/ 1,048,576` on Gemini 4 Neon).

### Webcam, RTSP IP Cameras & FaceTime-Style PiP
- **New `Webcam` Toolkit (OpenCV):** Discovers USB cameras (`0..10`) and supports user-added **RTSP / HTTP IP camera streams** (e.g., Tapo / security cams) with automatic credential masking in logs and tooltips.
- **Floating FaceTime PiP Window (`WebcamPipWindow`):** Always-on-top, non-focus-stealing, flicker-free opaque `JWindow` with draggable/resizable frame, `◐` 50% Ghost opacity mode, and a **550 ms glowing green AI-Sent shutter pulse** whenever a frame is transmitted to the model.
- **Zero-Leak Lifecycle & Agnostic Toolbar:** Added `AnahataToolkit.shutdown()` across `Agi` / `ToolManager` (cleanly stopping OpenCV cameras, Radio streams, and Selenium browser drones on session disposal). Upgraded `ToolbarPanel` and the Context tree to render reactive `ToolkitUI` icons (including multi-resolution reactive `JFrame` icons on `Screens`, `Webcam`, and `Radio`, plus `JToggleButton`s and vector icons in `WebcamPanel`).

### Gemini Server-Side Tools, Coexisting Local + Hosted Tools & Rich Grounding
- **Concurrent Local + Hosted Tools:** Removed the local/server tool mutex so models can invoke local Java tools and Gemini server-side tools (`GoogleSearch` Web + Image, `UrlContext`, `GoogleMaps`, `CodeExecution`) on the same turn (automatically omitting `imageSearch` and `includeServerSideToolInvocations` on Vertex/GCE Express).
- **Hosted Tool Parts & `O(1)` `RawApiJson`:** Added `AbstractHostedToolPart` / `HostedToolCallPart` / `HostedToolResultPart` and themed `UITheme` cards (capturing `MEDIA_PROCESSING`, `URL_CONTEXT`, `GOOGLE_MAPS` calls and multi-megabyte `thoughtSignature` pills without log spam), and switched `RawApiJson` streaming storage to `O(1)` chunk lists with `Integer.MAX_VALUE` Jackson max read length.
- **Selectable, Deduplicated `GroundingMetadataPanel`:** Replaced non-selectable `JLabel`s with copyable `WrappingEditorPane` HTML sections, merged/deduplicated streaming chunks cleanly, and added full rendering for **Image Search**, **Google Maps Places** (with reviews & routes), and **URL Context** entries.
- **Embedded HTML & Google Maps Widget Viewer:** Added `JavaFxWebViewerImpl` (NetBeans/Desktop via `JavaFxBridgeClassLoader`) and HTML routing in `JcefMediaViewerImpl` (IntelliJ) with a 1-click **Preview** popup for Google Maps widget tokens.
- **Configurable `GeminiAiProvider.apiVersion`:** Added a compact `API Version` selector (`Default (auto)`, `v1`, `v1beta`, `v1beta1`, `v1alpha`, or custom) directly in `GeminiAiProviderPanel`.

### OpenRouter Benchmarks & Multi-Provider Polish
- **OpenRouter Model Benchmarks:** Captures raw `/api/v1/models` `benchmarks` JSON cleanly onto `AbstractModel.benchmarks`, surfaced in `AiModelsPanel` tooltips (pretty-printed via `JacksonUtils`) and model tables.

### Session Persistence, Performance & Platform Fixes
- **Per-Session Directories & Parallel Plain-Text Backups:** Sessions now persist under `sessions/active/<uuid>/` with parallel Kryo binary + `AgiPlainTextSerializer` `-just-in-case.txt` saves, automatic flat-file migration, and in-place same-UUID crash recovery.
- **ACID-Transactional `IdeHandle` Annex Cache (NetBeans & IntelliJ):** Caches per-resource Git diff and recent VCS/Local History markdown across unchanged turns using a point-in-time `GitRepoFingerprint` (`HEAD`, resolved ref SHA, `packed-refs`, `index`, merge/rebase heads) + file/IDE document modification stamps—slashing `AWAKENING_KUNDALINI` latency on unchanged files from seconds to milliseconds with zero staleness while keeping static inspection hints strictly live.
- **Instant Desktop Startup Splash Screen:** Added pure-Swing `AsiDesktopSplashWindow` displayed immediately at launch while `AsiDesktopAsiContainer`, JavaFX, icons, and saved Kryo sessions load off the EDT.
- **Zero-Flicker Settings & CRC-32 Icon Cache:** Replaced async `GrayFilter` disabled icons with a synchronous CRC-32 pixel-hashed cache in `IconUtils` and eliminated multi-pass relayouts in `AsiContainerSettingsFrame` / `AiModelsPanel`, removing 14 obsolete/corrupted PNG icons.
- **Context Harness & Privacy Polish:**
  - Fixed **Retry Volatility Poisoning** (retries always re-run fresh `AWAKENING_KUNDALINI` while freezing `turnsUnchanged` promotion counters).
  - Removed duplicate `SYSTEM_INSTRUCTION` header blocks in `ResourceManager` / `ContextManager` in favor of the single `Managed Resources Catalog`.
  - Added a rolling CwGC log window (default `25`, tunable via `History.setGarbageCollectorLogSize`) and stopped recording empty `0`-part `InputUserMessage` rows.
  - Replaced OS username/hostname in `UserMessagePanel` headers with privacy-safe **`User`** plus pruned count and per-modality token breakdown (`TEXT`, `IMAGE`, `AUDIO`, `VIDEO`, `PDF`).
- **Critical Platform & Web Fixes:**
  - Fixed Windows `InvalidPathException` on file attach / drag-and-drop (`AgiConfig.createResourceHandle` using `Paths.get(uri)`).
  - Fixed `Resources.loadResources` crashing on unencoded spaces in `file://` URIs and raw filesystem paths.
  - Upgraded `SwingTask` error handling to catch `Throwable` so `Error`s surface cleanly in `ExceptionDialog`.
  - Bumped OpenJFX to **`27.0.1.1`** for full JDK 27 parity.
  - Fixed `desktop.html` / `nav.js` direct 1-click download links for Windows, Linux, and macOS binaries.
