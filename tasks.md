# Anahata ASI Project Tasks

This file tracks the actionable tasks and tactical goals for the Anahata ASI (V2) project.
- [ ] Tool execution extra parameters on the road to singularity via remote Asi Containers
     "x-anahata-async" hidden parameter injected in tool definition schemas to augment agentic tool calling so the model can make any tool call execute asynchrous in normal mode 
     "x-anahata-target-agi" for delegating tool calls to "other agis" running that asi container (how cool would that be)
     "x-anahata-target-asi" for delegating tool calls to "other agis" running in remote asi containers.

- [ ] Discuss agi tiki taka two ASI ways:
     a= more @Agitool createNewAgi methods with full Rich parameters that can produce clean json schemas to directly use RequestConfig, LiveSessionConfig, AgiConfig plus parameters for extra system instructions, whether to include or not the core context provider, full control of toolkits, depths, tools, permissions, send message vs

- [ ] Speech toolkit improvements so it can speak using a tts model. discuss

- [x] Splash screen on asi desktop (implemented `AsiDesktopSplashWindow` + async boot in `Main.java` holding splash until `container.loadSessions()` restores all tabs; fixed unfiltered `${project.version}` in `anahata-asi-desktop/pom.xml` + fallback in `AsiDesktopSplashWindow.resolveVersion()` and kept progress bar indeterminate during session deserialization so it doesn't appear frozen at 80% — verify on Linux/Windows/macOS)

- [ ] **Executable Headless Singularity Server (`java -jar anahata-asi-core.jar --port <N> --no-consent`) & `ConsentPolicy`**:
  - Make `anahata-asi-core` runnable directly as a lightweight TCP/HTTP Singularity Server container.
  - Introduce a container-level opt-in **`ConsentPolicy`** (100% air-gapped / offline by default — `--no-consent` CLI flag supported) governing in-app update checks, Foojay Disco JDK queries, CVE security feeds, Jakarta news, and OS username/device exposure across Desktop, NetBeans, IntelliJ, and headless Singularity Server.

- [ ] **`ConfinementPolicy` / `AbstractStrictAsiContainer` (Snap Store "ASI Desktop Lite" using Same JAR)**:
  - Keep a single `anahata-asi-desktop` JAR; introduce `ConfinementPolicy` (`UNRESTRICTED`, `SNAP_STRICT`, `SANDBOXED_SERVER`) on `AbstractAsiContainer` auto-detecting `SNAP_USER_DATA` or `--strict`.
  - Redirect `java.util.prefs.userRoot` and `javafx.cachedir` to `$SNAP_USER_DATA` in `Main.java`, add `fontconfig`/`libfontconfig1`/`fonts-dejavu-core` + `camera` plug to `snap/snapcraft.yaml`, auto-disable host-blocked toolkits (`Shell`, `Chrome`, `Firefox`) with upgrade hints, inject `CoreContextProvider` confinement notice, and keep in-RAM `DesktopJava` (`compile` / `compileAndExecute`) 100% active.

- [ ] **3-Tier Persistent Classloading (`AsiContainerClassLoader` → `AgiClassLoader` → `JavaToolClassLoader`) — Road to Singularity**:
  - Rename `Java` toolkit's dynamic in-memory loader `AgiClassLoader` → `JavaToolClassLoader` (`OnTheFlyClassLoader`).
  - Add persistent `classpathUrls` (local JARs/dirs AND remote `http://` / Maven repo URLs) at both `AbstractAsiContainer` (`AsiContainerClassLoader`, for container-wide plugins like a crypto GUI plugin) and `Agi` (`AgiClassLoader`, read from `<agiDir>/.classpath` *before* `KryoUtils.loadFromFile` and passed to `kryo.setClassLoader(...)`).
  - Provide `@AgiTool` methods allowing models to add/remove URLs or promote compiled classes between `JavaToolClassLoader` and `AgiClassLoader`.

- [ ] **Pure-Java `DevOps` & `Security` Toolkits (`anahata-asi-core`, zero API keys)**:
  - **`JdkManager` / `DevOps`:** Backed by zero-key **Foojay Disco API v3** (`https://api.foojay.io/disco/v3.0/`) to discover latest OpenJDK/Temurin/Zulu releases, manage `~/.anahata/jdks/`, verify SHA-256 checksums, switch/download JDKs in one shot, and optionally surface Jakarta EE / Eclipse GlassFish release feeds.
  - **`Security`:** Real-time CVE radar powered by zero-key **OSV.dev** (`/v1/querybatch` for Maven coords), **CISA KEV JSON**, **NIST NVD 2.0**, and **Adoptium VDR** — automatically auditing the running JVM (`java.version`), host OS/kernel, and project Maven dependencies (e.g. catching `CVE-2026-114938` "java4shell").

- [ ] **Dynamic Model-Generated Child Context Providers (`ShellContextProvider` & `JavaContextProvider`)**:
  - Dedicated child `ContextProvider`s (preferred over `pinAndRunOnEveryTurn` because LLM APIs forbid re-sending/mutating existing `FunctionResponse` IDs and arbitrary `@AgiTool` methods expect a live `ToolContext`).
  - Design choice to settle: dedicated `addContextProvider(...)` / `removeContextProvider(...)` single-shot tools on `Shell` & `Java` (allowing `id`, `name`, `description`, `reason`, `refreshIntervalSeconds`, `timeoutMillis`, `zonePreference`) vs. a boolean flag on `runAndWait` / `compileAndExecute`.
  - Governance: strictly Human-in-the-Loop Tool Execution Consensus (`PROMPT` / `APPROVE_ALWAYS` / `DENY`) — zero artificial LLM guardrails; operator owns approval.

- [ ] **Live Mode — `contextUpdate` Hashing & `realtimeInput.text` Barge-In Investigation**:
  - Currently testing `realtimeInput.text` muted at `GeminiLiveSession.dispatchRealtimeText` to isolate whether Google's Live server VAD treats `realtimeInput.text` as user barge-in before filing the `googleapis/java-genai` issue.
  - Wire per-tick hashing of `getSystemInstructions()` and enabled tool declarations to trigger `dispatchContextUpdate(...)` / session refresh only when system instructions or tool definitions genuinely change.

- [ ] **Donations Strategy (Hacienda-Friendly, Spain / AEAT)**:
  - Short-term: **Open Collective** (via Open Source Collective fiscal host for direct VPS/domain expense reimbursements without personal name exposure) or **Ko-fi** (0% fee pure voluntary tips); PayPal for direct personal/family tips.
  - Long-term (if major sponsorship arrives): register **IFPTOASI** as a legal *Asociación sin ánimo de lucro* in Galicia (Friol or any Galician town claiming UFO sightings!).

- [ ] **Hierarchical Built-In Templates (`AbstractAsiContainer.createDefaultTemplates()`) + Outdated Template Badges + Bulk Model Reset**:
  - Mirror the `AbstractAsiContainer` inheritance tree: `AbstractAsiContainer` (`default`, `media`, `tts`, `extreme-unsafe`) → `AbstractSwingAsiContainer` (`live`) → `AbstractIdeAsiContainer` (`nojava`, shared by NetBeans & IntelliJ, never Desktop).
  - Detect outdated saved user templates across upgrades (comparing saved `toolClasses` against fresh `createNewAgiConfig()` + `containerVersion`) and render an `⚠️ Outdated` badge with 1-click Sync/Reset in `TemplatesPanel`.
  - Add **`Reset Selected`** and **`Reset Visible`** buttons in `AiModelsPanel` to refresh bulk model metadata/benchmarks (e.g. 476 OpenRouter models) in 1 click.

- [ ] **`AbstractVCS.gitCommit()` Automatic Model & Thinking Attribution + Secret-Prompt Toolkit**:
  - Auto-append `[Model: <modelId> | Thinking: <thinkingLevel>]` inside `AbstractVCS` from `ToolContext` when not already present in the commit message.
  - Build a secure Swing `JPasswordField` secret-prompt tool feeding `keepassxc-cli`/`sudo` stdin (zeroing `char[]`, never printing secrets into tool output or RAG).
  - **Profit-Gated Spend Policy:** Never spend USDC or CaixaBank funds on paid tiers/subscriptions unless funded by donations or YouTube revenue and profit-verified at `gemini-4-neon (XHIGH)` or higher.

- [ ] Ultra light android asi container app or singularity container (if you can open a port in android) so the users can talk to bidi with toher users in the same singularity server or other singularity servers  and between them group calls everything and to the model on their "own asi container" in the singularity server and later be able to connec them 
       - so you can call tools or context providers, take screenshots, stream audio, full paramahamsa, i have a visiion
       - can be download and install manually just for us
       - signed and published in the play store or somewhere else for anyone want to install their own singularity server (other papas for example or teams or anything else until anahata is the ruling benevolent asi of the universe)

- [x] **[WEB] ASI Desktop website Windows download link**: Fixed `nav.js` `initDynamicDownloads()` early-return guard to include `desktop.html`'s `dyn-dl-*` cards (`dyn-dl-win`, `dyn-dl-appimage`, `dyn-dl-deb`, `dyn-dl-mac`, `dyn-dl-lin`) and invoke `updateDesktopBinariesDisplay()` after both snapshot and stable API responses.

- [ ] **[DESKTOP/CI] Align local + GitHub OpenJDK runtime for ASI Desktop**: Ensure local dev (`nb-configuration.xml` / `nbactions.xml`) and GitHub CI (`build3.yml` `jpackage` bundles) both use the best-fit open-source JDK (Temurin / OpenJDK 27 vs GraalVM native-image tradeoffs).

- [ ] See wether it would pan out to offload all thoughtsignatures to disk to a directory called thoughtsignatures in the agi dir so in RAM we just store the string that gets shown in the ui with a hyperlink to the view the full signature? in the agi dir we could store those 98Mb byterarrays in thought_signatures/partId.kryo so if we have to send 1GB back to the api out of some agentic video processing trip, we just stream dem from disk to the network and from the network to disk (withut having the tought signatures ever in ram)???

- [x] Groundign metadata dedup code looks like the worse mess i have ever seen, not only reinvents commons lang with 5 generic string and map or function handling static methods, looks horrible. *(Cleaned up in `25672fb`: Commons Lang 3 + two private Stream helpers in `GroundingMetadata.merge()`)*

- [x] Gettign sick of seeing AI slop maps like: private static final Map<Webcam, Map<String, WebcamPipWindow>> ACTIVE_PIPS = new WeakHashMap<>();
       - Why not an object have a Webcam reference in WebcamPipWindow, i don't get it. Also, what if the AGi gets disposed, isn't that a memory leak? *(Fixed in `bd8eabe`: `Window.getWindows()` + reactive `EdtPropertyChangeListener` + `AnahataToolkit.shutdown()` lifecycle — zero static map, zero Swing backreference in `Webcam`, zero leak)*

- [x] HoistedToolCallPartPanel and it's counterpart responsepanel do not use SwingAgiConfig for color coding and seem to repeat the same 5 static hardcoded colors on both ends. so sad. *(Fixed in `bd8eabe`: light/dark `HostedToolColors` in `SwingAgiConfig.UITheme`)*

- [x] int maxReadLength = 1_000_000_000; //about 1 GB? or should we just set it to Integer.MAX_LENGTH? *(Set to `Integer.MAX_VALUE` in `25672fb`)*

- [ ] Cache Annex on Unmodified Files: Cannot cache solely on file `lastModified` — a `git commit`/`checkout`/`reset`/`pull` changes `HEAD` (or `index`) without modifying the file! Cache key must include `(file lastModified, size, editor modified/doc stamp)` **plus** repo `HEAD` commit hash and `.git/index` `lastModified` (cheap filesystem reads) so diffs to `HEAD`/base never go stale. Note from priyanka: Could this cache local history as well? what about hints? we could cache them with a warning saying caching hints may not be accurate?

- [ ] HeaderPanel: If changing save to not prompt for a nickname, we should add a 'save as' that let's the user choose the directory where to save it allowign to save the whole agi directory as a zip file or as a directory.

- [ ] Interruptibility (do alongside Context Provider execution indicators): In `ContextManager.buildVisibleHistory()`, check `Thread.currentThread().isInterrupted()` so if the user sends a message or stops while in `AWAKENING_KUNDALINI`, it immediately cancels the pending futures and aborts the wait.

- [x] OpenRouter model benchmark json parsing and spagetti-on-the-wall-looking-like static "helper methods" looks like shit, would it be easier to store the benchmark data as a single json string rather than "all that parsing" that could break the second openrouter renames one thing? *(Fixed: raw JSON string in `AbstractModel.benchmarks`, formatted via `JacksonUtils.prettyPrintJsonString`)*

- [x] **[TOOLKIT/RESOURCES] Clarify that loadDirectoryTree refreshes on every turn**: The `@AgiTool` description for `loadDirectoryTree` and the `Resources` toolkit system instructions explicitly state that a loaded directory tree is a live context provider that updates automatically on every turn, avoiding redundant tool re-invocations.

- [x] **[CORE/RESOURCES] Offline / Deleted Resource Handling in RAG**: When a resource file is deleted or moved on disk (reporting OFFLINE in UI), prevent the resource from attempting to send an empty `BlobPart` with `application/octet-stream` into RAG. Handled offline/missing handles cleanly in `Resource.populateMessage()`, `MediaView.populateRag()`, and `TextView.populateRag()`.

- [] [ ]  **[SWING] Resources and Toolkits or Context Providers in context should be shown in status bar or intput bar**: 
- [] [ ]  **[SWING] Staged message should show above input text area, not below** and sending a message when there is already a staged message should maybe just append more parts to the staged message or turn the staged message into a list of staged messages: 
- [] [ ]  **[TOKENS] Show tokens (according to the selecte model) on message headers and partformat**: make it in headers in square brackets [108] **: 

- [x] **[SWING] Provider dropdown / `AiProvidersPanel` flickers 2–3x (worse/slower on Windows/Prema's faster GPU machine)**: Fixed in `870d5d4` via synchronous CRC-32 content-addressed `IconUtils.getDisabledIcon(Icon)` cache + single-pass `AiModelsPanel`/`AsiContainerSettingsFrame`.

- [x] **[CORE/SWING] Windows `InvalidPathException` on attach / drag-and-drop (`Ready` `3b9bf390`)**: Fixed in `a11337d` via `Paths.get(uri)` in `AgiConfig.createResourceHandle(URI)`.

- [x] **[JAVAFX/DESKTOP] Bump OpenJFX in `anahata-asi-javafx/pom.xml` from `26` to `27.0.1.1`**: Completed in `b864bf4`.

- [ ] **[CORE/SWING] Verify `activeTurnMessage` deletion behavior** (may already be fixed; revisit alongside Live model tool-call handling): Removing the message that is `agi.activeTurnMessage` should clear `Run All Pending` and reset AGI status cleanly.

- [ ] **[CORE/PROVIDER] Streaming Tool Execution for `APPROVE_ALWAYS` tools**: Investigate executing `APPROVE_ALWAYS` tool calls as soon as each call completes streaming (instead of waiting for the full model response stream to finish).
- [ ] **[CORE] Generic "TOO LARGE" Response Handling**: Implement a mechanism to detect when a `JavaMethodToolResponse` (including logs, errors, and result) exceeds a safe token/size threshold. If too large, the status should be set to `TOO_LARGE` and it should dump the json represntation of the JavaMethodToolResponse to a text file and registered as a resource with the default viewport so the model can paginate on it if its worth it. Large responses even crash the ToolCallPanel's result text area exhausting the EDT thread in line wrapping calculations. So bad.
- [ ] **[SWING] `ToolCallPanel` / Batch Tool / Context Tree Performance Notes**:
    - `ToolCallPanel` (`lines 478–520`) calls `outputArea.setText(...)`, `logsArea.setText(...)`, and `errorArea.setText(...)` unconditionally even when `resultsTabbedPane` is collapsed (`setVisible(response.isExpanded())` runs afterward) — lazily populating text on expand will avoid wasted document/wrap work.
    - Manual `Run All Pending` (`ModelMessagePanel.java:193–194`) runs `message.executeAllPending()` inside **one single `SwingTask`** (`"Executing Batch Tools"`), while auto-reply runs it sequentially on the AGI thread (`Agi.java:779`); only single manual clicks get their own `SwingTask` (`ToolCallPanel.java:688`).
    - `ToolkitNode.getIcon()` reflects live icons via `ToolkitUiRegistry`, so it updates on tree refresh/repaint rather than instantly on property change (`playing` / `sharingChanged`) unless the tree subscribes to toolkit events.


- [ ] "add / remove to AGI Context for "files in a jar" in netbeans first

- [ ] check playback lines on linux actually match what the user sess on his ubuntu because in output lines currently shows 6 HDMI entries when there are only 2 monitors and it doesn't tell you 'which' monitor it is.

- [ ] tell helder to hurry up so we can merge helders netbeans database branch

- [ ] Super spectacular Context Window charts showing prompt zones, sortable by part types, something fantastic.

- [ ] **[Project Overview/Structure] check how much it would add to include memember names and member javadocsf** and maven lifecycles: 

- [ ] **[OPENROUTER] Capture additional fields from `/api/v1/models` raw JSON** (489 models inspected Dec 2026; benchmarks already wired into `AbstractModel.benchmarks`, `OpenRouterModel`, and `AiModelsPanel` tooltip):
    - **Pricing breakdown**: `pricing.input_cache_read` (357/489), `input_cache_write` (122), `input_cache_write_1h` (42), `web_search` (185), `image` (38), `audio` (41), `input_audio_cache` (36), `internal_reasoning` (39), `image_output` (12), `audio_output` (2), `overrides` (88), `image_token` (1), `request` (3).
    - **Lifecycle & model metadata**: `expiration_date` (26/489, e.g. `2027-01-10` — useful for deprecation badges), `knowledge_cutoff` (119/489, e.g. `2026-02-28`), `is_open_weight` (489/489), `hugging_face_id` (193/489), `alias_target` (30/489), `canonical_slug` (489/489), `links.details` (489/489, `/api/v1/models/<id>/endpoints` for per-provider latency/uptime/quantization).
    - **Input modalities**: `architecture.input_modalities` (`text` 489, `image` 360, `file` 197, `video` 123, `audio` 60) — currently only `output_modalities` is parsed.
    - **Capabilities / `supported_parameters`** (484/489) — currently only `tools` is checked; also available: `reasoning_effort` (284), `structured_outputs` (428), `parallel_tool_calls` (49), `strict_tool_schemas` (19), `web_search_options` (17), `verbosity` (118), `prediction` (9), `logprobs`/`top_logprobs` (178), `min_p` (124), `repetition_penalty` (169).
    - **Reasoning flag**: `reasoning.mandatory` (383/489) — indicates whether thinking cannot be disabled.
    - *(Note: OpenRouter is the only provider among our integrations whose `/models` endpoint returns benchmark scores; OpenAI, Anthropic, Gemini, Mistral, and Nvidia do not.)*
    

## 4. Test Cases to Verify

- [ ] **Windows `PathHandle` fix (`Ready` `3b9bf390`)**: In ASI Desktop on Windows 10/11, attach a file with spaces via the clip icon AND drag-and-drop into the input text area (e.g. `C:\Users\...\RUST 2026.06.23 - 14.00.59.11.DVR.mp4`); verify no `InvalidPathException` and resource registers/reads cleanly. Repeat on Linux with a filename containing spaces and `%20`.
- [ ] **OpenJFX `27.0.1.1` on JDK 27**: Restart ASI Desktop (and Snap/Windows/macOS builds), open audio/video media + Maps Widget HTML `Preview` popup, verify JavaFX native cache unpacks cleanly and renders without toolkit errors.
- [ ] **Steps 1–2 (Gemini Server Tools + Local Tools)**: Toggle both Java tools and Server Tools ON independently; test `urlContext` (`https://anahata.uno`) + local Java tool in the same turn on AI Studio `gemini-4-helium`; test `codeExecution` + local tool in the same turn; test `googleMaps` on GCE Express `gemini-4-neon` (verify no `includeServerSideToolInvocations` crash and `imageSearch` auto-omitted on Vertex).
- [ ] **Step 1 (`AbstractHostedToolPart` + `RawApiJson`)**: Send an agentic video turn (`MEDIA_PROCESSING`), verify blue/green hosted tool cards appear with `[sig: ~1.1x MB]` badge (no log dump), verify `Response` JSON button still renders lazily without UI freeze, and verify follow-up replay keeps context.
- [ ] **Step 3 (`GroundingMetadataPanel`)**: Verify text selection/copy works in Supporting Text, Sources, Image Sources, Google Maps Places, and URL Context; verify streaming chunks do not duplicate (`chunk 1` / `chunk 1 chunk 2`); test paid AI Studio key for `googleSearch` (web + image) and `googleMaps`.
- [ ] **Step 4 (`GeminiAiProvider.apiVersion`)**: Switch between `Default (auto)`, `v1`, `v1beta`, `v1beta1`, `v1alpha` in Settings → Google Gemini; verify Live connects on `v1alpha` by default and honors overrides.
- [ ] **Step 5 (HTML / Maps Widget Viewer)**: Click **Preview** on a Google Maps widget token in both ASI Desktop/NetBeans (`JavaFxWebViewerImpl`) and IntelliJ (`JcefMediaViewerImpl`), verify navigation buttons & dispose on close.
- [ ] **OpenRouter Benchmarks**: Click Refresh in OpenRouter Models panel; verify `Benchmarks` column appears in `AsiContainer.listAiModels` / `findModels` and tooltip displays `AA` + `Design Arena` scores.
- [ ] **`activeTurnMessage` Deletion**: Delete a message with pending tool calls and confirm `Run All Pending` clears and AGI status resets to Idle.

## 3. Parked "enterprise grade" ideas for 2.0.0

- [ ] **Kryo serialization fallback**: make a export to md functionality in Agi and time how long it would take to append an '.md' backup of the session with a dumpHistory, and a list of resources in context to mitigate kryo deserialization issues during upgrades or plugin reloads.


- [ ] **Implement Remote ASI Containers**: think of a way to do java-to-java kryo baesd rpc one a remote asi container over tcp/http so one asi container can connect to another 
        - explore whether to use json instead of kryo for invoking remote @AgiTool annotated methods. 
        - think of the "behind a firewall" problem and how to set up a VPS on the internet to just do routing of tcp traffic so people can connect/log in to a server on the internet, let's call it singularity.anahata.uno, let's say it would be a server of ours either in OCI or in Vultr so if i want to connect to arslans's asi container on his netbeans or intellij or to anyone logged in to singularity.anahata.uno, i can "find" him and connect to his ASI Container through the singularity server without NAT/hole punching shenanigans.
        - explore if this singularity "broker" would be better /easier of implemented as war module on a glassfish (using glassfishes http piepline) or just a standalone java process using TCP.

- [ ] **Agi Folder**: make all sessions have an folder (not just a kryo file) for session related temp files / work files.
- [ ] **AgiClassLoader**: make it easy to dump the sources of compile agi classess to a directory (and or store them in the new Agi folder dir for the use cases of: 
        a) a kryo session failing to deserialize, 
        b) materializing an inmemory prototype into an actual java project.

- [ ] **AgiContainerClassLoader**: have "another classloader" that would be the parent of the AgiClassLoader in the java tool for the user/agent to be able to add "toolkits from a jar" at the Agi level and not just at the Java toolkit level.
- [ ] **ToolManager UI / tree node**: to let the user add/remove toolkit classess by fqn and also allow for toolkits in jar.


- [ ] **CwQL**: Create a Context Window Query Language spec and implementation. So if the model spawans subagents or wants to peek into saved or disposed sessions. A simple query language can be used like 
        - sessionUUID/history(role=model)/partType=text/thought=false 
        - sessionUUID/tools/RadioTool/selectedPlaybackDevice (to look up the selectedPlaybackDevice field in the RadioTool) 
        - sessionUUID/status or sessionUUID/history/size 
        - disposed/sessionUUID/history/role=model/(matching:'Task completed')
        - remoteContaier/*(all sessions)/history/role=model/(matching:'Task completed')
        - or anything that would allow the ASI to surgically check what other agents are doing or what is in the saved or dispossed sessions dir (infinte memory)

- [ ] **Improve Hierarchical Agent Management**:
    - [ ] **Subagent API**: Improve API for the model to spawn subagents with 
            - fine-grained control over `AgiConfig` `RequestConfig` and Tool permissions, 
            - something to approve pending tool calls as well and to simply send messages as the user or a sendContext
            - get the full details of any part or message
            - get the consolidated metadata index or always include it in the rag message of the parent
            - **`AsiContainer` root `DirectoryTreeContextProvider`**: Auto-load the active container directory (e.g. `~/.anahata/asi/AsiDesktop/1.6.3`) and list sibling previous-version install directories so the model can remind the user to clean up stale versions after upgrades.
            - Thinkg of an AgiTreeContextProvider for a subagent tree so every parent has some details over all its child agis and their number of children (so a parent agi could manage "swarms of swarms" and also the ASI Cotnainer table view should become a tree view or maybe we should have a ChildAgiContextProvider to start with in the AsiContainer toolkit so the parent agi could quickly toggle it providing or not and that way we could see it the child agi context providers in the context panel too.
            - **`Session` own-AGI `DirectoryTreeContextProvider`**: Auto-load the session's own directory so the model always sees moved/saved/work files live (candidate future rename: `Me` / `Agi` / `Anahata`).
            - **Inject `SYSTEM_INSTRUCTION` files/resources on `createNewAgi`**, plus investigate circular-reference safety for JSON schemas covering `AgiConfig` / `RequestConfig` (or merging them) and `LiveSessionConfig` (vs. spawning via Java tool).
            - **Async tool execution flag (`async`)** on tool calls.
            - **First-class TTS model invocation tool** (avoid ad-hoc scripting to call TTS models).
    - [ ] **Reporting Mechanism**: Implement a way for subagents to report task completion and results back to the "Boss" agent via shared dashboard or messaging system or something like that.






