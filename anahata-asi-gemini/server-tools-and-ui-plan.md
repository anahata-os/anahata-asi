/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
# Gemini Server-Side Tools & UI Roadmap (One Step at a Time)

Companion to `known-endpoints.md` (verified SDK defaults & live HTTP probes) and `gemini-live-plan.md`.

---

## Step 1 — `AbstractHostedToolPart` / `HostedToolCallPart` / `HostedToolResultPart` + `RawApiJson` (`O(1)` chunks)
- **Core (`anahata-asi-core`)**:
  - Add `AbstractHostedToolPart` base class holding shared `toolType`, `thoughtSignature`, `asText()`, `calculateTokenCount()`, `getDefaultMaxDepth()`, `appendMetadata()`, and `formatByteSize()`.
  - Add thin `HostedToolCallPart` (`args`) and `HostedToolResultPart` (`response`, `parentCall`) subclasses (sibling to `HostedCodeExecution*` parts). Concise `asText()` — never dump raw base64 signatures.
  - Switch `RawApiJson` internal storage from rebuilt `String responseJson` to `List<String> responseChunks` (`O(1)` append during streaming; lazy `"[\n" + String.join(",\n", ...) + "\n]"` assembly on read) + `O(1)` `hasResponse()` used by `StatusPanel`.
- **Gemini (`anahata-asi-gemini`)**:
  - `GeminiModelMessage.toAnahataPart(Part)`: convert `googlePart.toolCall()` / `googlePart.toolResponse()` instead of hitting `log.warn("Unsupported Gemini Part type...")` and dumping 1.5 MB base64 `thoughtSignature` strings into logs.
  - `GeminiPartAdapter.toGoogle()`: replay `HostedToolCallPart` / `HostedToolResultPart` with `id`, `toolType`, `args`/`response`, and `thoughtSignature` (honoring `includeThoughtSignature`).
- **Swing (`anahata-asi-swing`)**:
  - Add `AbstractHostedToolPartPanel` base class (header, badges, default pretty-printed JSON payload via `JacksonUtils.prettyPrint(...)`, overridable `renderPayload(Map)` hook) with thin `HostedToolCallPartPanel` and `HostedToolResultPartPanel` subclasses registered in `PartPanelFactory`.
- **Follow-up to review later (`maxDepth`)**:
  - Currently `AbstractHostedToolPart.getDefaultMaxDepth()` delegates to `getAgiConfig().getDefaultToolMaxDepth()` (the local tool default, currently `12`).
  - Revisit whether hosted tools need a dedicated `defaultHostedToolMaxDepth` on `AgiConfig` **and/or per-`toolType` overrides** (e.g., `MEDIA_PROCESSING` carries ~1.17 MB opaque signatures per part and may deserve a tighter or video-aligned retention window, whereas `URL_CONTEXT` is tiny ~5 KB).
  - Also revisit `HostedToolResultPartPanel` specialization (via `renderPayload(...)` or a tool-type renderer registry) once `GOOGLE_MAPS`, `URL_CONTEXT`, and `GOOGLE_SEARCH_IMAGE` payloads are wired.

## Step 2 — Remove Local / Server Tool Mutex & Wire All Gemini Server Tools
- **Core (`anahata-asi-core`)**:
  - Remove the mutual exclusion in `AgiConfig` (`setServerToolsEnabled` forcing `localToolsEnabled = false`).
  - Update/retire `Session.enableHostedTools()` guidance once both can coexist.
- **Gemini (`anahata-asi-gemini`)**:
  - `RequestConfigAdapter`: send local `functionDeclarations` and enabled `ServerTool`s together with `ToolConfig.includeServerSideToolInvocations(true)`.
  - `GeminiModel.getAvailableServerTools()`: expose `GoogleSearch` (web + image; automatically omit `imageSearch` when `vertex == true` to avoid `HTTP 400`), `UrlContext`, `GoogleMaps`, and `ToolCodeExecution`. (Skip `FileSearch` for now — proprietary managed RAG, poor cross-provider fit vs local `ResourceManager` + BM25.)
- **Swing (`anahata-asi-swing`)**:
  - Make local and server tool toggles independent in `ToolbarPanel`.

## Step 3 — `GroundingMetadataPanel` Fixes & Rich Sources
- **Fix copy/select**: Replace non-selectable `JLabel("<html>...")` in `renderSupportingTexts`, `renderSources`, and `renderSearchSuggestions` with read-only selectable HTML/text components (`WrappingEditorPane` / `JTextArea`).
- **Deduplicate**: Deduplicate `webSearchQueries`, `supportingTexts`, and `sources` (preserving order via `LinkedHashSet` / URI key) to prevent repeated cumulative chunks (`chunk 1` / `chunk 1 chunk 2`).
- **Extend domain + UI**:
  - `GroundingChunkImage` (`sourceUri`, `imageUri`, `title`, `domain`).
  - `GroundingChunkMaps` (`placeId`, `title`, `uri`, `text`, `placeAnswerSources` with `flagContentUri`/`reviewSnippets`, `route` with `distanceMeters`/`duration`/`encodedPolyline`).
  - `UrlContextMetadata` (`retrievedUrl`, `urlRetrievalStatus`).

## Step 4 — `GeminiAiProvider.apiVersion` Knob
- Expose an optional `apiVersion` property on `GeminiAiProvider` (`""` = SDK default, `"v1"`, `"v1beta"`, `"v1beta1"`, `"v1alpha"`), wired straight into `HttpOptions.Builder.apiVersion(...)` (no custom HTTP headers).
- Add a dropdown/combo box in `GeminiAiProviderPanel` so AI Studio / GCE Express / Full Vertex Enterprise users can target any API version cleanly.
- Note: Full Vertex AI (OAuth2 + `project` + `location`) DOES have a `/models` endpoint (`projects/{project}/locations/{location}/publishers/google/models`).

## Step 5 — Embedded HTML / Google Maps Widget Viewer (`MediaViewer` vs `WebViewer`)
- Current `MediaRenderer.createViewer(...)` order (verified):
  1. `image/*` -> `SwingImageViewer` (pure Swing)
  2. `application/pdf` -> `SwingPdfViewer` (pure Java Apache PDFBox — **PDFs never touch JavaFX!**)
  3. Host viewer (`container.createHostMediaViewer(...)`) -> e.g. `JcefMediaViewerImpl` (`JBCefBrowser` / Chromium) in IntelliJ
  4. `video/*`, `audio/*` -> `JavaFxMediaViewerImpl` via `JavaFxBridgeClassLoader`
  5. `audio/*` fallback -> `SwingAudioViewer` (JavaSound)
  6. Fallback -> `GenericMediaCard`
- Note: `anahata-asi-swing/pom.xml` only depends on `javafx-{graphics,controls,media,swing}` (`21.0.6`, provided) — `javafx-web` lives in `anahata-asi-javafx` (`26`).
- **Design direction**: Either extend `MediaViewerComponent` / `MediaRenderer` for `text/html` OR add a thin `WebViewerComponent` / `createHostWebViewer(...)` hook:
  - **IntelliJ**: reuse `JBCefBrowser` (Chromium).
  - **NetBeans / Desktop**: load JavaFX `WebView` (`javafx-web`) dynamically via `JavaFxBridgeClassLoader` (same pattern as `JavaFxMediaViewerImpl`).
  - **Fallback**: `GenericMediaCard` with "Open in Browser".
- Primary use case: render `GroundingMetadata.googleMapsWidgetContextToken()` (Google Maps Platform Web Component HTML/JS token) and interactive HTML previews.

## Parked / Open Checks
- Re-test `models/gemini-4.1-live` / `gemini-4-1-live` later (both `HTTP 404` on AI Studio `v1beta` & `v1alpha` as of Dec 24, 2026; only `gemini-4-live` and `gemini-3.8-live` exist).
- Test `googleSearch` (plain + image) and `googleMaps` on a paid AI Studio key (free-tier keys hit `HTTP 429`).
- Revisit `Live Refactor` (`8ee7bb5e`) and `agi-tiki-taka.md` once the above Gemini server-tools batch is complete.
- OpenRouter raw `/api/v1/models` extra fields tracked in root `tasks.md` (lines 31–37).
