/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
# Known Gemini API Endpoints & SDK Defaults (`google-genai:2.6.0`)

Verified directly from **`com.google.genai` `2.6.0` bytecode** (`ApiClient`, `Models`, `AsyncLive`, `Client`) and **live HTTP probes on Dec 24, 2026**.

---

## 1. The Three Distinct Gemini Backends

| Backend | Base URL | Auth | API Versions | `GET /models` | Notes |
| :--- | :--- | :--- | :--- | :--- | :--- |
| **Google AI Studio** (`vertexAI = false`) | `https://generativelanguage.googleapis.com` | API key (`?key=...`) | `v1`, **`v1beta`**, `v1alpha` | `v1`: 34 models (0 live)<br>`v1beta`: 75 models (12 live)<br>`v1alpha`: 75 models (12 live) | Supports `googleSearch` (web + **image**), `urlContext`, `codeExecution`, `googleMaps`, and `bidiGenerateContent` live models. |
| **Vertex AI Express Mode** (`vertexAI = true`, API key only) | `https://aiplatform.googleapis.com` | API key (`?key=...`, no project/location) | **`v1`** (works for `generateContent`)<br>`v1beta1` (`HTTP 401` — rejects API keys)<br>`v1alpha` (does not exist) | `v1/publishers/google/models` → `HTTP 404` HTML<br>`v1beta1/publishers/google/models` → `HTTP 401` | Individual `generateContent` works on `neon`, `carbon`, `hydrogen`, `argon` (all `1M` in; `64K` out on neon/hydrogen, `32K` out on argon/carbon). `image_search` grounding returns `HTTP 400`. `googleMaps` works (`HTTP 200`). No `gemini-4-live` / `3.8-live` (`404`). |
| **Vertex AI Full (Enterprise / GCP)** (`vertexAI = true`, OAuth2 + `project` + `location`) | Global: `https://aiplatform.googleapis.com`<br>Regional: `https://{location}-aiplatform.googleapis.com`<br>Rep: `https://aiplatform.{location}.rep.googleapis.com` | OAuth2 / ADC (`https://www.googleapis.com/auth/cloud-platform`) | `v1`, **`v1beta1`** (no `v1alpha`) | Uses `projects/{project}/locations/{location}/publishers/google/models` (or `publishers/google/models`) | Supports full Vertex AI model catalog, OAuth2-gated endpoints, and `v1beta1` live/preview features. |

---

## 2. What `google-genai-2.6.0.jar` Defaults To (Bytecode Verified)

| Component / Mode | Default Base URL | Default API Version | Source Class |
| :--- | :--- | :--- | :--- |
| Standard REST (`vertexAI = false`) | `https://generativelanguage.googleapis.com` | **`v1beta`** | `ApiClient` |
| Standard REST (`vertexAI = true`) | `https://aiplatform.googleapis.com` (or regional `%s-aiplatform.googleapis.com` / `aiplatform.%s.rep.googleapis.com`) | **`v1beta1`** | `ApiClient`, `Client` |
| **Live WebSocket** (`AsyncLive`, `BidiGenerateContent`, `vertexAI = false`) | `wss://generativelanguage.googleapis.com` | **`v1alpha`** | `AsyncLive` |
| **Live WebSocket** (`AsyncLive`, `BidiGenerateContent`, `vertexAI = true`) | `wss://{host}` | **`v1beta1`** | `AsyncLive` |

### Anahata Current Code (`GeminiAiProvider.java:104–106`)
- When `!vertex` (AI Studio): explicitly sets `httpOpts.apiVersion("v1beta")`.
- When `vertex` (Express / Full Vertex): omits `apiVersion` (falls back to SDK default `v1beta1`).
- **Recommended improvement:** Expose an editable `apiVersion` field/dropdown on `GeminiAiProvider` (`""` = SDK default, `"v1"`, `"v1beta"`, `"v1beta1"`, `"v1alpha"`) wired straight into `HttpOptions.Builder.apiVersion(...)` (the SDK's official API version knob — not custom HTTP headers).

---

## 3. Verified Server-Side Tool & Combo Matrix (Dec 24, 2026)

| Feature / Combo | AI Studio (`v1beta`) | GCE Express (`v1`) | Observed Wire Result |
| :--- | :--- | :--- | :--- |
| `urlContext` + local `functionDeclarations` + `includeServerSideToolInvocations: true` | ✅ **`HTTP 200`** (`gemini-4-helium`) | Not yet tested | Returned `toolCall(URL_CONTEXT)`, `functionCall(get_local_time)`, and `toolResponse(URL_CONTEXT)` in **the same turn**. `anahata.uno` billed `toolUsePromptTokenCount: 1,521` tokens. |
| `codeExecution` + local `functionDeclarations` + `includeServerSideToolInvocations: true` | ✅ **`HTTP 200`** (`gemini-4-helium`) | Not yet tested | Returned `executableCode(PYTHON)`, `functionCall(get_local_time)`, and `codeExecutionResult("391\n")` in **the same turn**. |
| `googleSearch(webSearch + imageSearch)` + local fn | ⚠️ `HTTP 429` (free-tier quota exhausted; not a schema error) | ❌ **`HTTP 400`** (`gemini-4-neon`) | Vertex/GCE Express explicitly returns: `"image_search grounding is not available."` — **omit `imageSearch` when `vertex == true`**. |
| `googleMaps(enableWidget: true)` + `retrievalConfig.latLng` | ⚠️ `HTTP 429` (free-tier quota exhausted) | ✅ **`HTTP 200`** (`gemini-4-neon`) | Returned `toolCall(GOOGLE_MAPS)`, `toolResponse(GOOGLE_MAPS)` (`48 KB` `thoughtSignature`), `groundingChunks[].maps` (`uri`, `title`, `placeId`), and `groundingSupports`. Note: no `googleMapsWidgetContextToken` emitted on GCE Express `v1`. |
| `MEDIA_PROCESSING` (agentic video) | ✅ Verified (`newjson.json`) | Not yet tested | Returned `toolCall(MEDIA_PROCESSING)` (`1.57 MB` `thoughtSignature`) + `toolResponse(MEDIA_PROCESSING)` (`1.55 MB` `thoughtSignature`). |

---

## 4. `Part.toolCall` / `Part.toolResponse` Tool Types (`google-genai:2.6.0`)

`com.google.genai.types.ToolType.Known`:
- `TOOL_TYPE_UNSPECIFIED`
- `GOOGLE_SEARCH_WEB`
- `GOOGLE_SEARCH_IMAGE`
- `URL_CONTEXT`
- `GOOGLE_MAPS`
- `FILE_SEARCH`
- `MEDIA_PROCESSING`

*(Code execution continues to use the separate `Part.executableCode` / `Part.codeExecutionResult` fields.)*

---

## 5. Live Models & Avatars (Verified Dec 24, 2026)

### AI Studio `v1beta` & `v1alpha` (`bidiGenerateContent`)
- **`models/gemini-4-live`**: ✅ `HTTP 200` (`in=131072`, `out=65536`) — only Gemini 4 live chat model currently exposed.
- `models/gemini-4.1-live`: ❌ **`HTTP 404`** (both `v1beta` & `v1alpha`)
- `models/gemini-4-1-live`: ❌ **`HTTP 404`** (both `v1beta` & `v1alpha`)
- `models/gemini-3.8-live`: ✅ `HTTP 200` (`in=131072`, `out=65536`)
- `models/gemini-3.8-live-extended-thinking`: listed in `v1beta`/`v1alpha`
- `models/gemini-3.1-flash-live-preview`: listed in `v1beta`/`v1alpha`
- `models/gemini-3.5-transcribe-live`, `models/gemini-transcribe-live-1`: listed
- `models/gemini-3.5-live-translate-preview`, `models/gemini-4-live-translate`: listed
- `models/gemini-live-1` (`in=131072`, `out=65536`), `models/gemini-live-duplex-1` (`in=1048576`, `out=65536`): `HTTP 200`, `supportedGenerationMethods=null`

### Live Avatar (`setup.avatarConfig`) Findings
- **AI Studio `v1alpha` (`models/gemini-4-live`)**:
  - `avatarName` (predefined avatars) is rejected with `CLOSE 1007`.
  - Probing 60+ field names confirmed only 3 accepted fields: `referenceImage` (`{mimeType, data}`), `audioBitrateBps`, `videoBitrateBps`.
  - Handshake (`setupComplete: {}`) and `24 kHz` mono PCM audio (`Aoede`) succeed with Priyanka's `image.jpg`.
  - **0 video frames emitted on free-tier keys** (with or without `referenceImage`, even with `responseModalities: ["VIDEO"]` alone).
- **Google GenAI Java SDK `2.6.0` schema** (`AvatarConfig` + `CustomizedAvatar`): exposes `avatarName`, `customizedAvatar` (`imageMimeType`, `imageData`), `audioBitrateBps`, `videoBitrateBps`.

---

## 6. Google Maps Grounding Widget
- `GroundingMetadata.googleMapsWidgetContextToken()` returns an **HTML/JS web widget token** (Google Maps Platform Web Component, rendered in a browser or JavaFX `WebView`), **not** a native Swing component.
- `GroundingChunkMaps` contains `placeId`, `title`, `uri`, `text`, `placeAnswerSources` (`flagContentUri`, `reviewSnippets`), and `route` (`distanceMeters`, `duration`, `encodedPolyline`).
