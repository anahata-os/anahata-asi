# Google GenAI Java SDK (googleapis/java-genai) 6-Month Commit History

Total commits fetched: 400

### `64e08996` - 2026-12-14T19:04:04Z by **Jaycee Li**
**chore: inherit maven-install-plugin and maven-deploy-plugin versions from parent POM**

```text
PiperOrigin-RevId: 1044253658
```

### `66c6c211` - 2026-12-14T17:12:28Z by **Mark Daoust**
**fix(java): mark agents, environments, triggers, and credentials client fields as @BetaApi**

```text
PiperOrigin-RevId: 1044151156
```

### `ffb252e1` - 2026-12-10T22:34:08Z by **Google Team Member**
**feat: sync Speakeasy OpenAPI generator to v2.973.0 and regenerate SDKs**

```text
Updates the Speakeasy OpenAPI generator from v2.965.1 to v2.973.0, regenerates the Java, Go, .NET (v1), and CLI outputs (adding C# cancellation handling, retried response disposal, URL query separator fixes, allowReserved path-parameter escaping and retry content-header preservation, Go and CLI enum Values() helpers, and CLI error-body redaction), and updates SPEAKEASY_VERSION in the Python and TypeScript CI workflows.

PiperOrigin-RevId: 1041465696
```

### `4600df6d` - 2026-12-10T16:20:25Z by **release-please[bot]**
**chore(main): release 2.10.0-SNAPSHOT (#1528)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `2105f437` - 2026-12-10T16:16:11Z by **release-please[bot]**
**chore(main): release 2.9.0 (#1511)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `b9c09b64` - 2026-12-10T00:39:28Z by **Mark Daoust**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 1040546807
```

### `0e0b6c7e` - 2026-12-09T22:03:03Z by **Jaycee Li**
**docs: update AutomaticActivityDetection.prefix_padding_ms docstring**

```text
PiperOrigin-RevId: 1040415266
```

### `a955c64a` - 2026-12-09T21:15:31Z by **Google Team Member**
**feat: expose cache_control on GenerateContentConfig**

```text
PiperOrigin-RevId: 1040372167
```

### `dbecafae` - 2026-12-09T19:00:02Z by **Wanlin Du**
**chore: update Model enums**

```text
PiperOrigin-RevId: 1040248883
```

### `bdcbe134` - 2026-12-09T18:31:33Z by **Google Team Member**
**feat: expose `Agent.environment`, `Agent.environment_id`, and `AgentEnvironment` in the GenAI SDKs**

```text
PiperOrigin-RevId: 1040219558
```

### `2b360457` - 2026-12-09T05:08:42Z by **Google Team Member**
**feat(interactions): add request-level cache_control (mode = off) support**

```text
PiperOrigin-RevId: 1039693057
```

### `83958474` - 2026-12-09T00:29:23Z by **Google Team Member**
**feat: update discovery doc**

```text
PiperOrigin-RevId: 1039543537
```

### `0f83cc5e` - 2026-12-08T23:14:48Z by **Google Team Member**
**feat: Add language_code to AudioTranscription and WordInfo**

```text
Exposes the detected BCP-47 `language_code` field on `AudioTranscription` in GenerateContent and `WordInfo` annotations in Interactions API across OpenAPI specs and SDKs.

PiperOrigin-RevId: 1039484009
```

### `7f4baeac` - 2026-12-08T23:01:43Z by **Jaycee Li**
**feat: generate deterministic GraalVM native-image metadata for SDK models**

```text
PiperOrigin-RevId: 1039472589
```

### `745df171` - 2026-12-08T20:13:55Z by **Jaycee Li**
**fix: validate URL path parameters in request routing**

```text
PiperOrigin-RevId: 1039339522
```

### `b32addf7` - 2026-12-08T06:16:15Z by **Google Team Member**
**fix(sdk): automatically redact sensitive fields in Python repr/str and Java toString**

```text
PiperOrigin-RevId: 1038766113
```

### `d89e1c12` - 2026-12-08T03:01:07Z by **release-please[bot]**
**chore(main): release 2.9.0-SNAPSHOT (#1510)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `386f1a24` - 2026-12-08T02:58:47Z by **release-please[bot]**
**chore(main): release 2.8.0 (#1497)**

```text
* chore(main): release 2.8.0

* Update CHANGELOG.md

---------

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
Co-authored-by: Jaycee Li <102714969+jaycee-li@users.noreply.github.com>
```

### `8c3cca49` - 2026-12-08T02:21:06Z by **Google Team Member**
**feat: Add image config, metadata, and citation fields to Interactions API**

```text
Adds `ImageConfig` (`task`; plus Vertex AI-only `person_generation` and `prominent_people`), `ImageResponseFormat` (`background`, `8K`, `image/png`; plus Vertex AI-only `gcs_uri`), `ImageContent.annotations` (`ImageAnnotation`, `ImageMetadata`, `ImageURLCitation`), `URLCitation.image_url`, and `ImageAnnotationDelta` types to the Interactions API and SDKs for the Gemini API and Vertex AI.

PiperOrigin-RevId: 1038638861
```

### `4b4628c4` - 2026-12-07T19:05:32Z by **Matthew Tang**
**feat: Add `ImageConfig.background`, `ImageConfig.task` and `Part.image_metadata`**

```text
PiperOrigin-RevId: 1038289989
```

### `bc2071a7` - 2026-12-07T14:31:37Z by **Google Team Member**
**docs: document index fields on StepStart, StepDelta, and StepStop**

```text
PiperOrigin-RevId: 1038077999
```

### `8d798ace` - 2026-12-07T04:00:19Z by **Mark Daoust**
**feat(java): deprecate GAOS POJO positional constructors and hide future constructor shifts**

```text
PiperOrigin-RevId: 1037751877
```

### `2144df91` - 2026-12-03T21:48:37Z by **Mark Daoust**
**fix: expose service_tier on GenerateContentResponseUsageMetadata**

```text
PiperOrigin-RevId: 1035704030
```

### `f7f74376` - 2026-12-03T15:26:28Z by **Google Team Member**
**fix: surface backend error messages in Java and Go Interactions SDK errors**

```text
Parse backend JSON error bodies (`{error: {...}}` and single-element `[{error: {...}}]`) instead of returning the generic `"API error occurred"` placeholder:
- **Java**: Populates `ApiException.status()` and includes `error.message` and `error.details` (one per line after `\nDetails: `, matching native `ApiException`).
- **Go**: Populates `APIError.Message` from `error.message`.

PiperOrigin-RevId: 1035405167
```

### `127b85ce` - 2026-12-03T09:22:11Z by **Yvonne Yu**
**feat: retry HTTP 529 by default; 529 is raised as a server error, and 429 is still retried**

```text
PiperOrigin-RevId: 1035205049
```

### `c8d6803f` - 2026-12-03T02:32:50Z by **Ayush Agrawal**
**fix: Close the HTTP response before the reader in ResponseStream.close()**

```text
fixes #1372

PiperOrigin-RevId: 1034971712
```

### `8f2f499e` - 2026-12-03T01:59:32Z by **Mark Daoust**
**feat(java): add request-object overloads across GAOS SDK and deprecate positional overloads**

```text
PiperOrigin-RevId: 1034951163
```

### `ee050729` - 2026-12-03T00:04:15Z by **release-please[bot]**
**chore(main): release 2.8.0-SNAPSHOT (#1495)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `f498833d` - 2026-12-02T23:59:25Z by **release-please[bot]**
**chore(main): release 2.7.0 (#1476)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `27ce7ff8` - 2026-12-02T23:53:45Z by **Google Team Member**
**fix: preserve Candidate.finishMessage in Gemini Developer API responses**

```text
Gemini Developer API response converters previously dropped `Candidate.finishMessage` even when the API returned it. Map `finishMessage` across both backends so diagnostic details such as `MALFORMED_FUNCTION_CALL` explanations are preserved in models and batch responses.

PiperOrigin-RevId: 1034862990
```

### `4621d29e` - 2026-12-02T22:55:55Z by **Google Team Member**
**feat: Add `stream_function_call_arguments` to `GenerationConfig`**

```text
When true, the arguments of a single function call stream out in multiple
`arguments_delta` pieces.

PiperOrigin-RevId: 1034817256
```

### `c8eba8d5` - 2026-12-02T22:08:19Z by **Yvonne Yu**
**docs: update the new brand name**

```text
PiperOrigin-RevId: 1034777170
```

### `9d72877d` - 2026-12-02T14:58:21Z by **Google Team Member**
**feat: add Agent Templates (`client.agents.templates`) and `agents.update` to the GenAI SDKs**

```text
PiperOrigin-RevId: 1034424739
```

### `88984704` - 2026-12-02T03:21:09Z by **Annie Luc**
**feat: Add `SystemInputStep` to the Interactions API**

```text
Adds the `system_input` step type, which lets developers add instructions
mid-conversation, and dynamically add or remove tools (`added_tools` /
`removed_tools`) at that point in the conversation.

PiperOrigin-RevId: 1034047340
```

### `54490f71` - 2026-12-01T05:15:38Z by **Jaycee Li**
**fix: update GraalVM native-image reflect-config and add Decisions API tests**

```text
PiperOrigin-RevId: 1033191106
```

### `f0889d2f` - 2026-11-30T21:21:01Z by **Google Team Member**
**feat: support server-side tool invocations on Gemini Enterprise API**

```text
- Support `ToolConfig.include_server_side_tool_invocations`, `Part.tool_call`, `Part.tool_response`, `ToolType` (except `FILE_SEARCH`), and `FunctionResponsePart.media_processing` on Gemini Enterprise API.
- Add `ToolCall.tool_name` for the Gemini Developer API.
- Add Omni LoRA tuning types (`OmniLoraTuningSpec`, `OmniHyperParameters`) and Agent Platform fields (`MemoryBank.labels`, `next_page_token`, `VOICES_API`).

PiperOrigin-RevId: 1032916513
```

### `f0114a75` - 2026-11-25T22:52:04Z by **Jaycee Li**
**chore: remove unused apiClient fields in Chat/AsyncChat and fix typos**

```text
PiperOrigin-RevId: 1030208089
```

### `5edd2eb6` - 2026-11-25T05:44:12Z by **Jaycee Li**
**feat: add Client.isDefaultApiVersion() to detect unconfigured API version**

```text
PiperOrigin-RevId: 1029588903
```

### `15bf9a4e` - 2026-11-25T00:23:05Z by **Google Team Member**
**chore: update Speakeasy OpenAPI generator to v2.965.1**

```text
Syncs generated SDKs and CLI to Speakeasy v2.965.1 (from v2.959.1).

Behavior notes:
- Python SDK: `Base64EncodedString` fields now always base64-encode raw `bytes`; pass `str` for pre-encoded base64.
- TypeScript SDK: `allowReserved` path params now percent-encode `?` and `#`.

PiperOrigin-RevId: 1029423344
```

### `8c6859d6` - 2026-11-20T23:33:33Z by **Katlyn Edwards**
**docs: describe Interactions API operations in plain words instead of RPC names**

```text
Field and type descriptions for Voices, Triggers, Webhooks, Environments,
and Agents no longer refer to internal RPC names such as `CreateVoice` or
`ListWebhooks`.

PiperOrigin-RevId: 1026800219
```

### `29a87660` - 2026-11-20T18:39:01Z by **Annie Luc CA**
**chore: remove deprecated deep-research-pro-preview-12-2025 from Interactions AgentOption**

```text
Remove `deep-research-pro-preview-12-2025` from `AgentOption` across Interactions OpenAPI specs and generated SDKs in favor of `deep-research-preview-04-2026`.

PiperOrigin-RevId: 1026588788
```

### `cd173282` - 2026-11-19T21:05:56Z by **Google Team Member**
**feat: Add `text_normalization` to `SpeechConfig` (Gemini API).**

```text
PiperOrigin-RevId: 1025836188
```

### `f512a02a` - 2026-11-19T18:57:00Z by **Google Team Member**
**feat(environments): expose CreateEnvironmentRequest.env on the gemini platform**

```text
PiperOrigin-RevId: 1025731602
```

### `9e72a0fd` - 2026-11-18T21:55:20Z by **release-please[bot]**
**chore(main): release 2.7.0-SNAPSHOT (#1475)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `30c42ae1` - 2026-11-18T21:52:28Z by **release-please[bot]**
**chore(main): release 2.6.0 (#1474)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `624da9ae` - 2026-11-18T21:27:15Z by **Wanlin Du**
**fix: update sdk enum**

```text
PiperOrigin-RevId: 1024938127
```

### `866ada8f` - 2026-11-18T07:12:19Z by **release-please[bot]**
**chore(main): release 2.6.0-SNAPSHOT (#1471)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `f8d47752` - 2026-11-18T07:10:24Z by **release-please[bot]**
**chore(main): release 2.5.0 (#1462)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `367f8599` - 2026-11-18T06:32:38Z by **Ayush Agrawal**
**fix: Override transitive commons-codec 1.11 with 1.18.0**

```text
fixes #896

PiperOrigin-RevId: 1024350097
```

### `1893dbe3` - 2026-11-18T06:21:59Z by **Mark Daoust**
**feat(sdk): Add tool retrieval and function result schemas in public SDK**

```text
PiperOrigin-RevId: 1024345066
```

### `1e63416b` - 2026-11-17T23:57:57Z by **Ayush Agrawal**
**chore: add a load-only mode to the Go and Java table tests**

```text
PiperOrigin-RevId: 1024127887
```

### `1b758839` - 2026-11-17T21:04:28Z by **Katlyn Edwards**
**refactor: Compare chat history roles with role.equals("user") in ChatBase**

```text
A missing role now defaults to "" instead of null, so the role checks in
`extractCuratedHistory` can read `role.equals("user")` rather than
`"user".equals(role)`. Behavior is unchanged: a turn with no role still throws
`IllegalArgumentException`.

PiperOrigin-RevId: 1023984918
```

### `a0c58aa5` - 2026-11-17T20:49:42Z by **Katlyn Edwards**
**feat: Add a history parameter to Chats.create and AsyncChats.create**

```text
A chat session can now start from earlier turns, like `history` in the Python,
Go and JavaScript SDKs:

    Chat chat = client.chats.create(model, config, history);

The history is curated the same way as in those SDKs. Every turn must have the
role `user` or `model`; otherwise `create` throws `IllegalArgumentException`.
A `model` turn with invalid content is not sent to the model, and neither is
the `user` turn before it.

fix: Chat history no longer reorders turns after an invalid model response,
and a turn without a role throws `IllegalArgumentException` instead of
`NoSuchElementException`.
PiperOrigin-RevId: 1023972476
```

### `21865f66` - 2026-11-17T06:24:23Z by **Mark Daoust**
**chore: explicitly use v1beta for Gemini API caching and Live tests**

```text
PiperOrigin-RevId: 1023409102
```

### `cbcfc03c` - 2026-11-17T05:15:25Z by **Google Team Member**
**feat(environments): introduce self-hosted BYOS mode, system_instruction, custom_config, and environment_key in SDKs and CLI**

```text
PiperOrigin-RevId: 1023372629
```

### `d19d94e5` - 2026-11-17T03:27:04Z by **Mark Daoust**
**fix(interactions): preserve 3-arg Function constructor in Java SDK**

```text
PiperOrigin-RevId: 1023320995
```

### `e5dc84c4` - 2026-11-17T01:15:39Z by **Mark Daoust**
**docs: note that the Live API and caches are not available on v1**

```text
PiperOrigin-RevId: 1023247351
```

### `ca64f2a5` - 2026-11-16T22:07:41Z by **Ayush Agrawal**
**test: run the shared gemini-embedding-001 Vertex test in us-central1**

```text
PiperOrigin-RevId: 1023105664
```

### `c1687f9a` - 2026-11-16T21:38:19Z by **release-please[bot]**
**chore(main): release 2.5.0-SNAPSHOT (#1460)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `dffbb558` - 2026-11-16T21:35:08Z by **release-please[bot]**
**chore(main): release 2.4.0 (#1446)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `dfecf690` - 2026-11-16T14:54:53Z by **Wanlin Du**
**chore: Make GenAI SDK file processing options public**

```text
PiperOrigin-RevId: 1022778900
```

### `80058fb2` - 2026-11-16T05:23:54Z by **Mark Daoust**
**feat(interactions): expose static file processing options**

```text
PiperOrigin-RevId: 1022487919
```

### `7f3fb306` - 2026-11-15T20:50:05Z by **Google Team Member**
**feat: Add tool search types to the Interactions SDKs**

```text
PiperOrigin-RevId: 1022309538
```

### `b706580a` - 2026-11-14T19:01:48Z by **Mark Daoust**
**docs: note that some models are not available on v1**

```text
PiperOrigin-RevId: 1021831823
```

### `ab9b8bbd` - 2026-11-14T00:23:07Z by **Ayush Agrawal**
**fix: forward UploadToFileSearchStoreConfig fields in the uploadToFileSearchStore start request**

```text
fixes #821

PiperOrigin-RevId: 1021412536
```

### `748c819b` - 2026-11-13T23:49:34Z by **Jaycee Li**
**feat: support batch inputs and usage metadata for Gemini embedding models on Gemini Enterprise API**

```text
PiperOrigin-RevId: 1021390115
```

### `cffb8e2f` - 2026-11-13T23:04:56Z by **Ayush Agrawal**
**chore: internal cleanup**

```text
PiperOrigin-RevId: 1021357856
```

### `67a36a9c` - 2026-11-13T22:25:24Z by **Jaycee Li**
**chore: add batchEmbedContents endpoint plumbing to GenAI SDK generator**

```text
PiperOrigin-RevId: 1021328265
```

### `0fc59930` - 2026-11-13T20:21:15Z by **Jaycee Li**
**fix: apply HttpOptions.timeout to each attempt instead of the whole operation**

```text
PiperOrigin-RevId: 1021233451
```

### `5946bbc1` - 2026-11-13T17:54:41Z by **Jaycee Li**
**fix: stop retry backoff after the last attempt or once the HTTP call is canceled**

```text
PiperOrigin-RevId: 1021115187
```

### `d46550b6` - 2026-11-12T19:48:37Z by **release-please[bot]**
**chore(main): release 2.4.0-SNAPSHOT (#1443)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `1425ca8b` - 2026-11-12T19:42:13Z by **release-please[bot]**
**chore(main): release 2.3.0 (#1440)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `d9bbad76` - 2026-11-12T19:13:33Z by **Mark Daoust**
**feat(interactions): add gemini-4-hydrogen to Model enum**

```text
PiperOrigin-RevId: 1020280180
```

### `db8f5b50` - 2026-11-12T01:15:57Z by **Jaycee Li**
**feat: Add missing enum values to FinishReason and ReinforcementTuningThinkingLevel**

```text
PiperOrigin-RevId: 1019626832
```

### `f5f483e4` - 2026-11-11T23:05:18Z by **Google Team Member**
**feat: Add `XHIGH` and `xhigh` to `ThinkingLevel` across GenAI SDKs and CLI.**

```text
PiperOrigin-RevId: 1019531612
```

### `c2c1fb90` - 2026-11-11T21:33:45Z by **Mark Daoust**
**chore: set explicit v1beta API version on examples using v1beta-only features**

```text
PiperOrigin-RevId: 1019455067
```

### `d8441f15` - 2026-11-11T17:27:26Z by **release-please[bot]**
**chore(main): release 2.3.0-SNAPSHOT (#1437)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `505d2ec2` - 2026-11-11T17:22:20Z by **release-please[bot]**
**chore(main): release 2.2.0 (#1431)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `237e9a30` - 2026-11-11T17:10:48Z by **Mark Daoust**
**feat: add the Decisions API (`client.decisions.create`) to the GenAI SDKs**

```text
PiperOrigin-RevId: 1019247008
```

### `1b014c07` - 2026-11-11T00:33:41Z by **release-please[bot]**
**Copybara import of the project:**

```text
--
5ca505e54b60b4b0c4921687b7ed61068ac313a1 by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 2.1.0 (#1415)

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
--
c261848cbf579d667d297f85a1a59c60fdb9f644 by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 2.2.0-SNAPSHOT

COPYBARA_INTEGRATE_REVIEW=https://github.com/googleapis/java-genai/pull/1430 from googleapis:release-please--branches--main c261848cbf579d667d297f85a1a59c60fdb9f644
PiperOrigin-RevId: 1018656060
```

### `a4d55320` - 2026-11-10T23:17:22Z by **Google Team Member**
**rollback(cli): unintended breaking changes**

```text
PiperOrigin-RevId: 1018595024
```

### `9470f2a2` - 2026-11-10T22:27:50Z by **Google Team Member**
**feat(environments): introduce self-hosted BYOS mode, system_instruction, custom_config, and environment_key in SDKs and CLI**

```text
PiperOrigin-RevId: 1018553620
```

### `35a8800e` - 2026-11-10T20:20:37Z by **release-please[bot]**
**chore(main): release 2.2.0-SNAPSHOT (#1430)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `5ca505e5` - 2026-11-10T20:18:45Z by **release-please[bot]**
**chore(main): release 2.1.0 (#1415)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `9c125d06` - 2026-11-10T19:35:45Z by **Mark Daoust**
**feat(interactions): add gemini-4-carbon and gemini-omni-1.2-flash to Model enum**

```text
PiperOrigin-RevId: 1018404598
```

### `2df45362` - 2026-11-10T18:20:27Z by **Google Team Member**
**feat: add `gemini-omni-1.2-flash` and make it the `gemini-api video` default**

```text
Adds `gemini-omni-1.2-flash` (GA) to the Interactions `Model` enum in all
SDKs (Python, TypeScript, Java, Go, .NET) and the `gemini-api` CLI, and makes
it the default model for `gemini-api video` (previously
`gemini-omni-1.1-flash`). `gemini-omni-1.1-flash` and
`gemini-omni-flash-preview` remain available via `-m`/`--model`.

PiperOrigin-RevId: 1018334375
```

### `9d4f7eb9` - 2026-11-10T03:32:40Z by **Amir Hardon**
**chore: exclude xhigh thinking level**

```text
PiperOrigin-RevId: 1017841340
```

### `fee1478f` - 2026-11-09T23:18:19Z by **Google Team Member**
**feat: Add `proactive_video` to `ProactivityConfig` for the Live API.**

```text
PiperOrigin-RevId: 1017677958
```

### `8d80f7ec` - 2026-11-09T22:46:40Z by **Katlyn Edwards**
**docs: update documentation links from ai.google.dev to aistudio.google.com.**

```text
The Gemini API docs and API reference moved to aistudio.google.com/docs and
aistudio.google.com/api-reference.

PiperOrigin-RevId: 1017653911
```

### `d2d247b5` - 2026-11-09T20:19:05Z by **Google Team Member**
**chore: add antigravity-preview-09-2026 agent option and update examples**

```text
Add `antigravity-preview-09-2026` to `AgentOption` alongside `antigravity-preview-05-2026` across Interactions OpenAPI overlays and generated SDKs, and update OpenAPI, CLI, and SDK examples and forward-compatibility tests to `antigravity-preview-09-2026`.

PiperOrigin-RevId: 1017542294
```

### `d411dd65` - 2026-11-09T20:00:06Z by **Jaycee Li**
**feat: add usage_metadata (including traffic_type) and truncated to EmbedContentResponse for Gemini Enterprise API**

```text
PiperOrigin-RevId: 1017527289
```

### `bbae0159` - 2026-11-09T19:40:52Z by **Google Team Member**
**feat: add `xhigh` thinking level to Interactions ThinkingLevel**

```text
PiperOrigin-RevId: 1017512353
```

### `7d7a67d0` - 2026-11-09T19:21:59Z by **release-please[bot]**
**Copybara import of the project:**

```text
--
0379a6a08555066e9568e867dbb466ef9d0b5944 by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 2.0.0 (#1377)

* chore(main): release 2.0.0

* Update CHANGELOG.md

* Update CHANGELOG.md

* Update pom.xml

* Update ApiClient.java

* Update pom.xml

* Update versions.txt

* Update README.md

---------

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
Co-authored-by: Mark Daoust <markdaoust@google.com>
--
7baf55e4bd557a4b28cacc3c38fdb7652d0578fd by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 2.1.0-SNAPSHOT

COPYBARA_INTEGRATE_REVIEW=https://github.com/googleapis/java-genai/pull/1408 from googleapis:release-please--branches--main 7baf55e4bd557a4b28cacc3c38fdb7652d0578fd
PiperOrigin-RevId: 1017498404
```

### `8fcc1279` - 2026-11-09T09:17:58Z by **Google Team Member**
**feat(live): support base URL, API version and headers in LiveConnectConfig.httpOptions**

```text
PiperOrigin-RevId: 1017142633
```

### `39ecd90f` - 2026-11-06T02:37:35Z by **release-please[bot]**
**chore(main): release 2.1.0-SNAPSHOT (#1408)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `0379a6a0` - 2026-11-06T02:35:10Z by **release-please[bot]**
**chore(main): release 2.0.0 (#1377)**

```text
* chore(main): release 2.0.0

* Update CHANGELOG.md

* Update CHANGELOG.md

* Update pom.xml

* Update ApiClient.java

* Update pom.xml

* Update versions.txt

* Update README.md

---------

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
Co-authored-by: Mark Daoust <markdaoust@google.com>
```

### `6f06afec` - 2026-11-06T02:01:36Z by **Mark Daoust**
**chore: set version to 2.0.0**

```text
release-as: 2.0.0
PiperOrigin-RevId: 1015134382
```

### `4d8b034d` - 2026-11-06T01:19:01Z by **Mark Daoust**
**chore: switch example model from gemini-flash-latest to gemini-3.8-flash**

```text
PiperOrigin-RevId: 1015112109
```

### `17d87f43` - 2026-11-05T23:36:51Z by **Katlyn Edwards**
**docs: update remaining documentation links from ai.google.dev to aistudio.google.com.**

```text
The Gemini API docs and API reference moved to aistudio.google.com/docs and
aistudio.google.com/api-reference.

PiperOrigin-RevId: 1015041927
```

### `20aa7393` - 2026-11-05T22:34:06Z by **Google Team Member**
**chore: update Speakeasy OpenAPI generator to v2.959.1**

```text
Upstream changes (v2.959.0 -> v2.959.1):
- cli: send every value of a repeated --header and validate header names and values (#181)

PiperOrigin-RevId: 1014998905
```

### `f96561b3` - 2026-11-05T20:47:30Z by **Ayush Agrawal**
**feat: Add MALFORMED_RESPONSE to FinishReason**

```text
Java: GenerateContentResponse.text(), parts() and the other helpers that call checkFinishReason() now throw IllegalArgumentException for MALFORMED_RESPONSE, as they already do for MALFORMED_FUNCTION_CALL. Previously the value mapped to FINISH_REASON_UNSPECIFIED and did not throw.

fixes #2937

PiperOrigin-RevId: 1014922475
```

### `fd5b460d` - 2026-11-05T19:49:29Z by **Mark Daoust**
**chore: Make the deprecated `Value response_format` field internal-only and update samples to the typed `response_format`.**

```text
PiperOrigin-RevId: 1014880035
```

### `e551d17c` - 2026-11-05T06:09:09Z by **Google Team Member**
**feat(interactions)!: support multimodal content in CodeExecutionResultStep.result**

```text
`CodeExecutionResultStep.result` can now hold either a string or a list of
Content items (e.g. text and images produced by code execution).

BREAKING CHANGE: In the typed SDKs, `CodeExecutionResultStep.result` changes
from `string` to the `CodeExecutionResultStepResult` union. Code that reads
`result` as a string must now check which variant is present and read the
string from it. The JSON for text-only results is unchanged.

PiperOrigin-RevId: 1014399252
```

### `9bd8ae3f` - 2026-11-05T05:19:54Z by **Google Team Member**
**feat: update discovery doc**

```text
PiperOrigin-RevId: 1014376077
```

### `524d7c8c` - 2026-11-05T05:05:57Z by **Jaycee Li**
**fix: stop Vertex replay clients from fetching real OAuth tokens**

```text
PiperOrigin-RevId: 1014369464
```

### `2de14c75` - 2026-11-05T01:08:43Z by **Google Team Member**
**chore: update Speakeasy OpenAPI generator to v2.959.0**

```text
Update the OpenAPI generator to `v2.959.0` (`https://github.com/speakeasy-api/openapi-generation@1e2dcc0`) and regenerate the SDKs and CLI.

PiperOrigin-RevId: 1014255844
```

### `22ad0a9b` - 2026-11-04T21:26:24Z by **Mark Daoust**
**fix: respect configured and default API version for Gemini API file uploads across SDKs**

```text
PiperOrigin-RevId: 1014091633
```

### `e742930f` - 2026-11-04T20:27:56Z by **Jaycee Li**
**docs: clarify that ClientOptions.maxConnections and maxConnectionsPerHost only limit asynchronous requests**

```text
PiperOrigin-RevId: 1014047369
```

### `eb3a6743` - 2026-11-04T18:26:03Z by **Jaycee Li**
**fix: refresh the access token on every HTTP attempt so retries and queued async calls do not send an expired token**

```text
PiperOrigin-RevId: 1013958650
```

### `88bc413b` - 2026-11-04T16:53:43Z by **Mark Daoust**
**feat!: default Gemini API version to v1 instead of v1beta across SDKs**

```text
BREAKING CHANGE: Gemini Developer API clients now default to API version
  `v1` instead of `v1beta`. Only the Gemini Developer API is affected; Gemini
  Enterprise Agent Platform (Vertex AI) clients are unchanged and still default
  to `v1beta1`.

  The easiest way to avoid any breakage is to set the environment variable
  `GOOGLE_GENAI_API_VERSION=beta`, which restores the previous defaults
  (`v1beta` for the Gemini Developer API, `v1beta1` for Vertex AI) without
  code changes. Alternatively, set the API version explicitly in the client's
  HTTP options.

feat: support GOOGLE_GENAI_API_VERSION environment variable across SDKs

  Sets the API version when none is configured in code. `beta` selects
  `v1beta` for the Gemini Developer API and `v1beta1` for Gemini Enterprise
  Agent Platform; any other value is used as the version verbatim. An API
  version set in code takes precedence over the environment variable.

PiperOrigin-RevId: 1013891593
```

### `04a5b93e` - 2026-11-04T00:17:31Z by **Google Team Member**
**feat: Add `source_text` to `AudioTranscriptionConfig` and `SmartTranscriptionMode`.**

```text
PiperOrigin-RevId: 1013373084
```

### `e8448b2d` - 2026-11-03T15:19:15Z by **Google Team Member**
**feat(interactions): add Office and OpenDocument MIME types**

```text
PiperOrigin-RevId: 1012991056
```

### `30cb9455` - 2026-10-30T22:31:27Z by **Matthew Tang**
**feat: Disable GenerateVideos for Gemini API, update tests/READMEs**

```text
PiperOrigin-RevId: 1010837872
```

### `daccbf59` - 2026-10-30T21:44:31Z by **Wanlin Du**
**chore: update Speakeasy OpenAPI generator to v2.956.0**

```text
Sync the Speakeasy OpenAPI generator to `v2.956.0` (`https://github.com/speakeasy-api/openapi-generation@5d9a4c9`) and regenerate the SDKs. Python `preserveUnknownFields` and `modelSerializationMethods` stay disabled in this change.

PiperOrigin-RevId: 1010807012
```

### `673ef4c5` - 2026-10-30T00:08:06Z by **Jaycee Li**
**fix: refresh the access token on every HTTP attempt so retries and queued async calls do not send an expired token**

```text
PiperOrigin-RevId: 1010079989
```

### `bc3779fb` - 2026-10-29T21:31:35Z by **Google Team Member**
**feat(cli): use gemini-3.5-transcribe as default model for transcribe command**

```text
- Switch the `transcribe` default model to `gemini-3.5-transcribe` and add `gemini-3.5-transcribe` to the `Model` enum (catalog group `Speech`).
- For dedicated `*-transcribe` models, send only the audio block with `generation_config.transcription_config` (verbatim mode with `diarization_mode: "speaker"` and `timestamp_granularities: ["word"]` per `--no-speakers`/`--no-timestamps`), and render `md`, `text`, `json`, and `srt` from the returned `word_info` annotations. Segment text is cut from the response text by the annotations' byte indices, so the model's punctuation and spacing are kept (including languages written without spaces); speakers are numbered `Speaker 1`, `Speaker 2`, ... by first appearance (the API's raw labels, e.g. `spk:0`, are opaque); SRT cues split at sentence ends and are capped at 7 s / 84 bytes including the speaker prefix; a sentence's last word may overrun by a bounded amount rather than be stranded alone. md/text warn when the response has no word-level annotations.
- `gemini-3.5-transcribe` accepts audio only: video inputs fall back to `gemini-3.8-flash` when `--model` is not set, and an explicit `--model gemini-3.5-transcribe` with a video input is a usage error; for audio-only WebM (`.webm` maps to `video/webm`), both point at `--mime-type audio/webm`. A request rejected (HTTP 400) while speaker labels or timestamps are on points at the documented 30-minute limit for those features and suggests splitting the recording, `--no-speakers --no-timestamps`, or `--model gemini-3.8-flash`. Under `--dry-run`, a `files/<id>` input (whose type is only known after `files.get`) notes that a video would use `gemini-3.8-flash`. Each JSON result now reports the model that served it.
- General multimodal models (for example `-m gemini-3.8-flash`) keep the prompt plus `response_format` JSON schema path.
- `transcribe --help` shows the video fallback model and links to https://ai.google.dev/gemini-api/docs/transcribe.

Fixes https://github.com/google-gemini/gemini-api-cli/issues/144

PiperOrigin-RevId: 1009969008
```

### `7d4a83a3` - 2026-10-29T21:05:28Z by **Jaycee Li**
**fix: refresh the access token on every HTTP attempt so retries and queued async calls do not send an expired token**

```text
PiperOrigin-RevId: 1009949015
```

### `79d09a6c` - 2026-10-29T06:21:03Z by **release-please[bot]**
**chore(main): release 1.81.0-SNAPSHOT (#1371)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `109b2e93` - 2026-10-29T06:19:01Z by **release-please[bot]**
**chore(main): release 1.80.0 (#1353)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `ff129dd9` - 2026-10-29T05:00:27Z by **Google Team Member**
**feat: add video upscale task parameter**

```text
PiperOrigin-RevId: 1009408638
```

### `5691ac2d` - 2026-10-29T03:44:26Z by **Mark Daoust**
**feat(interactions): add automaticContinuation to Interactions.create in the Java SDK**

```text
Foreground `Interactions.create()` calls are capped per request by the server (32k output tokens unary, 64k streaming) and stop with `status="requires_continuation"` plus a `continuation_token`. `Interactions.create`, `AsyncInteractions.create`, `CreateInteractionRequest`, and `CreateInteractionRequestBuilder` now support `automaticContinuation` (default `true`) and chain continuation hops client-side so a plain `create()` returns the full decode.

Request chaining:
- Each hop after the first sends the `continuation_token` from the previous hop. With `store` enabled (default) it sets `previous_interaction_id` to the hop that issued the token and omits `input`; with `store=false` it resends the original `input`.
- Unary foreground model calls default `generation_config.max_output_tokens` to 65536 when unset without mutating caller request objects (streaming uses the server's 64k default). Explicit values are never overridden.
- Stops on `completed`, `incomplete` (token preserved for manual resumption), `requires_action`, `failed`, `cancelled`, a missing token, or a repeated token. Skipped for `CreateAgentInteraction` requests and `background=true`; `background=true` with `automaticContinuation=false` throws `IllegalArgumentException`.

Unary (`stream=false`) merging:
- Hops are merged into one `Interaction`: `steps` concatenated in hop order (leading `user_input` steps dropped on later hops), `usage` counts and per-modality breakdowns summed across hops with `usage.initialInputTokens` taken from hop 1, `id` / `status` / `continuationToken` / `updated` from the final hop, and `previousInteractionId` / `created` / `input` from hop 1.
- `continuationIds` lists every hop id in order, de-duplicated with any server-provided ids. Output convenience helpers (`outputText`, etc.) are recomputed across hop boundaries.

Streaming (`stream=true`):
- Events from all hops are yielded verbatim via `ContinuationEventStream` (sync and async). Consumers should treat `interaction.completed` with `status="requires_continuation"` as intermediate.
- Mid-hop transport drops (`IOException` / `UncheckedIOException`) or premature EOF resume from the latest `interaction.status_update` checkpoint token when no content was yielded since that checkpoint (up to 3 no-progress reconnects). SSE `error` events are terminal; HTTP status retries stay with `RetryConfig`.

Timeouts and errors:
- Per-call `timeout(Duration)` on `CreateInteractionRequest` / builders bounds the whole `create()` call across hops via `CallDeadline`, while client-level `HttpOptions.timeout` and `RetryConfig` apply per hop.
- A failure or timeout after progress throws `ContinuationInterruptedException` (`getCause()` chained) carrying `partialInteraction()`, `continuationToken()`, `interactionId()`, and `continuationIds()` so billed work is preserved for manual resumption. First-hop failures propagate unchanged.

Opt-out:
- `automaticContinuation=false` returns the single server response untouched (no budget injection, no merging) and logs a one-time `WARNING` if it stops at `requires_continuation` without a caller-supplied `continuation_token`.

Tests: `InteractionContinuationConformanceTest` (52 sync + 28 async streaming conformance cases) and `InteractionContinuationTest` (whole-call timeout, builder immutability, and warning tests).
PiperOrigin-RevId: 1009374839
```

### `5a1389f4` - 2026-10-28T20:45:08Z by **Mark Daoust**
**fix(interactions): align SDK User-Agent and x-goog-api-client headers**

```text
Replace the generator's default User-Agent with the parent SDK's `google-genai-sdk/<version> gl-<lang>/<version>` header across all languages while preserving caller-supplied User-Agent overrides.

PiperOrigin-RevId: 1009148467
```

### `c6b8380b` - 2026-10-28T19:08:13Z by **Amy Wu**
**feat: support video understanding in Gemini Developer API**

```text
PiperOrigin-RevId: 1009083457
```

### `96959647` - 2026-10-28T16:53:34Z by **Mark Daoust**
**feat(interactions): declare continuation_ids on Interaction**

```text
Declare continuation_ids (continuationIds / ContinuationIds) on the Interaction model across the Interactions SDKs so callers receive None / null / nil / undefined when automatic continuation is not active instead of missing-attribute errors, with full static type-checking support.

PiperOrigin-RevId: 1008986075
```

### `cb44af3b` - 2026-10-27T23:58:44Z by **Google Team Member**
**chore(cli): update Speakeasy OpenAPI generator to v2.952.4**

```text
Sync `third_party/golang/github_com/speakeasy_api/openapi_generation/v/v2` to `https://github.com/speakeasy-api/openapi-generation@28fa06b` (`v2.952.4`) and regenerate all SDKs (Python, TypeScript, Java, Go, Dotnet, and CLI).

PiperOrigin-RevId: 1008475077
```

### `79097b68` - 2026-10-27T20:42:56Z by **Annie Luc**
**feat: Add support for continuation_token and requires_continuation status**

```text
PiperOrigin-RevId: 1008345991
```

### `de413718` - 2026-10-23T16:44:31Z by **Google Team Member**
**chore: update Speakeasy OpenAPI generator to v2.950.11 and bump CLI to v0.4.4**

```text
Sync `third_party/golang/github_com/speakeasy_api/openapi_generation/v/v2` to `https://github.com/speakeasy-api/openapi-generation@d5e7284` (`v2.950.11`), bump the CLI version to `0.4.4`, and regenerate all SDKs (Python, TypeScript, Java, Go, Dotnet, and CLI).

PiperOrigin-RevId: 1005667789
```

### `a28b875f` - 2026-10-23T00:05:48Z by **release-please[bot]**
**chore(main): release 1.80.0-SNAPSHOT (#1349)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `823bfe6c` - 2026-10-23T00:02:38Z by **release-please[bot]**
**chore(main): release 1.79.0 (#1335)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `912b1416` - 2026-10-22T22:47:12Z by **Mark Daoust**
**feat: Add `store` to `GenerateContentConfig` (Gemini Developer API only) and `labels` to `LiveConnectConfig`.**

```text
PiperOrigin-RevId: 1005110886
```

### `ac14f749` - 2026-10-22T21:21:41Z by **Ivan Lopez Hernandez**
**feat: include AudioContent, DocumentContent, and VideoContent in FunctionResultSubContent**

```text
PiperOrigin-RevId: 1005051946
```

### `1ca9c62a` - 2026-10-22T20:28:36Z by **Mark Daoust**
**feat(interactions): populate output_text and output media helpers in the Java SDK**

```text
The `Interaction` model declared `outputText`, `outputImage`, `outputAudio` and `outputVideo` but the Java SDK never populated them. They are now derived from `steps` whenever an `Interaction` is constructed (including deserialization).

The helper walks steps backwards from the end of the current turn: `user_input` ends the turn, `thought` steps and `model_output` steps without content are skipped, and tool call/result steps (or a non-text content item) end text collection once text has been found. Text parts are concatenated in order. The last image/audio/video produced by the model in the turn is exposed as `output_image`/`output_audio`/`output_video`. This matches the Python and TypeScript SDKs.

PiperOrigin-RevId: 1005013079
```

### `453c4425` - 2026-10-22T18:13:57Z by **Google Team Member**
**fix: Support fractional-second durations (e.g. "1.5s") in Duration fields**

```text
PiperOrigin-RevId: 1004913530
```

### `42dea8bb` - 2026-10-22T18:04:05Z by **Ayush Agrawal**
**fix: Create the LocalTokenizerLoader HTTP client lazily so GraalVM native builds succeed**

```text
fixes #978

PiperOrigin-RevId: 1004906157
```

### `912e18ee` - 2026-10-22T17:59:34Z by **Google Team Member**
**chore(cli): update Speakeasy OpenAPI generator to v2.950.8**

```text
Sync `third_party/golang/github_com/speakeasy_api/openapi_generation/v/v2` to `https://github.com/speakeasy-api/openapi-generation@c479885` (`v2.950.8`) and regenerate all SDKs (Python, TypeScript, Java, Go, Dotnet, and CLI).

This update includes an important Go toolchain security bump (`go 1.26.8` -> `go 1.26.10`):
- **Security (`crypto/x509`)**: Eight eMudhra (`emSign`) intermediate CA certificate private keys were reported compromised. Go `1.26.10` blocks the public keys of those compromised intermediates in `crypto/x509` so certificate chains signed by them no longer verify.
- Require `go 1.26.10` in generated `go.mod` files (`face5cd`) and update `third_party/gemini_api_cli/README.md` so consumers and CLI builds using default `GOTOOLCHAIN=auto` automatically select a patched Go `1.26.10+` toolchain instead of an older toolchain that still accepts the compromised CA intermediates.
- Bump the generator's own Go toolchain to `1.26.10` (`5033ab8`).

PiperOrigin-RevId: 1004902303
```

### `2b42dd6c` - 2026-10-22T17:38:24Z by **Ayush Agrawal**
**fix: update Jackson to 2.18.11**

```text
Fixes https://github.com/googleapis/java-genai/issues/1263

PiperOrigin-RevId: 1004885722
```

### `381cc569` - 2026-10-22T02:05:19Z by **Google Team Member**
**docs: Update unenforced JSON Schema keywords on Interactions schema fields.**

```text
PiperOrigin-RevId: 1004403542
```

### `51240388` - 2026-10-21T18:35:11Z by **Wanlin Du**
**chore: make bash the valid return type**

```text
PiperOrigin-RevId: 1004101438
```

### `6fae4929` - 2026-10-21T18:33:35Z by **Google Team Member**
**chore(cli): update Speakeasy OpenAPI generator to v2.950.5**

```text
Sync `third_party/golang/github_com/speakeasy_api/openapi_generation/v/v2` to `https://github.com/speakeasy-api/openapi-generation@bbc869f` (`v2.950.5`) and regenerate all SDKs (Python, TypeScript, Java, Go, Dotnet, and CLI).

- List the flags each command registers in `--usage` in the CLI (`67f55b4`).
- Keep base64 input mode on shared components in Python (`c834e12`).
- Compose `--usage` schemas from the runtime command tree in the CLI (`1c47aa7`).
- Render streamed events from the frame the server sent in Go and the CLI (`f538ec3`).
- Read body-less success responses before the timeout is cancelled in Go and the CLI (`4604e87`).
- Report a projected stream's status and resume fields when it ends incomplete in the CLI (`38dc6ac`).
- Move command suggestions into hints and drop the dry-run hint on CLI-raised validation errors (`7a70797`).
- Upgrade generated MCP servers to SDK v2 (`894473a`).
- Keep spaces from tag names in Mintlify page titles (`c407abf`).
- Prewarm WASM formatters at generation start instead of process init (`9c7191f`).

PiperOrigin-RevId: 1004100178
```

### `eabd2d18` - 2026-10-20T23:55:12Z by **Matthew Tang**
**feat: Add generation_output_config to GenerateContentConfig**

```text
PiperOrigin-RevId: 1003500044
```

### `c00afaf6` - 2026-10-20T16:52:55Z by **Google Team Member**
**feat: update discovery doc**

```text
PiperOrigin-RevId: 1003180656
```

### `89ef7e58` - 2026-10-16T22:10:24Z by **Mark Daoust**
**feat: Add Live API in-session context updates (`send_context_update`) and types across GenAI SDKs.**

```text
PiperOrigin-RevId: 1001127872
```

### `5584baa6` - 2026-10-16T15:59:19Z by **Mark Daoust**
**fix(interactions): sync InteractionSseEventInteractionStatus enum with InteractionStatus**

```text
- Add `budget_exceeded` and `queued` to `InteractionSseEventInteractionStatus` across Python, TypeScript, Java, Go, .NET, and CLI SDKs so it matches `InteractionStatus` and `InteractionStatusUpdateStatus`.

PiperOrigin-RevId: 1000889419
```

### `80b6d5e4` - 2026-10-16T03:48:58Z by **Google Team Member**
**fix(triggers): fix agent triggers OpenAPI overlays, numeric fields, and SDK patches**

```text
PiperOrigin-RevId: 1000579831
```

### `9fbbc95f` - 2026-10-15T22:14:38Z by **Google Team Member**
**feat: add base_voice to PromptedVoice in GAOS SDK**

```text
PiperOrigin-RevId: 1000425265
```

### `19f6c7b8` - 2026-10-14T23:48:29Z by **release-please[bot]**
**chore(main): release 1.79.0-SNAPSHOT (#1330)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `538fa0bd` - 2026-10-14T23:45:13Z by **release-please[bot]**
**chore(main): release 1.78.0 (#1324)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `12af3399` - 2026-10-14T23:36:08Z by **Google Team Member**
**chore(cli): update Speakeasy OpenAPI generator to v2.948.9**

```text
Sync `third_party/golang/github_com/speakeasy_api/openapi_generation/v/v2` to `https://github.com/speakeasy-api/openapi-generation@bdc61ed` (`v2.948.9`) and `third_party/golang/github_com/speakeasy_api/sdk_gen_config/v/v1` to `v1.60.0`, add shared GAOS sensitive value markers (`13-sensitive-values.yaml`), and regenerate all SDKs (Python, TypeScript, Java, Go, Dotnet, and CLI).

- Keep the async handle and resume command when polling in the CLI (`09615dd`).
- Surface settings flags, examples, and related commands on `auth`, `configure`, and `whoami` (`71d29b7`).
- Omit unused sensitive value redaction helpers when no fields are marked sensitive (`9eb6e36`).
- Classify an HTTP 403 sent without credentials as an authentication error in the CLI (`226d4f4`).
- Never treat a saved output format as explicit in the CLI (`daefd5d`).
- Open single-value response enums behind `fixes.openSingleValueEnumsOct2026` (`08ed0ad`).
- Write the last matching artifact block instead of the first in the CLI (`93f04fd`).
- Reject a malformed `--jq` expression before any request is sent in the CLI (`4d93dd9`).
- Fail a truncated event stream and keep its metadata in Go and the CLI (`71bf148`).

PiperOrigin-RevId: 999706074
```

### `25fc7d3f` - 2026-10-14T20:50:26Z by **Wanlin Du**
**chore: internal change**

```text
PiperOrigin-RevId: 999596421
```

### `8858e04a` - 2026-10-14T20:43:49Z by **Mark Daoust**
**fix: make continuation streams retry dropped hops, stop on prompt_feedback, and keep real errors in generate_content**

```text
PiperOrigin-RevId: 999591784
```

### `91bed70a` - 2026-10-14T08:12:29Z by **Ayush Agrawal**
**test: retry transient errors for longer in the nightly integration tests**

```text
PiperOrigin-RevId: 999191310
```

### `f2e7cee1` - 2026-10-14T01:58:52Z by **Yvonne Yu**
**fix: fix the grounding metadata merging for automatic continuation in generate content and generate content stream**

```text
PiperOrigin-RevId: 999037483
```

### `e10046db` - 2026-10-13T21:01:16Z by **Mark Daoust**
**feat(interactions): add gemini-4-argon to Model enum**

```text
PiperOrigin-RevId: 998875914
```

### `e2578a0e` - 2026-10-13T00:21:02Z by **release-please[bot]**
**chore(main): release 1.78.0-SNAPSHOT (#1316)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `82d0f5db` - 2026-10-13T00:18:49Z by **release-please[bot]**
**chore(main): release 1.77.0 (#1292)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `48f896e9` - 2026-10-13T00:03:59Z by **Mark Daoust**
**fix: Raise default HTTP timeouts so long-running requests aren't killed client-side**

```text
PiperOrigin-RevId: 998242880
```

### `aafe7afd` - 2026-10-12T22:56:01Z by **Wanlin Du**
**chore: internal change**

```text
PiperOrigin-RevId: 998206802
```

### `889612db` - 2026-10-12T22:32:58Z by **Matthew Tang**
**feat: accumulate streaming continuation usage metadata and expose initialPromptTokenCount**

```text
PiperOrigin-RevId: 998194088
```

### `72a2c84f` - 2026-10-12T22:20:55Z by **Matthew Tang**
**fix: clear intermediate CONTINUATION finishReason in streaming continuation**

```text
PiperOrigin-RevId: 998187901
```

### `10b34148` - 2026-10-12T22:10:41Z by **Wanlin Du**
**fix: Update EnvironmentConfig.env schema to map keys to EnvVar or string.**

```text
PiperOrigin-RevId: 998182123
```

### `2207ec9d` - 2026-10-12T21:24:10Z by **Matthew Tang**
**fix: resume streaming generation from the latest checkpoint continuation token on mid-stream errors or cutoffs**

```text
PiperOrigin-RevId: 998155030
```

### `8b3d7a09` - 2026-10-12T21:09:46Z by **Amir Hardon**
**chore: remove continuation_required and continuation_token**

```text
PiperOrigin-RevId: 998146142
```

### `62405794` - 2026-10-12T18:46:06Z by **Amir Hardon**
**chore: remove billable_usage from public SDKs**

```text
PiperOrigin-RevId: 998057132
```

### `308a0bb6` - 2026-10-12T18:11:23Z by **Matthew Tang**
**feat: add automatic continuation to generateContent and chat sessions**

```text
PiperOrigin-RevId: 998033684
```

### `1f1a002a` - 2026-10-12T16:15:45Z by **Google Team Member**
**feat(cli): update Speakeasy generator to v2.948.0, bump CLI to v0.4.2, and apply CLI overlay fixes**

```text
- Update `third_party/golang/github_com/speakeasy_api/openapi_generation/v/v2` to `v2.948.0` (`7c3f416f053d1eab4df1809a063574b60fedd695`), removing the `charm.land/huh/v2` import/theme workarounds from `sync_speakeasy_outputs.py` and `third_party/gemini_api_cli/copy.bara.sky`.
- Move `x-speakeasy-enum-groups` onto `ModelOption` in `overlays/gaos/08-published-shapes.yaml` alongside `ModelOption.enum`.
- Add `x-speakeasy-pattern-error-message` on resource ID dot-segment validation rules in `overlays/cli/behavior.yaml`.
- Mark write-only credential secret properties (`EnvironmentVariableConfig.value`, `HttpBearerConfig.token`, `OAuth2Config.{client_secret,refresh_token}`, and their update counterparts) with `x-speakeasy-param-sensitive: true`.
- Default `stream` to `false` on `agent status` (`getInteractionById`), default `pageSize` to `1000` on `models list`, and require `requestBody` on `webhooks rotate-signing-secret` so empty calls send `{}`.
- Expose `--previous-interaction-id` and `output.stream.metadata` (`$.data.interaction.id`) on streaming interaction commands, add `--previous-interaction-id` / `--aspect-ratio` / `--image-size` / `--output-mime-type` to `image`, update `video` resume docs to `gemini-api video --resume <id>`, update `VideoConfig` `reference_to_video` description, and document OAuth requirements on `files register`.
- Bring `tests/contract/` into `third_party/gemini_api_cli/tests/contract/` as Piper Source of Truth (exported via Copybara) and update contract assertions for `video --async` resume hint and `agent status` default `stream=false`.
- Bump `cli.version` to `0.4.2` and regenerate OAD specs, SDKs, and the CLI.

PiperOrigin-RevId: 997961678
```

### `67f96d6c` - 2026-10-12T00:24:04Z by **Amir Hardon**
**feat: add billable token counts fields**

```text
PiperOrigin-RevId: 997594067
```

### `654bbe98` - 2026-10-10T00:20:39Z by **Amir Hardon**
**feat: Add a CONTINUATION_REQUIRED Interaction status**

```text
PiperOrigin-RevId: 996851118
```

### `54762721` - 2026-10-09T23:03:48Z by **Wanlin Du**
**chore: Add gemini-2.5-flash, gemini-2.5-pro, gemini-2.5-flash-lite and gemini-robotics-er-1.6-preview models.**

```text
PiperOrigin-RevId: 996813863
```

### `a3344945` - 2026-10-09T20:00:08Z by **Jaycee Li**
**chore: match replay requests across base64 alphabets and Java version formats**

```text
PiperOrigin-RevId: 996706067
```

### `05d85726` - 2026-10-09T05:39:51Z by **Annie Luc**
**feat: Add usage in InteractionStatusUpdate events**

```text
PiperOrigin-RevId: 996295278
```

### `ac7a0649` - 2026-10-09T01:48:14Z by **Google Team Member**
**feat: Add `continuation_token` to the Interactions `interaction.status_update` event.**

```text
PiperOrigin-RevId: 996206425
```

### `826e949c` - 2026-10-08T19:19:17Z by **Google Team Member**
**chore: update Speakeasy OpenAPI generator to v2.945.4 and bump CLI to 0.4.1**

```text
Sync third_party/golang/github_com/speakeasy_api/openapi_generation/v/v2 to https://github.com/speakeasy-api/openapi-generation@4e8138b (v2.945.4), regenerate all SDKs (TypeScript, Python, Java, Go, Dotnet, and CLI), and bump CLI version to 0.4.1.

PiperOrigin-RevId: 995995093
```

### `2347e267` - 2026-10-08T19:17:01Z by **Google Team Member**
**feat: Add startOffset/endOffset to Transcription and interimTranscriptTimestampEnabled to RealtimeInputConfig**

```text
PiperOrigin-RevId: 995993638
```

### `91ad0648` - 2026-10-07T22:51:52Z by **release-please[bot]**
**chore(main): release 1.77.0-SNAPSHOT (#1290)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `33f86603` - 2026-10-07T22:48:17Z by **release-please[bot]**
**chore(main): release 1.76.0 (#1277)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
Co-authored-by: Matthew Tang <matthew29tang@gmail.com>
```

### `0a88c682` - 2026-10-07T21:59:52Z by **Matthew Tang**
**chore: Replace Java pattern matching for instanceof with explicit casting in InteractionContinuation**

```text
PiperOrigin-RevId: 995376943
```

### `f1491884` - 2026-10-07T21:44:08Z by **Wanlin Du**
**fix(gemini-api-cli): remove unsupported 2.5 and 1.6 models from Interactions model options and CLI examples**

```text
PiperOrigin-RevId: 995367240
```

### `6e0e3326` - 2026-10-07T17:39:35Z by **Wanlin Du**
**chore: Add gemini-nano-banana-2.1 and gemini-3.1-flash-lite-image to supported models.**

```text
PiperOrigin-RevId: 995206010
```

### `882ec6df` - 2026-10-07T15:06:34Z by **Google Team Member**
**docs: update generated SDK docstring examples to use gemini-flash-latest**

```text
PiperOrigin-RevId: 995114254
```

### `b351eca1` - 2026-10-07T10:04:40Z by **Google Team Member**
**feat: Support `"allowlist": "disabled"` in environment network config.**

```text
Adds a short form for `network.allowlist` so terminal egress
can be blocked from inside the `network` object. `network: "disabled"` keeps working unchanged.

PiperOrigin-RevId: 994980935
```

### `d0214f56` - 2026-10-06T18:45:32Z by **Google Team Member**
**feat: update discovery doc**

```text
PiperOrigin-RevId: 994529596
```

### `a9ec9ae0` - 2026-10-05T15:49:58Z by **Mark Daoust**
**test(openapi): speakeasy generator version.**

```text
PiperOrigin-RevId: 993713471
```

### `756e8fd5` - 2026-10-02T17:22:17Z by **Mark Daoust**
**feat: support continuation_token in Interactions**

```text
PiperOrigin-RevId: 992400851
```

### `7b818f0f` - 2026-10-02T00:33:57Z by **Google Team Member**
**feat: add `lyria-3.5`, `gemini-omni-1.1-flash`, and `gemini-omni-flash-preview` to Interactions `Model` enum**

```text
Add `lyria-3.5`, `gemini-omni-1.1-flash`, and `gemini-omni-flash-preview` to the `ModelOption` enum in the Interactions OpenAPI overlays and regenerate all SDKs and the CLI.

PiperOrigin-RevId: 992005797
```

### `c1ab5521` - 2026-10-01T22:51:59Z by **release-please[bot]**
**chore(main): release 1.76.0-SNAPSHOT (#1276)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `dc392edf` - 2026-10-01T22:34:39Z by **release-please[bot]**
**chore(main): release 1.75.0 (#1271)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `818b3563` - 2026-10-01T17:43:02Z by **Jaycee Li**
**feat: support continuation_token in GenerateContent**

```text
PiperOrigin-RevId: 991770518
```

### `3e9c7dc1` - 2026-09-30T21:39:32Z by **release-please[bot]**
**chore(main): release 1.75.0-SNAPSHOT (#1268)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `bed880a9` - 2026-09-30T21:36:36Z by **release-please[bot]**
**chore(main): release 1.74.0 (#1255)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `0e17254f` - 2026-09-30T03:03:04Z by **Google Team Member**
**docs: clarify Voice expire_time and store TTL behavior in GAOS SDK**

```text
PiperOrigin-RevId: 990686007
```

### `42903420` - 2026-09-29T23:48:14Z by **Google Team Member**
**docs(overlays): describe `environment` and `path` on GetEnvironmentFiles and pin environment ID in `environments` get/delete examples**

```text
The rewritten `/environments/{environment}/files/{path}` route declared both path parameters without a description, so SDK fields were undocumented and `gemini-api environments files list --help` printed only `[required]`.

Additionally, `gen.lock` keeps example sets named `get` and `delete` for `GetEnvironment` and `DeleteEnvironment` from an earlier generation. They hold the synthesized id `"<id>"`, and because the sets are named, compact help keeps them: `--help` showed `gemini-api environments get --id <id>`, which a shell reads as a redirect from a file named `id`.

- `overlays/gaos/03-route-shapes.yaml`, `overlays/speakeasy/09-environment-service.yaml`: add API-level descriptions for `environment` and `path`, mirroring the upload route.
- `overlays/cli/help.yaml`: add CLI parameter descriptions matching the normalizer in `gemini-api-cli` (`environments/<id>` prefix accepted, leading slash ignored) on the path-level parameters.
- `overlays/cli/examples.yaml`: pin `env_abc123` on the `id` path parameter for `GetEnvironment` and `DeleteEnvironment`, as for `environments files list`; the spec value overrides the stored placeholder.
- Regenerate OAD golden specs and the CLI, Python, TypeScript, and Java SDKs.

PiperOrigin-RevId: 990608597
```

### `9a53e77a` - 2026-09-29T22:43:15Z by **Ivan Lopez Hernandez**
**fix: use `CreateAgentInteraction` for `Trigger.interaction` and `TriggerCreateParams.interaction`**

```text
Point `Trigger.interaction` and `TriggerCreateParams.interaction` to `CreateAgentInteraction` across GAOS SDKs so a non-streaming agent interaction request object can be passed directly into `triggers.create` and returned from `triggers.get` and `triggers.list`. This also removes the duplicate `triggers.Interaction` union type that collided with `interactions.Interaction`.

PiperOrigin-RevId: 990576181
```

### `6a7eaee2` - 2026-09-29T06:17:25Z by **Google Team Member**
**feat: add gcs_metrics_uri for exporting tuning job metrics.**

```text
PiperOrigin-RevId: 990077241
```

### `a1570326` - 2026-09-28T20:22:25Z by **Ivan Lopez Hernandez**
**chore: Add back Temperature and top_p**

```text
fixes:https://github.com/googleapis/python-genai/issues/2876
PiperOrigin-RevId: 989808086
```

### `be6b211e` - 2026-09-24T23:12:23Z by **Mark Daoust**
**chore: update Speakeasy OpenAPI generator to v2.937.19 and regenerate GAOS SDKs**

```text
PiperOrigin-RevId: 987826949
```

### `f9196aec` - 2026-09-23T21:01:57Z by **Google Team Member**
**feat: Add Gemini 3.8 Flash TTS and Gemini 3.8 Flash Lite TTS models to SDKs**

```text
PiperOrigin-RevId: 986989845
```

### `a789c087` - 2026-09-23T00:58:33Z by **Yvonne Yu CA**
**feat: include labels for LiveClientSetup**

```text
PiperOrigin-RevId: 986359438
```

### `082e982f` - 2026-09-23T00:36:59Z by **release-please[bot]**
**chore(main): release 1.74.0-SNAPSHOT (#1254)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `126a8621` - 2026-09-23T00:34:57Z by **release-please[bot]**
**chore(main): release 1.73.0 (#1242)**

```text
* chore(main): release 1.73.0

* Update CHANGELOG.md

Update the CHANGELOG

---------

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
Co-authored-by: Wanlin Du <wanlindu@google.com>
```

### `4a807a92` - 2026-09-23T00:12:45Z by **Wanlin Du**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 986336125
```

### `59843228` - 2026-09-22T23:08:26Z by **Google Team Member**
**feat: support labels for Gemini API GenerateContent**

```text
PiperOrigin-RevId: 986299637
```

### `c44b05a0` - 2026-09-22T23:02:13Z by **Wanlin Du**
**chore: add voice resources to java and golang**

```text
PiperOrigin-RevId: 986295534
```

### `14e2f0f0` - 2026-09-22T20:45:45Z by **Ayush Agrawal**
**No public description**

```text
PiperOrigin-RevId: 986207713
```

### `c229a620` - 2026-09-22T02:39:26Z by **Google Team Member**
**feat: expose SpeechMetadata, VoiceConfig.voice, and SpeechAnnotation in public GenAI SDKs**

```text
PiperOrigin-RevId: 985665934
```

### `7af07778` - 2026-09-17T17:54:55Z by **Yvonne Yu**
**feat: update discovery doc**

```text
PiperOrigin-RevId: 983296420
```

### `1af6fd04` - 2026-09-17T05:53:16Z by **release-please[bot]**
**chore(main): release 1.73.0-SNAPSHOT (#1241)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `af291504` - 2026-09-17T05:21:30Z by **release-please[bot]**
**chore(main): release 1.72.0 (#1232)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `b78c67f8` - 2026-09-17T05:19:43Z by **copybara-service[bot]**
**No public description (#1240)**

```text
PiperOrigin-RevId: 982836897

Co-authored-by: Amy Wu <wuamy@google.com>
```

### `6da6c06d` - 2026-09-17T00:10:03Z by **Mark Daoust**
**feat: implement environments files upload and download in Java SDK**

```text
PiperOrigin-RevId: 982810945
```

### `0a099ced` - 2026-09-16T23:08:21Z by **Amy Wu**
**No public description**

```text
PiperOrigin-RevId: 982780561
```

### `57658298` - 2026-09-16T22:03:21Z by **Wanlin Du**
**feat: Add credentials resource for java.**

```text
PiperOrigin-RevId: 982745357
```

### `9da4d6cc` - 2026-09-16T18:24:13Z by **Jaycee Li**
**fix: do not run functions once the automatic function calling budget is spent**

```text
PiperOrigin-RevId: 982623260
```

### `b3a18963` - 2026-09-16T18:00:19Z by **Google Team Member**
**docs: update GenAI SDK README files to use gemini-flash-latest**

```text
Updates code snippets and documentation examples in the Python, Go, Java, JavaScript, and .NET GenAI SDK README files to reference gemini-flash-latest.

PiperOrigin-RevId: 982609573
```

### `a3725391` - 2026-09-15T10:28:56Z by **Michael Vorburger.ch CA**
**feat: Support instance methods for automatic function calling in Google GenAI Java SDK.**

```text
Automatic Function Calling (AFC) previously restricted function declarations and invocations to public static methods only, throwing an `IllegalArgumentException` ("Instance methods are not supported. Please use static methods.") if an instance method was provided. This forced users to encapsulate state in static fields or create static wrappers when calling methods on service objects.

Support passing an instance or instance mapping along with `Method` references when configuring tools for Automatic Function Calling:
- Remove static modifier validation in `FunctionDeclaration.fromMethod(...)` so schemas can be generated from instance methods.
- Add `function_instances` mapping field (`Map<Method, Object>`) to `Tool` definition.
- Add validation in `AfcUtil.getFunctionMap(...)` to ensure that any non-static method has a corresponding instance in `functionInstances`, failing fast with a descriptive `IllegalArgumentException`.
- Update `AfcUtil` to extract function instances from `GenerateContentConfig` and invoke target methods with their bound instance (`method.invoke(instance, args)`).
- Safely handle optional `name` and `args` in `FunctionCall`, preventing `NoSuchElementException` and handling null map entries in `AfcUtil.getFunctionResponseParts` and `getFunctionResponse`.
- Pass `functionInstanceMap` across synchronous and asynchronous model generation loops (`Models`, `AsyncModels`, `Chat`, and `AsyncChat`).
- Add unit tests in `FunctionDeclarationTest`, `AfcUtilTest`, and `PrivateChatAfcTest`.

Closes https://github.com/googleapis/java-genai/issues/807

PiperOrigin-RevId: 981705233
```

### `3ad06cce` - 2026-09-14T18:18:14Z by **Ayush Agrawal**
**chore: remove test-only entries from the native-image config**

```text
PiperOrigin-RevId: 981254679
```

### `7fd7f4ff` - 2026-09-10T20:43:36Z by **release-please[bot]**
**chore(main): release 1.72.0-SNAPSHOT (#1228)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `256e40d1` - 2026-09-10T20:42:53Z by **release-please[bot]**
**chore(main): release 1.71.0 (#1223)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `3a7dbc4a` - 2026-09-10T20:34:50Z by **Ayush Agrawal**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 979367567
```

### `ab8cb487` - 2026-09-04T21:33:21Z by **Ayush Agrawal**
**test: run live module integration tests against both backends**

```text
PiperOrigin-RevId: 976499122
```

### `6a8ba03f` - 2026-09-04T03:36:06Z by **Ayush Agrawal**
**test: add API-mode live module integration tests**

```text
PiperOrigin-RevId: 976069152
```

### `ffd45001` - 2026-09-02T20:33:18Z by **Ayush Agrawal**
**fix(examples): declare the explicit response type instead of `var`**

```text
The examples module targets Java 8, where `var` is not available.

PiperOrigin-RevId: 975295797
```

### `e20a0bc6` - 2026-09-02T17:22:01Z by **release-please[bot]**
**chore(main): release 1.71.0-SNAPSHOT (#1221)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `e7b91d82` - 2026-09-02T17:03:06Z by **release-please[bot]**
**chore(main): release 1.70.0 (#1220)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `b5d21c90` - 2026-09-02T16:04:59Z by **Amir Hardon**
**feat: Add Gemini 3.8 Flash model to SDKs and update Flash model descriptions**

```text
PiperOrigin-RevId: 975161359
```

### `9dfa8076` - 2026-09-01T23:27:01Z by **Mark Daoust**
**chore: docs**

```text
PiperOrigin-RevId: 974769157
```

### `9f0335c9` - 2026-09-01T17:35:54Z by **release-please[bot]**
**chore(main): release 1.70.0-SNAPSHOT (#1216)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `a43554c1` - 2026-09-01T17:34:23Z by **release-please[bot]**
**chore(main): release 1.69.0 (#1208)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `f16ddf30` - 2026-08-31T23:04:14Z by **Yvonne Yu**
**chore: update NIC**

```text
PiperOrigin-RevId: 974128644
```

### `4fabc424` - 2026-08-31T19:28:07Z by **Google Team Member**
**fix: Disable retries on the GAOS SDK so they don't compound with the native RetryInterceptor in the underlying HTTP client**

```text
PiperOrigin-RevId: 974017509
```

### `2e42431e` - 2026-08-31T13:00:20Z by **Google Team Member**
**feat: Add translation_config SDK support for GEAP.**

```text
PiperOrigin-RevId: 973837432
```

### `cfcdef5d` - 2026-08-28T21:40:19Z by **Mark Daoust**
**fix: expose ProcessingCallStep and ProcessingResultStep in Interactions SDK**

```text
PiperOrigin-RevId: 972797143
```

### `979787a2` - 2026-08-27T00:20:03Z by **Mark Daoust**
**chore: Add java api reference examples.**

```text
PiperOrigin-RevId: 971592442
```

### `bac272cf` - 2026-08-26T23:08:13Z by **Michael Vorburger.ch CA**
**docs: Add README.md with example usage instructions in examples directory.**

```text
Provide clear step-by-step instructions for developers to run SDK examples using Maven from the cloned repository.

Ported from https://github.com/googleapis/java-genai/pull/802.

PiperOrigin-RevId: 971557013
```

### `9491a08f` - 2026-08-26T22:47:03Z by **Michael Vorburger.ch CA**
**chore: Fix JaCoCo code coverage in pom.xml to prevent build failures for contributors.**

```text
The current instruction coverage ratios for `com.google.genai` and `com.google.genai.types` fell below the configured JaCoCo minimum thresholds, causing Maven builds to fail during `mvn test`.

Ported from https://github.com/googleapis/java-genai/pull/800.

PiperOrigin-RevId: 971545532
```

### `3d147165` - 2026-08-26T22:26:29Z by **Michael Vorburger.ch CA**
**fix: Increase JVM process exit timeout in AutoCloseableExecutionTest.**

```text
The testForkedJvmExitsImmediatelyWithout60sTimeout test verifies that the forked JVM process running SampleApp exits immediately without hanging for 60 seconds (which would occur if OkHttp's idle thread keep-alive was not properly terminated on close).

However, on busy CI runners, cold-starting a full JVM process and running class initialization can occasionally exceed the strict 5-second assertion threshold (e.g. 5035ms), causing spurious test failures.

Increase the process waitFor timeout and elapsed threshold from 10s/5s to 30s, which provides ample buffer for heavy CI machine load while still reliably catching the 60-second hang.

PiperOrigin-RevId: 971535493
```

### `a4470234` - 2026-08-26T22:13:07Z by **Michael Vorburger.ch CA**
**chore: Add .gitignore with Maven target directory for google-genai.**

```text
Ignore the target/ build output directory in Git workspaces. This prevents Maven build artifacts from appearing as untracked or dirty files in Git and downstream tooling.

Ported from https://github.com/googleapis/java-genai/pull/757.

PiperOrigin-RevId: 971528724
```

### `3d4c9f07` - 2026-08-25T21:39:14Z by **release-please[bot]**
**chore(main): release 1.69.0-SNAPSHOT (#1205)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `189be4ad` - 2026-08-25T21:34:52Z by **release-please[bot]**
**chore(main): release 1.68.0 (#1195)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `4971b7d8` - 2026-08-25T20:22:37Z by **Mark Daoust**
**feat(java): Add environments + environment files support.**

```text
PiperOrigin-RevId: 970752155
```

### `3344fa13` - 2026-08-25T00:44:06Z by **Mark Daoust**
**feat: Add AudioTranscriptionConfigMode**

```text
PiperOrigin-RevId: 970192656
```

### `241916e9` - 2026-08-24T23:31:17Z by **Mark Daoust**
**chore: Part.media_processing**

```text
PiperOrigin-RevId: 970155082
```

### `ac14e4c0` - 2026-08-24T21:01:23Z by **Mark Daoust**
**feat(java): regenerate Java GAOS SDK and support Java in OpenAPI generator**

```text
PiperOrigin-RevId: 970065077
```

### `790b89c4` - 2026-08-21T19:04:13Z by **Ayush Agrawal**
**chore: Move major release check to job level in block_major_releases workflow**

```text
PiperOrigin-RevId: 968620963
```

### `cf9c72c7` - 2026-08-21T17:56:18Z by **Matthew Tang**
**chore: Disable GenerateImages for Gemini API**

```text
PiperOrigin-RevId: 968584776
```

### `4be65665` - 2026-08-21T17:51:23Z by **Mark Daoust**
**fix: update Java SDK examples and models for Gemini and Vertex AI**

```text
PiperOrigin-RevId: 968582316
```

### `1228baa0` - 2026-08-20T22:08:01Z by **release-please[bot]**
**chore(main): release 1.68.0-SNAPSHOT (#1193)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `cb715b61` - 2026-08-20T22:04:26Z by **release-please[bot]**
**chore(main): release 1.67.0 (#1179)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `255a152e` - 2026-08-20T16:27:05Z by **Mark Daoust**
**chore: Make the GAOS client (GenAI) and its underlying HTTP clients AutoCloseable**

```text
PiperOrigin-RevId: 967870631
```

### `9d1baebb` - 2026-08-20T00:14:58Z by **Mark Daoust**
**fix: [Interactions] Update Gaos errors to use the same error hierarchy as the rest of the SDK.**

```text
PiperOrigin-RevId: 967488177
```

### `57c89b12` - 2026-08-19T04:12:53Z by **Google Team Member**
**chore: Internal Changes**

```text
PiperOrigin-RevId: 966967334
```

### `be19a13b` - 2026-08-18T18:15:55Z by **Sara Robinson**
**chore: Improve Java code coverage for types**

```text
PiperOrigin-RevId: 966699800
```

### `266bf49f` - 2026-08-18T16:53:21Z by **Mark Daoust**
**chore: add -B -ntp to maven CI commands to reduce log verbosity**

```text
PiperOrigin-RevId: 966651540
```

### `4a96ae99` - 2026-08-18T16:46:22Z by **Mark Daoust**
**chore: add coverage**

```text
PiperOrigin-RevId: 966647546
```

### `513953fe` - 2026-08-18T07:21:53Z by **Mark Daoust**
**feat: Add interactions support for Java**

```text
Fixes https://github.com/googleapis/java-genai/issues/1064

PiperOrigin-RevId: 966418343
```

### `8259f122` - 2026-08-18T04:51:41Z by **Mark Daoust**
**feat: Add IDLE state to live connection status enum and mark REQUIRES_ACTION as deprecated.**

```text
PiperOrigin-RevId: 966362991
```

### `97a948f1` - 2026-08-15T00:45:06Z by **Google Team Member**
**feat: Add `mode` enum (`VERBATIM`, `SMART`) to `AudioTranscriptionConfig` and `TranscriptionConfig`.**

```text
PiperOrigin-RevId: 964981788
```

### `57163055` - 2026-08-14T17:20:33Z by **Sara Robinson**
**feat: Add enable_data_retention to ToolParallelAiSearch, Add step_count to ReinforcementTuningHyperParameters, Add BidiGenerateContentSetup**

```text
PiperOrigin-RevId: 964763884
```

### `186b0cc1` - 2026-08-13T17:02:25Z by **Mark Daoust**
**chore: update native image config.**

```text
chore: remove broken interactions examples.

PiperOrigin-RevId: 964147736
```

### `aa2658af` - 2026-08-13T05:54:38Z by **release-please[bot]**
**Copybara import of the project:**

```text
--
aa989ee0842b30463f955197c9673e4e0f03666a by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 1.66.0 (#1167)

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
--
26e2daa757e804c1d2331b6d53b3c205738a6404 by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 1.67.0-SNAPSHOT

COPYBARA_INTEGRATE_REVIEW=https://github.com/googleapis/java-genai/pull/1175 from googleapis:release-please--branches--main 26e2daa757e804c1d2331b6d53b3c205738a6404
PiperOrigin-RevId: 963866269
```

### `a9d63520` - 2026-08-13T01:35:20Z by **release-please[bot]**
**chore(main): release 1.67.0-SNAPSHOT (#1175)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `aa989ee0` - 2026-08-13T01:19:41Z by **release-please[bot]**
**chore(main): release 1.66.0 (#1167)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `97a1cec3` - 2026-08-12T20:08:09Z by **Ayush Agrawal**
**test: retry transient errors in the shared integration test clients**

```text
PiperOrigin-RevId: 963617932
```

### `55a92c6e` - 2026-08-12T18:30:36Z by **Matthew Tang**
**chore: Remove upscale image tests**

```text
PiperOrigin-RevId: 963564013
```

### `d3c90d3e` - 2026-08-07T20:04:48Z by **Sara Robinson**
**feat: Add interaction_status to LiveServerContent**

```text
PiperOrigin-RevId: 961081368
```

### `9d22aaf0` - 2026-08-07T17:55:41Z by **Ayush Agrawal**
**fix: report the API status on errors and align error messages to other SDKs**

```text
PiperOrigin-RevId: 961015093
```

### `35a0f37a` - 2026-08-06T05:09:01Z by **release-please[bot]**
**chore(main): release 1.66.0-SNAPSHOT (#1164)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `f80d431b` - 2026-08-06T04:37:26Z by **release-please[bot]**
**chore(main): release 1.65.0 (#1144)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `3bfd3d72` - 2026-08-06T03:30:08Z by **Mark Daoust**
**chore: Update JNI**

```text
PiperOrigin-RevId: 960022239
```

### `ea410646` - 2026-08-06T01:46:46Z by **Matthew Tang**
**fix: Add propertyOrdering auto-population for ResponseSchema and ResponseJsonSchema for Dotnet SDK**

```text
PiperOrigin-RevId: 959989319
```

### `b18f9343` - 2026-08-05T23:26:18Z by **Google Team Member**
**feat: Add TOO_MANY_TOOL_CALLS to FinishReason enum.**

```text
PiperOrigin-RevId: 959932208
```

### `1e4a02b8` - 2026-08-05T18:04:53Z by **Ayush Agrawal**
**chore: internal**

```text
PiperOrigin-RevId: 959758468
```

### `7c84665b` - 2026-08-04T22:09:59Z by **Jaycee Li**
**chore: rollback**

```text
PiperOrigin-RevId: 959253607
```

### `a2de7487` - 2026-08-04T21:14:55Z by **Jaycee Li**
**chore: Refactor the internal serialization methods**

```text
PiperOrigin-RevId: 959224419
```

### `29223063` - 2026-08-03T17:40:09Z by **Mark Daoust**
**chore: interactions cleanup**

```text
PiperOrigin-RevId: 958456252
```

### `6dbbbe78` - 2026-07-30T18:33:08Z by **release-please[bot]**
**Copybara import of the project:**

```text
--
062231a4258ae791949a69d57d862ce2ea1fdd7f by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 1.64.0 (#1134)

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
--
ec3bdb7ae00acf923556f4403b4fb765789f3f17 by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 1.65.0-SNAPSHOT

COPYBARA_INTEGRATE_REVIEW=https://github.com/googleapis/java-genai/pull/1143 from googleapis:release-please--branches--main ec3bdb7ae00acf923556f4403b4fb765789f3f17
PiperOrigin-RevId: 956642499
```

### `b5ab2267` - 2026-07-30T17:42:34Z by **Amy Wu**
**chore: Migrate from Websocekt to OkHttp WebSockets for reducing the risk on OSS dependencies**

```text
PiperOrigin-RevId: 956612409
```

### `d8d06134` - 2026-07-29T23:08:17Z by **Amy Wu**
**feat: Support GoogleMaps Tool grounding_types places and routing**

```text
PiperOrigin-RevId: 956140187
```

### `9fe2a0d5` - 2026-07-29T20:22:45Z by **Ayush Agrawal**
**chore: internal change**

```text
PiperOrigin-RevId: 956054191
```

### `f4fadad8` - 2026-07-29T19:03:15Z by **Amy Wu**
**docs: Communicate on upcoming updates in the next major version**

```text
PiperOrigin-RevId: 956013944
```

### `11b6a9a6` - 2026-07-29T18:53:15Z by **release-please[bot]**
**chore(main): release 1.65.0-SNAPSHOT (#1143)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `062231a4` - 2026-07-29T18:50:17Z by **release-please[bot]**
**chore(main): release 1.64.0 (#1134)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `add5145a` - 2026-07-29T18:46:33Z by **Sara Robinson**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 956004325
```

### `b0712f63` - 2026-07-28T22:56:54Z by **Google Team Member**
**feat: Add flat `language_codes` field to `AudioTranscriptionConfig`.**

```text
PiperOrigin-RevId: 955519477
```

### `9d9a1dfa` - 2026-07-27T18:36:12Z by **Ayush Agrawal**
**chore: internal change**

```text
PiperOrigin-RevId: 954741507
```

### `f2697cbd` - 2026-07-27T18:00:00Z by **Ayush Agrawal**
**chore: internal**

```text
PiperOrigin-RevId: 954720709
```

### `19c39fc2` - 2026-07-27T17:32:55Z by **Wanlin Du**
**feat: [GenerateContentConfig] Add GenerationConfig.audio_transcription_config and Part.audio_transcription.**

```text
PiperOrigin-RevId: 954705023
```

### `f7b6408f` - 2026-07-24T23:25:24Z by **Matthew Tang**
**feat: Allow api key + proj/location for enterprise mode**

```text
PiperOrigin-RevId: 953605611
```

### `547cc5f6` - 2026-07-22T19:43:47Z by **release-please[bot]**
**chore(main): release 1.64.0-SNAPSHOT (#1128)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `b835576f` - 2026-07-22T19:41:12Z by **release-please[bot]**
**chore(main): release 1.63.0 (#1116)**

```text
* chore(main): release 1.63.0

* Update CHANGELOG.md

---------

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
Co-authored-by: Sara Robinson <sararob@users.noreply.github.com>
```

### `08f03888` - 2026-07-22T19:24:21Z by **Sara Robinson**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 952265555
```

### `fadd4ce9` - 2026-07-21T21:20:38Z by **Amy Wu**
**fix: add deprecation warnings to Imagen generate_images, edit_images, generate_videos (if using prompt/text/image args), LiveConnectConfig.GenerationConfig which will be removed in the next major version**

```text
PiperOrigin-RevId: 951696435
```

### `701d0706` - 2026-07-17T05:28:56Z by **Google Team Member**
**feat: A new field `custom_vocabulary` is added to message `.google.cloud.aiplatform.v1beta1.BidiGenerateContentSetup`**

```text
deprecate: An existing field `adaptation_phrases` is deprecated in message `.google.cloud.aiplatform.v1beta1.BidiGenerateContentSetup`
PiperOrigin-RevId: 949367940
```

### `e42c1f05` - 2026-07-16T17:25:23Z by **release-please[bot]**
**chore(main): release 1.63.0-SNAPSHOT (#1115)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `d643f9ef` - 2026-07-16T17:22:58Z by **release-please[bot]**
**chore(main): release 1.62.0 (#1108)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `8c00a95c` - 2026-07-16T17:09:39Z by **Wanlin Du**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 949035408
```

### `d105c2a6` - 2026-07-15T00:45:56Z by **Mark Daoust**
**feat: Add history config.**

```text
fixes: https://github.com/googleapis/js-genai/issues/1520
PiperOrigin-RevId: 948002818
```

### `4893b4a6` - 2026-07-11T20:42:44Z by **Ayush Agrawal**
**feat: Populate per-modality prompt token count in embedding responses for gemini-embedding-2**

```text
PiperOrigin-RevId: 946297224
```

### `5ad990b8` - 2026-07-09T18:34:27Z by **release-please[bot]**
**chore(main): release 1.62.0-SNAPSHOT (#1105)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `866368fd` - 2026-07-09T18:32:10Z by **release-please[bot]**
**chore(main): release 1.61.0 (#1100)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `b8d78a97` - 2026-07-09T18:06:44Z by **Wanlin Du**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 945213996
```

### `939b7e47` - 2026-07-08T20:08:46Z by **Matthew Tang**
**chore: Add multiple approval check for major releases**

```text
PiperOrigin-RevId: 944658925
```

### `abcf4bb5` - 2026-07-08T16:36:47Z by **Mark Daoust**
**feat: voice consent signature types across all SDK languages.**

```text
Most languages capture the "setup complete" message as a property on the session object. Golang returns the setup complete to the user as the first message. So there's no need to capture it, and that would be a breaking change.

PiperOrigin-RevId: 944545654
```

### `e8471bfa` - 2026-07-06T23:01:57Z by **Jaycee Li**
**feat: Add Tool.exa_ai_search for Gemini Enterprise API**

```text
feat: Add response_format and Translation_config in GenerationConfig

PiperOrigin-RevId: 943542571
```

### `631f4e02` - 2026-06-29T18:18:01Z by **Matthew Tang**
**chore: Enable stale bot for external user pull requests**

```text
PiperOrigin-RevId: 939932459
```

### `563ff2e3` - 2026-06-26T21:35:34Z by **Google Team Member**
**chore: Remove the deprecated ApiException.throwFromResponse method**

```text
PiperOrigin-RevId: 938776122
```

### `a3ea75cb` - 2026-06-24T01:08:44Z by **release-please[bot]**
**chore(main): release 1.61.0-SNAPSHOT (#1090)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `f223a4f0` - 2026-06-24T01:06:43Z by **release-please[bot]**
**chore(main): release 1.60.0 (#1086)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `4885a1ec` - 2026-06-24T01:05:34Z by **Jaycee Li**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 937003236
```

### `15122bf2` - 2026-06-24T00:57:51Z by **Jaycee Li**
**chore: Disable ComputerUse.disabled_safety_policies in Gemini Enterprise API**

```text
PiperOrigin-RevId: 936999938
```

### `d99c37a2` - 2026-06-23T18:29:46Z by **Mark Daoust**
**feat: Add ComputerUse.disabled_safety_policies**

```text
PiperOrigin-RevId: 936791901
```

### `88f6e069` - 2026-06-22T19:16:29Z by **Ayush Agrawal**
**docs: fix typos across docstrings**

```text
PiperOrigin-RevId: 936186565
```

### `63dd3c89` - 2026-06-22T18:02:16Z by **Matthew Tang**
**chore: Upgrade stalebot action to use v10 (due to Node20 deprecation)**

```text
PiperOrigin-RevId: 936146162
```

### `e988339f` - 2026-06-18T19:31:00Z by **Jaycee Li**
**chore: Remove internal script**

```text
PiperOrigin-RevId: 934494960
```

### `fd3713ba` - 2026-06-17T22:51:43Z by **Jaycee Li**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 933967893
```

### `44974ddb` - 2026-06-17T21:56:26Z by **release-please[bot]**
**chore(main): release 1.60.0-SNAPSHOT (#1082)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `7bdfda57` - 2026-06-17T21:55:19Z by **release-please[bot]**
**chore(main): release 1.59.0 (#1070)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `8d98ba45` - 2026-06-17T18:33:33Z by **Matthew Tang**
**chore: Fix google-contributor-stale workflow for GenAI SDKs**

```text
PiperOrigin-RevId: 933836369
```

### `3d5a51be` - 2026-06-16T22:02:04Z by **Jaycee Li**
**feat: Add LanguageAuto, LanguageHints, and adaptationPhrases to AudioTranscriptionConfig**

```text
feat: Add interimInputTranscription to LiveServerContent
feat: Add audioOffset to VoiceActivity

PiperOrigin-RevId: 933317632
```

### `ef1fa868` - 2026-06-12T18:15:19Z by **Jaycee Li**
**docs: Update to latest Gemini models in the examples**

```text
PiperOrigin-RevId: 931241234
```

### `11ed1a2c` - 2026-06-12T17:30:44Z by **Matthew Tang**
**chore: Add GH workflow for stale google-contributor PRs**

```text
PiperOrigin-RevId: 931218389
```

### `a74c80cb` - 2026-06-12T16:59:49Z by **Jaycee Li**
**chore: clean up pom file**

```text
PiperOrigin-RevId: 931203227
```

### `fb2a9b48` - 2026-06-12T00:06:33Z by **Yvonne Yu**
**docs: announce Automatic Function Calling (AFC) upcoming breaking change warning**

```text
PiperOrigin-RevId: 930817001
```

### `b2e80246` - 2026-06-11T21:21:43Z by **Amy Wu**
**docs: Clarify Live API START/END_SENSITIVITY_HIGH/LOW defaults are different in Gemini Live and Gemini Enterprise Agent Platform Live API**

```text
Fixes #2555

PiperOrigin-RevId: 930735639
```

### `c748b7c7` - 2026-06-10T22:56:29Z by **release-please[bot]**
**chore(main): release 1.59.0-SNAPSHOT (#1069)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `92ce3fc3` - 2026-06-10T22:55:23Z by **release-please[bot]**
**chore(main): release 1.58.0 (#1063)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `5f9180a0` - 2026-06-10T22:17:47Z by **Jaycee Li**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 930106740
```

### `a6913fa9` - 2026-06-10T19:00:37Z by **Jaycee Li**
**feat: Add custom OkHttpClient support in ClientOptions**

```text
PiperOrigin-RevId: 929993789
```

### `d0655970` - 2026-06-08T20:02:45Z by **Jeff Scudder**
**feat: Improve performance of local tokenizer**

```text
PiperOrigin-RevId: 928726559
```

### `df1288b4` - 2026-06-04T17:51:26Z by **Jaycee Li**
**feat: Add ServiceTier to UsageMetadata**

```text
PiperOrigin-RevId: 926773736
```

### `54da8a48` - 2026-06-04T13:48:34Z by **release-please[bot]**
**chore(main): release 1.58.0-SNAPSHOT (#1062)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `08b518d9` - 2026-06-04T00:40:01Z by **release-please[bot]**
**chore(main): release 1.57.0 (#1058)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `cb74a8d7` - 2026-06-04T00:38:31Z by **Ben Kazemi**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 926367124
```

### `05a7a3ac` - 2026-06-03T20:59:04Z by **Google Team Member**
**feat: Support ReinforcementTuning in GenAI SDK including ValidateReward API method.**

```text
PiperOrigin-RevId: 926249899
```

### `0d7fcfac` - 2026-06-03T19:29:52Z by **Mark Daoust**
**feat: Add transcription language code.**

```text
PiperOrigin-RevId: 926195930
```

### `c630c084` - 2026-06-03T17:25:01Z by **Google Team Member**
**chore: deprecate Google Maps grounding widget API fields**

```text
docs: A comment for field `enable_widget` in message `GoogleMaps` is changed
docs: A comment for field `google_maps_widget_context_token` in message `GroundingMetadata` is changed
PiperOrigin-RevId: 926121877
```

### `ed7efcff` - 2026-06-02T19:24:00Z by **Mark Daoust**
**feat: Add TranslationConfig for live translation.**

```text
PiperOrigin-RevId: 925512170
```

### `0b20c552` - 2026-06-02T15:14:30Z by **Sara Robinson**
**feat: Add Agent Platform MCP support to async generate_content**

```text
PiperOrigin-RevId: 925359496
```

### `29724c1c` - 2026-05-29T20:30:32Z by **Jaycee Li**
**chore: Internal cleanup**

```text
PiperOrigin-RevId: 923575462
```

### `63191733` - 2026-05-28T23:00:02Z by **release-please[bot]**
**chore(main): release 1.57.0-SNAPSHOT (#1054)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `19fb4ce5` - 2026-05-28T22:57:29Z by **release-please[bot]**
**chore(main): release 1.56.0 (#1047)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `eced1f86` - 2026-05-28T22:53:32Z by **Ben Kazemi**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 923022880
```

### `94671dfe` - 2026-05-27T22:44:58Z by **Mark Daoust**
**feat: additional computer_use field support for vertex.**

```text
PiperOrigin-RevId: 922388134
```

### `bf99a921` - 2026-05-22T20:17:43Z by **Jaycee Li**
**chore: Internal cleanup**

```text
PiperOrigin-RevId: 919827744
```

### `c0248fb0` - 2026-05-22T18:56:02Z by **Ayush Agrawal**
**feat: Support Reinforcement Tuning in GenAI SDK**

```text
PiperOrigin-RevId: 919788531
```

### `8d2a8926` - 2026-05-22T01:12:45Z by **release-please[bot]**
**chore(main): release 1.56.0-SNAPSHOT (#1045)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `4dff18a4` - 2026-05-22T01:10:00Z by **release-please[bot]**
**chore(main): release 1.55.0 (#1041)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `1a496a72` - 2026-05-21T23:15:49Z by **Yvonne Yu**
**feat: add `enable_prompt_injection_detection` for Computer Use feature for the Gemini API.**

```text
PiperOrigin-RevId: 919308344
```

### `d4b0867d` - 2026-05-21T05:00:25Z by **Amy Wu**
**feat: add new fields**

```text
PiperOrigin-RevId: 918823690
```

### `e59c8cc6` - 2026-05-20T21:01:56Z by **Yvonne Yu**
**chore: update versions to main pom.xml and ApiClient**

```text
PiperOrigin-RevId: 918640244
```

### `439bdd77` - 2026-05-20T20:34:10Z by **release-please[bot]**
**Copybara import of the project:**

```text
--
8d16feb108e362e05f2236d5083099e86ef0c831 by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 1.54.0 (#989)

* chore(main): release 1.54.0

* Update CHANGELOG.md

---------

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
Co-authored-by: Jaycee Li <102714969+jaycee-li@users.noreply.github.com>
--
af7fdc94d11fa3db83e067ce39a344ff75e76420 by release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>:

chore(main): release 1.55.0-SNAPSHOT

COPYBARA_INTEGRATE_REVIEW=https://github.com/googleapis/java-genai/pull/1039 from googleapis:release-please--branches--main af7fdc94d11fa3db83e067ce39a344ff75e76420
PiperOrigin-RevId: 918624898
```

### `4c01a919` - 2026-05-20T20:08:06Z by **release-please[bot]**
**chore(main): release 1.55.0-SNAPSHOT (#1039)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `8d16feb1` - 2026-05-20T19:59:12Z by **release-please[bot]**
**chore(main): release 1.54.0 (#989)**

```text
* chore(main): release 1.54.0

* Update CHANGELOG.md

---------

Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
Co-authored-by: Jaycee Li <102714969+jaycee-li@users.noreply.github.com>
```

### `1409a8a2` - 2026-05-20T19:29:41Z by **Jaycee Li**
**chore: Fix Javadoc generation**

```text
PiperOrigin-RevId: 918591840
```

### `5f70d375` - 2026-05-20T18:01:20Z by **Jaycee Li**
**chore: update comment in BatchJobOutputInfo to unblock javadoc generation**

```text
PiperOrigin-RevId: 918541805
```

### `1b10e143` - 2026-05-19T21:39:12Z by **Jaycee Li**
**chore: Fix javadoc generation**

```text
PiperOrigin-RevId: 918035658
```

### `c010c2e4` - 2026-05-19T18:38:18Z by **Jaycee Li**
**chore: Remove internal file**

```text
PiperOrigin-RevId: 917942225
```

### `beb39f79` - 2026-05-19T18:37:58Z by **Jaycee Li**
**docs: Update the README**

```text
PiperOrigin-RevId: 917942076
```

### `1cccf591` - 2026-05-19T18:27:36Z by **Ayush Agrawal**
**chore: internal change**

```text
PiperOrigin-RevId: 917936759
```

### `400776d1` - 2026-05-14T23:20:43Z by **Jaycee Li**
**fix: request URL is incorrectly rewritten when baseUrl is configured as a proxy address**

```text
PiperOrigin-RevId: 915672634
```

### `0849b863` - 2026-05-14T22:49:52Z by **Jaycee Li**
**fix: Missing jackson-module-kotlin in classpath**

```text
PiperOrigin-RevId: 915657616
```

### `c9464b5f` - 2026-05-14T17:26:57Z by **Jaycee Li**
**fix: request level timeout is ignored in favor of client level timeout**

```text
PiperOrigin-RevId: 915496436
```

### `f0a92dd5` - 2026-05-14T16:04:55Z by **Mark Daoust**
**chore: Rollback interactions support**

```text
We don't have a clear path to support this implementation going forward.

PiperOrigin-RevId: 915458827
```

### `c8b0853c` - 2026-05-14T15:43:27Z by **Mark Daoust**
**chore: Rollback docs support for interactions.**

```text
PiperOrigin-RevId: 915450178
```

### `6d7f39e4` - 2026-05-13T18:52:11Z by **Ivan Lopez Hernandez**
**chore: Cleanup**

```text
PiperOrigin-RevId: 914978706
```

### `70254f4e` - 2026-05-13T17:35:27Z by **Matthew Tang**
**chore: Update java-genai header merging logic to handle vertex-genai-modules case**

```text
PiperOrigin-RevId: 914939877
```

### `8f82c6e0` - 2026-05-12T22:58:11Z by **Amy Wu**
**feat: support speech to speech translation in Gemini Live**

```text
PiperOrigin-RevId: 914523879
```

### `c429c2b1` - 2026-05-12T22:32:04Z by **Jaycee Li**
**feat: Add more details to the ApiResponse error message**

```text
PiperOrigin-RevId: 914510548
```

### `6fa4262a` - 2026-05-12T21:28:40Z by **Ivan Lopez Hernandez**
**feat: Added missing FunctionCallResultDelta type and `arguments` field to the ArgumentDelta type**

```text
PiperOrigin-RevId: 914479686
```

### `0b678281` - 2026-05-12T18:38:38Z by **Jeff Scudder**
**chore: update error messages to clarify which APIs support a feature.**

```text
PiperOrigin-RevId: 914394015
```

### `642ad10e` - 2026-05-12T05:16:02Z by **Mark Daoust**
**fix: Steps is not optional**

```text
PiperOrigin-RevId: 914062002
```

### `2d949604` - 2026-05-12T03:43:26Z by **Annie Luc**
**chore: Remove `partial_arguments` from `ArgumentsDelta`.**

```text
PiperOrigin-RevId: 914030846
```

### `67875e66` - 2026-05-12T01:59:59Z by **Ivan Lopez Hernandez**
**feat: Introduce Server Side tools deltas**

```text
PiperOrigin-RevId: 913995290
```

### `28035855` - 2026-05-12T00:27:09Z by **Annie Luc**
**feat: Add gemini-3.1-flash-lite to model options**

```text
PiperOrigin-RevId: 913962872
```

### `c94e3711` - 2026-05-11T23:00:20Z by **Google Team Member**
**feat: Add parameters to video response_format.**

```text
PiperOrigin-RevId: 913926428
```

### `0d1cc9c3` - 2026-05-11T17:51:05Z by **Amy Wu**
**feat: support Blocking FunctionCall in Live API in AgentPlatform (Vertex)**

```text
PiperOrigin-RevId: 913778808
```

### `bf838abb` - 2026-05-09T00:02:13Z by **Google Team Member**
**fix: Update response_format field names to snake_case.**

```text
PiperOrigin-RevId: 912761731
```

### `1e1f20c9` - 2026-05-08T00:44:30Z by **Mark Daoust**
**chore: refresh**

```text
PiperOrigin-RevId: 912244263
```

### `76cb3654` - 2026-05-07T19:36:49Z by **Mark Daoust**
**docs: Add javadoc for interactions.{services,models,errors}, switch to `mvn dokka:dokka`.**

```text
1. Created packages.md and updated the pom.xml to point to it - This allows Dokka to correctly populate the "Description" column on the main landing page table, which was previously empty for many packages.
2. Marked packages as experimental
   - Added bold EXPERIMENTAL: tags to the descriptions of all interactions packages in packages.md.
3. Updated Documentation Workflows
   - .github/workflows/publish-javadoc.yml - chang the command from `mvn dokka:javadoc` to `mvn dokka:dokka`. This switches the public documentation website to Dokka's native HTML format, which correctly handles Markdown and mixed Java/Kotlin sources.
   - Moved examples-and-javadoc.yml to pre-release tests, and use `run mvn -B -ntp package -DskipTests=true`. this is more inline with how we run releases.

PiperOrigin-RevId: 912100284
```

### `1d821d07` - 2026-05-07T17:52:39Z by **Mark Daoust**
**chore: remove experimental tags.**

```text
PiperOrigin-RevId: 912045382
```

### `711a503d` - 2026-05-07T06:29:18Z by **Amir Hardon**
**feat!: Rename SSE events to interaction.created and interaction.completed**

```text
PiperOrigin-RevId: 911764494
```

### `52580d00` - 2026-05-07T01:20:46Z by **Wanlin Du**
**chore: Remove legacy streaming event types from InteractionSseEvent.**

```text
PiperOrigin-RevId: 911659249
```

### `bd0e73a0` - 2026-05-06T23:55:11Z by **Mark Daoust**
**chore: steps**

```text
PiperOrigin-RevId: 911624687
```

### `131c2103` - 2026-05-06T16:10:37Z by **Google Team Member**
**fix: Disambiguate responseFormat call in Java example**

```text
PiperOrigin-RevId: 911373299
```

### `31e8d74f` - 2026-05-06T00:37:51Z by **Google Team Member**
**feat: Deprecate legacy response_format and publish new polymorphic field.**

```text
PiperOrigin-RevId: 911008453
```

### `9b9d1643` - 2026-05-05T22:17:24Z by **Wanlin Du**
**feat: add steps for interactions**

```text
PiperOrigin-RevId: 910942141
```

### `fd198642` - 2026-05-05T00:41:30Z by **release-please[bot]**
**chore(main): release 1.54.0-SNAPSHOT (#986)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `28d25c9c` - 2026-05-05T00:19:24Z by **release-please[bot]**
**chore(main): release 1.53.0 (#983)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `1054e48f` - 2026-05-05T00:13:05Z by **Amy Wu**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 910327914
```

### `aaf0c40d` - 2026-05-04T22:43:27Z by **Mark Daoust**
**feat: Multimodal file search**

```text
Add embeddingModel for create file searech store
Add mediaID  to GroundingChunkRetrievedContext
Add file_search_stores.downloadMedia

PiperOrigin-RevId: 910284088
```

### `b12cd299` - 2026-05-04T05:51:32Z by **Mark Daoust**
**feat: [Python] Multimodal file search**

```text
Add embeddingModel for create file searech store
Add mediaID  to GroundingChunkRetrievedContext
Add file_search_stores.downloadMedia

PiperOrigin-RevId: 909810388
```

### `a8250503` - 2026-04-30T14:14:01Z by **release-please[bot]**
**chore(main): release 1.53.0-SNAPSHOT (#981)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `3f98d714` - 2026-04-30T14:07:19Z by **release-please[bot]**
**chore(main): release 1.52.0 (#957)**

```text
Co-authored-by: release-please[bot] <55107282+release-please[bot]@users.noreply.github.com>
```

### `880feb0e` - 2026-04-30T02:52:23Z by **Amy Wu**
**chore: Update native-image configuration.**

```text
PiperOrigin-RevId: 907907299
```

### `85737756` - 2026-04-29T21:57:43Z by **Wanlin Du**
**chore: add the deprecation marker back**

```text
PiperOrigin-RevId: 907793348
```

### `ba3393c2` - 2026-04-29T16:27:45Z by **Mark Daoust**
**chore: Add page number**

```text
PiperOrigin-RevId: 907629177
```

### `bc2f815b` - 2026-04-28T23:37:34Z by **Google Team Member**
**feat(interaction-api): Add grounding tool usage breakdown to Interaction Usage.**

```text
PiperOrigin-RevId: 907241831
```

### `640419d3` - 2026-04-28T01:57:21Z by **Amir Hardon**
**No public description**

```text
PiperOrigin-RevId: 906666964
```

### `e089fcb3` - 2026-04-24T18:37:11Z by **Matthew Tang**
**feat: Add ImageResizeMode for GenerateVideos**

```text
PiperOrigin-RevId: 905140128
```

### `d762b6e2` - 2026-04-24T17:48:11Z by **Google Team Member**
**feat: Replace the more ambiguous rate field with sample_rate.**

```text
PiperOrigin-RevId: 905114354
```

### `e337ba96` - 2026-04-24T11:13:43Z by **Christian Leopoldseder**
**feat: Add `output_info` to `BatchJob`**

```text
PiperOrigin-RevId: 904943094
```

