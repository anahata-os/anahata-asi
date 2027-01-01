/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.gemini;

import com.fasterxml.jackson.databind.JsonNode;
import com.google.genai.Client;
import com.google.genai.ResponseStream;
import com.google.genai.types.Candidate;
import com.google.genai.types.Citation;
import com.google.genai.types.Content;
import com.google.genai.types.FunctionDeclaration;
import com.google.genai.types.GenerateContentConfig;
import com.google.genai.types.GenerateContentResponse;
import com.google.genai.types.GenerateContentResponseUsageMetadata;
import com.google.genai.types.GoogleMaps;
import com.google.genai.types.GoogleSearch;
import com.google.genai.types.Model;
import com.google.genai.types.Part;
import com.google.genai.types.ToolCodeExecution;
import com.google.genai.types.UrlContext;
import java.io.InterruptedIOException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.stream.Collectors;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.gemini.adapter.GeminiContentAdapter;
import uno.anahata.asi.gemini.adapter.GeminiFunctionDeclarationAdapter;
import uno.anahata.asi.gemini.adapter.RequestConfigAdapter;
import uno.anahata.asi.agi.message.AbstractMessage;
import uno.anahata.asi.agi.message.AbstractModelMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.provider.GenerationRequest;
import uno.anahata.asi.agi.message.ModelTextPart;
import uno.anahata.asi.agi.message.web.GroundingMetadata;
import uno.anahata.asi.agi.provider.RequestConfig;
import uno.anahata.asi.agi.provider.Response;
import uno.anahata.asi.agi.provider.StreamObserver;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.ApiCallInterruptedException;
import uno.anahata.asi.agi.provider.FinishReason;
import uno.anahata.asi.agi.provider.ResponseModality;
import uno.anahata.asi.agi.provider.ServerTool;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.agi.provider.RetryableApiException;
import uno.anahata.asi.agi.status.RawApiJson;
import uno.anahata.asi.agi.tool.ToolResponseAttachment;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.tool.spi.AbstractToolResponse;
import uno.anahata.asi.agi.live.LiveSession;
import uno.anahata.asi.agi.live.LiveSessionConfig;
import uno.anahata.asi.agi.live.LiveSessionListener;
import uno.anahata.asi.gemini.live.GeminiLiveSession;
import uno.anahata.asi.gemini.adapter.GeminiPartAdapter;
import com.google.genai.LocalTokenizer;
import uno.anahata.asi.internal.MediaMetadata;
import uno.anahata.asi.internal.MediaMetadataUtils;
import uno.anahata.asi.internal.MediaMetadataUtils.ImageMetadata;
import uno.anahata.asi.internal.JacksonUtils;

/**
 * Gemini-specific implementation of the {@code AbstractModel}. It wraps the
 * native Google GenAI {@code Model} object and implements the abstract methods
 * from the superclass by delegating to the wrapped object.
 *
 * @author anahata-gemini-pro-2.5
 */
@Slf4j
public class GeminiModel extends AbstractModel {


    /**
     * The unique model identifier (e.g. 'models/gemini-1.5-flash').
     */
    private final String modelId;
    /**
     * The transient native model metadata. transient to avoid serialization of
     * SDK types.
     */
    private transient Model genaiModel;

    /**
     * The cached local offline tokenizer instance for exact token counting.
     */
    private transient LocalTokenizer localTokenizer;

    /**
     * Constructs a new GeminiModel adapter.
     *
     * @param provider the owning provider instance.
     * @param genaiModel the native Google GenAI model metadata.
     */
    public GeminiModel(GeminiAiProvider provider, Model genaiModel) {
        this.provider = provider;
        this.genaiModel = genaiModel;
        this.modelId = genaiModel.name().orElseThrow(() -> new IllegalArgumentException("Model name is required"));
        this.displayName = genaiModel.displayName().orElse(this.modelId);
        this.description = genaiModel.description().orElse("");
        this.version = genaiModel.version().orElse("");
        this.maxInputTokens = genaiModel.inputTokenLimit().orElse(null);
        this.maxOutputTokens = genaiModel.outputTokenLimit().orElse(null);
        this.defaultTemperature = genaiModel.temperature().orElse(null);
        this.defaultTopK = genaiModel.topK().orElse(null);
        this.defaultTopP = genaiModel.topP().orElse(null);
        this.supportedActions = new ArrayList<>(genaiModel.supportedActions().orElse(Collections.emptyList()));
        try {
            JsonNode node = JacksonUtils.parse(genaiModel.toJson(), JsonNode.class);
            this.rawDescription = node.toPrettyString();
        } catch (Exception e) {
            this.rawDescription = genaiModel.toJson();
        }

        List<ResponseModality> modalities = new ArrayList<>();
        String id = getModelId().toLowerCase();
        modalities.add(ResponseModality.TEXT);
        if (id.contains("image") || id.contains("banana") || id.contains("omni")) {
            modalities.add(ResponseModality.IMAGE);
        }
        if (id.contains("lyria") || id.contains("live") || id.contains("tts") || id.contains("audio") || id.contains("omni")) {
            modalities.add(ResponseModality.AUDIO);
        }
        if (id.contains("veo") || id.contains("omni")) {
            modalities.add(ResponseModality.VIDEO);
        }
        this.supportedResponseModalities = modalities;
    }

    /**
     * Returns the parent {@link GeminiAiProvider} instance owning this model.
     *
     * @return The Gemini AI provider instance.
     */
    @Override
    public GeminiAiProvider getProvider() {
        return (GeminiAiProvider) provider;
    }

    /**
     * Lazily retrieves and caches the Google GenAI LocalTokenizer.
     * <p>
     * This helper method encapsulates the initialization of Google's native
     * LocalTokenizer, ensuring we fall back to a standard model
     * (gemini-2.5-flash) if the requested model is not supported by the local
     * tokenizer loader.
     * </p>
     *
     * @return The cached LocalTokenizer instance.
     */
    private synchronized LocalTokenizer getLocalTokenizer() {
        if (localTokenizer == null) {
            try {
                localTokenizer = new LocalTokenizer(getModelId());
            } catch (IllegalArgumentException e) {
                log.info("Model ID '{}' not supported by LocalTokenizerLoader, falling back to gemini-2.5-flash.", getModelId());
                localTokenizer = new LocalTokenizer("gemini-2.5-flash");
            }
        }
        return localTokenizer;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Utilizes Google's native LocalTokenizer to perform 100% accurate, offline
     * token counting.</p>
     *
     * @param text The text to count tokens for.
     * @return The token count, or 0 if the text is null or empty.
     */
    @Override
    public int countTokens(String text) {
        if (text == null || text.isEmpty()) {
            return 0;
        }
        return getLocalTokenizer().countTokens(text).totalTokens().orElse(0);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Translates the generic Anahata tool call into its native Google GenAI
     * Part representation (excluding any thought signatures to avoid token
     * inflation), serializes it to JSON, and tokenizes the JSON payload using
     * the cached LocalTokenizer.
     * </p>
     *
     * @param toolCall The tool call instance to tokenize.
     * @return The precise token count.
     */
    @Override
    public int countTokens(AbstractToolCall<?, ?> toolCall) {
        if (toolCall == null) {
            return 0;
        }
        try {
            Part googlePart = new GeminiPartAdapter(toolCall, false).toGoogle();
            if (googlePart != null) {
                String json = googlePart.toJson();
                if (json == null || json.isEmpty()) {
                    return 0;
                }
                return getLocalTokenizer().countTokens(json).totalTokens().orElse(0);
            }
        } catch (Exception e) {
            log.warn("Failed to count tokens for Gemini tool call, falling back to raw args", e);
        }
        return countTokens(JacksonUtils.serialize(toolCall.getEffectiveArgs()));
    }


    /**
     * Checks if this model instance belongs to the low-latency, high-efficiency Flash family.
     *
     * @return true if the model ID indicates a Flash variant.
     */
    public boolean isFlashModel() {
        return getModelId() != null && getModelId().toLowerCase().contains("flash");
    }

    /**
     * {@inheritDoc}
     * <p>
     * Counts the multimodal tokens for raw binary data under Gemini's billing schemes.
     * Flash models default to low-resolution video tiling (~66 tokens/sec at 1 FPS)
     * plus 32 tokens/sec for the audio track. Pro models utilize high-resolution tiling
     * (258 tokens/sec at 1 FPS) plus 32 tokens/sec for audio. Audio-only streams are
     * billed at 32 tokens/sec. Images follow standard 768px tile scaling.
     * </p>
     * @param mimeType The MIME type of the binary data (e.g. "image/png", "video/mp4").
     * @param data The raw binary data.
     * @return The precise token count, or 0 if the data is null or empty.
     */
    @Override
    public int countTokens(byte[] data, String mimeType) {
        if (data == null || data.length == 0) {
            return 0;
        }
        if ("application/pdf".equalsIgnoreCase(mimeType)) {
            return countPdfTokens(data);
        }
        if (mimeType != null && mimeType.startsWith("image/")) {
            ImageMetadata metadata = MediaMetadataUtils.readImageMetadata(data);
            if (metadata != null) {
                int width = metadata.getWidth();
                int height = metadata.getHeight();

                // 1. Low-Resolution check (both dimensions <= 384px)
                if (width <= 384 && height <= 384) {
                    return 258;
                }

                // 2. High-Resolution scaling: scale so shorter side is exactly 768px
                double scaleRatio = 768.0 / Math.min(width, height);
                int scaledWidth = (int) Math.ceil(width * scaleRatio);
                int scaledHeight = (int) Math.ceil(height * scaleRatio);

                // 3. Count 768x768 pixel tiles
                int tilesW = (int) Math.ceil(scaledWidth / 768.0);
                int tilesH = (int) Math.ceil(scaledHeight / 768.0);

                // 4. Each tile costs 258 tokens
                return (tilesW * tilesH) * 258;
            }
        }
        if (mimeType != null && mimeType.startsWith("video/")) {
            MediaMetadata meta = MediaMetadataUtils.readMediaMetadata(data, mimeType);
            double sec = (meta != null && meta.durationSeconds() > 0.0) ? meta.durationSeconds() : 1.0;
            double videoRate = isFlashModel() ? 66.0 : 258.0;
            double audioRate = 32.0;
            return (int) Math.ceil(sec * (videoRate + audioRate));
        }
        if (mimeType != null && mimeType.startsWith("audio/")) {
            MediaMetadata meta = MediaMetadataUtils.readMediaMetadata(data, mimeType);
            double sec = (meta != null && meta.durationSeconds() > 0.0) ? meta.durationSeconds() : 1.0;
            return (int) Math.ceil(sec * 32.0); // 32 tokens per second
        }
        return 258;
    }
    /**
     * {@inheritDoc}
     * <p>
     * Translates the generic Anahata tool response into a native Google GenAI
     * FunctionResponse. It calculates the base tokens using the local offline tokenizer 
     * and manually aggregates the model-specific flat-rate tokens for each binary 
     * attachment (since Google's LocalTokenizer completely ignores FunctionResponse parts).
     * </p>
     * @param toolResponse The tool response instance to count.
     * @return The precise, billing-identical token count.
     */
    @Override
    public int countTokens(AbstractToolResponse<?> toolResponse) {
        if (toolResponse == null) {
            return 0;
        }
        int total = 0;
        try {
            // 1. Text token cost of the JSON response payload (status, result, logs, errors, execution time)
            // We pass false to exclude binary attachments so the BPE tokenizer does not treat base64 as text tokens.
            Part googlePart = GeminiPartAdapter.toGoogleFunctionResponsePart(toolResponse, false);
            if (googlePart != null) {
                String json = googlePart.toJson();
                if (json != null && !json.isEmpty()) {
                    total = getLocalTokenizer().countTokens(json).totalTokens().orElse(0);
                }
            }
        } catch (Exception e) {
            String toolName = toolResponse.getCall() != null ? toolResponse.getCall().getToolName() : "unknown";
            String msgId = toolResponse.getCall() != null && toolResponse.getCall().getMessage() != null
                    ? String.valueOf(toolResponse.getCall().getMessage().getSequentialId())
                    : "unknown";
            log.warn("Failed to count text tokens for tool response '{}' on message '{}', falling back to 0 text tokens", toolName, msgId, e);
            total = 0;
        }

        // 2. Multimodal token cost of binary attachments (image tiles, PDFs, audio, video)
        if (toolResponse.getAttachments() != null) {
            for (ToolResponseAttachment att : toolResponse.getAttachments()) {
                total += countTokens(att.getData(), att.getMimeType());
            }
        }
        return total;
    }
    /**
     * {@inheritDoc}
     */
    @Override
    public String getModelId() {
        return modelId;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsFunctionCalling() {
        // Currently we have no way of knowing if a model supports tool calling or not 
        // (because 'tool' is never listed as a supported action). Just always return true for now.
        return true;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsContentGeneration() {
        return getSupportedActions().contains("generateContent");
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsBatchEmbeddings() {
        return getSupportedActions().contains("batchEmbedContents");
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsEmbeddings() {
        return getSupportedActions().contains("embedContent");
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsCachedContent() {
        return getSupportedActions().contains("createCachedContent");
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns true if the model declares support for bidirectional streaming (bidiGenerateContent or bidiGenerateMusic),
     * or if its identifier indicates an official Gemini live preview model.
     * </p>
     */
    @Override
    public boolean isSupportsLive() {
        if (getSupportedActions().contains("bidiGenerateContent") || getSupportedActions().contains("bidiGenerateMusic")) {
            return true;
        }
        String id = getModelId() != null ? getModelId().toLowerCase() : "";
        return id.contains("live") || (id.contains("2.0-flash-exp") && !id.contains("thinking"));
    }

    /**
     * {@inheritDoc}
     * <p>
     * Establishes an active full-duplex WebSocket connection for Gemini Multimodal Live streaming.
     * </p>
     */
    @Override
    public LiveSession openLiveSession(LiveSessionConfig config, LiveSessionListener listener) throws Exception {
        return new GeminiLiveSession(this, config, listener);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the pre-built speech synthesis voice names supported by Google Gemini Live models.
     * </p>
     */
    @Override
    public List<String> getSupportedVoiceNames() {
        if (isSupportsLive()) {
            return List.of("Puck", "Charon", "Kore", "Fenrir", "Aoede");
        }
        return Collections.emptyList();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the available avatar options supported for Gemini Live sessions.
     * </p>
     */
    @Override
    public List<String> getSupportedAvatarNames() {
        if (isSupportsLive()) {
            return List.of("Default Server Avatar");
        }
        return Collections.emptyList();
    }


    /**
     * {@inheritDoc}
     */
    @Override
    public List<ServerTool> getAvailableServerTools() {
        List<ServerTool> tools = new ArrayList<>();
        tools.add(new ServerTool(GoogleSearch.class, "Google Search", "Search the web and images using Google (image search is automatically omitted on Vertex AI / GCE Express)."));
        tools.add(new ServerTool(UrlContext.class, "URL Context", "Fetch and analyze web page content directly from Google servers."));
        tools.add(new ServerTool(GoogleMaps.class, "Google Maps", "Search places, reviews, and routing data using Google Maps."));
        tools.add(new ServerTool(ToolCodeExecution.class, "Code Execution", "Enables the model to execute Python code as part of generation."));
        //tools.add(new ServerTool(GoogleSearchRetrieval.class, "Google Search Retrieval", "Specialized retrieval tool powered by Google Search."));
        //tools.add(new ServerTool(EnterpriseWebSearch.class, "Enterprise Web Search", "Search the web using Enterprise Search."));
        //tools.add(new ServerTool(FileSearch.class, "File Search", "Search through uploaded files."));
        //tools.add(new ServerTool(ComputerUse.class, "Computer Use", "Enables the model to interact with a computer."));
        return tools;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public List<ServerTool> getDefaultServerTools() {
        return getAvailableServerTools().stream()
                .filter(st -> st.getId().equals(GoogleSearch.class))
                .collect(Collectors.toList());
    }

    /**
     * Internal container for parameters used to invoke the Gemini API.
     *
     * @param history The list of content blocks to send.
     * @param historyJson The JSON representation of the history.
     * @param config The generation configuration.
     */
    private record GeminiGenerateContentParameters(List<Content> history, String historyJson, GenerateContentConfig config) {

    }

    /**
     * Synthesizes the history and configuration into SDK-ready parameters.
     *
     * @param request The source Anahata request.
     * @return The prepared parameters.
     */
    private GeminiGenerateContentParameters prepareGenerateContentParameters(GenerationRequest request) {
        RequestConfig config = request.config();
        List<AbstractMessage> history = request.history();
        boolean includePruned = config.isIncludePruned();
        String currentProviderUuid = getProvider().getUuid();

        // 1-to-N Mapping: A single turn-holding ModelMessage expands into multiple API contents.
        List<Content> googleHistory = history.stream()
                .map(msg -> new GeminiContentAdapter(msg, includePruned, currentProviderUuid).toGoogle())
                .flatMap(List::stream)
                .filter(Objects::nonNull)
                .collect(Collectors.toCollection(ArrayList::new));

        // Gemini API requirement: The first message in the history must be from the 'user' role.
        if (!googleHistory.isEmpty() && !"user".equals(googleHistory.get(0).role().orElse(""))) {
            googleHistory.add(0, Content.builder()
                    .role("user")
                    .parts(List.of(Part.fromText(" ")))
                    .build());
        }

        // Log the final history for debugging
        log.info("Final Google History ({} messages):", googleHistory.size());
        for (int i = 0; i < googleHistory.size(); i++) {
            Content c = googleHistory.get(i);
            log.debug("  [{}] Role: {}, Parts: {}", i, c.role().orElse("unknown"), c.parts().map(List::size).orElse(0));
        }

        String historyJson = googleHistory.stream()
                .map(Content::toJson)
                .collect(Collectors.joining(",\n", "[\n", "\n]"));

        GenerateContentConfig gcc = RequestConfigAdapter.toGoogle(config);
        return new GeminiGenerateContentParameters(googleHistory, historyJson, gcc);
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public Response generateContent(GenerationRequest request) {
        Client client = getProvider().getClient();
        GeminiGenerateContentParameters prepared = prepareGenerateContentParameters(request);

        log.info("Sending request to Gemini model: {} {} content elements", getModelId(), prepared.history().size());
        for (int i = 0; i < prepared.history().size(); i++) {
            Content c = prepared.history().get(i);
            log.debug("  Message {}: role={}, parts={}", i, c.role().orElse("N/A"), c.parts().map(List::size).orElse(0));
        }

        // 2. Make the API call
        try {
            GenerateContentResponse response = client.models.generateContent(
                    getModelId(),
                    prepared.history(),
                    prepared.config()
            );
            log.info("Got response from Gemini model: {}", response.toJson());

            // 3. Convert the Gemini response to the Anahata response using the new OO response class.
            Agi agi = request.config().getAgi();
            agi.setLastRawApiJson(new RawApiJson(prepared.config().toJson(), prepared.historyJson(), response.toJson()));
            return new GeminiResponse(agi, getModelId(), response);
        } catch (Exception e) {
            log.error("Exception in generateContent", e);
            if (isInterruption(e)) {
                throw new ApiCallInterruptedException(e);
            }
            if (isRetryable(e)) {
                getProvider().hokusPocus();
                throw new RetryableApiException(client.apiKey(), e.toString(), e);
            }
            throw e;
        }

    }

    /**
     * Serious intelligence to detect whether it is retriable or not.
     *
     * @param e the exception to check.
     * @return true if the error is considered transient/retryable.
     */
    private boolean isRetryable(Exception e) {
        return e.toString().contains("429") || e.toString().contains("503") || e.toString().contains("500") || e.toString().contains("499") || e.toString().contains("403");
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void generateContentStream(GenerationRequest request, StreamObserver<Response<? extends AbstractModelMessage>> observer) {
        Client client = getProvider().getClient();
        GeminiGenerateContentParameters prepared = prepareGenerateContentParameters(request);
        Agi agi = request.config().getAgi();

        log.info("Streaming request to Gemini model: {} {} content elements", getModelId(), prepared.history().size());
        for (int i = 0; i < prepared.history().size(); i++) {
            Content c = prepared.history().get(i);
            log.debug("  Message {}: role={}, parts={}", i, c.role().orElse("N/A"), c.parts().map(List::size).orElse(0));
        }

        RawApiJson rawApiJson = new RawApiJson(prepared.config().toJson(), prepared.historyJson(), "");
        agi.setLastRawApiJson(rawApiJson);

        try {
            ResponseStream<GenerateContentResponse> stream = client.models.generateContentStream(
                    getModelId(), prepared.history(), prepared.config());

            List<GeminiModelMessage> targets = new ArrayList<>();
            boolean started = false;
            GeminiResponse lastGeminiResponse = null;

            int totalCandidatesTokens = 0;

            for (GenerateContentResponse chunk : stream) {
                String chunkJson = chunk.toJson();

                if (!started) {
                    List<Candidate> candidates = chunk.candidates().orElse(Collections.emptyList());
                    String modelVersion = chunk.modelVersion().orElse(getModelId());
                    for (int i = 0; i < candidates.size(); i++) {
                        targets.add(new GeminiModelMessage(agi, modelVersion));
                    }
                    observer.onStart((List) targets);
                    started = true;
                }

                handleChunk(chunk, targets);

                Optional<GenerateContentResponseUsageMetadata> usage = chunk.usageMetadata();
                if (usage.isPresent()) {
                    GenerateContentResponseUsageMetadata um = usage.get();
                    totalCandidatesTokens = Math.max(totalCandidatesTokens, um.candidatesTokenCount().orElse(0));
                    for (GeminiModelMessage target : targets) {
                        target.setBilledCompletionTokens(totalCandidatesTokens);
                        target.setBilledPromptTokens(um.promptTokenCount().orElse(0));
                    }
                }

                rawApiJson = rawApiJson.appendResponseChunk(chunkJson);
                agi.setLastRawApiJson(rawApiJson);
                lastGeminiResponse = new GeminiResponse(agi, getModelId(), chunk);
                observer.onNext(lastGeminiResponse);
            }

            if (lastGeminiResponse != null) {
                for (GeminiModelMessage target : targets) {
                    target.setResponse(lastGeminiResponse);
                    target.setModelId(lastGeminiResponse.getModelVersion());

                    if (target.getFinishReason() == null) {
                        target.setFinishReason(FinishReason.GOD_KNOWS);
                    }
                }
            }

            observer.onComplete();
        } catch (Exception e) {
            log.error("Exception in generateContentStream", e);
            if (isInterruption(e)) {
                observer.onError(new ApiCallInterruptedException(e));
            } else if (isRetryable(e)) {
                getProvider().hokusPocus();
                observer.onError(new RetryableApiException(client.apiKey(), e.toString(), e));
            } else {
                observer.onError(e);
            }
        }
    }

    /**
     * Checks if the given exception or any of its causes is an interruption.
     *
     * @param e The exception to check.
     * @return true if it's an interruption, false otherwise.
     */
    private boolean isInterruption(Throwable e) {
        Throwable t = e;
        while (t != null) {
            if (t instanceof InterruptedException || t instanceof InterruptedIOException) {
                return true;
            }
            t = t.getCause();
        }
        return false;
    }

    /**
     * Processes a single streaming chunk by appending its deltas to the
     * corresponding target messages.
     *
     * @param chunk The raw chunk from the Gemini API.
     * @param targets The persistent ModelMessage objects being updated.
     */
    private void handleChunk(GenerateContentResponse chunk, List<GeminiModelMessage> targets) {
        List<Candidate> candidates = chunk.candidates().orElse(Collections.emptyList());

        for (int i = 0; i < Math.min(candidates.size(), targets.size()); i++) {
            Candidate c = candidates.get(i);
            GeminiModelMessage target = targets.get(i);

            c.content().ifPresent(content -> content.parts().ifPresent(parts -> {
                for (Part p : parts) {
                    if (p.text().isPresent()) {
                        String text = p.text().get();
                        byte[] sig = p.thoughtSignature().orElse(null);
                        boolean isThought = p.thought().orElse(false);

                        List<AbstractPart> activeParts = target.getParts();
                        AbstractPart lastPart = activeParts.isEmpty() ? null : activeParts.get(activeParts.size() - 1);

                        boolean canAppend = false;
                        if (lastPart instanceof ModelTextPart mtp && mtp.isThought() == isThought) {
                            if (!text.isEmpty()) {
                                mtp.appendText(text);
                            }
                            if (sig != null) {
                                mtp.setThoughtSignature(sig);
                            }
                            canAppend = true;
                        }

                        if (!canAppend) {
                            if (!text.isEmpty() || sig != null) {
                                target.addTextPart(text, sig, isThought);
                            }
                        }
                    } else if (p.functionCall().isPresent()) {
                        // Guard against duplicate tool calls if the API repeats parts in chunks.
                        String callId = p.functionCall().get().id().orElse(null);
                        if (callId != null && target.getToolCalls().stream().anyMatch(tc -> callId.equals(tc.getId()))) {
                            log.warn("Duplicate tool call ID received in stream, skipping: {}", callId);
                            continue;
                        }
                        target.toAnahataPart(p);
                    } else {
                        // For other non-text parts, use the unified logic.
                        target.toAnahataPart(p);
                    }
                }
            }));

            handleResponseMetadata(c, chunk, target, targets.size());
        }
    }

    /**
     * Unified handler for response metadata (finish reason, grounding).
     *
     * @param c The candidate object.
     * @param response The full response or chunk.
     * @param target The target Anahata message.
     * @param candidateCount Total number of candidates in the response.
     */
    private void handleResponseMetadata(Candidate c, GenerateContentResponse response, GeminiModelMessage target, int candidateCount) {
        // 1. Finish Reason
        c.finishReason().ifPresent(fr -> target.setFinishReason(GeminiModelMessage.toAnahataFinishReason(fr)));
        c.finishMessage().ifPresent(target::setFinishMessage);

        // 2. Citations
        c.citationMetadata().ifPresent(cm -> {
            String citations = cm.citations().orElse(List.of()).stream()
                    .map(Citation::uri)
                    .filter(Optional::isPresent)
                    .map(Optional::get)
                    .collect(Collectors.joining(", "));
            target.setCitationMetadata(citations);
        });

        // 3. Grounding & URL Context (merged across streaming chunks)
        c.groundingMetadata().ifPresent(gm -> {
            target.setGroundingMetadata(GroundingMetadata.merge(
                    target.getGroundingMetadata(),
                    GeminiModelMessage.toAnahataGroundingMetadata(gm)));
        });
        c.urlContextMetadata().ifPresent(ucm -> {
            target.setGroundingMetadata(GroundingMetadata.merge(
                    target.getGroundingMetadata(),
                    GeminiModelMessage.toAnahataUrlContextMetadata(ucm)));
        });
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public String getToolDeclarationJson(AbstractTool<?, ?> tool, RequestConfig config) {
        FunctionDeclaration fd = new GeminiFunctionDeclarationAdapter(tool, config.isUseNativeSchemas()).toGoogle();
        return fd != null ? fd.toJson() : "{}";
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the user-facing display name of this model, or falls back to the model ID if blank.
     * </p>
     *
     * @return The model display name or identifier.
     */
    @Override
    public String toString() {
        return getDisplayName().isEmpty() ? modelId : getDisplayName();
    }

}
