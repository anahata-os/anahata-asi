/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.gemini.live;

import com.google.genai.types.AudioTranscriptionConfig;
import com.google.genai.types.AvatarConfig;
import com.google.genai.types.Behavior;
import com.google.genai.types.Blob;
import com.google.genai.types.Content;
import com.google.genai.types.ContextWindowCompressionConfig;
import com.google.genai.types.CustomizedAvatar;
import com.google.genai.types.FunctionCall;
import com.google.genai.types.FunctionDeclaration;
import com.google.genai.types.FunctionResponse;
import com.google.genai.types.FunctionResponseScheduling;
import com.google.genai.types.GenerationConfig;
import com.google.genai.types.GoogleSearch;
import com.google.genai.types.LiveClientContent;
import com.google.genai.types.LiveClientContextUpdate;
import com.google.genai.types.LiveClientContextUpdateTools;
import com.google.genai.types.LiveClientMessage;
import com.google.genai.types.LiveClientRealtimeInput;
import com.google.genai.types.LiveClientSetup;
import com.google.genai.types.LiveClientToolResponse;
import com.google.genai.types.LiveServerMessage;
import com.google.genai.types.Modality;
import com.google.genai.types.Part;
import com.google.genai.types.PrebuiltVoiceConfig;
import com.google.genai.types.ProactivityConfig;
import com.google.genai.types.SessionResumptionConfig;
import com.google.genai.types.SlidingWindow;
import com.google.genai.types.SpeechConfig;
import com.google.genai.types.Tool;
import com.google.genai.types.VoiceConfig;
import java.io.InputStream;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.WebSocket;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import lombok.Getter;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.live.AbstractLiveSession;
import uno.anahata.asi.agi.live.AvatarMode;
import uno.anahata.asi.agi.live.LiveResponseScheduling;
import uno.anahata.asi.agi.live.LiveSession;
import uno.anahata.asi.agi.live.LiveSessionConfig;
import uno.anahata.asi.agi.live.LiveSessionListener;
import uno.anahata.asi.agi.message.AbstractMessage;
import uno.anahata.asi.agi.message.AbstractModelMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.ResponseUsageMetadata;
import uno.anahata.asi.agi.message.UserMessage;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.agi.provider.RequestConfig;
import uno.anahata.asi.agi.provider.ThinkingLevel;
import uno.anahata.asi.agi.status.RawApiJson;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.tool.spi.AbstractToolResponse;
import uno.anahata.asi.gemini.GeminiAiProvider;
import uno.anahata.asi.gemini.GeminiModel;
import uno.anahata.asi.gemini.GeminiModelMessage;
import uno.anahata.asi.gemini.GeminiResponse;
import uno.anahata.asi.gemini.adapter.GeminiContentAdapter;
import uno.anahata.asi.gemini.adapter.GeminiFunctionDeclarationAdapter;
import uno.anahata.asi.gemini.adapter.GeminiPartAdapter;
import uno.anahata.asi.gemini.adapter.RequestConfigAdapter;
import uno.anahata.asi.internal.JacksonUtils;

/**
 * Concrete implementation of {@link LiveSession} for the Google Gemini Multimodal Live API.
 * <p>
 * Manages a persistent full-duplex WebSocket connection, streaming 16kHz audio and 1 FPS video
 * frames to {@code realtimeInput}, receiving 24kHz audio, real-time Speech-to-Text transcriptions,
 * model speech output transcriptions, model reasoning, and executing bidirectional tool calls.
 * Built entirely with official {@code com.google.genai.types} message envelopes.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class GeminiLiveSession extends AbstractLiveSession {

    /**
     * The owning GeminiModel adapter.
     */
    @Getter
    private final GeminiModel model;

    /**
     * The underlying JDK HTTP client.
     */
    private final HttpClient httpClient;

    /**
     * Maximum number of consecutive automatic reconnect attempts using a
     * session resumption handle.
     */
    private static final int MAX_RECONNECT_ATTEMPTS = 3;

    /**
     * Pattern matching large base64 {@code inlineData.data} payloads in
     * incoming Live server frames so audio PCM blobs are summarized in
     * {@link RawApiJson}.
     */
    private static final Pattern INLINE_DATA_PATTERN = Pattern.compile("\"data\"\\s*:\\s*\"([A-Za-z0-9+/=]{128,})\"");
    /**
     * Maximum number of sanitized incoming Live server JSON frames retained in {@link RawApiJson} for StatusPanel inspection.
     */
    private static final int MAX_RAW_RESPONSE_FRAMES = 200;
    /**
     * The active WebSocket connection.
     */
    private volatile WebSocket webSocket;

    /**
     * Monitor serializing outbound WebSocket frames into a strict FIFO {@link CompletableFuture} chain
     * to prevent JDK {@code IllegalStateException: Send pending} across concurrent audio, video, context, and tool threads.
     */
    private final Object wsSendLock = new Object();

    /**
     * Tail future of the serialized outbound WebSocket send chain.
     */
    private CompletableFuture<WebSocket> pendingSend = CompletableFuture.completedFuture(null);

    /**
     * Guard ensuring only one session-resumption reconnect attempt runs at a time.
     */
    private final AtomicBoolean reconnecting = new AtomicBoolean(false);

    /**
     * Consecutive reconnect attempts since the last successful {@code setupComplete} handshake.
     */
    private final AtomicInteger reconnectAttempts = new AtomicInteger(0);

    /**
     * The latest resumable session resumption handle supplied by the server.
     */
    @Getter
    private volatile String resumptionHandle;

    /**
     * Whether the most recent {@code setup} handshake included a session resumption handle.
     */
    private volatile boolean setupSentWithResumptionHandle = false;

    /**
     * Internal buffer for accumulating fragmented text or binary payloads.
     */
    private final StringBuilder messageBuffer = new StringBuilder();

    /**
     * Constructs and immediately connects a new GeminiLiveSession.
     *
     * @param model The Gemini model to stream with.
     * @param config The live session configuration.
     * @param listener The callback listener.
     * @throws Exception if connection initialization fails.
     */
    public GeminiLiveSession(@NonNull GeminiModel model, @NonNull LiveSessionConfig config, @NonNull LiveSessionListener listener) throws Exception {
        super(config.getAgi(), config, listener);
        this.model = model;
        this.httpClient = HttpClient.newBuilder()
                .connectTimeout(Duration.ofSeconds(15))
                .build();

        connect();
    }

    /**
     * Establishes the WebSocket connection and transmits the initial setup payload.
     *
     * @throws Exception if connection fails.
     */
    private void connect() throws Exception {
        GeminiAiProvider provider = model.getProvider();
        String apiKey = provider.getCurrentKey();
        if (apiKey == null || apiKey.isBlank()) {
            throw new IllegalStateException("Cannot establish Gemini Live session: no valid API key configured for provider " + provider.getUuid());
        }

        String apiVersion = StringUtils.isNotBlank(provider.getApiVersion())
                ? provider.getApiVersion().trim()
                : "v1alpha";

        String wsEndpoint = String.format("wss://generativelanguage.googleapis.com/ws/google.ai.generativelanguage.%s.GenerativeService.BidiGenerateContent?key=%s",
                apiVersion, apiKey);

        log.info("Connecting Gemini Live WebSocket to endpoint: {} (model: {})", apiVersion, model.getModelId());

        WebSocket.Listener wsListener = new WebSocket.Listener() {
            @Override
            public void onOpen(WebSocket ws) {
                log.info("Gemini Live WebSocket opened. Sending setup payload...");
                webSocket = ws;
                ws.request(100);
                sendSetup();
            }

            @Override
            public CompletionStage<?> onText(WebSocket ws, CharSequence data, boolean last) {
                if (ws != webSocket) {
                    return null;
                }
                messageBuffer.append(data);
                if (last) {
                    String fullJson = messageBuffer.toString();
                    messageBuffer.setLength(0);
                    handleIncomingJson(fullJson);
                }
                ws.request(1);
                return null;
            }

            @Override
            public CompletionStage<?> onBinary(WebSocket ws, ByteBuffer data, boolean last) {
                if (ws != webSocket) {
                    return null;
                }
                byte[] bytes = new byte[data.remaining()];
                data.get(bytes);
                messageBuffer.append(new String(bytes, StandardCharsets.UTF_8));
                if (last) {
                    String fullJson = messageBuffer.toString();
                    messageBuffer.setLength(0);
                    handleIncomingJson(fullJson);
                }
                ws.request(1);
                return null;
            }

            @Override
            public void onError(WebSocket ws, Throwable error) {
                if (ws != webSocket) {
                    return;
                }
                log.error("Gemini Live WebSocket error: {}", error.getMessage(), error);
                reconnecting.set(false);
                close();
                listener.onError(error);
            }

            @Override
            public CompletionStage<?> onClose(WebSocket ws, int statusCode, String reason) {
                if (ws != webSocket) {
                    return null;
                }
                log.info("Gemini Live WebSocket closed (status: {}, reason: {})", statusCode, reason);
                active = false;
                if (statusCode != WebSocket.NORMAL_CLOSURE && !closed.get() && canReconnect()) {
                    if (statusCode == 1011 || (reason != null && reason.toLowerCase().contains("quota"))) {
                        log.info("Rotating Gemini API key after Live WebSocket close ({}: {})", statusCode, reason);
                        model.getProvider().hokusPocus();
                        resumptionHandle = null;
                    }
                    if (scheduleReconnect("unexpected close (" + statusCode + ": " + reason + ")")) {
                        return null;
                    }
                }
                reconnecting.set(false);
                close();
                listener.onClosed(statusCode, reason);
                return null;
            }
        };

        httpClient.newWebSocketBuilder()
                .connectTimeout(Duration.ofSeconds(15))
                .buildAsync(URI.create(wsEndpoint), wsListener)
                .join();
    }

    /**
     * Builds and transmits the initial setup payload using
     * {@link LiveClientSetup} and {@link LiveClientMessage}.
     */
    private void sendSetup() {
        try {
            String voice = config.getVoiceName() != null ? config.getVoiceName() : "Puck";
            PrebuiltVoiceConfig prebuiltVoice = PrebuiltVoiceConfig.builder()
                    .voiceName(voice)
                    .build();

            VoiceConfig voiceConfig = VoiceConfig.builder()
                    .prebuiltVoiceConfig(prebuiltVoice)
                    .build();

            SpeechConfig speechConfig = SpeechConfig.builder()
                    .voiceConfig(voiceConfig)
                    .build();

            AvatarMode avatarMode = config.getAvatarMode() != null ? config.getAvatarMode() : AvatarMode.NONE;
            RequestConfig rc = agi.getRequestConfig();

            GenerationConfig.Builder genBuilder = GenerationConfig.builder()
                    .speechConfig(speechConfig);

            if (config.isEnableAffectiveDialog()) {
                genBuilder.enableAffectiveDialog(true);
            }

            if (avatarMode != AvatarMode.NONE) {
                genBuilder.responseModalities(Modality.Known.AUDIO, Modality.Known.VIDEO);
            } else {
                genBuilder.responseModalities(Modality.Known.AUDIO);
            }

            Optional.ofNullable(rc.getTemperature()).ifPresent(genBuilder::temperature);
            Optional.ofNullable(rc.getMaxOutputTokens()).ifPresent(genBuilder::maxOutputTokens);
            Optional.ofNullable(rc.getTopK()).map(Integer::floatValue).ifPresent(genBuilder::topK);
            Optional.ofNullable(rc.getTopP()).ifPresent(genBuilder::topP);

            if (rc.getMediaResolution() != null && rc.getMediaResolution() != MediaResolution.MEDIA_RESOLUTION_UNSPECIFIED) {
                genBuilder.mediaResolution(RequestConfigAdapter.toGoogleMediaResolution(rc.getMediaResolution()));
            }

            if ((rc.getThinkingLevel() != null && rc.getThinkingLevel() != ThinkingLevel.THINKING_LEVEL_UNSPECIFIED)
                    || agi.getConfig().isIncludeThoughts()) {
                genBuilder.thinkingConfig(RequestConfigAdapter.toGoogleThinkingConfig(rc));
            }

            GenerationConfig genConfig = genBuilder.build();

            String normalizedModel = model.getModelId().startsWith("models/") ? model.getModelId() : "models/" + model.getModelId();

            LiveClientSetup.Builder setupBuilder = LiveClientSetup.builder()
                    .model(normalizedModel)
                    .generationConfig(genConfig);

            if (config.getSlidingWindowTriggerTokens() != null && config.getSlidingWindowTargetTokens() != null) {
                ContextWindowCompressionConfig compressionConfig = ContextWindowCompressionConfig.builder()
                        .slidingWindow(SlidingWindow.builder()
                                .targetTokens(config.getSlidingWindowTargetTokens())
                                .build())
                        .triggerTokens(config.getSlidingWindowTriggerTokens())
                        .build();
                setupBuilder.contextWindowCompression(compressionConfig);
            }

            SessionResumptionConfig.Builder resumptionBuilder = SessionResumptionConfig.builder();
            boolean hasHandle = StringUtils.isNotBlank(resumptionHandle);
            if (hasHandle) {
                resumptionBuilder.handle(resumptionHandle);
            }
            this.setupSentWithResumptionHandle = hasHandle;
            setupBuilder.sessionResumption(resumptionBuilder.build());

            AudioTranscriptionConfig inputTranscription = AudioTranscriptionConfig.builder()
                    .languageCodes(List.of(config.getLanguageCode() != null ? config.getLanguageCode() : "en-US"))
                    .build();
            setupBuilder.inputAudioTranscription(inputTranscription);

            AudioTranscriptionConfig outputTranscription = AudioTranscriptionConfig.builder()
                    .languageCodes(List.of(config.getLanguageCode() != null ? config.getLanguageCode() : "en-US"))
                    .build();
            setupBuilder.outputAudioTranscription(outputTranscription);

            List<String> instructions = agi.getContextManager().getSystemInstructions();
            if (!instructions.isEmpty()) {
                List<Part> parts = new ArrayList<>();
                for (String s : instructions) {
                    parts.add(Part.fromText(s));
                }
                setupBuilder.systemInstruction(Content.builder().parts(parts).build());
            }

            AvatarConfig avatarConfig = buildAvatarConfig(avatarMode);
            if (avatarConfig != null) {
                setupBuilder.avatarConfig(avatarConfig);
            }

            if (config.isEnableProactiveVision()) {
                setupBuilder.proactivity(ProactivityConfig.builder()
                        .proactiveAudio(true)
                        .proactiveVideo(true)
                        .build());
            }

            List<Tool> allTools = buildGoogleTools();
            if (!allTools.isEmpty()) {
                setupBuilder.tools(allTools);
            }

            LiveClientSetup setup = setupBuilder.build();

            LiveClientMessage setupMessage = LiveClientMessage.builder()
                    .setup(setup)
                    .build();

            String setupJson = setupMessage.toJson();
            agi.setLastRawApiJson(new RawApiJson(setupJson, "", List.of()));
            log.debug("Sending Live setup JSON: {}", setupJson);
            sendJsonFrame(setupJson);

        } catch (Exception e) {
            log.error("Failed to build or send Live setup payload", e);
            listener.onError(e);
        }
    }

    /**
     * Parses and dispatches incoming WebSocket server messages using
     * {@link LiveServerMessage}.
     *
     * @param json The raw server JSON string.
     */
    private void handleIncomingJson(String json) {
        try {
            recordLiveResponseJson(json);
            LiveServerMessage serverMessage = LiveServerMessage.fromJson(json);

            serverMessage.setupComplete().ifPresent(sc -> {
                reconnectAttempts.set(0);
                reconnecting.set(false);
                log.info("Gemini Live setup complete! Session ID: {} (resumed={})",
                        sc.sessionId().orElse("N/A"), setupSentWithResumptionHandle);
                handleConnected(setupSentWithResumptionHandle);
            });

            serverMessage.sessionResumptionUpdate().ifPresent(sru -> {
                boolean resumable = sru.resumable().orElse(true);
                if (resumable) {
                    sru.newHandle().ifPresent(handle -> {
                        if (!handle.isBlank()) {
                            this.resumptionHandle = handle;
                            log.debug("Received resumable session handle.");
                        }
                    });
                } else {
                    this.resumptionHandle = null;
                    log.debug("Server marked session non-resumable; cleared resumption handle.");
                }
            });

            serverMessage.goAway().ifPresent(goAway -> {
                String timeLeft = goAway.timeLeft().map(Duration::toString).orElse("unknown");
                log.info("Received Gemini Live goAway (timeLeft: {}).", timeLeft);
                if (canReconnect()) {
                    scheduleReconnect("server goAway (timeLeft: " + timeLeft + ")");
                }
            });

            serverMessage.usageMetadata().ifPresent(um -> {
                int prompt = um.promptTokenCount().orElse(0);
                int candidates = um.responseTokenCount().orElse(0);
                int cached = um.cachedContentTokenCount().orElse(0);
                int thoughts = um.thoughtsTokenCount().orElse(0);
                int toolPrompt = um.toolUsePromptTokenCount().orElse(0);
                int total = um.totalTokenCount().orElse(0);
                if (total <= 0) {
                    total = prompt + candidates + thoughts + toolPrompt;
                }
                ResponseUsageMetadata rum = ResponseUsageMetadata.builder()
                        .promptTokenCount(prompt)
                        .candidatesTokenCount(candidates)
                        .cachedContentTokenCount(cached)
                        .thoughtsTokenCount(thoughts)
                        .toolUsePromptTokenCount(toolPrompt)
                        .totalTokenCount(total)
                        .promptTokensDetails(GeminiResponse.toModalityMap(um.promptTokensDetails()))
                        .cacheTokensDetails(GeminiResponse.toModalityMap(um.cacheTokensDetails()))
                        .candidatesTokensDetails(GeminiResponse.toModalityMap(um.responseTokensDetails()))
                        .toolUsePromptTokensDetails(GeminiResponse.toModalityMap(um.toolUsePromptTokensDetails()))
                        .rawJson(um.toJson())
                        .build();
                handleTokenUsageUpdate(rum);
            });

            serverMessage.serverContent().ifPresent(sc -> {
                if (sc.interrupted().orElse(false)) {
                    log.info("Model received barge-in interruption signal.");
                    handleInterrupted();
                }

                sc.inputTranscription().ifPresent(it -> {
                    it.text().ifPresent(text -> {
                        if (!text.isEmpty()) {
                            handleUserTranscriptionDelta(text);
                        }
                    });
                });

                sc.outputTranscription().ifPresent(ot -> {
                    ot.text().ifPresent(text -> {
                        if (!text.isEmpty()) {
                            handleTextDelta(text, false);
                        }
                    });
                });

                sc.modelTurn().ifPresent(mt -> {
                    mt.parts().ifPresent(parts -> {
                        for (Part part : parts) {
                            part.inlineData().ifPresent(blob -> {
                                blob.data().ifPresent(bytes -> {
                                    if (bytes.length > 0) {
                                        listener.onAudioOutput(bytes);
                                    }
                                });
                            });

                            if (part.thought().orElse(false)) {
                                part.text().ifPresent(thoughtText -> {
                                    if (!thoughtText.isEmpty()) {
                                        handleTextDelta(thoughtText, true);
                                    }
                                });
                            }
                        }
                    });
                });

                if (sc.turnComplete().orElse(false)) {
                    handleTurnComplete();
                }
            });

            serverMessage.toolCallCancellation().ifPresent(cancellation -> {
                List<String> cancelledIds = cancellation.ids().orElse(Collections.emptyList());
                log.info("Received toolCallCancellation from Gemini Live server for IDs: {}", cancelledIds);
                handleToolCallCancellation(cancelledIds);
            });

            serverMessage.toolCall().ifPresent(tc -> {
                tc.functionCalls().ifPresent(fcs -> {
                    log.info("Received {} tool call(s) from Gemini Live server.", fcs.size());
                    AbstractModelMessage<?> amm = getOrCreateActiveModelMessage();
                    List<AbstractToolCall<?, ?>> toolCalls = new ArrayList<>();
                    for (FunctionCall fc : fcs) {
                        String name = fc.name().orElse("");
                        Map<String, Object> args = fc.args().orElse(Map.of());
                        String id = fc.id().orElse(null);
                        AbstractToolCall<?, ?> call = agi.getToolManager().createToolCall(amm, id, name, args);
                        call.setRawCallJson(fc.toJson());
                        toolCalls.add(call);
                    }
                    handleToolCalls(amm, toolCalls);
                });
            });

        } catch (Exception e) {
            log.error("Failed to parse incoming Gemini Live message: {}", json, e);
            listener.onError(e);
        }
    }

    /**
     * Resolves the list of active tools from the session tool manager.
     *
     * @return List of enabled tools.
     */
    private List<? extends AbstractTool<?, ?>> resolveTools() {
        return (List<? extends AbstractTool<?, ?>>) (List<?>) agi.getToolManager().getEnabledTools();
    }

    /**
     * Appends a sanitized incoming Live server JSON frame into {@link uno.anahata.asi.agi.Agi#setLastRawApiJson} so the StatusPanel {@code Response} hyperlink works seamlessly in Live mode without retaining raw PCM audio bytes.
     * @param json The raw server JSON frame.
     */
    private void recordLiveResponseJson(String json) {
        if (json == null || json.isBlank()) {
            return;
        }
        String sanitized = INLINE_DATA_PATTERN.matcher(json).replaceAll(mr ->
                "\"data\":\"[<" + (mr.group(1).length() * 3 / 4) + " bytes omitted>]\"");
        RawApiJson prev = agi.getLastRawApiJson().orElse(RawApiJson.EMPTY);
        List<String> existing = prev.responseChunks();
        List<String> updated = new ArrayList<>(Math.min(existing.size() + 1, MAX_RAW_RESPONSE_FRAMES));
        int start = Math.max(0, existing.size() - MAX_RAW_RESPONSE_FRAMES + 1);
        for (int i = start; i < existing.size(); i++) {
            updated.add(existing.get(i));
        }
        updated.add(sanitized.trim());
        agi.setLastRawApiJson(new RawApiJson(prev.requestConfigJson(), prev.historyJson(), updated));
    }

     /**
     * Assembles the active Google GenAI {@link Tool} list (local
     * {@code NON_BLOCKING} function declarations plus optional Google Search)
     * shared by both {@code setup} and mid-session {@code contextUpdate}.
     *
     * @return The assembled tool list (may be empty if all tools are disabled).
     */
    private List<Tool> buildGoogleTools() {
        List<Tool> allTools = new ArrayList<>();
        if (agi.getConfig().isLocalToolsEnabled()) {
            List<? extends AbstractTool<?, ?>> tools = resolveTools();
            if (!tools.isEmpty()) {
                List<FunctionDeclaration> fds = new ArrayList<>();
                Behavior nonBlocking = new Behavior(Behavior.Known.NON_BLOCKING);
                for (AbstractTool<?, ?> t : tools) {
                    FunctionDeclaration fd = new GeminiFunctionDeclarationAdapter(t, false, nonBlocking).toGoogle();
                    if (fd != null) {
                        fds.add(fd);
                    }
                }
                if (!fds.isEmpty()) {
                    allTools.add(Tool.builder().functionDeclarations(fds).build());
                }
            }
        }
        if (agi.getRequestConfig().isServerToolsEnabled()) {
            allTools.add(Tool.builder().googleSearch(GoogleSearch.builder().build()).build());
        }
        return allTools;
    }
    /**
     * Checks whether a session-resumption reconnect is possible and within the bounded retry budget.
     *
     * @return true if a resumable handle is present and attempts remain.
     */
    private boolean canReconnect() {
        return !closed.get()
                && StringUtils.isNotBlank(resumptionHandle)
                && reconnectAttempts.get() < MAX_RECONNECT_ATTEMPTS;
    }

    /**
     * Schedules an asynchronous WebSocket reconnect using the latest resumable handle on a virtual
     * thread so listener callbacks are never blocked.
     *
     * @param reason Human-readable trigger reason for logging.
     * @return {@code true} if a reconnect attempt was scheduled, {@code false} if one is already in flight.
     */
    private boolean scheduleReconnect(String reason) {
        if (!reconnecting.compareAndSet(false, true)) {
            return false;
        }
        int attempt = reconnectAttempts.incrementAndGet();
        Thread.ofVirtual().name("anahata-live-reconnect-" + attempt).start(() -> {
            try {
                log.info("Reconnecting Gemini Live session (attempt {}/{}) due to: {}",
                        attempt, MAX_RECONNECT_ATTEMPTS, reason);
                WebSocket previous = this.webSocket;
                this.webSocket = null;
                this.active = false;
                if (previous != null) {
                    closeWebSocketSafely(previous);
                }
                resetSendChain();
                messageBuffer.setLength(0);
                connect();
            } catch (Exception e) {
                log.error("Gemini Live reconnect attempt {}/{} failed: {}",
                        attempt, MAX_RECONNECT_ATTEMPTS, e.getMessage(), e);
                close();
                listener.onError(e);
            } finally {
                reconnecting.set(false);
            }
        });
        return true;
    }

    /**
     * Enqueues a JSON text frame onto the serialized FIFO WebSocket send chain.
     * Safe to invoke concurrently from audio, video, context-provider, tool-execution, and UI threads,
     * as well as non-blockingly from {@link WebSocket.Listener#onOpen(WebSocket)}.
     *
     * @param json The serialized {@link LiveClientMessage} JSON payload.
     */
    private void sendJsonFrame(String json) {
        WebSocket ws = this.webSocket;
        if (ws == null) {
            return;
        }
        synchronized (wsSendLock) {
            pendingSend = pendingSend
                    .handle((ignored, err) -> null)
                    .thenCompose(ignored -> ws.sendText(json, true))
                    .whenComplete((result, err) -> {
                        if (err != null && !closed.get()) {
                            log.warn("Gemini Live WebSocket send failed: {}", err.getMessage());
                        }
                    });
        }
    }

    /**
     * Resets the outbound send chain when swapping to a newly connected WebSocket.
     */
    private void resetSendChain() {
        synchronized (wsSendLock) {
            pendingSend = CompletableFuture.completedFuture(null);
        }
    }

    /**
     * Sends a normal closure frame after draining any in-flight serialized send, ignoring teardown errors.
     *
     * @param ws The WebSocket instance to close.
     */
    private void closeWebSocketSafely(WebSocket ws) {
        CompletableFuture<WebSocket> closeFuture;
        synchronized (wsSendLock) {
            closeFuture = pendingSend
                    .handle((ignored, err) -> null)
                    .thenCompose(ignored -> ws.sendClose(WebSocket.NORMAL_CLOSURE, "Session closed"));
        }
        try {
            closeFuture.join();
        } catch (Exception e) {
            log.debug("Ignoring error while closing Gemini Live WebSocket: {}", e.getMessage());
        }
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void dispatchAudio(byte[] pcm16kData) {
        Blob audioBlob = Blob.builder()
                .mimeType("audio/pcm;rate=16000")
                .data(pcm16kData)
                .build();
        LiveClientRealtimeInput realtimeInput = LiveClientRealtimeInput.builder()
                .audio(audioBlob)
                .build();
        LiveClientMessage message = LiveClientMessage.builder()
                .realtimeInput(realtimeInput)
                .build();
        sendJsonFrame(message.toJson());
    }

    /**
     * Resolves the native {@link AvatarConfig} from the configured {@link AvatarMode},
     * supporting disabled mode, provider prebuilt avatars, custom disk portraits, and the
     * bundled classpath fallback ({@link LiveSessionConfig#DEFAULT_AVATAR_RESOURCE}).
     *
     * @param avatarMode The active avatar mode.
     * @return The built {@link AvatarConfig}, or {@code null} when disabled or unavailable.
     * @throws Exception if reading the reference portrait fails.
     */
    private AvatarConfig buildAvatarConfig(AvatarMode avatarMode) throws Exception {
        return switch (avatarMode) {
            case NONE -> null;
            case PREBUILT -> StringUtils.isNotBlank(config.getAvatarName())
                    ? AvatarConfig.builder().avatarName(config.getAvatarName().trim()).build()
                    : null;
            case CUSTOM_IMAGE -> {
                byte[] imgBytes = null;
                String mimeType = "image/png";
                if (StringUtils.isNotBlank(config.getAvatarReferenceImagePath())) {
                    Path refPath = Path.of(config.getAvatarReferenceImagePath().trim());
                    if (Files.exists(refPath)) {
                        imgBytes = Files.readAllBytes(refPath);
                        String probed = Files.probeContentType(refPath);
                        if (StringUtils.isNotBlank(probed)) {
                            mimeType = probed;
                        } else if (refPath.toString().toLowerCase().endsWith(".jpg")
                                || refPath.toString().toLowerCase().endsWith(".jpeg")) {
                            mimeType = "image/jpeg";
                        }
                    } else {
                        log.warn("Custom avatar reference image not found at {}, falling back to bundled {}",
                                refPath, LiveSessionConfig.DEFAULT_AVATAR_RESOURCE);
                    }
                }
                if (imgBytes == null) {
                    try (InputStream is = LiveSessionConfig.class.getResourceAsStream(LiveSessionConfig.DEFAULT_AVATAR_RESOURCE)) {
                        if (is != null) {
                            imgBytes = is.readAllBytes();
                            mimeType = "image/png";
                        } else {
                            log.warn("Bundled default avatar resource {} not found on classpath.", LiveSessionConfig.DEFAULT_AVATAR_RESOURCE);
                        }
                    }
                }
                if (imgBytes == null || imgBytes.length == 0) {
                    yield null;
                }
                yield AvatarConfig.builder()
                        .customizedAvatar(CustomizedAvatar.builder()
                                .imageMimeType(mimeType)
                           .imageData(imgBytes)
                .build())
                .build();
            }
        };
    }

    /**
     * {@inheritDoc}
     * <p>
     * Reuses {@link GeminiContentAdapter} with the configured replay filters
     * ({@code replayIncludeToolCalls}, {@code replayIncludeThoughts},
     * {@code replayIncludeMedia}) and transmits the seeded history in a single
     * non-completing {@link LiveClientContent} frame
     * ({@code turnComplete = false}).
     * </p>
     */
    @Override
    protected void dispatchHistoryReplay(List<AbstractMessage> messages) {
        if (messages == null || messages.isEmpty()) {
            return;
        }
        boolean includePruned = agi.getRequestConfig().isIncludePruned();
        String providerUuid = model.getProvider().getUuid();
        List<Content> googleHistory = messages.stream()
                .map(msg -> new GeminiContentAdapter(
                        msg,
                        includePruned,
                        providerUuid,
                        config.isReplayIncludeToolCalls(),
                        config.isReplayIncludeThoughts(),
                        config.isReplayIncludeMedia(),
                        true).toGoogle())
                .flatMap(List::stream)
                .filter(Objects::nonNull)
                .collect(Collectors.toCollection(ArrayList::new));

        if (googleHistory.isEmpty()) {
            return;
        }

        if (!"user".equals(googleHistory.get(0).role().orElse(""))) {
            googleHistory.add(0, Content.builder()
                    .role("user")
                    .parts(List.of(Part.fromText(" ")))
                    .build());
        }

        LiveClientContent clientContent = LiveClientContent.builder()
                .turns(googleHistory)
                .turnComplete(false)
                .build();
        LiveClientMessage message = LiveClientMessage.builder()
                .clientContent(clientContent)
                .build();

        String json = message.toJson();
        RawApiJson prev = agi.getLastRawApiJson().orElse(RawApiJson.EMPTY);
        agi.setLastRawApiJson(new RawApiJson(prev.requestConfigJson(), json, prev.responseChunks()));
        tally.recordText(json.length(), Math.max(1, json.length() / 4));
        log.info("Transmitting {} replayed history turn(s) to Gemini Live ({} chars).", googleHistory.size(), json.length());
        sendJsonFrame(json);
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected AbstractModelMessage<?> createModelMessage() {
        return new GeminiModelMessage(agi, model.getModelId());
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void dispatchRealtimeText(String text) {
        if (!config.isStreamContextText()) {
            log.debug("Skipping Gemini Live realtimeInput.text ({} chars) — streamContextText is disabled.",
                    text != null ? text.length() : 0);
            return;
        }
        LiveClientRealtimeInput realtimeInput = LiveClientRealtimeInput.builder()
                .text(text)
                .build();
        LiveClientMessage message = LiveClientMessage.builder()
                .realtimeInput(realtimeInput)
                .build();
        sendJsonFrame(message.toJson());
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void dispatchVideoFrame(byte[] jpegData) {
        dispatchVideoFrame(jpegData, "image/jpeg");
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void dispatchVideoFrame(byte[] imageData, String mimeType) {
        Blob videoBlob = Blob.builder()
                .mimeType(mimeType)
                .data(imageData)
                .build();
        LiveClientRealtimeInput realtimeInput = LiveClientRealtimeInput.builder()
                .video(videoBlob)
                .build();
        LiveClientMessage message = LiveClientMessage.builder()
                .realtimeInput(realtimeInput)
                .build();
        sendJsonFrame(message.toJson());
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void dispatchText(String text) {
        Content userTurn = Content.builder()
                .role("user")
                .parts(List.of(Part.fromText(text)))
                .build();
        LiveClientContent clientContent = LiveClientContent.builder()
                .turns(List.of(userTurn))
                .turnComplete(true)
                .build();
        LiveClientMessage message = LiveClientMessage.builder()
                .clientContent(clientContent)
                .build();
        sendJsonFrame(message.toJson());
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void dispatchUserMessage(UserMessage userMessage, boolean turnComplete) {
        try {
            List<Part> googleParts = new ArrayList<>();
            for (AbstractPart p : userMessage.getParts(true)) {
                Part gp = new GeminiPartAdapter(p, true).toGoogle();
                if (gp != null) {
                    googleParts.add(gp);
                }
            }

            if (googleParts.isEmpty()) {
                return;
            }

            Content userContent = Content.builder()
                    .role("user")
                    .parts(googleParts)
                    .build();

            LiveClientContent clientContent = LiveClientContent.builder()
                    .turns(List.of(userContent))
                    .turnComplete(turnComplete)
                    .build();

            LiveClientMessage message = LiveClientMessage.builder()
                    .clientContent(clientContent)
                    .build();

            sendJsonFrame(message.toJson());
        } catch (Exception e) {
            log.error("Failed to send UserMessage turn over Live WebSocket", e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Strips {@code scheduling} from the payload map and emits it on the typed
     * {@link FunctionResponse.Builder#scheduling(FunctionResponseScheduling.Known)} wire field.
     * </p>
     */
    @Override
    protected void dispatchToolResponse(AbstractToolResponse<?> toolResponse, LiveResponseScheduling effectiveScheduling) {
        @SuppressWarnings("unchecked")
        Map<String, Object> responseMap = (Map<String, Object>) JacksonUtils.toJsonPrimitives(toolResponse);
        responseMap.remove("scheduling");

        FunctionResponseScheduling.Known scheduling = switch (effectiveScheduling) {
            case INTERRUPT -> FunctionResponseScheduling.Known.INTERRUPT;
            case SILENT -> FunctionResponseScheduling.Known.SILENT;
            case WHEN_IDLE -> FunctionResponseScheduling.Known.WHEN_IDLE;
        };

        FunctionResponse functionResponse = FunctionResponse.builder()
                .id(toolResponse.getCall().getId())
                .name(toolResponse.getCall().getToolName())
                .scheduling(scheduling)
                .response(responseMap)
                .build();
        LiveClientToolResponse clientToolResponse = LiveClientToolResponse.builder()
                .functionResponses(List.of(functionResponse))
                .build();
        LiveClientMessage message = LiveClientMessage.builder()
                .toolResponse(clientToolResponse)
                .build();
        sendJsonFrame(message.toJson());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Builds a single {@link LiveClientContextUpdate} carrying updated
     * {@code systemInstruction}, {@code tools} (via
     * {@link LiveClientContextUpdateTools}), or both, and records it in
     * {@link RawApiJson} for StatusPanel inspection.</p>
     */
    @Override
    protected void dispatchContextUpdate(String updatedSystemInstruction, boolean includeTools) {
        LiveClientContextUpdate.Builder updateBuilder = LiveClientContextUpdate.builder();
        if (updatedSystemInstruction != null && !updatedSystemInstruction.isBlank()) {
            Content sysContent = Content.builder()
                    .parts(List.of(Part.fromText(updatedSystemInstruction)))
                    .build();
            updateBuilder.systemInstruction(sysContent);
        }
        if (includeTools) {
            LiveClientContextUpdateTools toolsUpdate = LiveClientContextUpdateTools.builder()
                    .tools(buildGoogleTools())
                    .build();
            updateBuilder.tools(toolsUpdate);
        }
        LiveClientMessage message = LiveClientMessage.builder()
                .contextUpdate(updateBuilder.build())
                .build();
        String json = message.toJson();
        RawApiJson prev = agi.getLastRawApiJson().orElse(RawApiJson.EMPTY);
        String existingReq = prev.requestConfigJson() != null ? prev.requestConfigJson().trim() : "";
        String combinedReq;
        if (existingReq.isEmpty()) {
            combinedReq = json;
        } else if (existingReq.startsWith("[") && existingReq.endsWith("]")) {
            combinedReq = existingReq.substring(0, existingReq.length() - 1).trim() + ",\n" + json + "\n]";
        } else {
            combinedReq = "[\n" + existingReq + ",\n" + json + "\n]";
        }
        agi.setLastRawApiJson(new RawApiJson(combinedReq, prev.historyJson(), prev.responseChunks()));
        sendJsonFrame(json);
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void interrupt() {
        if (isActive() && webSocket != null) {
            LiveClientRealtimeInput realtimeInput = LiveClientRealtimeInput.builder()
                    .text("")
                    .build();
            LiveClientMessage message = LiveClientMessage.builder()
                    .realtimeInput(realtimeInput)
                    .build();
            sendJsonFrame(message.toJson());
        }
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void disconnect() {
        WebSocket ws = this.webSocket;
        this.webSocket = null;
        if (ws != null) {
            closeWebSocketSafely(ws);
        }
    }
}
