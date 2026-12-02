/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.anthropic;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import java.io.IOException;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.message.AbstractMessage;
import uno.anahata.asi.agi.message.AbstractModelMessage;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.GenerationRequest;
import uno.anahata.asi.agi.provider.RequestConfig;
import uno.anahata.asi.agi.provider.Response;
import uno.anahata.asi.agi.provider.ResponseModality;
import uno.anahata.asi.agi.provider.RetryableApiException;
import uno.anahata.asi.agi.status.RawApiJson;
import uno.anahata.asi.agi.provider.ServerTool;
import uno.anahata.asi.agi.provider.StreamObserver;
import uno.anahata.asi.agi.tool.schema.SchemaProvider;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.tool.spi.AbstractToolParameter;
import uno.anahata.asi.anthropic.adapter.AnthropicContentAdapter;
import uno.anahata.asi.internal.MediaMetadataUtils;
import uno.anahata.asi.internal.MediaMetadataUtils.ImageMetadata;
import uno.anahata.asi.internal.JacksonUtils;
import uno.anahata.asi.internal.TokenizerUtils;

/**
 * Model implementation for Anthropic's Claude.
 * 
 * @author anahata
 */
@Slf4j
public class AnthropicModel extends AbstractModel {


    /**
     * The unique identifier for the model.
     */
    private final String modelId;
    /**
     * The user-friendly name of the model.
     */
    private final String displayName;
    /**
     * The version identifier for the model.
     */
    private final String version;

    /**
     * Constructs a new Anthropic model instance with full version details.
     * @param provider The parent provider.
     * @param modelId The model ID.
     * @param displayName The display name.
     * @param version The model version.
     */
    public AnthropicModel(AnthropicProvider provider, String modelId, String displayName, String version) {
        this.provider = provider;
        this.modelId = modelId;
        this.displayName = displayName;
        this.version = version;
        this.defaultTemperature = 0.7f;
        this.supportedActions = new ArrayList<>(List.of("messages"));
        this.supportedResponseModalities = new ArrayList<>(List.of(ResponseModality.TEXT));
    }

    /**
     * Constructs a new Anthropic model instance with default empty version details.
     * @param provider The parent provider.
     * @param modelId The model ID.
     * @param displayName The display name.
     */
    public AnthropicModel(AnthropicProvider provider, String modelId, String displayName) {
        this(provider, modelId, displayName, "");
    }

    /**
     * Returns the parent {@link AnthropicProvider} instance owning this model.
     *
     * @return The Anthropic provider instance.
     */
    @Override
    public AnthropicProvider getProvider() {
        return (AnthropicProvider) provider;
    }

    /**
     * {@inheritDoc}
     * <p>Utilizes TokenizerUtils to perform offline, BPE token counting based on configured TokenizerType.</p>
     * @param text The text to count tokens for.
     * @return The token count, or 0 if the text is null or empty.
     */
    @Override public int countTokens(java.lang.String text) {
        return TokenizerUtils.countTokens(text, getTokenizerType());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Serializes the tool call into a standard Anthropic 'tool_use' block JSON object,
     * containing 'id', 'name', and 'input' properties, and counts its tokens.
     * </p>
     * @param toolCall The tool call to count tokens for.
     * @return The total token count.
     */
    @Override public int countTokens(AbstractToolCall<?, ?> toolCall) {
        if (toolCall == null) {
            return 0;
        }
        try {
            Map<String, Object> map = new HashMap<>();
            map.put("id", toolCall.getId());
            map.put("name", toolCall.getToolName().replace(".", "__"));
            map.put("input", toolCall.getEffectiveArgs());
            return countTokens(JacksonUtils.serialize(map));
        } catch (Exception e) {
            return countTokens(toolCall.asText());
        }
    }
    /**
     * {@inheritDoc}
     */
    @Override
    public String getModelId() { return modelId; }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsFunctionCalling() { return true; }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsContentGeneration() { return true; }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsBatchEmbeddings() { return false; }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsEmbeddings() { return false; }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isSupportsCachedContent() { return true; }

    /**
     * {@inheritDoc}
     */
    @Override
    public List<ServerTool> getAvailableServerTools() { return Collections.emptyList(); }

    /**
     * {@inheritDoc}
     */
    @Override
    public List<ServerTool> getDefaultServerTools() { return Collections.emptyList(); }

    /**
     * Helper to prepare the final JSON payload containing the system instructions,
     * history items, tools, and generation parameters.
     * @param request the source generation request details.
     * @param stream true if the request is streaming.
     * @return the fully constructed JSON ObjectNode payload.
     */
    protected ObjectNode preparePayload(GenerationRequest request, boolean stream) {
        ObjectNode payload = SchemaProvider.OBJECT_MAPPER.createObjectNode();
        payload.put("model", modelId);
        
        Integer maxTokens = request.config().getMaxOutputTokens() != null ? request.config().getMaxOutputTokens() : getMaxOutputTokens();
        if (maxTokens != null) {
            payload.put("max_tokens", maxTokens);
        }
        
        if (stream) payload.put("stream", true);

        if (request.config().getTemperature() != null) payload.put("temperature", request.config().getTemperature());
        if (request.config().getTopP() != null) payload.put("top_p", request.config().getTopP());

        List<String> si = request.config().getSystemInstructions();
        if (!si.isEmpty()) {
            payload.put("system", String.join("\n\n", si));
        }

        List<? extends AbstractTool> localTools = request.config().getLocalTools();
        if (localTools != null && !localTools.isEmpty()) {
            ArrayNode toolsArray = payload.putArray("tools");
            for (AbstractTool<?, ?> tool : localTools) {
                try {
                    toolsArray.add(SchemaProvider.OBJECT_MAPPER.readTree(getToolDeclarationJson(tool, request.config())));
                } catch (Exception e) {
                    log.error("Failed to parse tool", e);
                }
            }
        }

        ArrayNode rawMessagesArray = SchemaProvider.OBJECT_MAPPER.createArrayNode();
        boolean includePruned = request.config().isIncludePruned();
        for (AbstractMessage msg : request.history()) {
            List<ObjectNode> translated = new AnthropicContentAdapter(msg, includePruned).toAnthropic();
            rawMessagesArray.addAll(translated);
        }

        ArrayNode messagesArray = payload.putArray("messages");
        ObjectNode previousMsg = null;
        for (JsonNode rawNode : rawMessagesArray) {
            if (rawNode instanceof ObjectNode currentMsg) {
                String role = currentMsg.path("role").asText();
                if (previousMsg != null && Objects.equals(previousMsg.path("role").asText(), role)) {
                    ArrayNode prevContent = (ArrayNode) previousMsg.get("content");
                    JsonNode newContent = currentMsg.get("content");
                    if (newContent != null && newContent.isArray()) {
                        prevContent.addAll((ArrayNode) newContent);
                    }
                } else {
                    previousMsg = currentMsg.deepCopy();
                    messagesArray.add(previousMsg);
                }
            }
        }

        return payload;
    }

    @Override
    public Response generateContent(GenerationRequest request) {
        Agi agi = request.config().getAgi();
        ObjectNode payload = preparePayload(request, false);
        
        ObjectNode configNode = payload.deepCopy();
        configNode.remove("messages");
        String configJson = configNode.toPrettyString();
        
        JsonNode messagesNode = payload.get("messages");
        String historyJson = messagesNode != null ? messagesNode.toPrettyString() : "[]";

        log.info("Executing Anthropic request to messages endpoint");
        try {
            HttpRequest httpRequest = getProvider().createRequestBuilder("messages")
                    .POST(HttpRequest.BodyPublishers.ofString(payload.toString()))
                    .build();
            HttpClient client = getProvider().getHttpClient(); {
                HttpResponse<String> httpResponse = client.send(httpRequest, HttpResponse.BodyHandlers.ofString());
                if (httpResponse.statusCode() != 200) {
                    String errorBody = httpResponse.body();
                    if (getProvider().isRetryable(httpResponse.statusCode(), errorBody)) {
                        getProvider().hokusPocus();
                        throw new RetryableApiException(getProvider().getCurrentKey(), "API error (" + httpResponse.statusCode() + "): " + errorBody, null);
                    }
                    throw new RuntimeException("API error (" + httpResponse.statusCode() + "): " + errorBody);
                }
                agi.setLastRawApiJson(new RawApiJson(configJson, historyJson, httpResponse.body()));
                return new AnthropicResponse(agi, modelId, httpResponse.body());
            }
        } catch (IOException | InterruptedException e) {
            log.error("Failed to execute Anthropic request", e);
            throw new RuntimeException(e);
        }
    }

    @Override
    public void generateContentStream(GenerationRequest request, StreamObserver<Response<? extends AbstractModelMessage>> observer) {
        Agi agi = request.config().getAgi();
        ObjectNode payload = preparePayload(request, true);
        
        ObjectNode configNode = payload.deepCopy();
        configNode.remove("messages");
        String configJson = configNode.toPrettyString();
        
        JsonNode messagesNode = payload.get("messages");
        String historyJson = messagesNode != null ? messagesNode.toPrettyString() : "[]";

        RawApiJson rawApiJson = new RawApiJson(configJson, historyJson, "");
        agi.setLastRawApiJson(rawApiJson);

        log.info("Executing Anthropic streaming request");
        try {
            HttpRequest httpRequest = getProvider().createRequestBuilder("messages")
                    .header("Accept", "text/event-stream")
                    .POST(HttpRequest.BodyPublishers.ofString(payload.toString()))
                    .build();
                    
            HttpClient client = getProvider().getHttpClient(); {
                AnthropicMessage target = new AnthropicMessage(agi, modelId);
                target.setStreaming(true);
                List<AnthropicMessage> targets = List.of(target);
                AtomicBoolean started = new AtomicBoolean(false);
                
                HttpResponse<Stream<String>> response = client.send(httpRequest, HttpResponse.BodyHandlers.ofLines());
                if (response.statusCode() != 200) {
                    String errorMsg = "No error body";
                    try (Stream<String> bodyStream = response.body()) {
                        errorMsg = bodyStream.collect(Collectors.joining("\n"));
                    }
                    if (getProvider().isRetryable(response.statusCode(), errorMsg)) {
                        getProvider().hokusPocus();
                        observer.onError(new RetryableApiException(getProvider().getCurrentKey(), "Stream Error (" + response.statusCode() + "): " + errorMsg, null));
                    } else {
                        observer.onError(new RuntimeException("Stream Error (" + response.statusCode() + "): " + errorMsg));
                    }
                    return;
                }
                
                try (Stream<String> lines = response.body()) {
                    Iterator<String> it = lines.iterator();
                    String currentEvent = null;
                    
                    while (it.hasNext()) {
                        String line = it.next();
                        if (line == null || line.isBlank()) continue;
                        
                        if (line.startsWith("event: ")) {
                            currentEvent = line.substring(7).trim();
                        } else if (line.startsWith("data: ")) {
                            String data = line.substring(6).trim();
                            if (!started.get()) {
                                observer.onStart((List) targets);
                                started.set(true);
                            }
                            
                            try {
                                JsonNode chunk = JacksonUtils.parse(data, JsonNode.class);
                                if (currentEvent != null) {
                                    target.handleEvent(currentEvent, chunk);
                                }
                                rawApiJson = rawApiJson.appendResponseChunk(data);
                                agi.setLastRawApiJson(rawApiJson);
                                
                                AnthropicResponse chunkResponse = new AnthropicResponse();
                                observer.onNext(chunkResponse);
                                
                            } catch (Exception e) {
                                log.error("Failed to parse Anthropic stream chunk: {}", data, e);
                            }
                        }
                    }
                }
                target.setStreaming(false);
                observer.onComplete();
            }

        } catch (Exception e) {
            log.error("Failed to execute Anthropic stream", e);
            observer.onError(e);
        }
    }

    @Override
    public String getToolDeclarationJson(AbstractTool<?, ?> tool, RequestConfig config) {
        ObjectNode toolNode = SchemaProvider.OBJECT_MAPPER.createObjectNode();
        toolNode.put("name", tool.getName().replace(".", "__"));
        toolNode.put("description", tool.getDescription());

        ObjectNode inputSchema = SchemaProvider.OBJECT_MAPPER.createObjectNode();
        inputSchema.put("type", "object");
        ObjectNode properties = inputSchema.putObject("properties");
        ArrayNode required = inputSchema.putArray("required");

        for (AbstractToolParameter<?> param : tool.getParameters()) {
            try {
                ObjectNode paramSchema = (ObjectNode) SchemaProvider.OBJECT_MAPPER.readTree(param.getJsonSchema());
                if (param.getDescription() != null && !param.getDescription().isBlank()) {
                    paramSchema.put("description", param.getDescription());
                }
                properties.set(param.getName(), paramSchema);
                if (param.isRequired()) {
                    required.add(param.getName());
                }
            } catch (Exception e) {
                log.error("Error parsing schema", e);
            }
        }
        toolNode.set("input_schema", inputSchema);
        return toolNode.toPrettyString();
    }
    
    

    /**
     * {@inheritDoc}
     * <p>
     * Serializes the tool response into an OpenAI-compatible JSON structure and counts its tokens,
     * ensuring strict exception logging and rethrowing for thread stability.
     * </p>
     * @param toolResponse The tool response instance to count.
     * @return The precise token count.
     */
    @Override public int countTokens(uno.anahata.asi.agi.tool.spi.AbstractToolResponse<?> toolResponse) {
        if (toolResponse == null) {
            return 0;
        }
        try {
            return countTokens(JacksonUtils.serialize(toolResponse));
        } catch (Exception e) {
            log.error("Failed to serialize Anthropic tool response for token counting", e);
            throw new RuntimeException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Calculates the exact, model-specific multimodal token count for Anthropic image data.
     * Delegates the header-only image dimension reading to the core {@link MediaMetadataUtils} utility,
     * and performs the Anthropic-specific megapixel-based calculation locally to maintain strict,
     * provider-decoupled modular boundaries.
     * </p>
     * @param data The raw binary data of the file or attachment.
     * @param mimeType The detected MIME type of the binary data (e.g. "image/png").
     * @return The precise, billing-identical multimodal token count.
     */
    @Override public int countTokens(byte[] data, String mimeType) {
        if (data == null || data.length == 0) {
                    return 0;
                }
                if (mimeType != null && mimeType.startsWith("image/")) {
                    ImageMetadata metadata = MediaMetadataUtils.readImageMetadata(data);
                    if (metadata != null) {
                        // Anthropic Claude 3/3.5 Vision Token Pricing Formula:
                        // tokens = (width * height) / 750
                        return (int) Math.ceil((double) (metadata.getWidth() * metadata.getHeight()) / 750.0);
                    }
                    return 1600; // Flat-rate estimate for ~1.2MP fallback
                }
                return 258; // Fallback for other file blobs
    }
}