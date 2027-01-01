/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.provider;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import lombok.Getter;
import lombok.Setter;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.message.AbstractModelMessage;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.tool.spi.AbstractToolResponse;
import uno.anahata.asi.persistence.kryo.KryoUtils;
import org.apache.pdfbox.pdmodel.PDDocument;
import uno.anahata.asi.agi.live.LiveSession;
import uno.anahata.asi.agi.live.LiveSessionConfig;
import uno.anahata.asi.agi.live.LiveSessionListener;

/**
 * The abstract base class for a specific AI model (e.g.,
 * "gemini-1.5-pro-latest"). In the V2 architecture, this class is the
 * definitive entry point for generating content, creating a clean,
 * object-oriented API where the model itself is the actor.
 *
 * @author anahata-gemini-pro-2.5
 */
@Slf4j
@Getter
@Setter
public abstract class AbstractModel {

    /**
     * Markdown table header for model listings.
     */
    public static final String MARKUP_TABLE_HEADER
            = "| Provider UUID | Model ID | Display Name | Enabled | Version | Modalities | In Tokens | Out Tokens | Actions | Benchmarks | Description |\n"
            + "|---|---|---|---|---|---|---|---|---|---|---|\n";

    /**
     * The parent AI provider that owns this model instance. Mark transient to
     * prevent serialization of provider graph in model caches.
     */
    protected transient AbstractAiProvider provider;

    /**
     * Whether this model is enabled and offered in model selectors and tool
     * listings.
     */
    protected boolean enabled = true;

    /**
     * The optional model-specific tokenizer. If null, the provider's default is
     * used.
     */
    protected TokenizerType tokenizerType;

    /**
     * User-facing or API display name for this model.
     */
    protected String displayName;

    /**
     * Human-readable description of this model's capabilities and limitations.
     */
    protected String description;

    /**
     * The version identifier for this model.
     */
    protected String version;

    /**
     * The maximum number of input tokens allowed, or null if unspecified.
     */
    protected Integer maxInputTokens;

    /**
     * The maximum number of output tokens this model can generate in a single
     * turn, or null if unspecified.
     */
    protected Integer maxOutputTokens;

    /**
     * The default temperature setting for this model, or null if unspecified.
     */
    protected Float defaultTemperature;

    /**
     * The default Top-P setting for this model, or null if unspecified.
     */
    protected Float defaultTopP;

    /**
     * The default Top-K setting for this model, or null if unspecified.
     */
    protected Integer defaultTopK;

    /**
     * The list of response modalities supported by this model (e.g., TEXT, IMAGE, AUDIO, VIDEO).
     */
    protected List<ResponseModality> supportedResponseModalities = new ArrayList<>(List.of(ResponseModality.TEXT));

    /**
     * The list of API actions supported by this model (e.g. 'generateContent', 'batchEmbedContents', 'chat/completions').
     */
    protected List<String> supportedActions = new ArrayList<>();

    /**
     * The raw description or raw JSON representation of the model as received from the remote API endpoint.
     */
    protected String rawDescription;

    /**
     * Optional raw JSON string of benchmark metrics returned by the provider's model
     * discovery endpoint (e.g., OpenRouter Artificial Analysis and Design Arena data).
     */
    protected String benchmarks;

    /**
     * Checks if this model is registered in its parent provider's master
     * persisted models list.
     *
     * @return true if this model exists in {@code provider.getModels()}, false
     * otherwise.
     */
    public boolean isRegistered() {
        if (provider == null) {
            return false;
        }
        return provider.getModels().contains(this);
    }

    /**
     * Checks if this locally registered model entity has different
     * configuration values compared to its corresponding cached API model in
     * the provider.
     *
     * @return true if any field value differs, false if identical or no cached
     * API model is available.
     * @throws IllegalStateException if called on an unregistered model.
     */
    public boolean hasDiscrepancy() {
        if (!isRegistered()) {
            throw new IllegalStateException("hasDiscrepancy should only be called in locally registered models");
        }
        AbstractModel other = provider.getCachedApiModel(getModelId());
        if (other == null) {
            return false;
        }
        return !Objects.equals(getDisplayName(), other.getDisplayName())
                || !Objects.equals(getDescription(), other.getDescription())
                || !Objects.equals(getVersion(), other.getVersion())
                || !Objects.equals(getMaxInputTokens(), other.getMaxInputTokens())
                || !Objects.equals(getMaxOutputTokens(), other.getMaxOutputTokens())
                || !Objects.equals(getDefaultTemperature(), other.getDefaultTemperature())
                || !Objects.equals(getDefaultTopP(), other.getDefaultTopP())
                || !Objects.equals(getDefaultTopK(), other.getDefaultTopK())
                || !Objects.equals(getSupportedResponseModalities(), other.getSupportedResponseModalities())
                || !Objects.equals(getSupportedActions(), other.getSupportedActions())
                || !Objects.equals(StringUtils.trimToNull(getBenchmarks()), StringUtils.trimToNull(other.getBenchmarks()));
    }

    /**
     * Resets this locally registered model entity from its cached API model
     * counterpart and persists changes to disk.
     *
     * @throws IOException if persisting the updated model fails.
     * @throws IllegalStateException if this model is not registered or no
     * cached API model is available.
     */
    public synchronized void resetFromApi() throws IOException {
        if (!isRegistered()) {
            throw new IllegalStateException("resetFromApi should only be called in locally registered models");
        }
        AbstractModel other = provider.getCachedApiModel(getModelId());
        if (other == null) {
            throw new IllegalStateException("No cached API model available for ID: " + getModelId());
        }
        other.setTokenizerType(this.getTokenizerType());
        provider.removeModel(this);
        provider.addModel(other);
    }

    /**
     * Converts a model ID into a safe filename with .kryo extension.
     *
     * @param modelId The raw model ID string.
     * @return A safe filename for disk storage.
     */
    public static String toSafeModelFileName(String modelId) {
        if (modelId == null || modelId.isBlank()) {
            return "unknown_model.kryo";
        }
        return modelId.replace('/', '_')
                .replace('\\', '_')
                .replace(':', '_')
                .replace('*', '_')
                .replace('?', '_')
                .replace('"', '_')
                .replace('<', '_')
                .replace('>', '_')
                .replace('|', '_') + ".kryo";
    }

    /**
     * Persists this model entity directly to disk in its parent provider's
     * models directory
     * (~/.anahata/asi/&lt;provider&gt;/models/&lt;model_id&gt;.kryo).
     *
     * @throws IOException If creating the directory or saving the file fails.
     */
    public synchronized void persist() throws IOException {
        if (provider == null) {
            throw new IllegalStateException("Cannot persist model '" + getModelId() + "' because parent provider is null");
        }
        String id = getModelId();
        if (id == null || id.isBlank()) {
            throw new IllegalStateException("Cannot persist model because model ID is null or blank");
        }
        Path targetFile = provider.getModelsDirectory().resolve(toSafeModelFileName(id));
        KryoUtils.saveToFile(this, targetFile);
        log.debug("Persisted model '{}' to {}", id, targetFile);
    }

    /**
     * Deletes the persisted .kryo file for this model from disk and removes it
     * from its parent provider.
     *
     * @throws IOException If deleting the file fails.
     */
    public synchronized void remove() throws IOException {
        if (provider == null) {
            throw new IllegalStateException("Cannot remove model '" + getModelId() + "' because parent provider is null");
        }
        String id = getModelId();
        if (id == null || id.isBlank()) {
            throw new IllegalStateException("Cannot remove model because model ID is null or blank");
        }
        Path targetFile = provider.getModelsDirectory().resolve(toSafeModelFileName(id));
        Files.deleteIfExists(targetFile);
        log.info("Deleted persisted model file for '{}' at {}", id, targetFile);
        provider.removeModel(this);
    }

    /**
     * Gets the effective tokenizer type for this model.
     *
     * @return The model's tokenizer if set, otherwise the parent provider's
     * tokenizer.
     */
    public TokenizerType getTokenizerType() {
        return tokenizerType != null ? tokenizerType : getProvider().getTokenizerType();
    }

    /**
     * Counts the number of tokens in the given text string using this model's
     * specific tokenizer.
     *
     * @param text The text to count tokens for.
     * @return The number of tokens, or 0 if the text is null or empty.
     */
    public abstract int countTokens(String text);

    /**
     * Parses the page count of a PDF document using Apache PDFBox.
     *
     * @param data The raw PDF bytes.
     * @return The number of pages, or a fallback estimate if parsing fails.
     */
    public static int getPdfPageCount(byte[] data) {
        if (data == null || data.length == 0) {
            return 0;
        }
        try (PDDocument doc = PDDocument.load(data)) {
            return Math.max(1, doc.getNumberOfPages());
        } catch (Exception ex) {
            log.warn("Failed to parse PDF page count with PDFBox, falling back to estimation", ex);
            return Math.max(1, data.length / 50_000);
        }
    }

    /**
     * Calculates the multimodal token count for a PDF document.
     * Default implementation uses Google Gemini's standard medium resolution rate (560 tokens per page).
     * Subclasses override to provide provider-specific billing rates.
     *
     * @param data The raw PDF bytes.
     * @return The calculated token count.
     */
    public int countPdfTokens(byte[] data) {
        return getPdfPageCount(data) * 560;
    }

    /**
     * Counts the number of tokens consumed by the given tool call in the
     * context window.
     * <p>
     * Model subclasses override this method to serialize the tool call into its
     * exact wire-format (JSON, Protobuf, etc.) to ensure 100% accurate billing.
     * </p>
     *
     * @param toolCall The tool call to count tokens for.
     * @return The precise token count.
     */
    public abstract int countTokens(AbstractToolCall<?, ?> toolCall);

    /**
     * Counts the number of tokens consumed by raw binary data based on its MIME
     * type and model-specific multimodal billing rules.
     * <p>
     * This generic signature provides complete decoupling from domain part
     * classes, allowing the model to tokenize any binary payload (such as blob
     * parts or tool attachments).
     * </p>
     *
     * @param mimeType The MIME type of the binary data (e.g. "image/png").
     * @param data The raw binary data.
     * @return The precise token count, or 0 if no model is active or the data
     * is null.
     */
    public abstract int countTokens(byte[] data, String mimeType);

    /**
     * Counts the number of tokens consumed by the given tool execution
     * response.
     * <p>
     * Model subclasses override this to serialize the response into its exact
     * wire-format (Protobuf FunctionResponse, JSON, etc.) to ensure 100%
     * accurate billing.
     * </p>
     *
     * @param toolResponse The tool response to count tokens for.
     * @return The exact number of tokens.
     */
    public abstract int countTokens(AbstractToolResponse<?> toolResponse);

    /**
     * Gets the unique identifier for this model (e.g.,
     * "models/gemini-1.5-pro").
     *
     * @return The model ID.
     */
    public abstract String getModelId();

    /**
     * Delegate method to get the id of this models provider.
     *
     * @return The unique ID of the provider.
     */
    public final String getProviderId() {
        return getProvider().getProviderId();
    }

    // --- Abstract Capability Methods ---
    /**
     * Checks if this model supports native function calling (tools).
     *
     * @return true if supported.
     */
    public abstract boolean isSupportsFunctionCalling();

    /**
     * Checks if this model supports content generation.
     *
     * @return true if supported.
     */
    public abstract boolean isSupportsContentGeneration();

    /**
     * Checks if this model supports batch embedding generation.
     *
     * @return true if supported.
     */
    public abstract boolean isSupportsBatchEmbeddings();

    /**
     * Checks if this model supports single content embedding generation.
     *
     * @return true if supported.
     */
    public abstract boolean isSupportsEmbeddings();

    /**
     * Checks if this model supports content caching.
     *
     * @return true if supported.
     */
    public abstract boolean isSupportsCachedContent();

    /**
     * Checks if this model supports full-duplex bidirectional live streaming sessions
     * (speech and real-time multimodal interaction over WebSockets).
     *
     * @return {@code true} if live streaming is supported by this model.
     */
    public boolean isSupportsLive() {
        return false;
    }

    /**
     * Opens an active, full-duplex live session with the model over a persistent bidirectional stream.
     *
     * @param config The live session configuration.
     * @param listener The event listener for incoming server messages, audio, and tool calls.
     * @return The active {@link LiveSession} instance.
     * @throws UnsupportedOperationException if live streaming is not supported by this model.
     * @throws Exception if establishing the live connection fails.
     */
    public LiveSession openLiveSession(LiveSessionConfig config, LiveSessionListener listener) throws Exception {
        throw new UnsupportedOperationException("Live sessions are not supported by model: " + getModelId());
    }

    /**
     * Gets the list of pre-built speech synthesis voices supported by this model.
     * Default implementation returns an empty list.
     *
     * @return List of voice identifier strings.
     */
    public List<String> getSupportedVoiceNames() {
        return Collections.emptyList();
    }

    /**
     * Gets the list of avatar configurations or preset names supported by this model.
     * Default implementation returns an empty list.
     *
     * @return List of avatar identifier strings.
     */
    public List<String> getSupportedAvatarNames() {
        return Collections.emptyList();
    }

    /**
     * Checks if this model matches a search query (regex or substring) AND all
     * target response modalities.
     *
     * @param queryPattern Optional compiled regex pattern to match against
     * model attributes. If null, matches all.
     * @param targetModalities Optional set of required response modalities. If
     * not empty, the model must support ALL specified modalities.
     * @return true if the model satisfies all active criteria (AND logic).
     */
    public boolean matches(Pattern queryPattern, Set<ResponseModality> targetModalities) {
        if (queryPattern != null) {
            String id = getModelId() != null ? getModelId() : "";
            String name = getDisplayName() != null ? getDisplayName() : "";
            String desc = getDescription() != null ? getDescription() : "";
            String actions = getSupportedActions() != null ? String.join(" ", getSupportedActions()) : "";
            String provName = getProvider() != null ? getProvider().getDisplayName() : "";
            String provUuid = getProvider() != null ? getProvider().getUuid() : "";
            String version = getVersion() != null ? getVersion() : "";
            String mods = getSupportedResponseModalities() != null
                    ? getSupportedResponseModalities().stream().map(Enum::name).collect(Collectors.joining(" "))
                    : "";

            boolean queryMatch = queryPattern.matcher(id).find()
                    || queryPattern.matcher(name).find()
                    || queryPattern.matcher(desc).find()
                    || queryPattern.matcher(actions).find()
                    || queryPattern.matcher(provName).find()
                    || queryPattern.matcher(provUuid).find()
                    || queryPattern.matcher(version).find()
                    || queryPattern.matcher(mods).find();

            if (!queryMatch) {
                return false;
            }
        }

        if (targetModalities != null && !targetModalities.isEmpty()) {
            List<ResponseModality> supported = getSupportedResponseModalities();
            if (supported == null || !supported.containsAll(targetModalities)) {
                return false;
            }
        }

        return true;
    }

    /**
     * Gets the list of server-side tools available for this model.
     *
     * @return A list of available server tools.
     */
    public abstract List<ServerTool> getAvailableServerTools();

    /**
     * Gets the list of server-side tools that should be enabled by default for
     * this model.
     *
     * @return The list of default server tools.
     */
    public abstract List<ServerTool> getDefaultServerTools();

    /**
     * The core method for interacting with an AI model. It takes a
     * configuration object and a list of messages and returns a standardized
     * Response.
     *
     * @param request The generation request containing config and history.
     * @return A standardized {@link Response} object.
     */
    public abstract Response generateContent(GenerationRequest request);

    /**
     * Generates content asynchronously using token streaming.
     *
     * @param request The generation request containing config and history.
     * @param observer The observer that will receive the streaming response
     * chunks.
     */
    public abstract void generateContentStream(GenerationRequest request, StreamObserver<Response<? extends AbstractModelMessage>> observer);

    /**
     * Gets the provider-specific JSON representation of a tool's declaration.
     * This is used by the UI to show exactly what is being sent to the model.
     *
     * @param tool The tool to inspect.
     * @param config The request configuration (e.g. to check useNativeSchemas).
     * @return The JSON string representing the tool declaration.
     */
    public abstract String getToolDeclarationJson(AbstractTool<?, ?> tool, RequestConfig config);

    /**
     * Returning the display name
     *
     * @return the display name
     */
    @Override
    public String toString() {
        return getDisplayName();
    }

    /**
     * Formats this model as a Markdown table row for model listing and
     * discovery tools.
     *
     * @return A Markdown row representing this model.
     */
    public String toMarkupRow() {
        String provUuid = getProvider() != null ? getProvider().getUuid() : "N/A";
        String id = getModelId();
        String displayName = getDisplayName() != null && !getDisplayName().isBlank() ? getDisplayName() : "N/A";
        String enabledStr = isEnabled() ? "✅ YES" : "❌ NO";
        String version = getVersion() != null && !getVersion().isBlank() ? getVersion() : "N/A";
        String modalities = getSupportedResponseModalities() != null && !getSupportedResponseModalities().isEmpty()
                ? getSupportedResponseModalities().stream().map(Enum::name).collect(Collectors.joining(", ")) : "TEXT";
        String inTokens = getMaxInputTokens() != null ? String.valueOf(getMaxInputTokens()) : "N/A";
        String outTokens = getMaxOutputTokens() != null ? String.valueOf(getMaxOutputTokens()) : "N/A";
        String actions = getSupportedActions() != null && !getSupportedActions().isEmpty()
                ? String.join(", ", getSupportedActions()) : "N/A";
        String benchmarksCol = StringUtils.isNotBlank(benchmarks)
                ? benchmarks.replace("\n", " ").replace("|", "\\|").trim() : "N/A";
        String desc = getDescription() != null && !getDescription().isBlank() ? getDescription().replace("\n", " ").trim() : "N/A";

        return "| " + provUuid
                + " | " + id
                + " | " + displayName
                + " | " + enabledStr
                + " | " + version
                + " | " + modalities
                + " | " + inTokens
                + " | " + outTokens
                + " | " + actions
                + " | " + benchmarksCol
                + " | " + desc
                + " |\n";
    }
}
