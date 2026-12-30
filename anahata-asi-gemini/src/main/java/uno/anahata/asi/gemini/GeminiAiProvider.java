/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.gemini;

import com.google.genai.Client;
import com.google.genai.JsonSerializable;
import com.google.genai.Pager;
import com.google.genai.types.HttpOptions;
import com.google.genai.types.ListModelsConfig;
import com.google.genai.types.Model;
import java.util.List;
import java.util.UUID;
import java.util.stream.Collectors;
import java.util.stream.StreamSupport;
import lombok.Getter;
import lombok.Setter;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.provider.AbstractAiProvider;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.TokenizerType;

/**
 * The concrete implementation of the {@code AbstractAgiProvider} for the Google
 * Gemini API. This class manages the native {@code Client} instance and handles
 * the discovery and listing of available Gemini models.
 *
 * @author anahata-gemini-pro-2.5
 */
@Getter
@Slf4j
public class GeminiAiProvider extends AbstractAiProvider {

    /**
     * Initializes global GenAI SDK constraints, raising the Jackson JSON parser string
     * length limit to prevent {@code StreamConstraintsException} on large multimodal payloads
     * (such as base64 inline images and audio).
     */
    static {
        int maxReadLength = Integer.MAX_VALUE;
        try {
            String prop = System.getProperty(JsonSerializable.MAX_READ_LENGTH_PROPERTY);
            if (prop != null && !prop.isBlank()) {
                maxReadLength = Integer.parseInt(prop);
            }
        } catch (Exception e) {
            log.warn("Failed to parse system property '{}', using default limit of {} bytes",
                    JsonSerializable.MAX_READ_LENGTH_PROPERTY, maxReadLength, e);
        }
        JsonSerializable.setMaxReadLength(maxReadLength);
    }

    /**
     * The native Google GenAI client instance. transient to prevent
     * serialization.
     */
    private transient Client client;

    /**
     * Known Google GenAI API version options exposed in provider configuration UIs.
     * The leading empty entry represents the default behavior ({@code v1beta} for AI Studio,
     * or the native SDK default for Vertex AI).
     */
    public static final List<String> SUPPORTED_API_VERSIONS = List.of("", "v1", "v1beta", "v1beta1", "v1alpha");

    /**
     * Whether this provider is configured to use Google Cloud Vertex AI instead
     * of the standard AI Studio endpoint.
     */
    @Setter
    private boolean vertex = false;

    /**
     * Optional API version override passed via {@link HttpOptions.Builder#apiVersion(String)}
     * (e.g., {@code "v1"}, {@code "v1beta"}, {@code "v1beta1"}, {@code "v1alpha"}).
     * When {@code null} or blank, AI Studio defaults to {@code "v1beta"} and Vertex AI uses the SDK default.
     */
    private String apiVersion;

    /**
     * Creates a new Gemini Provider with default settings.
     */
    public GeminiAiProvider() {
        this(UUID.randomUUID().toString(), "Google Gemini", false);
    }

    /**
     * Craetes a new Gemini Provider using the Official Google Genai Java SDK.
     *
     * @param uuid registration id
     * @param displayName the human-readable display name for this provider.
     * @param vertex if true will point to vertex express.
     */
    public GeminiAiProvider(String uuid, String displayName, boolean vertex) {
        super(uuid);
        this.vertex = vertex;
        setDisplayName(displayName);
        setDescription(vertex ? "Official Google Cloud Vertex AI client." : "Official Google Gemini API client supporting Flash, Pro, and Ultra.");
        setTokenizerType(TokenizerType.GEMINI);
        setKeysAcquisitionUri(vertex ? "https://console.cloud.google.com/agent-platform/overview" : "https://aistudio.google.com/app/apikey");
    }

    /**
     * Gets the native Gemini API client, creating it lazily if necessary.
     *
     * @return The native {@code Client} instance.
     */
    public synchronized Client getClient() {
        if (client == null) {
            HttpOptions httpOptions = buildHttpOptions();
            if (isApiKeyRequired()) {
                String apiKey = getCurrentKey();
                log.info("Got api key from " + getUuid() + " " + StringUtils.abbreviate(apiKey, 8));
                if (apiKey != null) {
                    client = Client.builder()
                            .vertexAI(vertex)
                            .apiKey(apiKey)
                            .httpOptions(httpOptions)
                            .build();
                } else {
                    throw new IllegalStateException("Could not load an API key for Gemini. Check " + getKeysFilePath());
                }
            } else {
                client = Client.builder()
                        .vertexAI(vertex)
                        .httpOptions(httpOptions)
                        .build();
            }

        }
        return client;
    }

    /**
     * Builds the {@link HttpOptions} instance applying the configured {@link #apiVersion}
     * (or default {@code v1beta} for AI Studio) and optional base URL override.
     *
     * @return The configured {@link HttpOptions} instance for the GenAI client.
     */
    private HttpOptions buildHttpOptions() {
        HttpOptions.Builder httpOpts = HttpOptions.builder();
        if (StringUtils.isNotBlank(apiVersion)) {
            httpOpts.apiVersion(apiVersion.trim());
        } else if (!vertex) {
            httpOpts.apiVersion("v1beta");
        }
        if (isBaseUrlConfigurable() && getBaseUrl() != null && !getBaseUrl().isBlank()) {
            httpOpts.baseUrl(getBaseUrl());
        }
        return httpOpts.build();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Nullifies the internal Gemini client. This forces
     * the provider to rotate to the next API key in the pool and reconstruct
     * the client on the very next generation request.
     * </p>
     */
    @Override
    public synchronized void hokusPocus() {
        super.hokusPocus();
        client = null;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Google Gemini SDK manages cloud endpoints and versioning internally;
     * user-configured base URLs are unsupported and hidden in the UI.
     * </p>
     *
     * @return {@code false} as Gemini endpoints are managed natively by the
     * GenAI SDK.
     */
    @Override
    public boolean isBaseUrlConfigurable() {
        return false;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Normalizes base URL and nullifies the cached
     * native client so changes take effect immediately.
     * </p>
     */
    @Override
    public synchronized void setBaseUrl(String baseUrl) {
        super.setBaseUrl(baseUrl);
        this.client = null;
    }

    /**
     * Sets the optional Google GenAI API version override and invalidates the cached
     * native client so subsequent requests pick up the change immediately.
     *
     * @param apiVersion The API version string (e.g. {@code "v1"}, {@code "v1beta"},
     * {@code "v1beta1"}, {@code "v1alpha"}), or {@code null}/blank for default behavior.
     */
    public synchronized void setApiVersion(String apiVersion) {
        this.apiVersion = StringUtils.trimToNull(apiVersion);
        this.client = null;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Synchronously fetches the list of available
     * Generative Models from the Google GenAI service. Each native model is
     * wrapped in a {@link GeminiModel} adapter.
     * </p>
     */
    @Override
    public List<? extends AbstractModel> listModels() {
        Pager<Model> pager = getClient().models.list(ListModelsConfig.builder().pageSize(100).build());
        return StreamSupport.stream(pager.spliterator(), false)
                .map((Model model) -> (AbstractModel) new GeminiModel(this, model))
                .collect(Collectors.toList());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Provides a template configuration for the Gemini api_keys.txt file.
     * </p>
     */
    @Override
    public String getApiKeyHint() {
        return "# Gemini API Key Configuration\n"
                + "# -----------------------------\n"
                + "# Add one key per line.\n"
                + "# Lines starting with '#' are discarded.\n"
                + "# You can put comments after each key using '//'.\n"
                + "\n"
                + "AIzaSyB1C2D3E4F5G6H7I8J9K0L1M2N3O4P5Q6R // main_key\n"
                + "AIzaSyA9B8C7D6E5F4G3H2I1J0K9L8M7N6O5P4Q // backup_key"
                + "AIzaSyB1C2D3E4F5G6H7I8J9K0L1M2N3O4P5Q6R // secodary_backup_key\n";
    }

    /*

    public static void main(String[] args) {
        Client c = new GeminiAiProvider(true).getClient();
        Chat chat = c.chats.create("gemini-3-flash-preview");
        GenerateContentResponse resp = chat.sendMessage("hi");
        System.out.println(resp);
    }*/
}
