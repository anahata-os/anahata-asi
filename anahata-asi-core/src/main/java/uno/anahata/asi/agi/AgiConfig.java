/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi;

import java.net.URI;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.UUID;
import lombok.AccessLevel;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import uno.anahata.asi.AbstractAsiContainer;
import uno.anahata.asi.agi.context.RagExecutionMode;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;
import uno.anahata.asi.agi.provider.AbstractAiProvider;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.ModelRef;
import uno.anahata.asi.agi.resource.handle.PathHandle;
import uno.anahata.asi.agi.resource.handle.ResourceHandle;
import uno.anahata.asi.toolkit.resources.Resources;
import uno.anahata.asi.agi.resource.handle.UrlHandle;
import uno.anahata.asi.toolkit.AsiContainer;
import uno.anahata.asi.toolkit.Audio;
import uno.anahata.asi.toolkit.History;
import uno.anahata.asi.toolkit.Host;
import uno.anahata.asi.toolkit.Session;
import uno.anahata.asi.toolkit.java.Java;
import uno.anahata.asi.toolkit.shell.Shell;

/**
 * The definitive configuration blueprint for an individual Agi session.
 * <p>
 * Defines the operational parameters, enabled toolkits, AI providers, and
 * context management policies. This class serves as the 'DNA' of an Agi,
 * ensuring architectural consistency and facilitating model-agnostic
 * orchestration across session restarts.
 * </p>
 *
 * @author anahata
 */
@Getter
@Setter
public class AgiConfig extends BasicPropertyChangeSource {

    /**
     * A reference to the global, application-wide configuration.
     */
    @NonNull
    @Setter(AccessLevel.NONE)
    private transient AbstractAsiContainer asiContainer;

    /**
     * The unique identifier for this specific agi session.
     */
    @NonNull
    private String sessionId;

    /**
     * The UUID of the AGI that spawned this session, if any.
     */
    private String parentUuid;

    /**
     * A late-binding reference to the parent Agi. Set during Agi construction.
     */
    @Setter
    private Agi agi;

    /**
     * Container-scoped soft reference to the currently selected AI model for
     * this session.
     */
    private ModelRef selectedModelRef;


    /**
     * The list of AI provider UUIDs available for this agi session.
     */
    private List<String> providerUuids = new ArrayList<>();

    /**
     * The list of tool classes to be used in this agi session.
     */
    private final List<Class<?>> toolClasses = new ArrayList<>();

    //<editor-fold defaultstate="collapsed" desc="Session Loop">
    /**
     * If true, local Java tools are enabled.
     */
    @Setter(AccessLevel.NONE)
    private boolean localToolsEnabled = true;

    /**
     * If true, server-side tools (like Google Search) are enabled.
     */
    @Setter(AccessLevel.NONE)
    private boolean hostedToolsEnabled = false;

    /**
     * If true, the agi loop will automatically re-prompt the model after
     * executing tools.
     */
    private boolean autoReplyTools = true;

    /**
     * If true, token streaming is enabled for model responses.
     */
    private boolean streaming = true;

    /**
     * If true, the model is requested to include its internal thought process
     * in the response.
     */
    private boolean includeThoughts = true;

    /**
     * If true, thought parts are initially expanded in the UI.
     */
    private boolean expandThoughts = false;
    /**
     * Preference for expanding tool calls in the UI.
     */
    private ExpandToolsPreference expandTools = ExpandToolsPreference.NONE;

    /**
     * The maximum number of times to retry an API call on failure.
     */
    private int apiMaxRetries = 22;

    /**
     * The initial delay in milliseconds before the first retry.
     */
    private long apiInitialDelayMillis = 2000;

    /**
     * The maximum delay in milliseconds between retries.
     */
    private long apiMaxDelayMillis = 30000;
    //</editor-fold>

    //<editor-fold defaultstate="collapsed" desc="Context Management">
    /**
     * The number of consecutive turns a context provider's content must remain
     * byte-identical before being automatically promoted from the prompt suffix
     * (Zone 3) to the stable prompt prefix (Zone 1). Defaults to 3.
     */
    private int stabilityPromotionTurns = 3;

    /**
     * The execution strategy for assembling the RAG message (PARALLEL or SEQUENTIAL).
     */
    private RagExecutionMode ragExecutionMode = RagExecutionMode.PARALLEL;

    /**
     * Fallback context window token threshold used when no model is selected or the
     * selected model does not report a {@code maxInputTokens} limit.
     */
    public static final int DEFAULT_FALLBACK_TOKEN_THRESHOLD = 1_000_000;

    /**
     * Optional user override for the maximum number of tokens allowed in the context window.
     * A value of {@code 0} (default) defers automatically to the active model's
     * {@link AbstractModel#getMaxInputTokens()}.
     */
    private int tokenThreshold = 0;

    /**
     * The default maximum depth a BlobPart should be kept in context.
     */
    private int defaultBlobPartMaxDepth = 8;

    /**
     * The default maximum depth a ToolResponse should be kept in context.
     */
    private int defaultToolMaxDepth = 12;

    /**
     * The default maximum depth a model thought should be kept in context.
     */
    private int defaultThoughtPartMaxDepth = 6;

    /**
     * The default maximum depth a TextPart should be kept in context.
     */
    private int defaultTextPartMaxDepth = 108;

    /**
     * The default maximum depth a model code execution part should be kept in context.
     */
    private int defaultModelCodeExecutionMaxDepth = 8;

    /**
     * The default maximum depth a web search call part should be kept in context.
     */
    private int defaultWebSearchMaxDepth = 8;

    /**
     * The default maximum depth a generic server-side hosted tool call/result
     * part should be kept in context.
     */
    private int defaultHostedToolMaxDepth = 8;
    //</editor-fold>

        {
        // Pre-populate with core, essential tools.
        toolClasses.add(AsiContainer.class);
        toolClasses.add(Session.class);
        toolClasses.add(History.class);
        toolClasses.add(Resources.class);
        toolClasses.add(Java.class);
        toolClasses.add(Shell.class);
        toolClasses.add(Audio.class);
        toolClasses.add(Host.class);
    }

    /**
     * Constructs a new AgiConfig with a randomly generated session ID.
     *
     * @param asiConfig The global AI configuration.
     */
    public AgiConfig(@NonNull AbstractAsiContainer asiConfig) {
        this(asiConfig, UUID.randomUUID().toString());
    }

    /**
     * Constructs a new AgiConfig with a specific session ID.
     *
     * @param asiConfig The global AI configuration.
     * @param sessionId The unique session ID.
     */
    public AgiConfig(@NonNull AbstractAsiContainer asiConfig, @NonNull String sessionId) {
        this.asiContainer = asiConfig;
        this.sessionId = sessionId;

        // Populate available providers from the container's registry
        for (AbstractAiProvider provider : asiConfig.getAllProviders()) {
            if (provider.isEnabled()) {
                providerUuids.add(provider.getUuid());
            }
        }
    }

    /**
     * Binds this configuration to its owning {@link AbstractAsiContainer} and
     * propagates the binding to {@link #selectedModelRef}.
     *
     * @param asiContainer The owning ASI container.
     */
    public void setAsiContainer(@NonNull AbstractAsiContainer asiContainer) {
        this.asiContainer = asiContainer;
        if (this.selectedModelRef != null) {
            this.selectedModelRef.bind(asiContainer);
        }
    }

    /**
     * Sets the selected {@link ModelRef}, binds it to this configuration's
     * container, and fires a property change event.
     *
     * @param selectedModelRef The container-scoped model reference, or
     * {@code null}.
     */
    public void setSelectedModelRef(ModelRef selectedModelRef) {
        if (selectedModelRef != null && this.asiContainer != null) {
            selectedModelRef.bind(this.asiContainer);
        }
        ModelRef old = this.selectedModelRef;
        if (!Objects.equals(old, selectedModelRef)) {
            this.selectedModelRef = selectedModelRef;
            propertyChangeSupport.firePropertyChange("selectedModelRef", old, selectedModelRef);
        }
    }

    /**
     * Convenience helper setting {@link #selectedModelRef} from provider UUID
     * and model ID strings bound to this configuration's container.
     *
     * @param modelId The model identifier.
     * @param providerUuid The provider UUID.
     */
    public void setSelectedModel(String providerUuid, String modelId) {
        setSelectedModelRef(new ModelRef(this.asiContainer, providerUuid, modelId));
    }
    /**
     * Sets whether tool calls should be auto-replied and fires a property change event.
     * @param autoReplyTools true to enable auto-reply.
     */
    public void setAutoReplyTools(boolean autoReplyTools) {
        boolean old = this.autoReplyTools;
        if (old != autoReplyTools) {
            this.autoReplyTools = autoReplyTools;
            propertyChangeSupport.firePropertyChange("autoReplyTools", old, autoReplyTools);
        }
    }

    /**
     * Sets whether streaming is enabled and fires a property change event.
     * @param streaming true to enable streaming.
     */
    public void setStreaming(boolean streaming) {
        boolean old = this.streaming;
        if (old != streaming) {
            this.streaming = streaming;
            propertyChangeSupport.firePropertyChange("streaming", old, streaming);
        }
    }

    /**
     * Sets whether thoughts should be included and fires a property change event.
     * @param includeThoughts true to include thoughts.
     */
    public void setIncludeThoughts(boolean includeThoughts) {
        boolean old = this.includeThoughts;
        if (old != includeThoughts) {
            this.includeThoughts = includeThoughts;
            propertyChangeSupport.firePropertyChange("includeThoughts", old, includeThoughts);
        }
    }

    /**
     * Sets the tool expansion preference and fires a property change event.
     * @param expandTools The expansion preference.
     */
    public void setExpandTools(ExpandToolsPreference expandTools) {
        ExpandToolsPreference old = this.expandTools;
        if (old != expandTools) {
            this.expandTools = expandTools;
            propertyChangeSupport.firePropertyChange("expandTools", old, expandTools);
        }
    }

    /**
     * Sets whether thoughts should be expanded and fires a property change event.
     * @param expandThoughts true to expand thoughts.
     */
    public void setExpandThoughts(boolean expandThoughts) {
        boolean old = this.expandThoughts;
        if (old != expandThoughts) {
            this.expandThoughts = expandThoughts;
            propertyChangeSupport.firePropertyChange("expandThoughts", old, expandThoughts);
        }
    }

    /**
     * Sets the max API retries and fires a property change event.
     * @param apiMaxRetries The maximum number of retries.
     */
    public void setApiMaxRetries(int apiMaxRetries) {
        int old = this.apiMaxRetries;
        if (old != apiMaxRetries) {
            this.apiMaxRetries = apiMaxRetries;
            propertyChangeSupport.firePropertyChange("apiMaxRetries", old, apiMaxRetries);
        }
    }

    /**
     * Sets the initial API retry delay and fires a property change event.
     * @param apiInitialDelayMillis The initial delay in milliseconds.
     */
    public void setApiInitialDelayMillis(long apiInitialDelayMillis) {
        long old = this.apiInitialDelayMillis;
        if (old != apiInitialDelayMillis) {
            this.apiInitialDelayMillis = apiInitialDelayMillis;
            propertyChangeSupport.firePropertyChange("apiInitialDelayMillis", old, apiInitialDelayMillis);
        }
    }

    /**
     * Sets the max API retry delay and fires a property change event.
     * @param apiMaxDelayMillis The maximum delay in milliseconds.
     */
    public void setApiMaxDelayMillis(long apiMaxDelayMillis) {
        long old = this.apiMaxDelayMillis;
        if (old != apiMaxDelayMillis) {
            this.apiMaxDelayMillis = apiMaxDelayMillis;
            propertyChangeSupport.firePropertyChange("apiMaxDelayMillis", old, apiMaxDelayMillis);
        }
    }

    /**
     * Sets the stability promotion turns threshold and fires a property change event.
     * @param stabilityPromotionTurns The number of turns required for promotion.
     */
    public void setStabilityPromotionTurns(int stabilityPromotionTurns) {
        int old = this.stabilityPromotionTurns;
        if (old != stabilityPromotionTurns) {
            this.stabilityPromotionTurns = stabilityPromotionTurns;
            propertyChangeSupport.firePropertyChange("stabilityPromotionTurns", old, stabilityPromotionTurns);
        }
    }

    /**
     * Sets the token threshold and fires a property change event.
     * @param tokenThreshold The threshold token count.
     */
    public void setTokenThreshold(int tokenThreshold) {
        int old = this.tokenThreshold;
        if (old != tokenThreshold) {
            this.tokenThreshold = tokenThreshold;
            propertyChangeSupport.firePropertyChange("tokenThreshold", old, tokenThreshold);
        }
    }

    /**
     * Sets the RAG execution mode and fires a property change event.
     *
     * @param ragExecutionMode The new execution mode (PARALLEL or SEQUENTIAL).
     */
    public void setRagExecutionMode(RagExecutionMode ragExecutionMode) {
        RagExecutionMode old = this.ragExecutionMode;
        if (old != ragExecutionMode) {
            this.ragExecutionMode = ragExecutionMode;
            propertyChangeSupport.firePropertyChange("ragExecutionMode", old, ragExecutionMode);
        }
    }

    /**
     * Sets the default text part max depth and fires a property change event.
     * @param defaultTextPartMaxDepth The default max depth.
     */
    public void setDefaultTextPartMaxDepth(int defaultTextPartMaxDepth) {
        int old = this.defaultTextPartMaxDepth;
        if (old != defaultTextPartMaxDepth) {
            this.defaultTextPartMaxDepth = defaultTextPartMaxDepth;
            propertyChangeSupport.firePropertyChange("defaultTextPartMaxDepth", old, defaultTextPartMaxDepth);
        }
    }

    /**
     * Sets the default tool response max depth and fires a property change event.
     * @param defaultToolMaxDepth The default max depth.
     */
    public void setDefaultToolMaxDepth(int defaultToolMaxDepth) {
        int old = this.defaultToolMaxDepth;
        if (old != defaultToolMaxDepth) {
            this.defaultToolMaxDepth = defaultToolMaxDepth;
            propertyChangeSupport.firePropertyChange("defaultToolMaxDepth", old, defaultToolMaxDepth);
        }
    }

    /**
     * Sets the default blob part max depth and fires a property change event.
     * @param defaultBlobPartMaxDepth The default max depth.
     */
    public void setDefaultBlobPartMaxDepth(int defaultBlobPartMaxDepth) {
        int old = this.defaultBlobPartMaxDepth;
        if (old != defaultBlobPartMaxDepth) {
            this.defaultBlobPartMaxDepth = defaultBlobPartMaxDepth;
            propertyChangeSupport.firePropertyChange("defaultBlobPartMaxDepth", old, defaultBlobPartMaxDepth);
        }
    }

    /**
     * Sets the default thought part max depth and fires a property change event.
     * @param defaultThoughtPartMaxDepth The default max depth.
     */
    public void setDefaultThoughtPartMaxDepth(int defaultThoughtPartMaxDepth) {
        int old = this.defaultThoughtPartMaxDepth;
        if (old != defaultThoughtPartMaxDepth) {
            this.defaultThoughtPartMaxDepth = defaultThoughtPartMaxDepth;
            propertyChangeSupport.firePropertyChange("defaultThoughtPartMaxDepth", old, defaultThoughtPartMaxDepth);
        }
    }

    /**
     * Sets the default model code execution max depth and fires a property change event.
     * @param defaultModelCodeExecutionMaxDepth The default max depth.
     */
    public void setDefaultModelCodeExecutionMaxDepth(int defaultModelCodeExecutionMaxDepth) {
        int old = this.defaultModelCodeExecutionMaxDepth;
        if (old != defaultModelCodeExecutionMaxDepth) {
            this.defaultModelCodeExecutionMaxDepth = defaultModelCodeExecutionMaxDepth;
            propertyChangeSupport.firePropertyChange("defaultModelCodeExecutionMaxDepth", old, defaultModelCodeExecutionMaxDepth);
        }
    }

    /**
     * Sets the default web search max depth and fires a property change event.
     * @param defaultWebSearchMaxDepth The default max depth.
     */
    public void setDefaultWebSearchMaxDepth(int defaultWebSearchMaxDepth) {
        int old = this.defaultWebSearchMaxDepth;
        if (old != defaultWebSearchMaxDepth) {
            this.defaultWebSearchMaxDepth = defaultWebSearchMaxDepth;
            propertyChangeSupport.firePropertyChange("defaultWebSearchMaxDepth", old, defaultWebSearchMaxDepth);
        }
    }

    /**
     * Sets the default hosted server tool part max depth and fires a property
     * change event.
     *
     * @param defaultHostedToolMaxDepth The default max depth.
     */
    public void setDefaultHostedToolMaxDepth(int defaultHostedToolMaxDepth) {
        int old = this.defaultHostedToolMaxDepth;
        if (old != defaultHostedToolMaxDepth) {
            this.defaultHostedToolMaxDepth = defaultHostedToolMaxDepth;
            propertyChangeSupport.firePropertyChange("defaultHostedToolMaxDepth", old, defaultHostedToolMaxDepth);
        }
    }
    /**
     * Configures the session to utilize local Java-based toolkits independently
     * of hosted server-side tools.
     *
     * @param enabled true to enable local toolkits.
     */
    public void setLocalToolsEnabled(boolean enabled) {
        boolean oldLocal = this.localToolsEnabled;
        if (oldLocal != enabled) {
            this.localToolsEnabled = enabled;
            propertyChangeSupport.firePropertyChange("localToolsEnabled", oldLocal, enabled);
        }
    }

    /**
     * Configures the session to utilize hosted server-side tools (e.g., Google
     * Search, URL Context, Google Maps) independently of local Java toolkits.
     *
     * @param enabled true to enable server-side tools.
     */
    public void setHostedToolsEnabled(boolean enabled) {
        boolean oldServer = this.hostedToolsEnabled;
        if (oldServer != enabled) {
            this.hostedToolsEnabled = enabled;
            propertyChangeSupport.firePropertyChange("hostedToolsEnabled", oldServer, enabled);
        }
    }

    /**
     * Gets the raw configured context window token threshold override ({@code 0} means Use Model Default).
     *
     * @return The raw configured token threshold.
     */
    public int getTokenThreshold() {
        return tokenThreshold;
    }

    /**
     * Resolves the effective context window token threshold for the active session.
     * <p>
     * When {@link #tokenThreshold} is {@code <= 0}, returns the selected model's
     * {@link AbstractModel#getMaxInputTokens()} (or {@link #DEFAULT_FALLBACK_TOKEN_THRESHOLD}
     * if unavailable). When an explicit positive override is configured, caps it cleanly at
     * the selected model's input limit so smaller-window models (such as 131K Live models)
     * never display misleading 1M bars.
     * </p>
     *
     * @return The effective token threshold for context usage calculations and UI bars.
     */
    public int getEffectiveTokenThreshold() {
        AbstractModel model = agi != null ? agi.getSelectedModel() : null;
        Integer modelMax = (model != null && model.getMaxInputTokens() != null && model.getMaxInputTokens() > 0)
                ? model.getMaxInputTokens()
                : null;
        if (tokenThreshold <= 0) {
            return modelMax != null ? modelMax : DEFAULT_FALLBACK_TOKEN_THRESHOLD;
        }
        return modelMax != null ? Math.min(tokenThreshold, modelMax) : tokenThreshold;
    }

    /**
     * Creates a specialized {@link ResourceHandle} based on the URI scheme.
     * <p>
     * Supports 'file' schemes via {@link PathHandle} and fallbacks to
     * {@link UrlHandle} for remote resources.
     * </p>
     *
     * @param uri The resource URI to wrap.
     * @return A concrete handle implementation for the specified URI.
     */
    public ResourceHandle createResourceHandle(URI uri) {
        if ("file".equalsIgnoreCase(uri.getScheme())) {
            return new PathHandle(Paths.get(uri).toString());
        }
        return new UrlHandle(uri.toString());
    }

    /**
     * Convenience method to get the ASI container ID from the parent
     * {@link AbstractAsiContainer}.
     *
     * @return The ASI container ID.
     */
    public String getAsiContainerId() {
        return asiContainer.getAsiContainerId();
    }
}
