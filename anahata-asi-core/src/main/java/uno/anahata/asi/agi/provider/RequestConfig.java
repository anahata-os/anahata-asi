/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.provider;

import com.fasterxml.jackson.annotation.JsonIgnore;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import lombok.Getter;
import lombok.Setter;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;

/**
 * The definitive, model-agnostic configuration object for a single API request.
 * It holds both the static behavioral parameters and provides live, just-in-time
 * access to dynamic request data like tools and system instructions via its
 * reference to the parent Agi.
 *
 * @author anahata-gemini-pro-2.5
 */
@Getter
@Setter
public class RequestConfig extends BasicPropertyChangeSource {

    /** The parent Agi session this configuration belongs to. */
    @JsonIgnore
    private Agi agi;

    /**
     * Constructs a new request configuration for the specified Agi.
     * @param agi The parent session.
     */
    public RequestConfig(Agi agi) {
        this.agi = agi;
    }

    //== Behavioral Parameters ==//
    /** The temperature for the request. */
    private Float temperature;
    /** The maximum number of output tokens. */
    private Integer maxOutputTokens;
    /** The top K parameter. */
    private Integer topK;
    /** The top P parameter. */
    private Float topP;
    
    /** The number of response variations to generate. */
    private Integer candidateCount = 1;

    /** The level of thinking tokens that the model should generate. */
    private ThinkingLevel thinkingLevel = ThinkingLevel.THINKING_LEVEL_UNSPECIFIED;

    /** The default media resolution for multimodal visual assets (images and PDFs). */
    private MediaResolution mediaResolution = MediaResolution.MEDIA_RESOLUTION_UNSPECIFIED;

    /** The media processing mode for multimodal video assets. */
    private MediaProcessingMode mediaProcessingMode = MediaProcessingMode.MEDIA_PROCESSING_MODE_UNSPECIFIED;

    /** The list of response modalities requested for this specific request. */
    private List<ResponseModality> responseModalities = new ArrayList<>(List.of(ResponseModality.TEXT));

    /**
     * Optional pre-built voice name for audio/TTS response synthesis (e.g.
     * {@code "Aoede"}, {@code "Puck"}, {@code "Kore"}).
     */
    private String voiceName;
    /** The list of server-side tools enabled for this specific request. */
    private List<ServerTool> enabledServerTools = new ArrayList<>();

    /** If true, the adapter should include pruned messages and parts in the API request. For debugging. */
    private boolean includePruned = false;
    
    /** If true, in-band metadata headers are injected into the prompt for history pruning purposes. */
    private boolean injectInbandMetadata = false;

    /** If true, sending a user message or content during an active Live session immediately interrupts model speech (turnComplete: true). Defaults to false. */
    private boolean interruptOnSend = false;

    /**
     * Sets the optional pre-built voice name for audio/TTS responses and fires
     * a property change event.
     *
     * @param voiceName The pre-built voice name, or {@code null} for model
     * default.
     */
    public void setVoiceName(String voiceName) {
        String old = this.voiceName;
        if (!Objects.equals(old, voiceName)) {
            this.voiceName = voiceName;
            propertyChangeSupport.firePropertyChange("voiceName", old, voiceName);
        }
    }
    /**
     * Sets whether sending a message during an active Live session interrupts the model and fires a property change event.
     *
     * @param interruptOnSend true to interrupt model speech on send.
     */
    public void setInterruptOnSend(boolean interruptOnSend) {
        boolean old = this.interruptOnSend;
        if (old != interruptOnSend) {
            this.interruptOnSend = interruptOnSend;
            propertyChangeSupport.firePropertyChange("interruptOnSend", old, interruptOnSend);
        }
    }

    /**
     * Sets the default media resolution for multimodal visual assets and fires a property change event.
     *
     * @param mediaResolution The new media resolution.
     */
    public void setMediaResolution(MediaResolution mediaResolution) {
        MediaResolution old = this.mediaResolution;
        if (old != mediaResolution) {
            this.mediaResolution = mediaResolution;
            propertyChangeSupport.firePropertyChange("mediaResolution", old, mediaResolution);
        }
    }

    /**
     * Sets the media processing mode for multimodal video assets and fires a property change event.
     *
     * @param mediaProcessingMode The new media processing mode.
     */
    public void setMediaProcessingMode(MediaProcessingMode mediaProcessingMode) {
        MediaProcessingMode old = this.mediaProcessingMode;
        if (old != mediaProcessingMode) {
            this.mediaProcessingMode = mediaProcessingMode;
            propertyChangeSupport.firePropertyChange("mediaProcessingMode", old, mediaProcessingMode);
        }
    }

    /**
     * Sets whether in-band metadata headers should be injected into the prompt and fires a property change event.
     *
     * @param injectInbandMetadata true to enable in-band metadata injection.
     */
    public void setInjectInbandMetadata(boolean injectInbandMetadata) {
        boolean old = this.injectInbandMetadata;
        if (old != injectInbandMetadata) {
            this.injectInbandMetadata = injectInbandMetadata;
            propertyChangeSupport.firePropertyChange("injectInbandMetadata", old, injectInbandMetadata);
        }
    }
    
    /** 
     * Whether to use the native provider Schema objects for tool parameters
     * and responses, or to use our custom, purified JSON schemas.
     * Defaults to false (using custom schemas).
     */
    private boolean useNativeSchemas = false;

    //== Provider-Accurate Metadata (Set by Adapters) ==//
    /** The total token count of the system instructions as reported by the provider. */
    private int systemInstructionsTokenCount;
    /** The raw JSON representation of the system instructions. */
    private String systemInstructionsRawJson;

    //== Live Data Getters ==//
    /**
     * Gets the system instructions for this request, assembled just-in-time
     * by the ContextManager.
     * @return A list of TextParts representing the system instructions.
     */
    public List<String> getSystemInstructions() {
        return agi.getContextManager().getSystemInstructions();
    }

    /**
     * Gets the local Java tools enabled for this request, determined just-in-time
     * from the session configuration. Can be active alongside server-side tools.
     * @return A list of AbstractTools, or null if local tools are disabled.
     */
    public List<? extends AbstractTool> getLocalTools() {
        if (agi.getConfig().isLocalToolsEnabled()) {
            return agi.getToolManager().getEnabledTools();
        }
        return null;
    }

    /**
     * Checks if server-side tools (like Google Search) are enabled for this request.
     * @return true if server tools are enabled.
     */
    public boolean isServerToolsEnabled() {
        return agi.getConfig().isHostedToolsEnabled();
    }
}
