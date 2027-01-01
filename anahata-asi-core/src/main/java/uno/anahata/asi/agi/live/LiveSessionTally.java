/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.live;

import java.io.Serializable;
import lombok.Getter;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;

/**
 * Real-time metabolic accounting ledger for an active {@link LiveSession}.
 * <p>
 * Tracks cumulative volume, frame counts, and token estimates across all live
 * communication pipes, maintaining separate tallies for background system instruction
 * updates and tool definition updates.
 * </p>
 *
 * @author anahata
 */
@Getter
public class LiveSessionTally extends BasicPropertyChangeSource implements Serializable {

    /**
     * Total number of system instruction preamble updates sent mid-flight.
     */
    private int systemInstructionUpdates = 0;

    /**
     * Estimated cumulative tokens consumed by system instruction preamble updates.
     */
    private int systemInstructionTokens = 0;

    /**
     * Total number of tool definition schema updates sent mid-flight.
     */
    private int toolDefinitionUpdates = 0;

    /**
     * Estimated cumulative tokens consumed by tool definition schema updates.
     */
    private int toolDefinitionTokens = 0;

    /**
     * Total raw audio bytes streamed on the audio input pipe.
     */
    private long audioBytesSent = 0;

    /**
     * Estimated cumulative tokens consumed by microphone audio chunks.
     */
    private int audioTokens = 0;

    /**
     * Total number of video frames (screen/webcam) streamed on the video pipe.
     */
    private long videoFramesSent = 0;

    /**
     * Estimated cumulative tokens consumed by video frames.
     */
    private int videoTokens = 0;

    /**
     * Total number of text characters streamed or sent on the text pipe.
     */
    private long textCharsSent = 0;

    /**
     * Estimated cumulative tokens consumed by discrete text prompts and context turns.
     */
    private int textTokens = 0;

    /**
     * Total number of tool execution responses dispatched to the server.
     */
    private int toolResponsesDispatched = 0;

    /**
     * Estimated cumulative tokens consumed by function responses.
     */
    private int toolTokens = 0;

    /**
     * Records a system instruction update and fires a property change event.
     *
     * @param tokens The estimated tokens in the update.
     */
    public synchronized void recordSystemInstructionUpdate(int tokens) {
        this.systemInstructionUpdates++;
        this.systemInstructionTokens += tokens;
        propertyChangeSupport.firePropertyChange("systemInstructionUpdates", systemInstructionUpdates - 1, systemInstructionUpdates);
    }

    /**
     * Records a tool definition update and fires a property change event.
     *
     * @param tokens The estimated tokens in the update.
     */
    public synchronized void recordToolDefinitionUpdate(int tokens) {
        this.toolDefinitionUpdates++;
        this.toolDefinitionTokens += tokens;
        propertyChangeSupport.firePropertyChange("toolDefinitionUpdates", toolDefinitionUpdates - 1, toolDefinitionUpdates);
    }

    /**
     * Records an audio chunk transmission.
     *
     * @param bytes The raw PCM byte count.
     * @param tokens The estimated token cost.
     */
    public synchronized void recordAudio(int bytes, int tokens) {
        this.audioBytesSent += bytes;
        this.audioTokens += tokens;
        propertyChangeSupport.firePropertyChange("audioBytesSent", audioBytesSent - bytes, audioBytesSent);
    }

    /**
     * Records a video frame transmission.
     *
     * @param tokens The estimated token cost for the frame.
     */
    public synchronized void recordVideoFrame(int tokens) {
        this.videoFramesSent++;
        this.videoTokens += tokens;
        propertyChangeSupport.firePropertyChange("videoFramesSent", videoFramesSent - 1, videoFramesSent);
    }

    /**
     * Records a text turn or chunk transmission.
     *
     * @param chars The character count sent.
     * @param tokens The estimated token cost.
     */
    public synchronized void recordText(int chars, int tokens) {
        this.textCharsSent += chars;
        this.textTokens += tokens;
        propertyChangeSupport.firePropertyChange("textCharsSent", textCharsSent - chars, textCharsSent);
    }

    /**
     * Records a function response dispatch.
     *
     * @param tokens The estimated token cost for the response.
     */
    public synchronized void recordToolResponse(int tokens) {
        this.toolResponsesDispatched++;
        this.toolTokens += tokens;
        propertyChangeSupport.firePropertyChange("toolResponsesDispatched", toolResponsesDispatched - 1, toolResponsesDispatched);
    }

    /**
     * Calculates the estimated total cumulative tokens transmitted across all pipes.
     *
     * @return The total token count.
     */
    public synchronized int getTotalTransmittedTokens() {
        return systemInstructionTokens + toolDefinitionTokens + audioTokens + videoTokens + textTokens + toolTokens;
    }
}
