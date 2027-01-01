/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.live;

import java.util.List;
import uno.anahata.asi.agi.message.ResponseUsageMetadata;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;

/**
 * Callback listener interface for incoming server events during an active {@link LiveSession}.
 *
 * @author anahata
 */
public interface LiveSessionListener {

    /**
     * Invoked when the live session connection is established and the setup handshake completes.
     */
    void onConnected();

    /**
     * Invoked when the model streams synthesized 24kHz raw PCM audio for playback.
     *
     * @param pcm24kData The 24kHz PCM audio bytes.
     */
    void onAudioOutput(byte[] pcm24kData);

    /**
     * Invoked when the real-time textual transcript of the model's spoken words or thought deltas arrives.
     *
     * @param textDelta The text chunk.
     * @param isThought Whether this text delta represents model reasoning/thinking.
     */
    void onTextDelta(String textDelta, boolean isThought);

    /**
     * Invoked when the real-time Speech-to-Text (STT) transcript of the user's spoken words arrives.
     *
     * @param userTranscriptDelta The transcribed user speech chunk.
     */
    void onUserTranscriptionDelta(String userTranscriptDelta);

    /**
     * Invoked when the model initiates one or more tool calls.
     *
     * @param toolCalls The list of tool calls requested by the model.
     */
    void onToolCalls(List<AbstractToolCall<?, ?>> toolCalls);

    /**
     * Invoked when the model completes its conversational turn.
     */
    void onTurnComplete();

    /**
     * Invoked when the user interrupts the model mid-speech (barge-in).
     */
    void onInterrupted();

    /**
     * Invoked when live token usage and sliding window metrics are updated by the server.
     *
     * @param usageMetadata The comprehensive token usage metadata including prompt, candidate, cached, and thought tokens.
     */
    void onTokenUsageUpdate(ResponseUsageMetadata usageMetadata);

    /**
     * Invoked when an unhandled network or protocol error occurs.
     *
     * @param throwable The causal error.
     */
    void onError(Throwable throwable);

    /**
     * Invoked when the live session connection is closed.
     *
     * @param statusCode The WebSocket closure status code.
     * @param reason The descriptive reason for closure.
     */
    void onClosed(int statusCode, String reason);
}
