/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.live;

import java.io.Closeable;
import uno.anahata.asi.agi.message.UserMessage;
import uno.anahata.asi.agi.tool.spi.AbstractToolResponse;

/**
 * Universal domain abstraction for an active, full-duplex live session with an AI model.
 * <p>
 * Supports streaming 16kHz audio, video frames (screen or camera), discrete text prompts,
 * tool execution responses, and mid-session context updates over a persistent bidirectional connection.
 * </p>
 *
 * @author anahata
 */
public interface LiveSession extends Closeable {

    /**
     * Streams a raw 16-bit 16kHz mono PCM audio chunk to the model.
     *
     * @param pcm16kData The 16kHz PCM audio bytes.
     */
    void sendAudio(byte[] pcm16kData);

    /**
     * Streams a single video frame (JPEG-encoded) to the model.
     *
     * @param jpegData The JPEG-encoded image bytes.
     */
    void sendVideoFrame(byte[] jpegData);

    /**
     * Sends a discrete text message or user prompt into the live conversation.
     *
     * @param text The text content.
     */
    void sendText(String text);

    /**
     * Sends an interactive user message turn over the live session without modifying conversation history.
     * Useful for internal or synthetic transmissions (such as context provider document attachments).
     *
     * @param userMessage The user message containing text and attachments.
     * @param turnComplete Whether this turn should immediately trigger vocal generation (true) or silent ingestion (false).
     */
    void sendUserMessage(UserMessage userMessage, boolean turnComplete);

    /**
     * Submits an interactive user message composed by the user: closes any active model turn,
     * appends the message to canonical conversation history, and transmits it over the live channel.
     *
     * @param userMessage The user message to commit and send.
     * @param turnComplete Whether this turn should immediately trigger vocal generation (true) or silent ingestion (false).
     */
    void submitUserMessage(UserMessage userMessage, boolean turnComplete);

    /**
     * Sends the execution result of an AI tool back to the model.
     *
     * @param toolResponse The tool response instance.
     */
    void sendToolResponse(AbstractToolResponse<?> toolResponse);

    /**
     * Updates the session preamble (system instructions and/or active tool
     * declarations) mid-flight without disconnecting.
     *
     * @param updatedSystemInstruction The updated system instruction string, or
     * {@code null} to leave system instructions unchanged.
     * @param includeTools {@code true} to include the refreshed active tool
     * declarations in the update.
     */
    void sendContextUpdate(String updatedSystemInstruction, boolean includeTools);

    /**
     * Clears cached provider content hashes so the next continuous live round re-transmits all
     * active context providers (e.g. after server-side sliding window compression or manual refresh).
     */
    void clearTransmittedHashes();

    /**
     * Interrupts the model's active verbal generation (barge-in).
     */
    void interrupt();

    /**
     * Checks if the live session connection is currently active and open.
     *
     * @return true if the underlying connection is open.
     */
    boolean isActive();

    /**
     * {@inheritDoc}
     * <p>
     * Closes the live session, terminating the underlying WebSocket or network stream.
     * </p>
     */
    @Override
    void close();
}
