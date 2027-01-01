/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.live;

import java.io.Serializable;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import uno.anahata.asi.agi.Agi;

/**
 * Configuration blueprint for an active, full-duplex {@link LiveSession}.
 * <p>
 * Encapsulates parameters that apply exclusively to bidirectional live sessions:
 * speech synthesis voices, avatar mode, history replay policy on connect, video frame
 * cadence, acoustic echo cancellation (AEC) barge-in gating, and server-side sliding
 * window compression. General generation parameters (temperature, topP, topK,
 * maxOutputTokens, thinkingLevel, mediaResolution) are inherited directly from
 * {@link uno.anahata.asi.agi.provider.RequestConfig}.
 * </p>
 *
 * @author anahata
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
public class LiveSessionConfig implements Serializable {

    /**
     * Classpath resource path for the bundled default customized avatar portrait image.
     */
    public static final String DEFAULT_AVATAR_RESOURCE = "/anahata-avatar.png";

    /**
     * The name of the pre-built speech voice (e.g. "Puck", "Charon", "Kore", "Fenrir", "Aoede").
     * Defaults to "Puck".
     */
    @Builder.Default
    private String voiceName = "Puck";

    /**
     * Whether the model should detect emotions and adapt its responses accordingly.
     * Not supported by all live models (for example, {@code gemini-4-live} rejects it with code 1007).
     * Defaults to false.
     */
    @Builder.Default
    private boolean enableAffectiveDialog = false;

    /**
     * Whether the model is allowed to proactively speak up upon visual motion or events.
     * Defaults to false.
     */
    @Builder.Default
    private boolean enableProactiveVision = false;

    /**
     * The target frame rate for streaming video frames (JPEG) to the model.
     * Defaults to 1.0 FPS.
     */
    @Builder.Default
    private float videoFps = 1.0f;

    /**
     * Number of tokens in the live stream buffer that triggers server-side sliding window compression.
     * Defaults to 80,000 tokens.
     */
    @Builder.Default
    private Long slidingWindowTriggerTokens = 80000L;

    /**
     * Target token count to compress or truncate the live stream down to once the trigger threshold is reached.
     * Defaults to 40,000 tokens.
     */
    @Builder.Default
    private Long slidingWindowTargetTokens = 40000L;

    /**
     * Selects whether avatar synthesis is disabled, uses a provider prebuilt avatar, or uses a custom image.
     * Defaults to {@link AvatarMode#NONE}.
     */
    @Builder.Default
    private AvatarMode avatarMode = AvatarMode.NONE;

    /**
     * Optional pre-built avatar identifier used when {@link #avatarMode} is {@link AvatarMode#PREBUILT}.
     */
    private String avatarName;

    /**
     * Optional file path to a customized reference avatar portrait image used when {@link #avatarMode}
     * is {@link AvatarMode#CUSTOM_IMAGE}. When {@code null} or blank, {@link #DEFAULT_AVATAR_RESOURCE} is used.
     */
    private String avatarReferenceImagePath;

    /**
     * Whether existing conversation history should be replayed into the live session upon fresh connection.
     * Defaults to true.
     */
    @Builder.Default
    private boolean replayHistoryOnConnect = true;

    /**
     * Maximum token budget of trailing conversation history to replay when connecting live,
     * walking backwards from the most recent message down the stack.
     * A value of {@code 0} replays all visible messages in history. Defaults to 16,000 tokens.
     */
    @Builder.Default
    private int historyReplayMaxTokens = 16000;

    /**
     * Whether completed tool call and response pairs should be included when replaying history into Live mode.
     * Defaults to true.
     */
    @Builder.Default
    private boolean replayIncludeToolCalls = true;

    /**
     * Whether model reasoning thought parts should be included when replaying history into Live mode.
     * Defaults to false.
     */
    @Builder.Default
    private boolean replayIncludeThoughts = false;

    /**
     * Whether historical binary media attachments should be included when replaying history into Live mode.
     * Defaults to false.
     */
    @Builder.Default
    private boolean replayIncludeMedia = false;

    /**
     * Whether software Acoustic Echo Cancellation (AEC) RMS gating should suppress speaker bleed
     * while the model is vocalizing. Disable when wearing headphones for unrestricted full-duplex audio.
     * Defaults to true.
     */
    @Builder.Default
    private boolean echoCancellationEnabled = true;

    /**
     * Minimum normalized microphone RMS amplitude ({@code 0.01} to {@code 0.50}) required to break
     * through speaker playback and trigger verbal barge-in when {@link #echoCancellationEnabled} is true.
     * Defaults to {@code 0.08}.
     */
    @Builder.Default
    private double bargeInRmsThreshold = 0.08;

    /**
     * The BCP-47 language code for speech synthesis.
     * Defaults to "en-US".
     */
    @Builder.Default
    private String languageCode = "en-US";

    /**
     * Default response scheduling for completed tool calls.
     * Defaults to {@link LiveResponseScheduling#WHEN_IDLE}.
     */
    @Builder.Default
    private LiveResponseScheduling defaultScheduling = LiveResponseScheduling.WHEN_IDLE;

    /**
     * Whether tool execution failures or errors should automatically escalate scheduling to INTERRUPT.
     * Defaults to true.
     */
    @Builder.Default
    private boolean interruptOnError = true;

    /**
     * Whether continuous {@link uno.anahata.asi.agi.context.ContextProvider}
     * text deltas should be streamed over {@code realtimeInput.text}. Defaults
     * to {@code false} while isolating Gemini Live VAD barge-in behavior on
     * {@code realtimeInput.text}.
     */
    @Builder.Default
    private boolean streamContextText = false;
    /**
     * Whether changes to aggregated system instructions or enabled tool
     * declarations during an active Live session should be automatically pushed
     * via {@code contextUpdate}. Defaults to {@code true}.
     */
    @Builder.Default
    private boolean syncContextUpdatesLive = true;
    /**
     * The parent AGI session orchestrator.
     */
    private Agi agi;
}
