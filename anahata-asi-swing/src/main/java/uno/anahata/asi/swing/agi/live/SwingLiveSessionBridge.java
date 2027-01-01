/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.live;

import java.beans.PropertyChangeListener;
import java.net.http.WebSocket;
import java.util.List;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import javax.sound.sampled.AudioFormat;
import javax.sound.sampled.AudioSystem;
import javax.sound.sampled.SourceDataLine;
import javax.sound.sampled.TargetDataLine;
import javax.swing.JOptionPane;
import javax.swing.SwingUtilities;
import lombok.Getter;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.live.LiveSession;
import uno.anahata.asi.agi.live.LiveSessionConfig;
import uno.anahata.asi.agi.live.LiveSessionListener;
import uno.anahata.asi.agi.message.InputUserMessage;
import uno.anahata.asi.agi.message.ResponseUsageMetadata;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.audio.MicrophonePanel;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.toolkit.Audio;
import uno.anahata.asi.toolkit.audio.AudioDevice;
import uno.anahata.asi.toolkit.audio.AudioUtils;

/**
 * Thin Swing audio hardware adapter for an active {@link LiveSession}.
 * <p>
 * Manages physical microphone capture (16 kHz PCM), speaker playback (24 kHz PCM), and
 * acoustic echo cancellation (AEC) suppression. All conversation turn orchestration,
 * message/part lifecycle, tool execution, and continuous context provider streaming
 * live in {@link uno.anahata.asi.agi.live.AbstractLiveSession} inside {@code anahata-asi-core}.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class SwingLiveSessionBridge implements LiveSessionListener {

    /** The audio format required for Google Gemini Live 16kHz linear PCM microphone input. */
    public static final AudioFormat MIC_AUDIO_FORMAT = new AudioFormat(16000.0f, 16, 1, true, false);

    /** The audio format produced by Google Gemini Live 24kHz linear PCM speaker output. */
    public static final AudioFormat SPEAKER_AUDIO_FORMAT = new AudioFormat(24000.0f, 16, 1, true, false);

    /** The parent aggregator panel hosting chat, controls, and status views. */
    @Getter
    private final AgiPanel agiPanel;

    /** The active AGI orchestrator instance. */
    @Getter
    private final Agi agi;

    /** The active full-duplex live session. */
    @Getter
    private LiveSession liveSession;

    /** Hardware audio input line for recording microphone chunks. */
    private TargetDataLine micLine;

    /** Hardware audio output line for synthesized model speech playback. */
    private SourceDataLine speakerLine;

    /** Background worker thread capturing and streaming microphone audio chunks.
     */
    private Thread micThread;

    /**
     * Dedicated virtual thread draining queued 24kHz PCM audio chunks into
     * {@link #speakerLine} without blocking the WebSocket receive thread.
     */
    private Thread speakerThread;

    /**
     * FIFO jitter buffer decoupling incoming live audio frames from blocking
     * hardware {@link SourceDataLine#write} calls.
     */
    private final BlockingQueue<byte[]> speakerQueue = new LinkedBlockingQueue<>();
    /** Flag indicating whether the local audio streaming loop is active. */
    private final AtomicBoolean streaming = new AtomicBoolean(false);

    /** Listener synchronizing bridge hardware cleanup when Agi stops the active live session. */
    private PropertyChangeListener activeLiveSessionListener;

    /** Timestamp of the last written speaker playback chunk for Acoustic Echo Cancellation (AEC). */
    private final AtomicLong lastSpeakerPlaybackTimestamp = new AtomicLong(0);

    /**
     * Constructs a new SwingLiveSessionBridge for the provided AgiPanel.
     *
     * @param agiPanel The parent AgiPanel.
     */
    public SwingLiveSessionBridge(@NonNull AgiPanel agiPanel) {
        this.agiPanel = agiPanel;
        this.agi = agiPanel.getAgi();
    }

    /**
     * Starts full-duplex live streaming, establishing the WebSocket connection
     * and starting media loops.
     *
     * @param config The live session configuration.
     * @throws Exception if audio lines cannot be opened or connection fails.
     */
    public synchronized void startLiveSession(@NonNull LiveSessionConfig config) throws Exception {
        if (streaming.get()) {
            log.warn("Live session streaming is already active.");
            return;
        }

        log.info("Starting Swing Live Session for session: {}", agi.getConfig().getSessionId());
        initHardwareAudioLines();
        try {
            this.liveSession = agi.startLiveSession(config, this);
        } catch (Exception e) {
            closeAudioHardwareLines();
            throw e;
        }
        this.streaming.set(true);
        this.activeLiveSessionListener = evt -> {
            if (evt.getNewValue() == null) {
                stopLiveSession();
            }
        };
        agi.addPropertyChangeListener("activeLiveSession", activeLiveSessionListener);

        startSpeakerPlaybackLoop();
        startMicrophoneCaptureLoop();

        SwingUtilities.invokeLater(() -> {
            agiPanel.getInputPanel().getMicrophonePanel().setLiveStreamingMode(true);
            agiPanel.getInputPanel().updateContextSummaryLabel();
        });
    }

    /**
     * Stops the live session, terminating audio lines and closing the
     * underlying live session.
     */
    public synchronized void stopLiveSession() {
        if (!streaming.compareAndSet(true, false)) {
            return;
        }
        log.info("Stopping Swing Live Session...");

        if (activeLiveSessionListener != null) {
            agi.removePropertyChangeListener("activeLiveSession", activeLiveSessionListener);
            activeLiveSessionListener = null;
        }

        if (micThread != null) {
            micThread.interrupt();
            micThread = null;
        }

        speakerQueue.clear();
        if (speakerThread != null) {
            speakerThread.interrupt();
            speakerThread = null;
        }

        closeAudioHardwareLines();

        if (liveSession != null) {
            liveSession = null;
            agi.stopLiveSession();
        }

        SwingUtilities.invokeLater(() -> {
            agiPanel.getInputPanel().getMicrophonePanel().setLiveStreamingMode(false);
            agiPanel.getInputPanel().updateContextSummaryLabel();
        });
    }

    /**
     * Checks if the live streaming session is currently active.
     *
     * @return true if currently streaming.
     */
    public boolean isStreaming() {
        return streaming.get() && liveSession != null && liveSession.isActive();
    }

    /**
     * Initializes the physical audio input and output lines from the Audio toolkit.
     *
     * @throws Exception if hardware lines cannot be opened.
     */
    private void initHardwareAudioLines() throws Exception {
        Audio audioToolkit = agi.getToolkit(Audio.class).orElse(null);
        if (audioToolkit != null) {
            audioToolkit.verifyAndHealDevices();
        }

        AudioDevice inputDevice = (audioToolkit != null) ? audioToolkit.getSelectedInputDevice() : null;
        AudioDevice outputDevice = (audioToolkit != null) ? audioToolkit.getSelectedOutputDevice() : null;

        this.micLine = (inputDevice != null)
                ? inputDevice.getInputLine(MIC_AUDIO_FORMAT)
                : AudioSystem.getTargetDataLine(MIC_AUDIO_FORMAT);
        micLine.open(MIC_AUDIO_FORMAT);
        micLine.start();

        this.speakerLine = (outputDevice != null)
                ? outputDevice.getOutputLine(SPEAKER_AUDIO_FORMAT)
                : AudioSystem.getSourceDataLine(SPEAKER_AUDIO_FORMAT);
        speakerLine.open(SPEAKER_AUDIO_FORMAT);
        speakerLine.start();

        log.info("Opened audio lines - Mic: {}, Speaker: {}",
                inputDevice != null ? inputDevice.getName() : "Default",
                outputDevice != null ? outputDevice.getName() : "Default");
    }

    /**
     * Closes and drains physical audio lines.
     */
    private void closeAudioHardwareLines() {
        if (micLine != null) {
            try {
                micLine.stop();
                micLine.close();
            } catch (Exception ex) {
                log.warn("Error closing mic line: {}", ex.getMessage());
            }
            micLine = null;
        }

        if (speakerLine != null) {
            try {
                speakerLine.drain();
                speakerLine.stop();
                speakerLine.close();
            } catch (Exception ex) {
                log.warn("Error closing speaker line: {}", ex.getMessage());
            }
            speakerLine = null;
        }
    }

    /**
     * Starts the dedicated virtual thread draining queued 24kHz PCM chunks to
     * the hardware speaker line so WebSocket reads are never blocked and audio
     * playback remains glitch-free.
     */
    private void startSpeakerPlaybackLoop() {
        speakerQueue.clear();
        this.speakerThread = Thread.ofVirtual().name("anahata-live-speaker-player").start(() -> {
            while (streaming.get() && !Thread.currentThread().isInterrupted()) {
                try {
                    byte[] chunk = speakerQueue.take();
                    SourceDataLine line = this.speakerLine;
                    if (line != null && line.isOpen() && chunk.length > 0) {
                        lastSpeakerPlaybackTimestamp.set(System.currentTimeMillis());
                        line.write(chunk, 0, chunk.length);
                        lastSpeakerPlaybackTimestamp.set(System.currentTimeMillis());
                    }
                } catch (InterruptedException ie) {
                    Thread.currentThread().interrupt();
                    break;
                } catch (Throwable t) {
                    log.warn("Error writing live audio chunk to speaker line: {}", t.getMessage());
                }
            }
        });
    }
    /**
     * Starts the background virtual thread for streaming 16kHz microphone chunks to the model,
     * applying configurable RMS-aware Acoustic Echo Cancellation (AEC) barge-in gating and
     * throttled VU telemetry updates to {@link MicrophonePanel}.
     */
    private void startMicrophoneCaptureLoop() {
        this.micThread = Thread.ofVirtual().name("anahata-live-mic-streamer").start(() -> {
            byte[] buffer = new byte[2048];
            long lastUiUpdateMs = 0L;
            while (streaming.get() && micLine != null) {
                int bytesRead = micLine.read(buffer, 0, buffer.length);
                if (bytesRead > 0) {
                    long now = System.currentTimeMillis();
                    double rms = AudioUtils.calculateRMS(buffer, bytesRead);
                    boolean speakerActive = (now - lastSpeakerPlaybackTimestamp.get()) < 350L;
                    LiveSessionConfig liveConfig = agi.getLiveSessionConfig();
                    boolean aecEnabled = liveConfig.isEchoCancellationEnabled();
                    boolean bargeIn = speakerActive && aecEnabled && rms >= liveConfig.getBargeInRmsThreshold();
                    boolean suppressed = speakerActive && aecEnabled && !bargeIn;

                    if (now - lastUiUpdateMs >= 50L) {
                        lastUiUpdateMs = now;
                        final double level = rms;
                        final boolean isSuppressed = suppressed;
                        final boolean isBargeIn = bargeIn;
                        SwingUtilities.invokeLater(() -> agiPanel.getInputPanel().getMicrophonePanel()
                                .updateLiveAudioLevel(level, isSuppressed, isBargeIn));
                    }

                    if (suppressed) {
                        continue;
                    }

                    byte[] pcmData = new byte[bytesRead];
                    System.arraycopy(buffer, 0, pcmData, 0, bytesRead);

                    if (liveSession != null && liveSession.isActive()) {
                        liveSession.sendAudio(pcmData);
                    }
                }
            }
        });
    }

    /**
     * Submits an interactive user message composed in {@code InputPanel} to the core live session,
     * which handles history persistence, turn pointer management, and wire dispatch.
     *
     * @param message The user message to send.
     */
    public void sendUserMessage(@NonNull InputUserMessage message) {
        if (!isStreaming() || message.isEmpty()) {
            return;
        }
        boolean interrupt = agi.getRequestConfig().isInterruptOnSend();
        liveSession.submitUserMessage(message, interrupt);
    }

    // --- LiveSessionListener Implementation ---

    /** {@inheritDoc} */
    @Override
    public void onConnected() {
        log.info("Live Session Handshake Complete. Ready for full-duplex speech & context streaming.");
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void onAudioOutput(byte[] pcm24kData) {
        if (streaming.get() && pcm24kData != null && pcm24kData.length > 0) {
            speakerQueue.offer(pcm24kData);
        }
    }

    /** {@inheritDoc} */
    @Override
    public void onUserTranscriptionDelta(String userTranscriptDelta) {
        // Turn and message mapping is handled centrally in AbstractLiveSession.
    }

    /** {@inheritDoc} */
    @Override
    public void onTextDelta(String textDelta, boolean isThought) {
        // Turn and message mapping is handled centrally in AbstractLiveSession.
    }

    /** {@inheritDoc} */
    @Override
    public void onToolCalls(List<AbstractToolCall<?, ?>> toolCalls) {
        log.info("LiveSessionListener onToolCalls: {} calls", toolCalls.size());
    }

    /** {@inheritDoc} */
    @Override
    public void onTurnComplete() {
        log.info("Live Model Turn Completed.");
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void onInterrupted() {
        log.info("Live Model Vocalization Interrupted (Barge-in). Clearing audio queue and flushing speaker buffer.");
        speakerQueue.clear();
        if (speakerLine != null) {
            speakerLine.flush();
        }
    }

    /** {@inheritDoc} */
    @Override
    public void onTokenUsageUpdate(ResponseUsageMetadata usageMetadata) {
        log.debug("Live Token Usage Update: Total tokens = {}", usageMetadata.getTotalTokenCount());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Stops local audio streaming and presents the failure via {@link ExceptionDialog}.
     * </p>
     */
    @Override
    public void onError(Throwable throwable) {
        log.error("Live Session Error: {}", throwable.getMessage(), throwable);
        stopLiveSession();
        SwingUtilities.invokeLater(() -> ExceptionDialog.show(
                agiPanel,
                "Live Session Error",
                "The Live session encountered an error and disconnected.",
                throwable
        ));
    }

    /**
     * {@inheritDoc}
     * <p>
     * Stops local audio streaming and displays the server close code and reason whenever the
     * WebSocket closes abnormally (non-1000 status code).
     * </p>
     */
    @Override
    public void onClosed(int statusCode, String reason) {
        log.info("Live Session Closed: code={}, reason={}", statusCode, reason);
        stopLiveSession();
        if (statusCode != WebSocket.NORMAL_CLOSURE) {
            String detail = StringUtils.defaultIfBlank(reason, "No reason provided by server.");
            SwingUtilities.invokeLater(() -> JOptionPane.showMessageDialog(
                    agiPanel,
                    "Live session closed by server (code " + statusCode + "):\n" + detail,
                    "Live Session Disconnected",
                    JOptionPane.WARNING_MESSAGE
            ));
        }
    }
}
