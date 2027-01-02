/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools;

import com.sun.speech.freetts.Voice;
import com.sun.speech.freetts.VoiceManager;
import com.sun.speech.freetts.audio.AudioPlayer;
import com.sun.speech.freetts.audio.JavaStreamingAudioPlayer;
import java.awt.Toolkit;
import java.io.ByteArrayInputStream;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;
import javax.sound.sampled.AudioFormat;
import javax.sound.sampled.AudioInputStream;
import javax.sound.sampled.AudioSystem;
import javax.sound.sampled.SourceDataLine;
import javazoom.jl.player.Player;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.AgiConfig;
import uno.anahata.asi.agi.message.AbstractModelMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.BlobPart;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.message.UserMessage;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.GenerationRequest;
import uno.anahata.asi.agi.provider.ModelRef;
import uno.anahata.asi.agi.provider.RequestConfig;
import uno.anahata.asi.agi.provider.Response;
import uno.anahata.asi.agi.provider.ResponseModality;
import uno.anahata.asi.agi.tool.AnahataToolkit;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiTool;
import uno.anahata.asi.toolkit.Audio;
import uno.anahata.asi.toolkit.audio.AudioDevice;

/**
 * A toolkit for speech synthesis (TTS) and audio alerts. Part of the 'Yam'
 * module for creative and experimental tools. Uses FreeTTS for a pure-Java,
 * OS-independent voice.
 *
 * @author anahata
 */
@Slf4j
@AgiToolkit("A toolkit for speech synthesis (TTS) and audio alerts.")
public class Speech extends AnahataToolkit {

    /**
     * The default voice to use for synthesis.
     */
    private static final String DEFAULT_VOICE = "kevin16";

    /**
     * Default pre-built voice name used when speaking through an AI TTS model.
     */
    public static final String DEFAULT_AI_VOICE = "Aoede";
    /**
     * Optional container-scoped soft reference to an {@code AUDIO}-capable AI
     * TTS model (e.g. Gemini TTS). When {@code null} or unresolved, speech
     * synthesis falls back cleanly to offline FreeTTS.
     */
    @Getter
    private ModelRef ttsModelRef;
    /**
     * Pre-built AI TTS voice name (e.g. {@code "Aoede"}, {@code "Puck"}, {@code "Kore"}, {@code "Charon"}, {@code "Fenrir"}).
     */
    @Getter
    private String voiceName = DEFAULT_AI_VOICE;
    /**
     * Transient indicator tracking whether speech synthesis or audio playback
     * is currently active.
     */
    private transient AtomicBoolean speaking = new AtomicBoolean(false);
    /**
     * Active JavaSound playback line for instant cancellation via
     * {@link #stopSpeaking()}.
     */
    private transient volatile SourceDataLine activeLine;
    /**
     * Active JLayer MP3 player for instant cancellation via
     * {@link #stopSpeaking()}.
     */
    private transient volatile Player activeMp3Player;
    /**
     * Background thread currently executing asynchronous UI read-aloud
     * playback, if any.
     */
    private transient volatile Thread speechThread;

    /**
     * {@inheritDoc}
     * <p>
     * Rebinds the transient container reference on {@link #ttsModelRef} and
     * initializes transient playback flags after Kryo deserialization.</p>
     */
    @Override
    public void postActivate() {
        super.postActivate();
        if (speaking == null) {
            speaking = new AtomicBoolean(false);
        }
        if (ttsModelRef != null) {
            ttsModelRef.bind(getAsiContainer());
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Stops any active speech playback cleanly when the owning session shuts
     * down.</p>
     */
    @Override
    public void shutdown() {
        stopSpeaking();
        super.shutdown();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Publishes the configured TTS engine (AI model or offline FreeTTS
     * fallback), voice, and active playback status into the RAG message.</p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        AbstractModel resolved = ttsModelRef != null ? ttsModelRef.resolve().orElse(null) : null;
        StringBuilder sb = new StringBuilder("## Speech / TTS Configuration\n");
        if (resolved != null) {
            sb.append("- **Engine**: AI TTS (`").append(resolved.getProvider().getUuid())
                    .append("` / `").append(resolved.getModelId()).append("`)\n");
            sb.append("- **Voice**: `").append(StringUtils.defaultIfBlank(voiceName, DEFAULT_AI_VOICE)).append("`\n");
        } else {
            sb.append("- **Engine**: Offline FreeTTS (`").append(DEFAULT_VOICE).append("`)\n");
        }
        sb.append("- **Speaking**: ").append(isSpeaking()).append("\n");
        ragMessage.addTextPart(sb.toString());
    }

    /**
     * Sets the optional container-scoped AI TTS {@link ModelRef} and fires a
     * property change event. Pass {@code null} to use offline FreeTTS.
     *
     * @param ttsModelRef The target audio-capable model reference, or
     * {@code null} for offline FreeTTS.
     */
    public void setTtsModelRef(ModelRef ttsModelRef) {
        if (ttsModelRef != null) {
            ttsModelRef.bind(getAsiContainer());
        }
        ModelRef old = this.ttsModelRef;
        if (!Objects.equals(old, ttsModelRef)) {
            this.ttsModelRef = ttsModelRef;
            propertyChangeSupport.firePropertyChange("ttsModelRef", old, ttsModelRef);
        }
    }

    /**
     * Sets the preferred AI TTS pre-built voice name and fires a property
     * change event.
     *
     * @param voiceName Voice name (e.g. {@code "Aoede"}, {@code "Puck"}), or
     * {@code null} for default.
     */
    public void setVoiceName(String voiceName) {
        String normalized = StringUtils.trimToNull(voiceName);
        String old = this.voiceName;
        if (!Objects.equals(old, normalized)) {
            this.voiceName = normalized;
            propertyChangeSupport.firePropertyChange("voiceName", old, normalized);
        }
    }

    /**
     * Checks whether speech synthesis or playback is currently in progress.
     *
     * @return {@code true} if actively speaking.
     */
    public boolean isSpeaking() {
        return speaking != null && speaking.get();
    }

    /**
     * Speaks the given text using the configured AI TTS {@link ModelRef} when
     * set, automatically falling back to pure-Java offline FreeTTS when no AI
     * TTS model is configured or reachable.
     *
     * @param text The text to speak aloud.
     * @return A status message confirming which speech engine spoke the text.
     * @throws java.lang.Exception If both AI TTS and offline FreeTTS fail.
     */
    @AgiTool("Speaks the given text using the internal pure-Java TTS engine.")
    public String speak(@AgiToolParam("The text to speak.") String text) throws Exception {
        if (StringUtils.isBlank(text)) {
            return "Nothing to speak.";
        }
        stopSpeaking();
        setSpeaking(true);
        try {
            AbstractModel aiModel = ttsModelRef != null ? ttsModelRef.resolve().orElse(null) : null;
            if (aiModel != null) {
                try {
                    speakWithAiModel(aiModel, text);
                    return "Spoken via AI TTS (" + aiModel.getModelId() + ", voice=" + StringUtils.defaultIfBlank(voiceName, DEFAULT_AI_VOICE) + "): " + text;
                } catch (Exception e) {
                    log.warn("AI TTS failed on model '{}', falling back to offline FreeTTS: {}", aiModel.getModelId(), e.getMessage());
                    error("AI TTS failed (" + e.getMessage() + "), falling back to offline FreeTTS.");
                }
            }
            speakWithFreeTts(text);
            return "Spoken via offline FreeTTS: " + text;
        } finally {
            setSpeaking(false);
        }
    }

    /**
     * Plays a simple system beep as a low-cost alert.
     *
     * @return A status message.
     */
    //@AgiTool("Plays a simple system beep as a low-cost alert.")
    public String beep() {
        Toolkit.getDefaultToolkit().beep();
        return "Beep executed.";
    }

    /**
     * Immediately cancels any active speech synthesis or audio playback.
     *
     * @return Confirmation message.
     */
    @AgiTool("Stops any speech currently playing.")
    public String stopSpeaking() {
        SourceDataLine line = activeLine;
        activeLine = null;
        if (line != null) {
            try {
                line.stop();
                line.flush();
                line.close();
            } catch (Exception e) {
                log.debug("Error closing active speech line: {}", e.getMessage());
            }
        }
        Player player = activeMp3Player;
        activeMp3Player = null;
        if (player != null) {
            try {
                player.close();
            } catch (Exception e) {
                log.debug("Error closing active MP3 player: {}", e.getMessage());
            }
        }
        Thread t = speechThread;
        speechThread = null;
        if (t != null && t != Thread.currentThread()) {
            t.interrupt();
        }
        setSpeaking(false);
        return "Speech playback stopped.";
    }

    /**
     * Speaks the given text asynchronously on a virtual thread for non-blocking
     * UI Read-Aloud actions.
     *
     * @param text The text to read aloud.
     */
    public void speakAsync(String text) {
        stopSpeaking();
        if (StringUtils.isBlank(text)) {
            return;
        }
        Thread t = Thread.ofVirtual().name("anahata-speech-read-aloud").start(() -> {
            try {
                speak(text);
            } catch (Exception e) {
                log.error("Asynchronous read-aloud failed", e);
            } finally {
                if (speechThread == Thread.currentThread()) {
                    speechThread = null;
                }
            }
        });
        speechThread = t;
    }

    /**
     * Updates the transient speaking flag and broadcasts a {@code "speaking"}
     * property change event.
     *
     * @param newValue Whether speech is active.
     */
    private void setSpeaking(boolean newValue) {
        if (speaking == null) {
            speaking = new AtomicBoolean(false);
        }
        boolean old = speaking.getAndSet(newValue);
        if (old != newValue) {
            propertyChangeSupport.firePropertyChange("speaking", old, newValue);
        }
    }

    /**
     * Invokes the configured AI TTS model in an isolated ephemeral session
     * requesting {@link ResponseModality#AUDIO} and plays the synthesized audio
     * bytes on the session's selected output device.
     *
     * @param ttsModel The resolved audio-capable AI model.
     * @param text The text to synthesize.
     * @throws java.lang.Exception If API synthesis or audio hardware playback
     * fails.
     */
    private void speakWithAiModel(AbstractModel ttsModel, String text) throws Exception {
        AgiConfig ttsConfig = new AgiConfig(getAsiContainer());
        ttsConfig.getToolClasses().clear();
        ttsConfig.setLocalToolsEnabled(false);
        ttsConfig.setHostedToolsEnabled(false);
        ttsConfig.setIncludeThoughts(false);
        ttsConfig.setStreaming(false);

        Agi ephemeralAgi = new Agi(ttsConfig);
        ephemeralAgi.setSelectedModel(ttsModel);
        RequestConfig rc = ephemeralAgi.getRequestConfig();
        rc.setResponseModalities(new ArrayList<>(List.of(ResponseModality.AUDIO)));
        rc.setVoiceName(StringUtils.defaultIfBlank(voiceName, DEFAULT_AI_VOICE));

        UserMessage msg = new UserMessage(ephemeralAgi);
        msg.addTextPart(text);

        Response<? extends AbstractModelMessage> response = ttsModel.generateContent(new GenerationRequest(rc, List.of(msg)));
        BlobPart audioBlob = null;
        if (response != null && response.getCandidates() != null) {
            outer:
            for (AbstractModelMessage<?> candidate : response.getCandidates()) {
                for (AbstractPart p : candidate.getParts()) {
                    if (p instanceof BlobPart bp && bp.getMimeType() != null && bp.getMimeType().toLowerCase(Locale.ROOT).startsWith("audio/")) {
                        audioBlob = bp;
                        break outer;
                    }
                }
            }
        }
        if (audioBlob == null || audioBlob.getData() == null || audioBlob.getData().length == 0) {
            throw new IllegalStateException("TTS model '" + ttsModel.getModelId() + "' returned no audio blob.");
        }
        playAudioBytes(audioBlob.getData(), audioBlob.getMimeType());
    }

    /**
     * Plays synthesized audio bytes ({@code audio/L16} PCM, {@code audio/wav},
     * or {@code audio/mpeg}) directly through the session's selected
     * {@link AudioDevice} or system default line.
     *
     * @param mimeType MIME type reported by the model (may include
     * {@code rate=...} parameters).
     * @param data Raw audio payload bytes.
     * @throws java.lang.Exception If audio decoding or hardware playback fails.
     */
    private void playAudioBytes(byte[] data, String mimeType) throws Exception {
        String lowerMime = mimeType != null ? mimeType.toLowerCase(Locale.ROOT) : "";
        Audio audioToolkit = getAgi().getToolkit(Audio.class).orElse(null);
        AudioDevice outputDevice = null;
        if (audioToolkit != null) {
            audioToolkit.verifyAndHealDevices();
            outputDevice = audioToolkit.getSelectedOutputDevice();
        }

        if (lowerMime.contains("mpeg") || lowerMime.contains("mp3")) {
            Player player = new Player(new ByteArrayInputStream(data));
            activeMp3Player = player;
            try {
                player.play();
            } finally {
                activeMp3Player = null;
                player.close();
            }
            return;
        }

        if (lowerMime.contains("l16") || lowerMime.contains("pcm")) {
            float sampleRate = parseMimeIntParam(lowerMime, "rate", 24000);
            int channels = parseMimeIntParam(lowerMime, "channels", 1);
            AudioFormat format = new AudioFormat(AudioFormat.Encoding.PCM_SIGNED, sampleRate, 16, channels, channels * 2, sampleRate, false);
            try (SourceDataLine line = outputDevice != null ? outputDevice.getOutputLine(format) : AudioSystem.getSourceDataLine(format)) {
                activeLine = line;
                line.open(format);
                line.start();
                int offset = 0;
                int chunk = 4096;
                while (offset < data.length && isSpeaking() && !Thread.currentThread().isInterrupted()) {
                    int len = Math.min(chunk, data.length - offset);
                    line.write(data, offset, len);
                    offset += len;
                }
                if (isSpeaking() && !Thread.currentThread().isInterrupted()) {
                    line.drain();
                }
            } finally {
                activeLine = null;
            }
            return;
        }

        try (AudioInputStream ais = AudioSystem.getAudioInputStream(new ByteArrayInputStream(data)); SourceDataLine line = outputDevice != null ? outputDevice.getOutputLine(ais.getFormat()) : AudioSystem.getSourceDataLine(ais.getFormat())) {
            activeLine = line;
            line.open(ais.getFormat());
            line.start();
            byte[] buffer = new byte[4096];
            int read;
            while ((read = ais.read(buffer)) != -1 && isSpeaking() && !Thread.currentThread().isInterrupted()) {
                line.write(buffer, 0, read);
            }
            if (isSpeaking() && !Thread.currentThread().isInterrupted()) {
                line.drain();
            }
        } finally {
            activeLine = null;
        }
    }

    /**
     * Parses an integer parameter (such as {@code rate=24000}) from a MIME type
     * string.
     *
     * @param lowerMime Lowercase MIME string.
     * @param defaultValue Fallback value when absent or unparseable.
     * @param key Parameter name.
     * @return Parsed integer value or {@code defaultValue}.
     */
    private static int parseMimeIntParam(String lowerMime, String key, int defaultValue) {
        String token = key + "=";
        int idx = lowerMime.indexOf(token);
        if (idx < 0) {
            return defaultValue;
        }
        int start = idx + token.length();
        int end = start;
        while (end < lowerMime.length() && Character.isDigit(lowerMime.charAt(end))) {
            end++;
        }
        if (end > start) {
            try {
                return Integer.parseInt(lowerMime.substring(start, end));
            } catch (NumberFormatException ignored) {
                return defaultValue;
            }
        }
        return defaultValue;
    }

    /**
     * Synthesizes and plays speech offline using pure-Java FreeTTS.
     * @param text The text to speak.
     */
    private void speakWithFreeTts(String text) {
        log.info("Singularity speaking via offline FreeTTS: {}", text);
        System.setProperty("freetts.voices", "com.sun.speech.freetts.en.us.cmu_us_kal.KevinVoiceDirectory");
        VoiceManager voiceManager = VoiceManager.getInstance();
        Voice voice = voiceManager.getVoice(DEFAULT_VOICE);

        if (voice == null) {
            throw new IllegalStateException("Speech failed: Voice '" + DEFAULT_VOICE + "' not found. Check your FreeTTS configuration.");
        }

        AudioPlayer audioPlayer = new JavaStreamingAudioPlayer();
        voice.setAudioPlayer(audioPlayer);

        voice.allocate();
        try {
            voice.speak(text);
        } finally {
            voice.deallocate();
            audioPlayer.close();
        }
    }
}
