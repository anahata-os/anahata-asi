/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import java.io.InputStream;
import java.net.URI;
import java.net.URLEncoder;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Random;
import java.util.concurrent.Future;
import javax.sound.sampled.AudioFormat;
import javax.sound.sampled.SourceDataLine;
import javazoom.jl.decoder.Decoder;
import javazoom.jl.decoder.JavaLayerException;
import javazoom.jl.player.AudioDeviceBase;
import javazoom.jl.player.JavaSoundAudioDevice;
import javazoom.jl.player.Player;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.tool.ToolPermission;
import uno.anahata.asi.toolkit.audio.AudioDevice.Type;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.tool.AgiToolException;
import uno.anahata.asi.agi.tool.AnahataToolkit;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiTool;
import uno.anahata.asi.toolkit.audio.AudioDevice;

/**
 * A stateful toolkit for playing internet radio streams.
 * <p>
 * This toolkit maintains its own playback state and hardware routing, 
 * allowing for independent audio management within an AGI session.
 * It features a custom JLayer bridge to route MP3 streams to selected hardware.
 * </p>
 * 
 * @author anahata
 */
@Slf4j
@AgiToolkit("A toolkit for playing internet radio streams.")
public class Radio extends AnahataToolkit {

    /** The curated list of radio stations. */
    public static final Map<String, String> STATIONS;

    static {
        Map<String, String> stations = new LinkedHashMap<>();
        stations.put("SomaFM Groove Salad", "http://ice1.somafm.com/groovesalad-128-mp3");
        stations.put("SomaFM DEF CON Radio", "http://ice1.somafm.com/defcon-128-mp3");
        stations.put("SomaFM Secret Agent", "http://ice1.somafm.com/secretagent-128-mp3");
        stations.put("SomaFM Indie Pop Rocks!", "http://ice1.somafm.com/indiepop-128-mp3");
        stations.put("SomaFM Drone Zone", "http://ice1.somafm.com/dronezone-128-mp3");
        stations.put("SomaFM Cliqhop IDM", "http://ice1.somafm.com/cliqhop-128-mp3");
        stations.put("SomaFM Beat Blender", "http://ice1.somafm.com/beatblender-128-mp3");
        stations.put("SomaFM Fluid", "http://ice1.somafm.com/fluid-128-mp3");
        stations.put("SomaFM Lush", "http://ice1.somafm.com/lush-128-mp3");
        stations.put("SomaFM Space Station Soma", "http://ice1.somafm.com/spacestation-128-mp3");
        stations.put("KEXP Seattle", "https://kexp-mp3-128.streamguys1.com/kexp128.mp3");
        stations.put("WQXR New York", "https://stream.wqxr.org/wqxr");
        stations.put("FIP Paris", "http://icecast.radiofrance.fr/fip-midfi.mp3");
        stations.put("Radio Paradise", "http://stream.radioparadise.com/mp3-128");
        stations.put("Nightride FM (Synthwave)", "https://stream.nightride.fm/nightride.m4a");
        stations.put("NTS Radio 1", "https://stream-relay-geo.ntslive.net/stream");
        STATIONS = Collections.unmodifiableMap(stations);
    }

    /** Shared Jackson mapper for Radio-Browser API responses. */
    private static final ObjectMapper MAPPER = new ObjectMapper();

    /** Public zero-key Radio-Browser API search endpoint (used only when online directory is enabled). */
    private static final String RADIO_BROWSER_SEARCH = "https://de1.api.radio-browser.info/json/stations/search";

    /**
     * Enables outbound queries to the Radio-Browser online station directory.
     * Defaults to {@code false} so the toolkit remains airgapped until opted in.
     */
    @Getter
    private boolean onlineDirectoryEnabled = false;

    /** Stations added from online directory searches (merged after curated {@link #STATIONS}). */
    private Map<String, String> dynamicStations = new LinkedHashMap<>();

    /** The URL of the currently playing station. */
    @Getter
    private String currentStationUrl;

    /** Whether the radio is currently playing. */
    @Getter
    private boolean playing;

    /** The selected output device for radio playback. */
    @Getter
    private AudioDevice selectedOutputDevice;

    /**
     * The active JLayer player instance. 
     * <p>Marked as {@code transient} because the native audio stream and 
     * decoder state cannot be serialized across sessions.</p>
     */
    private transient Player player;
    /**
     * The future representing the active background playback task. 
     * <p>Marked as {@code transient} as the thread state is not persistent. 
     * Used to monitor and cancel the stream during stop/restart cycles.</p>
     */
    private transient Future<?> playbackTask;

    /** Lazily initialized HTTP client supporting HTTP-to-HTTPS cross-protocol redirects. */
    private transient HttpClient httpClient;

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Initializes the default hardware routing and
     * selects a random radio station from the curated list to provide
     * immediate ambient audio upon first activation.
     * </p>
     */
    @Override
    public void initialize() {
        super.initialize();
        initOutputLineFromDefault();
        
        // Select a random station by default as requested
        if (this.currentStationUrl == null) {
            List<String> urls = new ArrayList<>(STATIONS.values());
            if (!urls.isEmpty()) {
                this.currentStationUrl = urls.get(new Random().nextInt(urls.size()));
            }
        }
    }

    /**
     * {@inheritDoc}
     * <p>Clears transient HTTP client references and ensures the dynamic station map exists after Kryo restore.</p>
     */
    @Override
    public void rebind() {
        super.rebind();
        this.httpClient = null;
        if (this.dynamicStations == null) {
            this.dynamicStations = new LinkedHashMap<>();
        }
    }

    /**
     * {@inheritDoc}
     * <p>Implementation details: Resumes the audio stream by submitting a new 
     * playback task to the executor service. This cannot be done in 
     * {@code rebind()} as the Agi executor might not be ready.</p>
     */
    @Override
    public void postActivate() {
        if (selectedOutputDevice != null) {
            AudioDevice live = AudioDevice.findDevice(Type.OUTPUT, selectedOutputDevice.getId());
            if (live == null) {
                initOutputLineFromDefault();
            } else {
                this.selectedOutputDevice = live;
            }
        } else {
            initOutputLineFromDefault();
        }

        if (playing && currentStationUrl != null) {
            log.info("Attempting to resume radio stream: {}", currentStationUrl);
            //agi executor service not ready during rebind() Agi is probably the last object to get deserialized.
            start(currentStationUrl);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Stops any active radio stream playback and releases hardware audio lines when the owning AGI shuts down.
     * </p>
     */
    @Override
    public void shutdown() {
        super.shutdown();
        stop();
    }

    /**
     * Selects the system's default audio output line and binds it to this
     * toolkit. This ensures that audio is routed to the user's preferred
     * device unless explicitly overridden.
     */
    private void initOutputLineFromDefault() {
        AudioDevice.listAvailableDevices(Type.OUTPUT).stream()
                .filter(AudioDevice::isDefaultLine)
                .findFirst()
                .ifPresent(this::setSelectedOutputDevice);
    }

    /**
     * Sets the selected output device and fires a property change event.
     * @param device The device to select.
     */
    public void setSelectedOutputDevice(AudioDevice device) {
        AudioDevice old = this.selectedOutputDevice;
        if (Objects.equals(old, device)) {
            return;
        }
        this.selectedOutputDevice = device;
        propertyChangeSupport.firePropertyChange("selectedOutputDevice", old, device);
        
        // Restart playback if changed while playing to route to new hardware
        if (playing && currentStationUrl != null) {
            start(currentStationUrl);
        }
    }

    /**
     * Returns an unmodifiable view of curated preset stations merged with any dynamic directory hits.
     *
     * @return Merged station name-to-URL map.
     */
    public Map<String, String> getAvailableStations() {
        Map<String, String> merged = new LinkedHashMap<>(STATIONS);
        if (dynamicStations != null) {
            merged.putAll(dynamicStations);
        }
        return Collections.unmodifiableMap(merged);
    }

    /**
     * Resolves a human-readable station name for the supplied stream URL.
     *
     * @param url Stream URL.
     * @return Matching station display name, or {@code "Unknown Station"}.
     */
    public String getStationName(String url) {
        if (url == null) {
            return "Unknown Station";
        }
        return getAvailableStations().entrySet().stream()
                .filter(e -> e.getValue().equals(url))
                .map(Map.Entry::getKey)
                .findFirst()
                .orElse("Unknown Station");
    }

    /**
     * Enables or disables outbound lookups to the public Radio-Browser directory.
     *
     * @param enabled True to allow online station searches; false for airgapped mode.
     * @return Status message.
     */
    @AgiTool(value = "Toggles online Radio-Browser directory searches (false keeps Radio airgapped to local presets).", permission = ToolPermission.PROMPT)
    public String setOnlineDirectoryEnabled(
            @AgiToolParam(value = "True to enable Radio-Browser API queries; false for airgapped default.", required = true) boolean enabled) {
        boolean old = this.onlineDirectoryEnabled;
        if (old != enabled) {
            this.onlineDirectoryEnabled = enabled;
            propertyChangeSupport.firePropertyChange("onlineDirectoryEnabled", old, enabled);
        }
        return "Radio online directory " + (enabled ? "ENABLED." : "DISABLED (airgapped default).");
    }

    /**
     * Searches the public zero-key Radio-Browser API for MP3 stations compatible with JLayer.
     * Requires {@link #onlineDirectoryEnabled} to be {@code true}.
     *
     * @param query Station name substring (e.g., {@code RAC1}, {@code RNE}, {@code SER}).
     * @param country Optional ISO 2-letter country code (e.g., {@code ES}, {@code GB}).
     * @param limit Maximum results to fetch and merge (default 15, max 40).
     * @return Discovered station name-to-URL entries merged into {@link #getAvailableStations()}.
     * @throws Exception If online mode is disabled or the HTTP query fails.
     */
    @AgiTool(value = "Searches the Radio-Browser directory for MP3 stations (requires onlineDirectoryEnabled=true).", permission = ToolPermission.APPROVE_ALWAYS)
    public Map<String, String> searchRadioBrowser(
            @AgiToolParam(value = "Station name query (e.g. RAC1, Cadena SER, RNE).", required = true) String query,
            @AgiToolParam(value = "Optional 2-letter country code (e.g. ES, US, GB).", required = false) String country,
            @AgiToolParam(value = "Maximum stations to return (1-40).", required = false) Integer limit) throws Exception {
        if (!onlineDirectoryEnabled) {
            throw new AgiToolException("Radio is in airgapped mode (onlineDirectoryEnabled=false). Enable it first via setOnlineDirectoryEnabled(true) or the Radio UI toggle.");
        }
        int max = limit != null ? Math.max(1, Math.min(limit, 40)) : 15;
        StringBuilder url = new StringBuilder(RADIO_BROWSER_SEARCH)
                .append("?name=").append(URLEncoder.encode(query.trim(), StandardCharsets.UTF_8))
                .append("&codec=MP3&hidebroken=true&order=clickcount&reverse=true&limit=").append(max);
        if (country != null && !country.isBlank()) {
            url.append("&countrycode=").append(URLEncoder.encode(country.trim().toUpperCase(Locale.ROOT), StandardCharsets.UTF_8));
        }

        HttpRequest req = HttpRequest.newBuilder(URI.create(url.toString()))
                .timeout(Duration.ofSeconds(12))
                .header("User-Agent", "AnahataASI-Radio/1.0 (+https://anahata.uno)")
                .GET()
                .build();
        HttpResponse<byte[]> resp = getHttpClient().send(req, HttpResponse.BodyHandlers.ofByteArray());
        if (resp.statusCode() < 200 || resp.statusCode() >= 300) {
            throw new AgiToolException("Radio-Browser HTTP " + resp.statusCode());
        }

        JsonNode arr = MAPPER.readTree(resp.body());
        Map<String, String> found = new LinkedHashMap<>();
        if (arr.isArray()) {
            for (JsonNode n : arr) {
                String name = n.path("name").asText("").trim();
                String resolved = n.path("url_resolved").asText(n.path("url").asText("")).trim();
                String cc = n.path("countrycode").asText("").trim();
                int bitrate = n.path("bitrate").asInt(0);
                if (!name.isEmpty() && (resolved.startsWith("http://") || resolved.startsWith("https://"))) {
                    String lower = resolved.toLowerCase(Locale.ROOT);
                    if (lower.contains(".m3u8") || lower.contains(".m4a")) {
                        continue;
                    }
                    String label = name + (cc.isEmpty() ? "" : " [" + cc + "]")
                            + (bitrate > 0 ? " (" + bitrate + "k MP3)" : "");
                    found.put(label, resolved);
                }
            }
        }
        if (dynamicStations == null) {
            dynamicStations = new LinkedHashMap<>();
        }
        dynamicStations.putAll(found);
        propertyChangeSupport.firePropertyChange("stations", null, found.size());
        return found;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Injects the current playback status, airgap directory mode,
     * active station metadata, and available station list into the RAG message.
     * </p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        StringBuilder sb = new StringBuilder("\n## Radio Status\n");
        sb.append("- **Playing**: ").append(playing).append("\n");
        sb.append("- **Online Directory (Radio-Browser)**: ").append(onlineDirectoryEnabled ? "ENABLED" : "DISABLED (airgapped default)").append("\n");
        if (currentStationUrl != null) {
            sb.append("- **Current Station**: ").append(getStationName(currentStationUrl)).append(" (").append(currentStationUrl).append(")\n");
        }
        sb.append("- **Output Device**: ").append(selectedOutputDevice != null ? selectedOutputDevice.getName() : "Default").append("\n");

        sb.append("\n### Available Radio Stations\n");
        getAvailableStations().forEach((name, url) -> {
            sb.append("- ").append(name).append(": `").append(url).append("`").append("\n");
        });

        ragMessage.addTextPart(sb.toString());
    }

    /**
     * Starts playing a radio station.
     * @param url The station URL.
     * @return Status message.
     */
    @AgiTool("Starts playing a specific internet radio station by its URL (MP3 streams via JLayer).")
    public String start(@AgiToolParam(value = "The URL of the radio station to play.", rendererId = "uri") String url) {
        stop();

        String lowerUrl = url != null ? url.toLowerCase(Locale.ROOT) : "";
        String codecNote = (lowerUrl.contains(".m3u8") || lowerUrl.contains(".m4a"))
                ? " (Warning: JLayer only decodes MP3; HLS/AAC streams require the News/Live TV JavaFX player.)"
                : "";

        this.currentStationUrl = url;
        this.playing = true;
        propertyChangeSupport.firePropertyChange("playing", false, true);
        propertyChangeSupport.firePropertyChange("currentStationUrl", null, url);

        final AudioDevice device = selectedOutputDevice;

        playbackTask = getExecutorService().submit(() -> {
            try {
                HttpRequest req = HttpRequest.newBuilder(URI.create(url))
                        .timeout(Duration.ofSeconds(10))
                        .header("User-Agent", "AnahataASI-Radio/1.0 (+https://anahata.uno)")
                        .GET()
                        .build();
                HttpResponse<InputStream> resp = getHttpClient().send(req, HttpResponse.BodyHandlers.ofInputStream());
                if (resp.statusCode() < 200 || resp.statusCode() >= 300) {
                    throw new IllegalStateException("HTTP " + resp.statusCode() + " from " + url);
                }

                try (InputStream is = resp.body()) {
                    // BRIDGE: Use our custom reactive bridge to bypass rigid JLayer defaults
                    javazoom.jl.player.AudioDevice jlayerDevice = (device != null)
                            ? new BridgedJavaSoundAudioDevice(device)
                            : new JavaSoundAudioDevice();

                    player = new Player(is, jlayerDevice);
                    player.play();
                }
            } catch (Exception e) {
                log.error("Radio playback failed for: " + url, e);
                playing = false;
                propertyChangeSupport.firePropertyChange("playing", true, false);
            }
        });

        return "Radio playback started." + codecNote;
    }

    /**
     * Lazily creates the transient JDK HTTP client configured to follow standard redirects.
     *
     * @return Shared {@link HttpClient}.
     */
    private synchronized HttpClient getHttpClient() {
        if (httpClient == null) {
            httpClient = HttpClient.newBuilder()
                    .followRedirects(HttpClient.Redirect.NORMAL)
                    .connectTimeout(Duration.ofSeconds(6))
                    .build();
        }
        return httpClient;
    }

    /**
     * Stops the radio.
     * @return Status message.
     */
    @AgiTool("Stops the currently playing radio stream.")
    public String stop() {
        if (player != null) {
            player.close();
            player = null;
        }
        if (playbackTask != null) {
            playbackTask.cancel(true);
            playbackTask = null;
        }
        boolean old = playing;
        this.playing = false;
        propertyChangeSupport.firePropertyChange("playing", old, false);
        return "Radio stopped.";
    }

    /**
     * Selects the output device for the radio.
     * @param deviceId The unique ID of the output device.
     * @return Status message.
     */
    @AgiTool("Selects a specific device for radio playback.")
    public String selectOutputDevice(@AgiToolParam("The unique ID of the output device.") String deviceId) {
        AudioDevice device = AudioDevice.findDevice(Type.OUTPUT, deviceId);
        if (device == null) {
            throw new AgiToolException("Device not found: " + deviceId);
        }
        setSelectedOutputDevice(device);
        return "Radio output device selected: " + device.getName();
    }

    /**
     * A specialized JLayer-to-JavaSound bridge that routes streams to a specific {@link uno.anahata.asi.toolkit.audio.AudioDevice}.
     * Ported from JavaSoundAudioDevice (LGPL) to bypass private field restrictions and rigid hardware discovery.
     */
    private static class BridgedJavaSoundAudioDevice extends AudioDeviceBase {
        /**
         * The underlying Anahata hardware abstraction for the target device.
         */
        private final AudioDevice hardwareDevice;
        /**
         * The active JavaSound source data line.
         */
        private SourceDataLine source = null;
        /**
         * The audio format derived from the MP3 decoder.
         */
        private AudioFormat fmt = null;
        /**
         * Reusable buffer for byte conversion.
         */
        private byte[] byteBuf = new byte[4096];

        /**
         * Constructs a new bridged audio device for the specified hardware device.
         * @param hardwareDevice the target hardware audio device
         */
        public BridgedJavaSoundAudioDevice(AudioDevice hardwareDevice) {
            this.hardwareDevice = hardwareDevice;
        }

        /**
         * {@inheritDoc}
         * <p>
         * Implementation details: No-op. Hardware initialization is deferred
         * until {@code createSource()} to ensure thread-safety during stream
         * establishment.
         * </p>
         */
        @Override
        protected void openImpl() throws JavaLayerException {
            // Lazy initialization handled in createSource()
        }

        /**
         * Establishes the JavaSound source line matching the decoder's output
         * frequency and channel count. Opens and starts the line for real-time
         * playback.
         * @throws JavaLayerException if the hardware line cannot be obtained.
         */
        protected void createSource() throws JavaLayerException {
            try {
                Decoder decoder = getDecoder();
                fmt = new AudioFormat(decoder.getOutputFrequency(), 16, decoder.getOutputChannels(), true, false);
                source = hardwareDevice.getOutputLine(fmt);
                source.open(fmt);
                source.start();
            } catch (Exception ex) {
                throw new JavaLayerException("Cannot obtain source audio line for " + hardwareDevice.getName(), ex);
            }
        }

        /**
         * {@inheritDoc}
         * <p>
         * Implementation details: Lazily creates the source line if needed and
         * writes the decoded PCM samples to the hardware buffer.
         * </p>
         */
        @Override
        protected void writeImpl(short[] samples, int offs, int len) throws JavaLayerException {
            if (source == null) {
                createSource();
            }
            byte[] b = toByteArray(samples, offs, len);
            source.write(b, 0, len * 2);
        }

        /**
         * Converts short samples into a little-endian byte array for JavaSound
         * consumption. Manages internal buffer resizing to prevent allocations
         * during playback.
         * @param samples The raw PCM samples.
         * @param offs Buffer offset.
         * @param len Number of samples.
         * @return The converted byte buffer.
         */
        protected byte[] toByteArray(short[] samples, int offs, int len) {
            int byteLen = len * 2;
            if (byteBuf.length < byteLen) {
                byteBuf = new byte[byteLen + 1024];
            }
            int idx = 0;
            while (len-- > 0) {
                short s = samples[offs++];
                byteBuf[idx++] = (byte) s;
                byteBuf[idx++] = (byte) (s >>> 8);
            }
            return byteBuf;
        }

        /**
         * {@inheritDoc}
         * <p>
         * Implementation details: Safely stops and releases the hardware line to
         * allow other applications access to the audio device.
         * </p>
         */
        @Override
        protected void closeImpl() {
            if (source != null) {
                source.stop();
                source.close();
            }
        }

        /**
         * {@inheritDoc}
         * <p>
         * Implementation details: Drains the remaining audio from the hardware
         * buffer before finishing.
         * </p>
         */
        @Override
        protected void flushImpl() {
            if (source != null) {
                source.drain();
            }
        }

        /**
         * {@inheritDoc}
         * <p>
         * Implementation details: Returns the current microsecond position of the
         * source line converted to milliseconds.
         * </p>
         */
        @Override
        public int getPosition() {
            return (source != null) ? (int) (source.getMicrosecondPosition() / 1000) : 0;
        }
    }
}
