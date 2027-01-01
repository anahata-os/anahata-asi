/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit;

import java.awt.image.BufferedImage;
import java.awt.image.DataBufferByte;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HexFormat;
import java.util.Iterator;
import java.util.List;
import javax.imageio.IIOImage;
import javax.imageio.ImageIO;
import javax.imageio.ImageWriteParam;
import javax.imageio.ImageWriter;
import javax.imageio.stream.ImageOutputStream;
import lombok.AccessLevel;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import lombok.ToString;
import lombok.extern.slf4j.Slf4j;
import nu.pattern.OpenCV;
import org.apache.commons.lang3.StringUtils;
import org.opencv.core.Mat;
import org.opencv.videoio.VideoCapture;
import org.opencv.videoio.Videoio;
import uno.anahata.asi.AbstractAsiContainer;
import uno.anahata.asi.agi.message.BlobPart;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.agi.tool.AgiTool;
import uno.anahata.asi.agi.tool.AgiToolException;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AnahataToolkit;

/**
 * A hardware- and network-aware toolkit for discovering USB webcams, attaching
 * RTSP/HTTP IP cameras (such as Tapo or security cameras), capturing still
 * snapshots, and streaming live camera frames into multimodal and Live turns
 * via OpenCV.
 * <p>
 * Mirrors the {@link Screens} toolkit contract: cameras are only opened lazily
 * on explicit discovery, preview, or sharing requests so standard text turns
 * never wake hardware or blink laptop camera LEDs.
 * </p>
 * <p>
 * Each actively shared camera runs a single lightweight daemon grabber thread
 * that continuously drains OpenCV's OS/FFmpeg frame buffer into an immutable
 * {@link CapturedFrame} inside a {@code transient} {@link CameraRuntime}. This
 * eliminates stale buffered frames, decouples UI preview FPS from AI send rate
 * via {@link CameraInstance#getMinSendIntervalMs()}, and allows Swing panels
 * and floating PiP windows to render live video purely by polling without any
 * custom listener hooks.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@AgiToolkit("A toolkit for capturing webcam and IP/RTSP camera snapshots and live streaming.")
public class Webcam extends AnahataToolkit {

    /**
     * Default JPEG encoding quality (0.0–1.0) for webcam frames emitted to AI
     * turns and snapshots.
     */
    private static final float JPEG_QUALITY = 0.82f;

    /**
     * Default highest 0-based USB camera device index checked during discovery.
     * Bumped to 10 because Linux V4L2 often registers metadata nodes alongside
     * capture nodes.
     */
    private static final int DEFAULT_MAX_CAMERA_INDEX = 10;

    /**
     * Minimum interval between publishing {@link BufferedImage} snapshots for
     * local UI previews (~20 FPS ceiling), while OpenCV continues draining the
     * native buffer at the camera's own rate.
     */
    private static final long MIN_PREVIEW_PUBLISH_INTERVAL_MS = 50L;

    /**
     * Default maximum AI send rate interval in milliseconds (1 FPS) during
     * continuous Live context-provider loops.
     */
    public static final long DEFAULT_MIN_SEND_INTERVAL_MS = 1000L;

    /**
     * Maximum time in milliseconds to wait for the very first frame when
     * {@link #populateMessage(RagMessage)} starts a newly shared camera.
     */
    private static final long FIRST_FRAME_WAIT_MS = 1800L;

    /**
     * Number of consecutive empty or failed OpenCV frame reads before releasing
     * the stale capture handle and reconnecting.
     */
    private static final int MAX_CONSECUTIVE_READ_FAILURES = 5;
    /**
     * Initial wait in milliseconds before attempting to reopen a disconnected
     * camera handle.
     */
    private static final long RECONNECT_INITIAL_DELAY_MS = 1000L;
    /**
     * Maximum capped wait in milliseconds between camera reconnect probes so
     * replugged USB webcams rehook rapidly.
     */
    private static final long RECONNECT_MAX_DELAY_MS = 3000L;
    /**
     * Tracks whether the OpenCV native library has been loaded into the JVM.
     */
    private static volatile boolean openCvLoaded;

    /**
     * Persisted domain entity describing a configured USB or RTSP/HTTP camera
     * instance, its friendly label, sharing state, resolution override, mirror
     * preference, and AI send-rate throttling interval.
     */
    @Data
    @NoArgsConstructor
    public static class CameraInstance {

        /**
         * Stable unique identifier ({@code "usb:0"} or {@code "rtsp:<hash>"}).
         */
        private String id;

        /**
         * User-editable friendly camera name (e.g. {@code "Laptop Webcam"},
         * {@code "Chookpen Tapo"}).
         */
        private String name;

        /**
         * 0-based OpenCV USB device index, or {@code null} for URL streams.
         */
        private Integer deviceIdx;

        /**
         * RTSP/HTTP stream URL for IP/security cameras, or {@code null} for USB.
         */
        private String streamUrl;

        /**
         * Whether this camera is currently shared into multimodal and Live turns.
         */
        private boolean shared;

        /**
         * Optional per-camera media resolution override. If {@code null},
         * inherits the active session default from {@code RequestConfig}.
         */
        private MediaResolution mediaResolution;

        /**
         * Minimum interval in milliseconds between emitting frames to the model.
         * A value of {@code 0} emits on every turn/round.
         */
        private long minSendIntervalMs = DEFAULT_MIN_SEND_INTERVAL_MS;

        /**
         * Whether local preview UI should mirror the frame horizontally
         * (natural for self-view webcams; typically {@code false} for IP cams).
         */
        private boolean mirror;

        /**
         * Cached {@code "<width>x<height>"} resolution string from the most
         * recent opened stream or captured frame.
         */
        private String resolution;

        /**
         * Transient runtime grabber state owned directly by this camera instance.
         */
        @Getter(AccessLevel.NONE)
        @Setter(AccessLevel.NONE)
        @ToString.Exclude
        private transient CameraRuntime runtime;

        /**
         * Constructs a persisted {@link CameraInstance} configuration descriptor.
         *
         * @param id Unique identifier ({@code "usb:0"} or {@code "rtsp:<hash>"}).
         * @param name Friendly display name.
         * @param deviceIdx 0-based OpenCV USB device index, or {@code null}.
         * @param streamUrl RTSP/HTTP stream URL, or {@code null}.
         * @param shared Whether this camera is currently shared.
         * @param mediaResolution Optional per-camera resolution override.
         * @param minSendIntervalMs Minimum interval in ms between emitted AI frames.
         * @param mirror Whether local previews mirror horizontally.
         * @param resolution Cached {@code "<width>x<height>"} resolution string.
         */
        public CameraInstance(String id, String name, Integer deviceIdx, String streamUrl,
                boolean shared, MediaResolution mediaResolution, long minSendIntervalMs,
                boolean mirror, String resolution) {
            this.id = id;
            this.name = name;
            this.deviceIdx = deviceIdx;
            this.streamUrl = streamUrl;
            this.shared = shared;
            this.mediaResolution = mediaResolution;
            this.minSendIntervalMs = minSendIntervalMs;
            this.mirror = mirror;
            this.resolution = resolution;
        }

        /**
         * Returns {@code true} when this camera connects via a network stream URL
         * rather than a local USB index.
         *
         * @return {@code true} for URL-based cameras.
         */
        public boolean isUrlCamera() {
            return StringUtils.isNotBlank(streamUrl);
        }

        /**
         * Returns a concise display name, falling back to the USB index or id
         * when {@link #name} is blank.
         *
         * @return Human-readable display label.
         */
        public String getDisplayLabel() {
            if (StringUtils.isNotBlank(name)) {
                return name.trim();
            }
            if (deviceIdx != null) {
                return "Camera " + deviceIdx;
            }
            return "Stream " + id;
        }
    }

    /**
     * Immutable {@code transient} snapshot of a single decoded video frame held
     * in memory for zero-latency Swing rendering and on-demand JPEG encoding.
     */
    @Getter
    @AllArgsConstructor
    public static class CapturedFrame {

        /**
         * Decoded RGB/BGR image ready for direct Swing {@code Graphics2D} painting.
         */
        private final BufferedImage image;

        /**
         * Frame width in pixels.
         */
        private final int width;

        /**
         * Frame height in pixels.
         */
        private final int height;

        /**
         * Monotonic epoch timestamp (ms) when this frame was captured.
         */
        private final long capturedAtMs;
    }

    /**
     * Transient runtime state for a single active OpenCV camera grabber loop.
     * Kept completely off the Kryo serialization graph.
     */
    private static final class CameraRuntime {

        /**
         * Flag controlling the background grabber thread loop.
         */
        private volatile boolean running;

        /**
         * Most recently published decoded frame.
         */
        private volatile CapturedFrame latestFrame;

        /**
         * Epoch timestamp (ms) when a frame from this camera was last emitted to
         * the AI model. Polled by UI canvases to trigger the shutter pulse effect.
         */
        private volatile long lastSentAtMs;

        /**
         * Most recent runtime error message, or {@code null} when healthy.
         */
        private volatile String lastError;

        /**
         * Daemon thread draining the camera's native frame buffer.
         */
        private Thread grabberThread;
    }

    /**
     * Persisted list of discovered USB cameras and user-added RTSP/HTTP cameras.
     */
    @Getter
    private final List<CameraInstance> cameras = new ArrayList<>();

    /**
     * Intrinsic monitor guarding camera configuration mutations and runtime
     * lifecycle transitions.
     */
    private transient Object lock = new Object();

    /**
     * {@inheritDoc}
     * <p>
     * Restores the transient synchronization monitor after Kryo deserialization.
     * </p>
     */
    @Override
    public void rebind() {
        super.rebind();
        this.lock = new Object();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Releases all active OpenCV camera grabbers and broadcasts a {@code "shutdown"}
     * property change event so any attached UI previews dispose cleanly.
     * </p>
     */
    @Override
    public void shutdown() {
        super.shutdown();
        stopAllSharing();
        getPropertyChangeSupport().firePropertyChange("shutdown", false, true);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Contributes concise guidance describing USB discovery, RTSP/IP camera
     * registration, send-rate throttling, and snapshot display formatting.
     * </p>
     */
    @Override
    public List<String> getSystemInstructions() {
        return Collections.singletonList(
                "**Webcam Toolkit Instructions**:\n"
                + "- Use `listCameras` to discover available USB webcam devices, or `addStreamCamera` to register an RTSP/HTTP IP camera (e.g., Tapo `/stream2` for low-bandwidth AI vision).\n"
                + "- **Live Camera Sharing**: Shared cameras emit `image/jpeg` BlobParts automatically in multimodal and Live turns (throttled by each camera's `minSendIntervalMs`) without writing to disk.\n"
                + "- When referencing saved snapshot files written by `captureSnapshot`, render them with Markdown width syntax: `![Webcam](file:///path/to/image.jpg){width=500}`."
        );
    }

    /**
     * {@inheritDoc}
     * <p>
     * Emits fresh JPEG frames for each actively shared camera whose
     * {@link CameraInstance#getMinSendIntervalMs()} interval has elapsed. Never
     * probes hardware when no cameras are shared, and stays silent when all
     * shared cameras are currently throttled during a fast Live loop.
     * </p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) {
        List<CameraInstance> shared;
        synchronized (getLock()) {
            shared = cameras.stream().filter(CameraInstance::isShared).toList();
        }
        if (shared.isEmpty()) {
            return;
        }

        long now = System.currentTimeMillis();
        StringBuilder status = new StringBuilder();
        int emitted = 0;

        for (CameraInstance cam : shared) {
            CameraRuntime runtime = ensureGrabberRunning(cam);
            long minInterval = cam.getMinSendIntervalMs();
            if (minInterval > 0 && runtime.lastSentAtMs > 0 && (now - runtime.lastSentAtMs) < minInterval) {
                continue;
            }

            CapturedFrame frame = runtime.latestFrame;
            if (frame == null) {
                frame = awaitFirstFrame(runtime, FIRST_FRAME_WAIT_MS);
            }
            if (frame == null) {
                String err = runtime.lastError != null ? runtime.lastError : "Waiting for first frame";
                status.append("- **").append(cam.getDisplayLabel()).append("**: ").append(err).append("\n");
                continue;
            }

            try {
                byte[] jpeg = encodeJpeg(frame.getImage());
                ragMessage.addTextPart("### Live Capture: " + cam.getDisplayLabel() + " (" + frame.getWidth() + "x" + frame.getHeight() + ")");
                BlobPart part = ragMessage.addBlobPart("image/jpeg", jpeg);
                if (cam.getMediaResolution() != null) {
                    part.setMediaResolution(cam.getMediaResolution());
                }
                runtime.lastSentAtMs = System.currentTimeMillis();
                emitted++;
                status.append("- **").append(cam.getDisplayLabel()).append("**: Sent (").append(frame.getWidth()).append("x").append(frame.getHeight()).append(")\n");
            } catch (Exception e) {
                log.error("Failed to encode frame from camera {}", cam.getId(), e);
                status.append("- **").append(cam.getDisplayLabel()).append("**: Error - ").append(e.getMessage()).append("\n");
            }
        }

        if (emitted > 0 || status.length() > 0) {
            ragMessage.addTextPart("## Webcam Status\n" + status);
        }
    }

    /**
     * Probes available USB webcam devices from index {@code 0} up to
     * {@code maxIndex} inclusive, updates the persisted {@link #cameras} list
     * while preserving user-assigned names and settings, and notifies UI
     * listeners.
     * <p>
     * OpenCV provides no cross-platform device enumeration API; probing integer
     * indexes via {@link VideoCapture} is the portable mechanism.
     * </p>
     *
     * @param maxIndex Optional highest 0-based camera index to probe (defaults to 10).
     * @return A human-readable summary of discovered USB cameras and resolutions.
     * @throws Exception If OpenCV native libraries fail to load.
     */
    @AgiTool("Discovers available USB webcam devices and their default resolutions.")
    public String listCameras(
            @AgiToolParam(value = "Optional highest 0-based camera index to probe (defaults to 10).", required = false) Integer maxIndex) throws Exception {
        ensureOpenCvLoaded();
        int limit = (maxIndex != null && maxIndex >= 0) ? maxIndex : DEFAULT_MAX_CAMERA_INDEX;
        List<CameraInstance> found = new ArrayList<>();

        synchronized (getLock()) {
            for (int i = 0; i <= limit; i++) {
                String id = usbId(i);
                CameraInstance existing = findCameraLocked(id);
                CameraRuntime active = existing != null ? existing.runtime : null;
                if (active != null && active.running && active.latestFrame != null) {
                    String res = active.latestFrame.getWidth() + "x" + active.latestFrame.getHeight();
                    existing.setResolution(res);
                    found.add(existing);
                    continue;
                }

                VideoCapture probe = new VideoCapture(i);
                try {
                    if (probe.isOpened()) {
                        String res = readResolution(probe);
                        CameraInstance cam = findCameraLocked(id);
                        if (cam == null) {
                            cam = new CameraInstance(id, "Camera " + i, i, null, false, null, DEFAULT_MIN_SEND_INTERVAL_MS, true, res);
                            cameras.add(cam);
                        } else {
                            cam.setResolution(res);
                        }
                        found.add(cam);
                    }
                } finally {
                    probe.release();
                }
            }
        }

        getPropertyChangeSupport().firePropertyChange("camerasChanged", null, null);
        if (found.isEmpty()) {
            return "No USB webcams detected (probed indexes 0.." + limit + ").";
        }
        StringBuilder sb = new StringBuilder("Discovered ").append(found.size()).append(" USB camera(s):");
        for (CameraInstance cam : found) {
            sb.append("\n- ").append(cam.getDisplayLabel())
                    .append(" [id=").append(cam.getId())
                    .append("] (").append(cam.getResolution()).append(")");
        }
        return sb.toString();
    }

    /**
     * Registers a new RTSP or HTTP IP/security camera stream (such as a Tapo
     * camera) as a persisted {@link CameraInstance}.
     *
     * @param name Friendly display name (e.g. {@code "Chookpen Tapo"}).
     * @param streamUrl RTSP or HTTP stream URL (credentials are masked in logs).
     * @param mediaResolution Optional per-camera resolution override.
     * @param minSendIntervalMs Optional minimum send interval in ms (defaults to 1000).
     * @return Summary confirming the registered camera ID.
     * @throws AgiToolException If the URL is blank.
     */
    @AgiTool("Registers an RTSP or HTTP IP/security camera stream as a configurable camera instance.")
    public String addStreamCamera(
            @AgiToolParam(value = "Optional friendly display name (e.g. 'Chookpen Tapo').", required = false) String name,
            @AgiToolParam("RTSP or HTTP stream URL (e.g. rtsp://user:pass@host:554/stream2).") String streamUrl,
            @AgiToolParam(value = "Optional media resolution override for this camera.", required = false) MediaResolution mediaResolution,
            @AgiToolParam(value = "Optional minimum interval in ms between frames sent to the AI (defaults to 1000).", required = false) Long minSendIntervalMs) throws AgiToolException {
        if (StringUtils.isBlank(streamUrl)) {
            throw new AgiToolException("Stream URL cannot be blank.");
        }
        String trimmedUrl = streamUrl.trim();
        String id = rtspId(trimmedUrl);
        long interval = (minSendIntervalMs != null && minSendIntervalMs >= 0L) ? minSendIntervalMs : DEFAULT_MIN_SEND_INTERVAL_MS;
        String label = StringUtils.isNotBlank(name) ? name.trim() : "IP Camera " + id.substring(5, Math.min(9, id.length()));

        synchronized (getLock()) {
            CameraInstance existing = findCameraLocked(id);
            if (existing != null) {
                existing.setName(label);
                existing.setStreamUrl(trimmedUrl);
                existing.setMediaResolution(mediaResolution);
                existing.setMinSendIntervalMs(interval);
                getPropertyChangeSupport().firePropertyChange("camerasChanged", null, null);
                return "Updated stream camera '" + label + "' [id=" + id + "] (" + maskCredentials(trimmedUrl) + ").";
            }
            CameraInstance cam = new CameraInstance(id, label, null, trimmedUrl, false, mediaResolution, interval, false, null);
            cameras.add(cam);
        }
        getPropertyChangeSupport().firePropertyChange("camerasChanged", null, null);
        return "Added stream camera '" + label + "' [id=" + id + "] (" + maskCredentials(trimmedUrl) + ").";
    }

    /**
     * Stops sharing (if active) and removes a configured camera instance.
     *
     * @param cameraId The camera ID, USB index string, or display name.
     * @return Confirmation message.
     * @throws AgiToolException If no matching camera exists.
     */
    @AgiTool("Stops and removes a configured camera instance by ID, index, or name.")
    public String removeCamera(@AgiToolParam("Camera ID (e.g. 'usb:0' or 'rtsp:...'), USB index, or display name.") String cameraId) throws AgiToolException {
        CameraInstance removed;
        CameraRuntime runtime;
        synchronized (getLock()) {
            removed = resolveCameraLocked(cameraId);
            if (removed == null) {
                throw new AgiToolException("Unknown camera: " + cameraId);
            }
            removed.setShared(false);
            cameras.remove(removed);
            runtime = removed.runtime;
            removed.runtime = null;
        }
        stopRuntime(runtime);
        getPropertyChangeSupport().firePropertyChange("sharingChanged", null, null);
        getPropertyChangeSupport().firePropertyChange("camerasChanged", null, null);
        return "Removed camera '" + removed.getDisplayLabel() + "' [id=" + removed.getId() + "].";
    }

    /**
     * Toggles live sharing for a USB or RTSP camera instance.
     *
     * @param cameraRef Camera ID ({@code "usb:0"}, {@code "rtsp:..."}), USB index string, or name.
     * @param mediaResolution Optional per-camera media resolution override.
     * @return Status message confirming whether sharing started or stopped.
     * @throws Exception If OpenCV cannot load or start the camera stream.
     */
    @AgiTool("Starts or stops live sharing a webcam or IP/RTSP camera in multimodal and Live turns.")
    public String toggleCameraSharing(
            @AgiToolParam("Camera ID (e.g. 'usb:0' or 'rtsp:...'), 0-based USB index, or display name.") String cameraRef,
            @AgiToolParam(value = "Optional media resolution override for this camera. If omitted, keeps existing or inherits default.", required = false) MediaResolution mediaResolution) throws Exception {
        CameraInstance cam = resolveOrRegisterUsb(cameraRef);
        boolean nowShared;
        synchronized (getLock()) {
            nowShared = !cam.isShared();
            if (mediaResolution != null) {
                cam.setMediaResolution(mediaResolution);
            }
        }
        setCameraShared(cam.getId(), nowShared);
        return (nowShared ? "Started sharing " : "Stopped sharing ") + cam.getDisplayLabel() + " [id=" + cam.getId() + "]";
    }

    /**
     * Captures a single JPEG snapshot from a camera (reusing its active grabber
     * frame when shared, or opening a temporary handle when idle), writes it to
     * disk, attaches it to the tool response, and returns its path.
     *
     * @param cameraRef Camera ID, 0-based USB index string, or display name.
     * @param mediaResolution Optional per-snapshot media resolution override.
     * @return Absolute file path of the saved JPEG snapshot.
     * @throws Exception If capturing or writing the snapshot fails.
     */
    @AgiTool("Captures a single JPEG snapshot from a webcam or IP camera, writes it to disk, attaches it to the tool response, and returns its absolute file path.")
    public String captureSnapshot(
            @AgiToolParam("Camera ID (e.g. 'usb:0' or 'rtsp:...'), 0-based USB index, or display name.") String cameraRef,
            @AgiToolParam(value = "Optional media resolution override for this snapshot.", required = false) MediaResolution mediaResolution) throws Exception {
        CameraInstance cam = resolveOrRegisterUsb(cameraRef);
        log("Capturing snapshot from " + cam.getDisplayLabel());
        CapturedFrame frame = captureSingleFrame(cam.getId());
        byte[] jpeg = encodeJpeg(frame.getImage());
        Path webcamDir = AbstractAsiContainer.getWorkDirSubDir("webcam");
        String safeId = cam.getId().replaceAll("[^a-zA-Z0-9_-]", "_");
        Path file = webcamDir.resolve("webcam_" + safeId + "_" + System.currentTimeMillis() + ".jpg");
        Files.write(file, jpeg);
        file.toFile().deleteOnExit();
        log("Snapshot saved to " + file.toAbsolutePath() + " and attaching to tool response");
        addAttachment(file).setMediaResolution(mediaResolution);
        return file.toAbsolutePath().toString();
    }

    /**
     * Returns an immutable snapshot of all configured cameras.
     *
     * @return List of configured {@link CameraInstance}s.
     */
    public List<CameraInstance> getCameraInstances() {
        synchronized (getLock()) {
            return new ArrayList<>(cameras);
        }
    }

    /**
     * Looks up a configured camera by its exact {@link CameraInstance#getId()}.
     *
     * @param cameraId The unique camera identifier.
     * @return The matching instance, or {@code null}.
     */
    public CameraInstance getCamera(String cameraId) {
        synchronized (getLock()) {
            return findCameraLocked(cameraId);
        }
    }

    /**
     * Gets the total number of cameras currently flagged as shared.
     *
     * @return Count of actively shared cameras.
     */
    public int getSharedCount() {
        synchronized (getLock()) {
            return (int) cameras.stream().filter(CameraInstance::isShared).count();
        }
    }

    /**
     * Explicitly starts or stops live sharing for a camera ID and manages its
     * background OpenCV grabber thread.
     *
     * @param cameraId Unique camera identifier.
     * @param shared {@code true} to start sharing and grabbing; {@code false} to stop.
     * @throws Exception If OpenCV cannot be loaded when starting.
     */
    public void setCameraShared(String cameraId, boolean shared) throws Exception {
        CameraInstance cam;
        CameraRuntime runtimeToStop = null;
        synchronized (getLock()) {
            cam = findCameraLocked(cameraId);
            if (cam == null) {
                throw new AgiToolException("Unknown camera ID: " + cameraId);
            }
            cam.setShared(shared);
            if (!shared) {
                runtimeToStop = cam.runtime;
                cam.runtime = null;
            }
        }
        if (shared) {
            ensureOpenCvLoaded();
            ensureGrabberRunning(cam);
        } else {
            stopRuntime(runtimeToStop);
        }
        getPropertyChangeSupport().firePropertyChange("sharingChanged", null, null);
    }

    /**
     * Updates the user-editable display name of a camera instance.
     *
     * @param cameraId Unique camera identifier.
     * @param newName New friendly display name.
     */
    public void renameCamera(String cameraId, String newName) {
        boolean changed = false;
        synchronized (getLock()) {
            CameraInstance cam = findCameraLocked(cameraId);
            if (cam != null && StringUtils.isNotBlank(newName)) {
                String trimmed = newName.trim();
                if (!trimmed.equals(cam.getName())) {
                    cam.setName(trimmed);
                    changed = true;
                }
            }
        }
        if (changed) {
            getPropertyChangeSupport().firePropertyChange("camerasChanged", null, null);
        }
    }

    /**
     * Updates the per-camera {@link MediaResolution} override.
     *
     * @param cameraId Unique camera identifier.
     * @param mediaResolution New resolution override, or {@code null} to inherit default.
     */
    public void setCameraMediaResolution(String cameraId, MediaResolution mediaResolution) {
        synchronized (getLock()) {
            CameraInstance cam = findCameraLocked(cameraId);
            if (cam != null) {
                cam.setMediaResolution(mediaResolution);
            }
        }
        getPropertyChangeSupport().firePropertyChange("sharingChanged", null, null);
    }

    /**
     * Updates the minimum AI send interval in milliseconds for a camera.
     *
     * @param cameraId Unique camera identifier.
     * @param minSendIntervalMs Minimum interval in ms ({@code 0} for every turn).
     */
    public void setCameraMinSendIntervalMs(String cameraId, long minSendIntervalMs) {
        synchronized (getLock()) {
            CameraInstance cam = findCameraLocked(cameraId);
            if (cam != null) {
                cam.setMinSendIntervalMs(Math.max(0L, minSendIntervalMs));
            }
        }
    }

    /**
     * Updates whether local UI previews mirror this camera horizontally.
     *
     * @param cameraId Unique camera identifier.
     * @param mirror {@code true} to mirror horizontally in local previews.
     */
    public void setCameraMirror(String cameraId, boolean mirror) {
        synchronized (getLock()) {
            CameraInstance cam = findCameraLocked(cameraId);
            if (cam != null) {
                cam.setMirror(mirror);
            }
        }
    }

    /**
     * Stops sharing all active cameras and terminates every running grabber thread.
     */
    public void stopAllSharing() {
        List<CameraRuntime> toStop = new ArrayList<>();
        boolean hadShared = false;
        synchronized (getLock()) {
            for (CameraInstance cam : cameras) {
                if (cam.isShared() || cam.runtime != null) {
                    hadShared = true;
                }
                cam.setShared(false);
                if (cam.runtime != null) {
                    toStop.add(cam.runtime);
                    cam.runtime = null;
                }
            }
        }
        for (CameraRuntime runtime : toStop) {
            stopRuntime(runtime);
        }
        if (hadShared) {
            getPropertyChangeSupport().firePropertyChange("sharingChanged", null, null);
        }
    }

    /**
     * Returns the latest decoded {@link CapturedFrame} held in RAM for a camera,
     * or {@code null} if no frame has been grabbed yet. Lazily ensures the
     * grabber thread is running if the camera is currently marked as shared.
     *
     * @param cameraId Unique camera identifier.
     * @return Latest {@link CapturedFrame}, or {@code null}.
     */
    public CapturedFrame getLatestFrame(String cameraId) {
        CameraRuntime runtime = null;
        CameraInstance sharedCam = null;
        synchronized (getLock()) {
            CameraInstance cam = findCameraLocked(cameraId);
            if (cam != null) {
                runtime = cam.runtime;
                if (runtime == null && cam.isShared()) {
                    sharedCam = cam;
                }
            }
        }
        if (sharedCam != null) {
            runtime = ensureGrabberRunning(sharedCam);
        }
        return runtime != null ? runtime.latestFrame : null;
    }

    /**
     * Returns the epoch timestamp (ms) when a frame from this camera was last
     * emitted to the AI model, or {@code 0L} if none has been sent yet.
     *
     * @param cameraId Unique camera identifier.
     * @return Last sent timestamp in milliseconds.
     */
    public long getLastSentAtMs(String cameraId) {
        synchronized (getLock()) {
            CameraInstance cam = findCameraLocked(cameraId);
            return (cam != null && cam.runtime != null) ? cam.runtime.lastSentAtMs : 0L;
        }
    }

    /**
     * Returns the latest runtime capture error message for a camera, or
     * {@code null} when healthy or inactive.
     *
     * @param cameraId Unique camera identifier.
     * @return Error message string, or {@code null}.
     */
    public String getLastError(String cameraId) {
        synchronized (getLock()) {
            CameraInstance cam = findCameraLocked(cameraId);
            return (cam != null && cam.runtime != null) ? cam.runtime.lastError : null;
        }
    }

    /**
     * Captures a single {@link CapturedFrame} for one-shot preview or snapshot
     * operations. Reuses the active grabber's latest frame when sharing is
     * active; otherwise opens and immediately closes a temporary handle.
     *
     * @param cameraId Unique camera identifier.
     * @return Decoded {@link CapturedFrame}.
     * @throws Exception If OpenCV cannot open the camera or read a valid frame.
     */
    public CapturedFrame captureSingleFrame(String cameraId) throws Exception {
        CameraInstance cam;
        CameraRuntime active;
        synchronized (getLock()) {
            cam = findCameraLocked(cameraId);
            if (cam == null) {
                throw new AgiToolException("Unknown camera ID: " + cameraId);
            }
            active = cam.runtime;
        }
        if (active != null && active.running && active.latestFrame != null) {
            return active.latestFrame;
        }

        ensureOpenCvLoaded();
        VideoCapture cap = openCapture(cam);
        Mat mat = new Mat();
        try {
            if (!cap.isOpened()) {
                throw new AgiToolException("Could not open camera '" + cam.getDisplayLabel() + "'.");
            }
            // Grab a couple frames so newly awakened USB/IP cameras settle auto-exposure.
            boolean readOk = false;
            for (int attempt = 0; attempt < 3; attempt++) {
                readOk = cap.read(mat) && !mat.empty();
            }
            if (!readOk) {
                throw new AgiToolException("Camera '" + cam.getDisplayLabel() + "' returned an empty frame.");
            }
            BufferedImage image = matToBufferedImage(mat);
            String res = image.getWidth() + "x" + image.getHeight();
            synchronized (getLock()) {
                cam.setResolution(res);
            }
            return new CapturedFrame(image, image.getWidth(), image.getHeight(), System.currentTimeMillis());
        } finally {
            mat.release();
            cap.release();
        }
    }

    /**
     * Masks embedded {@code user:password@} credentials in stream URLs before
     * printing them in UI tooltips, logs, or tool responses.
     *
     * @param url Raw stream URL.
     * @return Sanitized URL safe for display.
     */
    public static String maskCredentials(String url) {
        if (url == null) {
            return "";
        }
        return url.replaceAll("(://)([^/@:]+):([^/@]+)@", "$1***:***@");
    }

    /**
     * Ensures a background daemon grabber thread is running for a shared camera
     * instance so OpenCV's ring buffer is continuously drained.
     *
     * @param cam The camera instance to stream.
     * @return The active {@link CameraRuntime}.
     */
    private CameraRuntime ensureGrabberRunning(CameraInstance cam) {
        synchronized (getLock()) {
            CameraRuntime existing = cam.runtime;
            if (existing != null && existing.running && existing.grabberThread != null && existing.grabberThread.isAlive()) {
                return existing;
            }
            CameraRuntime runtime = new CameraRuntime();
            runtime.running = true;
            Thread thread = new Thread(() -> runGrabberLoop(cam, runtime), "webcam-grab-" + cam.getId());
            thread.setDaemon(true);
            runtime.grabberThread = thread;
            cam.runtime = runtime;
            thread.start();
            return runtime;
        }
    }

    /**
     * Dedicated native grabber loop executed per shared camera with automatic
     * USB hot-unplug/replug and RTSP stream recovery.
     * <p>
     * Owns its {@link VideoCapture} and {@link Mat} exclusively so
     * {@code read()} and {@code release()} never race natively. If opening
     * fails or {@link #MAX_CONSECUTIVE_READ_FAILURES} consecutive frame reads
     * fail (e.g. a nudged USB cable or dropped RTSP connection), the stale
     * native handle is immediately released so the OS frees the V4L2 device
     * node, and the loop automatically reconnects with capped backoff.</p>
     *
     * @param runtime Runtime state holder for this grabber.
     * @param cam Target camera descriptor.
     */
    private void runGrabberLoop(CameraInstance cam, CameraRuntime runtime) {
        try {
            ensureOpenCvLoaded();
        } catch (Throwable t) {
            runtime.lastError = "OpenCV load failed: " + t.getMessage();
            runtime.running = false;
            log.error("Failed to load OpenCV for camera {}", cam.getId(), t);
            return;
        }

        Mat mat = new Mat();
        long reconnectDelayMs = RECONNECT_INITIAL_DELAY_MS;
        try {
            while (runtime.running && !Thread.currentThread().isInterrupted()) {
                VideoCapture cap = null;
                try {
                    cap = openCapture(cam);
                    if (!cap.isOpened()) {
                        runtime.latestFrame = null;
                        runtime.lastError = "Disconnected — waiting to reconnect ("
                                + (cam.isUrlCamera() ? maskCredentials(cam.getStreamUrl()) : "USB device " + cam.getDeviceIdx()) + ")";
                        log.warn("Could not open camera {} — retrying in {}ms", cam.getId(), reconnectDelayMs);
                        sleepQuietly(reconnectDelayMs);
                        reconnectDelayMs = Math.min(RECONNECT_MAX_DELAY_MS, reconnectDelayMs + 500L);
                        continue;
                    }

                    log.info("Camera {} connected and streaming.", cam.getId());
                    runtime.lastError = null;
                    reconnectDelayMs = RECONNECT_INITIAL_DELAY_MS;
                    long lastPublishedMs = 0L;
                    int consecutiveFailures = 0;

                    while (runtime.running && !Thread.currentThread().isInterrupted()) {
                        if (!cap.read(mat) || mat.empty()) {
                            consecutiveFailures++;
                            if (consecutiveFailures >= MAX_CONSECUTIVE_READ_FAILURES) {
                                runtime.latestFrame = null;
                                runtime.lastError = "Camera disconnected — reconnecting...";
                                log.warn("Camera {} lost signal ({} consecutive read failures); releasing handle to reconnect.",
                                        cam.getId(), consecutiveFailures);
                                break;
                            }
                            runtime.lastError = "Signal interrupted — retrying (" + consecutiveFailures + "/" + MAX_CONSECUTIVE_READ_FAILURES + ")...";
                            sleepQuietly(150L);
                            continue;
                        }
                        consecutiveFailures = 0;
                        long now = System.currentTimeMillis();
                        if (now - lastPublishedMs >= MIN_PREVIEW_PUBLISH_INTERVAL_MS) {
                            BufferedImage image = matToBufferedImage(mat);
                            int w = image.getWidth();
                            int h = image.getHeight();
                            runtime.latestFrame = new CapturedFrame(image, w, h, now);
                            runtime.lastError = null;
                            lastPublishedMs = now;
                            cam.setResolution(w + "x" + h);
                        }
                    }
                } catch (Throwable t) {
                    runtime.latestFrame = null;
                    runtime.lastError = "Capture error (" + t.getMessage() + ") — reconnecting...";
                    log.warn("Grabber read failed for camera {} — releasing handle to reconnect: {}", cam.getId(), t.getMessage(), t);
                } finally {
                    if (cap != null) {
                        try {
                            cap.release();
                        } catch (Throwable releaseErr) {
                            log.debug("Ignoring VideoCapture.release() error for {}: {}", cam.getId(), releaseErr.getMessage());
                        }
                    }
                }

                if (runtime.running && !Thread.currentThread().isInterrupted()) {
                    sleepQuietly(reconnectDelayMs);
                    reconnectDelayMs = Math.min(RECONNECT_MAX_DELAY_MS, reconnectDelayMs + 500L);
                }
            }
        } finally {
            runtime.running = false;
            mat.release();
        }
    }

    /**
     * Stops a running grabber thread and waits briefly for native cleanup.
     *
     * @param runtime The runtime to stop, or {@code null}.
     */
    private static void stopRuntime(CameraRuntime runtime) {
        if (runtime == null) {
            return;
        }
        runtime.running = false;
        Thread thread = runtime.grabberThread;
        if (thread != null && thread != Thread.currentThread()) {
            thread.interrupt();
            try {
                thread.join(1500L);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
        }
    }

    /**
     * Waits briefly for a newly opened grabber runtime to publish its first frame.
     *
     * @param runtime Active grabber runtime.
     * @param timeoutMs Maximum wait time in milliseconds.
     * @return First captured frame, or {@code null} on timeout or failure.
     */
    private static CapturedFrame awaitFirstFrame(CameraRuntime runtime, long timeoutMs) {
        long deadline = System.currentTimeMillis() + timeoutMs;
        while (runtime.running && runtime.latestFrame == null && System.currentTimeMillis() < deadline) {
            sleepQuietly(40L);
        }
        return runtime.latestFrame;
    }

    /**
     * Opens a new OpenCV {@link VideoCapture} for either a USB index or URL stream.
     *
     * @param cam Camera descriptor.
     * @return Newly created {@link VideoCapture}.
     */
    private static VideoCapture openCapture(CameraInstance cam) {
        if (cam.isUrlCamera()) {
            return new VideoCapture(cam.getStreamUrl());
        }
        return new VideoCapture(cam.getDeviceIdx());
    }

    /**
     * Converts an OpenCV {@link Mat} directly into a heap-managed
     * {@link BufferedImage} without JPEG round-tripping.
     *
     * @param mat Non-empty OpenCV frame matrix.
     * @return Newly allocated {@link BufferedImage}.
     */
    private static BufferedImage matToBufferedImage(Mat mat) {
        int width = mat.cols();
        int height = mat.rows();
        int channels = mat.channels();

        if (channels == 3) {
            BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_3BYTE_BGR);
            byte[] target = ((DataBufferByte) image.getRaster().getDataBuffer()).getData();
            mat.get(0, 0, target);
            return image;
        }
        if (channels == 1) {
            BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_BYTE_GRAY);
            byte[] target = ((DataBufferByte) image.getRaster().getDataBuffer()).getData();
            mat.get(0, 0, target);
            return image;
        }
        // 4-channel BGRA fallback: strip alpha byte into TYPE_3BYTE_BGR.
        byte[] src = new byte[width * height * channels];
        mat.get(0, 0, src);
        BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_3BYTE_BGR);
        byte[] dst = ((DataBufferByte) image.getRaster().getDataBuffer()).getData();
        for (int i = 0, j = 0; i < src.length && j + 2 < dst.length; i += channels, j += 3) {
            dst[j] = src[i];
            dst[j + 1] = src[i + 1];
            dst[j + 2] = src[i + 2];
        }
        return image;
    }

    /**
     * Encodes a {@link BufferedImage} into JPEG bytes using {@link #JPEG_QUALITY}.
     *
     * @param image Source image.
     * @return Raw JPEG bytes.
     * @throws Exception If JPEG encoding fails.
     */
    private static byte[] encodeJpeg(BufferedImage image) throws Exception {
        ByteArrayOutputStream baos = new ByteArrayOutputStream(64 * 1024);
        Iterator<ImageWriter> writers = ImageIO.getImageWritersByFormatName("jpg");
        if (!writers.hasNext()) {
            throw new AgiToolException("No JPEG ImageWriter available in this JVM.");
        }
        ImageWriter writer = writers.next();
        try (ImageOutputStream ios = ImageIO.createImageOutputStream(baos)) {
            writer.setOutput(ios);
            ImageWriteParam param = writer.getDefaultWriteParam();
            if (param.canWriteCompressed()) {
                param.setCompressionMode(ImageWriteParam.MODE_EXPLICIT);
                param.setCompressionQuality(JPEG_QUALITY);
            }
            writer.write(null, new IIOImage(image, null, null), param);
        } finally {
            writer.dispose();
        }
        return baos.toByteArray();
    }

    /**
     * Resolves a camera reference (ID, USB index string, or friendly name),
     * registering a USB camera descriptor on demand when given a numeric index.
     *
     * @param cameraRef Camera identifier string.
     * @return Matching or newly created {@link CameraInstance}.
     * @throws AgiToolException If the reference cannot be resolved.
     */
    private CameraInstance resolveOrRegisterUsb(String cameraRef) throws AgiToolException {
        if (StringUtils.isBlank(cameraRef)) {
            throw new AgiToolException("Camera reference cannot be blank.");
        }
        synchronized (getLock()) {
            CameraInstance found = resolveCameraLocked(cameraRef.trim());
            if (found != null) {
                return found;
            }
            try {
                int idx = Integer.parseInt(cameraRef.trim());
                if (idx >= 0) {
                    CameraInstance cam = new CameraInstance(usbId(idx), "Camera " + idx, idx, null, false, null, DEFAULT_MIN_SEND_INTERVAL_MS, true, null);
                    cameras.add(cam);
                    return cam;
                }
            } catch (NumberFormatException ignored) {
                // Not a numeric USB index; fall through to clean error.
            }
            throw new AgiToolException("Unknown camera: " + cameraRef + ". Run listCameras or addStreamCamera first.");
        }
    }

    /**
     * Looks up a camera by ID, numeric USB index, or case-insensitive name.
     * Caller must hold {@link #getLock()}.
     *
     * @param ref Lookup key.
     * @return Matching {@link CameraInstance}, or {@code null}.
     */
    private CameraInstance resolveCameraLocked(String ref) {
        CameraInstance byId = findCameraLocked(ref);
        if (byId != null) {
            return byId;
        }
        String usbKey = null;
        try {
            int idx = Integer.parseInt(ref);
            usbKey = usbId(idx);
        } catch (NumberFormatException ignored) {
            // Try name lookup below.
        }
        if (usbKey != null) {
            CameraInstance byUsb = findCameraLocked(usbKey);
            if (byUsb != null) {
                return byUsb;
            }
        }
        return cameras.stream()
                .filter(c -> c.getName() != null && c.getName().equalsIgnoreCase(ref))
                .findFirst()
                .orElse(null);
    }

    /**
     * Looks up a camera by exact ID. Caller must hold {@link #getLock()}.
     *
     * @param id Exact camera ID.
     * @return Matching {@link CameraInstance}, or {@code null}.
     */
    private CameraInstance findCameraLocked(String id) {
        return cameras.stream()
                .filter(c -> c.getId().equals(id))
                .findFirst()
                .orElse(null);
    }

    /**
     * Builds the canonical ID for a local USB camera index.
     *
     * @param deviceIdx 0-based USB device index.
     * @return Canonical ID string.
     */
    private static String usbId(int deviceIdx) {
        return "usb:" + deviceIdx;
    }

    /**
     * Builds a stable deterministic ID for a stream camera URL using a short
     * SHA-256 prefix (never exposing URL credentials in the ID).
     *
     * @param streamUrl Raw RTSP/HTTP URL.
     * @return Canonical ID string.
     */
    private static String rtspId(String streamUrl) {
        try {
            byte[] digest = MessageDigest.getInstance("SHA-256").digest(streamUrl.getBytes(StandardCharsets.UTF_8));
            return "rtsp:" + HexFormat.of().formatHex(digest).substring(0, 8);
        } catch (Exception e) {
            return "rtsp:" + Integer.toHexString(streamUrl.hashCode());
        }
    }

    /**
     * Ensures the OpenCV native shared library is loaded exactly once per JVM.
     */
    private static void ensureOpenCvLoaded() {
        if (openCvLoaded) {
            return;
        }
        synchronized (Webcam.class) {
            if (!openCvLoaded) {
                OpenCV.loadLocally();
                openCvLoaded = true;
                log.info("Loaded OpenCV native library for Webcam toolkit");
            }
        }
    }

    /**
     * Returns the transient lock monitor, lazily recreating it if accessed
     * prior to {@link #rebind()}.
     *
     * @return The lock object.
     */
    private Object getLock() {
        if (lock == null) {
            lock = new Object();
        }
        return lock;
    }

    /**
     * Sleeps briefly while respecting thread interruption.
     *
     * @param millis Sleep duration in milliseconds.
     */
    private static void sleepQuietly(long millis) {
        try {
            Thread.sleep(millis);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
        }
    }

    /**
     * Formats the default capture frame dimensions reported by an open camera.
     *
     * @param capture The opened {@link VideoCapture}.
     * @return Resolution string in {@code "<width>x<height>"} format.
     */
    private static String readResolution(VideoCapture capture) {
        int width = (int) Math.round(capture.get(Videoio.CAP_PROP_FRAME_WIDTH));
        int height = (int) Math.round(capture.get(Videoio.CAP_PROP_FRAME_HEIGHT));
        return width + "x" + height;
    }
}
