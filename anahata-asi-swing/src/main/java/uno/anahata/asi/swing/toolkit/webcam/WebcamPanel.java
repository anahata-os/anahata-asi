/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.webcam;

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.Font;
import java.awt.GridLayout;
import java.awt.event.FocusAdapter;
import java.awt.event.FocusEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.image.BufferedImage;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTextField;
import javax.swing.JToggleButton;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.Timer;
import javax.swing.border.EmptyBorder;
import lombok.AllArgsConstructor;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.components.DisplayableListCellRenderer;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.swing.icons.DeleteIcon;
import uno.anahata.asi.swing.icons.LinkIcon;
import uno.anahata.asi.swing.icons.PipIcon;
import uno.anahata.asi.swing.icons.PreviewEyeIcon;
import uno.anahata.asi.swing.icons.SearchIcon;
import uno.anahata.asi.swing.icons.StopIcon;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.toolkit.Webcam;
import uno.anahata.asi.swing.toolkit.Webcam.CameraInstance;
import uno.anahata.asi.swing.toolkit.Webcam.CapturedFrame;

/**
 * Reusable Swing control panel for discovering USB webcams, registering
 * RTSP/HTTP IP camera streams, naming cameras, toggling live AI sharing,
 * configuring per-camera {@link MediaResolution} and send-rate intervals, and
 * popping out floating {@link WebcamPipWindow} FaceTime previews.
 * <p>
 * Mirrors {@link uno.anahata.asi.swing.toolkit.screens.ScreensPanel} with
 * compact horizontal bezel cards and a lightweight 15 FPS Swing repaint timer
 * that starts and stops automatically with panel visibility.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class WebcamPanel extends JPanel {

    /**
     * Compact 16:9 preview width in pixels inside each camera card.
     */
    private static final int CARD_PREVIEW_WIDTH = 266;

    /**
     * Standardized preview height in pixels matching {@code ScreensPanel}.
     */
    private static final int CARD_PREVIEW_HEIGHT = 150;

    /**
     * Preset send-rate choices for throttling AI frame emission during Live loops.
     */
    private static final List<SendRateOption> SEND_RATE_OPTIONS = List.of(
            new SendRateOption("Every turn", 0L),
            new SendRateOption("2 FPS (0.5s)", 500L),
            new SendRateOption("1 FPS (1s)", 1000L),
            new SendRateOption("0.5 FPS (2s)", 2000L),
            new SendRateOption("0.2 FPS (5s)", 5000L),
            new SendRateOption("0.1 FPS (10s)", 10000L)
    );

    /**
     * The {@link Webcam} toolkit instance controlled by this panel.
     */
    private final Webcam webcam;

    /**
     * The parent {@link AgiPanel} providing session and theme context.
     */
    private final AgiPanel agiPanel;

    /**
     * The owning {@link Agi} session.
     */
    private final Agi agi;

    /**
     * Horizontal flow container holding compact camera cards.
     */
    private final JPanel camerasContainer;

    /**
     * Status label summarizing configured and actively shared camera counts.
     */
    private final JLabel statusLabel;

    /**
     * Button triggering background USB camera discovery.
     */
    private final JButton scanButton;

    /**
     * Button releasing all actively shared cameras at once.
     */
    private final JButton stopAllButton;

    /**
     * Cached one-shot preview snapshots keyed by camera ID so card rebuilds
     * preserve thumbnails just like {@code ScreensPanel.monitorThumbnails}.
     */
    private final Map<String, BufferedImage> previewCache = new HashMap<>();

    /**
     * Live canvas components currently mounted in {@link #camerasContainer}.
     */
    private final Map<String, WebcamFeedCanvas> mountedCanvases = new HashMap<>();

    /**
     * PiP toggle buttons currently mounted in {@link #camerasContainer}, synced with live {@link WebcamPipWindow} visibility.
     */
    private final Map<String, JToggleButton> mountedPipButtons = new HashMap<>();

    /**
     * Lightweight ~15 FPS repaint timer active only while this panel is attached
     * to a displayable window hierarchy.
     */
    private final Timer liveRepaintTimer;

    /**
     * Constructs a new {@link WebcamPanel} bound to the supplied toolkit and
     * parent {@link AgiPanel}.
     *
     * @param webcam The {@link Webcam} toolkit instance.
     * @param agiPanel The active parent {@link AgiPanel}.
     */
    public WebcamPanel(Webcam webcam, AgiPanel agiPanel) {
        this.webcam = webcam;
        this.agiPanel = agiPanel;
        this.agi = agiPanel.getAgi();
        setLayout(new BorderLayout(8, 8));
        setBorder(new EmptyBorder(8, 8, 8, 8));

        JPanel toolbar = new JPanel(new BorderLayout(8, 0));
        JPanel leftActions = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 0));
        this.scanButton = new JButton("Scan USB", new SearchIcon(16));
        JButton addUrlButton = new JButton("Add Stream URL", new LinkIcon(16));
        this.stopAllButton = new JButton("Stop All", new StopIcon(16));
        leftActions.add(scanButton);
        leftActions.add(addUrlButton);
        leftActions.add(stopAllButton);
        toolbar.add(leftActions, BorderLayout.WEST);

        this.statusLabel = new JLabel();
        this.statusLabel.setForeground(agiPanel.getAgiConfig().getTheme().getMutedFg());
        toolbar.add(statusLabel, BorderLayout.EAST);
        add(toolbar, BorderLayout.NORTH);

        this.camerasContainer = new JPanel(new FlowLayout(FlowLayout.LEFT, 14, 14));
        JScrollPane scrollPane = new JScrollPane(camerasContainer);
        scrollPane.setBorder(BorderFactory.createTitledBorder("Cameras (USB & RTSP / IP Streams)"));
        add(scrollPane, BorderLayout.CENTER);

        scanButton.addActionListener(e -> scanUsbCamerasAsync());
        addUrlButton.addActionListener(e -> promptAddStreamCamera());
        stopAllButton.addActionListener(e -> runBackground("Stop All Cameras", webcam::stopAllSharing));

        new EdtPropertyChangeListener(this, agi.getRequestConfig(), "mediaResolution", evt -> camerasContainer.repaint());
        new EdtPropertyChangeListener(this, webcam, "sharingChanged", evt -> rebuildCameraCards());
        new EdtPropertyChangeListener(this, webcam, "camerasChanged", evt -> rebuildCameraCards());

        this.liveRepaintTimer = new Timer(66, e -> repaintLiveCanvases());

        rebuildCameraCards();
        if (webcam.getCameraInstances().isEmpty()) {
            scanUsbCamerasAsync();
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Starts the live preview repaint timer when the panel becomes displayable.
     * </p>
     */
    @Override
    public void addNotify() {
        super.addNotify();
        liveRepaintTimer.start();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Stops the live preview repaint timer when the panel is removed or its
     * host window closes, leaving any floating {@link WebcamPipWindow} unaffected.
     * </p>
     */
    @Override
    public void removeNotify() {
        liveRepaintTimer.stop();
        super.removeNotify();
    }

    /**
     * Repaints canvases for actively shared cameras and synchronizes PiP toggle button state.
     */
    private void repaintLiveCanvases() {
        if (!isShowing() || mountedCanvases.isEmpty()) {
            return;
        }
        for (Map.Entry<String, WebcamFeedCanvas> entry : mountedCanvases.entrySet()) {
            CameraInstance cam = webcam.getCamera(entry.getKey());
            if (cam != null) {
                if (cam.isShared()) {
                    entry.getValue().repaint();
                }
                JToggleButton pipToggle = mountedPipButtons.get(entry.getKey());
                if (pipToggle != null) {
                    boolean open = WebcamPipWindow.isOpen(webcam, cam);
                    if (pipToggle.isSelected() != open) {
                        pipToggle.setSelected(open);
                    }
                }
            }
        }
    }

    /**
     * Probes available USB camera devices on a background thread so the EDT never
     * stalls on OS video device enumeration.
     */
    private void scanUsbCamerasAsync() {
        scanButton.setEnabled(false);
        statusLabel.setText("Scanning USB cameras...");
        Thread worker = new Thread(() -> {
            try {
                webcam.listCameras(null);
            } catch (Exception e) {
                log.error("Failed to enumerate webcam devices", e);
                SwingUtilities.invokeLater(() -> ExceptionDialog.show(
                        WebcamPanel.this,
                        "Webcam Discovery",
                        "Failed to enumerate USB camera devices via OpenCV.",
                        e
                ));
            } finally {
                SwingUtilities.invokeLater(() -> {
                    scanButton.setEnabled(true);
                    rebuildCameraCards();
                });
            }
        }, "webcam-discovery");
        worker.setDaemon(true);
        worker.start();
    }

    /**
     * Prompts the user to register a new RTSP or HTTP IP camera stream (such as
     * a Tapo or security camera) and adds it as a persisted {@link CameraInstance}.
     */
    private void promptAddStreamCamera() {
        JTextField nameField = new JTextField(22);
        JTextField urlField = new JTextField("rtsp://", 28);
        JComboBox<SendRateOption> rateCombo = new JComboBox<>(SEND_RATE_OPTIONS.toArray(SendRateOption[]::new));
        rateCombo.setSelectedIndex(2); // 1 FPS default

        JPanel form = new JPanel(new GridLayout(0, 1, 4, 4));
        form.add(new JLabel("Camera Name (e.g. Chookpen Tapo):"));
        form.add(nameField);
        form.add(new JLabel("Stream URL (e.g. rtsp://user:pass@192.168.1.50:554/stream2):"));
        form.add(urlField);
        form.add(new JLabel("AI Send Rate:"));
        form.add(rateCombo);

        int choice = JOptionPane.showConfirmDialog(
                this,
                form,
                "Add RTSP / IP Stream Camera",
                JOptionPane.OK_CANCEL_OPTION,
                JOptionPane.PLAIN_MESSAGE
        );
        if (choice != JOptionPane.OK_OPTION) {
            return;
        }
        String url = urlField.getText();
        if (StringUtils.isBlank(url) || "rtsp://".equalsIgnoreCase(url.trim())) {
            return;
        }
        SendRateOption selectedRate = (SendRateOption) rateCombo.getSelectedItem();
        long intervalMs = selectedRate != null ? selectedRate.getIntervalMs() : Webcam.DEFAULT_MIN_SEND_INTERVAL_MS;
        runBackground("Add Stream Camera", () -> webcam.addStreamCamera(nameField.getText(), url, null, intervalMs));
    }

    /**
     * Rebuilds all compact camera cards from the current toolkit state on the EDT.
     */
    private void rebuildCameraCards() {
        camerasContainer.removeAll();
        mountedCanvases.clear();
        mountedPipButtons.clear();

        List<CameraInstance> list = webcam.getCameraInstances();
        int sharedCount = webcam.getSharedCount();
        statusLabel.setText(list.size() + " configured | " + sharedCount + " shared");
        stopAllButton.setEnabled(sharedCount > 0);

        if (list.isEmpty()) {
            JLabel empty = new JLabel("No cameras configured. Click 'Scan USB' or '+ Add Stream URL'.", SwingConstants.CENTER);
            empty.setBorder(new EmptyBorder(24, 16, 24, 16));
            camerasContainer.add(empty);
        } else {
            for (CameraInstance cam : list) {
                camerasContainer.add(createCameraCard(cam));
            }
        }

        camerasContainer.revalidate();
        camerasContainer.repaint();
    }

    /**
     * Creates a compact monitor-style card for a single {@link CameraInstance}.
     *
     * @param cam The camera instance to render.
     * @return The configured card panel.
     */
    private JPanel createCameraCard(CameraInstance cam) {
        String id = cam.getId();
        boolean isShared = cam.isShared();

        JPanel card = new JPanel(new BorderLayout(6, 6));
        card.setPreferredSize(new Dimension(CARD_PREVIEW_WIDTH + 22, CARD_PREVIEW_HEIGHT + 138));
        card.setBorder(BorderFactory.createCompoundBorder(
                BorderFactory.createLineBorder(isShared ? new Color(50, 200, 120) : agiPanel.getAgiConfig().getTheme().getChromeBorder()),
                new EmptyBorder(6, 6, 6, 6)
        ));

        // Top header: inline editable name + subtitle + remove button
        JPanel top = new JPanel(new BorderLayout(4, 2));
        top.setOpaque(false);

        JPanel nameRow = new JPanel(new BorderLayout(4, 0));
        nameRow.setOpaque(false);
        JTextField nameField = new JTextField(cam.getDisplayLabel());
        nameField.setFont(nameField.getFont().deriveFont(Font.BOLD, 12f));
        nameField.setToolTipText("Edit camera name and press Enter");
        Runnable commitRename = () -> webcam.renameCamera(id, nameField.getText());
        nameField.addActionListener(e -> commitRename.run());
        nameField.addFocusListener(new FocusAdapter() {
            /**
             * {@inheritDoc}
             * <p>
             * Persists the edited camera name when the field loses focus.
             * </p>
             */
            @Override
            public void focusLost(FocusEvent e) {
                commitRename.run();
            }
        });
        nameRow.add(nameField, BorderLayout.CENTER);

        JButton removeBtn = new JButton(new DeleteIcon(14));
        removeBtn.setToolTipText("Remove this camera");
        removeBtn.setBorderPainted(false);
        removeBtn.setContentAreaFilled(false);
        removeBtn.setFocusPainted(false);
        removeBtn.addActionListener(e -> runBackground("Remove Camera", () -> webcam.removeCamera(id)));
        nameRow.add(removeBtn, BorderLayout.EAST);
        top.add(nameRow, BorderLayout.NORTH);

        String sourceText = cam.isUrlCamera()
                ? Webcam.maskCredentials(cam.getStreamUrl())
                : "USB #" + cam.getDeviceIdx();
        if (StringUtils.isNotBlank(cam.getResolution())) {
            sourceText += "  [" + cam.getResolution() + "]";
        }
        JLabel metaLabel = new JLabel(sourceText);
        metaLabel.setFont(metaLabel.getFont().deriveFont(10f));
        metaLabel.setForeground(agiPanel.getAgiConfig().getTheme().getMutedFg());
        metaLabel.setToolTipText(sourceText);
        top.add(metaLabel, BorderLayout.SOUTH);
        card.add(top, BorderLayout.NORTH);

        // Center: zero-latency live canvas
        WebcamFeedCanvas canvas = new WebcamFeedCanvas(webcam, id);
        canvas.setPreferredSize(new Dimension(CARD_PREVIEW_WIDTH, CARD_PREVIEW_HEIGHT));
        canvas.setFallbackImage(previewCache.get(id));
        mountedCanvases.put(id, canvas);
        card.add(canvas, BorderLayout.CENTER);

        // Bottom: compact 2-row control strip
        JPanel controls = new JPanel(new GridLayout(2, 1, 0, 4));
        controls.setOpaque(false);

        JPanel row1 = new JPanel(new FlowLayout(FlowLayout.LEFT, 4, 0));
        row1.setOpaque(false);

        JCheckBox shareCheck = new JCheckBox("Share", isShared);
        shareCheck.setToolTipText("Share live frames to AI turns and open floating PiP");

        JToggleButton previewBtn = new JToggleButton("Preview", new PreviewEyeIcon(14), previewCache.containsKey(id));
        previewBtn.setToolTipText("Toggle single-frame test preview without keeping the camera open");

        JToggleButton pipBtn = new JToggleButton("PiP", new PipIcon(14), WebcamPipWindow.isOpen(webcam, cam));
        pipBtn.setToolTipText("Toggle floating FaceTime Picture-in-Picture window");
        mountedPipButtons.put(id, pipBtn);

        JCheckBox mirrorCheck = new JCheckBox("Mirror", cam.isMirror());
        mirrorCheck.setToolTipText("Flip local preview horizontally");

        shareCheck.addActionListener(e -> {
            boolean wantShared = shareCheck.isSelected();
            runBackground("Toggle Camera " + cam.getDisplayLabel(), () -> {
                webcam.setCameraShared(id, wantShared);
                if (wantShared) {
                    SwingUtilities.invokeLater(() -> {
                        WebcamPipWindow.openOrFocus(webcam, cam);
                        pipBtn.setSelected(true);
                    });
                }
            });
        });

        previewBtn.addActionListener(e -> {
            if (previewBtn.isSelected()) {
                capturePreviewAsync(id, canvas, previewBtn);
            } else {
                previewCache.remove(id);
                canvas.setFallbackImage(null);
                canvas.repaint();
            }
        });

        pipBtn.addActionListener(e -> {
            if (pipBtn.isSelected()) {
                WebcamPipWindow.openOrFocus(webcam, cam);
            } else {
                WebcamPipWindow.close(webcam, cam);
            }
        });

        mirrorCheck.addActionListener(e -> {
            webcam.setCameraMirror(id, mirrorCheck.isSelected());
            canvas.repaint();
        });

        canvas.addMouseListener(new MouseAdapter() {
            /**
             * {@inheritDoc}
             * <p>
             * Clicking the camera preview toggles sharing just like {@code ScreensPanel}.
             * </p>
             */
            @Override
            public void mouseClicked(MouseEvent e) {
                shareCheck.doClick();
            }
        });

        row1.add(shareCheck);
        row1.add(previewBtn);
        row1.add(pipBtn);
        row1.add(mirrorCheck);

        JPanel row2 = new JPanel(new GridLayout(1, 2, 4, 0));
        row2.setOpaque(false);

        JComboBox<MediaResolution> resCombo = createResolutionCombo();
        resCombo.setSelectedItem(cam.getMediaResolution());
        resCombo.setToolTipText("Per-camera AI image resolution override");
        resCombo.addActionListener(e -> webcam.setCameraMediaResolution(id, (MediaResolution) resCombo.getSelectedItem()));

        JComboBox<SendRateOption> rateCombo = createSendRateCombo(cam.getMinSendIntervalMs());
        rateCombo.setToolTipText("Minimum interval between frames sent to the AI model");
        rateCombo.addActionListener(e -> {
            SendRateOption opt = (SendRateOption) rateCombo.getSelectedItem();
            if (opt != null) {
                webcam.setCameraMinSendIntervalMs(id, opt.getIntervalMs());
            }
        });

        row2.add(resCombo);
        row2.add(rateCombo);

        controls.add(row1);
        controls.add(row2);
        card.add(controls, BorderLayout.SOUTH);

        return card;
    }

    /**
     * Builds a {@link MediaResolution} dropdown matching {@code ScreensPanel}
     * with an inheriting session-default entry.
     *
     * @return The configured combo box.
     */
    private JComboBox<MediaResolution> createResolutionCombo() {
        List<MediaResolution> resList = new ArrayList<>();
        resList.add(null);
        resList.addAll(Arrays.asList(MediaResolution.values()));
        JComboBox<MediaResolution> combo = new JComboBox<>(resList.toArray(MediaResolution[]::new));
        combo.setRenderer(new DisplayableListCellRenderer(() -> {
            MediaResolution def = agi.getRequestConfig().getMediaResolution();
            return "Agi default (" + (def != null ? def.getDisplayValue() : "Unspecified") + ")";
        }));
        return combo;
    }

    /**
     * Builds the per-camera AI send-rate selector initialized to the closest
     * preset matching {@code currentIntervalMs}.
     *
     * @param currentIntervalMs Current minimum send interval in milliseconds.
     * @return Configured send-rate combo box.
     */
    private static JComboBox<SendRateOption> createSendRateCombo(long currentIntervalMs) {
        JComboBox<SendRateOption> combo = new JComboBox<>(SEND_RATE_OPTIONS.toArray(SendRateOption[]::new));
        SendRateOption match = SEND_RATE_OPTIONS.get(2);
        for (SendRateOption option : SEND_RATE_OPTIONS) {
            if (option.getIntervalMs() == currentIntervalMs) {
                match = option;
                break;
            }
        }
        combo.setSelectedItem(match);
        return combo;
    }

    /**
     * Captures a single test frame on a background thread and updates the card's
     * {@link WebcamFeedCanvas} fallback thumbnail.
     *
     * @param cameraId Target camera ID.
     * @param canvas Canvas to update with the captured image.
     * @param previewButton Button disabled while capture is in flight.
     */
    private void capturePreviewAsync(String cameraId, WebcamFeedCanvas canvas, JToggleButton previewButton) {
        previewButton.setEnabled(false);
        Thread worker = new Thread(() -> {
            try {
                CapturedFrame frame = webcam.captureSingleFrame(cameraId);
                SwingUtilities.invokeLater(() -> {
                    previewCache.put(cameraId, frame.getImage());
                    canvas.setFallbackImage(frame.getImage());
                    canvas.repaint();
                });
            } catch (Exception e) {
                log.error("Failed to capture preview from camera {}", cameraId, e);
                SwingUtilities.invokeLater(() -> {
                    previewButton.setSelected(false);
                    ExceptionDialog.show(
                            WebcamPanel.this,
                            "Webcam Preview",
                            "Failed to capture preview from camera " + cameraId + ".",
                            e
                    );
                });
            } finally {
                SwingUtilities.invokeLater(() -> previewButton.setEnabled(true));
            }
        }, "webcam-preview-" + cameraId);
        worker.setDaemon(true);
        worker.start();
    }

    /**
     * Executes a potentially blocking OpenCV operation off the EDT and surfaces
     * any error using {@link ExceptionDialog}.
     *
     * @param taskName Human-readable task label for error reporting.
     * @param action The action to execute.
     */
    private void runBackground(String taskName, CheckedAction action) {
        Thread worker = new Thread(() -> {
            try {
                action.run();
            } catch (Exception e) {
                log.error("Webcam action failed: {}", taskName, e);
                SwingUtilities.invokeLater(() -> ExceptionDialog.show(WebcamPanel.this, taskName, "Webcam operation failed.", e));
            }
        }, "webcam-action");
        worker.setDaemon(true);
        worker.start();
    }

    /**
     * Immutable label-and-interval preset for AI frame throttling.
     */
    @Getter
    @AllArgsConstructor
    private static final class SendRateOption {

        /**
         * Human-readable combo label.
         */
        private final String label;

        /**
         * Minimum send interval in milliseconds.
         */
        private final long intervalMs;

        /**
         * {@inheritDoc}
         * <p>
         * Returns the display label for rendering inside {@link JComboBox}.
         * </p>
         */
        @Override
        public String toString() {
            return label;
        }
    }

    /**
     * Functional interface representing a throwing background webcam operation.
     */
    @FunctionalInterface
    private interface CheckedAction {

        /**
         * Executes the operation.
         *
         * @throws Exception If the operation fails.
         */
        void run() throws Exception;
    }
}
