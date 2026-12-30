/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.webcam;

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Component;
import java.awt.Cursor;
import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.Font;
import java.awt.Graphics;
import java.awt.GraphicsDevice;
import java.awt.GraphicsEnvironment;
import java.awt.Insets;
import java.awt.Point;
import java.awt.Rectangle;
import java.awt.Window;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.util.Objects;
import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JWindow;
import javax.swing.SwingUtilities;
import javax.swing.Timer;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.toolkit.Webcam;
import uno.anahata.asi.swing.toolkit.Webcam.CameraInstance;

/**
 * Floating, non-focus-stealing FaceTime-style Picture-in-Picture window for a
 * single {@link CameraInstance}.
 * <p>
 * Survives closing the main {@link WebcamPanel} configuration window so the
 * user can keep a compact translucent live preview hovering beside their chat
 * or code editor while {@link Webcam} streams frames to the AI. Uses
 * {@link #setFocusableWindowState(boolean) setFocusableWindowState(false)} and
 * per-pixel translucency when supported by the OS window manager so it never
 * steals keyboard focus.
 * </p>
 *
 * @author anahata
 */
public class WebcamPipWindow extends JWindow {

    /**
     * Default PiP width in pixels.
     */
    private static final int DEFAULT_WIDTH = 280;

    /**
     * Default PiP height in pixels.
     */
    private static final int DEFAULT_HEIGHT = 185;

    /**
     * Backing {@link Webcam} toolkit instance.
     */
    private final Webcam webcam;

    /**
     * Target {@link CameraInstance} owning this floating PiP window.
     */
    private final CameraInstance camera;

    /**
     * Live video canvas filling the PiP window.
     */
    private final WebcamFeedCanvas canvas;

    /**
     * Compact title label synced with {@link CameraInstance#getDisplayLabel()}.
     */
    private final JLabel titleLabel;

    /**
     * Whether semi-transparent ghost opacity is currently active.
     */
    private boolean ghostMode;

    /**
     * Swing repaint timer active only while this PiP window is visible.
     */
    private final Timer repaintTimer;

    /**
     * Reactive listener synchronizing PiP lifecycle with camera sharing, removal, and toolkit shutdown.
     */
    private final EdtPropertyChangeListener webcamListener;

    /**
     * Tracks whether the bound camera was actively shared so stopping share auto-closes this PiP.
     */
    private boolean trackedShared;

    /**
     * Drag anchor offset for smooth repositioning across the desktop.
     */
    private Point dragOffset;

    /**
     * Starting screen point for corner drag-resizing.
     */
    private Point resizeStart;

    /**
     * Initial window dimensions when a resize drag began.
     */
    private Dimension resizeStartSize;

    /**
     * Constructs a floating PiP window bound directly to a single {@link CameraInstance}.
     *
     * @param webcam The {@link Webcam} toolkit instance.
     * @param camera The target {@link CameraInstance}.
     */
    public WebcamPipWindow(Webcam webcam, CameraInstance camera) {
        this.webcam = webcam;
        this.camera = camera;

        setAlwaysOnTop(true);
        setFocusableWindowState(false);
        setBackground(new Color(18, 22, 26));

        JPanel root = new JPanel(new BorderLayout());
        root.setOpaque(true);
        root.setDoubleBuffered(true);
        root.setBackground(new Color(18, 22, 26));
        root.setBorder(BorderFactory.createLineBorder(new Color(45, 52, 58)));

        this.canvas = new WebcamFeedCanvas(webcam, camera.getId());
        this.canvas.setRounded(false);
        this.canvas.setCoverFill(false);
        this.canvas.setDoubleBuffered(true);
        this.canvas.setLayout(new BorderLayout());

        JPanel overlayBar = new JPanel(new BorderLayout(4, 0)) {
            /**
             * {@inheritDoc}
             * <p>
             * Paints the translucent dark header strip cleanly over the video canvas without breaking Swing opacity contracts.
             * </p>
             */
            @Override
            protected void paintComponent(Graphics g) {
                g.setColor(new Color(18, 22, 26, 190));
                g.fillRect(0, 0, getWidth(), getHeight());
                super.paintComponent(g);
            }
        };
        overlayBar.setOpaque(false);
        overlayBar.setBorder(BorderFactory.createEmptyBorder(2, 8, 2, 4));

        this.titleLabel = new JLabel(camera.getDisplayLabel());
        this.titleLabel.setForeground(Color.WHITE);
        this.titleLabel.setFont(titleLabel.getFont().deriveFont(Font.BOLD, 10f));
        overlayBar.add(titleLabel, BorderLayout.WEST);

        JPanel btns = new JPanel(new FlowLayout(FlowLayout.RIGHT, 2, 0));
        btns.setOpaque(false);

        JButton ghostBtn = createOverlayButton("◐", "Toggle translucent ghost opacity");
        ghostBtn.addActionListener(e -> {
            ghostMode = !ghostMode;
            if (isUniformTranslucencySupported()) {
                setOpacity(ghostMode ? 0.55f : 1.0f);
            } else {
                canvas.setFeedOpacity(ghostMode ? 0.50f : 1.0f);
            }
            canvas.repaint();
        });
        btns.add(ghostBtn);

        JButton closeBtn = createOverlayButton("×", "Hide PiP (keeps sharing active)");
        closeBtn.addActionListener(e -> disposePip());
        btns.add(closeBtn);
        overlayBar.add(btns, BorderLayout.EAST);

        this.canvas.add(overlayBar, BorderLayout.NORTH);

        JLabel resizeGrip = new JLabel("◢");
        resizeGrip.setForeground(new Color(220, 220, 220, 160));
        resizeGrip.setFont(resizeGrip.getFont().deriveFont(10f));
        resizeGrip.setCursor(Cursor.getPredefinedCursor(Cursor.SE_RESIZE_CURSOR));
        JPanel southRight = new JPanel(new FlowLayout(FlowLayout.RIGHT, 2, 0));
        southRight.setOpaque(false);
        southRight.add(resizeGrip);
        this.canvas.add(southRight, BorderLayout.SOUTH);

        installDragMove(this.canvas);
        installDragMove(overlayBar);
        installResize(resizeGrip);

        root.add(canvas, BorderLayout.CENTER);
        setContentPane(root);
        setSize(DEFAULT_WIDTH, DEFAULT_HEIGHT);

        this.trackedShared = camera.isShared();
        this.webcamListener = new EdtPropertyChangeListener(root, webcam, null, evt -> {
            String prop = evt.getPropertyName();
            if ("shutdown".equals(prop)) {
                disposePip();
                return;
            }
            if ("sharingChanged".equals(prop) || "camerasChanged".equals(prop)) {
                CameraInstance current = webcam.getCamera(camera.getId());
                if (current == null || (trackedShared && !current.isShared())) {
                    disposePip();
                    return;
                }
                trackedShared = current.isShared();
                String label = current.getDisplayLabel();
                if (!Objects.equals(titleLabel.getText(), label)) {
                    titleLabel.setText(label);
                }
            }
        });

        this.repaintTimer = new Timer(66, e -> {
            if (webcam.getAgi().isShutdown() || webcam.getCamera(camera.getId()) == null) {
                disposePip();
                return;
            }
            String label = camera.getDisplayLabel();
            if (!Objects.equals(titleLabel.getText(), label)) {
                titleLabel.setText(label);
            }
            canvas.repaint();
        });
    }

    /**
     * Locates an existing displayable {@link WebcamPipWindow} for the specified toolkit and camera
     * directly from AWT's active window registry ({@link Window#getWindows()}), requiring zero static
     * maps and zero Swing backreferences on {@link Webcam}.
     *
     * @param webcam Owning {@link Webcam} toolkit.
     * @param camera Target {@link CameraInstance}.
     * @return The active {@link WebcamPipWindow}, or {@code null} if none is open.
     */
    public static WebcamPipWindow findOpen(Webcam webcam, CameraInstance camera) {
        for (Window window : Window.getWindows()) {
            if (window instanceof WebcamPipWindow pip
                    && pip.isDisplayable()
                    && pip.webcam == webcam
                    && pip.camera.getId().equals(camera.getId())) {
                return pip;
            }
        }
        return null;
    }

    /**
     * Counts displayable floating PiP windows currently open for the given {@link Webcam} toolkit.
     *
     * @param webcam Owning {@link Webcam} toolkit.
     * @return Number of open PiP windows.
     */
    public static int countOpen(Webcam webcam) {
        int count = 0;
        for (Window window : Window.getWindows()) {
            if (window instanceof WebcamPipWindow pip && pip.isDisplayable() && pip.webcam == webcam) {
                count++;
            }
        }
        return count;
    }

    /**
     * Opens a floating PiP window for the specified camera, or brings its already
     * open window to the front. Must be called on the EDT.
     *
     * @param webcam Owning {@link Webcam} toolkit.
     * @param camera Target {@link CameraInstance}.
     * @return The active {@link WebcamPipWindow}.
     */
    public static WebcamPipWindow openOrFocus(Webcam webcam, CameraInstance camera) {
        WebcamPipWindow existing = findOpen(webcam, camera);
        if (existing != null) {
            existing.setVisible(true);
            existing.toFront();
            return existing;
        }
        int cascade = countOpen(webcam);
        WebcamPipWindow pip = new WebcamPipWindow(webcam, camera);
        pip.placeBottomRight(cascade);
        pip.setVisible(true);
        return pip;
    }

    /**
     * Closes the active PiP window for a specific camera if one is open.
     *
     * @param webcam Owning {@link Webcam} toolkit.
     * @param camera Target {@link CameraInstance}.
     */
    public static void close(Webcam webcam, CameraInstance camera) {
        WebcamPipWindow existing = findOpen(webcam, camera);
        if (existing != null) {
            existing.disposePip();
        }
    }

    /**
     * Checks whether a floating PiP window is currently visible for a camera.
     *
     * @param webcam Owning {@link Webcam} toolkit.
     * @param camera Target {@link CameraInstance}.
     * @return {@code true} if a PiP window is open and visible.
     */
    public static boolean isOpen(Webcam webcam, CameraInstance camera) {
        WebcamPipWindow pip = findOpen(webcam, camera);
        return pip != null && pip.isVisible();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Starts or stops the lightweight 15 FPS repaint timer automatically as the
     * PiP window is shown or hidden.
     * </p>
     */
    @Override
    public void setVisible(boolean b) {
        super.setVisible(b);
        if (b) {
            repaintTimer.start();
        } else {
            repaintTimer.stop();
        }
    }

    /**
     * Stops the repaint timer, unbinds reactive toolkit listeners, and disposes the window.
     */
    public void disposePip() {
        repaintTimer.stop();
        webcamListener.unbind();
        setVisible(false);
        dispose();
    }

    /**
     * Positions this PiP window cleanly near the bottom-right corner of the
     * primary screen.
     *
     * @param cascadeIndex Offset multiplier so multiple PiP windows do not overlap.
     */
    public void placeBottomRight(int cascadeIndex) {
        GraphicsDevice gd = GraphicsEnvironment.getLocalGraphicsEnvironment().getDefaultScreenDevice();
        Rectangle bounds = gd.getDefaultConfiguration().getBounds();
        int margin = 24;
        int offset = cascadeIndex * 28;
        int x = bounds.x + bounds.width - getWidth() - margin - offset;
        int y = bounds.y + bounds.height - getHeight() - margin - 40 - offset;
        setLocation(x, y);
    }

    /**
     * Attaches left-button drag handlers allowing the user to reposition the PiP
     * window anywhere on screen.
     *
     * @param component Component acting as a drag handle.
     */
    private void installDragMove(Component component) {
        MouseAdapter adapter = new MouseAdapter() {
            /**
             * {@inheritDoc}
             * <p>
             * Records the click offset inside the window.
             * </p>
             */
            @Override
            public void mousePressed(MouseEvent e) {
                if (SwingUtilities.isLeftMouseButton(e)) {
                    Point screen = e.getLocationOnScreen();
                    Point win = getLocation();
                    dragOffset = new Point(screen.x - win.x, screen.y - win.y);
                }
            }

            /**
             * {@inheritDoc}
             * <p>
             * Moves the PiP window following the cursor.
             * </p>
             */
            @Override
            public void mouseDragged(MouseEvent e) {
                if (dragOffset != null && SwingUtilities.isLeftMouseButton(e)) {
                    Point screen = e.getLocationOnScreen();
                    setLocation(screen.x - dragOffset.x, screen.y - dragOffset.y);
                }
            }

            /**
             * {@inheritDoc}
             * <p>
             * Clears the active drag offset.
             * </p>
             */
            @Override
            public void mouseReleased(MouseEvent e) {
                dragOffset = null;
            }
        };
        component.addMouseListener(adapter);
        component.addMouseMotionListener(adapter);
    }

    /**
     * Attaches resize-drag handlers to the bottom-right grip label.
     *
     * @param grip The resize handle label.
     */
    private void installResize(JLabel grip) {
        MouseAdapter adapter = new MouseAdapter() {
            /**
             * {@inheritDoc}
             * <p>
             * Captures the initial screen coordinates and window dimensions.
             * </p>
             */
            @Override
            public void mousePressed(MouseEvent e) {
                if (SwingUtilities.isLeftMouseButton(e)) {
                    resizeStart = e.getLocationOnScreen();
                    resizeStartSize = getSize();
                }
            }

            /**
             * {@inheritDoc}
             * <p>
             * Resizes the PiP window enforcing minimum dimensions.
             * </p>
             */
            @Override
            public void mouseDragged(MouseEvent e) {
                if (resizeStart != null && resizeStartSize != null && SwingUtilities.isLeftMouseButton(e)) {
                    Point now = e.getLocationOnScreen();
                    int newW = Math.max(160, resizeStartSize.width + (now.x - resizeStart.x));
                    int newH = Math.max(105, resizeStartSize.height + (now.y - resizeStart.y));
                    setSize(newW, newH);
                    revalidate();
                }
            }

            /**
             * {@inheritDoc}
             * <p>
             * Clears the active resize state.
             * </p>
             */
            @Override
            public void mouseReleased(MouseEvent e) {
                resizeStart = null;
                resizeStartSize = null;
            }
        };
        grip.addMouseListener(adapter);
        grip.addMouseMotionListener(adapter);
    }

    /**
     * Creates a compact translucent button for the PiP header overlay.
     *
     * @param text Button glyph.
     * @param tooltip Hover tooltip text.
     * @return Configured button.
     */
    private static JButton createOverlayButton(String text, String tooltip) {
        JButton btn = new JButton(text);
        btn.setToolTipText(tooltip);
        btn.setForeground(Color.WHITE);
        btn.setContentAreaFilled(false);
        btn.setBorderPainted(false);
        btn.setFocusPainted(false);
        btn.setFocusable(false);
        btn.setFont(btn.getFont().deriveFont(Font.BOLD, 12f));
        btn.setMargin(new Insets(0, 4, 0, 4));
        return btn;
    }

    /**
     * Checks whether the active default graphics device supports uniform
     * window opacity ({@link GraphicsDevice.WindowTranslucency#TRANSLUCENT}).
     *
     * @return {@code true} if uniform window translucency is supported.
     */
    private static boolean isUniformTranslucencySupported() {
        GraphicsDevice gd = GraphicsEnvironment.getLocalGraphicsEnvironment().getDefaultScreenDevice();
        return gd.isWindowTranslucencySupported(GraphicsDevice.WindowTranslucency.TRANSLUCENT);
    }
}
