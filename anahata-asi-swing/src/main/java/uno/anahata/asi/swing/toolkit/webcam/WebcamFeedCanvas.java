/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.webcam;

import java.awt.AlphaComposite;
import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Font;
import java.awt.FontMetrics;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.geom.RoundRectangle2D;
import java.awt.image.BufferedImage;
import javax.swing.JPanel;
import lombok.Setter;
import uno.anahata.asi.swing.toolkit.Webcam;
import uno.anahata.asi.swing.toolkit.Webcam.CameraInstance;
import uno.anahata.asi.swing.toolkit.Webcam.CapturedFrame;

/**
 * Lightweight, zero-latency Swing canvas that paints live {@link CapturedFrame}
 * images from {@link Webcam} filling the entire component with preserved aspect
 * ratio (no awkward small box inside a large black rectangle).
 * <p>
 * Polls {@link Webcam#getLastSentAtMs(String)} on paint to play a smooth
 * glowing shutter pulse border and {@code SENT} indicator every time a frame
 * from this camera is emitted to the AI model — requiring zero custom listeners
 * on the toolkit.
 * </p>
 *
 * @author anahata
 */
public class WebcamFeedCanvas extends JPanel {

    /**
     * Duration in milliseconds of the glowing green AI-sent shutter pulse.
     */
    private static final long PULSE_DURATION_MS = 550L;

    /**
     * Corner radius in pixels used when rendering rounded bezel corners.
     */
    private static final int CORNER_RADIUS = 12;

    /**
     * Backing {@link Webcam} toolkit instance.
     */
    private final Webcam webcam;

    /**
     * Target camera instance identifier.
     */
    private final String cameraId;

    /**
     * Cached fallback image shown when the camera is idle (e.g. from clicking Preview).
     */
    @Setter
    private BufferedImage fallbackImage;

    /**
     * Whether to crop-to-fill ({@code true}) or letterbox aspect-fit ({@code false}).
     */
    @Setter
    private boolean coverFill;

    /**
     * Whether to clip painting to rounded corners (used for floating PiP windows).
     */
    @Setter
    private boolean rounded;

    /**
     * Paint opacity for the canvas background and video frame ({@code 0.15f}–{@code 1.0f}).
     */
    @Setter
    private float feedOpacity = 1.0f;

    /**
     * Last observed {@link Webcam#getLastSentAtMs(String)} value already flashed.
     */
    private long lastFlashedSentAtMs;

    /**
     * Epoch timestamp (ms) when the current frame-sent pulse animation started.
     */
    private long pulseStartMs;

    /**
     * Constructs a new {@link WebcamFeedCanvas} bound to a single camera ID.
     *
     * @param webcam The owning {@link Webcam} toolkit instance.
     * @param cameraId Unique camera instance identifier.
     */
    public WebcamFeedCanvas(Webcam webcam, String cameraId) {
        this.webcam = webcam;
        this.cameraId = cameraId;
        setOpaque(false);
        this.lastFlashedSentAtMs = webcam.getLastSentAtMs(cameraId);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Paints the latest live frame (or cached preview thumbnail), applies
     * horizontal mirroring when configured, renders a compact status badge, and
     * draws the fading green shutter pulse whenever a new frame was sent to the AI.
     * </p>
     */
    @Override
    protected void paintComponent(Graphics g) {
        super.paintComponent(g);
        int w = getWidth();
        int h = getHeight();
        if (w <= 0 || h <= 0) {
            return;
        }

        Graphics2D g2 = (Graphics2D) g.create();
        try {
            g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
            g2.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BILINEAR);

            RoundRectangle2D clipShape = null;
            if (rounded) {
                clipShape = new RoundRectangle2D.Float(0, 0, w, h, CORNER_RADIUS, CORNER_RADIUS);
                g2.setClip(clipShape);
            }

            float clampedOpacity = Math.max(0.15f, Math.min(1.0f, feedOpacity));
            if (clampedOpacity < 1.0f) {
                g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, clampedOpacity));
            }

            g2.setColor(Color.BLACK);
            g2.fillRect(0, 0, w, h);

            CameraInstance cam = webcam.getCamera(cameraId);
            boolean mirror = cam != null && cam.isMirror();
            boolean shared = cam != null && cam.isShared();
            CapturedFrame live = webcam.getLatestFrame(cameraId);
            BufferedImage image = (live != null) ? live.getImage() : fallbackImage;

            if (image != null) {
                drawScaledImage(g2, image, w, h, mirror);
            } else {
                String error = webcam.getLastError(cameraId);
                String placeholder = error != null ? error : (shared ? "Starting stream..." : "Click Preview or Share");
                drawCenteredMessage(g2, placeholder, w, h, error != null ? new Color(255, 130, 130) : Color.LIGHT_GRAY);
            }
            g2.setComposite(AlphaComposite.SrcOver);

            long latestSent = webcam.getLastSentAtMs(cameraId);
            long now = System.currentTimeMillis();
            if (latestSent > lastFlashedSentAtMs) {
                lastFlashedSentAtMs = latestSent;
                pulseStartMs = now;
            }

            float pulseProgress = (pulseStartMs > 0L) ? (float) (now - pulseStartMs) / PULSE_DURATION_MS : 1.0f;
            boolean pulsing = pulseProgress >= 0.0f && pulseProgress < 1.0f;
            if (pulsing) {
                float alpha = (1.0f - pulseProgress);
                g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, alpha * 0.22f));
                g2.setColor(new Color(60, 255, 140));
                g2.fillRect(0, 0, w, h);
                g2.setComposite(AlphaComposite.SrcOver);

                g2.setColor(new Color(50, 235, 130, Math.round(alpha * 255)));
                g2.setStroke(new BasicStroke(3f + (1f - alpha) * 3f));
                if (rounded) {
                    g2.drawRoundRect(2, 2, w - 5, h - 5, CORNER_RADIUS, CORNER_RADIUS);
                } else {
                    g2.drawRect(2, 2, w - 5, h - 5);
                }
                drawPill(g2, "● SENT TO AI", w - 92, 8, new Color(20, 160, 85, Math.round(alpha * 230)));
            } else if (shared) {
                g2.setColor(new Color(50, 200, 120, 190));
                g2.setStroke(new BasicStroke(2f));
                if (rounded) {
                    g2.drawRoundRect(1, 1, w - 3, h - 3, CORNER_RADIUS, CORNER_RADIUS);
                } else {
                    g2.drawRect(1, 1, w - 3, h - 3);
                }
            }
        } finally {
            g2.dispose();
        }
    }

    /**
     * Draws an image scaled to either aspect-fit or aspect-cover inside the
     * target bounds, optionally flipped horizontally.
     *
     * @param g2 Graphics context.
     * @param image Image to draw.
     * @param panelW Available width.
     * @param panelH Available height.
     * @param mirror Whether to flip horizontally.
     */
    private void drawScaledImage(Graphics2D g2, BufferedImage image, int panelW, int panelH, boolean mirror) {
        int imgW = image.getWidth();
        int imgH = image.getHeight();
        if (imgW <= 0 || imgH <= 0) {
            return;
        }
        double scaleX = (double) panelW / imgW;
        double scaleY = (double) panelH / imgH;
        double scale = coverFill ? Math.max(scaleX, scaleY) : Math.min(scaleX, scaleY);
        int drawW = (int) Math.round(imgW * scale);
        int drawH = (int) Math.round(imgH * scale);
        int x = (panelW - drawW) / 2;
        int y = (panelH - drawH) / 2;

        if (mirror) {
            g2.drawImage(image, x + drawW, y, x, y + drawH, 0, 0, imgW, imgH, null);
        } else {
            g2.drawImage(image, x, y, drawW, drawH, null);
        }
    }

    /**
     * Renders a centered wrapped-truncating placeholder message over a dark canvas.
     *
     * @param g2 Graphics context.
     * @param text Message text.
     * @param w Canvas width.
     * @param h Canvas height.
     * @param color Text foreground color.
     */
    private static void drawCenteredMessage(Graphics2D g2, String text, int w, int h, Color color) {
        g2.setColor(color);
        g2.setFont(g2.getFont().deriveFont(Font.PLAIN, 11f));
        FontMetrics fm = g2.getFontMetrics();
        String shown = text;
        int maxW = Math.max(40, w - 16);
        while (shown.length() > 4 && fm.stringWidth(shown) > maxW) {
            shown = shown.substring(0, shown.length() - 4) + "...";
        }
        int tx = (w - fm.stringWidth(shown)) / 2;
        int ty = (h + fm.getAscent() - fm.getDescent()) / 2;
        g2.drawString(shown, tx, ty);
    }

    /**
     * Draws a small translucent status pill badge.
     *
     * @param g2 Graphics context.
     * @param label Badge text.
     * @param x Left coordinate.
     * @param y Top coordinate.
     * @param bg Pill background color.
     */
    private static void drawPill(Graphics2D g2, String label, int x, int y, Color bg) {
        g2.setFont(g2.getFont().deriveFont(Font.BOLD, 10f));
        FontMetrics fm = g2.getFontMetrics();
        int padX = 6;
        int pillW = fm.stringWidth(label) + padX * 2;
        int pillH = fm.getHeight() + 4;
        int drawX = Math.max(6, x);
        g2.setColor(bg);
        g2.fillRoundRect(drawX, y, pillW, pillH, 10, 10);
        g2.setColor(Color.WHITE);
        g2.drawString(label, drawX + padX, y + fm.getAscent() + 2);
    }
}
