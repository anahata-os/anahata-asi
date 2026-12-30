/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.icons;

import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Font;
import java.awt.FontMetrics;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.geom.Ellipse2D;
import java.awt.geom.Line2D;
import java.awt.geom.RoundRectangle2D;
import lombok.Getter;

/**
 * A programmatically drawn Icon representing webcam capture and streaming status.
 * <p>
 * Displays a stylized circular webcam housing with a stand. When no cameras are active,
 * the housing renders in the adaptive Barça blue with a subtle diagonal idle slash.
 * When one or more cameras are actively shared, the housing switches to emerald green
 * with the active camera count centered in the lens.
 * </p>
 *
 * @author anahata
 */
@Getter
public class WebcamIcon extends AbstractAnahataIcon {

    /**
     * Flag indicating whether at least one webcam is currently active/shared.
     */
    private final boolean active;

    /**
     * The total count of actively shared webcam devices.
     */
    private final int count;

    /**
     * Constructs an inactive WebcamIcon at the given square size.
     *
     * @param size The square dimension in pixels.
     */
    public WebcamIcon(int size) {
        this(size, 0);
    }

    /**
     * Constructs a WebcamIcon displaying the specified number of active cameras.
     *
     * @param size The square dimension in pixels.
     * @param count The count of actively shared webcam devices.
     */
    public WebcamIcon(int size, int count) {
        super(size);
        this.count = Math.max(0, count);
        this.active = this.count > 0;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Paints a webcam head, stand, and inner lens area reflecting active streaming
     * state and the count of currently shared cameras.
     * </p>
     */
    @Override
    public void paintIcon(Component c, Graphics g, int x, int y) {
        Graphics2D g2 = (Graphics2D) g.create();
        g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
        g2.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON);

        double pad = size * 0.08;
        double headD = size - 2.0 * pad - size * 0.16;
        double headX = x + (size - headD) / 2.0;
        double headY = y + pad;

        // 1. Base & Neck Stand
        g2.setColor(getRedColor(c));
        double neckW = headD * 0.24;
        double neckH = size * 0.10;
        g2.fill(new RoundRectangle2D.Double(x + (size - neckW) / 2.0, headY + headD - 1.0, neckW, neckH, 2, 2));

        double baseW = headD * 0.72;
        double baseH = Math.max(2.0, size * 0.09);
        g2.fill(new RoundRectangle2D.Double(x + (size - baseW) / 2.0, headY + headD + neckH - 2.0, baseW, baseH, 3, 3));

        // 2. Outer Webcam Housing
        Color ringColor = active ? new Color(50, 200, 120) : getBlueColor(c);
        g2.setColor(ringColor);
        g2.fill(new Ellipse2D.Double(headX, headY, headD, headD));

        // 3. Dark Lens Aperture
        double ring = Math.max(1.8, size * 0.10);
        double lensD = headD - 2.0 * ring;
        double lensX = headX + ring;
        double lensY = headY + ring;
        g2.setColor(Color.BLACK);
        g2.fill(new Ellipse2D.Double(lensX, lensY, lensD, lensD));

        // 4. Status Indicator (Active count or idle slash + tiny lens highlight)
        if (count > 0) {
            String text = String.valueOf(count);
            int fontSize = Math.max(9, (int) Math.round(lensD * 0.80));
            g2.setFont(new Font("SansSerif", Font.BOLD, fontSize));
            FontMetrics fm = g2.getFontMetrics();
            int textW = fm.stringWidth(text);
            int textH = fm.getAscent();
            float textX = (float) (lensX + (lensD - textW) / 2.0);
            float textY = (float) (lensY + (lensD + textH) / 2.0 - 1.5);
            g2.setColor(new Color(50, 220, 130));
            g2.drawString(text, textX, textY);
        } else {
            double glint = Math.max(1.5, lensD * 0.22);
            g2.setColor(new Color(180, 210, 255, 130));
            g2.fill(new Ellipse2D.Double(lensX + lensD * 0.22, lensY + lensD * 0.20, glint, glint));

            g2.setColor(new Color(150, 150, 150, 110));
            g2.setStroke(new BasicStroke(1.4f));
            g2.draw(new Line2D.Double(lensX + lensD * 0.25, lensY + lensD * 0.25, lensX + lensD * 0.75, lensY + lensD * 0.75));
        }

        g2.dispose();
    }
}
