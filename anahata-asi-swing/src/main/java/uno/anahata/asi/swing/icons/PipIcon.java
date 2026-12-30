/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.icons;

import java.awt.BasicStroke;
import java.awt.Component;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.geom.RoundRectangle2D;

/**
 * Pure-Swing vector icon depicting a Picture-in-Picture (PiP) floating preview window
 * nested in the bottom-right corner of a viewport frame.
 *
 * @author anahata
 */
public class PipIcon extends AbstractAnahataIcon {

    /**
     * Constructs a new {@link PipIcon} with the specified square pixel size.
     *
     * @param size Icon width and height in pixels.
     */
    public PipIcon(int size) {
        super(size);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Paints an adaptive outer screen frame with a highlighted bottom-right PiP inset rectangle.
     * </p>
     */
    @Override
    public void paintIcon(Component c, Graphics g, int x, int y) {
        Graphics2D g2 = (Graphics2D) g.create();
        try {
            g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
            g2.translate(x, y);

            float s = size;
            float stroke = Math.max(1.2f, s * 0.09f);
            float pad = s * 0.09f;
            float w = s - pad * 2f;
            float h = s * 0.72f;
            float top = (s - h) / 2f;

            g2.setStroke(new BasicStroke(stroke, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
            g2.setColor(getBlueColor(c));
            g2.draw(new RoundRectangle2D.Float(pad, top, w, h, s * 0.16f, s * 0.16f));

            float pipW = w * 0.48f;
            float pipH = h * 0.50f;
            float pipX = pad + w - pipW - s * 0.10f;
            float pipY = top + h - pipH - s * 0.10f;

            g2.setColor(getRedColor(c));
            g2.fill(new RoundRectangle2D.Float(pipX, pipY, pipW, pipH, s * 0.10f, s * 0.10f));
        } finally {
            g2.dispose();
        }
    }
}
