/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.icons;

import java.awt.BasicStroke;
import java.awt.Component;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.geom.Ellipse2D;
import java.awt.geom.Path2D;

/**
 * Pure-Swing vector icon depicting a crisp stylized eye/lens glyph for camera and media preview toggles.
 *
 * @author anahata
 */
public class PreviewEyeIcon extends AbstractAnahataIcon {

    /**
     * Constructs a new {@link PreviewEyeIcon} with the specified square pixel size.
     *
     * @param size Icon width and height in pixels.
     */
    public PreviewEyeIcon(int size) {
        super(size);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Paints an almond-shaped eye contour in adaptive Barça Blue with a centered iris in Barça Red.
     * </p>
     */
    @Override
    public void paintIcon(Component c, Graphics g, int x, int y) {
        Graphics2D g2 = (Graphics2D) g.create();
        try {
            g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
            g2.translate(x, y);

            float s = size;
            float stroke = Math.max(1.2f, s * 0.095f);
            float cy = s * 0.50f;
            float left = s * 0.08f;
            float right = s * 0.92f;
            float ctrlYOffset = s * 0.36f;

            Path2D.Float eye = new Path2D.Float();
            eye.moveTo(left, cy);
            eye.quadTo(s * 0.50f, cy - ctrlYOffset, right, cy);
            eye.quadTo(s * 0.50f, cy + ctrlYOffset, left, cy);
            eye.closePath();

            g2.setStroke(new BasicStroke(stroke, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
            g2.setColor(getBlueColor(c));
            g2.draw(eye);

            float irisR = s * 0.16f;
            g2.setColor(getRedColor(c));
            g2.fill(new Ellipse2D.Float(s * 0.50f - irisR, cy - irisR, irisR * 2f, irisR * 2f));
        } finally {
            g2.dispose();
        }
    }
}
