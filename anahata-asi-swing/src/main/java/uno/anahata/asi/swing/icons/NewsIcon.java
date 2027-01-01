/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.icons;

import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.geom.Ellipse2D;
import java.awt.geom.Line2D;
import java.awt.geom.RoundRectangle2D;
import lombok.Getter;

/**
 * Programmatically rendered vector icon representing the {@code News} toolkit.
 * <p>
 * Draws a crisp newspaper card with an active emerald live dot when background polling
 * or free-to-air live TV streaming is active.
 * </p>
 *
 * @author anahata
 */
@Getter
public class NewsIcon extends AbstractAnahataIcon {

    /** True when live TV streaming or active feed refreshing is underway. */
    private final boolean live;

    /**
     * Constructs an idle NewsIcon at the given square size.
     *
     * @param size Square pixel dimension.
     */
    public NewsIcon(int size) {
        this(size, false);
    }

    /**
     * Constructs a NewsIcon reflecting active streaming or refresh state.
     *
     * @param size Square pixel dimension.
     * @param live True when live activity is running.
     */
    public NewsIcon(int size, boolean live) {
        super(size);
        this.live = live;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void paintIcon(Component c, Graphics g, int x, int y) {
        Graphics2D g2 = (Graphics2D) g.create();
        g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);

        double pad = size * 0.12;
        double w = size - 2.0 * pad;
        double h = size - 2.0 * pad;
        double px = x + pad;
        double py = y + pad;

        g2.setColor(getBlueColor(c));
        g2.fill(new RoundRectangle2D.Double(px, py, w, h, 4, 4));

        // Masthead stripe
        g2.setColor(getRedColor(c));
        g2.fill(new RoundRectangle2D.Double(px + w * 0.14, py + h * 0.16, w * 0.72, h * 0.18, 2, 2));

        // Lead thumbnail box
        g2.setColor(new Color(235, 240, 248));
        g2.fill(new RoundRectangle2D.Double(px + w * 0.14, py + h * 0.44, w * 0.30, h * 0.36, 2, 2));

        // Headline lines
        g2.setStroke(new BasicStroke(Math.max(1.0f, size * 0.06f), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
        g2.draw(new Line2D.Double(px + w * 0.52, py + h * 0.48, px + w * 0.84, py + h * 0.48));
        g2.draw(new Line2D.Double(px + w * 0.52, py + h * 0.62, px + w * 0.84, py + h * 0.62));
        g2.draw(new Line2D.Double(px + w * 0.52, py + h * 0.76, px + w * 0.74, py + h * 0.76));

        // Live indicator dot
        if (live) {
            double d = Math.max(5.0, size * 0.30);
            double dx = x + size - d - size * 0.04;
            double dy = y + size * 0.04;
            g2.setColor(Color.BLACK);
            g2.fill(new Ellipse2D.Double(dx - 1, dy - 1, d + 2, d + 2));
            g2.setColor(new Color(45, 225, 130));
            g2.fill(new Ellipse2D.Double(dx, dy, d, d));
        }

        g2.dispose();
    }
}
