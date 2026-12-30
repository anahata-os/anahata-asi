/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.icons;

import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.geom.Arc2D;
import java.awt.geom.Ellipse2D;
import java.awt.geom.Line2D;
import java.awt.geom.RoundRectangle2D;
import lombok.Getter;

/**
 * A programmatically drawn Icon representing the internet {@code Radio} toolkit state.
 * <p>
 * Renders a compact radio receiver with an antenna, speaker grille, and tuning dial.
 * When playback is active, the housing and emitted broadcast waves illuminate in bright
 * emerald green so users can immediately spot which AGI session is playing audio.
 * </p>
 *
 * @author anahata
 */
@Getter
public class RadioIcon extends AbstractAnahataIcon {

    /**
     * Flag indicating whether the radio stream is currently playing.
     */
    private final boolean playing;

    /**
     * Constructs an idle RadioIcon at the given square dimension.
     *
     * @param size The square dimension in pixels.
     */
    public RadioIcon(int size) {
        this(size, false);
    }

    /**
     * Constructs a RadioIcon reflecting whether audio playback is active.
     *
     * @param size The square dimension in pixels.
     * @param playing True when a station is actively streaming.
     */
    public RadioIcon(int size, boolean playing) {
        super(size);
        this.playing = playing;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Paints the antenna, radio body, speaker grille, tuning indicator, and active
     * signal waves when playback is running.
     * </p>
     */
    @Override
    public void paintIcon(Component c, Graphics g, int x, int y) {
        Graphics2D g2 = (Graphics2D) g.create();
        g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);

        double pad = size * 0.10;
        double bodyX = x + pad;
        double bodyW = size - 2.0 * pad;
        double bodyH = size * 0.56;
        double bodyY = y + size - pad - bodyH;

        // 1. Antenna
        g2.setColor(getRedColor(c));
        g2.setStroke(new BasicStroke(Math.max(1.3f, size * 0.065f), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
        double antStartX = bodyX + bodyW * 0.24;
        double antEndX = bodyX + bodyW * 0.72;
        double antEndY = y + size * 0.12;
        g2.draw(new Line2D.Double(antStartX, bodyY, antEndX, antEndY));

        // 2. Broadcast waves (only when playing)
        if (playing) {
            g2.setColor(new Color(50, 220, 130));
            g2.setStroke(new BasicStroke(Math.max(1.2f, size * 0.055f), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
            double r1 = size * 0.12;
            g2.draw(new Arc2D.Double(antEndX - r1, antEndY - r1, r1 * 2.0, r1 * 2.0, -35, 70, Arc2D.OPEN));
            double r2 = size * 0.22;
            g2.draw(new Arc2D.Double(antEndX - r2, antEndY - r2, r2 * 2.0, r2 * 2.0, -35, 70, Arc2D.OPEN));
        }

        // 3. Radio Body
        Color bodyColor = playing ? new Color(50, 200, 120) : getBlueColor(c);
        g2.setColor(bodyColor);
        g2.fill(new RoundRectangle2D.Double(bodyX, bodyY, bodyW, bodyH, 4, 4));

        // 4. Speaker Grille (Left)
        double speakerD = bodyH * 0.62;
        double speakerX = bodyX + bodyW * 0.12;
        double speakerY = bodyY + (bodyH - speakerD) / 2.0;
        g2.setColor(Color.BLACK);
        g2.fill(new Ellipse2D.Double(speakerX, speakerY, speakerD, speakerD));

        double centerD = speakerD * 0.34;
        g2.setColor(playing ? new Color(50, 220, 130) : new Color(180, 180, 180, 140));
        g2.fill(new Ellipse2D.Double(
                speakerX + (speakerD - centerD) / 2.0,
                speakerY + (speakerD - centerD) / 2.0,
                centerD,
                centerD
        ));

        // 5. Tuning Band & Dial (Right)
        double dialX = bodyX + bodyW * 0.60;
        double dialW = bodyW * 0.28;
        double dialH = bodyH * 0.22;
        double dialY = bodyY + bodyH * 0.22;
        g2.setColor(Color.BLACK);
        g2.fill(new RoundRectangle2D.Double(dialX, dialY, dialW, dialH, 2, 2));

        double knobD = bodyH * 0.28;
        double knobX = dialX + (dialW - knobD) / 2.0;
        double knobY = bodyY + bodyH * 0.56;
        g2.setColor(playing ? new Color(50, 220, 130) : Color.LIGHT_GRAY);
        g2.fill(new Ellipse2D.Double(knobX, knobY, knobD, knobD));

        g2.dispose();
    }
}
