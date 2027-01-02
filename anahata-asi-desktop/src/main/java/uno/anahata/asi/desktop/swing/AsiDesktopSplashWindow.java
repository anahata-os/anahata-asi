/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.desktop.swing;

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.GradientPaint;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.io.InputStream;
import java.util.Properties;
import javax.swing.BorderFactory;
import javax.swing.Box;
import javax.swing.BoxLayout;
import javax.swing.Icon;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JProgressBar;
import javax.swing.JWindow;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.AbstractAsiContainer;
import uno.anahata.asi.swing.icons.IconUtils;

/**
 * Pure-Swing startup splash window displayed immediately on launch of Anahata ASI Desktop.
 * <p>
 * Unlike the JVM manifest {@code SplashScreen-Image} attribute (which only triggers when
 * invoked via {@code java -jar} and is ignored by NetBeans, Maven exec, and {@code jpackage}
 * classpath launchers), this double-buffered Swing window renders reliably across every
 * desktop runtime (Linux, Windows, macOS, Snap, and IDE launches) within milliseconds while
 * providers, model caches, and JavaFX initialize in the background.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class AsiDesktopSplashWindow extends JWindow {

    /**
     * Official Anahata brand teal accent color matching {@code logo-horizontal.png}.
     */
    private static final Color BRAND_TEAL = new Color(71, 154, 158);

    /**
     * Top gradient stop for the dark-slate splash background.
     */
    private static final Color BG_TOP = new Color(16, 23, 32);

    /**
     * Bottom gradient stop for the dark-slate splash background.
     */
    private static final Color BG_BOTTOM = new Color(26, 38, 52);

    /**
     * Status label displaying live initialization phase telemetry.
     */
    private final JLabel statusLabel;

    /**
     * Progress bar visualizing startup initialization progress.
     */
    private final JProgressBar progressBar;

    /**
     * Constructs and centers the startup splash window. Must be instantiated on the Swing EDT.
     */
    public AsiDesktopSplashWindow() {
        setAlwaysOnTop(true);

        JPanel root = new JPanel(new BorderLayout()) {
            /**
             * {@inheritDoc}
             * <p>Paints a smooth dark-slate vertical gradient with a subtle teal brand border.</p>
             */
            @Override
            protected void paintComponent(Graphics g) {
                super.paintComponent(g);
                Graphics2D g2 = (Graphics2D) g.create();
                g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
                g2.setPaint(new GradientPaint(0, 0, BG_TOP, 0, getHeight(), BG_BOTTOM));
                g2.fillRect(0, 0, getWidth(), getHeight());
                g2.dispose();
            }
        };
        root.setOpaque(true);
        root.setBorder(BorderFactory.createCompoundBorder(
                BorderFactory.createLineBorder(BRAND_TEAL, 1),
                BorderFactory.createEmptyBorder(26, 32, 22, 32)
        ));

        JPanel centerBox = new JPanel();
        centerBox.setOpaque(false);
        centerBox.setLayout(new BoxLayout(centerBox, BoxLayout.Y_AXIS));

        Icon logo = IconUtils.getIcon("v2/anahata.png", 84, 84);
        if (logo != null) {
            JLabel logoLabel = new JLabel(logo);
            logoLabel.setAlignmentX(CENTER_ALIGNMENT);
            centerBox.add(logoLabel);
            centerBox.add(Box.createVerticalStrut(12));
        }

        JLabel titleLabel = new JLabel("Anahata ASI Desktop", SwingConstants.CENTER);
        titleLabel.setAlignmentX(CENTER_ALIGNMENT);
        titleLabel.setForeground(new Color(240, 246, 252));
        titleLabel.setFont(titleLabel.getFont().deriveFont(Font.BOLD, 22f));
        centerBox.add(titleLabel);

        centerBox.add(Box.createVerticalStrut(4));

        String version = resolveVersion();
        String subtitle = StringUtils.isNotBlank(version)
                ? "Artificial Super Intelligence Studio  •  v" + version
                : "Artificial Super Intelligence Studio";
        JLabel subtitleLabel = new JLabel(subtitle, SwingConstants.CENTER);
        subtitleLabel.setAlignmentX(CENTER_ALIGNMENT);
        subtitleLabel.setForeground(BRAND_TEAL);
        subtitleLabel.setFont(subtitleLabel.getFont().deriveFont(Font.PLAIN, 12f));
        centerBox.add(subtitleLabel);

        root.add(centerBox, BorderLayout.CENTER);

        JPanel footer = new JPanel(new BorderLayout(0, 6));
        footer.setOpaque(false);

        statusLabel = new JLabel("Starting Anahata ASI Desktop...", SwingConstants.LEFT);
        statusLabel.setForeground(new Color(175, 192, 208));
        statusLabel.setFont(statusLabel.getFont().deriveFont(Font.PLAIN, 11.5f));
        footer.add(statusLabel, BorderLayout.NORTH);

        progressBar = new JProgressBar(0, 100);
        progressBar.setIndeterminate(true);
        progressBar.setPreferredSize(new Dimension(416, 6));
        progressBar.setForeground(BRAND_TEAL);
        progressBar.setBackground(new Color(34, 48, 64));
        progressBar.setBorderPainted(false);
        footer.add(progressBar, BorderLayout.SOUTH);

        root.add(footer, BorderLayout.SOUTH);

        setContentPane(root);
        setSize(480, 270);
        setLocationRelativeTo(null);
    }

    /**
     * Thread-safely updates the live status caption and progress indicator on the Swing EDT.
     *
     * @param message Human-readable startup phase description.
     * @param percent Progress percentage ({@code 0..100}), or {@code < 0} for indeterminate mode.
     */
    public void updateStatus(String message, int percent) {
        Runnable task = () -> {
            statusLabel.setText(message);
            if (percent < 0) {
                progressBar.setIndeterminate(true);
            } else {
                progressBar.setIndeterminate(false);
                progressBar.setValue(Math.max(0, Math.min(100, percent)));
            }
        };
        if (SwingUtilities.isEventDispatchThread()) {
            task.run();
        } else {
            SwingUtilities.invokeLater(task);
        }
    }

    /**
     * Resolves the desktop application version from {@code version.properties}
     * if present on classpath.
     *
     * @return The version string, or {@code null} if unavailable.
     */
    private static String resolveVersion() {
        try (InputStream is = AsiDesktopSplashWindow.class.getResourceAsStream("/uno/anahata/asi/desktop/version.properties")) {
            if (is != null) {
                Properties props = new Properties();
                props.load(is);
                String ver = StringUtils.trimToNull(props.getProperty("version"));
                if (ver != null && !ver.contains("${")) {
                    return ver;
                }
            }
        } catch (Exception e) {
            log.warn("Could not read desktop version.properties: {}", e.getMessage());
        }
        String coreVer = StringUtils.trimToNull(AbstractAsiContainer.getAsiCoreImplementationVersion());
        if (coreVer != null && !coreVer.contains("${")) {
            return coreVer;
        }
        return null;
    }
}
