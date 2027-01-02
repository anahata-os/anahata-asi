package uno.anahata.asi.desktop;

import java.awt.BorderLayout;
import java.awt.Desktop;
import java.awt.Dimension;
import java.awt.Image;
import java.awt.SplashScreen;
import java.awt.Taskbar;
import java.util.List;
import java.util.prefs.Preferences;
import javax.swing.JFrame;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.provider.AbstractAiProvider;
import uno.anahata.asi.desktop.swing.AsiDesktopAsiContainer;
import uno.anahata.asi.desktop.swing.AsiDesktopMainPanel;
import uno.anahata.asi.desktop.swing.AsiDesktopSplashWindow;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.swing.icons.IconUtils;

/**
 * The main entry point for the Anahata AI standalone Swing application.
 *
 * @author anahata
 */
@Slf4j
public class Main {

    /**
     * Private constructor to prevent instantiation of this main entry class.
     */
    private Main() {
        // Utility class entry point
    }

    /**
     * The main entry point for the standalone Swing application.
     * <p>
     * Displays {@link AsiDesktopSplashWindow} immediately on the Event Dispatch Thread (EDT)
     * while loading AI providers, cached models, JavaFX runtime, and scaled UI icons on a
     * background boot thread before presenting the primary {@code JFrame}.
     * </p>
     *
     * @param args Command-line arguments (currently unused).
     */
    public static void main(String[] args) {
        System.setProperty("apple.laf.useScreenMenuBar", "true");
        System.setProperty("apple.awt.application.name", "Anahata ASI");
        System.setProperty("apple.awt.application.appearance", "system");
        System.setProperty("flatlaf.useWindowDecorations", "true");
        System.setProperty("flatlaf.menuBarEmbedded", "true");
        System.setProperty("org.slf4j.simpleLogger.defaultLogLevel", "info");

        log.info("Starting Anahata ASI Desktop...");

        Thread.setDefaultUncaughtExceptionHandler((thread, thrwbl) -> {
            log.error("Uncaught exception in thread {}", thread.getName(), thrwbl);
            SwingUtilities.invokeLater(() -> ExceptionDialog.show(null, "Unexpected Error", "Unexpected Error", thrwbl));
        });

        SwingUtilities.invokeLater(() -> {
            try {
                String lafClassName = Preferences.userNodeForPackage(Main.class).get("laf", "com.formdev.flatlaf.FlatDarkLaf");
                UIManager.setLookAndFeel(lafClassName);
            } catch (Exception e) {
                log.error("Failed to initialize Look and Feel", e);
            }

            SplashScreen nativeSplash = SplashScreen.getSplashScreen();
            if (nativeSplash != null && nativeSplash.isVisible()) {
                nativeSplash.close();
            }

            AsiDesktopSplashWindow splash = new AsiDesktopSplashWindow();
            splash.setVisible(true);
            splash.updateStatus("Loading AI providers, models & JavaFX runtime...", -1);

            Thread.ofPlatform().name("anahata-desktop-boot").start(() -> bootContainerAndShowFrame(splash));
        });
    }

    /**
     * Initializes the {@link AsiDesktopAsiContainer} and pre-warms UI icons off
     * the EDT, then transitions cleanly from the splash window to the main
     * application frame.
     *
     * @param splash The active startup splash window.
     */
    private static void bootContainerAndShowFrame(AsiDesktopSplashWindow splash) {
        try {
            final AsiDesktopAsiContainer container = new AsiDesktopAsiContainer();

            splash.updateStatus("Pre-warming UI icons...", -1);
            List<Image> logoImages = IconUtils.getLogoImages();
            for (AbstractAiProvider p : container.getAllProviders()) {
                var icon = IconUtils.getIcon("aiproviders/" + p.getClass().getName() + ".png", 16, 16);
                if (icon != null && !p.isEffectivelyEnabled()) {
                    IconUtils.getDisabledIcon(icon);
                }
            }

            splash.updateStatus("Restoring saved sessions...", -1);
            container.loadSessions();
            if (container.getActiveAgis().isEmpty()) {
                log.info("No active sessions found after loading. Creating a new empty agi.");
                container.createNewAgi();
            }

            splash.updateStatus("Opening Anahata ASI workspace...", -1);
            SwingUtilities.invokeLater(() -> {
                JFrame frame = new JFrame("Anahata ASI");
                frame.setDefaultCloseOperation(JFrame.EXIT_ON_CLOSE);
                frame.setPreferredSize(new Dimension(1200, 900));

                try {
                    frame.setIconImages(logoImages);
                } catch (Exception e) {
                    log.warn("Could not load frame icons", e);
                }

                try {
                    if (Taskbar.isTaskbarSupported() && !logoImages.isEmpty()) {
                        Taskbar taskbar = Taskbar.getTaskbar();
                        if (taskbar.isSupported(Taskbar.Feature.ICON_IMAGE)) {
                            taskbar.setIconImage(logoImages.getLast());
                        }
                    }
                } catch (Exception e) {
                    log.warn("Could not set taskbar icon", e);
                }

                AsiDesktopMainPanel mainPanel = new AsiDesktopMainPanel(container);
                frame.add(mainPanel, BorderLayout.CENTER);

                try {
                    if (Desktop.isDesktopSupported()) {
                        Desktop desktop = Desktop.getDesktop();
                        if (desktop.isSupported(Desktop.Action.APP_PREFERENCES)) {
                            desktop.setPreferencesHandler(evt -> SwingUtilities.invokeLater(mainPanel::showPreferences));
                        }
                    }
                } catch (Exception e) {
                    log.warn("Could not register native desktop handlers", e);
                }

                mainPanel.start();
                frame.pack();
                frame.setLocationRelativeTo(null);
                frame.setVisible(true);
                splash.dispose();
            });
        } catch (Exception e) {
            log.error("Could not start AsiDesktopAsiContainer", e);
            SwingUtilities.invokeLater(() -> {
                splash.dispose();
                ExceptionDialog.show(null, "Boot", "Booting error", e);
                System.exit(1);
            });
        }
    }
}
