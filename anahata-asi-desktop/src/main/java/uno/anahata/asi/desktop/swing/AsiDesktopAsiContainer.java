/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.desktop.swing;

import java.io.IOException;
import java.util.concurrent.ConcurrentHashMap;
import java.util.Map;
import lombok.Setter;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.AgiConfig;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.swing.AbstractSwingAsiContainer;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.resources.DefaultResourceUI;
import uno.anahata.asi.swing.agi.resources.ResourceUiRegistry;

/**
 * A specialized {@link uno.anahata.asi.AbstractAsiContainer} for the standalone
 * Swing application. It manages the lifecycle of sessions within a standalone
 * UI environment.
 *
 * @author anahata
 */
@Slf4j
public class AsiDesktopAsiContainer extends AbstractSwingAsiContainer {

    static {
        log.info("Performing global Standalone environment configuration...");
        // Register the universal/standalone resource UI strategy
        ResourceUiRegistry.getInstance().setResourceUI(new DefaultResourceUI());
    }

    /**
     * Cache of UI panels for active sessions.
     */
    private final Map<String, AgiPanel> agiPanels = new ConcurrentHashMap<>();

    /**
     * Reference to the main UI panel for tab management.
     */
    @Setter
    private AsiDesktopMainPanel mainPanel;

    /**
     * Constructs a new StandaloneAsiContainer with 'AsiDesktop' as hostApplicationId.
     * @throws IOException If container directory initialization fails.
     */
    public AsiDesktopAsiContainer() throws IOException {
        this ("AsiDesktop");
    }
    
    /**
     * Constructs a new AsiDesktopAsiContainer.
     *
     * @param asiContainerId the unique identifier of the ASI container instance
     * @throws java.io.IOException If container directory initialization fails.
     */
    public AsiDesktopAsiContainer(String asiContainerId) throws IOException {
        super(asiContainerId);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Delegates focus to the main UI panel to ensure
     * the corresponding tab is selected.
     * </p>
     */
    @Override
    protected void focusUI(Agi agi) {
        if (mainPanel != null) {
            mainPanel.ensureTabAndSelect(agi);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Delegates tab removal to the main UI panel when a
     * session is closed.
     * </p>
     */
    @Override
    protected void closeUI(Agi agi) {
        if (mainPanel != null) {
            mainPanel.removeTab(agi);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Lazily creates and caches the {@link AgiPanel}
     * for the requested session.
     * </p>
     */
    @Override
    public AgiPanel getUI(Agi agi) {
        return agiPanels.computeIfAbsent(agi.getConfig().getSessionId(), id -> {
            AgiPanel panel = new AgiPanel(agi);
            panel.setName(id);
            panel.initComponents();
            return panel;
        });
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Instantiates a desktop-specific configuration
     * pre-registered with standard providers.
     * </p>
     */
    @Override
    public AgiConfig createNewAgiConfig() {
        return new AsiDesktopAgiConfig(this);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns {@code "anahata-asi-desktop"} to allow fishing {@code pom.properties}
     * in development mode when running directly off {@code target/classes}.
     * </p>
     */
    @Override
    public String getMavenArtifactId() {
        return "anahata-asi-desktop";
    }
}
