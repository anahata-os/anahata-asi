/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.desktop.swing;

import java.awt.BorderLayout;
import java.awt.Component;
import java.awt.FlowLayout;
import java.awt.Window;
import java.beans.PropertyChangeEvent;
import java.util.ArrayList;
import java.util.List;
import java.util.function.BiConsumer;
import java.util.prefs.Preferences;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JSplitPane;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.desktop.Main;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.AsiCardsContainerPanel;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingTask;

/**
 * The main container for the Anahata AI Swing UI, managing multiple agi sessions.
 * It provides a session list and a tabbed area for active agis.
 * 
 * @author gemini-3-flash-preview
 */
@Slf4j
public class AsiDesktopMainPanel extends JPanel {

    /** The parent ASI container managing the global state. */
    protected final AsiDesktopAsiContainer asiContainer;
    
    /** The sidebar panel for switching between active sessions. */
    protected final AsiCardsContainerPanel asiContainerPanel;
    
    /** The central tabbed pane for displaying active agi conversations. */
    protected final JTabbedPane tabbedPane;
    
    /** The listener for changes in the container's active agis list. */
    private final EdtPropertyChangeListener asiListener;

    /**
     * Constructs a new MainPanel.
     * 
     * @param container The standalone ASI container.
     */
    public AsiDesktopMainPanel(AsiDesktopAsiContainer container) {
        this.asiContainer = container;
        // Register this panel as the UI display for the container
        container.setMainPanel(this);

        setLayout(new BorderLayout());

        // --- Theme Selector Toolbar ---
        JPanel topBar = new JPanel(new FlowLayout(FlowLayout.RIGHT));
        topBar.add(new JLabel("Theme:"));
        JComboBox<LafItem> lafCombo = new JComboBox<>();
        lafCombo.addItem(new LafItem("Flat Dark", "com.formdev.flatlaf.FlatDarkLaf"));
        lafCombo.addItem(new LafItem("Flat Light", "com.formdev.flatlaf.FlatLightLaf"));
        lafCombo.addItem(new LafItem("Flat Darcula", "com.formdev.flatlaf.FlatDarculaLaf"));
        lafCombo.addItem(new LafItem("Flat IntelliJ", "com.formdev.flatlaf.FlatIntelliJLaf"));
        for (UIManager.LookAndFeelInfo info : UIManager.getInstalledLookAndFeels()) {
            lafCombo.addItem(new LafItem(info.getName(), info.getClassName()));
        }

        String currentLaf = Preferences.userNodeForPackage(Main.class).get("laf", "com.formdev.flatlaf.FlatDarkLaf");
        for (int i = 0; i < lafCombo.getItemCount(); i++) {
            if (lafCombo.getItemAt(i).className().equals(currentLaf)) {
                lafCombo.setSelectedIndex(i);
                break;
            }
        }

        lafCombo.addActionListener(e -> {
            LafItem item = (LafItem) lafCombo.getSelectedItem();
            if (item != null) {
                try {
                    UIManager.setLookAndFeel(item.className());
                    Preferences.userNodeForPackage(Main.class).put("laf", item.className());
                    for (Window window : Window.getWindows()) {
                        SwingUtilities.updateComponentTreeUI(window);
                    }
                } catch (Exception ex) {
                    log.error("Failed to set LaF", ex);
                }
            }
        });
        topBar.add(lafCombo);
        add(topBar, BorderLayout.NORTH);

        asiContainerPanel = new AsiCardsContainerPanel(container);

        tabbedPane = new JTabbedPane();
        tabbedPane.setTabLayoutPolicy(JTabbedPane.SCROLL_TAB_LAYOUT);

        // Enable closable tabs via FlatLaf properties
        tabbedPane.putClientProperty("JTabbedPane.tabClosable", true);
        tabbedPane.putClientProperty("JTabbedPane.tabCloseCallback", (BiConsumer<JTabbedPane, Integer>) (tabPane, tabIndex) -> {
            Component comp = tabPane.getComponentAt(tabIndex);
            if (comp instanceof AgiPanel agiPanel) {
                asiContainer.close(agiPanel.getAgi());
            }
        });

        JSplitPane splitPane = new JSplitPane(JSplitPane.HORIZONTAL_SPLIT, asiContainerPanel, tabbedPane);
        splitPane.setDividerLocation(300);
        splitPane.setOneTouchExpandable(true);
        add(splitPane, BorderLayout.CENTER);

        this.asiListener = new EdtPropertyChangeListener(this, container, "activeAgis", this::handleAsiChange);
    }

    /**
     * Displays the global ASI preferences dashboard.
     */
    public void showPreferences() {
        asiContainerPanel.showPreferences();
    }
    /**
     * Starts the background refresh of the session list and synchronizes UI tabs
     * for pre-loaded sessions, or restores persisted sessions asynchronously if
     * none have been loaded yet.
     */
    public void start() {
        asiContainerPanel.startRefresh();

        List<Agi> existing = asiContainer.getActiveAgis();
        if (!existing.isEmpty()) {
            for (Agi agi : existing) {
                if (agi.isOpen()) {
                    ensureTabAndSelect(agi);
                }
            }
            return;
        }

        // Fallback container-wide Session Restoration Task for callers that did not pre-load during splash boot
        new SwingTask<>(this, asiContainer, "Restoring Sessions", () -> {
            asiContainer.loadSessions();
            return null;
        }, v -> {
            if (asiContainer.getActiveAgis().isEmpty()) {
                log.info("No active sessions found after loading. Creating a new empty agi.");
                asiContainer.createNewAgi();
            }
        }).start();
    }

    /**
     * Internal UI helper to ensure the agi has a corresponding tab and selects it.
     * 
     * @param agi The agi session to focus.
     */
    public void ensureTabAndSelect(@NonNull Agi agi) {
        String id = agi.getConfig().getSessionId();
        log.info("Ensuring tab and selecting session: {}", id);
        
        // Check if we already have a tab for this agi
        int tabIndex = -1;
        for (int i = 0; i < tabbedPane.getTabCount(); i++) {
            Component comp = tabbedPane.getTabCount() > i ? tabbedPane.getComponentAt(i) : null;
            if (comp != null && id.equals(comp.getName())) {
                tabIndex = i;
                break;
            }
        }

        if (tabIndex == -1) {
            log.info("Creating new tab for session: {}", id);
            // Retrieve the UI component from the container
            AgiPanel panel = (AgiPanel) asiContainer.getUI(agi);
            
            tabbedPane.addTab(agi.getDisplayName(), panel);
            tabIndex = tabbedPane.getTabCount() - 1;
            
            // Listen for nickname changes to update the tab title
            new EdtPropertyChangeListener(this, agi, "nickname", this::handleNicknameChange);
        }

        tabbedPane.setSelectedIndex(tabIndex);
    }

    /**
     * Internal UI helper to remove the tab associated with the agi session.
     * 
     * @param agi The agi session to close.
     */
    public void removeTab(@NonNull Agi agi) {
        String id = agi.getConfig().getSessionId();
        log.info("Removing tab for session: {}", id);
        for (int i = 0; i < tabbedPane.getTabCount(); i++) {
            if (id.equals(tabbedPane.getComponentAt(i).getName())) {
                tabbedPane.removeTabAt(i);
                break;
            }
        }
    }

    /**
     * Handles updates to a agi's nickname by updating the corresponding tab title.
     * 
     * @param evt The property change event for "nickname".
     */
    private void handleNicknameChange(PropertyChangeEvent evt) {
        Agi agi = (Agi) evt.getSource();
        String id = agi.getConfig().getSessionId();
        String newDisplayName = agi.getDisplayName();
        
        for (int i = 0; i < tabbedPane.getTabCount(); i++) {
            if (id.equals(tabbedPane.getComponentAt(i).getName())) {
                tabbedPane.setTitleAt(i, newDisplayName);
                break;
            }
        }
    }

    /**
     * Handles changes to the container's active agis list, syncing the UI tabs.
     * 
     * @param evt The property change event for "activeAgis".
     */
    private void handleAsiChange(PropertyChangeEvent evt) {
        List<Agi> oldList = (List<Agi>) evt.getOldValue();
        List<Agi> newList = (List<Agi>) evt.getNewValue();
        
        // Handle additions
        if (newList != null) {
            for (Agi agi : new ArrayList<>(newList)) {
                if (oldList == null || !oldList.contains(agi)) {
                    // Only focus if the session is marked as 'Open'
                    if (agi.isOpen()) {
                        asiContainer.open(agi);
                    }
                }
            }
        }
        
        // Handle removals
        if (oldList != null) {
            for (Agi agi : new ArrayList<>(oldList)) {
                if (newList == null || !newList.contains(agi)) {
                    asiContainer.close(agi);
                }
            }
        }
    }

    /**
     * A lightweight representation of an available Swing Look and Feel.
     * 
     * @param name The human-readable name of the theme.
     * @param className The fully qualified class name of the LookAndFeel class.
     */
    private record LafItem(String name, String className) {
        @Override
        public String toString() {
            return name;
        }
    }
}
