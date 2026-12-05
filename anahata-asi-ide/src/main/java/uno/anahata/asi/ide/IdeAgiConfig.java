/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide;

import java.awt.BorderLayout;
import javax.swing.BorderFactory;
import javax.swing.JPanel;
import lombok.Getter;
import lombok.Setter;
import uno.anahata.asi.AbstractAsiContainer;
import uno.anahata.asi.ide.resources.handle.IdeHandleAnnexScope;
import uno.anahata.asi.ide.ui.resources.IdeHandleAnnexScopePanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig;

/**
 * Specialized {@link SwingAgiConfig} for Integrated Development Environment (IDE) host environments.
 * <p>
 * Manages IDE-specific session configurations such as the default {@link IdeHandleAnnexScope}
 * for all managed IDE resource handles.
 * </p>
 *
 * @author anahata
 */
@Getter
@Setter
public class IdeAgiConfig extends SwingAgiConfig {

    /**
     * Constructs a new IdeAgiConfig with a randomly generated session ID.
     *
     * @param asiConfig The global AI container instance.
     */
    public IdeAgiConfig(AbstractAsiContainer asiConfig) {
        super(asiConfig);
    }

    /**
     * Constructs a new IdeAgiConfig with a specific session ID.
     *
     * @param asiConfig The global AI container instance.
     * @param sessionId The unique session ID.
     */
    public IdeAgiConfig(AbstractAsiContainer asiConfig, String sessionId) {
        super(asiConfig, sessionId);
    }

    /**
     * The session-level default annex scope for all IDE resource handles.
     */
    private IdeHandleAnnexScope defaultAnnexScope = new IdeHandleAnnexScope();

    /**
     * {@inheritDoc}
     * <p>
     * Returns a configured {@link IdeHandleAnnexScopePanel} allowing the user to manage
     * session-wide default settings for live Git diffs, Local History entries, and static inspection hints.
     * </p>
     */
    @Override
    public JPanel createCustomConfigPanel() {
        JPanel panel = new JPanel(new BorderLayout(0, 8));
        panel.setOpaque(false);
        panel.setBorder(BorderFactory.createTitledBorder("IDE Workspace Default Scope"));

        IdeHandleAnnexScopePanel scopePanel = new IdeHandleAnnexScopePanel(defaultAnnexScope);
        scopePanel.setOnScopeChanged(newScope -> {
            setDefaultAnnexScope(newScope);
        });
        panel.add(scopePanel, BorderLayout.NORTH);
        return panel;
    }
}
