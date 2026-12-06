/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.context;

import javax.swing.JPanel;
import uno.anahata.asi.agi.resource.DirectoryTreeContextProvider;

/**
 * Universal UI strategy implementation for {@link DirectoryTreeContextProvider}.
 * <p>
 * Binds {@link DirectoryTreeContextProviderPanel} into the Context Explorer's
 * specialized renderer container whenever a directory tree context provider is selected.
 * </p>
 *
 * @author anahata
 */
public class DirectoryTreeContextProviderUI implements ContextProviderUI<DirectoryTreeContextProvider> {

    /**
     * {@inheritDoc}
     * <p>
     * Creates and binds the specialized {@link DirectoryTreeContextProviderPanel} for the selected directory tree.
     * </p>
     */
    @Override
    public JPanel createPanel(DirectoryTreeContextProvider provider, ContextPanel contextPanel) {
        DirectoryTreeContextProviderPanel panel = new DirectoryTreeContextProviderPanel();
        return panel.createProviderPanel(provider, contextPanel);
    }
}
