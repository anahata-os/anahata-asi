/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.context;

import java.util.List;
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

    /**
     * {@inheritDoc}
     * <p>
     * Directory tree context providers can always be explicitly removed from
     * the active AGI session.</p>
     *
     * @param provider The directory tree context provider.
     * @return {@code true} when non-null.
     */
    @Override
    public boolean isRemovable(DirectoryTreeContextProvider provider) {
        return provider != null;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Unregisters each selected directory tree from the session's
     * {@link uno.anahata.asi.agi.resource.ResourceManager}.</p>
     *
     * @param providers The directory tree providers to unregister.
     * @param contextPanel The parent ContextPanel.
     */
    @Override
    public void removeProviders(List<DirectoryTreeContextProvider> providers, ContextPanel contextPanel) {
        for (DirectoryTreeContextProvider provider : providers) {
            contextPanel.getAgi().getResourceManager().unregisterDirectoryTree(provider.getRootPath());
        }
    }
}
