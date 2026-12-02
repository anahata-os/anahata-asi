/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.resources;

import java.util.ArrayList;
import java.util.List;
import javax.swing.table.AbstractTableModel;
import uno.anahata.asi.agi.context.PromptZonePreference;
import uno.anahata.asi.agi.context.ProviderVolatilityRecord;
import uno.anahata.asi.agi.resource.DirectoryTreeContextProvider;
import uno.anahata.asi.swing.agi.AgiPanel;

/**
 * A specialized, sortable table model for displaying live registered
 * {@link DirectoryTreeContextProvider} instances within the {@link ResourceManagerPanel}.
 * <p>
 * Supports real-time text filtering across directory names, root paths,
 * and glob patterns, while reporting active prompt zone placement,
 * depth bounds, and execution duration.
 * </p>
 *
 * @author anahata
 */
public class DirectoryTreesTableModel extends AbstractTableModel {

    /**
     * The column names displayed in the directory trees table header.
     */
    private static final String[] COLUMN_NAMES = {
        "Name", "Root Path", "Max Depth", "Glob Filter", "Zone", "Status", "Turns Stable", "Duration", "Tokens"
    };

    /**
     * The parent AGI panel for context lookups and volatility metrics access.
     */
    private final AgiPanel agiPanel;

    /**
     * The complete list of registered directory tree context providers.
     */
    private final List<DirectoryTreeContextProvider> allTrees = new ArrayList<>();

    /**
     * The filtered list of directory trees currently visible in the table.
     */
    private final List<DirectoryTreeContextProvider> filteredTrees = new ArrayList<>();

    /**
     * The active text filter applied to the directory trees model.
     */
    private String filterText;

    /**
     * Constructs a new DirectoryTreesTableModel.
     *
     * @param agiPanel The active AgiPanel instance.
     */
    public DirectoryTreesTableModel(AgiPanel agiPanel) {
        this.agiPanel = agiPanel;
    }

    /**
     * Updates the underlying directory trees data and recalculates the active filter view.
     *
     * @param trees The new collection of directory tree context providers.
     */
    public void setData(List<DirectoryTreeContextProvider> trees) {
        this.allTrees.clear();
        this.allTrees.addAll(trees);
        applyFilter();
    }

    /**
     * Sets the text query used to filter rows by name, root path, or glob filter.
     *
     * @param filter The search query string.
     */
    public void setFilter(String filter) {
        this.filterText = (filter != null && !filter.isBlank()) ? filter.trim().toLowerCase() : null;
        applyFilter();
    }

    /**
     * Applies the current filter query across all loaded directory trees.
     */
    private void applyFilter() {
        filteredTrees.clear();
        if (filterText == null) {
            filteredTrees.addAll(allTrees);
        } else {
            for (DirectoryTreeContextProvider dt : allTrees) {
                boolean matchesName = dt.getName() != null && dt.getName().toLowerCase().contains(filterText);
                boolean matchesPath = dt.getRootPath() != null && dt.getRootPath().toString().toLowerCase().contains(filterText);
                boolean matchesGlob = dt.getGlobFilter() != null && dt.getGlobFilter().toLowerCase().contains(filterText);
                if (matchesName || matchesPath || matchesGlob) {
                    filteredTrees.add(dt);
                }
            }
        }
        fireTableDataChanged();
    }

    /**
     * Retrieves the DirectoryTreeContextProvider instance at the specified model row index.
     *
     * @param row The 0-based row index.
     * @return The DirectoryTreeContextProvider at that position, or null if out of range.
     */
    public DirectoryTreeContextProvider getTreeAt(int row) {
        if (row >= 0 && row < filteredTrees.size()) {
            return filteredTrees.get(row);
        }
        return null;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the total count of filtered directory tree providers.
     * </p>
     */
    @Override
    public int getRowCount() {
        return filteredTrees.size();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the total number of table columns.
     * </p>
     */
    @Override
    public int getColumnCount() {
        return COLUMN_NAMES.length;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the title for the given column index.
     * </p>
     */
    @Override
    public String getColumnName(int column) {
        return COLUMN_NAMES[column];
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the appropriate class for each column to enable numerical sorting.
     * </p>
     */
    @Override
    public Class<?> getColumnClass(int columnIndex) {
        return switch (columnIndex) {
            case 2, 6, 8 -> Integer.class;
            default -> String.class;
        };
    }

    /**
     * {@inheritDoc}
     * <p>
     * Resolves the cell value for the specified row and column coordinates.
     * </p>
     */
    @Override
    public Object getValueAt(int rowIndex, int columnIndex) {
        DirectoryTreeContextProvider dt = filteredTrees.get(rowIndex);
        String key = dt.getFullyQualifiedId() + ":rag";
        ProviderVolatilityRecord rec = agiPanel.getAgi().getContextManager().getVolatilityStats().get(key);

        return switch (columnIndex) {
            case 0 -> dt.getName();
            case 1 -> dt.getRootPath().toString();
            case 2 -> dt.getMaxDepth();
            case 3 -> dt.getGlobFilter() != null ? dt.getGlobFilter() : "All (*)";
            case 4 -> {
                PromptZonePreference pref = dt.getPromptZonePreference();
                int turns = rec != null ? rec.getTurnsUnchanged() : 0;
                int promo = agiPanel.getAgi().getConfig().getStabilityPromotionTurns();
                boolean inPrefix = (pref == PromptZonePreference.BEFORE_HISTORY)
                        || (pref == PromptZonePreference.AUTO && turns >= promo);
                yield inPrefix ? "Z1 (Prefix)" : "Z3 (Suffix)";
            }
            case 5 -> !dt.isProviding() ? "Disabled" : (!dt.isEffectivelyProviding() ? "Disabled (Inherited)" : "Providing");
            case 6 -> rec != null ? rec.getTurnsUnchanged() : 0;
            case 7 -> (rec != null && rec.getLastDurationMillis() > 0) ? (rec.getLastDurationMillis() + " ms") : "—";
            case 8 -> dt.getRagTokenCount();
            default -> "";
        };
    }
}
