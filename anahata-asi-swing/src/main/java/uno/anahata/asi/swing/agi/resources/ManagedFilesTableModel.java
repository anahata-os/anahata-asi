/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.resources;

import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import javax.swing.table.AbstractTableModel;
import uno.anahata.asi.agi.context.PromptZonePreference;
import uno.anahata.asi.agi.context.ProviderVolatilityRecord;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.resource.ResourceRole;
import uno.anahata.asi.internal.TimeUtils;
import uno.anahata.asi.swing.agi.AgiPanel;

/**
 * A specialized, sortable table model for displaying managed file resources
 * within the {@link ResourceManagerPanel}.
 * <p>
 * Supports real-time text filtering across resource names, URIs, roles,
 * and policies, while projecting prompt zone placement and token costs.
 * </p>
 *
 * @author anahata
 */
public class ManagedFilesTableModel extends AbstractTableModel {

    /**
     * The column names displayed in the table header.
     */
    private static final String[] COLUMN_NAMES = {
        "Name", "Role", "Zone", "Status", "Policy", "Last Modified", "Tokens", "% Visible", "URI"
    };

    /**
     * The parent AGI panel for context lookups and config access.
     */
    private final AgiPanel agiPanel;

    /**
     * The complete list of managed file resources.
     */
    private final List<Resource> allFiles = new ArrayList<>();

    /**
     * The filtered list of file resources currently visible in the table.
     */
    private final List<Resource> filteredFiles = new ArrayList<>();

    /**
     * The active text filter applied to the model.
     */
    private String filterText;

    /**
     * Constructs a new ManagedFilesTableModel.
     *
     * @param agiPanel The active AgiPanel instance.
     */
    public ManagedFilesTableModel(AgiPanel agiPanel) {
        this.agiPanel = agiPanel;
    }

    /**
     * Updates the underlying file data and recalculates the active filter view.
     *
     * @param files The new collection of managed resources.
     */
    public void setData(List<Resource> files) {
        this.allFiles.clear();
        this.allFiles.addAll(files);
        applyFilter();
    }

    /**
     * Sets the text query used to filter rows by name, URI, role, or policy.
     *
     * @param filter The search query string.
     */
    public void setFilter(String filter) {
        this.filterText = (filter != null && !filter.isBlank()) ? filter.trim().toLowerCase() : null;
        applyFilter();
    }

    /**
     * Applies the current filter query across all loaded files.
     */
    private void applyFilter() {
        filteredFiles.clear();
        if (filterText == null) {
            filteredFiles.addAll(allFiles);
        } else {
            for (Resource r : allFiles) {
                boolean matchesName = r.getName() != null && r.getName().toLowerCase().contains(filterText);
                boolean matchesUri = r.getHandle() != null && r.getHandle().getUri().toString().toLowerCase().contains(filterText);
                boolean matchesRole = r.getRole() != null && r.getRole().name().toLowerCase().contains(filterText);
                boolean matchesPolicy = r.getRefreshPolicy() != null && r.getRefreshPolicy().name().toLowerCase().contains(filterText);
                if (matchesName || matchesUri || matchesRole || matchesPolicy) {
                    filteredFiles.add(r);
                }
            }
        }
        fireTableDataChanged();
    }

    /**
     * Retrieves the Resource instance at the specified model row index.
     *
     * @param row The 0-based row index.
     * @return The Resource at that position, or null if out of range.
     */
    public Resource getResourceAt(int row) {
        if (row >= 0 && row < filteredFiles.size()) {
            return filteredFiles.get(row);
        }
        return null;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the total count of filtered file resources.
     * </p>
     */
    @Override
    public int getRowCount() {
        return filteredFiles.size();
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
            case 5 -> Long.class;
            case 6 -> Integer.class;
            case 7 -> Double.class;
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
        Resource r = filteredFiles.get(rowIndex);
        return switch (columnIndex) {
            case 0 -> r.getName();
            case 1 -> r.getRole() == ResourceRole.SYSTEM_INSTRUCTION ? "System" : "Workspace";
            case 2 -> {
                if (r.getRole() == ResourceRole.SYSTEM_INSTRUCTION) {
                    yield "Z0 (System)";
                }
                PromptZonePreference pref = r.getPromptZonePreference();
                ProviderVolatilityRecord rec = agiPanel.getAgi().getContextManager()
                        .getVolatilityStats().get(r.getId() + ":rag");
                int turns = rec != null ? rec.getTurnsUnchanged() : 0;
                int promo = agiPanel.getAgi().getConfig().getStabilityPromotionTurns();
                boolean inPrefix = (pref == PromptZonePreference.BEFORE_HISTORY)
                        || (pref == PromptZonePreference.AUTO && turns >= promo);
                yield inPrefix ? "Z1 (Prefix)" : "Z3 (Suffix)";
            }
            case 3 -> !r.isProviding() ? "Disabled" : (!r.getHandle().exists() ? "OFFLINE" : "live");
            case 4 -> r.getRefreshPolicy().name();
            case 5 -> r.getLastModified();
            case 6 -> r.getRole() == ResourceRole.SYSTEM_INSTRUCTION ? r.getInstructionsTokenCount() : r.getRagTokenCount();
            case 7 -> r.getView() != null ? r.getView().getVisiblePercentage() : 100.0;
            case 8 -> r.getHandle().getUri().toString();
            default -> "";
        };
    }
}
