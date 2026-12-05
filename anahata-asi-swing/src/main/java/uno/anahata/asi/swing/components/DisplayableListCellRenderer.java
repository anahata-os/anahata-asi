/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.components;

import java.awt.Component;
import java.util.function.Supplier;
import javax.swing.DefaultListCellRenderer;
import javax.swing.JList;
import uno.anahata.asi.Displayable;

/**
 * Universal, reusable {@link javax.swing.ListCellRenderer} for any domain entity
 * or enum implementing {@link Displayable}.
 *
 * @author anahata
 */
public class DisplayableListCellRenderer extends DefaultListCellRenderer {

    /**
     * Optional supplier providing the dynamic text to display when the rendered value is null.
     */
    private final Supplier<String> nullDisplaySupplier;

    /**
     * Constructs a default renderer without a null display value.
     */
    public DisplayableListCellRenderer() {
        this((Supplier<String>) null);
    }

    /**
     * Constructs a renderer with a fixed text string to display when the value is null.
     *
     * @param nullDisplayValue The text to display for null.
     */
    public DisplayableListCellRenderer(String nullDisplayValue) {
        this(() -> nullDisplayValue);
    }

    /**
     * Constructs a renderer with a dynamic text supplier for reactive rendering of null values.
     *
     * @param nullDisplaySupplier The supplier providing the dynamic string for null.
     */
    public DisplayableListCellRenderer(Supplier<String> nullDisplaySupplier) {
        this.nullDisplaySupplier = nullDisplaySupplier;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Renders the item's human-readable display string if it implements {@link Displayable},
     * or invokes {@code nullDisplaySupplier} if the value is null.
     * </p>
     */
    @Override
    public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected, boolean cellHasFocus) {
        super.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus);
        if (value instanceof Displayable d) {
            setText(d.getDisplayValue());
        } else if (value == null && nullDisplaySupplier != null) {
            setText(nullDisplaySupplier.get());
        }
        return this;
    }
}
