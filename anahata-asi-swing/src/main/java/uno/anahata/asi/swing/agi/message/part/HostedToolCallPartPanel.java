/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.message.part;

import lombok.NonNull;
import uno.anahata.asi.agi.message.tool.HostedToolCallPart;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig.HostedToolColors;
import uno.anahata.asi.swing.agi.SwingAgiConfig.UITheme;

/**
 * A compact Swing panel for rendering {@link HostedToolCallPart} instances.
 * <p>
 * Supplies blue-tinted header styling for server-side tool invocations while
 * delegating layout, badges, and JSON rendering to {@link AbstractHostedToolPartPanel}.
 * </p>
 *
 * @author anahata
 */
public class HostedToolCallPartPanel extends AbstractHostedToolPartPanel<HostedToolCallPart> {

    /**
     * Constructs a new {@code HostedToolCallPartPanel}.
     *
     * @param agiPanel The parent AGI panel providing context and theme.
     * @param part The hosted tool call part to render.
     */
    public HostedToolCallPartPanel(@NonNull AgiPanel agiPanel, @NonNull HostedToolCallPart part) {
        super(agiPanel, part);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Labels the header card as a hosted tool call.
     * </p>
     */
    @Override
    protected String getHeaderPrefix() {
        return "HOSTED TOOL CALL";
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the theme-adaptive hosted tool call palette from {@link UITheme}.
     * </p>
     */
    @Override
    protected HostedToolColors getColors(UITheme theme) {
        return theme.getHostedToolCallColors();
    }
}
