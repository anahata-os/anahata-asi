/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.message.part;

import lombok.NonNull;
import uno.anahata.asi.agi.message.tool.HostedToolResultPart;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig.HostedToolColors;
import uno.anahata.asi.swing.agi.SwingAgiConfig.UITheme;

/**
 * A compact Swing panel for rendering {@link HostedToolResultPart} instances.
 * <p>
 * Supplies green-tinted header styling for server-side tool results while
 * delegating layout, badges, and default JSON rendering to
 * {@link AbstractHostedToolPartPanel}. Individual hosted tool types can be
 * given specialized payload renderers by overriding {@link #renderPayload(java.util.Map)}.
 * </p>
 *
 * @author anahata
 */
public class HostedToolResultPartPanel extends AbstractHostedToolPartPanel<HostedToolResultPart> {

    /**
     * Constructs a new {@code HostedToolResultPartPanel}.
     *
     * @param agiPanel The parent AGI panel providing context and theme.
     * @param part The hosted tool result part to render.
     */
    public HostedToolResultPartPanel(@NonNull AgiPanel agiPanel, @NonNull HostedToolResultPart part) {
        super(agiPanel, part);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Labels the header card as a hosted tool result.
     * </p>
     */
    @Override
    protected String getHeaderPrefix() {
        return "HOSTED TOOL RESULT";
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the theme-adaptive hosted tool result palette from {@link UITheme}.
     * </p>
     */
    @Override
    protected HostedToolColors getColors(UITheme theme) {
        return theme.getHostedToolResultColors();
    }
}
