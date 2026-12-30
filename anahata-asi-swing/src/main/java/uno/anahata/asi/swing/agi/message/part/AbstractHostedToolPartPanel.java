/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.message.part;

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.FlowLayout;
import java.awt.Font;
import java.util.Map;
import javax.swing.BorderFactory;
import javax.swing.JLabel;
import javax.swing.JPanel;
import lombok.NonNull;
import uno.anahata.asi.agi.message.tool.AbstractHostedToolPart;
import uno.anahata.asi.internal.JacksonUtils;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig.HostedToolColors;
import uno.anahata.asi.swing.agi.SwingAgiConfig.UITheme;
import uno.anahata.asi.swing.agi.message.part.text.CodeBlockSegmentRenderer;

/**
 * Shared Swing base panel for rendering {@link AbstractHostedToolPart} instances
 * (both hosted tool calls and hosted tool results).
 * <p>
 * Renders a compact monospace header showing the tool type, optional call identifier,
 * and byte-size badge for any attached opaque thought signature, followed by an
 * optional payload section that defaults to a read-only pretty-printed JSON block.
 * Concrete subclasses supply styling tokens and may override
 * {@link #renderPayload(Map)} when a tool warrants a custom interactive view.
 * </p>
 *
 * @param <T> The concrete hosted tool part type rendered by this panel.
 * @author anahata
 */
public abstract class AbstractHostedToolPartPanel<T extends AbstractHostedToolPart> extends AbstractPartPanel<T> {

    /**
     * Lazy JSON block renderer used when the provider supplies a non-empty payload map.
     */
    private CodeBlockSegmentRenderer payloadRenderer;

    /**
     * Tracks whether the header card has already been mounted into the container.
     */
    private boolean initialized;

    /**
     * Constructs a new {@code AbstractHostedToolPartPanel}.
     *
     * @param agiPanel The parent AGI panel providing context and theme.
     * @param part The hosted tool part to render.
     */
    protected AbstractHostedToolPartPanel(@NonNull AgiPanel agiPanel, @NonNull T part) {
        super(agiPanel, part);
    }

    /**
     * Returns the header prefix displayed before the tool type (e.g., {@code "HOSTED TOOL CALL"}).
     *
     * @return The header title prefix.
     */
    protected abstract String getHeaderPrefix();

    /**
     * Resolves the theme-adaptive color palette for this hosted tool card from {@link UITheme}.
     *
     * @param theme The active Swing UI theme.
     * @return The resolved {@link HostedToolColors} palette.
     */
    protected abstract HostedToolColors getColors(UITheme theme);

    /**
     * {@inheritDoc}
     * <p>
     * Mounts the compact header once and then delegates any non-empty structured
     * payload map to {@link #renderPayload(Map)}.
     * </p>
     */
    @Override
    protected void renderContent() {
        if (!initialized) {
            getCentralContainer().removeAll();
            HostedToolColors colors = getColors(agiPanel.getAgiConfig().getTheme());

            JPanel header = new JPanel(new BorderLayout(8, 0));
            header.setOpaque(true);
            header.setBackground(colors.headerBg());
            header.setBorder(BorderFactory.createEmptyBorder(4, 8, 4, 8));

            JLabel titleLabel = new JLabel(getHeaderPrefix() + ": " + part.getToolType());
            titleLabel.setFont(new Font(Font.MONOSPACED, Font.BOLD, 10));
            titleLabel.setForeground(colors.titleFg());
            header.add(titleLabel, BorderLayout.WEST);

            JPanel badgesPanel = new JPanel(new FlowLayout(FlowLayout.RIGHT, 6, 0));
            badgesPanel.setOpaque(false);
            if (part.getProviderId() != null && !part.getProviderId().isEmpty()) {
                badgesPanel.add(createBadge(part.getProviderId(), colors.idBadgeBg(), colors.idBadgeFg()));
            }
            byte[] sig = part.getThoughtSignature();
            if (sig != null && sig.length > 0) {
                badgesPanel.add(createBadge("sig: " + AbstractHostedToolPart.formatByteSize(sig.length),
                        colors.sigBadgeBg(), colors.sigBadgeFg()));
            }
            header.add(badgesPanel, BorderLayout.EAST);

            getCentralContainer().add(header);
            initialized = true;
        }

        Map<String, Object> payload = part.getPayload();
        if (payload != null && !payload.isEmpty()) {
            renderPayload(payload);
        }
    }

    /**
     * Renders the structured payload map below the header bar.
     * <p>
     * Default implementation lazily creates a read-only pretty-printed JSON block
     * using {@link JacksonUtils#prettyPrint(Object)}. Subclasses may override this
     * hook to provide tool-specific visualizers.
     * </p>
     *
     * @param payload The non-empty payload map to display.
     */
    protected void renderPayload(Map<String, Object> payload) {
        String payloadJson = JacksonUtils.prettyPrint(payload);
        if (payloadRenderer == null) {
            payloadRenderer = new CodeBlockSegmentRenderer(agiPanel, payloadJson, "json");
            payloadRenderer.setHeaderVisible(false);
            payloadRenderer.setEditable(false);
            payloadRenderer.render();
            getCentralContainer().add(payloadRenderer.getComponent());
        } else {
            payloadRenderer.updateContent(payloadJson);
            payloadRenderer.render();
        }
    }

    /**
     * Creates a compact monospace pill label for displaying metadata such as call IDs
     * or thought signature byte sizes.
     *
     * @param text The label text.
     * @param background The pill background color.
     * @param foreground The pill foreground color.
     * @return The configured badge label.
     */
    protected static JLabel createBadge(String text, Color background, Color foreground) {
        JLabel badge = new JLabel(text);
        badge.setOpaque(true);
        badge.setBackground(background);
        badge.setForeground(foreground);
        badge.setFont(new Font(Font.MONOSPACED, Font.PLAIN, 10));
        badge.setBorder(BorderFactory.createEmptyBorder(1, 5, 1, 5));
        return badge;
    }
}
