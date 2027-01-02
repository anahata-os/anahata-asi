/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.message.part;

import uno.anahata.asi.swing.agi.message.AbstractMessagePanel;
import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.FlowLayout;
import java.awt.Font;
import java.awt.GradientPaint;
import java.time.Instant;
import javax.swing.BorderFactory;
import javax.swing.BoxLayout;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JToggleButton;
import javax.swing.SwingUtilities;
import lombok.Getter;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import org.jdesktop.swingx.JXPanel;
import org.jdesktop.swingx.JXTitledPanel;
import uno.anahata.asi.swing.components.CollapsibleTitledPanel;
import org.jdesktop.swingx.painter.MattePainter;
import uno.anahata.asi.internal.TextUtils;
import uno.anahata.asi.internal.TimeUtils;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.PruningState;
import uno.anahata.asi.agi.message.ThoughtSignature;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig;
import uno.anahata.asi.swing.agi.SwingAgiConfig.UITheme;
import uno.anahata.asi.swing.components.CodeHyperlink;
import uno.anahata.asi.swing.icons.ActionIconKey;
import uno.anahata.asi.swing.icons.LeafIcon;
import uno.anahata.asi.swing.icons.LeafIcon.LeafState;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingUtils;

/**
 * The abstract base class for rendering {@link AbstractPart} instances in a 
 * diff-based UI component. It leverages {@link JXTitledPanel} to provide a
 * styled header with part metadata and pruning controls, and a content area 
 * that dynamically renders the part's specific content.
 *
 * @author anahata
 * @param <T> The concrete type of AbstractPart that this panel renders.
 */
@Slf4j
@Getter
public abstract class AbstractPartPanel<T extends AbstractPart> extends CollapsibleTitledPanel {

    /** The parent agi panel. */
    protected final AgiPanel agiPanel;
    /** The part to be rendered. */
    protected final T part;
    /** The agi configuration. */
    protected final SwingAgiConfig agiConfig;

    /** Toggle button for pinning control. */
    private final JToggleButton pinButton;
    /** Toggle button for pruning control. */
    private final JToggleButton pruneButton;
    
    /** Button to copy the part content to the clipboard. */
    private final JButton copyButton;
    /** Button to remove the part from the message. */
    private final JButton removeButton;
    /** Label to display the remaining depth for this part. */
    private final JLabel remainingDepthLabel;

    /** Container for the part's specific content ("the beef"). */
    private final JXPanel centralContainer;
    /** Container for part-level metadata and actions. */
    protected final JPanel footerContainer;
    /** Container for header actions on the right. */
    protected final JPanel rightButtonPanel;

    /**
     * Clickable hyperlink displaying the off-heap thought signature size and
     * SHA-256 fingerprint, streaming a bounded preview from disk strictly on
     * demand.
     */
    private CodeHyperlink thoughtSignatureLink;

    /** Flag to force the panel and its content to be visible and expanded regardless of state. */
    private boolean forceExpanded = false;

    /**
     * Tracks whether {@link #renderContent()} and {@link #renderFooterInternal()} were deferred while this part panel was collapsed or hidden, so heavy UI components (such as 250K-token
     * {@code RSyntaxTextArea} views) are populated strictly on demand when
     * expanded.
     */
    private boolean contentDirty = true;

    /**
     * Sets the forceExpanded flag, if true, the part will be expanded
     * regardless of the expanded attribute of the AbstractPart.
     *
     * @param forceExpanded the new value
     */
    public void setForceExpanded(boolean forceExpanded) {
        this.forceExpanded = forceExpanded;
        updateContentVisibility();
        updateVisibility();
        if (contentDirty && isContentVisible()) {
            render();
        }
    }

    /**
     * Constructs a new AbstractPartPanel.
     *
     * @param agiPanel The parent agi panel.
     * @param part The part to be rendered.
     */
    public AbstractPartPanel(@NonNull AgiPanel agiPanel, @NonNull T part) {
        this.agiPanel = agiPanel;
        this.part = part;
        this.agiConfig = agiPanel.getAgiConfig();
        UITheme theme = agiConfig.getTheme();

        // 1. Configure JXTitledPanel Header (Faint and Role-Neutral)
        setTitleForeground(theme.getPartHeaderFg());
        setTitleFont(new Font("SansSerif", Font.PLAIN, 11));

        // 2. Initialize Header Buttons and Labels
        this.pinButton = agiConfig.createSquareToggleButton(ActionIconKey.PIN, 14, "Pin Part (Keep in context indefinitely)", false);
        this.pinButton.addActionListener(e -> {
            part.setPruningState(pinButton.isSelected() ? PruningState.PINNED : PruningState.AUTO);
        });

        this.pruneButton = new JToggleButton();
        agiConfig.forceSquare(this.pruneButton, 14);
        this.pruneButton.addActionListener(e -> {
            part.setPruningState(pruneButton.isSelected() ? PruningState.PRUNED : PruningState.AUTO);
        });

        this.copyButton = agiConfig.createSquareButton(ActionIconKey.COPY, 14, "Copy Part Content");
        this.copyButton.addActionListener(e -> copyToClipboard());

        this.removeButton = agiConfig.createSquareButton(ActionIconKey.DELETE, 14, "Remove Part");
        this.removeButton.addActionListener(e -> part.remove());
        
        this.remainingDepthLabel = new JLabel();
        this.remainingDepthLabel.setFont(new Font("SansSerif", Font.ITALIC, 10));
        this.remainingDepthLabel.setForeground(theme.getMutedFg());

        // Copy button on the left
        setLeftDecoration(copyButton);

        // Actions panel on the right
        this.rightButtonPanel = new JPanel(new FlowLayout(FlowLayout.RIGHT, 4, 0));
        this.rightButtonPanel.setOpaque(false);
        this.rightButtonPanel.add(remainingDepthLabel);
        this.rightButtonPanel.add(pruneButton);
        this.rightButtonPanel.add(pinButton);
        this.rightButtonPanel.add(removeButton);
        setRightDecoration(rightButtonPanel);

        // 3. Setup Content Layout
        JXPanel mainContainer = (JXPanel) getContentContainer();
        mainContainer.setLayout(new BorderLayout());
        mainContainer.setOpaque(false); 
        mainContainer.setBorder(BorderFactory.createEmptyBorder(2, 8, 5, 8));

        this.centralContainer = new JXPanel();
        this.centralContainer.setLayout(new BoxLayout(this.centralContainer, BoxLayout.Y_AXIS));
        this.centralContainer.setOpaque(false);
        mainContainer.add(this.centralContainer, BorderLayout.CENTER);

        this.footerContainer = new JPanel();
        this.footerContainer.setLayout(new BoxLayout(this.footerContainer, BoxLayout.Y_AXIS));
        this.footerContainer.setOpaque(false);
        mainContainer.add(this.footerContainer, BorderLayout.SOUTH);

        setBorder(BorderFactory.createCompoundBorder(
                BorderFactory.createEmptyBorder(0, 0, 6, 0),
                BorderFactory.createLineBorder(theme.getPartBorder(), 1, true)
        ));

        // 4. Expand/Collapse Logic on Header Click is now handled by CollapsibleTitledPanel

        // Declarative, thread-safe binding to all part properties
        new EdtPropertyChangeListener(this, part, null, evt -> render());
        // Global listener for "show pruned" toggle to refresh visibility of the panel.
        new EdtPropertyChangeListener(this, agiConfig, "showPruned", evt -> render());
    }

    /**
     * Copies the part's content to the system clipboard.
     * Subclasses can override this to provide specialized copy behavior.
     */
    protected void copyToClipboard() {
        SwingUtils.copyToClipboard(part.asText());
    }

    /**
     * {@inheritDoc}
     * <p>Toggles the expanded state of the part.</p>
     */
    @Override
    protected void toggleExpanded() {
        part.setExpanded(!part.isExpanded());
        // The property change listener will trigger render()
    }

    /**
     * {@inheritDoc}
     * <p>Overridden to dynamically update background colors and gradients when the Look and Feel changes.</p>
     */
    @Override
    public void updateUI() {
        super.updateUI();
        if (agiConfig != null) {
            updateBackgroundColors();
            setBorder(BorderFactory.createCompoundBorder(
                    BorderFactory.createEmptyBorder(0, 0, 6, 0),
                    BorderFactory.createLineBorder(agiConfig.getTheme().getPartBorder(), 1, true)
            ));
        }
    }

    /**
     * Called when the component is added to its parent. Performs the initial render.
     */
    @Override
    public void addNotify() {
        super.addNotify();
        render(); // Perform initial render when added to the UI hierarchy
    }

    /**
     * Renders or updates the entire part panel, including its header and content.
     */
    public final void render() {
        updateHeaderInfoText();
        updateHeaderButtons();
        updateRemainingDepthLabel();
        updateBackgroundColors();
        if (isContentVisible()) {
            renderContent();
            renderFooterInternal();
            contentDirty = false;
        } else {
            contentDirty = true;
        }
        updateContentVisibility();
        updateVisibility();
        revalidate();
        repaint();
    }

    /**
     * Refreshes the transient metadata in the header (e.g., remaining depth)
     * without performing a full content re-render. This is called on every
     * turn to ensure mathematical accuracy as the conversation flows.
     */
    public void refreshMetadata() {
        updateRemainingDepthLabel();
        updateHeaderInfoText();
    }

    /**
     * Updates the background colors of the header based on the pruned state.
     */
    protected void updateBackgroundColors() {
        boolean isEffectivelyPruned = part.isEffectivelyPruned();
        
        // Background Gradient via MattePainter (Faint)
        Color startColor;
        Color contentBg;
        if (isEffectivelyPruned) {
            startColor = agiConfig.getTheme().getPrunedPartHeaderStartBg();
            contentBg = agiConfig.getTheme().getPrunedPartContentBg();
        } else {
            startColor = agiConfig.getTheme().getPartHeaderStartBg();
            contentBg = agiConfig.getTheme().getPartContentBg();
        }
        
        MattePainter mp = new MattePainter(new GradientPaint(0, 0, startColor, 1, 0, new Color(0,0,0,0)), true);
        setTitlePainter(mp);
        
        JComponent contentContainer = (JComponent) getContentContainer();
        contentContainer.setOpaque(isEffectivelyPruned);
        contentContainer.setBackground(contentBg);
    }

    /**
     * Updates the visibility of header buttons based on the parent message panel's flags.
     */
    protected void updateHeaderButtons() {
        boolean prune = true;
        boolean remove = true;
        
        AbstractMessagePanel parentMessagePanel = (AbstractMessagePanel) SwingUtilities.getAncestorOfClass(AbstractMessagePanel.class, this);
        if (parentMessagePanel != null) {
            prune = parentMessagePanel.isRenderPruneButtons();
            remove = parentMessagePanel.isRenderRemoveButtons();
        }

        pinButton.setVisible(prune);
        pruneButton.setVisible(prune);
        removeButton.setVisible(remove);
        
        // Sync button selection states with model
        pinButton.setSelected(part.isPinned());
        pruneButton.setSelected(part.isPruned());
        
        // Update Prune Button Icon: 3-Stage Lifecycle
        LeafState state;
        if (part.isPruned()) {
            state = LeafState.DEAD; // Dark Brown
        } else if (part.isEffectivelyPruned()) {
            state = LeafState.WITHERED; // Light Brown
        } else {
            state = LeafState.ACTIVE; // Green
        }
        
        pruneButton.setIcon(new LeafIcon(14, state));
        
        String tooltip;
        if (part.isPruned()) {
            tooltip = "Explicitly Pruned (Dead leaf)";
        } else if (part.isEffectivelyPruned()) {
            tooltip = "Expired/Effectively Pruned (Withered leaf)";
        } else {
            tooltip = "Active Part (Fresh leaf)";
        }
        pruneButton.setToolTipText(tooltip);

    }

    /**
     * Updates the text and visibility of the remaining depth label.
     */
    protected void updateRemainingDepthLabel() {
        int remainingDepth = part.getRemainingDepth();
        if (pruneButton.isVisible() && remainingDepth >= 0 && remainingDepth < Integer.MAX_VALUE) {
            remainingDepthLabel.setText("(" + remainingDepth + ")");
            remainingDepthLabel.setVisible(true);
        } else {
            remainingDepthLabel.setVisible(false);
        }
    }

    /**
     * Updates the text displayed in the header's title.
     */
    protected void updateHeaderInfoText() {
        String rawText = part.asText();
        // Fix: Handle null rawText to avoid "null" string in summary
        String summary = (rawText == null || rawText.isEmpty()) ? "" : TextUtils.formatValue(rawText);
        
        // Strip HTML tags entirely to prevent raw tags from cluttering the header
        summary = summary.replaceAll("<[^>]*>", "");
        // Escape remaining < and > just in case
        summary = summary.replace("<", "&lt;").replace(">", "&gt;");
        
        //log.info("Updating header info text for part: {}", summary);

        StringBuilder sb = new StringBuilder("<html>");
        sb.append(String.format("<span style='color: #888888;'>%s</span>", summary));
        
        // The message reference is now guaranteed to be present by the architectural fix in AbstractMessage.addPart.
        sb.append(" <font color='#999999' size='2'>- ").append(TimeUtils.formatSmartTimestamp(Instant.ofEpochMilli(part.getMessage().getTimestamp()))).append("</font>");
        sb.append(String.format(" <font color='#888888'><b>[%,d]</b></font>", part.getTokenCount()));
        sb.append("</html>");
        
        String newTitle = sb.toString();
        if (!newTitle.equals(getTitle())) {
            setTitle(newTitle);
        }
    }

    /**
     * Internal method to set up and render the footer container, including the
     * thought signature if present.
     */
    private void renderFooterInternal() {
        if (part instanceof ThoughtSignature ts && ts.hasThoughtSignature()) {
            String summary = ts.getThoughtSignatureSummary();
            if (thoughtSignatureLink == null) {
                thoughtSignatureLink = new CodeHyperlink(
                        agiPanel,
                        "Thought Signature: " + summary,
                        () -> "Thought Signature (Part #" + part.getSequentialId() + ")",
                        ts::readThoughtSignaturePreview,
                        "text"
                );
                thoughtSignatureLink.setFont(new Font("SansSerif", Font.PLAIN, 10));
                thoughtSignatureLink.setBorder(BorderFactory.createEmptyBorder(2, 0, 2, 0));
                footerContainer.add(thoughtSignatureLink);
            } else {
                thoughtSignatureLink.setText("<html><u>Thought Signature: " + summary + "</u></html>");
            }
            thoughtSignatureLink.setVisible(true);
        } else if (thoughtSignatureLink != null) {
            thoughtSignatureLink.setVisible(false);
        }

        renderFooter();
    }

    /**
     * Template method for subclasses to add components to the part footer.
     * Subclasses should use the {@code footerContainer} field directly.
     */
    protected void renderFooter() {
        // Default implementation does nothing
    }

    /**
     * Template method for subclasses to render their specific content.
     * Subclasses should use the {@code centralContainer} field directly.
     */
    protected abstract void renderContent();

    /**
     * Returns whether this part panel's content body should currently be visible and materialized.
     * @return {@code true} if the content container is expanded and visible;
     * {@code false} when collapsed or hidden as pruned.
     */
    public boolean isContentVisible() {
        boolean isEffectivelyPruned = part.isEffectivelyPruned();
        return forceExpanded || ((!isEffectivelyPruned || agiConfig.isShowPruned()) && part.isExpanded());
    }

    /**
     * Updates the visibility of the content container based on the part's
     * pruned state.
     */
    protected void updateContentVisibility() {
        getContentContainer().setVisible(isContentVisible());
    }

    /**
     * Updates the visibility of the entire part panel based on the global
     * configuration. If the part is effectively pruned and 'showPruned' is false, the entire component
     * (including the header) is hidden from view.
     */
    protected void updateVisibility() {
        boolean isEffectivelyPruned = part.isEffectivelyPruned();
        setVisible(forceExpanded || !isEffectivelyPruned || agiConfig.isShowPruned());
    }
}
