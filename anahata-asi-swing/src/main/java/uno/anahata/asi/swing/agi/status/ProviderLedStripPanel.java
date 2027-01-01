/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.status;

import java.awt.Color;
import java.awt.Cursor;
import java.awt.Dimension;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.beans.PropertyChangeListener;
import java.text.NumberFormat;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JComponent;
import javax.swing.JFrame;
import javax.swing.SwingUtilities;
import javax.swing.ToolTipManager;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextProviderExecution;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.context.ContextProviderUiRegistry;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingUtils;

/**
 * Compact horizontal LED telemetry strip visualizing per-{@link ContextProviderExecution}
 * lifecycle states across both standard turn assembly ({@code AWAKENING_KUNDALINI}) and
 * continuous full-duplex {@code LIVE_STREAMING} rounds.
 * <p>
 * Renders each tracked provider as a thin, tall anti-aliased LED bar using a single
 * lightweight custom-painted component to eliminate layout thrashing during rapid
 * streaming updates. Hovering any LED displays provider name, status, duration,
 * token count, change indicator, and failure reason when applicable.
 * </p>
 *
 * @author anahata
 */
public class ProviderLedStripPanel extends JComponent {

    /** Formatter for token counts in LED hover tooltips. */
    private static final NumberFormat NUMBER_FORMAT = NumberFormat.getInstance();
    /** Fixed preferred height for the LED strip in pixels. */
    private static final int STRIP_HEIGHT = 16;
    /** Maximum rendered width of a single LED bar so small batches stay sleek. */
    private static final int MAX_LED_WIDTH = 10;
    /**
     * Minimum rendered width of a single LED bar in pixels before proportional compression kicks in.
     */
    private static final int MIN_LED_WIDTH = 1;
    /** Horizontal gap in pixels between adjacent LED bars. */
    private static final int LED_GAP = 2;
    /** Vertical inset above and below each LED bar in pixels. */
    private static final int VERTICAL_PADDING = 2;

    /** Neutral slate color for providers awaiting execution. */
    private static final Color COLOR_PENDING = new Color(138, 145, 158);
    /** Bright amber color for actively executing providers. */
    private static final Color COLOR_RUNNING = new Color(245, 180, 35);
    /** Electric blue color for providers actively transmitting over WebSocket. */
    private static final Color COLOR_TRANSMITTING = new Color(45, 165, 255);
    /** Emerald green color for completed providers with unchanged content. */
    private static final Color COLOR_COMPLETED = new Color(46, 184, 102);
    /** Vivid lime-green color for completed providers whose content changed. */
    private static final Color COLOR_COMPLETED_CHANGED = new Color(92, 224, 130);
    /**
     * Alert red color for providers that failed during generation or
     * transmission.
     */
    private static final Color COLOR_FAILED = new Color(235, 72, 72);
    /** Subtle dark background color for the empty strip groove. */
    private static final Color COLOR_TRACK_BG = new Color(60, 63, 68, 70);

    /** The parent AGI panel owning this status strip. */
    private final AgiPanel agiPanel;
    /** The active AGI session currently monitored. */
    private Agi agi;
    /** Snapshot of tracked executions displayed in this strip (EDT-confined). */
    private List<ContextProviderExecution> executions = new ArrayList<>();
    /** Listener bound to {@code ContextManager.activeExecutions} property changes. */
    private EdtPropertyChangeListener activeExecutionsListener;
    /** Shared EDT-marshaling listener attached to each tracked execution's status property. */
    private final PropertyChangeListener executionStatusListener;

    /**
     * Constructs a new ProviderLedStripPanel bound to the specified {@link AgiPanel}.
     *
     * @param agiPanel The parent AGI panel.
     */
    public ProviderLedStripPanel(AgiPanel agiPanel) {
        this.agiPanel = agiPanel;
        this.agi = agiPanel.getAgi();
        this.executionStatusListener = evt -> SwingUtils.runInEDT(this::repaint);

        setAlignmentX(LEFT_ALIGNMENT);
        setOpaque(false);
        setPreferredSize(new Dimension(200, STRIP_HEIGHT));
        setMinimumSize(new Dimension(60, STRIP_HEIGHT));
        setMaximumSize(new Dimension(Integer.MAX_VALUE, STRIP_HEIGHT));
        ToolTipManager.sharedInstance().registerComponent(this);
        installMouseInteractions();

        bindToCurrentAgi();
    }

    /**
     * Installs hover cursor feedback and left-click inspection opening the clicked provider's UI
     * inside a dedicated {@link JFrame} carrying the provider's icon.
     */
    private void installMouseInteractions() {
        MouseAdapter mouseAdapter = new MouseAdapter() {
            @Override
            public void mouseMoved(MouseEvent e) {
                int index = findLedIndexAt(e.getX());
                setCursor(index >= 0
                        ? Cursor.getPredefinedCursor(Cursor.HAND_CURSOR)
                        : Cursor.getDefaultCursor());
            }

            @Override
            public void mouseExited(MouseEvent e) {
                setCursor(Cursor.getDefaultCursor());
            }

            @Override
            public void mouseClicked(MouseEvent e) {
                if (SwingUtilities.isLeftMouseButton(e)) {
                    int index = findLedIndexAt(e.getX());
                    if (index >= 0 && index < executions.size()) {
                        ContextProviderUiRegistry.getInstance().openInFrame(executions.get(index).getProvider(), agiPanel);
                    }
                }
            }
        };
        addMouseListener(mouseAdapter);
        addMouseMotionListener(mouseAdapter);
    }

    /**
     * Rebinds this strip to the current {@link Agi} instance after a session
     * reload or swap.
     */
    public void reload() {
        unbindExecutionListeners();
        if (activeExecutionsListener != null) {
            activeExecutionsListener.unbind();
        }
        this.agi = agiPanel.getAgi();
        bindToCurrentAgi();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Re-subscribes to individual execution status updates and synchronizes the
     * displayed snapshot whenever the strip enters a displayable Swing
     * hierarchy.
     * </p>
     */
    @Override
    public void addNotify() {
        super.addNotify();
        syncExecutions();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Detaches per-execution status listeners when removed from the UI
     * hierarchy to prevent retaining references to completed execution objects.
     * </p>
     */
    @Override
    public void removeNotify() {
        unbindExecutionListeners();
        super.removeNotify();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Computes a dynamic HTML tooltip for the LED bar located beneath the mouse pointer,
     * exposing provider identity, execution status, duration, token count, and any error.
     * </p>
     */
    @Override
    public String getToolTipText(MouseEvent event) {
        int index = findLedIndexAt(event.getX());
        if (index < 0 || index >= executions.size()) {
            return null;
        }
        ContextProviderExecution exec = executions.get(index);
        StringBuilder sb = new StringBuilder("<html><b>")
                .append(escapeHtml(exec.getProviderName()))
                .append("</b><br/>Status: ").append(exec.getStatus().name())
                .append("<br/>Duration: ").append(exec.getDurationMillis()).append(" ms")
                .append("<br/>Tokens: ").append(NUMBER_FORMAT.format(exec.getTokenCount()));
        if (exec.getStatus() == ContextProviderExecution.Status.COMPLETED && exec.isContentChanged()) {
            sb.append("<br/>Content: Changed");
        }
        if (exec.getStatus() == ContextProviderExecution.Status.FAILED && exec.getErrorMessage() != null) {
            sb.append("<br/>Error: ").append(escapeHtml(exec.getErrorMessage()));
        }
        sb.append("<br/><i>Click to inspect</i></html>");
        return sb.toString();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Paints the strip groove and each tracked {@link ContextProviderExecution} as a crisp,
     * thin vertical rounded LED bar colored according to its current lifecycle state.
     * </p>
     */
    @Override
    protected void paintComponent(Graphics g) {
        super.paintComponent(g);
        if (executions.isEmpty()) {
            return;
        }

        Graphics2D g2d = (Graphics2D) g.create();
        try {
            g2d.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);

            int width = getWidth();
            int height = getHeight();
            int usable = Math.max(1, width - 4);
            int ledHeight = Math.max(4, height - (VERTICAL_PADDING * 2));
            int count = executions.size();

            if (count > usable) {
                // Ultra-dense mode (more providers than pixels): compress proportionally across the full bar
                g2d.setColor(COLOR_TRACK_BG);
                g2d.fillRoundRect(0, 0, width, height, 4, 4);
                double step = (double) usable / count;
                for (int i = 0; i < count; i++) {
                    int x1 = 2 + (int) Math.floor(i * step);
                    int x2 = 2 + (int) Math.floor((i + 1) * step);
                    int w = Math.max(1, x2 - x1);
                    g2d.setColor(resolveLedColor(executions.get(i)));
                    g2d.fillRect(x1, VERTICAL_PADDING, w, ledHeight);
                }
            } else {
                int gap = computeLedGap(width, count);
                int ledWidth = computeLedWidth(width, count, gap);
                int totalWidth = (count * ledWidth) + (Math.max(0, count - 1) * gap);

                g2d.setColor(COLOR_TRACK_BG);
                g2d.fillRoundRect(0, 0, Math.min(width, totalWidth + 4), height, 4, 4);

                int x = 2;
                int arc = ledWidth >= 3 ? 2 : 0;
                for (ContextProviderExecution exec : executions) {
                    g2d.setColor(resolveLedColor(exec));
                    if (arc > 0) {
                        g2d.fillRoundRect(x, VERTICAL_PADDING, ledWidth, ledHeight, arc, arc);
                    } else {
                        g2d.fillRect(x, VERTICAL_PADDING, ledWidth, ledHeight);
                    }
                    x += ledWidth + gap;
                }
            }
        } finally {
            g2d.dispose();
        }
    }

    /**
     * Establishes the {@code activeExecutions} listener on the active
     * {@link Agi}'s {@code ContextManager} and populates the initial execution
     * snapshot.
     */
    private void bindToCurrentAgi() {
        this.activeExecutionsListener = new EdtPropertyChangeListener(
                this,
                agi.getContextManager(),
                "activeExecutions",
                evt -> syncExecutions()
        );
        syncExecutions();
    }

    /**
     * Refreshes the local execution snapshot from {@code ContextManager},
     * rebinds status listeners cleanly, updates visibility, and triggers a
     * repaint.
     */
    private void syncExecutions() {
        unbindExecutionListeners();
        List<ContextProviderExecution> current = new ArrayList<>(agi.getContextManager().getActiveExecutions());
        this.executions = current;
        if (isDisplayable()) {
            for (ContextProviderExecution exec : executions) {
                exec.getPropertyChangeSupport().addPropertyChangeListener("status", executionStatusListener);
            }
        }
        setVisible(!executions.isEmpty());
        revalidate();
        repaint();
    }

    /**
     * Removes the shared status listener from all currently tracked executions.
     */
    private void unbindExecutionListeners() {
        for (ContextProviderExecution exec : executions) {
            exec.getPropertyChangeSupport().removePropertyChangeListener("status", executionStatusListener);
        }
    }

    /**
     * Computes the adaptive horizontal gap between adjacent LED bars, collapsing cleanly from {@code 2px} to {@code 1px} to {@code 0px} as provider density increases.
     * @param count The number of tracked executions.
     * @param availableWidth The component width in pixels.
     * @return The effective gap in pixels between adjacent bars.
     */
    private static int computeLedGap(int availableWidth, int count) {
        if (count <= 1) {
            return 0;
        }
        int usable = Math.max(1, availableWidth - 4);
        if (usable >= (count * 2) + ((count - 1) * LED_GAP)) {
            return LED_GAP;
        }
        if (usable >= count + (count - 1)) {
            return 1;
        }
        return 0;
    }
    /**
     * Computes the pixel width for each LED bar so all tracked providers fit inside the available horizontal space while remaining sleek when few providers are active.
     * @param count The number of tracked executions.
     * @param gap The resolved horizontal gap in pixels between adjacent bars.
     * @param availableWidth The component width in pixels.
     * @return The calculated LED bar width in pixels.
     */
    private static int computeLedWidth(int availableWidth, int count, int gap) {
        int usable = Math.max(1, availableWidth - 4 - (Math.max(0, count - 1) * gap));
        int fitted = count > 0 ? usable / count : MAX_LED_WIDTH;
        return Math.max(MIN_LED_WIDTH, Math.min(MAX_LED_WIDTH, fitted));
    }

    /**
     * Maps a horizontal mouse coordinate to the index of the corresponding LED
     * bar.
     *
     * @param mouseX The mouse X coordinate in component space.
     * @return The 0-based execution index, or {@code -1} if outside any LED
     * bar.
     */
    private int findLedIndexAt(int mouseX) {
        if (executions.isEmpty() || mouseX < 2) {
            return -1;
        }
        int width = getWidth();
        int usable = Math.max(1, width - 4);
        int count = executions.size();
        int relativeX = mouseX - 2;
        if (count > usable) {
            if (relativeX >= usable) {
                return -1;
            }
            int idx = (int) ((relativeX * (long) count) / usable);
            return Math.min(count - 1, Math.max(0, idx));
        }
        int gap = computeLedGap(width, count);
        int ledWidth = computeLedWidth(width, count, gap);
        int stride = ledWidth + gap;
        int index = relativeX / stride;
        int offsetInStride = relativeX % stride;
        if (index < 0 || index >= count || offsetInStride >= ledWidth) {
            return -1;
        }
        return index;
    }

    /**
     * Resolves the display color for an individual provider execution
     * descriptor.
     *
     * @param exec The execution descriptor to classify.
     * @return The corresponding status LED color.
     */
    private static Color resolveLedColor(ContextProviderExecution exec) {
        return switch (exec.getStatus()) {
            case PENDING ->
                COLOR_PENDING;
            case RUNNING ->
                COLOR_RUNNING;
            case TRANSMITTING ->
                COLOR_TRANSMITTING;
            case COMPLETED ->
                exec.isContentChanged() ? COLOR_COMPLETED_CHANGED : COLOR_COMPLETED;
            case FAILED ->
                COLOR_FAILED;
        };
    }

    /**
     * Escapes basic HTML metacharacters for safe rendering inside Swing tooltip
     * labels.
     *
     * @param raw The raw text string.
     * @return The HTML-escaped string.
     */
    private static String escapeHtml(String raw) {
        return raw.replace("&", "&amp;")
                .replace("<", "&lt;")
                .replace(">", "&gt;");
    }
}
