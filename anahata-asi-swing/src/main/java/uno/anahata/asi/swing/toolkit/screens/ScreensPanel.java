/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.screens;

import java.awt.AlphaComposite;
import java.awt.BasicStroke;
import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Cursor;
import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.Font;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.GraphicsDevice;
import java.awt.GraphicsEnvironment;
import java.awt.GridLayout;
import java.awt.Image;
import java.awt.Point;
import java.awt.Rectangle;
import java.awt.RenderingHints;
import java.awt.Window;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.MouseMotionAdapter;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.Callable;
import java.util.function.Consumer;
import java.util.stream.IntStream;
import javax.swing.BorderFactory;
import javax.swing.Box;
import javax.swing.BoxLayout;
import javax.swing.ImageIcon;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JWindow;
import javax.swing.SwingConstants;
import javax.swing.border.EmptyBorder;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.components.DisplayableListCellRenderer;
import uno.anahata.asi.swing.icons.DeleteIcon;
import uno.anahata.asi.swing.icons.RegionSelectionIcon;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingTask;
import uno.anahata.asi.swing.internal.UICapture;
import uno.anahata.asi.swing.toolkit.Screens;

/**
 * Reusable Swing control panel for managing live screen sharing and custom
 * capture regions for the {@link Screens} toolkit.
 * <p>
 * Renders asynchronously captured thumbnails for all available graphics devices
 * and active shared regions, allowing real-time toggling and per-source
 * {@link MediaResolution} overrides.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ScreensPanel extends JPanel {

    /**
     * Standardized preview thumbnail height in pixels.
     */
    private static final int PREVIEW_HEIGHT = 150;

    /**
     * The parent AGI panel.
     */
    private final AgiPanel agiPanel;
    /**
     * The owning AGI session.
     */
    private final Agi agi;
    /**
     * The backing {@link Screens} toolkit instance.
     */
    private final Screens screensToolkit;

    /**
     * Container for monitor preview cards.
     */
    private JPanel monitorsContainer;
    /**
     * Vertical list container for active shared region cards.
     */
    private JPanel regionsListPanel;
    /**
     * Cached monitor preview thumbnails indexed by physical device index.
     */
    private final Map<Integer, Image> monitorThumbnails = new HashMap<>();

    /**
     * Constructs a new {@code ScreensPanel} bound to the given toolkit and session panel.
     *
     * @param screensToolkit The {@link Screens} toolkit instance.
     * @param agiPanel The active parent {@link AgiPanel}.
     */
    public ScreensPanel(Screens screensToolkit, AgiPanel agiPanel) {
        this.screensToolkit = screensToolkit;
        this.agiPanel = agiPanel;
        this.agi = agiPanel.getAgi();
        setLayout(new BorderLayout(10, 10));
        setBorder(new EmptyBorder(8, 8, 8, 8));
        initComponents();
    }

    /**
     * Builds the monitor grid, region list, toolbar, and reactive listeners.
     */
    private void initComponents() {
        monitorsContainer = new JPanel(new FlowLayout(FlowLayout.LEFT, 20, 20));
        monitorsContainer.setBorder(BorderFactory.createTitledBorder("Available Monitors (Hardware Captures)"));

        regionsListPanel = new JPanel();
        regionsListPanel.setLayout(new BoxLayout(regionsListPanel, BoxLayout.Y_AXIS));
        JScrollPane regionsScroll = new JScrollPane(regionsListPanel);
        regionsScroll.setBorder(BorderFactory.createTitledBorder("Active Shared Regions"));

        JButton addRegionBtn = new JButton("Select New Region to Share", new RegionSelectionIcon(18));
        addRegionBtn.addActionListener(e -> startRegionSelection());

        JButton refreshBtn = new JButton("Refresh Previews");
        refreshBtn.addActionListener(e -> {
            refreshMonitors();
            refreshRegionsList();
        });

        JPanel toolbar = new JPanel(new FlowLayout(FlowLayout.LEFT));
        toolbar.add(addRegionBtn);
        toolbar.add(refreshBtn);

        JPanel centerPanel = new JPanel(new BorderLayout());
        centerPanel.add(toolbar, BorderLayout.NORTH);
        centerPanel.add(regionsScroll, BorderLayout.CENTER);

        add(new JScrollPane(monitorsContainer), BorderLayout.NORTH);
        add(centerPanel, BorderLayout.CENTER);

        new EdtPropertyChangeListener(monitorsContainer, agi.getRequestConfig(), "mediaResolution", evt -> {
            monitorsContainer.repaint();
            regionsListPanel.repaint();
        });

        new EdtPropertyChangeListener(this, screensToolkit, "sharingChanged", evt -> {
            monitorsContainer.repaint();
            refreshRegionsList();
        });

        refreshMonitors();
        refreshRegionsList();
    }

    /**
     * Enumerates available physical monitors and asynchronously captures preview thumbnails.
     */
    private void refreshMonitors() {
        monitorsContainer.removeAll();
        GraphicsEnvironment ge = GraphicsEnvironment.getLocalGraphicsEnvironment();
        GraphicsDevice[] rawDevices = ge.getScreenDevices();

        List<Integer> sortedIndices = IntStream.range(0, rawDevices.length)
                .boxed()
                .sorted(Comparator.comparingInt(i -> rawDevices[i].getDefaultConfiguration().getBounds().x))
                .toList();

        for (int idx : sortedIndices) {
            GraphicsDevice gd = rawDevices[idx];
            Rectangle bounds = gd.getDefaultConfiguration().getBounds();

            int thumbW = (int) (PREVIEW_HEIGHT * ((float) bounds.width / bounds.height));
            JPanel monitorPanel = new JPanel(new BorderLayout(5, 5));
            monitorPanel.setPreferredSize(new Dimension(thumbW + 30, PREVIEW_HEIGHT + 105));

            JPanel screenShape = new JPanel() {
                /**
                 * {@inheritDoc}
                 * <p>
                 * Renders the stylized monitor bezel, captured thumbnail, stand, and
                 * active sharing highlight border.
                 * </p>
                 */
                @Override
                protected void paintComponent(Graphics g) {
                    super.paintComponent(g);
                    Graphics2D g2 = (Graphics2D) g.create();
                    g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);

                    boolean isShared = screensToolkit.getSharedDeviceIndexes().contains(idx);

                    g2.setColor(isShared ? new Color(50, 200, 120) : Color.DARK_GRAY);
                    g2.fillRoundRect(5, 5, getWidth() - 10, getHeight() - 25, 12, 12);

                    g2.setColor(Color.BLACK);
                    int sx = 10;
                    int sy = 10;
                    int sw = getWidth() - 20;
                    int sh = getHeight() - 35;
                    g2.fillRect(sx, sy, sw, sh);

                    Image thumb = monitorThumbnails.get(idx);
                    if (thumb != null) {
                        g2.drawImage(thumb, sx, sy, sw, sh, null);
                    } else {
                        g2.setColor(Color.WHITE);
                        g2.drawString("Loading...", sx + 10, sy + 25);
                    }

                    g2.setColor(Color.GRAY);
                    g2.fillRect(getWidth() / 2 - 15, getHeight() - 25, 30, 15);
                    g2.fillRect(getWidth() / 2 - 40, getHeight() - 10, 80, 5);

                    if (isShared) {
                        g2.setColor(new Color(50, 200, 120, 180));
                        g2.setStroke(new BasicStroke(4));
                        g2.drawRoundRect(2, 2, getWidth() - 4, getHeight() - 22, 14, 14);
                    }
                    g2.dispose();
                }
            };

            boolean currentlyShared = screensToolkit.isDeviceShared(idx);
            JCheckBox shareCheck = new JCheckBox("Share Screen " + idx, currentlyShared);

            JComboBox<MediaResolution> resCombo = createResolutionCombo();
            Screens.SharedDevice dev = screensToolkit.getSharedDevice(idx);
            resCombo.setSelectedItem(dev != null ? dev.getMediaResolution() : null);
            resCombo.addActionListener(e -> {
                Screens.SharedDevice d = screensToolkit.getSharedDevice(idx);
                if (d != null) {
                    d.setMediaResolution((MediaResolution) resCombo.getSelectedItem());
                }
            });

            shareCheck.addActionListener(e -> {
                screensToolkit.toggleDeviceSharing(idx, (MediaResolution) resCombo.getSelectedItem());
                monitorPanel.repaint();
            });

            JLabel resLabel = new JLabel(bounds.width + "x" + bounds.height + " [" + gd.getIDstring() + "]", SwingConstants.CENTER);
            resLabel.setFont(resLabel.getFont().deriveFont(10f));

            JPanel bottomControl = new JPanel(new GridLayout(2, 1, 0, 3));
            bottomControl.setOpaque(false);
            bottomControl.add(shareCheck);
            bottomControl.add(resCombo);

            monitorPanel.add(screenShape, BorderLayout.CENTER);
            monitorPanel.add(bottomControl, BorderLayout.SOUTH);
            monitorPanel.add(resLabel, BorderLayout.NORTH);

            screenShape.addMouseListener(new MouseAdapter() {
                /**
                 * {@inheritDoc}
                 * <p>
                 * Clicking the monitor preview toggles sharing via the checkbox.
                 * </p>
                 */
                @Override
                public void mouseClicked(MouseEvent e) {
                    shareCheck.doClick();
                }
            });

            monitorsContainer.add(monitorPanel);

            executeCaptureTask("Capture Screen " + idx, () -> UICapture.getSafeScreenCapture(gd), img -> {
                float aspectRatio = (float) bounds.width / bounds.height;
                int w = (int) (PREVIEW_HEIGHT * aspectRatio);
                Image thumb = img.getScaledInstance(w, PREVIEW_HEIGHT, Image.SCALE_SMOOTH);
                monitorThumbnails.put(idx, thumb);
                screenShape.repaint();
            });
        }

        monitorsContainer.revalidate();
        monitorsContainer.repaint();
    }

    /**
     * Rebuilds the active shared regions list and asynchronously captures each region's thumbnail.
     */
    private void refreshRegionsList() {
        regionsListPanel.removeAll();

        for (Screens.SharedRegion region : screensToolkit.getSharedRegions()) {
            JPanel item = new JPanel(new FlowLayout(FlowLayout.LEFT, 15, 5));
            item.setMaximumSize(new Dimension(900, 100));
            item.setBorder(BorderFactory.createCompoundBorder(
                    new EmptyBorder(5, 5, 5, 5),
                    BorderFactory.createLineBorder(Color.LIGHT_GRAY)
            ));

            JLabel thumbLabel = new JLabel("Loading...");
            thumbLabel.setPreferredSize(new Dimension(140, 80));
            thumbLabel.setHorizontalAlignment(SwingConstants.CENTER);
            thumbLabel.setBorder(BorderFactory.createLineBorder(Color.BLACK));

            JPanel infoPanel = new JPanel(new GridLayout(3, 1, 0, 2));

            JPanel topRow = new JPanel(new BorderLayout(8, 0));
            topRow.setOpaque(false);
            JLabel nameLabel = new JLabel(region.getName());
            nameLabel.setFont(nameLabel.getFont().deriveFont(Font.BOLD));
            topRow.add(nameLabel, BorderLayout.CENTER);

            JButton delBtn = new JButton(new DeleteIcon(18));
            delBtn.setToolTipText("Stop sharing this region");
            delBtn.setBorderPainted(false);
            delBtn.setContentAreaFilled(false);
            delBtn.setFocusPainted(false);
            delBtn.addActionListener(e -> screensToolkit.stopSharingRegion(region.getId()));
            topRow.add(delBtn, BorderLayout.EAST);
            infoPanel.add(topRow);

            JLabel boundsLabel = new JLabel(String.format("[%d, %d] %dx%d",
                    region.getBounds().x, region.getBounds().y,
                    region.getBounds().width, region.getBounds().height));
            boundsLabel.setFont(boundsLabel.getFont().deriveFont(11f));
            boundsLabel.setForeground(Color.GRAY);
            infoPanel.add(boundsLabel);

            JComboBox<MediaResolution> regionResCombo = createResolutionCombo();
            regionResCombo.setSelectedItem(region.getMediaResolution());
            regionResCombo.addActionListener(e -> region.setMediaResolution((MediaResolution) regionResCombo.getSelectedItem()));
            infoPanel.add(regionResCombo);

            item.add(thumbLabel);
            item.add(infoPanel);

            regionsListPanel.add(item);
            regionsListPanel.add(Box.createVerticalStrut(5));

            executeCaptureTask("Capture Region " + region.getId(), () -> UICapture.getSafeScreenCapture(region.getBounds()), img -> {
                Image regThumb = img.getScaledInstance(140, 80, Image.SCALE_SMOOTH);
                thumbLabel.setText("");
                thumbLabel.setIcon(new ImageIcon(regThumb));
                item.revalidate();
            });
        }

        regionsListPanel.revalidate();
        regionsListPanel.repaint();
    }

    /**
     * Builds a {@link MediaResolution} dropdown with an inheriting session-default entry.
     *
     * @return The configured combo box.
     */
    private JComboBox<MediaResolution> createResolutionCombo() {
        List<MediaResolution> resList = new ArrayList<>();
        resList.add(null);
        resList.addAll(Arrays.asList(MediaResolution.values()));
        JComboBox<MediaResolution> combo = new JComboBox<>(resList.toArray(MediaResolution[]::new));
        combo.setRenderer(new DisplayableListCellRenderer(() -> {
            MediaResolution def = agi.getRequestConfig().getMediaResolution();
            return "Agi default (" + (def != null ? def.getDisplayValue() : "Unspecified") + ")";
        }));
        return combo;
    }

    /**
     * Launches a transparent full-desktop overlay allowing the user to drag-select a shared region.
     */
    private void startRegionSelection() {
        Window selectionWindow = new JWindow();
        selectionWindow.setBackground(new Color(0, 0, 0, 1));

        Rectangle allScreens = new Rectangle();
        for (GraphicsDevice gd : GraphicsEnvironment.getLocalGraphicsEnvironment().getScreenDevices()) {
            allScreens = allScreens.union(gd.getDefaultConfiguration().getBounds());
        }
        selectionWindow.setBounds(allScreens);

        SelectionPanel selectionPanel = new SelectionPanel(allScreens, rect -> {
            selectionWindow.dispose();
            if (rect != null && rect.width > 20 && rect.height > 20) {
                screensToolkit.startSharingRegion(rect.x, rect.y, rect.width, rect.height, null, null);
            }
        });
        selectionWindow.add(selectionPanel);
        selectionWindow.setVisible(true);
        selectionWindow.setAlwaysOnTop(true);
    }

    /**
     * Executes a hardware screen capture on a background thread via {@link SwingTask}.
     *
     * @param <T> The result type of the capture task.
     * @param name Human-readable task label.
     * @param backgroundLogic Capture callable executed off the EDT.
     * @param onDone Completion callback executed on the EDT.
     */
    private <T> void executeCaptureTask(String name, Callable<T> backgroundLogic, Consumer<T> onDone) {
        SwingTask<T> task = new SwingTask<>(agiPanel, name, backgroundLogic, onDone, null, true);
        task.start();
    }

    /**
     * Translucent full-desktop drag overlay for interactively selecting a screen region.
     */
    private static class SelectionPanel extends JPanel {

        /**
         * Starting point of the active drag selection.
         */
        private Point start;
        /**
         * Current selected bounding rectangle relative to the overlay window.
         */
        private Rectangle currentRect;
        /**
         * Combined bounding box across all connected displays.
         */
        private final Rectangle totalBounds;
        /**
         * Callback invoked with the selected rectangle when dragging completes.
         */
        private final Consumer<Rectangle> onSelected;

        /**
         * Creates a new selection overlay covering {@code totalBounds}.
         *
         * @param totalBounds Combined desktop bounds.
         * @param onSelected Callback receiving the completed selection rectangle.
         */
        public SelectionPanel(Rectangle totalBounds, Consumer<Rectangle> onSelected) {
            this.totalBounds = totalBounds;
            this.onSelected = onSelected;
            setOpaque(false);
            setCursor(Cursor.getPredefinedCursor(Cursor.CROSSHAIR_CURSOR));

            addMouseListener(new MouseAdapter() {
                /**
                 * {@inheritDoc}
                 * <p>
                 * Records the anchor point where the user pressed the mouse button.
                 * </p>
                 */
                @Override
                public void mousePressed(MouseEvent e) {
                    start = e.getPoint();
                }

                /**
                 * {@inheritDoc}
                 * <p>
                 * Completes selection and invokes the selection callback.
                 * </p>
                 */
                @Override
                public void mouseReleased(MouseEvent e) {
                    onSelected.accept(currentRect);
                }
            });

            addMouseMotionListener(new MouseMotionAdapter() {
                /**
                 * {@inheritDoc}
                 * <p>
                 * Updates the selection rectangle as the user drags.
                 * </p>
                 */
                @Override
                public void mouseDragged(MouseEvent e) {
                    int x = Math.min(start.x, e.getX());
                    int y = Math.min(start.y, e.getY());
                    int w = Math.abs(start.x - e.getX());
                    int h = Math.abs(start.y - e.getY());
                    currentRect = new Rectangle(x, y, w, h);
                    repaint();
                }
            });
        }

        /**
         * {@inheritDoc}
         * <p>
         * Paints the dimmed desktop overlay, clears the active selection rectangle,
         * and draws instructional labels on each monitor.
         * </p>
         */
        @Override
        protected void paintComponent(Graphics g) {
            Graphics2D g2 = (Graphics2D) g.create();
            g2.setColor(new Color(0, 0, 0, 120));
            g2.fillRect(0, 0, getWidth(), getHeight());

            if (currentRect != null) {
                g2.setComposite(AlphaComposite.Clear);
                g2.fillRect(currentRect.x, currentRect.y, currentRect.width, currentRect.height);
                g2.setComposite(AlphaComposite.SrcOver);
                g2.setColor(Color.RED);
                g2.setStroke(new BasicStroke(2));
                g2.draw(currentRect);
            }

            g2.setColor(Color.WHITE);
            g2.setFont(new Font("SansSerif", Font.BOLD, 32));
            for (GraphicsDevice gd : GraphicsEnvironment.getLocalGraphicsEnvironment().getScreenDevices()) {
                Rectangle b = gd.getDefaultConfiguration().getBounds();
                int lx = b.x - totalBounds.x;
                int ly = b.y - totalBounds.y;
                g2.drawString("Drag to select area...", lx + 100, ly + 100);
            }
            g2.dispose();
        }
    }
}
