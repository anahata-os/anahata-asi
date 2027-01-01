/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.news;

import java.awt.BorderLayout;
import java.awt.Desktop;
import java.awt.FlowLayout;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.beans.PropertyChangeEvent;
import java.net.URI;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.WeakHashMap;
import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import javax.swing.JTable;
import javax.swing.JTextField;
import javax.swing.ListSelectionModel;
import javax.swing.SwingUtilities;
import javax.swing.table.DefaultTableModel;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.internal.TimeUtils;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.swing.internal.SwingTask;
import uno.anahata.asi.swing.toolkit.render.AbstractToolkitRenderer;
import uno.anahata.asi.yam.tools.news.LiveTvChannel;
import uno.anahata.asi.yam.tools.news.News;
import uno.anahata.asi.yam.tools.news.NewsFeed;
import uno.anahata.asi.yam.tools.news.NewsItem;

/**
 * Decoupled Swing console for the {@link News} toolkit providing searchable headlines,
 * conditional-HTTP feed health diagnostics, OPML import, and free-to-air live TV playback.
 *
 * @author anahata
 */
@Slf4j
public class NewsPanel extends AbstractToolkitRenderer<News> {


    /** Backing table model for cached headlines. */
    private DefaultTableModel headlinesModel;

    /** Table rendering cached headlines. */
    private JTable headlinesTable;

    /** Search input filtering headlines. */
    private JTextField searchField;

    /** Category filter combo box. */
    private JComboBox<String> categoryCombo;

    /** Toggle enabling scheduled background refreshes. */
    private JCheckBox autoRefreshCheck;

    /** Top bar refresh button. */
    private JButton refreshBtn;

    /** Top bar status summary label. */
    private JLabel statusLabel;

    /** Backing table model for configured feeds and HTTP health. */
    private DefaultTableModel feedsModel;

    /** Table displaying feed audit metrics. */
    private JTable feedsTable;

    /** Backing table model for live TV channels. */
    private DefaultTableModel tvModel;

    /**
     * Table displaying free-to-air live TV channels.
     */
    private JTable tvTable;

    /**
     * Shared per-toolkit PiP window registry ensuring multiple open
     * {@link NewsPanel} views never spawn competing Live TV audio/video windows
     * for the same {@link News} toolkit instance.
     */
    private static final Map<News, LiveTvPipWindow> ACTIVE_PIP_WINDOWS = new WeakHashMap<>();
    /**
     * Reentrancy guard while dynamically refreshing {@link #categoryCombo} items from cached feeds and headlines.
     */
    private boolean updatingCategories = false;
    /**
     * Constructs an unbound {@link NewsPanel}.
     */
    public NewsPanel() {
        super();
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void onBind() {
        removeAll();
        setLayout(new BorderLayout(0, 6));
        setBorder(BorderFactory.createEmptyBorder(8, 8, 8, 8));

        // Top toolbar
        JPanel top = new JPanel(new BorderLayout(8, 0));
        JPanel actions = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 0));

        refreshBtn = new JButton("Refresh Feeds");
        refreshBtn.addActionListener(e -> triggerRefreshAsync(false));
        actions.add(refreshBtn);

        autoRefreshCheck = new JCheckBox("Auto-Refresh", anahataToolkit.isAutoRefreshEnabled());
        autoRefreshCheck.addActionListener(e ->
                anahataToolkit.setAutoRefreshEnabled(autoRefreshCheck.isSelected(), anahataToolkit.getRefreshIntervalSeconds()));
        actions.add(autoRefreshCheck);

        statusLabel = new JLabel("Ready");
        top.add(actions, BorderLayout.WEST);
        top.add(statusLabel, BorderLayout.EAST);
        add(top, BorderLayout.NORTH);

        JTabbedPane tabs = new JTabbedPane();
        tabs.addTab("Headlines", buildHeadlinesTab());
        tabs.addTab("Feeds & Audit", buildFeedsTab());
        tabs.addTab("Live TV", buildLiveTvTab());
        add(tabs, BorderLayout.CENTER);

        syncAllTables();
        revalidate();
        repaint();
    }

    /**
     * Builds the searchable Headlines tab.
     *
     * @return Headlines panel.
     */
    private JPanel buildHeadlinesTab() {
        JPanel panel = new JPanel(new BorderLayout(0, 6));
        JPanel filterBar = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 4));
        searchField = new JTextField(22);
        searchField.addActionListener(e -> syncHeadlines());
        categoryCombo = new JComboBox<>(new String[]{"ALL"});
        categoryCombo.addActionListener(e -> {
            if (!updatingCategories) {
                syncHeadlines();
            }
        });
        JButton filterBtn = new JButton("Filter");
        filterBtn.addActionListener(e -> syncHeadlines());

        filterBar.add(new JLabel("Category:"));
        filterBar.add(categoryCombo);
        filterBar.add(new JLabel("Search:"));
        filterBar.add(searchField);
        filterBar.add(filterBtn);
        panel.add(filterBar, BorderLayout.NORTH);

        headlinesModel = new DefaultTableModel(new String[]{"Time", "Cat", "Source", "Headline", "URL"}, 0) {
            @Override
            public boolean isCellEditable(int row, int column) {
                return false;
            }
        };
        headlinesTable = new JTable(headlinesModel);
        headlinesTable.setRowHeight(24);
        headlinesTable.setSelectionMode(ListSelectionModel.SINGLE_SELECTION);
        headlinesTable.removeColumn(headlinesTable.getColumnModel().getColumn(4));
        headlinesTable.getColumnModel().getColumn(0).setPreferredWidth(95);
        headlinesTable.getColumnModel().getColumn(1).setPreferredWidth(75);
        headlinesTable.getColumnModel().getColumn(2).setPreferredWidth(155);
        headlinesTable.getColumnModel().getColumn(3).setPreferredWidth(460);
        headlinesTable.addMouseListener(new MouseAdapter() {
            @Override
            public void mouseClicked(MouseEvent e) {
                if (e.getClickCount() == 2) {
                    int viewRow = headlinesTable.getSelectedRow();
                    if (viewRow >= 0) {
                        int modelRow = headlinesTable.convertRowIndexToModel(viewRow);
                        openUri((String) headlinesModel.getValueAt(modelRow, 4));
                    }
                }
            }
        });
        panel.add(new JScrollPane(headlinesTable), BorderLayout.CENTER);
        return panel;
    }

    /**
     * Builds the Feeds & HTTP Audit tab.
     *
     * @return Feeds management panel.
     */
    private JPanel buildFeedsTab() {
        JPanel panel = new JPanel(new BorderLayout(0, 6));
        feedsModel = new DefaultTableModel(new String[]{"Health", "ID", "Name", "Cat", "On", "HTTP", "ms", "Items", "Error"}, 0) {
            @Override
            public boolean isCellEditable(int row, int column) {
                return false;
            }
        };
        feedsTable = new JTable(feedsModel);
        feedsTable.setRowHeight(23);
        feedsTable.setSelectionMode(ListSelectionModel.SINGLE_SELECTION);
        panel.add(new JScrollPane(feedsTable), BorderLayout.CENTER);

        JPanel bar = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 4));
        JButton addBtn = new JButton("Add Feed...");
        addBtn.addActionListener(e -> promptAddFeed());
        JButton toggleBtn = new JButton("Toggle On/Off");
        toggleBtn.addActionListener(e -> toggleSelectedFeed());
        JButton removeBtn = new JButton("Remove");
        removeBtn.addActionListener(e -> removeSelectedFeed());
        JButton opmlBtn = new JButton("Import OPML...");
        opmlBtn.addActionListener(e -> importOpmlDialog());
        JButton forceBtn = new JButton("Force Refresh");
        forceBtn.addActionListener(e -> triggerRefreshAsync(true));

        bar.add(addBtn);
        bar.add(toggleBtn);
        bar.add(removeBtn);
        bar.add(opmlBtn);
        bar.add(forceBtn);
        panel.add(bar, BorderLayout.SOUTH);
        return panel;
    }

    /**
     * Builds the Live TV tab with JavaFX PiP playback controls.
     *
     * @return Live TV panel.
     */
    private JPanel buildLiveTvTab() {
        JPanel panel = new JPanel(new BorderLayout(0, 6));
        tvModel = new DefaultTableModel(new String[]{"ID", "Channel", "Country", "Lang", "Category", "URL"}, 0) {
            @Override
            public boolean isCellEditable(int row, int column) {
                return false;
            }
        };
        tvTable = new JTable(tvModel);
        tvTable.setRowHeight(24);
        tvTable.setSelectionMode(ListSelectionModel.SINGLE_SELECTION);
        panel.add(new JScrollPane(tvTable), BorderLayout.CENTER);

        JPanel bar = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 4));
        JButton watchBtn = new JButton("Watch PiP");
        watchBtn.addActionListener(e -> {
            int row = tvTable.getSelectedRow();
            if (row >= 0) {
                String id = (String) tvModel.getValueAt(row, 0);
                anahataToolkit.watchLiveTv(id);
            }
        });
        JButton stopBtn = new JButton("Stop TV");
        stopBtn.addActionListener(e -> anahataToolkit.stopLiveTv());
        bar.add(watchBtn);
        bar.add(stopBtn);
        panel.add(bar, BorderLayout.SOUTH);
        return panel;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void propertyChange(PropertyChangeEvent evt) {
        String prop = evt.getPropertyName();
        if ("activeChannelId".equals(prop)) {
            syncPipWindow(anahataToolkit.getActiveChannelId());
        }
        syncAllTables();
    }

    /**
     * Synchronizes all tab models and top-bar status on the EDT.
     */
    private void syncAllTables() {
        if (headlinesModel == null || feedsModel == null || tvModel == null) {
            return;
        }
        autoRefreshCheck.setSelected(anahataToolkit.isAutoRefreshEnabled());
        refreshBtn.setEnabled(!anahataToolkit.isRefreshing());
        statusLabel.setText((anahataToolkit.isRefreshing() ? "Refreshing… | " : "")
                + anahataToolkit.getStore().getFeeds().size() + " feeds | "
                + anahataToolkit.getStore().getItems().size() + " items");
        syncCategoryChoices();
        syncHeadlines();
        syncFeeds();
        syncChannels();
    }

    /**
     * Populates {@link #categoryCombo} dynamically from all distinct categories
     * present in configured feeds and cached items while preserving the user's
     * current selection.
     */
    private void syncCategoryChoices() {
        Set<String> categories = new LinkedHashSet<>();
        categories.add("ALL");
        for (NewsFeed f : anahataToolkit.getStore().getFeeds()) {
            if (f.getCategory() != null && !f.getCategory().isBlank()) {
                categories.add(f.getCategory().toUpperCase());
            }
        }
        for (NewsItem item : anahataToolkit.getStore().getItems()) {
            if (item.getCategory() != null && !item.getCategory().isBlank()) {
                categories.add(item.getCategory().toUpperCase());
            }
        }
        Object current = categoryCombo.getSelectedItem();
        updatingCategories = true;
        try {
            categoryCombo.removeAllItems();
            for (String cat : categories) {
                categoryCombo.addItem(cat);
            }
            if (current != null && categories.contains(current.toString())) {
                categoryCombo.setSelectedItem(current);
            } else {
                categoryCombo.setSelectedIndex(0);
            }
        } finally {
            updatingCategories = false;
        }
    }
    /**
     * Repopulates the headlines table using active category and search filters.
     */
    private void syncHeadlines() {
        String cat = String.valueOf(categoryCombo.getSelectedItem());
        if ("ALL".equalsIgnoreCase(cat)) {
            cat = null;
        }
        String query = searchField.getText();
        List<NewsItem> items = anahataToolkit.getStore().queryItems(cat, query, 150, 0);
        headlinesModel.setRowCount(0);
        for (NewsItem item : items) {
            headlinesModel.addRow(new Object[]{
                TimeUtils.formatCompactTimestamp(item.getPublishedAtEpochMs()),
                item.getCategory(),
                item.getSourceName(),
                item.getTitle(),
                item.getUrl()
            });
        }
    }

    /**
     * Repopulates the feed health and HTTP audit table.
     */
    private void syncFeeds() {
        long now = System.currentTimeMillis();
        feedsModel.setRowCount(0);
        for (NewsFeed f : anahataToolkit.getStore().getFeeds()) {
            feedsModel.addRow(new Object[]{
                    f.getHealthBadge(now),
                    f.getId(),
                    f.getName(),
                    f.getCategory(),
                    f.isEnabled() ? "Yes" : "No",
                    f.getLastHttpStatus() > 0 ? f.getLastHttpStatus() : "-",
                    f.getLastLatencyMs() > 0 ? f.getLastLatencyMs() : "-",
                    f.getLastItemCount(),
                    f.getLastError() != null ? f.getLastError() : ""
            });
        }
    }

    /**
     * Repopulates the live TV channel table.
     */
    private void syncChannels() {
        tvModel.setRowCount(0);
        for (LiveTvChannel ch : anahataToolkit.getStore().getChannels()) {
            tvModel.addRow(new Object[]{
                ch.getId(), ch.getName(), ch.getCountry(),
                ch.getLanguage() != null ? ch.getLanguage() : "",
                ch.getCategory(), ch.getStreamUrl()
            });
        }
    }

    /**
     * Opens, switches, or stops the floating JavaFX Live TV PiP window.
     *
     * @param channelId Active channel ID or {@code null} to stop.
     */
    private void syncPipWindow(String channelId) {
        LiveTvPipWindow pipWindow = ACTIVE_PIP_WINDOWS.get(anahataToolkit);
        if (channelId == null) {
            if (pipWindow != null) {
                pipWindow.stopPlayback();
                pipWindow.setVisible(false);
            }
            return;
        }
        LiveTvChannel ch = anahataToolkit.getStore().findChannel(channelId);
        if (ch == null) {
            return;
        }
        if (pipWindow == null) {
            News toolkitRef = anahataToolkit;
            pipWindow = new LiveTvPipWindow(() -> SwingUtilities.invokeLater(toolkitRef::stopLiveTv));
            ACTIVE_PIP_WINDOWS.put(toolkitRef, pipWindow);
        }
        pipWindow.setVisible(true);
        pipWindow.toFront();
        pipWindow.playChannel(ch);
    }

    /**
     * Launches a non-blocking feed refresh off the Swing EDT.
     *
     * @param force Bypass conditional HTTP headers when true.
     */
    private void triggerRefreshAsync(boolean force) {
        new SwingTask<>(getAgiPanel(), force ? "Force Refreshing News Feeds" : "Refreshing News Feeds", () -> {
            anahataToolkit.runRefreshSync(null, force);
            return null;
        }, done -> syncAllTables(),
                ex -> ExceptionDialog.show(this, "Refresh News Feeds", "Failed to refresh news feeds.", ex), false).start();
    }

    /**
     * Prompts the user to add a new RSS/Atom feed subscription.
     */
    private void promptAddFeed() {
        String name = JOptionPane.showInputDialog(this, "Feed Name:");
        if (name == null || name.isBlank()) {
            return;
        }
        String url = JOptionPane.showInputDialog(this, "Feed URL (http/https):");
        if (url == null || url.isBlank()) {
            return;
        }
        String cat = JOptionPane.showInputDialog(this, "Category (WORLD, JAVA_AI, SECURITY, SCIENCE, WEATHER):", "WORLD");
        if (cat == null || cat.isBlank()) {
            return;
        }
        try {
            anahataToolkit.addFeed(name, url, cat, NewsFeed.FeedType.RSS_ATOM, 900);
        } catch (Exception ex) {
            ExceptionDialog.show(this, "Invalid Feed", "Could not add the news feed subscription.", ex);
        }
    }

    /**
     * Toggles the enabled state of the selected feed row.
     */
    private void toggleSelectedFeed() {
        int row = feedsTable.getSelectedRow();
        if (row < 0) {
            return;
        }
        String id = (String) feedsModel.getValueAt(row, 1);
        boolean currentlyOn = "Yes".equals(feedsModel.getValueAt(row, 4));
        anahataToolkit.setFeedEnabled(id, !currentlyOn);
    }

    /**
     * Removes the selected feed subscription.
     */
    private void removeSelectedFeed() {
        int row = feedsTable.getSelectedRow();
        if (row < 0) {
            return;
        }
        String id = (String) feedsModel.getValueAt(row, 1);
        anahataToolkit.removeFeed(id);
    }

    /**
     * Opens a file chooser to import feeds from a local OPML subscription pack.
     */
    private void importOpmlDialog() {
        JFileChooser chooser = new JFileChooser();
        if (chooser.showOpenDialog(this) == JFileChooser.APPROVE_OPTION) {
            String path = chooser.getSelectedFile().getAbsolutePath();
            new SwingTask<>(getAgiPanel(), "Importing OPML Subscriptions",
                    () -> anahataToolkit.importOpml(path, "IMPORTED"),
                    msg -> {
                        syncAllTables();
                        JOptionPane.showMessageDialog(this, msg, "OPML Import", JOptionPane.INFORMATION_MESSAGE);
                    },
                    ex -> ExceptionDialog.show(this, "OPML Import", "Failed to import OPML subscription pack.", ex), false).start();
        }
    }

    /**
     * Opens an article URI in the host desktop browser.
     *
     * @param url Target URL.
     */
    private void openUri(String url) {
        if (url == null || url.isBlank()) {
            return;
        }
        try {
            if (Desktop.isDesktopSupported()) {
                Desktop.getDesktop().browse(URI.create(url));
            }
        } catch (Exception ex) {
            log.warn("Could not open URL {}: {}", url, ex.getMessage());
        }
    }
}
