/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.news;

import javax.swing.Icon;
import javax.swing.JButton;
import javax.swing.JFrame;
import javax.swing.JPanel;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.icons.IconUtils;
import uno.anahata.asi.swing.icons.NewsIcon;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.toolkit.render.ToolkitUI;
import uno.anahata.asi.yam.tools.news.News;

/**
 * UI strategy implementation for the {@link News} toolkit.
 *
 * @author anahata
 */
public class NewsUI implements ToolkitUI<News> {

    /**
     * {@inheritDoc}
     * <p>
     * Creates and binds a {@link NewsPanel} console for the given {@link News}
     * toolkit.</p>
     *
     * @param agiPanel The parent AGI panel.
     * @param toolkit The bound News toolkit instance.
     * @return The bound News console panel.
     */
    @Override
    public JPanel createPanel(News toolkit, AgiPanel agiPanel) {
        NewsPanel panel = new NewsPanel();
        return panel.createToolkitPanel(toolkit, agiPanel);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns a {@link NewsIcon} whose live indicator dot lights up while
     * free-to-air Live TV playback or a background feed refresh is active.</p>
     *
     * @param toolkit The bound News toolkit instance.
     * @param iconSize The nominal square dimension in pixels.
     * @return The state-aware News vector icon.
     */
    @Override
    public Icon getIcon(News toolkit, int iconSize) {
        boolean live = toolkit.getActiveChannelId() != null || toolkit.isRefreshing();
        return new NewsIcon(iconSize, live);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Contributes a reactive News toolbar button and opens a dedicated News
     * &amp; Live TV frame with live multi-resolution window icons.</p>
     *
     * @param iconSize The square icon dimension in pixels.
     * @param agiPanel The parent AGI panel.
     * @param toolkit The bound News toolkit instance.
     * @return The configured toolbar button.
     */
    @Override
    public JButton createToolbarButton(News toolkit, AgiPanel agiPanel, int iconSize) {
        JButton button = new JButton();
        agiPanel.getAgiConfig().forceSquare(button, iconSize);
        syncButton(button, toolkit, iconSize);

        new EdtPropertyChangeListener(button, toolkit, "activeChannelId", evt -> syncButton(button, toolkit, iconSize));
        new EdtPropertyChangeListener(button, toolkit, "refreshing", evt -> syncButton(button, toolkit, iconSize));
        new EdtPropertyChangeListener(button, toolkit, "autoRefreshEnabled", evt -> syncButton(button, toolkit, iconSize));

        button.addActionListener(e -> {
            Agi agi = agiPanel.getAgi();
            String label = agi.getNickname() != null ? agi.getNickname() : agi.getShortId();
            JFrame frame = new JFrame("News & Live TV - " + label);
            frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size)));
            new EdtPropertyChangeListener(frame.getRootPane(), toolkit, "activeChannelId",
                    evt -> frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size))));
            new EdtPropertyChangeListener(frame.getRootPane(), toolkit, "refreshing",
                    evt -> frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size))));
            frame.setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);
            frame.setContentPane(createPanel(toolkit, agiPanel));
            frame.setSize(920, 560);
            frame.setLocationRelativeTo(agiPanel);
            frame.setVisible(true);
        });
        return button;
    }

    /**
     * Updates toolbar button icon and tooltip to match active News toolkit state.
     *
     * @param button Target button.
     * @param toolkit Bound News toolkit.
     * @param iconSize Square icon dimension in pixels.
     */
    private void syncButton(JButton button, News toolkit, int iconSize) {
        button.setIcon(getIcon(toolkit, iconSize));
        if (toolkit.getActiveChannelId() != null) {
            button.setToolTipText("Live TV active: " + toolkit.getActiveChannelId() + ". Click to open News & TV.");
        } else if (toolkit.isRefreshing()) {
            button.setToolTipText("Refreshing news feeds…");
        } else {
            button.setToolTipText("News, Weather & Live TV (" + (toolkit.isAutoRefreshEnabled() ? "Auto" : "On-demand") + ").");
        }
    }
}
