/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.message;

import java.awt.BorderLayout;
import java.awt.Component;
import java.awt.Desktop;
import java.awt.FlowLayout;
import java.awt.Font;
import java.net.URI;
import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.List;
import javax.swing.BorderFactory;
import javax.swing.Box;
import javax.swing.BoxLayout;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.border.EmptyBorder;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.text.StringEscapeUtils;
import uno.anahata.asi.agi.message.web.GroundingImageSource;
import uno.anahata.asi.agi.message.web.GroundingMapsSource;
import uno.anahata.asi.agi.message.web.GroundingMetadata;
import uno.anahata.asi.agi.message.web.GroundingSource;
import uno.anahata.asi.agi.message.web.UrlContextEntry;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig.UITheme;
import uno.anahata.asi.swing.agi.render.MediaRenderer;
import uno.anahata.asi.swing.components.CodeHyperlink;
import uno.anahata.asi.swing.components.WrappingEditorPane;
import uno.anahata.asi.swing.icons.IconUtils;

/**
 * A specialized Swing panel for rendering {@link GroundingMetadata} in a rich,
 * selectable, copyable format. Displays deduplicated supporting text segments,
 * web sources, image search sources, Google Maps places/routes, URL context
 * retrieval entries, and search query suggestions.
 *
 * @author gemini-3-flash-preview
 */
@Slf4j
@Getter
public class GroundingMetadataPanel extends JPanel {

    /**
     * The vertical gap between detail sections in the content panel.
     */
    private static final int V_GAP = 10;

    /**
     * The parent agi panel.
     */
    private final AgiPanel agiPanel;

    /**
     * The active UI theme.
     */
    private final UITheme theme;

    /**
     * The grounding metadata to render.
     */
    private final GroundingMetadata metadata;

    /**
     * Header toggle controlling whether clicked grounding hyperlinks open
     * inside the embedded WebViewer (JavaFX WebView / JCEF) or the host
     * operating system browser.
     */
    private JCheckBox inAppBrowserCheckBox;

    /**
     * Constructs a new GroundingMetadataPanel.
     *
     * @param agiPanel The parent agi panel.
     * @param metadata The grounding metadata to render.
     */
    public GroundingMetadataPanel(AgiPanel agiPanel, GroundingMetadata metadata) {
        this.agiPanel = agiPanel;
        this.metadata = GroundingMetadata.merge(null, metadata);
        this.theme = agiPanel.getAgiConfig().getTheme();
        setLayout(new BorderLayout());
        setOpaque(false);

        setBorder(BorderFactory.createCompoundBorder(
                BorderFactory.createLineBorder(theme.getModelBorder(), 1),
                new EmptyBorder(0, 0, 0, 0)
        ));

        add(renderHeader(), BorderLayout.NORTH);

        JPanel contentPanel = new JPanel();
        contentPanel.setLayout(new BoxLayout(contentPanel, BoxLayout.Y_AXIS));
        contentPanel.setBackground(theme.getGroundingContentBg());
        contentPanel.setBorder(new EmptyBorder(V_GAP, V_GAP, V_GAP, V_GAP));

        addSection(contentPanel, renderSupportingTexts(this.metadata.getSupportingTexts()));
        addSection(contentPanel, renderSources(this.metadata.getSources()));
        addSection(contentPanel, renderImageSources(this.metadata.getImageSources()));
        addSection(contentPanel, renderMapsSources(this.metadata.getMapsSources()));
        addSection(contentPanel, renderMapsWidgetToken(this.metadata.getGoogleMapsWidgetContextToken()));
        addSection(contentPanel, renderUrlContextEntries(this.metadata.getUrlContextEntries()));
        addSection(contentPanel, renderSearchSuggestions("Search Suggestions", this.metadata.getWebSearchQueries(), this.metadata.getSearchEntryPointHtml()));
        addSection(contentPanel, renderSearchSuggestions("Image Search Queries", this.metadata.getImageSearchQueries(), null));

        contentPanel.add(Box.createVerticalGlue());
        add(contentPanel, BorderLayout.CENTER);
    }

    /**
     * Appends a non-null section panel with vertical spacing.
     *
     * @param container The parent content container.
     * @param section   The section panel to add, or {@code null} to skip.
     */
    private static void addSection(JPanel container, JPanel section) {
        if (section == null) {
            return;
        }
        if (container.getComponentCount() > 0) {
            container.add(Box.createVerticalStrut(V_GAP));
        }
        container.add(section);
    }

    /**
     * Renders the header bar for the grounding metadata panel.
     *
     * @return The header panel.
     */
    private JPanel renderHeader() {
        JPanel headerPanel = new JPanel(new BorderLayout());
        headerPanel.setBackground(theme.getGroundingHeaderBg());
        headerPanel.setBorder(BorderFactory.createEmptyBorder(6, 10, 6, 10));

        JLabel titleLabel = new JLabel("Grounding Metadata");
        titleLabel.setFont(titleLabel.getFont().deriveFont(Font.BOLD));

        try {
            titleLabel.setIcon(IconUtils.getIcon("anahata.png", 24, 24));
            titleLabel.setIconTextGap(8);
        } catch (Exception e) {
            log.warn("Could not load icon for header.", e);
        }

        headerPanel.add(titleLabel, BorderLayout.WEST);

        JPanel rightControls = new JPanel(new FlowLayout(FlowLayout.RIGHT, 8, 0));
        rightControls.setOpaque(false);

        inAppBrowserCheckBox = new JCheckBox("In-App WebView", true);
        inAppBrowserCheckBox.setOpaque(false);
        inAppBrowserCheckBox.setFocusable(false);
        inAppBrowserCheckBox.setToolTipText("Open clicked grounding links inside Anahata's embedded WebViewer (JavaFX WebView / JCEF) instead of the external browser");
        rightControls.add(inAppBrowserCheckBox);

        CodeHyperlink jsonLink = new CodeHyperlink("Json",
                () -> "Grounding Metadata",
                metadata::getRawJson,
                "json");
        rightControls.add(jsonLink);

        headerPanel.add(rightControls, BorderLayout.EAST);

        return headerPanel;
    }

    /**
     * Creates a titled detail section holding a single selectable HTML pane.
     *
     * @param title The section header title.
     * @param bodyHtml The sanitized inner HTML body.
     * @return The constructed section panel.
     */
    private JPanel createHtmlSection(String title, String bodyHtml) {
        JPanel mainPanel = new JPanel(new BorderLayout());
        mainPanel.setAlignmentX(Component.LEFT_ALIGNMENT);

        JPanel headerPanel = new JPanel(new BorderLayout());
        headerPanel.setBackground(theme.getGroundingDetailsHeaderBg());
        headerPanel.setBorder(BorderFactory.createEmptyBorder(4, 8, 4, 8));

        JLabel titleLabel = new JLabel(title);
        titleLabel.setFont(titleLabel.getFont().deriveFont(Font.BOLD, 12f));
        titleLabel.setForeground(theme.getGroundingDetailsHeaderColor());
        headerPanel.add(titleLabel, BorderLayout.WEST);

        mainPanel.add(headerPanel, BorderLayout.NORTH);

        JPanel contentPanel = new JPanel(new BorderLayout());
        contentPanel.setBackground(theme.getGroundingDetailsContentBg());
        contentPanel.setBorder(new EmptyBorder(6, 10, 6, 10));

        WrappingEditorPane editorPane = new WrappingEditorPane();
        editorPane.setContentType("text/html");
        editorPane.setEditable(false);
        editorPane.setOpaque(false);
        editorPane.setBorder(null);
        editorPane.setHyperlinkHandler(uri -> openGroundingUri(uri, title));
        editorPane.setText("<html><body style='margin:0;padding:0;'>" + bodyHtml + "</body></html>");
        editorPane.setCaretPosition(0);

        contentPanel.add(editorPane, BorderLayout.CENTER);
        mainPanel.add(contentPanel, BorderLayout.CENTER);
        mainPanel.setBorder(BorderFactory.createLineBorder(theme.getModelBorder(), 1));

        return mainPanel;
    }

    /**
     * Opens an activated grounding link either inside the embedded WebViewer
     * popup (when {@link #inAppBrowserCheckBox} is selected) or in the host
     * operating system browser.
     *
     * @param uri The target URI to navigate to.
     * @param sectionTitle The originating section title used as the popup
     * window prefix.
     */
    private void openGroundingUri(URI uri, String sectionTitle) {
        if (inAppBrowserCheckBox != null && inAppBrowserCheckBox.isSelected()) {
            String host = uri.getHost();
            String popupTitle = StringUtils.isNotBlank(host) ? sectionTitle + " — " + host : sectionTitle;
            MediaRenderer.showHtmlPopup(null, popupTitle, uri, this);
        } else {
            try {
                Desktop.getDesktop().browse(uri);
            } catch (Exception ex) {
                log.error("Failed to open grounding URI externally: {}", uri, ex);
            }
        }
    }
    /**
     * Renders deduplicated supporting text segments as selectable HTML.
     *
     * @param texts The deduplicated supporting text segments.
     * @return The section panel, or {@code null} if empty.
     */
    private JPanel renderSupportingTexts(List<String> texts) {
        if (texts.isEmpty()) {
            return null;
        }
        StringBuilder html = new StringBuilder();
        for (int i = 0; i < texts.size(); i++) {
            if (i > 0) {
                html.append("<br/>");
            }
            html.append("&bull; ").append(esc(texts.get(i)));
        }
        return createHtmlSection("Supporting Text", html.toString());
    }

    /**
     * Renders deduplicated web grounding sources with clickable links.
     *
     * @param sources The deduplicated web sources.
     * @return The section panel, or {@code null} if empty.
     */
    private JPanel renderSources(List<GroundingSource> sources) {
        if (sources.isEmpty()) {
            return null;
        }
        StringBuilder html = new StringBuilder();
        for (int i = 0; i < sources.size(); i++) {
            if (i > 0) {
                html.append("<br/>");
            }
            GroundingSource source = sources.get(i);
            String uri = source.getUri();
            String title = StringUtils.isNotBlank(source.getTitle()) ? source.getTitle() : uri;
            html.append(i + 1).append(". ").append(linkHtml(uri, title));
        }
        return createHtmlSection("Sources", html.toString());
    }

    /**
     * Renders deduplicated image search grounding sources.
     *
     * @param imageSources The deduplicated image sources.
     * @return The section panel, or {@code null} if empty.
     */
    private JPanel renderImageSources(List<GroundingImageSource> imageSources) {
        if (imageSources.isEmpty()) {
            return null;
        }
        StringBuilder html = new StringBuilder();
        for (int i = 0; i < imageSources.size(); i++) {
            if (i > 0) {
                html.append("<br/>");
            }
            GroundingImageSource img = imageSources.get(i);
            String title = StringUtils.isNotBlank(img.getTitle()) ? img.getTitle()
                    : (StringUtils.isNotBlank(img.getDomain()) ? img.getDomain() : "Image");
            html.append(i + 1).append(". ").append(linkHtml(img.getSourceUri(), title));
            if (StringUtils.isNotBlank(img.getDomain())) {
                html.append(" <span style='opacity:0.75;'>(").append(esc(img.getDomain())).append(")</span>");
            }
            if (StringUtils.isNotBlank(img.getImageUri())) {
                html.append(" &middot; ").append(linkHtml(img.getImageUri(), "Image"));
            }
        }
        return createHtmlSection("Image Sources", html.toString());
    }

    /**
     * Renders deduplicated Google Maps places, routes, and review snippets.
     *
     * @param mapsSources The deduplicated Maps grounding sources.
     * @return The section panel, or {@code null} if empty.
     */
    private JPanel renderMapsSources(List<GroundingMapsSource> mapsSources) {
        if (mapsSources.isEmpty()) {
            return null;
        }
        StringBuilder html = new StringBuilder();
        for (int i = 0; i < mapsSources.size(); i++) {
            if (i > 0) {
                html.append("<br/>");
            }
            GroundingMapsSource place = mapsSources.get(i);
            String title = StringUtils.isNotBlank(place.getTitle()) ? place.getTitle() : "Place";
            html.append(i + 1).append(". <b>").append(linkHtml(place.getUri(), title)).append("</b>");
            if (StringUtils.isNotBlank(place.getPlaceId())) {
                html.append(" <code>").append(esc(place.getPlaceId())).append("</code>");
            }
            if (StringUtils.isNotBlank(place.getText())) {
                html.append("<br/>&nbsp;&nbsp;&nbsp;").append(esc(place.getText()));
            }
            if (place.getRoute() != null) {
                GroundingMapsSource.RouteInfo route = place.getRoute();
                html.append("<br/>&nbsp;&nbsp;&nbsp;<i>Route:");
                if (route.getDistanceMeters() != null) {
                    html.append(" ").append(route.getDistanceMeters()).append(" m");
                }
                if (StringUtils.isNotBlank(route.getDuration())) {
                    html.append(" &middot; ").append(esc(route.getDuration()));
                }
                html.append("</i>");
            }
            if (place.getReviewSnippets() != null) {
                for (GroundingMapsSource.ReviewSnippet rs : place.getReviewSnippets()) {
                    String snippetText = StringUtils.isNotBlank(rs.getReview()) ? rs.getReview() : rs.getTitle();
                    if (StringUtils.isBlank(snippetText)) {
                        continue;
                    }
                    html.append("<br/>&nbsp;&nbsp;&nbsp;&ldquo;").append(esc(snippetText)).append("&rdquo;");
                    if (StringUtils.isNotBlank(rs.getAuthorName())) {
                        html.append(" &mdash; ").append(esc(rs.getAuthorName()));
                    }
                    if (StringUtils.isNotBlank(rs.getGoogleMapsUri())) {
                        html.append(" ").append(linkHtml(rs.getGoogleMapsUri(), "review"));
                    }
                }
            }
        }
        return createHtmlSection("Google Maps Places", html.toString());
    }

    /**
     * Renders the Google Maps contextual widget token section with a button to open
     * an embedded HTML preview via {@link MediaRenderer#showHtmlPopup}.
     *
     * @param token The opaque widget context token returned by Gemini Maps grounding.
     * @return The section panel, or {@code null} if blank.
     */
    private JPanel renderMapsWidgetToken(String token) {
        if (StringUtils.isBlank(token)) {
            return null;
        }
        JPanel section = createHtmlSection("Google Maps Widget", "<code>" + esc(token) + "</code>");
        JPanel headerPanel = (JPanel) section.getComponent(0);
        JButton previewBtn = new JButton("Preview");
        previewBtn.setFocusable(false);
        previewBtn.addActionListener(e -> MediaRenderer.showHtmlPopup(
                buildMapsWidgetHtml(token), "Google Maps Widget", null, this));
        headerPanel.add(previewBtn, BorderLayout.EAST);
        return section;
    }

    /**
     * Builds a self-contained HTML preview document for a Google Maps grounding widget token,
     * including parsed place links and the official {@code <gmp-place-contextual>} embed markup.
     *
     * @param token The opaque Maps widget context token.
     * @return UTF-8 HTML document string.
     */
    private String buildMapsWidgetHtml(String token) {
        StringBuilder placesHtml = new StringBuilder();
        for (GroundingMapsSource place : metadata.getMapsSources()) {
            String title = StringUtils.isNotBlank(place.getTitle()) ? place.getTitle() : "Place";
            placesHtml.append("<li><strong>").append(linkHtml(place.getUri(), title)).append("</strong>");
            if (StringUtils.isNotBlank(place.getPlaceId())) {
                placesHtml.append(" <code>").append(esc(place.getPlaceId())).append("</code>");
            }
            if (StringUtils.isNotBlank(place.getText())) {
                placesHtml.append("<div>").append(esc(place.getText())).append("</div>");
            }
            placesHtml.append("</li>");
        }

        String embedSnippet = "<gmp-place-contextual context-token=\"" + token + "\"></gmp-place-contextual>";
        return "<!DOCTYPE html><html><head><meta charset='utf-8'/>"
                + "<title>Google Maps Grounding Widget</title>"
                + "<style>body{font-family:sans-serif;background:#0f172a;color:#e2e8f0;padding:18px;line-height:1.5;}"
                + "a{color:#38bdf8;}code,pre{background:#1e293b;padding:2px 6px;border-radius:4px;word-break:break-all;}"
                + "pre{padding:10px;white-space:pre-wrap;}ul{padding-left:20px;}li{margin-bottom:8px;}"
                + ".note{color:#94a3b8;font-size:12px;margin-top:14px;}</style></head><body>"
                + "<h2>Google Maps Grounding Widget</h2>"
                + (placesHtml.length() > 0 ? "<ul>" + placesHtml + "</ul>" : "")
                + "<h3>Web Component Snippet</h3><pre>" + esc(embedSnippet) + "</pre>"
                + "<h3>Widget Context Token</h3><pre>" + esc(token) + "</pre>"
                + "<p class='note'>Interactive rendering of &lt;gmp-place-contextual&gt; requires loading the "
                + "Google Maps JavaScript API with a configured Maps API key.</p>"
                + "</body></html>";
    }

    /**
     * Renders deduplicated URL context retrieval entries and their statuses.
     *
     * @param entries The deduplicated URL context entries.
     * @return The section panel, or {@code null} if empty.
     */
    private JPanel renderUrlContextEntries(List<UrlContextEntry> entries) {
        if (entries.isEmpty()) {
            return null;
        }
        StringBuilder html = new StringBuilder();
        for (int i = 0; i < entries.size(); i++) {
            if (i > 0) {
                html.append("<br/>");
            }
            UrlContextEntry entry = entries.get(i);
            html.append(i + 1).append(". ").append(linkHtml(entry.getRetrievedUrl(), entry.getRetrievedUrl()));
            if (StringUtils.isNotBlank(entry.getStatus())) {
                html.append(" <code>").append(esc(entry.getStatus())).append("</code>");
            }
        }
        return createHtmlSection("URL Context", html.toString());
    }

    /**
     * Renders deduplicated search query suggestions as selectable HTML links,
     * and attaches a {@code Web Preview} button when Google's official
     * {@code searchEntryPoint} rendered HTML is present.
     *
     * @param queries The deduplicated search query strings.
     * @param title The section title.
     * @param entryPointHtml Optional official HTML snippet returned by Gemini's
     * Search Entry Point, or {@code null}.
     * @return The section panel, or {@code null} if both queries and entry
     * point HTML are empty.
     */
    private JPanel renderSearchSuggestions(String title, List<String> queries, String entryPointHtml) {
        boolean hasEntryPoint = StringUtils.isNotBlank(entryPointHtml);
        if (queries.isEmpty() && !hasEntryPoint) {
            return null;
        }
        StringBuilder html = new StringBuilder();
        for (int i = 0; i < queries.size(); i++) {
            if (i > 0) {
                html.append(" &nbsp;&middot;&nbsp; ");
            }
            String query = queries.get(i);
            String searchUri = "https://www.google.com/search?q=" + URLEncoder.encode(query, StandardCharsets.UTF_8);
            html.append(linkHtml(searchUri, query));
        }
        if (queries.isEmpty()) {
            html.append("Google Search Entry Point HTML available (click Web Preview to view interactive search chips).");
        }
        JPanel section = createHtmlSection(title, html.toString());
        if (hasEntryPoint) {
            JPanel headerPanel = (JPanel) section.getComponent(0);
            JButton previewBtn = new JButton("Web Preview");
            previewBtn.setFocusable(false);
            previewBtn.setToolTipText("Render Google's official Search Entry Point HTML chips in the embedded WebViewer");
            previewBtn.addActionListener(e -> MediaRenderer.showHtmlPopup(
                    entryPointHtml, "Google Search Entry Point", null, this));
            headerPanel.add(previewBtn, BorderLayout.EAST);
        }
        return section;
    }

    /**
     * Renders an HTML anchor tag when {@code uri} is non-blank, otherwise plain escaped text.
     *
     * @param uri   The target URI.
     * @param label The link text.
     * @return Safe HTML markup.
     */
    private static String linkHtml(String uri, String label) {
        String safeLabel = esc(label != null ? label : "");
        if (StringUtils.isBlank(uri)) {
            return safeLabel;
        }
        return "<a href=\"" + esc(uri) + "\">" + safeLabel + "</a>";
    }

    /**
     * Escapes text for safe inclusion in Swing HTML panes.
     *
     * @param text The raw text.
     * @return HTML-escaped string.
     */
    private static String esc(String text) {
        return text == null ? "" : StringEscapeUtils.escapeHtml4(text);
    }
}
