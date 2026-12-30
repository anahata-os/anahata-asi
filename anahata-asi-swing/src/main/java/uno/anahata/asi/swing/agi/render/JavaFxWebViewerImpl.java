/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.render;

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Dimension;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import javafx.application.Platform;
import javafx.concurrent.Worker;
import javafx.embed.swing.JFXPanel;
import javafx.geometry.Insets;
import javafx.geometry.Pos;
import javafx.scene.Scene;
import javafx.scene.control.Button;
import javafx.scene.control.Label;
import javafx.scene.layout.BorderPane;
import javafx.scene.layout.HBox;
import javafx.scene.layout.Priority;
import javafx.scene.web.WebEngine;
import javafx.scene.web.WebHistory;
import javafx.scene.web.WebView;
import javax.swing.JComponent;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import lombok.Getter;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.swing.agi.AgiPanel;

/**
 * Embedded HTML and web content viewer powered by JavaFX {@link WebView}.
 * <p>
 * Loaded dynamically via {@code JavaFxBridgeClassLoader} to prevent compile-time linkage
 * failures in modular IDE environments where {@code javafx-web} resides in an isolated module
 * (such as NetBeans's {@code org.netbeans.libs.javafx}) or is absent. Mirrors the bridge
 * architecture of {@link JavaFxMediaViewerImpl} while providing navigation controls and
 * {@link MediaToolbar} integration for interactive HTML previews and grounding widgets.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class JavaFxWebViewerImpl extends JPanel implements MediaViewerComponent {

    /**
     * Standardized action and metadata toolbar displayed beneath the web view.
     */
    @Getter
    private final MediaToolbar toolbar;

    /**
     * The Swing JFXPanel hosting the JavaFX WebView scene graph.
     */
    private final JFXPanel jfxPanel = new JFXPanel();

    /**
     * The active JavaFX WebView instance (FX thread only).
     */
    private WebView webView;

    /**
     * The active JavaFX WebEngine driving page loading and DOM state (FX thread only).
     */
    private WebEngine webEngine;

    /**
     * Label displaying the active document title or URI in the navigation bar.
     */
    private Label titleLabel;

    /**
     * Navigation back button (FX thread only).
     */
    private Button backBtn;

    /**
     * Navigation forward button (FX thread only).
     */
    private Button forwardBtn;

    /**
     * Constructs a new {@code JavaFxWebViewerImpl}.
     *
     * @param agiPanel The parent {@link AgiPanel} providing session and configuration context.
     */
    public JavaFxWebViewerImpl(@NonNull AgiPanel agiPanel) {
        super(new BorderLayout());
        this.toolbar = new MediaToolbar(agiPanel);
        setOpaque(true);
        setBackground(new Color(11, 15, 25));
        setMinimumSize(new Dimension(320, 220));
        setPreferredSize(new Dimension(760, 480));

        add(jfxPanel, BorderLayout.CENTER);
        add(toolbar, BorderLayout.SOUTH);
    }

    /**
     * {@inheritDoc}
     * <p>Returns this {@link JPanel} as the primary embedded Swing component.</p>
     */
    @Override
    public JComponent getComponent() {
        return this;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Updates the toolbar metadata and loads either the supplied in-memory HTML bytes
     * (via {@link WebEngine#loadContent(String, String)}) or the provided HTTP/file URI
     * on the JavaFX Application Thread.
     * </p>
     */
    @Override
    public void load(byte[] data, String mimeType, String displayName, URI sourceUri) {
        toolbar.setData(data);
        toolbar.setMimeType(mimeType);
        toolbar.setDisplayName(displayName);
        toolbar.setSourceUri(sourceUri);
        toolbar.updateMetadata(null);

        String effectiveMime = mimeType != null ? mimeType : "text/html";
        String htmlContent = (data != null && data.length > 0)
                ? new String(data, StandardCharsets.UTF_8)
                : null;

        Platform.runLater(() -> {
            try {
                ensureSceneInitialized();
                if (htmlContent != null) {
                    webEngine.loadContent(htmlContent, effectiveMime);
                } else if (sourceUri != null) {
                    webEngine.load(sourceUri.toString());
                } else {
                    log.warn("JavaFxWebViewer: No HTML bytes or source URI supplied.");
                }
            } catch (Throwable t) {
                log.error("Failed to load HTML content in JavaFX WebView", t);
            }
        });
    }

    /**
     * Lazily initializes the JavaFX {@link WebView}, navigation bar, and {@link Scene}
     * on the JavaFX Application Thread.
     */
    private void ensureSceneInitialized() {
        if (webView != null) {
            return;
        }
        this.webView = new WebView();
        this.webEngine = webView.getEngine();
        webView.setContextMenuEnabled(true);

        BorderPane root = new BorderPane();
        root.setStyle("-fx-background-color: #0b0f19;");
        root.setTop(buildNavigationBar());
        root.setCenter(webView);

        webEngine.titleProperty().addListener((obs, oldTitle, newTitle) -> {
            String display = (newTitle != null && !newTitle.isBlank()) ? newTitle : webEngine.getLocation();
            titleLabel.setText(display != null ? display : "");
            SwingUtilities.invokeLater(() -> toolbar.updateMetadata(newTitle));
        });

        webEngine.getLoadWorker().stateProperty().addListener((obs, oldState, newState) -> {
            updateHistoryButtons();
            if (newState == Worker.State.FAILED) {
                Throwable ex = webEngine.getLoadWorker().getException();
                log.warn("JavaFxWebViewer: Failed to load page: {}", ex != null ? ex.getMessage() : "unknown error");
            }
        });

        jfxPanel.setScene(new Scene(root));
    }

    /**
     * Builds the compact JavaFX navigation bar containing Back, Forward, Reload, and the page title.
     *
     * @return The configured {@link HBox} navigation bar.
     */
    private HBox buildNavigationBar() {
        HBox bar = new HBox(6);
        bar.setAlignment(Pos.CENTER_LEFT);
        bar.setPadding(new Insets(5, 10, 5, 10));
        bar.setStyle("-fx-background-color: #0f172a; -fx-border-color: rgba(255,255,255,0.1); -fx-border-width: 0 0 1 0;");

        String btnStyle = "-fx-background-color: #1e293b; -fx-text-fill: #e2e8f0; -fx-font-size: 11px; -fx-background-radius: 4; -fx-cursor: hand; -fx-padding: 2 8 2 8;";

        backBtn = new Button("←");
        backBtn.setStyle(btnStyle);
        backBtn.setDisable(true);
        backBtn.setOnAction(e -> navigateHistory(-1));

        forwardBtn = new Button("→");
        forwardBtn.setStyle(btnStyle);
        forwardBtn.setDisable(true);
        forwardBtn.setOnAction(e -> navigateHistory(1));

        Button reloadBtn = new Button("↻");
        reloadBtn.setStyle(btnStyle);
        reloadBtn.setOnAction(e -> webEngine.reload());

        titleLabel = new Label();
        titleLabel.setStyle("-fx-text-fill: #cbd5e1; -fx-font-size: 11px;");
        HBox.setHgrow(titleLabel, Priority.ALWAYS);

        bar.getChildren().addAll(backBtn, forwardBtn, reloadBtn, titleLabel);
        return bar;
    }

    /**
     * Moves backward or forward inside the {@link WebEngine}'s session history.
     *
     * @param delta Relative index offset ({@code -1} for back, {@code +1} for forward).
     */
    private void navigateHistory(int delta) {
        WebHistory history = webEngine.getHistory();
        int target = history.getCurrentIndex() + delta;
        if (target >= 0 && target < history.getEntries().size()) {
            history.go(delta);
        }
        updateHistoryButtons();
    }

    /**
     * Synchronizes the enabled state of the Back and Forward buttons with {@link WebHistory}.
     */
    private void updateHistoryButtons() {
        WebHistory history = webEngine.getHistory();
        int idx = history.getCurrentIndex();
        int size = history.getEntries().size();
        backBtn.setDisable(idx <= 0);
        forwardBtn.setDisable(idx >= size - 1);
    }

    /**
     * {@inheritDoc}
     * <p>Cancels any in-flight page load on the JavaFX Application Thread.</p>
     */
    @Override
    public void stop() {
        if (webEngine != null) {
            Platform.runLater(() -> {
                if (webEngine != null) {
                    webEngine.getLoadWorker().cancel();
                }
            });
        }
    }

    /**
     * {@inheritDoc}
     * <p>Cancels active loads and clears the rendered document to release WebKit resources.</p>
     */
    @Override
    public void dispose() {
        if (webEngine != null) {
            WebEngine engine = webEngine;
            this.webEngine = null;
            this.webView = null;
            Platform.runLater(() -> {
                engine.getLoadWorker().cancel();
                engine.load("about:blank");
            });
        }
    }
}
