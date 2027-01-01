/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.news;

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Dimension;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import javafx.application.Platform;
import javafx.embed.swing.JFXPanel;
import javafx.scene.Scene;
import javafx.scene.control.Label;
import javafx.scene.layout.StackPane;
import javafx.scene.media.Media;
import javafx.scene.media.MediaPlayer;
import javafx.scene.media.MediaView;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.swing.icons.IconUtils;
import uno.anahata.asi.swing.icons.NewsIcon;
import uno.anahata.asi.yam.tools.news.LiveTvChannel;

/**
 * Floating always-on-top picture-in-picture window hosting a JavaFX {@link MediaPlayer}
 * for legal free-to-air HLS live TV streams.
 *
 * @author anahata
 */
@Slf4j
public class LiveTvPipWindow extends JFrame {

    /** Swing bridge component embedding the JavaFX video scene. */
    private final JFXPanel fxPanel;

    /** Status bar displaying active stream state or codec errors. */
    private final JLabel statusLabel;

    /** Active JavaFX media player (disposed strictly on the JavaFX thread). */
    private MediaPlayer mediaPlayer;

    /** Optional callback invoked when the user closes the PiP window.
     */
    private final Runnable onClose;

    /**
     * Constructs a new floating Live TV PiP window.
     *
     * @param onClose Optional close callback.
     */
    public LiveTvPipWindow(Runnable onClose) {
        super("Anahata Live TV");
        this.onClose = onClose;
        Platform.setImplicitExit(false);

        setIconImages(IconUtils.toWindowImages(size -> new NewsIcon(size, true)));
        setLayout(new BorderLayout());
        setAlwaysOnTop(true);
        setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);
        setPreferredSize(new Dimension(560, 345));
        getContentPane().setBackground(Color.BLACK);

        fxPanel = new JFXPanel();
        add(fxPanel, BorderLayout.CENTER);

        statusLabel = new JLabel("Select a channel to watch live.", SwingConstants.CENTER);
        statusLabel.setOpaque(true);
        statusLabel.setBackground(new Color(18, 22, 28));
        statusLabel.setForeground(new Color(190, 205, 220));
        add(statusLabel, BorderLayout.SOUTH);

        addWindowListener(new WindowAdapter() {
            @Override
            public void windowClosing(WindowEvent e) {
                stopPlayback();
                if (LiveTvPipWindow.this.onClose != null) {
                    LiveTvPipWindow.this.onClose.run();
                }
            }
        });
        pack();
    }

    /**
     * Loads and plays the supplied free-to-air live TV channel.
     *
     * @param channel Channel descriptor to stream.
     */
    public void playChannel(LiveTvChannel channel) {
        setTitle("Live TV — " + channel.getName());
        statusLabel.setText("Connecting: " + channel.getName() + " (" + channel.getStreamUrl() + ")");
        Platform.runLater(() -> {
            disposePlayerOnFxThread();
            try {
                Media media = new Media(channel.getStreamUrl());
                final MediaPlayer player = new MediaPlayer(media);
                mediaPlayer = player;
                player.setAutoPlay(true);
                MediaView view = new MediaView(player);
                view.setPreserveRatio(true);

                StackPane root = new StackPane(view);
                root.setStyle("-fx-background-color: #000000;");
                view.fitWidthProperty().bind(root.widthProperty());
                view.fitHeightProperty().bind(root.heightProperty());

                player.setOnReady(() -> updateStatus("● LIVE: " + channel.getName()));
                player.setOnError(() -> {
                    String msg = player.getError() != null ? player.getError().getMessage() : "Playback error";
                    log.warn("Live TV playback error for {}: {}", channel.getName(), msg);
                    root.getChildren().setAll(new Label("Stream error: " + msg));
                    updateStatus("Error: " + msg);
                });
                fxPanel.setScene(new Scene(root));
            } catch (Exception e) {
                log.warn("Could not start JavaFX MediaPlayer for {}: {}", channel.getName(), e.getMessage());
                Label fallback = new Label("Cannot open stream in JavaFX: " + e.getMessage());
                fallback.setStyle("-fx-text-fill: #ff8888; -fx-padding: 16;");
                fxPanel.setScene(new Scene(new StackPane(fallback)));
                updateStatus("Unsupported stream / codec: " + e.getMessage());
            }
        });
    }

    /**
     * Stops and disposes the active JavaFX media player cleanly.
     */
    public void stopPlayback() {
        Platform.runLater(this::disposePlayerOnFxThread);
    }

    /**
     * Disposes the current media player on the JavaFX Application Thread.
     */
    private void disposePlayerOnFxThread() {
        if (mediaPlayer != null) {
            try {
                mediaPlayer.stop();
                mediaPlayer.dispose();
            } catch (Exception e) {
                log.warn("Error disposing JavaFX MediaPlayer: {}", e.getMessage());
            }
            mediaPlayer = null;
        }
    }

    /**
     * Updates the Swing status bar label safely on the EDT.
     *
     * @param text Status message.
     */
    private void updateStatus(String text) {
        SwingUtilities.invokeLater(() -> statusLabel.setText(text));
    }
}
