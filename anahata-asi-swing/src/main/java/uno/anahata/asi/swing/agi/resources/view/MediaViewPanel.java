/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.resources.view;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.provider.MediaProcessingMode;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.internal.TextUtils;
import uno.anahata.asi.agi.resource.view.MediaView;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.components.DisplayableListCellRenderer;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;

/**
 * A specialized metadata panel for the {@link MediaView}.
 * <p>
 * This panel provides metadata for blob-based resources, including binary 
 * size and a placeholder for future image scaling factors.
 * </p>
 * 
 * @author anahata
 */
@Slf4j
public class MediaViewPanel extends AbstractViewPanel<MediaView> {

    /** Label displaying the binary size of the media data. */
    private final JLabel sizeLabel = new JLabel();
    /** Dropdown for selecting media resolution override. */
    private final JComboBox<MediaResolution> resCombo;
    /** Dropdown for selecting video processing mode override. */
    private final JComboBox<MediaProcessingMode> modeCombo;
    /** Guard flag to prevent feedback loops during programmatic UI refresh. */
    private boolean adjusting = false;

    /**
     * Constructs a new MediaViewPanel.
     * @param agiPanel the AgiPanel to which it belongs
     */
    public MediaViewPanel(AgiPanel agiPanel) {
        super(agiPanel);

        List<MediaResolution> resList = new ArrayList<>();
        resList.add(null);
        resList.addAll(Arrays.asList(MediaResolution.values()));
        resCombo = new JComboBox<>(resList.toArray(MediaResolution[]::new));
        resCombo.setRenderer(new DisplayableListCellRenderer(() -> {
            MediaResolution def = agiPanel.getAgi().getRequestConfig().getMediaResolution();
            return "Agi default (" + (def != null ? def.getDisplayValue() : "Unspecified") + ")";
        }));
        resCombo.addActionListener(e -> {
            if (!adjusting && view != null) {
                view.setMediaResolution((MediaResolution) resCombo.getSelectedItem());
            }
        });

        List<MediaProcessingMode> modeList = new ArrayList<>();
        modeList.add(null);
        modeList.addAll(Arrays.asList(MediaProcessingMode.values()));
        modeCombo = new JComboBox<>(modeList.toArray(MediaProcessingMode[]::new));
        modeCombo.setRenderer(new DisplayableListCellRenderer(() -> {
            MediaProcessingMode def = agiPanel.getAgi().getRequestConfig().getMediaProcessingMode();
            return "Agi default (" + (def != null ? def.getDisplayValue() : "Unspecified") + ")";
        }));
        modeCombo.addActionListener(e -> {
            if (!adjusting && view != null) {
                view.setMediaProcessingMode((MediaProcessingMode) modeCombo.getSelectedItem());
            }
        });

        new EdtPropertyChangeListener(this, agiPanel.getAgi().getRequestConfig(), "mediaResolution", evt -> resCombo.repaint());
        new EdtPropertyChangeListener(this, agiPanel.getAgi().getRequestConfig(), "mediaProcessingMode", evt -> modeCombo.repaint());

        addProperty("Data Size:", sizeLabel);
        addProperty("Media Resolution:", resCombo);
        addProperty("Video Processing:", modeCombo);
    }

    /** 
     * {@inheritDoc} 
     * <p>Implementation details: Displays the raw byte size of the cached media data 
     * and synchronizes media resolution and video processing mode dropdown states.</p>
     */
    @Override
    public void refresh() {
        if (view != null && view.getCachedData() != null) {
            sizeLabel.setText(TextUtils.formatSize(view.getCachedData().length));
        } else {
            sizeLabel.setText("Not Loaded");
        }

        adjusting = true;
        try {
            if (view != null) {
                resCombo.setSelectedItem(view.getMediaResolution());
                modeCombo.setSelectedItem(view.getMediaProcessingMode());
                boolean isVideo = view.getOwner() != null && view.getOwner().isVideo();
                modeCombo.setVisible(isVideo);
            }
        } finally {
            adjusting = false;
        }
    }
}
