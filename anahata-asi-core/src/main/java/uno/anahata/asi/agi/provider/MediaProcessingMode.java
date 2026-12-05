/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.provider;

import lombok.Getter;
import lombok.RequiredArgsConstructor;
import uno.anahata.asi.Displayable;

/**
 * Standardized, model-agnostic processing modes for multimodal video assets.
 * <p>
 * Controls how generative AI video ingestion and temporal grounding are performed
 * (e.g. Google Gemini 2.x {@code MediaProcessingMode}).
 * </p>
 *
 * @author anahata
 */
@Getter
@RequiredArgsConstructor
public enum MediaProcessingMode implements Displayable {

    /**
     * Unspecified video processing mode (defers to model native default).
     */
    MEDIA_PROCESSING_MODE_UNSPECIFIED("Unspecified"),

    /**
     * Static frame sampling mode. Extracts frames at a fixed rate (typically 1 frame per second).
     */
    STATIC("Static (1 FPS Sampling)"),

    /**
     * Agentic dynamic video processing mode. Employs dynamic keyframe extraction and temporal grounding.
     */
    AGENTIC("Agentic (Dynamic Keyframes & Grounding)");

    /**
     * Human-readable display label for UI components and tool parameters.
     */
    private final String displayName;

    /**
     * {@inheritDoc}
     * <p>
     * Returns the human-readable display string for UI components and tool parameter chips.
     * </p>
     */
    @Override
    public String getDisplayValue() {
        return displayName;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public String toString() {
        return displayName;
    }
}
