/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.provider;

import lombok.Getter;
import lombok.RequiredArgsConstructor;
import uno.anahata.asi.Displayable;

/**
 * Standardized, model-agnostic resolution levels for multimodal visual assets (images and PDF documents).
 * <p>
 * Controls the visual fidelity and token consumption rate when rasterizing or embedding binary media
 * for multimodal Large Language Models (such as Google Gemini and OpenAI Vision).
 * </p>
 *
 * @author anahata
 */
@Getter
@RequiredArgsConstructor
public enum MediaResolution implements Displayable {

    /**
     * Unspecified media resolution (defers to model native default).
     */
    MEDIA_RESOLUTION_UNSPECIFIED("Unspecified"),

    /**
     * Low resolution mode. Heavily compresses or downsamples visual tokens to minimize context window consumption.
     * Suitable for coarse visual previews and low-cost scanning.
     */
    LOW("Low Resolution (Token-Optimized)"),

    /**
     * Standard medium resolution mode. Balanced fidelity and token efficiency.
     */
    MEDIUM("Medium Resolution (Standard)"),

    /**
     * High resolution mode. Produces dense visual tokens for detailed inspection, OCR, and technical diagrams.
     */
    HIGH("High Resolution (High-Fidelity)"),

    /**
     * Ultra high resolution mode. Maximum visual fidelity without downsampling for fine-grained pixel analysis.
     */
    ULTRA_HIGH("Ultra High Resolution (Maximum Detail)");

    /**
     * Human-readable display label for UI dropdowns and status presentations.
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
     * <p>
     * Returns the human-readable display name for UI rendering.
     * </p>
     */
    @Override
    public String toString() {
        return displayName;
    }
}
