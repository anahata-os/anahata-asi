/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.live;

import java.io.Serializable;
import uno.anahata.asi.Displayable;

/**
 * Enumeration of response scheduling strategies for asynchronous function calls in the Live API.
 * Defines how and when the AI model should acknowledge or vocalize completed tool execution results.
 *
 * @author anahata
 */
public enum LiveResponseScheduling implements Displayable, Serializable {

    /**
     * The model finishes its current spoken sentence or thought, then naturally transitions
     * to vocalizing the tool result. This is the recommended default for normal completions.
     */
    WHEN_IDLE("When Idle"),

    /**
     * The model immediately halts its current speech (barge-in) and urgently announces the tool result.
     * Recommended for runtime exceptions, build errors, or critical alerts.
     */
    INTERRUPT("Interrupt"),

    /**
     * The model ingests the tool result into its working memory without vocalizing it out loud.
     * Recommended for passive background updates or cache refreshes.
     */
    SILENT("Silent");

    private final String displayName;

    LiveResponseScheduling(String displayName) {
        this.displayName = displayName;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the human-readable display label for UI dropdowns.
     * </p>
     */
    @Override
    public String getDisplayValue() {
        return displayName;
    }
}
