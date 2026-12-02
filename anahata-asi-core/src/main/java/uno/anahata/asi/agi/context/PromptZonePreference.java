/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.context;

/**
 * Defines where a {@link ContextProvider}'s RAG content sits relative to conversation history.
 * 
 * @author anahata
 */
public enum PromptZonePreference {
    /**
     * Managed dynamically by the Volatility Engine (Default).
     * If content remains unchanged for >= stabilityPromotionTurns, it is automatically
     * promoted to BEFORE_HISTORY (Zone 1: Stable Prefix); otherwise it is placed in
     * AFTER_HISTORY (Zone 3: Suffix / Ephemeral).
     */
    AUTO,

    /**
     * Statically pinned BEFORE conversation history (Zone 1: Stable Prefix).
     * Bypasses the stability promotion threshold and sits immediately in the prefix.
     */
    BEFORE_HISTORY,

    /**
     * Statically pinned AFTER conversation history (Zone 3: Suffix / Ephemeral).
     * Bypasses the stability promotion threshold; always remains in the volatile tail.
     * Ideal for real-time clocks, heap stats, terminal tails, and active caret snippets.
     */
    AFTER_HISTORY;
}
