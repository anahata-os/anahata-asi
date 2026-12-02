/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.resource;

/**
 * Defines the functional role of a managed {@link Resource} within the session.
 * 
 * @author anahata
 */
public enum ResourceRole {
    /**
     * Injected into the top-level System Instructions (Zone 0).
     * Used for project guidelines and instruction files like anahata.md.
     */
    SYSTEM_INSTRUCTION,

    /**
     * Included as workspace context within the prompt (RAG).
     * Used for source code files, documents, and reference materials.
     */
    WORKSPACE_CONTEXT;
}
