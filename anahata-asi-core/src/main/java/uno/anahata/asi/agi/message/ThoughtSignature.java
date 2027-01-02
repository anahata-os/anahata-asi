/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.message;

/**
 * An interface for model-generated parts that can carry a thought signature.
 * This allows for a consistent way to access thought metadata across different
 * types of parts (e.g., text, tool calls, blobs).
 *
 * @author anahata-ai
 */
public interface ThoughtSignature {

    /**
     * Gets the lightweight off-heap thought signature descriptor persisted in
     * Kryo and RAM.
     *
     * @return The {@link ThoughtSignatureRef}, or {@code null} if no thought
     * signature is attached.
     */
    ThoughtSignatureRef getThoughtSignatureRef();

    /**
     * Sets the lightweight off-heap thought signature descriptor.
     *
     * @param thoughtSignatureRef The new {@link ThoughtSignatureRef}, or
     * {@code null}.
     */
    void setThoughtSignatureRef(ThoughtSignatureRef thoughtSignatureRef);

    /**
     * Gets transiently buffered constructor-time signature bytes awaiting part
     * identification and disk flush.
     *
     * @return Buffered raw bytes, or {@code null} once flushed to disk or
     * absent.
     */
    byte[] getPendingThoughtSignature();

    /**
     * Sets or clears the transiently buffered pre-identification signature
     * bytes.
     *
     * @param pendingThoughtSignature Buffered raw bytes, or {@code null} after
     * flushing to disk.
     */
    void setPendingThoughtSignature(byte[] pendingThoughtSignature);

    /**
     * Checks in O(1) without disk I/O whether this part carries a thought
     * signature.
     *
     * @return {@code true} if a non-empty thought signature is attached.
     */
    default boolean hasThoughtSignature() {
        ThoughtSignatureRef ref = getThoughtSignatureRef();
        return ref != null && ref.getByteLength() > 0;
    }

    /**
     * Gets the raw byte length of the attached thought signature in O(1)
     * without disk I/O.
     *
     * @return The byte length, or {@code 0} if absent.
     */
    default int getThoughtSignatureLength() {
        ThoughtSignatureRef ref = getThoughtSignatureRef();
        return ref != null ? ref.getByteLength() : 0;
    }

    /**
     * Gets the short SHA-256 hex fingerprint of the attached thought signature
     * without disk I/O.
     *
     * @return The 12-char hex fingerprint, or {@code null} if absent.
     */
    default String getThoughtSignatureFingerprint() {
        ThoughtSignatureRef ref = getThoughtSignatureRef();
        return ref != null ? ref.getFingerprint() : null;
    }

    /**
     * Gets a concise human-readable summary (size and SHA-256 fingerprint)
     * without disk I/O.
     *
     * @return Summary string (e.g. {@code "48.2 KB [a94f3c18e2b0]"}), or
     * {@code null} if absent.
     */
    default String getThoughtSignatureSummary() {
        ThoughtSignatureRef ref = getThoughtSignatureRef();
        return ref != null ? ref.getSummary() : null;
    }

    /**
     * Lazily reads the full raw thought signature bytes from disk (or transient
     * buffer) for provider wire replay.
     *
     * @return The thought signature bytes, or {@code null} if not present or
     * unavailable.
     */
    default byte[] getThoughtSignature() {
        byte[] pending = getPendingThoughtSignature();
        if (pending != null) {
            return pending;
        }
        return ThoughtSignatureStore.read((AbstractPart) this, getThoughtSignatureRef());
    }

    /**
     * Persists raw thought signature bytes off-heap to
     * {@code <agiDir>/thoughtsignatures/<partId>.bin} and records only a
     * lightweight {@link ThoughtSignatureRef} in memory.
     *
     * @param thoughtSignature The raw signature bytes, or {@code null}/empty to
     * remove.
     */
    default void setThoughtSignature(byte[] thoughtSignature) {
        ThoughtSignatureStore.store((AbstractPart) this, this, thoughtSignature);
    }

    /**
     * Flushes any constructor-time buffered signature bytes to disk once this
     * part has been identified and attached to an AGI session.
     */
    default void flushPendingThoughtSignature() {
        ThoughtSignatureStore.flushPending((AbstractPart) this, this);
    }

    /**
     * Deletes the persisted thought signature binary from disk and clears its
     * reference metadata.
     */
    default void deleteThoughtSignature() {
        ThoughtSignatureStore.delete((AbstractPart) this, this);
    }

    /**
     * Streams a bounded Base64 inspection preview from disk without loading
     * multi-megabyte signatures into RAM.
     *
     * @return Human-readable metadata header and bounded Base64 preview string.
     */
    default String readThoughtSignaturePreview() {
        return ThoughtSignatureStore.readBase64Preview((AbstractPart) this, this, ThoughtSignatureStore.DEFAULT_PREVIEW_MAX_BYTES);
    }
}
