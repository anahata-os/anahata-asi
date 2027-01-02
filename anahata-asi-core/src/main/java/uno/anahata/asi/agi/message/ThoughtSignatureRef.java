/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.message;

import java.io.Serializable;
import lombok.AccessLevel;
import lombok.AllArgsConstructor;
import lombok.EqualsAndHashCode;
import lombok.Getter;
import lombok.NoArgsConstructor;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.internal.TextUtils;

/**
 * Lightweight, Kryo-serializable descriptor pointing to an off-heap thought
 * signature binary stored inside the owning session's
 * {@code <agiDir>/thoughtsignatures/} directory.
 * <p>
 * Keeps only the relative filename, raw byte length, and a short SHA-256 hex
 * fingerprint in RAM and Kryo session files so multi-megabyte cryptographic
 * thought signatures (such as agentic video processing state blobs) never bloat
 * JVM heap memory or session serialization archives.
 * </p>
 *
 * @author anahata
 */
@Getter
@AllArgsConstructor
@NoArgsConstructor(force = true, access = AccessLevel.PROTECTED)
@EqualsAndHashCode
public class ThoughtSignatureRef implements Serializable {

    /**
     * Relative filename inside {@code <agiDir>/thoughtsignatures/} (e.g.
     * {@code "42.bin"}), or {@code null} transiently before the owning part
     * receives its sequential ID.
     */
    private final String fileName;

    /**
     * Exact raw byte length of the thought signature payload.
     */
    private final int byteLength;

    /**
     * Short lowercase hexadecimal SHA-256 fingerprint (first 12 hex characters)
     * for compact UI badges and integrity diagnostics without reading disk bytes.
     */
    private final String fingerprint;

    /**
     * Checks whether this reference already points to a persisted file on disk.
     *
     * @return {@code true} if {@link #fileName} is non-blank.
     */
    public boolean isPersisted() {
        return StringUtils.isNotBlank(fileName);
    }

    /**
     * Formats the raw byte length into a concise human-readable unit string
     * (e.g. {@code "728 B"}, {@code "48.2 KB"}, {@code "1.12 MB"}).
     *
     * @return Formatted size string.
     */
    public String getFormattedSize() {
        return TextUtils.formatSize(byteLength);
    }

    /**
     * Produces a compact human-readable summary combining byte size and SHA-256
     * fingerprint (e.g. {@code "48.2 KB [a94f3c18e2b0]"}).
     *
     * @return Compact UI/metadata summary string.
     */
    public String getSummary() {
        if (StringUtils.isNotBlank(fingerprint)) {
            return getFormattedSize() + " [" + fingerprint + "]";
        }
        return getFormattedSize();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns {@link #getSummary()} for concise logging and display.
     * </p>
     */
    @Override
    public String toString() {
        return getSummary();
    }
}
