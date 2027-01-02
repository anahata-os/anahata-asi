/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.message;

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.Arrays;
import java.util.Base64;
import java.util.Objects;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.io.FileUtils;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.internal.TextUtils;

/**
 * Off-heap filesystem store managing opaque model thought signature binaries
 * under each session's {@code <agiDir>/thoughtsignatures/<partId>.bin}
 * directory.
 * <p>
 * Eliminates RAM retention and Kryo bloat from large cryptographic thought
 * signatures by persisting bytes directly to disk upon receipt, storing only a
 * lightweight {@link ThoughtSignatureRef} (filename, byte length, SHA-256
 * fingerprint) on the part, lazily reading bytes only when an AI provider
 * adapter replays a non-pruned same-provider part, and cleaning up files on
 * part removal, message deletion, CwGC hard collection, or session clear.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public final class ThoughtSignatureStore {

    /**
     * Subdirectory name under {@code <agiDir>/} storing thought signature binary
     * files.
     */
    public static final String DIR_NAME = "thoughtsignatures";

    /**
     * Maximum raw bytes read from disk when rendering an interactive Base64
     * inspection preview in the UI so multi-megabyte signatures never stall the
     * heap or text viewer.
     */
    public static final int DEFAULT_PREVIEW_MAX_BYTES = 64 * 1024;

    /**
     * Utility class constructor.
     */
    private ThoughtSignatureStore() {
    }

    /**
     * Resolves the {@code thoughtsignatures} directory path for the given
     * session without eagerly creating it on disk.
     *
     * @param agi The owning AGI session.
     * @return The directory path under the session's root directory.
     * @throws IOException If resolving the session directory fails.
     */
    public static Path getDirectory(@NonNull Agi agi) throws IOException {
        return agi.getAgiDir().resolve(DIR_NAME);
    }

    /**
     * Resolves the absolute filesystem path for a persisted
     * {@link ThoughtSignatureRef} belonging to the specified part.
     *
     * @param part The owning message part.
     * @param ref The thought signature reference, or {@code null}.
     * @return The file path on disk, or {@code null} if not yet persisted.
     * @throws IOException If resolving the session directory fails.
     */
    public static Path resolveFile(@NonNull AbstractPart part, ThoughtSignatureRef ref) throws IOException {
        if (ref == null || !ref.isPersisted() || part.getAgi() == null) {
            return null;
        }
        return getDirectory(part.getAgi()).resolve(ref.getFileName());
    }

    /**
     * Stores raw thought signature bytes for a part, writing directly to
     * {@code <agiDir>/thoughtsignatures/<partId>.bin} when the part already has
     * a sequential ID, or buffering transiently until
     * {@link #flushPending(AbstractPart, ThoughtSignature)} runs upon
     * identification.
     *
     * @param part The owning part.
     * @param target The {@link ThoughtSignature} facet of the part.
     * @param bytes The raw signature bytes, or {@code null}/empty to clear and
     * delete any stored signature.
     */
    public static void store(@NonNull AbstractPart part, @NonNull ThoughtSignature target, byte[] bytes) {
        if (bytes == null || bytes.length == 0) {
            delete(part, target);
            return;
        }

        String fingerprint = sha256ShortHex(bytes);
        Agi agi = part.getAgi();
        long partId = part.getSequentialId();

        if (partId > 0 && agi != null) {
            String fileName = partId + ".bin";
            ThoughtSignatureRef previous = target.getThoughtSignatureRef();
            try {
                Path dir = getDirectory(agi);
                Files.createDirectories(dir);
                Path targetFile = dir.resolve(fileName);
                Path tmpFile = Files.createTempFile(dir, "sig-" + partId + "-", ".tmp");
                try {
                    Files.write(tmpFile, bytes);
                    Files.move(tmpFile, targetFile, StandardCopyOption.REPLACE_EXISTING);
                } finally {
                    Files.deleteIfExists(tmpFile);
                }
                if (previous != null && previous.isPersisted() && !Objects.equals(previous.getFileName(), fileName)) {
                    Files.deleteIfExists(dir.resolve(previous.getFileName()));
                }
                target.setPendingThoughtSignature(null);
                target.setThoughtSignatureRef(new ThoughtSignatureRef(fileName, bytes.length, fingerprint));
                return;
            } catch (IOException e) {
                log.error("Failed to persist thought signature for part {} ({} bytes); falling back to transient buffer",
                        partId, bytes.length, e);
            }
        }

        target.setPendingThoughtSignature(bytes);
        target.setThoughtSignatureRef(new ThoughtSignatureRef(null, bytes.length, fingerprint));
    }

    /**
     * Flushes any transiently buffered constructor-time signature bytes to disk
     * once the owning part has been assigned its sequential ID and attached to
     * an {@link Agi} session, releasing the in-memory byte array immediately.
     *
     * @param part The newly identified part.
     * @param target The {@link ThoughtSignature} facet of the part.
     */
    public static void flushPending(@NonNull AbstractPart part, @NonNull ThoughtSignature target) {
        byte[] pending = target.getPendingThoughtSignature();
        if (pending == null || pending.length == 0) {
            return;
        }
        if (part.getSequentialId() <= 0 || part.getAgi() == null) {
            return;
        }
        store(part, target, pending);
    }

    /**
     * Lazily reads the full raw thought signature bytes from disk for provider
     * wire replay.
     *
     * @param part The owning part.
     * @param ref The persisted reference metadata, or {@code null}.
     * @return The raw signature bytes, or {@code null} if unavailable or
     * missing on disk.
     */
    public static byte[] read(@NonNull AbstractPart part, ThoughtSignatureRef ref) {
        if (ref == null || !ref.isPersisted() || part.getAgi() == null) {
            return null;
        }
        try {
            Path file = getDirectory(part.getAgi()).resolve(ref.getFileName());
            if (!Files.isRegularFile(file)) {
                log.warn("Thought signature file missing on disk for part {}: {}", part.getSequentialId(), file);
                return null;
            }
            return Files.readAllBytes(file);
        } catch (IOException e) {
            log.error("Failed to read thought signature for part {}", part.getSequentialId(), e);
            return null;
        }
    }

    /**
     * Builds a bounded human-readable Base64 inspection preview by streaming at
     * most {@code maxRawBytes} from disk (or transient buffer) without loading
     * multi-megabyte blobs into heap memory.
     *
     * @param part The owning part.
     * @param target The {@link ThoughtSignature} facet of the part.
     * @param maxRawBytes Maximum raw bytes to read and Base64-encode.
     * @return Formatted metadata header plus Base64 preview text.
     */
    public static String readBase64Preview(@NonNull AbstractPart part, @NonNull ThoughtSignature target, int maxRawBytes) {
        ThoughtSignatureRef ref = target.getThoughtSignatureRef();
        if (ref == null) {
            return "No thought signature attached.";
        }
        StringBuilder sb = new StringBuilder();
        sb.append("Part ID: ").append(part.getSequentialId()).append("\n");
        sb.append("Size: ").append(TextUtils.formatSize(ref.getByteLength()))
                .append(" (").append(String.format("%,d", ref.getByteLength())).append(" bytes)\n");
        sb.append("SHA-256 Prefix: ").append(ref.getFingerprint()).append("\n");

        byte[] pending = target.getPendingThoughtSignature();
        if (pending != null) {
            sb.append("Storage: Transient buffer (not yet flushed)\n\n");
            appendBoundedBase64(sb, pending, pending.length, maxRawBytes);
            return sb.toString();
        }

        try {
            Path file = resolveFile(part, ref);
            sb.append("File: ").append(file != null ? file.toAbsolutePath() : "(unpersisted)").append("\n\n");
            if (file == null || !Files.isRegularFile(file)) {
                sb.append("[Thought signature binary not found on disk]");
                return sb.toString();
            }
            int toRead = (int) Math.min(Files.size(file), Math.max(1, maxRawBytes));
            byte[] slice = new byte[toRead];
            int totalRead = 0;
            try (InputStream in = Files.newInputStream(file)) {
                while (totalRead < toRead) {
                    int n = in.read(slice, totalRead, toRead - totalRead);
                    if (n < 0) {
                        break;
                    }
                    totalRead += n;
                }
            }
            appendBoundedBase64(sb, slice, totalRead, ref.getByteLength());
        } catch (IOException e) {
            log.error("Failed to read thought signature preview for part {}", part.getSequentialId(), e);
            sb.append("[Error reading thought signature: ").append(e.getMessage()).append("]");
        }
        return sb.toString();
    }

    /**
     * Appends Base64 text for a byte slice along with a truncation note if the
     * full signature exceeds the slice length.
     *
     * @param sb Target text buffer.
     * @param slice Loaded byte array.
     * @param sliceLen Valid byte count in {@code slice}.
     * @param totalLen Full byte length of the stored signature.
     */
    private static void appendBoundedBase64(StringBuilder sb, byte[] slice, int sliceLen, int totalLen) {
        byte[] exact = sliceLen == slice.length ? slice : Arrays.copyOf(slice, sliceLen);
        sb.append(Base64.getEncoder().encodeToString(exact));
        if (totalLen > sliceLen) {
            sb.append("\n\n... [Preview truncated after ")
                    .append(TextUtils.formatSize(sliceLen))
                    .append(" of ")
                    .append(TextUtils.formatSize(totalLen))
                    .append(" total]");
        }
    }

    /**
     * Deletes the persisted thought signature file for a single part (if any)
     * and clears its reference metadata.
     *
     * @param part The owning part.
     * @param target The {@link ThoughtSignature} facet of the part.
     */
    public static void delete(@NonNull AbstractPart part, @NonNull ThoughtSignature target) {
        ThoughtSignatureRef ref = target.getThoughtSignatureRef();
        target.setPendingThoughtSignature(null);
        target.setThoughtSignatureRef(null);
        if (ref == null || !ref.isPersisted() || part.getAgi() == null) {
            return;
        }
        try {
            Path file = getDirectory(part.getAgi()).resolve(ref.getFileName());
            Files.deleteIfExists(file);
        } catch (IOException e) {
            log.warn("Failed to delete thought signature file {} for part {}: {}",
                    ref.getFileName(), part.getSequentialId(), e.getMessage());
        }
    }

    /**
     * Deletes the entire {@code thoughtsignatures/} directory for a session
     * (invoked when conversation history is cleared).
     *
     * @param agi The session whose stored thought signatures should be purged.
     */
    public static void deleteAll(@NonNull Agi agi) {
        try {
            Path dir = getDirectory(agi);
            if (Files.isDirectory(dir)) {
                FileUtils.deleteDirectory(dir.toFile());
                log.info("Cleared thought signatures directory: {}", dir);
            }
        } catch (IOException e) {
            log.warn("Failed to delete thought signatures directory for session {}: {}",
                    agi.getConfig().getSessionId(), e.getMessage());
        }
    }

    /**
     * Copies the {@code thoughtsignatures/} subdirectory from one session
     * directory to another if present (used when cloning, templating, or
     * importing sessions).
     *
     * @param sourceAgiDir The source session directory.
     * @param targetAgiDir The destination session directory.
     */
    public static void copyAll(@NonNull Path sourceAgiDir, @NonNull Path targetAgiDir) {
        Path sourceDir = sourceAgiDir.resolve(DIR_NAME);
        if (!Files.isDirectory(sourceDir)) {
            return;
        }
        Path targetDir = targetAgiDir.resolve(DIR_NAME);
        try {
            FileUtils.copyDirectory(sourceDir.toFile(), targetDir.toFile());
            log.info("Copied thought signatures directory {} -> {}", sourceDir, targetDir);
        } catch (IOException e) {
            log.error("Failed to copy thought signatures directory {} -> {}", sourceDir, targetDir, e);
        }
    }

    /**
     * Computes a compact 12-character lowercase hexadecimal SHA-256 fingerprint
     * of the given byte array.
     *
     * @param bytes The raw bytes to hash.
     * @return First 12 lowercase hex characters of the SHA-256 digest.
     */
    public static String sha256ShortHex(@NonNull byte[] bytes) {
        try {
            MessageDigest md = MessageDigest.getInstance("SHA-256");
            byte[] digest = md.digest(bytes);
            StringBuilder hex = new StringBuilder(12);
            for (int i = 0; i < 6 && i < digest.length; i++) {
                hex.append(String.format("%02x", digest[i]));
            }
            return hex.toString();
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException("SHA-256 MessageDigest unavailable", e);
        }
    }
}
