/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.tool;

import java.nio.file.Path;
import lombok.Getter;
import lombok.Setter;
import org.apache.commons.io.FileUtils;
import uno.anahata.asi.Displayable;
import uno.anahata.asi.agi.provider.MediaProcessingMode;
import uno.anahata.asi.agi.provider.MediaResolution;

/**
 * Represents a binary attachment associated with a tool's response.
 * This is used to capture non-textual output from tool execution, such as 
 * images, PDFs, or other data blobs.
 * 
 * @author anahata
 */
@Getter
public final class ToolResponseAttachment implements Displayable {
    
    /** The raw binary data of the attachment. */
    private final byte[] data;
    
    /** The MIME type of the data (e.g., "image/png"). */
    private final String mimeType;

    /** The source file path if this attachment was created from a local file. Can be null. */
    private final Path sourcePath;

    /** Optional per-item media resolution override. If null, inherits from session RequestConfig. */
    @Setter
    private MediaResolution mediaResolution;

    /** Optional per-item video processing mode override. If null, inherits from session RequestConfig. */
    @Setter
    private MediaProcessingMode mediaProcessingMode;

    /**
     * Constructs a ToolResponseAttachment with explicit media resolution.
     *
     * @param data The raw binary data.
     * @param mimeType The MIME type.
     * @param mediaResolution Optional per-item media resolution override.
     */
    public ToolResponseAttachment(byte[] data, String mimeType, MediaResolution mediaResolution) {
        this(data, mimeType, null, mediaResolution, null);
    }

    /**
     * Constructs a ToolResponseAttachment with source file path, resolution, and processing mode.
     *
     * @param data The raw binary data.
     * @param mimeType The MIME type.
     * @param sourcePath The source file path.
     * @param mediaResolution Optional per-item media resolution override.
     * @param mediaProcessingMode Optional per-item video processing mode override.
     */
    public ToolResponseAttachment(byte[] data, String mimeType, Path sourcePath, MediaResolution mediaResolution, MediaProcessingMode mediaProcessingMode) {
        this.data = data;
        this.mimeType = mimeType;
        this.sourcePath = sourcePath;
        this.mediaResolution = mediaResolution;
        this.mediaProcessingMode = mediaProcessingMode;
    }

    /**
     * Constructs a ToolResponseAttachment from raw byte data and MIME type.
     *
     * @param data The raw binary data of the attachment.
     * @param mimeType The MIME type of the data.
     */
    public ToolResponseAttachment(byte[] data, String mimeType) {
        this(data, mimeType, (Path) null, null, null);
    }

    /**
     * Constructs a ToolResponseAttachment with source file path traceability.
     *
     * @param data The raw binary data of the attachment.
     * @param mimeType The MIME type of the data.
     * @param sourcePath The original source path on disk, or null.
     */
    public ToolResponseAttachment(byte[] data, String mimeType, Path sourcePath) {
        this(data, mimeType, sourcePath, null, null);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns a human-readable representation of this attachment, formatting the byte
     * size via {@link FileUtils#byteCountToDisplaySize(long)} and including the MIME type
     * and source path if present.
     * </p>
     */
    @Override
    public String toString() {
        String size = data != null ? FileUtils.byteCountToDisplaySize(data.length) : "0 bytes";
        StringBuilder sb = new StringBuilder();
        sb.append("Attachment [mimeType=").append(mimeType)
          .append(", size=").append(size);
        if (sourcePath != null) {
            sb.append(", sourcePath=").append(sourcePath);
        }
        if (mediaResolution != null) {
            sb.append(", mediaResolution=").append(mediaResolution.name());
        }
        if (mediaProcessingMode != null) {
            sb.append(", mediaProcessingMode=").append(mediaProcessingMode.name());
        }
        sb.append("]");
        return sb.toString();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns a concise human-readable display string representing this attachment,
     * showing the file name (if available), formatted byte size, MIME type, and optional resolution.
     * </p>
     */
    @Override
    public String getDisplayValue() {
        String size = data != null ? FileUtils.byteCountToDisplaySize(data.length) : "0 bytes";
        StringBuilder sb = new StringBuilder();
        if (sourcePath != null) {
            sb.append(sourcePath.toString()).append(" (").append(size).append(", ").append(mimeType);
        } else {
            sb.append(mimeType).append(" (").append(size);
        }
        if (mediaResolution != null) {
            sb.append(", ").append(mediaResolution.name());
        }
        if (mediaProcessingMode != null) {
            sb.append(", ").append(mediaProcessingMode.name());
        }
        sb.append(")");
        return sb.toString();
    }
}
