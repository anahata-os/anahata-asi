/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.resource;

import java.io.IOException;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.PathMatcher;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import lombok.Getter;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.context.BasicContextProvider;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.context.PromptZonePreference;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.internal.TextUtils;
import uno.anahata.asi.internal.TikaUtils;
import uno.anahata.asi.internal.TimeUtils;

/**
 * A specialized, high-performance {@link ContextProvider} that provides a live,
 * depth-bounded directory tree of physical or virtual directories for the ASI context.
 * <p>
 * Captures file sizes, human-readable last-modified dates, detected MIME types,
 * and symbolic link targets while silently filtering noise directories (.git, node_modules, target).
 * Integrates natively with the 4-zone prompt engine via {@link PromptZonePreference#AUTO},
 * automatically promoting stable directory trees to Zone 1 (Prompt Prefix) for 100% KV-cache hits.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@Getter
public class DirectoryTreeContextProvider extends BasicContextProvider {

    /** Default directories to ignore during tree traversal to prevent noise and runaway memory consumption. */
    private static final Set<String> DEFAULT_IGNORED_DIRS = Set.of(
            ".git", "node_modules", "target", ".idea", ".gradle", "__pycache__", ".DS_Store", "build", "dist"
    );

    /** The canonical root filesystem path to scan. */
    @NonNull
    private final Path rootPath;

    /** The maximum depth of directory recursion. Defaults to 6. */
    private int maxDepth;

    /** An optional glob pattern filter for files (e.g. "*.pdf", "*.{java,xml}"). Null means all files. */
    private String globFilter;

    /**
     * Whether to include compact adaptive last-modified timestamps on files.
     */
    private boolean showLastModified = true;
    /**
     * Whether to include compact adaptive creation timestamps on files.
     */
    private boolean showCreatedDate = true;
    /**
     * Sets the maximum directory recursion depth and fires a {@code "maxDepth"} property change event.
     *
     * @param maxDepth The maximum recursion depth (must be greater than 0, defaults to 6).
     */
    public void setMaxDepth(int maxDepth) {
        int old = this.maxDepth;
        this.maxDepth = maxDepth > 0 ? maxDepth : 6;
        if (old != this.maxDepth) {
            propertyChangeSupport.firePropertyChange("maxDepth", old, this.maxDepth);
        }
    }

    /**
     * Sets the file glob filter and fires a {@code "globFilter"} property change event.
     *
     * @param globFilter An optional glob filter pattern string (e.g. {@code "*.pdf"}), or null to match all files.
     */
    public void setGlobFilter(String globFilter) {
        String old = this.globFilter;
        this.globFilter = (globFilter != null && !globFilter.isBlank()) ? globFilter.trim() : null;
        if (!Objects.equals(old, this.globFilter)) {
            propertyChangeSupport.firePropertyChange("globFilter", old, this.globFilter);
        }
    }

    /**
     * Sets whether compact adaptive file last-modified timestamps are rendered
     * and fires a {@code "showLastModified"} property change event.
     *
     * @param showLastModified {@code true} to include last-modified timestamps.
     */
    public void setShowLastModified(boolean showLastModified) {
        boolean old = this.showLastModified;
        if (old != showLastModified) {
            this.showLastModified = showLastModified;
            propertyChangeSupport.firePropertyChange("showLastModified", old, showLastModified);
        }
    }
    /**
     * Sets whether compact adaptive file creation timestamps are rendered and fires a {@code "showCreatedDate"} property change event.
     * @param showCreatedDate {@code true} to include creation timestamps.
     */
    public void setShowCreatedDate(boolean showCreatedDate) {
        boolean old = this.showCreatedDate;
        if (old != showCreatedDate) {
            this.showCreatedDate = showCreatedDate;
            propertyChangeSupport.firePropertyChange("showCreatedDate", old, showCreatedDate);
        }
    }
    /** Prompt zone preference. Defaults to AUTO so stable directories promote to Zone 1. */
    private PromptZonePreference promptZonePreference = PromptZonePreference.AUTO;

    /**
     * Constructs a new DirectoryTreeContextProvider.
     *
     * @param resourceManager The parent ResourceManager managing this tree.
     * @param rootPath The root directory path on disk.
     * @param maxDepth The maximum directory traversal depth.
     * @param globFilter An optional file glob filter, or null for all files.
     */
    public DirectoryTreeContextProvider(ResourceManager resourceManager, Path rootPath, int maxDepth, String globFilter) {
        super(
                "DirectoryTree." + rootPath.toAbsolutePath().normalize().toString(),
                "Directory: " + (rootPath.getFileName() != null ? rootPath.getFileName().toString() : rootPath.toString()),
                "Live directory tree for " + rootPath.toAbsolutePath().normalize()
        );
        this.parent = resourceManager;
        this.rootPath = rootPath.toAbsolutePath().normalize();
        this.maxDepth = maxDepth > 0 ? maxDepth : 6;
        this.globFilter = (globFilter != null && !globFilter.isBlank()) ? globFilter.trim() : null;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Calls {@code super.getHeader()} and appends directory-specific attributes.
     * </p>
     */
    @Override
    public String getHeader() {
        return super.getHeader()
                + "Root Path: " + rootPath + "\n"
                + "Max Depth: " + maxDepth + "\n"
                + (globFilter != null ? "Glob Filter: " + globFilter + "\n" : "");
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the prompt zone preference for this directory tree.
     * </p>
     */
    @Override
    public PromptZonePreference getPromptZonePreference() {
        return promptZonePreference;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Traverses the directory tree up to {@code maxDepth}, formatting a
     * token-optimized Markdown tree complete with file sizes, last-modified
     * dates, MIME types, and symlinks.
     * </p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        if (!Files.exists(rootPath) || !Files.isDirectory(rootPath)) {
            ragMessage.addTextPart(String.format("### Directory Tree: %s\n**Status**: Directory does not exist on disk at `%s`.\n",
                    getName(), rootPath));
            return;
        }

        TreeScanStats stats = new TreeScanStats();
        StringBuilder treeBuilder = new StringBuilder();

        PathMatcher matcher = (globFilter != null && !globFilter.isBlank())
                ? FileSystems.getDefault().getPathMatcher("glob:" + globFilter)
                : null;

        renderDirectoryRecursive(rootPath, 0, treeBuilder, stats, matcher);

        Instant rootLastMod = Files.getLastModifiedTime(rootPath).toInstant();

        StringBuilder header = new StringBuilder();
        header.append("### Directory Tree: ").append(getName()).append(" (`").append(rootPath).append("`)\n");
        header.append(String.format(
                "- **Total Files**: %,d | **Directories**: %,d | **Total Size**: %s | **Symlinks**: %,d | **Root Modified**: %s\n\n",
                stats.totalFiles,
                stats.totalDirectories,
                TextUtils.formatSize(stats.totalBytes),
                stats.totalSymlinks,
                TimeUtils.formatCompactTimestamp(rootLastMod)
        ));

        header.append("```\n");
        header.append("📂 ").append(rootPath.getFileName() != null ? rootPath.getFileName() : rootPath).append("/\n");
        header.append(treeBuilder);
        header.append("```\n");

        ragMessage.addTextPart(header.toString());
    }

    /**
     * Recursively traverses and renders an individual directory branch into
     * Markdown lines.
     *
     * @param dir The current directory being rendered.
     * @param depth The current recursion depth.
     * @param out The output StringBuilder.
     * @param stats The accumulator for total count metrics.
     * @param matcher Optional file glob matcher.
     */
    private void renderDirectoryRecursive(Path dir, int depth, StringBuilder out, TreeScanStats stats, PathMatcher matcher) {
        if (depth >= maxDepth) {
            String indent = "  ".repeat(depth + 1);
            out.append(indent).append("... [max depth reached]\n");
            return;
        }

        List<Path> entries = new ArrayList<>();
        try (Stream<Path> stream = Files.list(dir)) {
            entries = stream.collect(Collectors.toList());
        } catch (IOException e) {
            String indent = "  ".repeat(depth + 1);
            out.append(indent).append("⚠️ [Error reading directory: ").append(e.getMessage()).append("]\n");
            return;
        }

        // Sort: directories first (alphabetically), then files (alphabetically)
        entries.sort(Comparator
                .comparing((Path p) -> !Files.isDirectory(p))
                .thenComparing((Path p) -> p.getFileName() != null ? p.getFileName().toString().toLowerCase() : "")
        );

        String indent = "  ".repeat(depth + 1);

        for (Path entry : entries) {
            String fileName = entry.getFileName() != null ? entry.getFileName().toString() : entry.toString();

            if (Files.isDirectory(entry)) {
                if (DEFAULT_IGNORED_DIRS.contains(fileName)) {
                    continue; // Skip noise directories silently
                }
                stats.totalDirectories++;
                out.append(indent).append("📂 ").append(fileName).append("/\n");
                renderDirectoryRecursive(entry, depth + 1, out, stats, matcher);
            } else if (Files.isSymbolicLink(entry)) {
                stats.totalSymlinks++;
                String target;
                try {
                    target = Files.readSymbolicLink(entry).toString();
                } catch (IOException e) {
                    target = "unknown";
                }
                out.append(indent).append("🔗 ").append(fileName).append(" -> ").append(target).append(" [symlink]\n");
            } else {
                if (matcher != null && !matcher.matches(entry.getFileName())) {
                    continue; // Skip files not matching glob filter
                }

                stats.totalFiles++;
                long size = 0L;
                try {
                    size = Files.size(entry);
                    stats.totalBytes += size;
                } catch (IOException e) {
                    log.debug("Failed reading size for {}: {}", entry, e.getMessage());
                }

                String tsPart = TimeUtils.formatFileTimestamps(entry, showCreatedDate, showLastModified);

                String mime = "unknown";
                try {
                    mime = TikaUtils.detectMimeType(entry.toFile());
                } catch (Exception e) {
                    log.debug("Failed detecting MIME type for {}: {}", entry, e.getMessage());
                }

                out.append(indent).append("📄 ").append(fileName).append(" [")
                        .append(TextUtils.formatSize(size));
                if (!tsPart.isEmpty()) {
                    out.append(", ").append(tsPart);
                }
                out.append(", ").append(mime).append("]\n");
            }
        }
    }

    /**
     * Metrics accumulator for tree scanning.
     */
    private static class TreeScanStats {
        int totalFiles = 0;
        int totalDirectories = 0;
        int totalSymlinks = 0;
        long totalBytes = 0L;
    }
}
