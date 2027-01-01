/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.resources.handle;

import java.io.IOException;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Optional;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.resource.handle.ResourceHandle;
import uno.anahata.asi.ide.IdeAgiConfig;
import uno.anahata.asi.ide.tools.hints.AbstractHints;
import uno.anahata.asi.ide.tools.hints.HintInfo;
import uno.anahata.asi.ide.tools.vcs.AbstractVCS;
import uno.anahata.asi.ide.tools.vcs.HistoryEntry;
import uno.anahata.asi.ide.tools.vcs.VcsDiff;
import uno.anahata.asi.persistence.Rebindable;

/**
 * Universal abstract base class for IDE-integrated resource handles.
 * <p>
 * Bridges host IDE Virtual File Systems (such as NetBeans {@code FileObject}
 * and IntelliJ {@code VirtualFile}) to the Anahata resource pipeline.
 * Manages URI normalization, absolute filesystem paths, existence checks,
 * unsaved editor state detection ({@link #isModified()}), and contextual
 * prompt augmentation via {@link #getAnnex()}.
 * </p>
 * <p>
 * <b>VCS and Local History Integration:</b> Dynamically queries the session's active
 * {@link AbstractVCS} toolkit to supply live working-copy diffs and chronological
 * history snapshots directly to the prompt annex without coupling the core framework.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public abstract class IdeHandle extends ResourceHandle implements Rebindable {

    /**
     * The unique identifier URI for the resource.
     */
    @NonNull
    @Getter
    protected URI uri;

    /**
     * The absolute canonical filesystem path for local resources, or null if remote/archive.
     */
    @Getter
    protected String path;

    /**
     * Optional per-resource annex granularity scope override.
     */
    @Getter
    @Setter
    protected IdeHandleAnnexScope annexScope;

    /**
     * Monotonic in-memory generation counter incremented whenever this handle writes, moves,
     * rebinds, or receives an IDE filesystem/local-history change notification.
     */
    private transient volatile long annexGeneration = 0L;

    /**
     * Lazily resolved {@code .git} metadata directory for this handle's local filesystem path.
     */
    private transient volatile Path cachedGitDir;

    /**
     * Whether {@link #cachedGitDir} has been resolved for the current path.
     */
    private transient volatile boolean gitDirResolved = false;

    /**
     * Immutable snapshot holding the last ACID-validated VCS diff and history markdown sections.
     */
    private transient volatile CachedAnnex cachedAnnex;

    /**
     * Invalidates all cached VCS diff and history annex snapshots for this handle,
     * forcing a fresh evaluation on the next {@link #getAnnex()} call.
     */
    public void invalidateAnnexCache() {
        this.cachedAnnex = null;
        this.cachedGitDir = null;
        this.gitDirResolved = false;
        this.annexGeneration++;
    }

    /**
     * Returns an optional host-IDE modification stamp (such as an open editor document's
     * monotonic revision counter) included in the ACID annex cache key.
     * <p>
     * Subclasses may override this method to bind cache validity to native IDE VFS or
     * document modification counters. Defaults to {@code 0L}.
     * </p>
     *
     * @return The host IDE modification stamp.
     */
    protected long getIdeAnnexStamp() {
        return 0L;
    }

    /**
     * Lazily resolves and caches the owning {@code .git} metadata directory for this handle's
     * local path, re-validating if the directory was removed or relocated.
     *
     * @return The {@code .git} directory path, or {@code null} if outside a Git repository.
     */
    private Path resolveCachedGitDir() {
        if (path == null) {
            return null;
        }
        if (gitDirResolved) {
            Path dir = cachedGitDir;
            if (dir == null || Files.isDirectory(dir)) {
                return dir;
            }
        }
        Path resolved = GitRepoFingerprint.resolveGitDir(Paths.get(path));
        this.cachedGitDir = resolved;
        this.gitDirResolved = true;
        return resolved;
    }

    /**
     * Resolves the effective annex scope for this handle.
     *
     * @return The effective {@link IdeHandleAnnexScope}.
     */
    public IdeHandleAnnexScope getEffectiveAnnexScope() {
        if (annexScope != null) {
            return annexScope;
        }
        if (owner != null && owner.getAgi() != null && owner.getAgi().getConfig() instanceof IdeAgiConfig ideCfg) {
            if (ideCfg.getDefaultAnnexScope() != null) {
                return ideCfg.getDefaultAnnexScope();
            }
        }
        return new IdeHandleAnnexScope();
    }

    /**
     * Constructs a new IDE handle from a URI.
     *
     * @param uri The resource URI.
     */
    public IdeHandle(@NonNull URI uri) {
        setUri(uri);
    }

    /**
     * Constructs a new IDE handle from an absolute filesystem path.
     *
     * @param path The absolute path to the local file.
     */
    public IdeHandle(@NonNull String path) {
        this(Paths.get(path).toUri());
    }

    /**
     * Sets and normalizes the resource URI and derives the absolute filesystem path
     * for local files.
     *
     * @param uri The resource URI.
     */
    protected void setUri(URI uri) {
        if (uri != null && uri.getScheme() != null && uri.getScheme().equalsIgnoreCase("file")) {
            this.uri = Paths.get(uri).toUri();
            this.path = Paths.get(this.uri).toAbsolutePath().toString();
        } else {
            this.uri = uri;
            this.path = (uri != null) ? uri.getPath() : null;
        }
        invalidateAnnexCache();
    }

    /**
     * {@inheritDoc}
     * <p>
     * IDE handles always represent persistent physical or VFS resources, not memory-backed snippets.
     * </p>
     */
    @Override
    public boolean isVirtual() {
        return false;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Checks whether the underlying file has unsaved in-memory modifications
     * in an open editor tab of the host IDE.
     * </p>
     */
    @Override
    public abstract boolean isModified();

    /**
     * {@inheritDoc}
     * <p>
     * Resolves the HTML-formatted display name with authentic IDE Version Control
     * status colors or diagnostic annotations.
     * </p>
     */
    @Override
    public abstract String getHtmlDisplayName();

    /**
     * {@inheritDoc}
     * <p>
     * Persists content changes through the host IDE's editor or filesystem APIs
     * while labeling Local History snapshots with the provided reason.
     * </p>
     */
    @Override
    public abstract void write(String content, String reason) throws IOException;

    /**
     * {@inheritDoc}
     * <p>
     * Re-normalizes the URI and derived path after session deserialization.
     * </p>
     */
    @Override
    public void rebind() {
        super.rebind();
        if (uri != null && uri.getScheme() == null) {
            setUri(URI.create(uri.toString()));
        } else {
            setUri(uri);
        }
    }

    /**
     * Queries the session's active {@link AbstractVCS} toolkit to generate
     * a unified diff against the repository pristine base.
     *
     * @return A {@link VcsDiff} DTO, or null if clean, untracked, newly added, or unsupported.
     */
    public VcsDiff getDiffToHead() {
        if (owner == null || owner.getAgi() == null || path == null) {
            return null;
        }
        Optional<AbstractVCS> vcsOpt = owner.getAgi().getToolkit(AbstractVCS.class);
        if (vcsOpt.isPresent()) {
            try {
                return vcsOpt.get().getDiff(path, null);
            } catch (Exception e) {
                log.debug("Failed to get diff to head for {}: {}", path, e.getMessage());
            }
        }
        return null;
    }

    /**
     * Queries the session's active {@link AbstractVCS} toolkit to retrieve
     * recent VCS and Local History revisions.
     *
     * @param maxEntries Maximum number of history entries to return.
     * @return A list of {@link HistoryEntry} DTOs.
     */
    public List<HistoryEntry> getHistory(int maxEntries) {
        if (owner == null || owner.getAgi() == null || path == null) {
            return Collections.emptyList();
        }
        Optional<AbstractVCS> vcsOpt = owner.getAgi().getToolkit(AbstractVCS.class);
        if (vcsOpt.isPresent()) {
            try {
                return vcsOpt.get().getHistory(path, maxEntries);
            } catch (Exception e) {
                log.debug("Failed to get history for {}: {}", path, e.getMessage());
            }
        }
        return Collections.emptyList();
    }

    /**
     * Queries the session's active {@link AbstractHints} toolkit to retrieve
     * live code inspection diagnostics, warnings, and hints for this file.
     *
     * @return A list of {@link HintInfo} diagnostics, or empty if none or unsupported.
     */
    public List<HintInfo> getHints() {
        if (path == null) {
            return Collections.emptyList();
        }
        Optional<AbstractHints> hintsOpt = owner.getAgi().getToolkit(AbstractHints.class);
        if (hintsOpt.isPresent()) {
            try {
                return hintsOpt.get().getFileHints(path);
            } catch (Exception e) {
                log.debug("Failed to get hints for {}: {}", path, e.getMessage());
            }
        }
        return Collections.emptyList();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Aggregates live VCS diff to pristine base,
     * live code inspection hints, and recent commit/local history into the resource prompt annex.
     * VCS diff and recent history sections are backed by an ACID-transactional cache keyed on
     * file timestamp/size, unsaved editor state, IDE document stamp, local invalidation generation,
     * active annex scope, and {@link GitRepoFingerprint}. Static code inspection hints are always
     * evaluated live because edits in other files can introduce diagnostics without touching this file.
     * </p>
     */
    @Override
    public List<String> getAnnex() {
        List<String> annex = new ArrayList<>();
        IdeHandleAnnexScope scope = getEffectiveAnnexScope();

        boolean modified = isModified();
        boolean vcsPresent = owner != null && owner.getAgi() != null
                && owner.getAgi().getToolkit(AbstractVCS.class).isPresent();
        GitRepoFingerprint gitFingerprint = (path != null) ? GitRepoFingerprint.capture(resolveCachedGitDir()) : null;
        AnnexCacheKey currentKey = (gitFingerprint != null)
                ? new AnnexCacheKey(
                        path,
                        exists(),
                        getLastModified(),
                        length(),
                        modified,
                        getIdeAnnexStamp(),
                        annexGeneration,
                        vcsPresent,
                        scope.isDiffToHead(),
                        scope.getHistoryItems(),
                        gitFingerprint)
                : null;

        CachedAnnex snapshot = this.cachedAnnex;
        AnnexCacheKey nextDiffKey = snapshot != null ? snapshot.diffKey() : null;
        String nextDiffMd = snapshot != null ? snapshot.diffMarkdown() : null;
        AnnexCacheKey nextHistoryKey = snapshot != null ? snapshot.historyKey() : null;
        String nextHistoryMd = snapshot != null ? snapshot.historyMarkdown() : null;
        boolean cacheUpdated = false;

        if (isTextual()) {
            if (scope.isDiffToHead()) {
                String diffMd;
                if (currentKey != null && !modified && currentKey.equals(nextDiffKey) && nextDiffMd != null) {
                    diffMd = nextDiffMd;
                } else {
                    VcsDiff diff = getDiffToHead();
                    diffMd = (diff != null && diff.hasChanges() && !diff.isNewFile()) ? diff.toMarkdown() : "";
                    if (currentKey != null && !modified) {
                        nextDiffKey = currentKey;
                        nextDiffMd = diffMd;
                        cacheUpdated = true;
                    }
                }
                if (!diffMd.isEmpty()) {
                    annex.add(diffMd);
                }
            }
            if (scope.isIncludeHints()) {
                List<HintInfo> hints = getHints();
                if (!hints.isEmpty()) {
                    String hintsMd = HintInfo.toMarkdown(hints);
                    if (hintsMd != null && !hintsMd.isBlank()) {
                        annex.add(hintsMd);
                    }
                }
            }
        }
        if (scope.getHistoryItems() > 0) {
            String historyMd;
            if (currentKey != null && currentKey.equals(nextHistoryKey) && nextHistoryMd != null) {
                historyMd = nextHistoryMd;
            } else {
                List<HistoryEntry> history = getHistory(scope.getHistoryItems());
                if (history != null && !history.isEmpty()) {
                    String md = HistoryEntry.toMarkdownTable(getName(), history);
                    historyMd = (md != null && !md.isBlank())
                            ? "### Recent History (`" + getName() + "`):\n" + md
                            : "";
                } else {
                    historyMd = "";
                }
                if (currentKey != null) {
                    nextHistoryKey = currentKey;
                    nextHistoryMd = historyMd;
                    cacheUpdated = true;
                }
            }
            if (!historyMd.isEmpty()) {
                annex.add(historyMd);
            }
        }

        if (cacheUpdated) {
            this.cachedAnnex = new CachedAnnex(nextDiffKey, nextDiffMd, nextHistoryKey, nextHistoryMd);
        }

        return annex;
    }

    /**
     * Immutable ACID cache key capturing all file, editor, IDE, scope, and Git repository
     * dimensions that determine a resource's VCS diff and chronological history annex.
     *
     * @param path Canonical local filesystem path.
     * @param exists Whether the file currently exists.
     * @param lastModified File last-modified timestamp in epoch milliseconds.
     * @param length File size in bytes.
     * @param modified Whether the file has unsaved editor buffer changes.
     * @param ideStamp Host IDE VFS/document modification stamp.
     * @param generation Monotonic handle invalidation generation.
     * @param vcsPresent Whether an {@link AbstractVCS} toolkit is registered in the session.
     * @param diffToHeadEnabled Whether working-tree diff is enabled in scope.
     * @param historyItems Configured maximum history entries.
     * @param gitFingerprint Point-in-time Git repository fingerprint.
     */
    private record AnnexCacheKey(
            String path,
            boolean exists,
            long lastModified,
            long length,
            boolean modified,
            long ideStamp,
            long generation,
            boolean vcsPresent,
            boolean diffToHeadEnabled,
            int historyItems,
            GitRepoFingerprint gitFingerprint) {
    }

    /**
     * Immutable thread-safe holder for cached VCS diff and history annex markdown strings.
     *
     * @param diffKey Validated key for {@code diffMarkdown}.
     * @param diffMarkdown Cached diff markdown, or empty string when clean.
     * @param historyKey Validated key for {@code historyMarkdown}.
     * @param historyMarkdown Cached recent history markdown, or empty string when none.
     */
    private record CachedAnnex(
            AnnexCacheKey diffKey,
            String diffMarkdown,
            AnnexCacheKey historyKey,
            String historyMarkdown) {
    }
}
