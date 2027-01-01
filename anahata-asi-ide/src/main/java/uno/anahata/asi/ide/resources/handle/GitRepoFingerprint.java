/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.resources.handle;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.BasicFileAttributes;
import lombok.extern.slf4j.Slf4j;

/**
 * Immutable, low-overhead filesystem fingerprint of a Git repository's transactional state.
 * <p>
 * Captures the exact Git metadata files that govern working-tree diffs and commit history
 * ({@code HEAD}, the resolved branch ref SHA, {@code packed-refs}, {@code index}, and any
 * in-progress merge/rebase/cherry-pick head pointers) using a handful of microsecond-scale
 * {@link Files} reads and {@code stat} checks. Supports standard {@code .git} directories
 * as well as Git worktrees and submodules whose {@code .git} entry is a {@code gitdir:} pointer file.
 * </p>
 *
 * @param headContent Raw trimmed content of {@code .git/HEAD} (symbolic ref or detached commit SHA).
 * @param resolvedRefSha Commit SHA read from the loose ref referenced by {@code HEAD}, or empty if packed/detached.
 * @param packedRefsStamp Modification time and size stamp of {@code packed-refs}, or empty if absent.
 * @param indexStamp Modification time and size stamp of {@code .git/index}, or empty if absent.
 * @param operationHeadsStamp Combined stamps of {@code MERGE_HEAD}, {@code REBASE_HEAD}, and {@code CHERRY_PICK_HEAD}.
 * @author anahata
 */
@Slf4j
public record GitRepoFingerprint(
        String headContent,
        String resolvedRefSha,
        String packedRefsStamp,
        String indexStamp,
        String operationHeadsStamp) {

    /**
     * Walks upward from the given file path to locate the owning Git metadata directory ({@code .git}).
     * <p>
     * Handles both standard {@code .git} directories and worktree/submodule {@code .git} pointer files
     * containing {@code gitdir: <path>}.
     * </p>
     *
     * @param filePath The absolute filesystem path of a resource file.
     * @return The resolved Git metadata directory path, or {@code null} if the file is not inside a Git repository.
     */
    public static Path resolveGitDir(Path filePath) {
        if (filePath == null) {
            return null;
        }
        Path current = filePath.toAbsolutePath().normalize().getParent();
        while (current != null) {
            Path dotGit = current.resolve(".git");
            if (Files.isDirectory(dotGit)) {
                return dotGit;
            }
            if (Files.isRegularFile(dotGit)) {
                try {
                    String line = Files.readString(dotGit, StandardCharsets.UTF_8).trim();
                    if (line.startsWith("gitdir:")) {
                        String rawTarget = line.substring("gitdir:".length()).trim();
                        Path resolved = current.resolve(rawTarget).normalize();
                        if (Files.isDirectory(resolved)) {
                            return resolved;
                        }
                    }
                } catch (IOException e) {
                    log.debug("Failed reading .git pointer file at {}: {}", dotGit, e.getMessage());
                    return null;
                }
            }
            current = current.getParent();
        }
        return null;
    }

    /**
     * Captures an ACID-consistent point-in-time fingerprint of the given Git metadata directory.
     * <p>
     * Returns {@code null} if {@code gitDir} is missing or transiently unreadable so callers
     * fail safe by falling back to live VCS evaluation.
     * </p>
     *
     * @param gitDir The resolved {@code .git} metadata directory.
     * @return A {@link GitRepoFingerprint}, or {@code null} if unreadable.
     */
    public static GitRepoFingerprint capture(Path gitDir) {
        if (gitDir == null || !Files.isDirectory(gitDir)) {
            return null;
        }
        try {
            Path headFile = gitDir.resolve("HEAD");
            if (!Files.isRegularFile(headFile)) {
                return null;
            }
            String headContent = Files.readString(headFile, StandardCharsets.UTF_8).trim();
            Path commonDir = resolveCommonDir(gitDir);

            String resolvedRefSha = "";
            if (headContent.startsWith("ref:")) {
                String refRelPath = headContent.substring("ref:".length()).trim();
                Path looseRef = gitDir.resolve(refRelPath);
                if (!Files.isRegularFile(looseRef) && !commonDir.equals(gitDir)) {
                    looseRef = commonDir.resolve(refRelPath);
                }
                if (Files.isRegularFile(looseRef)) {
                    resolvedRefSha = Files.readString(looseRef, StandardCharsets.UTF_8).trim();
                }
            }

            String packedRefsStamp = statStamp(commonDir.resolve("packed-refs"));
            String indexStamp = statStamp(gitDir.resolve("index"));
            String opHeads = statStamp(gitDir.resolve("MERGE_HEAD"))
                    + "|" + statStamp(gitDir.resolve("REBASE_HEAD"))
                    + "|" + statStamp(gitDir.resolve("CHERRY_PICK_HEAD"));

            return new GitRepoFingerprint(headContent, resolvedRefSha, packedRefsStamp, indexStamp, opHeads);
        } catch (IOException e) {
            log.debug("Could not capture Git fingerprint for {}: {}", gitDir, e.getMessage());
            return null;
        }
    }

    /**
     * Resolves the shared Git common directory for worktrees (via {@code commondir}),
     * defaulting to {@code gitDir} for standard repositories.
     *
     * @param gitDir The per-worktree or primary {@code .git} directory.
     * @return The resolved common Git directory.
     */
    private static Path resolveCommonDir(Path gitDir) {
        Path commonDirFile = gitDir.resolve("commondir");
        if (Files.isRegularFile(commonDirFile)) {
            try {
                String rel = Files.readString(commonDirFile, StandardCharsets.UTF_8).trim();
                if (!rel.isEmpty()) {
                    Path candidate = gitDir.resolve(rel).normalize();
                    if (Files.isDirectory(candidate)) {
                        return candidate;
                    }
                }
            } catch (IOException e) {
                log.debug("Could not read Git commondir at {}: {}", commonDirFile, e.getMessage());
            }
        }
        return gitDir;
    }

    /**
     * Computes a compact {@code lastModifiedMillis:sizeBytes} filesystem stat stamp for a file,
     * returning an empty string if the file does not exist.
     *
     * @param file The file path to stat.
     * @return The stat stamp string, or empty if absent.
     */
    private static String statStamp(Path file) {
        if (!Files.isRegularFile(file)) {
            return "";
        }
        try {
            BasicFileAttributes attrs = Files.readAttributes(file, BasicFileAttributes.class);
            return attrs.lastModifiedTime().toMillis() + ":" + attrs.size();
        } catch (IOException e) {
            return "";
        }
    }
}
