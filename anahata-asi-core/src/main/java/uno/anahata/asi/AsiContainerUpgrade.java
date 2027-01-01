/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi;

import java.io.IOException;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Stream;
import lombok.extern.slf4j.Slf4j;

/**
 * Service orchestrator for discovering predecessor ASI container installations and migrating persistent settings.
 * <p>
 * Evaluates sibling version directories in the host application working directory (e.g. {@code ~/.anahata/asi/netbeans/}),
 * identifies genuine prior container directories while ignoring non-version folders (like {@code screenshots} or {@code scratch}),
 * and migrates serialized {@code *.kryo} provider configurations, templates, and sessions.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class AsiContainerUpgrade {

    /**
     * Checks if a directory is a genuine Anahata ASI container directory holding settings.
     * <p>
     * A directory is recognized as an ASI container if it contains an {@code anahata.asi.properties} metadata file,
     * or (as a legacy fallback for pre-1.2.0 versions) if it contains a {@code providers}, {@code templates},
     * or {@code sessions} subdirectory containing at least one {@code *.kryo} entity file.
     * </p>
     *
     * @param dir The candidate directory path to inspect.
     * @return {@code true} if the directory contains ASI container data, {@code false} otherwise.
     */
    public static boolean isContainerDirectory(Path dir) {
        if (dir == null || !Files.isDirectory(dir)) {
            return false;
        }

        // Tier 1: Authoritative metadata file check
        if (AsiContainerProperties.exists(dir)) {
            return true;
        }

        // Tier 2: Legacy fallback check for pre-1.2.0 directories
        return hasKryoFiles(dir.resolve("providers"))
                || hasKryoFiles(dir.resolve("templates"))
                || hasKryoFiles(dir.resolve("sessions"));
    }

    /**
     * Inspects a directory tree (up to depth 3) to determine if it exists and
     * contains at least one {@code *.kryo} file, covering both legacy flat
     * layouts and per-entity directory layouts ({@code active/<id>/<id>.kryo}).
     *
     * @param dir The directory to inspect.
     * @return {@code true} if at least one regular {@code *.kryo} file is
     * present.
     */
    private static boolean hasKryoFiles(Path dir) {
        if (!Files.isDirectory(dir)) {
            return false;
        }
        try (Stream<Path> stream = Files.walk(dir, 3)) {
            return stream.anyMatch(p -> Files.isRegularFile(p) && p.toString().endsWith(".kryo"));
        } catch (IOException e) {
            log.debug("Could not walk directory {}: {}", dir, e.getMessage());
            return false;
        }
    }

    /**
     * Scans the base host application directory for predecessor version directories older than the running version.
     * <p>
     * Only considers directories whose names parse to a valid {@link Version}, are strictly older than {@code currentVersion},
     * and contain genuine container settings (verified via {@link #isContainerDirectory(Path)}). Returns the highest
     * predecessor version directory found.
     * </p>
     *
     * @param baseDir The parent host application directory (e.g. {@code ~/.anahata/asi/netbeans/}).
     * @param currentVersion The active container version to compare against.
     * @return An {@link Optional} containing the path to the immediate predecessor container directory, or empty if none found.
     */
    public static Optional<Path> findPredecessor(Path baseDir, Version currentVersion) {
        if (baseDir == null || currentVersion == null || !Files.isDirectory(baseDir)) {
            return Optional.empty();
        }

        List<Path> candidates = new ArrayList<>();
        try (DirectoryStream<Path> ds = Files.newDirectoryStream(baseDir, Files::isDirectory)) {
            for (Path subDir : ds) {
                String folderName = subDir.getFileName().toString();
                Optional<Version> parsedOpt = Version.parse(folderName);
                if (parsedOpt.isPresent()) {
                    Version v = parsedOpt.get();
                    if (v.isOlderThan(currentVersion) && isContainerDirectory(subDir)) {
                        candidates.add(subDir);
                    }
                }
            }
        } catch (IOException e) {
            log.warn("Could not scan base directory for predecessor versions {}: {}", baseDir, e.getMessage());
            return Optional.empty();
        }

        if (candidates.isEmpty()) {
            return Optional.empty();
        }

        // Sort descending by Version to locate the highest predecessor
        candidates.sort((p1, p2) -> {
            Version v1 = Version.parse(p1.getFileName().toString()).orElseThrow();
            Version v2 = Version.parse(p2.getFileName().toString()).orElseThrow();
            return v2.compareTo(v1);
        });

        return Optional.of(candidates.get(0));
    }

    /**
     * Migrates persistent settings from a source predecessor container
     * directory to the target container directory.
     * <p>
     * Copies flat {@code *.kryo} files from {@code providers/}, legacy flat
     * {@code *.kryo} files from {@code templates/} and {@code sessions/}, and
     * recursively migrates per-entity directory trees under
     * {@code templates/active/}, {@code sessions/active/}, and
     * {@code sessions/saved/} (preserving {@code just-in-case.txt} backups and
     * per-session artifacts while omitting {@code disposed/} and
     * {@code unloadable/}).</p>
     *
     * @param targetDir The destination container directory.
     * @param sourceDir The predecessor container directory.
     * @return The total number of files migrated.
     * @throws java.io.IOException If copying files fails.
     */
    public static int copySettings(Path sourceDir, Path targetDir) throws IOException {
        if (sourceDir == null || targetDir == null) {
            throw new IllegalArgumentException("sourceDir and targetDir cannot be null");
        }
        if (!Files.isDirectory(sourceDir)) {
            throw new IOException("Source directory does not exist: " + sourceDir);
        }

        int count = 0;
        count += copyKryoFiles(sourceDir.resolve("providers"), targetDir.resolve("providers"));

        // Templates: legacy flat .kryo + new active/<id>/ directory layout (skip disposed & unloadable)
        count += copyKryoFiles(sourceDir.resolve("templates"), targetDir.resolve("templates"));
        count += copyDirectoryTree(sourceDir.resolve("templates").resolve("active"),
                targetDir.resolve("templates").resolve("active"));

        // Sessions: legacy flat .kryo + new active/<uuid>/ and saved/<uuid>/ directory layouts (skip disposed & unloadable)
        count += copyKryoFiles(sourceDir.resolve("sessions"), targetDir.resolve("sessions"));
        count += copyDirectoryTree(sourceDir.resolve("sessions").resolve("active"),
                targetDir.resolve("sessions").resolve("active"));
        count += copyDirectoryTree(sourceDir.resolve("sessions").resolve("saved"),
                targetDir.resolve("sessions").resolve("saved"));

        log.info("Migrated {} settings entity files from {} to {}", count, sourceDir, targetDir);
        return count;
    }

    /**
     * Copies all regular {@code *.kryo} files from a source directory to a destination directory.
     *
     * @param source The source directory.
     * @param target The target destination directory.
     * @return The count of files copied.
     * @throws IOException If file I/O fails.
     */
    private static int copyKryoFiles(Path source, Path target) throws IOException {
        if (!Files.isDirectory(source)) {
            return 0;
        }
        if (!Files.exists(target)) {
            Files.createDirectories(target);
        }

        int copied = 0;
        try (Stream<Path> stream = Files.list(source)) {
            List<Path> files = stream.filter(p -> !Files.isDirectory(p) && p.toString().endsWith(".kryo")).toList();
            for (Path file : files) {
                Path dest = target.resolve(file.getFileName());
                Files.copy(file, dest, StandardCopyOption.REPLACE_EXISTING);
                copied++;
            }
        }
        return copied;
    }

    /**
     * Recursively copies an entire directory tree (such as
     * {@code sessions/active/}, {@code sessions/saved/}, or
     * {@code templates/active/}) from {@code source} to {@code target},
     * preserving nested per-entity subdirectories and companion files.
     *
     * @param source The source root directory.
     * @param target The target root directory.
     * @return The number of regular files copied.
     * @throws java.io.IOException If directory traversal or file copying fails.
     */
    private static int copyDirectoryTree(Path source, Path target) throws IOException {
        if (!Files.isDirectory(source)) {
            return 0;
        }
        AtomicInteger copied = new AtomicInteger(0);
        try (Stream<Path> walk = Files.walk(source)) {
            List<Path> entries = walk.toList();
            for (Path entry : entries) {
                Path rel = source.relativize(entry);
                Path dest = target.resolve(rel);
                if (Files.isDirectory(entry)) {
                    Files.createDirectories(dest);
                } else if (Files.isRegularFile(entry)) {
                    if (dest.getParent() != null) {
                        Files.createDirectories(dest.getParent());
                    }
                    Files.copy(entry, dest, StandardCopyOption.REPLACE_EXISTING);
                    copied.incrementAndGet();
                }
            }
        }
        return copied.get();
    }
}
