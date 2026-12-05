/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.resource;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Collectors;
import lombok.Getter;
import lombok.NonNull;
import lombok.RequiredArgsConstructor;
import lombok.Setter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.persistence.Rebindable;
import uno.anahata.asi.agi.resource.handle.ResourceHandle;
import uno.anahata.asi.agi.resource.ResourceRole;

/**
 * The next-generation V2 Resource Manager.
 * <p>
 * This manager is URI-centric and capability-based. It orchestrates V2
 * {@link Resource} instances, providing a reactive and unified context source
 * for the AI model. It fires property change events to maintain UI
 * synchronization.
 * </p>
 */
@Slf4j
@Getter
@RequiredArgsConstructor
public class ResourceManager extends BasicPropertyChangeSource implements Rebindable, ContextProvider {

    /**
     * The parent agi session.
     */
    private final Agi agi;

    /**
     * Registry of V2 resources, keyed by UUID.
     */
    private final Map<String, Resource> resources = new LinkedHashMap<>();

    /**
     * Registry of live directory tree context providers, keyed by canonical normalized root path.
     */
    private final Map<Path, DirectoryTreeContextProvider> directoryTrees = new LinkedHashMap<>();

    /**
     * Whether this manager is currently providing context augmentation.
     */
    @Setter
    private boolean providing = true;

    /**
     * Registers a new V2 resource, making it managed by the framework.
     *
     * @param resource The resource to register. Must not be null.
     * @param registeredBy A string describing who registered the resource.
     */
    public void register(@NonNull Resource resource, String registeredBy) {
        registerAll(Collections.singletonList(resource), registeredBy);
    }

    /**
     * Registers multiple resources in a single atomic operation.
     * <p>
     * This method filters out any resources whose URI is already registered to
     * prevent duplicates. It performs the update within a synchronized block
     * and fires exactly ONE property change event to maintain UI performance.
     * </p>
     *
     * @param toRegister The collection of resources to register. Must not be
     * null.
     * @param registeredBy A string describing who registered the resources.
     */
    public void registerAll(@NonNull Collection<Resource> toRegister, String registeredBy) {
        if (toRegister.isEmpty()) {
            return;
        }

        List<Resource> added = new ArrayList<>();
        synchronized (resources) {
            for (Resource res : toRegister) {
                String uri = res.getHandle().getUri().toString();
                if (findByUri(uri).isEmpty()) {

                    // Authoritative Registration Metadata
                    res.setAgi(agi);
                    res.setRegistrationTime(System.currentTimeMillis());
                    res.setDescription(registeredBy);

                    try {
                        res.reloadIfNeeded();
                    } catch (Exception ex) {
                        log.warn("Initial load of resource {} failed: {}", res.getName(), ex.getMessage());
                    }

                    resources.put(res.getId(), res);
                    added.add(res);
                    log.info("Registered V2 resource: {} ({}) [By: {}]", res.getName(), res.getId(), registeredBy);
                } else {
                    log.debug("Skipping duplicate resource registration for URI: {}", uri);
                }
            }
        }

        if (!added.isEmpty()) {
            propertyChangeSupport.firePropertyChange("resources", null, getResourcesList());
        }
    }

    /**
     * Unregisters a resource and cleans up its handle.
     *
     * @param id The resource UUID.
     * @return the Resource unregistered or null
     */
    public Resource unregister(@NonNull String id) {
        Resource res;
        synchronized (resources) {
            res = resources.remove(id);
        }
        if (res != null) {
            res.dispose();
            log.info("Unregistered V2 resource: {} ({})", res.getName(), id);
            propertyChangeSupport.firePropertyChange("resources", null, getResourcesList());
        }
        return res;
    }

    /**
     * Unregisters multiple resources in a single operation and fires a single
     * refresh event.
     *
     * @param ids The collection of resource UUIDs to unregister.
     * @return The list of successfully unregistered resources.
     */
    public List<Resource> unregisterAll(@NonNull Collection<String> ids) {
        if (ids.isEmpty()) {
            return Collections.emptyList();
        }

        List<Resource> unregistered = new ArrayList<>();
        synchronized (resources) {
            for (String id : ids) {
                Resource res = resources.remove(id);
                if (res != null) {
                    res.dispose();
                    unregistered.add(res);
                    log.info("Unregistered V2 resource: {} ({})", res.getName(), id);
                } else {
                    log.error("Failed to unregister resource: UUID '{}' not found.", id);
                }
            }
        }

        if (!unregistered.isEmpty()) {
            propertyChangeSupport.firePropertyChange("resources", null, getResourcesList());
        }
        return unregistered;
    }

    /**
     * Sets the providing flag for multiple resources in a single atomic batch
     * pass, firing a single consolidated change event to eliminate UI cascades.
     *
     * @param resourceIds The collection of resource UUIDs to update.
     * @param providing True to enable context contribution, false to disable.
     * @return The list of resources whose providing status was changed.
     */
    public List<Resource> setProviding(Collection<String> resourceIds, boolean providing) {
        if (resourceIds == null || resourceIds.isEmpty()) {
            return Collections.emptyList();
        }

        List<Resource> modified = new ArrayList<>();
        synchronized (resources) {
            for (String id : resourceIds) {
                Resource res = resources.get(id);
                if (res != null && res.isProviding() != providing) {
                    res.setProviding(providing, false);
                    modified.add(res);
                }
            }
        }

        if (!modified.isEmpty()) {
            propertyChangeSupport.firePropertyChange("resourcesProviding", null, modified);
            propertyChangeSupport.firePropertyChange("resources", null, getResourcesList());
        }
        return modified;
    }

    /**
     * Returns an unmodifiable list of currently managed resources.
     *
     * @return an unmodifiable list of all managed resources.
     */
    public List<Resource> getResourcesList() {
        synchronized (resources) {
            return Collections.unmodifiableList(new ArrayList<>(resources.values()));
        }
    }

    /**
     * Finds a managed resource by its URI.
     *
     * @param uri The URI to search for.
     * @return Optional containing the resource.
     */
    public Optional<Resource> findByUri(@NonNull String uri) {
        String search = normalizeUri(uri);
        synchronized (resources) {
            List<Resource> matches = resources.values().stream()
                    .filter(r -> normalizeUri(r.getHandle().getUri().toString()).equals(search))
                    .collect(Collectors.toList());
            if (matches.size() > 1) {
                throw new IllegalStateException("Multiple resources found with the same URI: " + uri + "\nUse the UUID method to disambiguate");
            }
            return matches.isEmpty() ? Optional.empty() : Optional.of(matches.get(0));
        }
    }

    /**
     * Normalizes a file URI string to the standard triple-slash format
     * (file:///) while preserving UNC paths (file://host).
     *
     * @param uri The URI string to normalize.
     * @return The normalized URI string.
     */
    private String normalizeUri(String uri) {
        if (uri.startsWith("file://") && !uri.startsWith("file:///")) {
            return uri; // Keep UNC paths as is
        }
        return uri.replaceFirst("^file:/+", "file:///");
    }

    /**
     * Finds a managed resource by its physical path.
     *
     * @param path The absolute path to search for.
     * @return Optional containing the resource if found.
     */
    public Optional<Resource> findByPath(@NonNull String path) {
        return findByUri(Paths.get(path).toUri().toString());
    }

    /**
     * Finds all managed resources residing under a given filesystem path.
     * <p>
     * If the path is a directory, finds all resources residing within that directory
     * subtree recursively. If the path is a file, checks for an exact match.
     * </p>
     *
     * @param path The filesystem path to check.
     * @return A list of matching managed resources under the path.
     */
    public List<Resource> findUnderPath(@NonNull Path path) {
        Path absPath = path.toAbsolutePath().normalize();
        if (!Files.isDirectory(absPath)) {
            return findByPath(absPath.toString()).map(Collections::singletonList).orElse(Collections.emptyList());
        }

        String folderPrefix = absPath.toString().replace('\\', '/');
        String normalizedPrefix = folderPrefix.endsWith("/") ? folderPrefix : folderPrefix + "/";
        if (!normalizedPrefix.startsWith("/")) {
            normalizedPrefix = "/" + normalizedPrefix;
        }

        final String prefix = normalizedPrefix;
        return getResourcesList().stream()
                .filter(r -> {
                    String rPath = r.getHandle().getUri().getPath();
                    if (rPath == null) {
                        return false;
                    }
                    String normRPath = rPath.startsWith("/") ? rPath : "/" + rPath;
                    return normRPath.startsWith(prefix);
                })
                .collect(Collectors.toList());
    }

    /**
     * Finds the UUID of a managed resource by its URI.
     *
     * @param uri The URI to search for.
     * @return The UUID of the resource, or null if not found.
     */
    public String getUuidByUri(@NonNull String uri) {
        return findByUri(uri).map(Resource::getId).orElse(null);
    }

    /**
     * Finds a managed resource by its uuid
     *
     * @param uuid of the resource
     * @return the resources or null
     */
    public Resource get(@NonNull String uuid) {
        return resources.get(uuid);
    }

    /**
     * Registers multiple filesystem paths as managed resources.
     *
     * @param paths The list of paths to register.
     * @param registeredBy A description of the origin.
     * @return The list of created resources.
     */
    public List<Resource> registerPaths(@NonNull List<Path> paths, String registeredBy) {
        List<Resource> toRegister = new ArrayList<>();
        for (Path p : paths) {
            ResourceHandle handle = agi.getConfig().createResourceHandle(p.toUri());
            Resource resource = new Resource(handle);
            toRegister.add(resource);
        }
        registerAll(toRegister, registeredBy);
        return toRegister;
    }

    /**
     * Registers a pre-created resource handle directly.
     * <p>
     * <b>Technical Purity:</b> This convenience method avoids redundant handle
     * creation cycles when a host-aware toolkit (like NetBeans) already has an
     * authoritative object (like a FileObject).
     * </p>
     *
     * @param handle The source handle.
     * @param registeredBy A description of the origin.
     * @return The created and registered Resource orchestrator.
     */
    public Resource registerHandle(@NonNull ResourceHandle handle, String registeredBy) {
        Resource res = new Resource(handle);
        register(res, registeredBy);
        return res;
    }

    /**
     * Registers a new live directory tree context provider with subtree containment normalization.
     * <p>
     * 1. <b>Ancestor Check</b>: If an existing registered tree is an ancestor of {@code path},
     * the new directory is already subsumed by the parent, so registration is skipped and the existing tree is returned.<br>
     * 2. <b>Descendant Collapse</b>: If {@code path} is an ancestor of one or more existing registered trees,
     * those child trees are automatically unregistered and replaced by the new root parent tree.
     * </p>
     *
     * @param path The directory path to register. Must be an existing directory.
     * @param maxDepth The maximum recursion depth (defaults to 6 if {@code <= 0}).
     * @param globFilter An optional file glob filter (e.g. "*.pdf"), or null.
     * @return The registered or existing DirectoryTreeContextProvider.
     */
    public DirectoryTreeContextProvider registerDirectoryTree(@NonNull Path path, int maxDepth, String globFilter) {
        Path norm = path.toAbsolutePath().normalize();
        if (!Files.isDirectory(norm)) {
            throw new IllegalArgumentException("Path is not a directory: " + norm);
        }

        synchronized (directoryTrees) {
            // 1. Ancestor Check: is norm already covered by an existing tree?
            for (Map.Entry<Path, DirectoryTreeContextProvider> entry : directoryTrees.entrySet()) {
                Path existing = entry.getKey();
                if (norm.startsWith(existing)) {
                    log.info("Directory '{}' is already subsumed by registered parent directory tree '{}'", norm, existing);
                    return entry.getValue();
                }
            }

            // 2. Descendant Collapse: does norm subsume any existing trees?
            List<Path> toCollapse = new ArrayList<>();
            for (Path existing : directoryTrees.keySet()) {
                if (existing.startsWith(norm) && !existing.equals(norm)) {
                    toCollapse.add(existing);
                }
            }
            for (Path child : toCollapse) {
                DirectoryTreeContextProvider removed = directoryTrees.remove(child);
                log.info("Collapsed child directory tree '{}' into new parent '{}'", child, norm);
            }

            DirectoryTreeContextProvider provider = new DirectoryTreeContextProvider(this, norm, maxDepth, globFilter);
            directoryTrees.put(norm, provider);
            log.info("Registered DirectoryTreeContextProvider for: {}", norm);
            propertyChangeSupport.firePropertyChange("directoryTrees", null, getDirectoryTrees());
            return provider;
        }
    }

    /**
     * Unregisters an existing directory tree context provider.
     *
     * @param path The directory path to unregister.
     * @return The removed provider, or null if not found.
     */
    public DirectoryTreeContextProvider unregisterDirectoryTree(@NonNull Path path) {
        Path norm = path.toAbsolutePath().normalize();
        DirectoryTreeContextProvider removed;
        synchronized (directoryTrees) {
            removed = directoryTrees.remove(norm);
        }
        if (removed != null) {
            log.info("Unregistered DirectoryTreeContextProvider for: {}", norm);
            propertyChangeSupport.firePropertyChange("directoryTrees", null, getDirectoryTrees());
        }
        return removed;
    }

    /**
     * Updates an existing directory tree's max depth or glob filter without unloading it.
     *
     * @param path The directory path of the tree to update.
     * @param maxDepth Optional new max depth, or null to leave unchanged.
     * @param globFilter Optional new glob filter, or null to leave unchanged.
     * @return The updated DirectoryTreeContextProvider.
     */
    public DirectoryTreeContextProvider updateDirectoryTree(@NonNull Path path, Integer maxDepth, String globFilter) {
        Path norm = path.toAbsolutePath().normalize();
        synchronized (directoryTrees) {
            DirectoryTreeContextProvider provider = directoryTrees.get(norm);
            if (provider == null) {
                throw new IllegalArgumentException("No directory tree registered for path: " + norm);
            }
            if (maxDepth != null && maxDepth > 0) {
                provider.setMaxDepth(maxDepth);
            }
            if (globFilter != null) {
                provider.setGlobFilter(globFilter.isBlank() ? null : globFilter.trim());
            }
            log.info("Updated DirectoryTreeContextProvider for: {} [maxDepth={}, globFilter={}]", norm, provider.getMaxDepth(), provider.getGlobFilter());
            propertyChangeSupport.firePropertyChange("directoryTrees", null, getDirectoryTrees());
            return provider;
        }
    }

    /**
     * Returns an unmodifiable list of all currently registered directory tree context providers.
     *
     * @return List of active directory tree providers.
     */
    public List<DirectoryTreeContextProvider> getDirectoryTrees() {
        synchronized (directoryTrees) {
            return Collections.unmodifiableList(new ArrayList<>(directoryTrees.values()));
        }
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public List<ContextProvider> getChildrenProviders() {
        List<ContextProvider> children = new ArrayList<>();
        synchronized (resources) {
            children.addAll(resources.values());
        }
        synchronized (directoryTrees) {
            children.addAll(directoryTrees.values());
        }
        return children;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void rebind() {
        log.info("Rebinding ResourceManager for session: {}", agi.getConfig().getSessionId());
        super.rebind();
    }

    /**
     * {@inheritDoc} Injects a summary of disabled V2 resources into the RAG
     * message.
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        // 1. Managed Resources Catalog Table (Sorted by URI, includes UUID + lastModified primary key, Mime, Writable, and providing status)
        List<Resource> allResources = new ArrayList<>(getResourcesList());
        allResources.sort(Comparator.comparing(r -> r.getHandle().getUri().toString()));

        if (!allResources.isEmpty()) {
            StringBuilder sb = new StringBuilder("### Managed Resources Catalog\n");
            sb.append("| Name | UUID | Last Modified | URI | Mime | Writable | Role | Prompt Zone | Providing | Policy | Tokens | % Visible |\n");
            sb.append("|---|---|---|---|---|---|---|---|---|---|---|---|\n");
            for (Resource r : allResources) {
                int tokens = r.getRole() == ResourceRole.SYSTEM_INSTRUCTION ? r.getInstructionsTokenCount() : r.getRagTokenCount();
                double pct = r.getView() != null ? r.getView().getVisiblePercentage() : 100.0;
                sb.append(String.format(Locale.US, "| %s | `%s` | %d | %s | %s | %s | %s | %s | %s | %s | %,d | %.1f%% |\n",
                        r.getName(),
                        r.getId(),
                        r.getLastModified(),
                        r.getHandle().getUri(),
                        r.getMimeType(),
                        r.isWritable() ? "✅ yes" : "🔒 read-only",
                        r.getRole(),
                        r.getPromptZonePreference(),
                        r.isProviding() ? "✅ true" : "❌ false",
                        r.getRefreshPolicy(),
                        tokens,
                        pct));
            }
            ragMessage.addTextPart(sb.toString());
        }

        List<Resource> systemResources = getResourcesList().stream()
                .filter(r -> r.isEffectivelyProviding() && r.getRole() == ResourceRole.SYSTEM_INSTRUCTION)
                .collect(Collectors.toList());

        if (!systemResources.isEmpty()) {
            StringBuilder sb = new StringBuilder("\n--- **SYSTEM INSTRUCTION RESOURCE HEADERS** ---\n"
                    + "The following resources are loaded with SYSTEM_INSTRUCTION role. "
                    + "These are their corresponding resource headers for your convenience to quickly locate `lastModified` and `resource uuid` values. "
                    + "The body has been omitted here as the full content of each of these resources is already available to you in the system instructions.\n");
            for (Resource r : systemResources) {
                sb.append("\n").append(r.getHeader());
            }
            ragMessage.addTextPart(sb.toString());
        }

        List<Resource> disabled = getResourcesList().stream()
                .filter(r -> !r.isEffectivelyProviding())
                .collect(Collectors.toList());

        if (!disabled.isEmpty()) {
            StringBuilder sb = new StringBuilder("**Disabled Resources (V2)** (Registered but not effectively providing context):\n");
            for (Resource r : disabled) {
                sb.append("\n").append(r.getHeader());
            }
            sb.append("\nYou can suggest the user to enable these resources if you need them.");
            ragMessage.addTextPart(sb.toString());
        }

        List<DirectoryTreeContextProvider> disabledTrees = getDirectoryTrees().stream()
                .filter(dt -> !dt.isEffectivelyProviding())
                .collect(Collectors.toList());

        if (!disabledTrees.isEmpty()) {
            StringBuilder sb = new StringBuilder("**Disabled Directory Trees** (Registered but not effectively providing context):\n");
            for (DirectoryTreeContextProvider dt : disabledTrees) {
                sb.append("\n").append(dt.getHeader());
            }
            sb.append("\nYou can suggest the user to enable these directory trees if you need them.");
            ragMessage.addTextPart(sb.toString());
        }
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public String getId() {
        return "ResourceManager";
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public String getName() {
        return "Resource Manager";
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public String getDescription() {
        return "Unified URI-centric resource management.";
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public ContextProvider getParentProvider() {
        return null; // Root level provider
    }

    /**
     * Resets the cached token counts across all currently registered resources,
     * forcing a lazy recalculation on the next query.
     */
    public void resetTokenCounts() {
        getResourcesList().forEach(Resource::resetTokenCount);
    }
}
