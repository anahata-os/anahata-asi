package uno.anahata.asi.toolkit.resources;

import uno.anahata.asi.agi.provider.MediaProcessingMode;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.agi.resource.view.MediaView;
import uno.anahata.asi.agi.resource.view.TextViewportSettings;
import uno.anahata.asi.agi.resource.view.TextView;
import uno.anahata.asi.agi.resource.handle.ResourceHandle;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Optional;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.tool.AgiToolException;
import uno.anahata.asi.agi.tool.AnahataToolkit;
import uno.anahata.asi.agi.resource.RefreshPolicy;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.resource.ResourceManager;
import uno.anahata.asi.agi.resource.DirectoryTreeContextProvider;
import uno.anahata.asi.agi.tool.ToolPermission;
import uno.anahata.asi.toolkit.resources.text.FullTextFileCreate;
import uno.anahata.asi.toolkit.resources.text.FullTextResourceUpdate;
import uno.anahata.asi.toolkit.resources.text.TextResourceReplacements;
import uno.anahata.asi.toolkit.resources.text.lines.TextResourceLineEdits;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiTool;

/**
 * The definitive V2 URI-centric toolkit for managed multimodal resources.
 * <p>
 * This toolkit provides a unified interface for RAG-based context augmentation
 * and persistent, surgical mutations of text-based resources. It abstracts the
 * complexities of different storage protocols (File, URL, String) while
 * enforcing optimistic locking and context integrity.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@AgiToolkit("A URI-centric toolkit for managing resources.")
public class Resources extends AnahataToolkit {

    /**
     * {@inheritDoc}
     * <p>
     * Injects critical surgical precision rules into the model's system prompt,
     * ensuring environmental awareness during file mutations.
     * </p>
     */
    @Override
    public List<String> getSystemInstructions() throws Exception {
        return Collections.singletonList(
                "**Resources Toolkit**:\n"
                + "In the Anahata ASI platform, resources can be local or remote, and they have a ResourceRole attribute that can take the following values:\n"
                + "\tSYSTEM_INSTRUCTION: They are loaded directly into the system instructions (e.g. anahata.md project guidelines).\n"
                + "\tWORKSPACE_CONTEXT: They are included in the prompt as workspace context, with prompt positioning governed by PromptZonePreference (AUTO, BEFORE_HISTORY, or AFTER_HISTORY).\n"
                + "Regardless of the role or zone, resources are always preceded by a metadata header containing all attributes (uuid, lastModified, uri, mime, writable) and they can "
                + "be updated regardless of the role for as long as they are 'writable'. You don't need to reload a resource with SYSTEM_INSTRUCTION role "
                + "to make updates to it. All you need is the uuid and the lastModified timestamp.\n\n "
                + "*\nVery important rules for working with resources:*\n"
                + "1. **Context Integrity**: You can only modify resources currently in context and only the ones that are 'providing' and only if you have that part of the resource visible in the viewport. Always use the `lastModified` timestamp from the resource header in the RAG message. This applies to all tools that modify resources **Do not rely on your internal memory of the previous successful edit**\n"
                + "2. **Reasoning**: Always provide a meaningful `reason` each time you update a resource; it will be displayed as an AI comment in the UI.\n"
                + "3. **Updating resources**: All update resource tools flush the changes to disk inmediatly when `EXECUTED`.\n "
                + "4. **Rag Message**: The Rag Message is the source of truth for resource modifications, it gets freshly generated when the user completes his turn (i.e. after all tools in the batch have been executed or declined). "
                + "All resources registered with `LIVE` refresh policy are garanteed to be up to date (in sync) with the underlying storage.\n"
                + "5. **Your risponsability**: You are risponsible for managing what resources are in context, if the user wants to switch task or there is not enough context window left, it is your risponsability to set them to not providing (if you think you may need them later) or to unload the from context all together (unless instructed by the user to keep them in context). A true ASI can hold infinite sessions without burning input tokens with resources that are not longer relevant.\n"
                + "6. **Using the Resources toolkit for coding java**: If you are going to use findAndReplaceInTextResource for coding java, always make sure that you include an extra replacement for any neccesary imports regardless of wether other toolktis can add imports, avoid fqns in class members whenever you can.\n"
                + "7. **Exact Whitespace Matching**: The `target` string must be an EXACT, byte-for-byte substring of the file. You must perfectly reconstruct the original indentation (tabs/spaces) and trailing whitespace. Ensure you strip the line numbers and pipe separators (e.g., `  12 | `) exactly.\n"
                + "8. **Multi-File Batching**: You can propose multiple tool calls in a single turn modifying different resources simultaneously (batching edits across distinct files in a single turn is encouraged!). You only cannot call an update tool twice on the exact same resource in the same turn due to optimistic locking.\n"
                + "9. **Live Directory Trees**: A directory tree loaded via `loadDirectoryTree` is registered as a live, depth-bounded `ContextProvider`. It automatically traverses the filesystem and refreshes its Markdown tree in the RAG message on EVERY single turn! Never call `loadDirectoryTree` again to check for new, updated, or deleted files in an already registered directory. Use `updateDirectoryTree` if you need to adjust recursion depth or glob filters, or `unloadDirectoryTree` to remove it."
        /*+ "5. **Resources.editTextResource tool**: This is not a git style tool that requires surrounding anchor lines. It is a strict, surgical 1-based line number tool with optimistic locking validation for text resources loaded with includeLineNumbers=true."
                        + " The UI for this tool shows the user a rich graphical diff visualizer with the edits you intend to make to the text resource and overlays comic-style annotations with the reasons for your edits on the right hand side of the diff viewer. "
                        + "\n\tUse this tool **paying careful attention to the line numbers in the RAG message** and use it in a **user-oriented way** choosing the appropiate type of edit (insert / replace / delete) for each logical change you intend to make."
                        + " **\n\tDo not use replacements with existing surrounding lines that need no change when you can perform the edits with pure inserts**. This is very important for the following reasons: "
                        + "\n\ta)Providing surrounding anchor/context lines is prone to fail as this is not the way the tool is designed (its based on optimstic locking, not in matching anchors)."
                        + "\n\tb)The graphical diff visualizer will not display the changes you intend to make to the text resource (because it will not highlight surrounding lines that have not changed)"
                        + "\n\tc)Will cause the comic-style bubbles to be offset (on a line that has no changes)."
                        + "\n\tFor these reasons, when using the editTextResource tool, **you MUST always choose 'inserts' over 'replacements' when possible**.\n"
                        + "\n\tWhen adding Javadoc or comments, always use LineInsertion unless you are explicitly correcting an existing (and poorly formatted) comment. Replacing a line with 'itself plus more' is a common source of coordinate errors."
                        + "\n\tBoundary Syntax Check: Before finalizing a range, check the lines immediately above (startLine - 1) and below (endLine + 1). If they contain syntax markers like , {, or }, ensure you aren't accidentally orphaning them or creating duplicates.";*/
        );
    }

    /**
     * Parses a resource URI string, tolerating raw absolute filesystem paths and
     * unencoded spaces inside {@code file://} or remote URIs.
     *
     * @param uriString The raw URI or absolute filesystem path string.
     * @return The normalized {@link URI}.
     */
    private static URI parseUri(String uriString) {
        String trimmed = uriString.trim();
        if (!trimmed.contains("://") && !trimmed.startsWith("file:")) {
            return Paths.get(trimmed).toUri();
        }
        try {
            return URI.create(trimmed);
        } catch (IllegalArgumentException e) {
            return URI.create(trimmed.replace(" ", "%20"));
        }
    }

    /**
     * Intelligently resolves the actor string for registration heritage.
     * <p>
     * <b>Technical Purity:</b> Inspects the current tool execution context to
     * identify the model and tool responsible for the registration.
     * </p>
     *
     * @return The actor description string.
     */
    private String getActor() {
        String toolName = getResponse().getCall().getTool().getName();
        return getModelId() + " via @AgiTool " + toolName;
    }

    /**
     * Loads multiple resources into the agi context in a single turn.
     *
     * @param uriStrings The URIs to load.
     * @param initialSettings Optional initial viewport configuration.
     * @param refreshPolicy Optional refresh policy (LIVE or SNAPSHOT). Defaults to LIVE.
     * @param mediaResolution Optional media resolution override for visual media resources.
     * @param mediaProcessingMode Optional video processing mode for video resources.
     * @return The list of unique resource identifiers.
     * @throws Exception if loading fails.
     */
    @AgiTool(value = "Loads multiple resources into the context by their URIs.", permission = ToolPermission.APPROVE_ALWAYS)
    public List<String> loadResources(
            @AgiToolParam(value = "The full URIs of the resources.", rendererId = "uri") List<String> uriStrings,
            @AgiToolParam(value = "Initial viewport settings for text resources. If not provided, it uses the system default viewport (0-128K chars, 1024 chars col width incluedLines=true)", required = false) TextViewportSettings initialSettings,
            @AgiToolParam(value = "Optional refresh policy for loaded resources (LIVE or SNAPSHOT). If not provided, defaults to LIVE.", required = false) RefreshPolicy refreshPolicy,
            @AgiToolParam(value = "Optional media resolution override for visual media resources (images, PDFs, videos). If not provided, inherits session default.", required = false) MediaResolution mediaResolution,
            @AgiToolParam(value = "Optional video processing mode for video media resources. If not provided, inherits session default.", required = false) MediaProcessingMode mediaProcessingMode) throws Exception {

        List<Resource> toRegister = new ArrayList<>();
        List<String> toSetProvidingToTrue = new ArrayList<>();
        List<String> ids = new ArrayList<>();
        ResourceManager manager = getAgi().getResourceManager();

        for (String uriString : uriStrings) {
            log("Loading " + uriString);
            Optional<Resource> existing = manager.findByUri(uriString);
            if (existing.isPresent()) {
                log("  Resource Already registered: " + existing.get().getName() + " " + existing.get().getDescription());
                if (initialSettings != null && existing.get().getView() instanceof TextView tv) {
                    log("  Updating viewport for already registered resource with given Viewport settings for " + existing.get().getName());
                    tv.getViewport().setSettings(initialSettings.copy());
                } 
                if (refreshPolicy != null) {
                    existing.get().setRefreshPolicy(refreshPolicy);
                }
                if (existing.get().getView() instanceof MediaView mv) {
                    if (mediaResolution != null) {
                        mv.setMediaResolution(mediaResolution);
                    }
                    if (mediaProcessingMode != null) {
                        mv.setMediaProcessingMode(mediaProcessingMode);
                    }
                }
                if (!existing.get().isProviding()) {
                    log("  Updating providing state to true for already registered resource");
                    toSetProvidingToTrue.add(existing.get().getId());
                } 
                ids.add(existing.get().getId());
                continue;
            }

            URI uri = parseUri(uriString);
            ResourceHandle handle = getAgi().getConfig().createResourceHandle(uri);
            if (!handle.exists()) {
                log.warn("Resource does not exist: {}", uriString);
                error("Resource does not exist: " + uriString);
                continue;
            }
            log("Created handle " + handle);
            Resource resource = new Resource(handle);
            if (refreshPolicy != null) {
                resource.setRefreshPolicy(refreshPolicy);
            }
            if (initialSettings != null && handle.isTextual()) {
                resource.setView(new TextView(resource, initialSettings.copy()));
            }
            if (resource.getView() instanceof MediaView mv) {
                if (mediaResolution != null) {
                    mv.setMediaResolution(mediaResolution);
                }
                if (mediaProcessingMode != null) {
                    mv.setMediaProcessingMode(mediaProcessingMode);
                }
            }

            toRegister.add(resource);
            ids.add(resource.getId());
        }
        
        log("Total to register: " + toRegister.size());
        manager.registerAll(toRegister, "Resource Loaded by " + getActor());
        log(toRegister.size() + " resources registered");
        if (!toSetProvidingToTrue.isEmpty()) {
            log("Total Resources that were already registered but in not providing state: " + toSetProvidingToTrue.size() + ". Marking them as providing=true");
            manager.setProviding(toSetProvidingToTrue, true);
            log(toRegister.size() + " resources that were already registered have been switched to providing = true");
        }
        
        return ids;
    }

    /**
     * Updates the viewport configuration for an existing text resource.
     *
     * @param resourceId The UUID of the resource.
     * @param settings The new settings.
     * @throws Exception if the resource is not found.
     */
    @AgiTool(permission = ToolPermission.APPROVE_ALWAYS, value= "Updates the viewport configuration for a text resource. This is not a resource reload tool. Do not updateViewport without any changes as a means to re-read a resource from disk. This is just to update the viewport settings if the resource is too large, the viewport doesn't include the desired range, toggle line numbers, etc.")
    public void updateViewport(
            @AgiToolParam(value = "The unique resource identifier.", rendererId = "resource") String resourceId,
            @AgiToolParam("The new viewport settings.") TextViewportSettings settings) throws Exception {
        Resource res = getAgi().getResourceManager().getResources().get(resourceId);
        if (res != null && res.getView() instanceof TextView tv) {
            tv.getViewport().setSettings(settings);
            tv.markDirty(); // Explicitly trigger re-interpretation
            log("Updated viewport for: " + res.getName());
        } else {
            throw new AgiToolException("Resource not found or not textual: " + resourceId);
        }
    }

    /**
     * Updates the media resolution and video processing mode for a binary media resource in context.
     *
     * @param resourceId The UUID of the media resource.
     * @param mediaResolution Optional new media resolution override, or null to inherit from session default.
     * @param mediaProcessingMode Optional new video processing mode override, or null to inherit from session default.
     * @return Confirmation message of updated settings.
     * @throws Exception if resource is not found or not a media view.
     */
    @AgiTool("Updates the media resolution and video processing mode for a binary media resource in context.")
    public String updateMediaSettings(
            @AgiToolParam(value = "The unique resource identifier.", rendererId = "resource") String resourceId,
            @AgiToolParam(value = "The new media resolution, or null to inherit from session default.", required = false) MediaResolution mediaResolution,
            @AgiToolParam(value = "The new video processing mode, or null to inherit from session default.", required = false) MediaProcessingMode mediaProcessingMode) throws Exception {
        Resource res = getAgi().getResourceManager().getResources().get(resourceId);
        if (res != null && res.getView() instanceof MediaView mv) {
            mv.setMediaResolution(mediaResolution);
            mv.setMediaProcessingMode(mediaProcessingMode);
            mv.markDirty();
            log("Updated media settings for " + res.getName() + " [resolution=" + mediaResolution + ", mode=" + mediaProcessingMode + "]");
            return "Updated media settings for '" + res.getName() + "' (resolution: "
                    + (mediaResolution != null ? mediaResolution.name() : "Inherit from RequestConfig")
                    + ", video mode: " + (mediaProcessingMode != null ? mediaProcessingMode.name() : "Inherit from RequestConfig") + ")";
        } else {
            throw new AgiToolException("Resource not found or not binary media: " + resourceId);
        }
    }

    /**
     * Enables or disables Full View mode for one or more text resources.
     * <p>
     * When Full View is enabled, the entire file content up to EOF is loaded into the prompt
     * without character pagination or horizontal column truncation, while preserving line numbers.
     * </p>
     *
     * @param resourceIds The list of unique resource identifiers.
     * @param fullView True to enable full view mode, false to revert to viewport settings.
     */
    @AgiTool(permission = ToolPermission.APPROVE_ALWAYS, value="Enables or disables Full View mode for one or more text resources. When enabled, the entire file is loaded into prompt memory without character pagination or horizontal column truncation.")
    public void setFullView(
            @AgiToolParam(value = "The list of unique resource identifiers.", rendererId = "resource") List<String> resourceIds,
            @AgiToolParam("True to load the full resource up to EOF, false to use viewport pagination.") boolean fullView) {
        ResourceManager manager = getAgi().getResourceManager();
        for (String id : resourceIds) {
            Resource res = manager.get(id);
            if (res != null && res.getView() instanceof TextView tv) {
                tv.getViewport().getSettings().setFullView(fullView);
                try {
                    res.reloadIfNeeded();
                    log("Set fullView=" + fullView + " for resource: " + res.getName());
                } catch (Exception e) {
                    log.error("Failed to reload resource during setFullView: {}", id, e);
                    error("Failed to reload resource '" + res.getName() + "': " + e.getMessage());
                }
            } else {
                error("Resource not found or not textual: " + id);
            }
        }
    }

    /**
     * Unloads multiple resources from the context.
     *
     * @param resourceIds The UUIDs to unregister.
     */
    @AgiTool(permission = ToolPermission.APPROVE_ALWAYS, value = "Unloads multiple resources from the context (from the RAG Message).", maxDepth = 2)
    public void unloadResources(@AgiToolParam(value = "The list of resource identifiers.", rendererId = "resource") List<String> resourceIds) {
        List<Resource> unregistered = getAgi().getResourceManager().unregisterAll(resourceIds);
        for (Resource r : unregistered) {
            log("Unregistered resource: " + r.getName());
        }

        if (unregistered.size() < resourceIds.size()) {
            List<String> unregisteredIds = unregistered.stream().map(Resource::getId).toList();
            for (String id : resourceIds) {
                if (!unregisteredIds.contains(id)) {
                    error("Failed to unregister resource: UUID '" + id + "' not found in registry.");
                }
            }
        }
    }

    /**
     * Unloads resources by their URIs.
     *
     * @param uris The list of URIs to unload.
     * @throws Exception if a URI matches multiple resources.
     */
    @AgiTool(permission = ToolPermission.APPROVE_ALWAYS, value = "Unloads multiple resources from the context by their URI for as long as only one resource is registered for that URI.", maxDepth = 2)
    public void unloadResourcesByUri(@AgiToolParam(value = "The list of resource URIs.", rendererId = "uri") List<String> uris) throws Exception {
        ResourceManager manager = getAgi().getResourceManager();
        List<String> uuidsToUnload = new ArrayList<>();
        
        for (String uri : uris) {
            List<Resource> matches = manager.getResourcesList().stream()
                    .filter(r -> r.getHandle().getUri().toString().equals(uri))
                    .toList();
            if (matches.size() > 1) {
                throw new AgiToolException("Cannot unload by URI. Multiple resources found for URI: " + uri);
            } else if (matches.size() == 1) {
                log("Resource found for " + uri + " uuid: " + matches.get(0).getId());
                uuidsToUnload.add(matches.get(0).getId());
            } else {
                error("No resource found in context for URI: " + uri);
            }
        }
        
        if (!uuidsToUnload.isEmpty()) {
            unloadResources(uuidsToUnload);
        } else {
            error("Nothing to unload");
        }
        
    }

    /**
     * Sets the 'providing' flag of various resources by their UUID.
     * 
     * @param resourceIds The list of resource UUIDs.
     * @param providing True to enable, false to disable.
     */
    @AgiTool(permission = ToolPermission.APPROVE_ALWAYS, value = "Sets the 'providing' flag of various resources by their UUID. Use this to hide/show resources from the prompt without unloading them.", maxDepth = 2)
    public void setProviding(
            @AgiToolParam(value = "The list of resource UUIDs.", rendererId = "resource") List<String> resourceIds, 
            @AgiToolParam("True to enable, false to disable.") boolean providing) {
        ResourceManager manager = getAgi().getResourceManager();
        List<Resource> modified = manager.setProviding(resourceIds, providing);
        for (Resource res : modified) {
            log("Set providing=" + providing + " for resource: " + res.getName());
        }
        for (String id : resourceIds) {
            if (manager.get(id) == null) {
                error("Resource not found: " + id);
            }
        }
    }

    /**
     * Loads a live directory tree into the context as a context provider.
     *
     * @param directoryPath The absolute path of the directory to load.
     * @param maxDepth The maximum depth of directory recursion. Defaults to 6 if null or {@code <= 0}.
     * @param globFilter An optional file glob filter (e.g. '*.pdf' or '*.{java,xml}').
     * @return Confirmation message with the loaded tree ID.
     * @throws Exception if the path is not an existing directory.
     */
    @AgiTool("Loads a live directory tree into the context as a context provider. Traverses the directory up to maxDepth and renders files, symlinks, and sizes. CRITICAL: Automatically updates and refreshes on EVERY single turn! Never re-call this tool to check for file changes in an already registered directory.")
    public String loadDirectoryTree(
            @AgiToolParam("The absolute path of the directory to load.") String directoryPath,
            @AgiToolParam(value = "The maximum depth of directory recursion. Defaults to 6.", required = false) Integer maxDepth,
            @AgiToolParam(value = "An optional file glob filter (e.g. '*.pdf' or '*.{java,xml}').", required = false) String globFilter) throws Exception {
        Path path = Paths.get(directoryPath);
        if (!Files.isDirectory(path)) {
            throw new AgiToolException("Specified path is not an existing directory: " + directoryPath);
        }
        DirectoryTreeContextProvider tree = getAgi().getResourceManager().registerDirectoryTree(path, maxDepth != null ? maxDepth : 6, globFilter);
        log("Registered directory tree: " + tree.getName() + " for path: " + tree.getRootPath());
        return "Directory tree loaded into context: " + tree.getName() + " (ID: " + tree.getFullyQualifiedId() + ", Max Depth: " + tree.getMaxDepth() + ")";
    }

    /**
     * Updates an existing directory tree's max depth or glob filter without unloading it.
     *
     * @param directoryPath The absolute path of the registered directory tree to update.
     * @param maxDepth The new maximum depth of directory recursion, or null to leave unchanged.
     * @param globFilter The new file glob filter, or null to leave unchanged.
     * @return Confirmation message with updated settings.
     * @throws Exception if no directory tree is registered for the path.
     */
    @AgiTool("Updates an existing directory tree's max depth or glob filter without unloading it.")
    public String updateDirectoryTree(
            @AgiToolParam("The absolute path of the registered directory tree to update.") String directoryPath,
            @AgiToolParam(value = "The new maximum depth of directory recursion, or null to leave unchanged.", required = false) Integer maxDepth,
            @AgiToolParam(value = "The new file glob filter, or null to leave unchanged.", required = false) String globFilter) throws Exception {
        Path path = Paths.get(directoryPath);
        DirectoryTreeContextProvider tree = getAgi().getResourceManager().updateDirectoryTree(path, maxDepth, globFilter);
        log("Updated directory tree: " + tree.getName() + " [maxDepth=" + tree.getMaxDepth() + ", globFilter=" + tree.getGlobFilter() + "]");
        return "Directory tree updated: " + tree.getName() + " (Max Depth: " + tree.getMaxDepth() + ", Glob Filter: " + tree.getGlobFilter() + ")";
    }

    /**
     * Unloads a directory tree context provider from the session context.
     *
     * @param directoryPath The absolute path of the registered directory tree to unload.
     * @return Confirmation message.
     * @throws Exception if no directory tree is registered for the path.
     */
    @AgiTool("Unloads a directory tree context provider from the session context.")
    public String unloadDirectoryTree(
            @AgiToolParam("The absolute path of the registered directory tree to unload.") String directoryPath) throws Exception {
        Path path = Paths.get(directoryPath);
        DirectoryTreeContextProvider removed = getAgi().getResourceManager().unregisterDirectoryTree(path);
        if (removed == null) {
            throw new AgiToolException("No directory tree registered for path: " + directoryPath);
        }
        log("Unloaded directory tree: " + removed.getName());
        return "Directory tree unloaded from context: " + removed.getName() + " (" + directoryPath + ")";
    }

    /**
     * Creates a new text file on the host filesystem and automatically
     * registers it as a resource.
     *
     * @param create The creation DTO.
     * @return The new resource UUID.
     * @throws Exception if creation fails.
     */
    @AgiTool(value = "Creates a new text file and registers it as a resource (Will appear on the RAG message).", maxDepth = 2)
    public String createTextFile(@AgiToolParam("The file creation details.") FullTextFileCreate create) throws Exception {
        create.validate(getAgi());

        Path path = Paths.get(create.getPath());
        Files.createDirectories(path.getParent());

        // Final write always uses UTF-8 unless otherwise specified
        Files.writeString(path, create.getContent(), StandardCharsets.UTF_8);

        ResourceHandle handle = getAgi().getConfig().createResourceHandle(path.toUri());
        Resource resource = new Resource(handle);
        getAgi().getResourceManager().register(resource, "Text File Created by " + getActor());

        log("Created text file: " + create.getPath());
        return "File created and resource registered with id " + resource.getId() + " lastModified=" + resource.getLastLoadTimestamp();
    }

    /**
     * Updates an existing text file using full content replacement.
     *
     * @param update The update DTO.
     * @return A standard unified diff of the changes applied.
     * @throws Exception if the update fails.
     */
    @AgiTool(value = "Updates an existing text resource in the RAG message using full content replacement. Returns a standard unified diff of the changes applied. Use only in emergency scenarios if findAndReaplceInTextResource can't do. If you do, Do not quietly remove inline comments or javadocs when using this tool.", maxDepth = 4)
    public String updateTextResource(
            @AgiToolParam("The update details.") FullTextResourceUpdate update,
            @AgiToolParam(value = "The overall reason for updating the text resource.", required = false) String reason) throws Exception {
        update.validate(getAgi());
        Resource res = getAgi().getResourceManager().getResources().get(update.getResourceUuid());
        String revised = update.calculateResultingContent(getAgi());
        res.write(revised, reason);
        update.setResultingContent(res.asText());
        log("Updated text file: " + res.getName() + (reason != null && !reason.isBlank() ? " (" + reason + ")" : ""));
        return update.getUnifiedDiff(getAgi()) + "\n---END OF DIFF---\nResource saved. New Last Modified: " + res.getLastLoadTimestamp();
    }

    /**
     * Performs surgical text replacements in an existing file.
     *
     * @param replacements The replacements DTO.
     * @param reason the overall reason for the update
     * @return A standard unified diff of the changes applied.
     * @throws Exception if replacements fail.
     */
    @AgiTool("Performs surgical text replacements in a text resource. "
            + "\n**1. Mandatory Checksum**: You MUST provide the exact `totalOccurrences` of the `target` string found in the file to prove that you know how many occurrences are in the file. If you don't provide it, provide 0 or the provided value doesn't match, the tool will automatically get declined. "
            + "\n**2. Surgical Targeting**: Use `occurrenceIndexes` (a list of 1-based indices) to replace specific matches (e.g., [1, 3]). If the list is null or empty, ALL occurrences are replaced. "
            + "\n**3. Turn Sequencing & Multi-File Batching**: You CAN call this tool on multiple DIFFERENT files in the same turn (batching edits across different files is encouraged!). However, for any single given resource, you can only call this tool ONCE per turn because executing the edit updates that file's lastModified timestamp on disk. If you have multiple edits in the SAME file, combine them into the `replacements` list of that single tool call. "
            + "\n**4. Validation**: Requires `resourceUuid` and the latest `lastModified` timestamp from the RAG message."
            + "\n**5. Coding java**: If you are using this tool for coding java, don't use fqn in method bodies, simply add another replacement for the imports section and import whatever fqns you need.")
    public String findAndReplaceInTextResource(
            @AgiToolParam("The set of replacements.") TextResourceReplacements replacements,
            @AgiToolParam(value = "The overall reason for modifying the text resource, summarizing all changes made.", required = false) String reason) throws Exception {
        replacements.validate(getAgi());
        Resource res = getAgi().getResourceManager().getResources().get(replacements.getResourceUuid());
        String revised = replacements.calculateResultingContent(getAgi());
        res.write(revised, reason);
        replacements.setResultingContent(res.asText());
        log("Performed replacements in: " + res.getName() + (reason != null && !reason.isBlank() ? " (" + reason + ")" : ""));
        return replacements.getUnifiedDiff(getAgi()) + "\n---END OF DIFF---\nResource saved. New Last Modified: " + res.getLastLoadTimestamp();
    }

    /**
     * Performs a set of semantic line edits (insertions, replacements,
     * deletions) in an existing file.
     * <p>
     * This is the next-generation surgical editor that targets absolute
     * coordinates from the RAG message without requiring mental arithmetic.
     * </p>
     *
     * @param edits The semantic line edits DTO.
     * @return A standard unified diff of the changes applied.
     * @throws Exception if application fails.
     */
//    
//    @AgiTool(value = "An ultra-precise, surgical text resource editor for text resources in the RAG message with 'includeLineNumbers' enabled that no LLM on this day and age can use properly.\n\n "
//            + "Targets absolute 1-based line numbers from the RAG message using semantic intent (Insert, Replace, Delete). "
//            + "You must target the static line numbers of the RAG message, **don't calculate line shifts manually** for a batch of edits, the tool does this."
//            + "\n**Vertification**: is based on **otpimistic locking** with the **lastModified** timestamp in the RAG message and  "
//            + "**not based on surrounding anchors like git-patch style tools**. "
//            + "\n**Boundary Syntax Check**: Before finalizing a range, check the lines immediately above (startLine - 1) and below (endLine + 1). If they contain syntax markers like /**, */, {, or }, ensure you aren't accidentally orphaning them or creating duplicates."
//            + "\n**One tool call per resource per turn**: In any given turn, you can only use this tool once for each resource (you can't call this tool twice for the same resource on the same turn) "
//            + "\n**Do not use LineReplacements when you can achvie the same result with LineInserts**: if you can perform a change using pure insertions do it, never use replacements that start with one or two lines of existing 'anchor' content of the above lines or below lines, just the lines that need changing: For example, if you need to add javadoc to two fields and a constructor that are next to each other, always use 3 inserts rather than 1 big replacement."
//            + "\n\n"
//            + "All line numbers you use when calling this tool must correspond to the exact line numbers in the text resource in the RAG message, all changes are performed based on the line numbers of the resource in the RAG message, the tool handles index shifting automatically.\n\n"
//            + "\n\n**UI**:Your intended edits are presented to the user in a graphical diff viewer where the user reviews your proposed changes and sees the lines that have changed highlighted along with comic-style bubbles (annotations) with your comments / resons on the right hand side of the diff (the tool already works out the line numbers where the annotations on the right hand side of the diff are ment to be shown). "
//            + "\nWhen adding Javadoc or comments, always use LineInsertion unless you are explicitly correcting an existing (and poorly formatted) comment. Replacing a line with 'itself plus more' is a common source of coordinate errors."
//            + "\n\n**Tip**: Before submitting, always check the content of startLine - 1 and endLine + 1 in the RAG message to ensure you are not creating redundant syntax (e.g., double brackets, double javadoc markers, or broken indentation).",
//            permission = ToolPermission.DENY)
    public String editTextResource(
            @AgiToolParam("Contains the resource uuid, the lastModified timestamp and a set of line modifications targeting the absolute 1 based line numbers of a text resource in the RAG message.") TextResourceLineEdits edits) throws Exception {
        edits.validate(getAgi());
        Resource res = getAgi().getResourceManager().getResources().get(edits.getResourceUuid());
        String revised = edits.calculateResultingContent(getAgi());
        res.write(revised, "Semantic line edits");
        edits.setResultingContent(res.asText());
        log("Applied semantic line edits to: " + res.getName());
        return edits.getUnifiedDiff(getAgi()) + "\n---END OF DIFF---\nResource saved. New Last Modified: " + res.getLastLoadTimestamp();
    }
}
