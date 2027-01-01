/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.tools.project;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import uno.anahata.asi.ide.tools.project.context.AbstractProjectContextProvider;
import java.util.List;
import java.util.Optional;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.resource.ResourceManager;
import uno.anahata.asi.agi.resource.ResourceRole;
import uno.anahata.asi.agi.tool.AgiTool;
import uno.anahata.asi.agi.tool.AgiToolException;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AnahataToolkit;

/**
 * Universal base toolkit for IDE Project APIs across all host environments.
 * <p>
 * Manages workspace-wide default project structure granularity settings and common
 * project operations, standardizing project management capabilities between NetBeans,
 * IntelliJ IDEA, and standalone platforms.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@AgiToolkit("Universal toolkit for project lifecycle, environment, and structure inspection.")
public abstract class AbstractProjects extends AnahataToolkit {

    /**
     * Default project structure granularity scope inherited by project context
     * providers.
     */
    @Getter
    protected ProjectStructureScope defaultScope = new ProjectStructureScope();

    /**
     * Whether this AGI session automatically mirrors all open IDE projects in {@link #childrenProviders}. Defaults to {@code false} so sessions and sub-AGIs only include explicitly attached projects without unwanted workspace sprawl.
     */
    @Getter
    protected boolean autoSyncOpenProjects = false;
    /**
     * Sets the workspace-wide default project structure granularity scope.
     * Fires a {@code "projectStructureScope"} property change event.
     *
     * @param defaultScope The new default scope.
     */
    public void setDefaultScope(ProjectStructureScope defaultScope) {
        ProjectStructureScope old = this.defaultScope;
        this.defaultScope = defaultScope != null ? defaultScope : new ProjectStructureScope();
        propertyChangeSupport.firePropertyChange("defaultScope", old, this.defaultScope);
    }

    /**
     * Enables or disables automatic synchronization of project context
     * providers with all open projects in the host IDE. When turned on,
     * immediately reconciles missing open projects and removes closed ones in a
     * single batch.
     *
     * @param autoSyncOpenProjects {@code true} to mirror open IDE projects
     * automatically; {@code false} for explicit manual management.
     */
    public void setAutoSyncOpenProjects(boolean autoSyncOpenProjects) {
        boolean old = this.autoSyncOpenProjects;
        if (old != autoSyncOpenProjects) {
            this.autoSyncOpenProjects = autoSyncOpenProjects;
            propertyChangeSupport.firePropertyChange("autoSyncOpenProjects", old, autoSyncOpenProjects);
        }
        if (autoSyncOpenProjects) {
            syncOpenProjects();
        }
    }

    /**
     * Reconciles {@link #childrenProviders} with the host IDE's currently open
     * projects in a single batched pass when {@link #autoSyncOpenProjects} is
     * enabled.
     */
    protected abstract void syncOpenProjects();

    /**
     * Explicitly attaches one or more projects (open or, where supported by the
     * host IDE, closed on disk) to this AGI session's context in a single
     * batched pass, synchronizing their {@code anahata.md} files together.
     *
     * @param projectPaths Absolute paths of the project root directories to
     * attach.
     * @return Canonical paths of the projects attached or re-enabled.
     * @throws java.lang.Exception if any path cannot be resolved as a valid
     * project.
     */
    public abstract List<String> addProjectsToContext(List<String> projectPaths) throws Exception;

    /**
     * Permanently removes one or more projects from this AGI session's context
     * in a single batched pass (unregistering their {@code anahata.md} files
     * together) so they will not be re-added on subsequent turns.
     *
     * @param projectPaths Absolute paths of the project root directories to remove.
     * @return Canonical paths of the projects removed from context.
     * @throws java.lang.Exception if removal fails.
     */
    public abstract List<String> removeProjectsFromContext(List<String> projectPaths) throws Exception;
    /**
     * Configures the project structure granularity scope for a specific project or module.
     *
     * @param projectPath The absolute path of the project or module.
     * @param scope The new granularity scope settings, or null to inherit from default.
     * @throws AgiToolException if the project provider is not found.
     */
    @AgiTool("Configures the project structure granularity scope for a specific project or module.")
    public void setProjectStructureScope(
            @AgiToolParam(value = "The absolute path of the project or module.", rendererId = "path") String projectPath,
            @AgiToolParam(value = "The new granularity scope settings, or null to inherit from default.", required = false) ProjectStructureScope scope) throws AgiToolException {
        AbstractProjectContextProvider pcp = getProjectProvider(projectPath)
                .orElseThrow(() -> new AgiToolException("Project context provider not found for: " + projectPath));
        pcp.setScope(scope);
        log.info("Updated ProjectStructureScope for {}: {}", projectPath, scope != null ? scope : "INHERITED");
    }

    /**
     * Returns a list of absolute paths of all currently open projects in the IDE.
     *
     * @return List of project base directory paths.
     */
    public abstract List<String> getOpenProjects();

    /**
     * Closes one or more open projects in the IDE.
     *
     * @param projectPaths A list of absolute paths of the projects to close.
     * @throws Exception if project closing fails.
     */
    public abstract void closeProjects(List<String> projectPaths) throws Exception;

    /**
     * Opens a project directory programmatically in the IDE.
     *
     * @param projectPath The absolute path of the project directory to open.
     * @return A status message describing the outcome.
     * @throws Exception if project opening fails.
     */
    public abstract String openProject(String projectPath) throws Exception;

    /**
     * Generates a structured {@link ProjectOverview} model for a specific project directory.
     *
     * @param projectPath The absolute path of the project.
     * @return The populated ProjectOverview.
     * @throws Exception if overview generation fails.
     */
    public abstract ProjectOverview getOverview(String projectPath) throws Exception;

    /**
     * Resolves the active project context provider for a given project path.
     *
     * @param projectPath The absolute path of the project.
     * @return An Optional containing the matching provider.
     */
    public abstract Optional<? extends AbstractProjectContextProvider> getProjectProvider(String projectPath);

    /**
     * Enables or disables the project context provider for a specific project or module directory.
     *
     * @param projectPath The absolute path of the project or module.
     * @param enabled Whether to enable the context provider.
     */
    @AgiTool("Enables or disables the project context provider (overview and anahata.md) for a specific project or module directory.")
    public void setProjectProviderEnabled(
            @AgiToolParam(value = "The absolute path of the project or module.", rendererId = "path") String projectPath,
            @AgiToolParam("Whether to enable the context provider.") boolean enabled) {
        getProjectProvider(projectPath).ifPresent(pcp -> {
            pcp.setProviding(enabled);
            log.info("Project context for {} set to: {}", projectPath, enabled);
        });
    }

    /**
     * Toggles the {@code providing} flag across multiple attached projects in a
     * single batched pass, consolidating all {@code anahata.md} registrations
     * or unregistrations into one {@link ResourceManager} event.
     *
     * @param projectPaths Absolute paths of the attached projects to toggle.
     * @param enabled {@code true} to enable context contribution; {@code false}
     * to pause without removing the projects.
     */
    public void setProjectsProviding(List<String> projectPaths, boolean enabled) {
        if (projectPaths == null || projectPaths.isEmpty()) {
            return;
        }
        List<AbstractProjectContextProvider> changed = new ArrayList<>();
        for (String path : projectPaths) {
            getProjectProvider(path).ifPresent(pcp -> {
                if (pcp.isProviding() != enabled) {
                    pcp.setProviding(enabled, false);
                    changed.add(pcp);
                }
            });
        }
        if (!changed.isEmpty()) {
            syncMdResourcesBatch(changed, enabled);
            log.info("Batch set providing={} for {} project(s)", enabled, changed.size());
        }
    }

    /**
     * Synchronizes {@code anahata.md} {@link ResourceRole#SYSTEM_INSTRUCTION}
     * resources across multiple project providers in one single
     * {@link ResourceManager} batch call, preventing UI and annotation refresh
     * storms.
     *
     * @param enable {@code true} to ensure and batch-register
     * {@code anahata.md} files; {@code false} to batch-unregister them.
     * @param providers The project context providers whose {@code anahata.md}
     * files should be synchronized.
     */
    protected void syncMdResourcesBatch(List<? extends AbstractProjectContextProvider> providers, boolean enable) {
        if (providers == null || providers.isEmpty()) {
            return;
        }
        Agi agi = getAgi();
        if (agi == null) {
            return;
        }
        ResourceManager rm = agi.getResourceManager();
        if (enable) {
            List<Path> toRegister = new ArrayList<>();
            for (AbstractProjectContextProvider pcp : providers) {
                Path mdPath = pcp.getAnahataMdPath();
                Optional<Resource> existing = rm.findByPath(mdPath.toString());
                if (existing.isPresent()) {
                    existing.get().setRole(ResourceRole.SYSTEM_INSTRUCTION);
                } else {
                    try {
                        if (!Files.exists(mdPath)) {
                            Files.writeString(mdPath, "# Project Instructions: " + pcp.getName() + "\n\nThis file contains project-specific system instructions.\n");
                        }
                        toRegister.add(mdPath);
                    } catch (Exception e) {
                        log.error("Failed to prepare anahata.md for path: {}", pcp.getProjectPath(), e);
                    }
                }
            }
            if (!toRegister.isEmpty()) {
                List<Resource> registered = rm.registerPaths(toRegister, "added to context by user via project instructions sync");
                for (Resource resource : registered) {
                    resource.setRole(ResourceRole.SYSTEM_INSTRUCTION);
                }
                log.info("Batch-registered {} anahata.md SYSTEM_INSTRUCTION resource(s)", registered.size());
            }
        } else {
            List<String> toUnregister = new ArrayList<>();
            for (AbstractProjectContextProvider pcp : providers) {
                Path mdPath = pcp.getAnahataMdPath();
                rm.findByPath(mdPath.toString()).ifPresent(res -> toUnregister.add(res.getId()));
            }
            if (!toUnregister.isEmpty()) {
                rm.unregisterAll(toUnregister);
                log.info("Batch-unregistered {} anahata.md resource(s)", toUnregister.size());
            }
        }
    }
}
