/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.nb.tools.project;

import java.beans.PropertyChangeEvent;
import java.beans.PropertyChangeListener;
import java.io.File;
import java.io.IOException;
import java.io.OutputStreamWriter;
import java.io.Writer;
import java.net.URL;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.Set;
import java.util.stream.Collectors;
import javax.tools.Diagnostic;
import lombok.extern.slf4j.Slf4j;
import org.apache.maven.project.MavenProject;
import org.netbeans.api.java.project.JavaProjectConstants;
import org.netbeans.api.java.queries.SourceLevelQuery;
import org.netbeans.api.java.source.JavaSource;
import org.netbeans.api.project.Project;
import org.netbeans.api.project.ProjectManager;
import org.netbeans.api.project.ProjectUtils;
import org.netbeans.spi.project.AuxiliaryConfiguration;
import org.netbeans.api.project.SourceGroup;
import org.netbeans.api.project.Sources;
import org.netbeans.api.project.ui.OpenProjects;
import org.netbeans.modules.maven.api.NbMavenProject;
import org.netbeans.modules.parsing.spi.indexing.ErrorsCache;
import org.netbeans.spi.project.ActionProvider;
import org.netbeans.spi.project.SubprojectProvider;
import org.netbeans.spi.project.ui.ProjectProblemsProvider;
import org.netbeans.spi.project.ui.support.ProjectChooser;
import org.openide.filesystems.FileObject;
import org.openide.filesystems.FileUtil;
import org.openide.filesystems.URLMapper;
import org.openide.loaders.DataObject;
import org.openide.nodes.Node;
import org.openide.util.Lookup;
import org.openide.xml.XMLUtil;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.nb.tools.project.context.NbProjectContextProvider;
import uno.anahata.asi.nb.tools.maven.Maven;
import uno.anahata.asi.ide.tools.project.AbstractProjects;
import uno.anahata.asi.nb.tools.project.alerts.JavacAlert;
import uno.anahata.asi.nb.tools.project.alerts.ProjectAlert;
import uno.anahata.asi.nb.tools.project.alerts.ProjectDiagnostics;
import uno.anahata.asi.nb.annotation.FilesContextActionLogic;
import uno.anahata.asi.nb.tools.vcs.NbVCS;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiTool;
import uno.anahata.asi.ide.tools.maven.DependencyScope;
import uno.anahata.asi.ide.tools.project.ProjectOverview;

/**
 * A toolkit for interacting with the NetBeans Project APIs.
 * <p>
 * This toolkit acts as a global ContextProvider that manages a hierarchy of
 * ProjectContextProviders, one for each open project in the IDE. It uses
 * Canonical Paths for all registrations and lookups to ensure consistency
 * across physical and virtual (MasterFS) FileObject proxies.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@AgiToolkit("A toolkit for using netbeans project apis.")
public class NbProjects extends AbstractProjects implements PropertyChangeListener {

    /**
     * Flag indicating if the toolkit is currently listening for global IDE
     * project changes.
     */
    private transient boolean listening = false;

    /**
     * {@inheritDoc}
     * <p>
     * Registers project providers and ensures the hierarchical context is
     * synchronized with the current IDE state.</p>
     */
    @Override
    public void initialize() {
        getChildrenProviders();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Overrides the base rebind logic to trigger a lazy initialization of all
     * project child providers and fires a UI refresh for all open projects.
     * This ensures that IDE annotations and context status are correctly
     * reflected immediately upon session start or restoration.</p>
     */
    @Override
    public void rebind() {
        super.rebind();
        // Force initialization of children to ensure UI annotations reflect context immediately
        //getChildrenProviders();

        // Trigger UI refresh for all open projects to show context badges immediately
        for (String path : getOpenProjects()) {
            try {
                Project p = findOpenProject(path);
                FilesContextActionLogic.fireRefreshRecursive(p.getProjectDirectory());
            } catch (Exception e) {
                log.debug("Failed to resolve project during rebind: {}", path);
            }
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Provides a Markdown-formatted guide on how the unified project context
     * providers function, detailing the integrated Overview, Alerts, and
     * Structure sections, FQN and path resolution strategies, structure
     * granularity scoping, the automated Compile On Save / Project Alerts
     * feedback loop, and Compile On Save (CoS) project property overrides
     * explaining the priority of IDE configuration over POM properties.</p>
     *
     * @return A list containing the project management instructions.
     * @throws Exception on internal error.
     */
    @Override
    public List<String> getSystemInstructions() throws Exception {
        return Collections.singletonList("The Projects toolkit and its associated context providers allow you to interact with the NetBeans Projects API.\n\n"
                + "By default, `autoSyncOpenProjects` is **OFF** so sessions and sub-AGIs only receive context for projects explicitly added to the session. "
                + "You can add **both open AND closed** NetBeans projects on disk using `addProjectsToContext`, remove them permanently using `removeProjectsFromContext`, "
                + "pause/resume them using `setProjectProviderEnabled`, or mirror all open IDE projects dynamically via `setAutoSyncOpenProjects(true)`.\n"
                + "Each attached project context provider populates three integrated sections in the RAG message:\n"
                + "1. **Project Overview**: Core metadata (packaging, Java source/target levels, encoding, Compile on Save, actions, declared dependencies, and VCS repository status). It also automatically synchronizes the project's root `anahata.md` file as a managed resource with SYSTEM_INSTRUCTIONS context position. These `anahata.md` files contain project-level system instructions, so **do not unload them without user consent**. You can update `anahata.md` using the Resources toolkit if requested.\n"
                + "2. **Project Alerts**: Diagnostic issues, compiler errors (file-level javac alerts), and high-level project problems (active for open projects).\n"
                + "3. **Project Structure**: High-speed AST directory tree of source packages, types, inner classes, resource folders, root files, and version control status badges (works on both open and closed projects!).\n\n"
                + "**FQN & Path Resolutions**: Use the Project Structure section of each project in the RAG message to work out the FQNs of all project types and the paths of all project files. Load Java source files with `Resources.loadResources` or `CodeModel.loadTypeSourcesByFqn` (for open projects) and any other project files with the Resources toolkit.\n\n"
                + "**Project Structure Granularity Scope**: Use `setProjectStructureScope` to dynamically configure what metadata is included in the project structure (e.g. alerts, element kinds, inner classes, file sizes, VCS badges, supertypes, Javadocs).\n\n"
                + "**Compile on Save & Alert Feedback Loop (DO NOT routinely call Maven compile)**:\n"
                + "When Compile on Save (CoS) and Project Alerts are enabled on open projects, the platform holds the reloop of tool execution until the NetBeans background parser/scanner completes, guaranteeing that all compiler alerts for modified files are automatically included in the next turn's RAG message along with the tool response. "
                + "Therefore, **never routinely invoke Maven compile (`Maven.runGoals`) or NetBeans project build actions (`NbProjects.invokeAction`) merely to check for compilation errors after modifying files**—doing so wastes turns. "
                + "Only run Maven compile or build if new files were created, pom.xml dependencies were changed, or you have grounded reasons to believe Compile on Save is insufficient to verify your changes.\n\n"
                + "Compile on Save (CoS) Management:\n"
                + "NetBeans Maven projects determine the 'Compile on Save' status using a tiered priority system. "
                + "When a user asks to change this setting, you should offer these options:\n"
                + "1. **Project POM**: Add/update `<netbeans.compile.on.save>all</netbeans.compile.on.save>` in the project's `pom.xml` properties.\n"
                + "2. **Parent POM**: If it's a multi-module project, you can set it in the parent POM to apply it to all modules.\n"
                + "3. **IDE Override**: Use the `setCompileOnSaveOverride` tool. This writes to `nb-configuration.xml` and is the same as using the IDE's 'Project Properties' dialog. "
                + "This override ALWAYS wins over POM properties.\n\n"
                + "**Strategy**: If the project is currently 'Disabled' via an override, changing the POM will have no effect until the override is removed or changed."
        );
    }

    /**
     * {@inheritDoc}
     * <p>
     * Populates the RAG message with a high-level overview of the IDE
     * environment, including project folders, open projects, and the main
     * project selection.</p>
     *
     * @param ragMessage The target RAG message.
     */
    @Override
    public void populateMessage(RagMessage ragMessage) {
        String projectsFolder = getNetBeansProjectsFolder();
        StringBuilder sb = new StringBuilder();
        sb.append("## IDE Project Environment\n");
        sb.append("- **NetBeansProjects Folder**: ").append(projectsFolder).append("\n");

        List<String> folderNames = listAvailableProjectFolders();
        sb.append("- **Available Project Folders**: ").append(folderNames).append("\n");

        List<String> openProjects = getOpenProjects();
        sb.append("- **Current Open Projects**: ").append(openProjects).append("\n");

        String mainProject = getMainProject();
        sb.append("- **Current Main Project**: ").append(mainProject != null ? mainProject : "None").append("\n");

        ragMessage.addTextPart(sb.toString());
    }

    /**
     * Ensures that the anahata.md file exists in the project root.
     * <p>
     * If the file is missing, it creates a default template. The template logic
     * is aware of Maven multi-module structures and injects appropriate
     * architectural notes for parent and sub-module projects.
     * </p>
     *
     * @param project The project to check.
     * @return The FileObject for anahata.md.
     * @throws IOException if creation fails.
     */
    public static FileObject ensureAnahataMdExists(Project project) throws IOException {
        FileObject root = project.getProjectDirectory();
        FileObject md = root.getFileObject("anahata.md");
        if (md != null) {
            return md;
        }

        String displayName = resolveProjectDisplayName(project, getCanonicalPath(root));
        md = root.createData("anahata.md");
        try (Writer writer = new OutputStreamWriter(md.getOutputStream())) {
            writer.write("# Project Instructions: " + displayName + "\n\n");
            writer.write("This file contains project-specific system instructions for the **" + displayName + "** project.\n");

            NbMavenProject mvn = project.getLookup().lookup(NbMavenProject.class);
            if (mvn != null) {
                MavenProject raw = mvn.getMavenProject();
                if (raw.getModules() != null && !raw.getModules().isEmpty()) {
                    writer.write("\n**Note**: This is a **Parent/Aggregator** project. Instructions here should focus on the overall architecture and shared standards for all modules.\n");
                } else if (raw.getParent() != null) {
                    writer.write("\n**Note**: This is a **Sub-module** of **" + raw.getParent().getArtifactId() + "**. These instructions are intended to extend the shared context provided by the parent project's `anahata.md`.\n");
                }
            }
        }
        return md;
    }

    /**
     * Lists all directories within the user's NetBeansProjects folder.
     * <p>
     * Scans the system's project folder and returns a sorted list of names for
     * all subdirectories.
     * </p>
     *
     * @return A list of directory names.
     */
    public List<String> listAvailableProjectFolders() {
        String projectsFolder = getNetBeansProjectsFolder();
        File dir = new File(projectsFolder);
        if (dir.exists() && dir.isDirectory()) {
            File[] subDirs = dir.listFiles(File::isDirectory);
            if (subDirs != null) {
                return Arrays.stream(subDirs)
                        .map(File::getName)
                        .sorted()
                        .collect(Collectors.toList());
            }
        }
        return Collections.emptyList();
    }

    /**
     * Locates an open project instance by its directory path.
     * <p>
     * Performs a lookup across all currently open projects in the IDE using
     * canonical path comparison to avoid issues with symlinks or virtual file
     * proxies.
     * </p>
     *
     * @param projectDirectoryPath The absolute path to the project.
     * @return The Project instance.
     * @throws Exception if the project is not found or is closed.
     */
    public static Project findOpenProject(String projectDirectoryPath) throws Exception {
        FileObject dir = FileUtil.toFileObject(new File(projectDirectoryPath));
        if (dir == null) {
            throw new Exception("Project directory not found: " + projectDirectoryPath);
        }
        for (Project p : OpenProjects.getDefault().getOpenProjects()) {
            if (getCanonicalPath(p.getProjectDirectory()).equals(projectDirectoryPath)) {
                return p;
            }
        }
        throw new Exception("Project not found or is not open: " + projectDirectoryPath);
    }

    /**
     * Resolves a NetBeans {@link Project} by its directory path, checking
     * currently open IDE projects first and transparently falling back to
     * {@link ProjectManager#findProject(FileObject)} for closed projects on
     * disk.
     *
     * @param projectDirectoryPath The absolute path to the project directory.
     * @return The resolved open or closed {@link Project} instance.
     * @throws java.lang.Exception if the directory does not exist or is not a
     * valid NetBeans project.
     */
    public static Project findProject(String projectDirectoryPath) throws Exception {
        File rawFile = new File(projectDirectoryPath);
        File normalized = FileUtil.normalizeFile(rawFile);
        FileObject dir = FileUtil.toFileObject(normalized);
        if (dir == null) {
            throw new Exception("Project directory not found: " + projectDirectoryPath);
        }
        String targetCanonical = getCanonicalPath(dir);
        for (Project p : OpenProjects.getDefault().getOpenProjects()) {
            if (targetCanonical.equals(getCanonicalPath(p.getProjectDirectory()))) {
                return p;
            }
        }
        Project closedProject = ProjectManager.getDefault().findProject(dir);
        if (closedProject != null) {
            return closedProject;
        }
        throw new Exception("No NetBeans project found at directory: " + projectDirectoryPath);
    }

    /**
     * Checks whether a project at the given directory path is currently open in
     * the NetBeans IDE.
     *
     * @param projectDirectoryPath The absolute path to the project directory.
     * @return {@code true} if the project is currently open; {@code false} if
     * closed.
     */
    public static boolean isProjectOpen(String projectDirectoryPath) {
        if (projectDirectoryPath == null) {
            return false;
        }
        FileObject dir = FileUtil.toFileObject(FileUtil.normalizeFile(new File(projectDirectoryPath)));
        String targetCanonical = dir != null ? getCanonicalPath(dir) : projectDirectoryPath;
        for (Project p : OpenProjects.getDefault().getOpenProjects()) {
            if (targetCanonical.equals(getCanonicalPath(p.getProjectDirectory()))) {
                return true;
            }
        }
        return false;
    }

    /**
     * Resolves a clean human-readable display name for an open or closed
     * NetBeans project.
     * <p>
     * For closed Maven projects, NetBeans
     * {@code ProjectInformation.getDisplayName()} can return the raw directory
     * path before the project is opened; this helper gracefully falls back to
     * the POM {@code <name>}, {@code <artifactId>}, or folder name.</p>
     *
     * @param project The NetBeans project instance.
     * @param projectPath The canonical path of the project directory.
     * @return A clean human-readable display name.
     */
    public static String resolveProjectDisplayName(Project project, String projectPath) {
        String name = ProjectUtils.getInformation(project).getDisplayName();
        boolean looksLikePath = name == null || name.isBlank()
                || name.equals(projectPath)
                || name.contains("/") || name.contains("\\");
        if (looksLikePath) {
            NbMavenProject mvn = project.getLookup().lookup(NbMavenProject.class);
            if (mvn != null) {
                MavenProject raw = mvn.getMavenProject();
                if (raw.getName() != null && !raw.getName().isBlank()) {
                    return raw.getName().trim();
                }
                if (raw.getArtifactId() != null && !raw.getArtifactId().isBlank()) {
                    return raw.getArtifactId().trim();
                }
            }
            return project.getProjectDirectory().getNameExt();
        }
        return name;
    }

    /**
     * Returns a list of absolute paths for all projects currently open in the
     * IDE.
     * <p>
     * Iterates through the IDE's open project list and captures the canonical
     * path for each project's root directory.
     * </p>
     *
     * @return A list of canonical project paths.
     */
    public List<String> getOpenProjects() {
        List<String> projectPaths = new ArrayList<>();
        for (Project project : OpenProjects.getDefault().getOpenProjects()) {
            projectPaths.add(getCanonicalPath(project.getProjectDirectory()));
        }
        return projectPaths;
    }

    /**
     * Returns the canonical path of the current NetBeans Main Project.
     * <p>
     * Queries the IDE for the main project and resolves its directory to an
     * absolute canonical path.
     * </p>
     *
     * @return The main project path, or null if none is set.
     */
    public String getMainProject() {
        Project p = OpenProjects.getDefault().getMainProject();
        return p != null ? getCanonicalPath(p.getProjectDirectory()) : null;
    }

    /**
     * Sets the specified open project as the IDE's 'Main Project'.
     * <p>
     * Resolves the project by its path and updates the NetBeans project
     * management UI state.
     * </p>
     *
     * @param projectPath The absolute path of the project to set as main.
     * @throws Exception if the project is not open.
     */
    @AgiTool("Sets a specific open project as the 'Main Project'.")
    public void setMainProject(@AgiToolParam(value = "The absolute path of the project to set as main.", rendererId = "path") String projectPath) throws Exception {
        Project p = findOpenProject(projectPath);
        OpenProjects.getDefault().setMainProject(p);
    }

    /**
     * Closes the specified projects in the IDE.
     * <p>
     * Resolves multiple paths to project instances and performs a bulk close
     * operation through the IDE controller.
     * </p>
     *
     * @param projectPaths A list of absolute paths of the projects to close.
     * @throws Exception if any path does not resolve to an open project.
     */
    @AgiTool("Closes one or more open projects.")
    public void closeProjects(@AgiToolParam(value = "A list of absolute paths of the projects to close.", rendererId = "path") List<String> projectPaths) throws Exception {
        List<Project> toClose = new ArrayList<>();
        for (String path : projectPaths) {
            toClose.add(findOpenProject(path));
        }
        OpenProjects.getDefault().close(toClose.toArray(new Project[0]));
    }

    /**
     * {@inheritDoc}
     * <p>
     * Opens a project in the IDE, delegating to {@link #openProject(String, boolean)} with subprojects disabled.
     * </p>
     */
    @Override
    public String openProject(String projectPath) throws Exception {
        return openProject(projectPath, false);
    }

    /**
     * Opens a NetBeans project and optionally its subprojects.
     * <p>
     * Handles both absolute and relative paths. It uses a CountDownLatch and an
     * IDE property listener to synchronize the asynchronous open operation with
     * the tool execution, ensuring the project is fully loaded before
     * returning.
     * </p>
     *
     * @param projectPath The path to the project directory.
     * @param openSubprojects Whether to automatically open all subprojects.
     * @return A status message indicating success or timeout.
     * @throws Exception on internal error or directory failure.
     */
    @AgiTool("Opens a project in the IDE, waiting for the asynchronous open operation to complete. This tool prefers the full absolute path as the project path.")
    public String openProject(
            @AgiToolParam(value = "The absolute path to the project (recommended) or the folder name relative to NetBeansProjects.", rendererId = "path") String projectPath,
            @AgiToolParam("Whether to automatically open all subprojects (e.g. child modules in a Maven parent).") boolean openSubprojects) throws Exception {
        File projectDir;
        if (new File(projectPath).isAbsolute()) {
            projectDir = new File(projectPath);
        } else {
            String projectsFolderPath = getNetBeansProjectsFolder();
            projectDir = new File(projectsFolderPath, projectPath);
        }

        if (!projectDir.exists() || !projectDir.isDirectory()) {
            return "Error: Project directory not found at " + projectDir.getAbsolutePath();
        }

        FileObject projectFob = FileUtil.toFileObject(FileUtil.normalizeFile(projectDir));
        if (projectFob == null) {
            return "Error: Could not find project directory: " + projectDir.getAbsolutePath();
        }

        Project projectToOpen = ProjectManager.getDefault().findProject(projectFob);
        if (projectToOpen == null) {
            return "Error: Could not find a project in the specified directory: " + projectDir.getAbsolutePath();
        }

        boolean alreadyOpen = false;
        for (Project p : OpenProjects.getDefault().getOpenProjects()) {
            if (p.getProjectDirectory().equals(projectFob)) {
                alreadyOpen = true;
                break;
            }
        }

        if (!alreadyOpen) {
            final CountDownLatch latch = new CountDownLatch(1);
            final PropertyChangeListener listener = (PropertyChangeEvent evt) -> {
                if (OpenProjects.PROPERTY_OPEN_PROJECTS.equals(evt.getPropertyName())) {
                    for (Project p : OpenProjects.getDefault().getOpenProjects()) {
                        if (p.equals(projectToOpen)) {
                            latch.countDown();
                            break;
                        }
                    }
                }
            };

            OpenProjects.getDefault().addPropertyChangeListener(listener);

            try {
                OpenProjects.getDefault().open(new Project[]{projectToOpen}, false, true);
                if (!latch.await(30, TimeUnit.SECONDS)) {
                    return "Error: Timed out after 30 seconds waiting for project '" + projectPath + "' to open.";
                }
            } finally {
                OpenProjects.getDefault().removePropertyChangeListener(listener);
            }
        }

        if (openSubprojects) {
            openSubprojects(projectPath);
            return "Success: Project '" + projectPath + "' and its subprojects opened successfully.";
        }

        return "Success: Project '" + projectPath + "' opened successfully.";
    }

    /**
     * Opens all sub-modules for a given parent project.
     * <p>
     * Queries the project's {@link SubprojectProvider} and initiates the
     * opening of all discovered subprojects in a single batch.
     * </p>
     *
     * @param projectPath The absolute path of the parent project.
     * @return A status message summarizing the subprojects open request status.
     * @throws Exception if the parent project is not open.
     */
    @AgiTool("Opens all subprojects of a given project.")
    public String openSubprojects(@AgiToolParam(value = "The absolute path of the parent project.", rendererId = "path") String projectPath) throws Exception {
        Project parent = findOpenProject(projectPath);
        SubprojectProvider spp = parent.getLookup().lookup(SubprojectProvider.class);
        int count = 0;
        if (spp != null) {
            Set<? extends Project> subprojects = spp.getSubprojects();
            count = subprojects.size();
            if (!subprojects.isEmpty()) {
                OpenProjects.getDefault().open(subprojects.toArray(new Project[0]), false, true);
            }
        }
        String msg = "Request to open " + count + " subprojects of '" + projectPath + "' sent successfully.";
        log.info(msg);
        return msg;
    }

    /**
     * Generates a structured overview of a project's metadata and environment.
     * <p>
     * Collects comprehensive data including packaging type, supported actions,
     * Java versions, source encoding, and 'Compile on Save' status. It also
     * fetches a list of declared Maven dependencies.
     * </p>
     *
     * @param projectPath The absolute path of the project.
     * @return A {@link ProjectOverview} DTO.
     * @throws Exception if the project is not found or is closed.
     */
    @Override
    public ProjectOverview getOverview(@AgiToolParam("The absolute path of the project.") String projectPath) throws Exception {
        Project target = findProject(projectPath);
        String displayName = resolveProjectDisplayName(target, projectPath);
        FileObject root = target.getProjectDirectory();
        List<String> actions = Collections.emptyList();
        ActionProvider ap = target.getLookup().lookup(ActionProvider.class);
        if (ap != null) {
            actions = Arrays.asList(ap.getSupportedActions());
        }

        String javaSourceLevel = SourceLevelQuery.getSourceLevel(target.getProjectDirectory());
        List<DependencyScope> mavenDeclaredDependencies = null;
        String javaTargetLevel = null;
        String sourceEncoding = null;
        String packaging = null;

        NbMavenProject nbMavenProject = target.getLookup().lookup(NbMavenProject.class);
        if (nbMavenProject != null) {
            List<DependencyScope> temp = Maven.getDeclaredDependencies(projectPath);
            if (temp != null && !temp.isEmpty()) {
                mavenDeclaredDependencies = temp;
            }

            MavenProject rawMvnProject = nbMavenProject.getMavenProject();
            packaging = rawMvnProject.getPackaging();
            javaSourceLevel = rawMvnProject.getProperties().getProperty("maven.compiler.release");
            if (javaSourceLevel == null) {
                javaSourceLevel = rawMvnProject.getProperties().getProperty("maven.compiler.source");
            }
            javaTargetLevel = rawMvnProject.getProperties().getProperty("maven.compiler.target");
            sourceEncoding = rawMvnProject.getProperties().getProperty("project.build.sourceEncoding");
        }

        String compileOnSave = "Unknown";
        try {
            compileOnSave = isCompileOnSaveEnabled(target);
        } catch (Exception e) {
            log.warn("Failed to read compile.on.save status for project: " + projectPath, e);
        }

        String htmlDisplayName = null;
        try {
            Node node = DataObject.find(root).getNodeDelegate();
            htmlDisplayName = node.getHtmlDisplayName();
        } catch (Exception e) {
            log.warn("Failed to get HTML display name for project root", e);
        }

        String vcsOverview = null;
        if (getAgi() != null) {
            Optional<NbVCS> vcsOpt = getAgi().getToolkit(NbVCS.class);
            if (vcsOpt.isPresent() && vcsOpt.get().isRepoRoot(projectPath)) {
                try {
                    vcsOverview = vcsOpt.get().getRepositoryOverview(projectPath);
                } catch (Exception e) {
                    log.warn("Could not resolve VCS overview for {}: {}", projectPath, e.getMessage());
                }
            }
        }

        return ProjectOverview.builder()
                .id(root.getNameExt())
                .displayName(displayName)
                .htmlDisplayName(htmlDisplayName)
                .projectDirectory(getCanonicalPath(root))
                .packaging(packaging)
                .actions(actions)
                .mavenDeclaredDependencies(mavenDeclaredDependencies)
                .javaSourceLevel(javaSourceLevel)
                .javaTargetLevel(javaTargetLevel)
                .sourceEncoding(sourceEncoding)
                .compileOnSave(compileOnSave)
                .vcsOverview(vcsOverview)
                .build();
    }

    /**
     * Determines the effective 'Compile on Save' status for a project.
     * <p>
     * Follows the NetBeans priority hierarchy: 1. IDE Configuration overrides,
     * 2. Maven properties in the POM, 3. Maven default settings.
     * </p>
     *
     * @param project The project to check.
     * @return A status string indicating the value and its source.
     */
    public String isCompileOnSaveEnabled(Project project) {
        // 1. Priority 1: Auxiliary Configuration (nb-configuration.xml)
        AuxiliaryConfiguration aux = project.getLookup().lookup(AuxiliaryConfiguration.class);
        if (aux != null) {
            Element el = aux.getConfigurationFragment("properties", "http://www.netbeans.org/ns/maven-properties-data/1", true);
            if (el != null) {
                NodeList nodeList = el.getElementsByTagName("netbeans.compile.on.save");
                if (nodeList.getLength() > 0) {
                    return nodeList.item(0).getTextContent().trim() + " (IDE Override)";
                }
            }
        }

        // 2. Priority 2: Maven Properties (POM)
        NbMavenProject nbMvn = project.getLookup().lookup(NbMavenProject.class);
        if (nbMvn != null) {
            String mvnProp = nbMvn.getMavenProject().getProperties().getProperty("netbeans.compile.on.save");
            if (mvnProp != null) {
                return mvnProp.trim() + " (Maven Property)";
            }
            return "all (Maven Default)";
        }

        return "Enabled"; // Fallback for non-Maven projects
    }

    /**
     * Configures a permanent 'Compile on Save' override for a project.
     * <p>
     * Writes the netbeans.compile.on.save property to the project's
     * nb-configuration.xml file. This ensures the setting persists across IDE
     * restarts and takes precedence over POM properties.
     * </p>
     *
     * @param projectPath The absolute path of the project.
     * @param enabled Whether to enable ('all') or disable ('none') Compile on
     * Save.
     * @throws Exception on internal write error.
     */
    @AgiTool("Sets the 'Compile on Save' override in nb-configuration.xml. This 'shared' configuration is what the IDE's Properties dialog manages and it overrides values in the pom.xml.")
    public void setCompileOnSaveOverride(
            @AgiToolParam(value = "The absolute path of the project.", rendererId = "path") String projectPath,
            @AgiToolParam("Whether to enable ('all') or disable ('none') Compile on Save.") boolean enabled) throws Exception {
        Project project = findOpenProject(projectPath);
        String value = enabled ? "all" : "none";

        AuxiliaryConfiguration aux = project.getLookup().lookup(AuxiliaryConfiguration.class);
        if (aux != null) {
            String ns = "http://www.netbeans.org/ns/maven-properties-data/1";
            Element props = aux.getConfigurationFragment("properties", ns, true);

            if (props == null) {
                props = XMLUtil.createDocument("properties", ns, null, null).getDocumentElement();
            }

            NodeList nl = props.getElementsByTagName("netbeans.compile.on.save");
            Element cosElem;
            if (nl.getLength() > 0) {
                cosElem = (Element) nl.item(0);
            } else {
                cosElem = props.getOwnerDocument().createElementNS(ns, "netbeans.compile.on.save");
                props.appendChild(cosElem);
            }
            cosElem.setTextContent(value);
            aux.putConfigurationFragment(props, true);
        }

        log.info("Compile on Save override for {} set to: {} (in nb-configuration.xml)", projectPath, value);
    }


    /**
     * Performs a comprehensive diagnostic scan of a project.
     * <p>
     * Aggregates compilation errors from the NetBeans ErrorsCache and
     * high-level IDE project problems (like missing SDKs or broken
     * dependencies) into a single diagnostic report.
     * </p>
     *
     * @param projectPath The absolute path of the project to scan.
     * @return A {@link ProjectDiagnostics} report.
     * @throws Exception if project not open.
     */
    public ProjectDiagnostics getProjectAlerts(@AgiToolParam("The absolute path of the project to scan.") String projectPath) throws Exception {
        Project targetProject = findOpenProject(projectPath);
        ProjectDiagnostics projectDiags = new ProjectDiagnostics(ProjectUtils.getInformation(targetProject).getDisplayName());

        List<FileObject> filesInError = findFilesInError(targetProject);

        if (!filesInError.isEmpty()) {
            List<CompletableFuture<Void>> futures = new ArrayList<>();
            for (FileObject fo : filesInError) {
                CompletableFuture<Void> future = CompletableFuture.runAsync(() -> {
                    try {
                        JavaSource javaSource = JavaSource.forFileObject(fo);
                        if (javaSource != null) {
                            javaSource.runUserActionTask(controller -> {
                                controller.toPhase(JavaSource.Phase.RESOLVED);
                                List<? extends Diagnostic> diagnostics = controller.getDiagnostics();
                                for (Diagnostic d : diagnostics) {
                                    projectDiags.addJavacAlert(new JavacAlert(
                                            fo.getPath(),
                                            d.getKind().toString(),
                                            (int) d.getLineNumber(),
                                            (int) d.getColumnNumber(),
                                            d.getMessage(null)
                                    ));
                                }
                            }, true);
                        }
                    } catch (IOException e) {
                        projectDiags.addJavacAlert(new JavacAlert(fo.getPath(), "ERROR", -1, -1, "Error processing file: " + e.getMessage()));
                    }
                });
                futures.add(future);
            }
            CompletableFuture.allOf(futures.toArray(new CompletableFuture[0])).join();
        }

        ProjectProblemsProvider problemProvider = targetProject.getLookup().lookup(ProjectProblemsProvider.class);
        if (problemProvider != null) {
            Collection<? extends ProjectProblemsProvider.ProjectProblem> problems = problemProvider.getProblems();
            for (ProjectProblemsProvider.ProjectProblem problem : problems) {
                projectDiags.addProjectAlert(new ProjectAlert(
                        problem.getDisplayName(),
                        problem.getDescription(),
                        "PROJECT",
                        problem.getSeverity().toString(),
                        problem.isResolvable()
                ));
            }
        }
        return projectDiags;
    }

    /**
     * Locates all Java source files with compilation errors in the project.
     * <p>
     * Scans all Java source groups and uses the parsing cache to identify files
     * currently flagged with errors.
     * </p>
     *
     * @param project The target project.
     * @return A list of FileObjects in error.
     */
    public static List<FileObject> findFilesInError(Project project) {
        List<FileObject> results = new ArrayList<>();
        Sources sources = ProjectUtils.getSources(project);
        SourceGroup[] groups = sources.getSourceGroups(JavaProjectConstants.SOURCES_TYPE_JAVA);
        for (SourceGroup sg : groups) {
            FileObject root = sg.getRootFolder();
            URL rootUrl = root.toURL();
            try {
                Collection<? extends URL> files = ErrorsCache.getAllFilesInError(rootUrl);
                if (files != null) {
                    for (URL url : files) {
                        FileObject fo = URLMapper.findFileObject(url);
                        if (fo != null && !fo.isFolder() && "text/x-java".equals(fo.getMIMEType())) {
                            results.add(fo);
                        }
                    }
                }
            } catch (Exception e) {
                log.warn("Error querying ErrorsCache for root: " + root.getPath(), e);
            }
        }
        return results;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Resolves each path via {@link #findProject(String)} so both open and
     * closed NetBeans projects can be attached cleanly in one atomic batch.</p>
     *
     * @param projectPaths List of absolute paths to project root directories.
     * @return Canonical paths of the attached or re-enabled projects.
     * @throws java.lang.Exception if any path is not a valid NetBeans project
     * directory.
     */
    @Override
    @AgiTool("Attaches one or more NetBeans projects (open or closed on disk) to this AGI session's context in a single batch.")
    public synchronized List<String> addProjectsToContext(
            @AgiToolParam(value = "List of absolute paths to project root directories (works for both open and closed NetBeans projects).", rendererId = "path") List<String> projectPaths) throws Exception {
        if (projectPaths == null || projectPaths.isEmpty()) {
            return Collections.emptyList();
        }
        List<String> processed = new ArrayList<>();
        List<NbProjectContextProvider> toEnableMd = new ArrayList<>();
        boolean structureChanged = false;

        for (String rawPath : new LinkedHashSet<>(projectPaths)) {
            Project project = findProject(rawPath);
            String canonicalPath = getCanonicalPath(project.getProjectDirectory());
            Optional<NbProjectContextProvider> existingOpt = getProjectProvider(canonicalPath);
            if (existingOpt.isPresent()) {
                NbProjectContextProvider existing = existingOpt.get();
                if (!existing.isProviding()) {
                    existing.setProviding(true, false);
                    toEnableMd.add(existing);
                }
            } else {
                NbProjectContextProvider pcp = new NbProjectContextProvider(this, project, false);
                childrenProviders.add(pcp);
                toEnableMd.add(pcp);
                structureChanged = true;
                log.info("Attached NbProjectContextProvider for: {} ({})", pcp.getName(), canonicalPath);
            }
            processed.add(canonicalPath);
        }

        syncMdResourcesBatch(toEnableMd, true);
        if (structureChanged) {
            propertyChangeSupport.firePropertyChange("childrenProviders", null, childrenProviders);
        }
        refreshOpenProjectIcons(processed);
        return processed;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Removes matching {@link NbProjectContextProvider} entries in a single
     * batch, unregisters their {@code anahata.md} files together, and disables
     * {@link #autoSyncOpenProjects} if an open project was explicitly removed
     * so it never reappears automatically.</p>
     *
     * @param projectPaths List of absolute paths to remove from context.
     * @return Canonical paths of the removed projects.
     * @throws java.lang.Exception if removal fails.
     */
    @Override
    @AgiTool("Permanently removes one or more projects from this AGI session's context (and unregisters their anahata.md files) so they will not be re-added on subsequent turns.")
    public synchronized List<String> removeProjectsFromContext(
            @AgiToolParam(value = "List of absolute paths to project root directories to remove from context.", rendererId = "path") List<String> projectPaths) throws Exception {
        if (projectPaths == null || projectPaths.isEmpty()) {
            return Collections.emptyList();
        }
        Set<String> targetCanonicalPaths = new LinkedHashSet<>();
        for (String rawPath : projectPaths) {
            FileObject dir = FileUtil.toFileObject(FileUtil.normalizeFile(new File(rawPath)));
            targetCanonicalPaths.add(dir != null ? getCanonicalPath(dir) : rawPath);
        }

        List<NbProjectContextProvider> removedProviders = new ArrayList<>();
        List<String> removedPaths = new ArrayList<>();
        boolean removedOpenProject = false;

        childrenProviders.removeIf(cp -> {
            if (cp instanceof NbProjectContextProvider pcp && targetCanonicalPaths.contains(pcp.getProjectPath())) {
                removedProviders.add(pcp);
                removedPaths.add(pcp.getProjectPath());
                pcp.setProviding(false, false);
                return true;
            }
            return false;
        });

        for (String path : removedPaths) {
            if (isProjectOpen(path)) {
                removedOpenProject = true;
                break;
            }
        }

        // If user explicitly removes an open project while autoSyncOpenProjects is ON,
        // disable autoSyncOpenProjects so it will never be re-added on the next turn.
        if (removedOpenProject && autoSyncOpenProjects) {
            super.setAutoSyncOpenProjects(false);
        }

        if (!removedProviders.isEmpty()) {
            syncMdResourcesBatch(removedProviders, false);
            propertyChangeSupport.firePropertyChange("childrenProviders", null, childrenProviders);
            refreshOpenProjectIcons(removedPaths);
            log.info("Removed {} project(s) from AGI context", removedProviders.size());
        }
        return removedPaths;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Exposes the NetBeans auto-sync toggle as an AI-callable tool.</p>
     *
     * @param enabled Whether to automatically mirror open NetBeans projects.
     */
    @Override
    @AgiTool("Enables or disables automatic synchronization of this AGI session's project context with all projects currently open in NetBeans.")
    public void setAutoSyncOpenProjects(
            @AgiToolParam("True to automatically mirror open NetBeans projects; false for explicit manual management.") boolean enabled) {
        super.setAutoSyncOpenProjects(enabled);
    }

    /**
     * Toggles the context provider state for a specific project.
     * <p>
     * Locates the appropriate provider by its canonical path and updates its
     * activation state. Triggers a recursive visual refresh of project icons in
     * the NetBeans UI.
     * </p>
     *
     * @param projectPath The absolute path of the project.
     * @param enabled Whether to enable the context provider.
     */
    @Override
    @AgiTool("Enables or disables the project context provider for a specific project.")
    public void setProjectProviderEnabled(
            @AgiToolParam(value = "The absolute path of the project.", rendererId = "path") String projectPath,
            @AgiToolParam("Whether to enable the context provider.") boolean enabled) {
        super.setProjectProviderEnabled(projectPath, enabled);
        try {
            Project p = findOpenProject(projectPath);
            FilesContextActionLogic.fireRefreshRecursive(p.getProjectDirectory());
        } catch (Exception ex) {
            log.debug("Failed to refresh project icons after toggle: {}", projectPath);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Triggers a coalesced NetBeans icon refresh after batch-toggling project
     * providing states.</p>
     */
    @Override
    public void setProjectsProviding(List<String> projectPaths, boolean enabled) {
        super.setProjectsProviding(projectPaths, enabled);
        refreshOpenProjectIcons(projectPaths);
    }

    /**
     * Refreshes IDE project annotations for any currently open projects in
     * {@code projectPaths}.
     *
     * @param projectPaths Canonical project paths to refresh.
     */
    private void refreshOpenProjectIcons(List<String> projectPaths) {
        if (projectPaths == null) {
            return;
        }
        for (String path : projectPaths) {
            try {
                if (isProjectOpen(path)) {
                    Project p = findOpenProject(path);
                    FilesContextActionLogic.fireRefreshRecursive(p.getProjectDirectory());
                }
            } catch (Exception ex) {
                log.debug("Failed to refresh project icons for: {}", path);
            }
        }
    }

    /**
     * Executes a project-level action.
     * <p>
     * Uses the project's action provider to trigger an asynchronous task. This
     * is suitable for actions like 'run', 'clean', or 'build'.
     * </p>
     *
     * @param projectPath The absolute path of the project.
     * @param action The action to invoke.
     * @throws Exception if the project is not open or the action is
     * unsupported.
     */
    @AgiTool("Invokes ('Fires and forgets') a NetBeans Project supported Action (like 'run' or 'build')  on a given open Project (via ActionProvider).\n"
            + "\n\nThis method is always asynchronous by design. (regardless of whether you specify the asynchronous parameter or not)"
            + "as this tool does not return any values nor you can ensure that the action finished when this tool returns."
            + "\nUse Maven.runGoals or JVM tools or any other synchronous tools if you need to ensure the action succeeded or the action you require produces an output you need")
    public void invokeAction(
            @AgiToolParam(value = "The absolute path of the project.", rendererId = "path") String projectPath,
            @AgiToolParam("The action to invoke") String action) throws Exception {
        Project project = findOpenProject(projectPath);
        ActionProvider ap = project.getLookup().lookup(ActionProvider.class);
        if (ap == null) {
            throw new IllegalArgumentException(project + " does not have ActionProvider");
        }
        Lookup context = project.getLookup();
        if (ap.isActionEnabled(action, context)) {
            ap.invokeAction(action, context);
        } else {
            throw new IllegalArgumentException("The '" + action + "' action is not supported or enabled for project '" + project + "'.");
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the list of active project child providers, implementing a
     * lazy-initialization pattern that registers a global IDE project state
     * listener on the first call.</p>
     *
     * @return A list of context providers.
     */
    @Override
    public synchronized List<ContextProvider> getChildrenProviders() {
        if (!listening) {
            OpenProjects.getDefault().addPropertyChangeListener(this);
            listening = true;
            if (autoSyncOpenProjects) {
                syncOpenProjects();
            }
        }
        return childrenProviders;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Reconciles {@link #childrenProviders} against {@link OpenProjects} in one
     * single batched pass (adding newly opened projects and removing closed
     * ones) strictly when {@link #autoSyncOpenProjects} is enabled.</p>
     */
    @Override
    protected synchronized void syncOpenProjects() {
        if (!autoSyncOpenProjects) {
            return;
        }
        Project[] openProjects = OpenProjects.getDefault().getOpenProjects();
        List<String> currentPaths = new ArrayList<>();
        List<NbProjectContextProvider> addedProviders = new ArrayList<>();
        List<NbProjectContextProvider> removedProviders = new ArrayList<>();

        for (Project p : openProjects) {
            String path = getCanonicalPath(p.getProjectDirectory());
            currentPaths.add(path);
            if (getProjectProvider(path).isEmpty()) {
                NbProjectContextProvider pcp = new NbProjectContextProvider(this, p, false);
                childrenProviders.add(pcp);
                addedProviders.add(pcp);
                log.info("Auto-synced NbProjectContextProvider for open project: {}", pcp.getName());
            }
        }
        childrenProviders.removeIf(cp -> {
            if (cp instanceof NbProjectContextProvider pcp && !currentPaths.contains(pcp.getProjectPath())) {
                log.info("Auto-removing NbProjectContextProvider for closed project at: {}", pcp.getProjectPath());
                pcp.setProviding(false, false);
                removedProviders.add(pcp);
                return true;
            }
            return false;
        });

        if (!addedProviders.isEmpty()) {
            syncMdResourcesBatch(addedProviders, true);
        }
        if (!removedProviders.isEmpty()) {
            syncMdResourcesBatch(removedProviders, false);
        }
        if (!addedProviders.isEmpty() || !removedProviders.isEmpty()) {
            propertyChangeSupport.firePropertyChange("childrenProviders", null, childrenProviders);
        }
    }

    /**
     * Returns a project context provider by path.
     * <p>
     * Filters the active provider hierarchy for a project context provider that
     * matches the specified canonical path.
     * </p>
     *
     * @param projectPath The canonical path.
     * @return An Optional containing the provider.
     */
    @Override
    public Optional<NbProjectContextProvider> getProjectProvider(String projectPath) {
        return childrenProviders.stream()
                .filter(cp -> cp instanceof NbProjectContextProvider)
                .map(cp -> (NbProjectContextProvider) cp)
                .filter(gcp -> gcp.getProjectPath().equals(projectPath))
                .findFirst();
    }

    /**
     * Resolves a FileObject to its canonical physical path.
     * <p>
     * Attempts to normalize the file and resolve it via standard Java NIO
     * canonical path resolution. Falls back to the standard path string if the
     * resolution fails.
     * </p>
     *
     * @param fo The FileObject.
     * @return The canonical path string.
     */
    public static String getCanonicalPath(FileObject fo) {
        if (fo == null) {
            return null;
        }
        File f = FileUtil.toFile(fo);
        if (f != null) {
            try {
                return f.getCanonicalPath();
            } catch (IOException e) {
                log.debug("Canonical path resolution failed for: {}", f.getPath());
            }
        }
        return fo.getPath();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Listens for IDE global project state changes and triggers a
     * synchronization of the context provider hierarchy whenever projects are
     * opened or closed.</p>
     *
     * @param evt The property change event from the IDE.
     */
    @Override
    public void propertyChange(PropertyChangeEvent evt) {
        if (OpenProjects.PROPERTY_OPEN_PROJECTS.equals(evt.getPropertyName()) && autoSyncOpenProjects) {
            syncOpenProjects();
        }
    }

    /**
     * Returns the root NetBeansProjects directory.
     * <p>
     * Queries the NetBeans project chooser for the standardized projects folder
     * location, falling back to a default folder in the user's home directory.
     * </p>
     *
     * @return Absolute path to the projects folder.
     */
    private String getNetBeansProjectsFolder() {
        File f = ProjectChooser.getProjectsFolder();
        return f != null ? f.getAbsolutePath() : System.getProperty("user.home") + File.separator + "NetBeansProjects";
    }
}
