/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.nb.tools.project.actions;

import java.util.logging.Logger;
import org.netbeans.api.project.Project;
import uno.anahata.asi.nb.AnahataInstaller;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.nb.tools.project.NbProjects;

/**
 * Stateless utility class containing the core logic for managing NetBeans 
 * Projects within an AI agi context.
 * 
 * @author anahata
 */
public class ProjectsContextActionLogic {

    /**
     * Logger instance for this class.
     */
    private static final Logger LOG = Logger.getLogger(ProjectsContextActionLogic.class.getName());

    /**
     * Checks if a specific project is currently active in the given agi's
     * context.
     *
     * @param project The project to check.
     * @param agi The agi session to check against.
     * @return {@code true} if the project is in context.
     */
    public static boolean isProjectInContext(Project project, Agi agi) {
        String path = NbProjects.getCanonicalPath(project.getProjectDirectory());
        return agi.getToolManager().getToolkitInstance(NbProjects.class)
                .flatMap(pt -> pt.getProjectProvider(path))
                .map(pcp -> pcp.isProviding())
                .orElse(false);
    }

    /**
     * Checks whether a specific project is attached to the given AGI's
     * {@link NbProjects} toolkit (regardless of whether {@code providing} is
     * currently paused or active).
     *
     * @param agi The AGI session to inspect.
     * @param project The NetBeans project to check.
     * @return {@code true} if a project context provider exists for the project
     * in this session.
     */
    public static boolean isProjectAttached(Project project, Agi agi) {
        String path = NbProjects.getCanonicalPath(project.getProjectDirectory());
        return agi.getToolManager().getToolkitInstance(NbProjects.class)
                .flatMap(pt -> pt.getProjectProvider(path))
                .isPresent();
    }
    /**
     * Counts how many active agi sessions have the given project in their context.
     * 
     * @param project The project to check.
     * @return The number of agis containing the project.
     */
    public static int countAgisProjectInContext(Project project) {
        int count = 0;
        for (Agi agi : AnahataInstaller.getContainer().getActiveAgis()) {
            if (isProjectInContext(project, agi)) {
                count++;
            }
        }
        return count;
    }
}
