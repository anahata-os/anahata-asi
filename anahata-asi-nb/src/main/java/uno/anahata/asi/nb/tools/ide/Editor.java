/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.nb.tools.ide;

import java.awt.Container;
import java.awt.Rectangle;
import java.awt.geom.Point2D;
import java.io.File;
import java.lang.reflect.InvocationTargetException;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import javax.swing.JEditorPane;
import javax.swing.text.Document;
import javax.swing.text.Element;
import javax.swing.text.JTextComponent;
import lombok.extern.slf4j.Slf4j;
import org.netbeans.api.editor.EditorRegistry;
import org.netbeans.api.project.FileOwnerQuery;
import org.netbeans.api.project.Project;
import org.netbeans.modules.editor.NbEditorUtilities;
import org.openide.cookies.EditorCookie;
import org.openide.cookies.LineCookie;
import org.openide.filesystems.FileObject;
import org.openide.filesystems.FileUtil;
import org.openide.loaders.DataObject;
import org.openide.loaders.DataObjectNotFoundException;
import org.openide.text.Line;
import org.openide.text.Line.ShowOpenType;
import org.openide.text.Line.ShowVisibilityType;
import org.openide.windows.Mode;
import org.openide.windows.TopComponent;
import org.openide.windows.WindowManager;
import uno.anahata.asi.nb.AgiTopComponent;
import uno.anahata.asi.nb.AsiCardsTopComponent;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.swing.internal.SwingUtils;
import uno.anahata.asi.agi.tool.AnahataToolkit;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiTool;

/**
 * Provides tools for interacting with the NetBeans editor, such as opening files,
 * closing files, and navigating to specific lines.
 *
 * @author anahata
 */
@Slf4j
@AgiToolkit("A toolkit for interacting with the NetBeans editor.")
public class Editor extends AnahataToolkit {

    /**
     * Constructs the NetBeans {@code Editor} toolkit with ambient context
     * providing disabled by default to avoid EDT polling stalls when multiple
     * AGI sessions run concurrently.
     */
    public Editor() {
        setProviding(false);
    }
    /**
     * {@inheritDoc}
     * <p>
     * Provides a real-time list of all open editor files, their associated projects, 
     * current caret positions (line/offset), active selections, and visible code snippets.
     * This information allows the ASI to "see" the current working context of the developer.
     * </p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        final List<TopComponent> editors = getOpenEditors();
        if (editors.isEmpty()) {
            return;
        }

        StringBuilder sb = new StringBuilder();
        sb.append(" Open Editor Files\n");
        sb.append("| File Path | Project | Mode | Line | Offset | Modified |\n");
        sb.append("|---|---|---|---|---|---|\n");

        List<String> snippets = new ArrayList<>();

        for (TopComponent tc : editors) {
            DataObject dobj = tc.getLookup().lookup(DataObject.class);
            if (dobj == null) {
                continue;
            }

            FileObject fo = dobj.getPrimaryFile();
            Project owner = FileOwnerQuery.getOwner(fo);
            String projectName = (owner != null) ? owner.getProjectDirectory().getNameExt() : "N/A";
            
            Mode mode = WindowManager.getDefault().findMode(tc);
            String modeName = (mode != null) ? mode.getName() : "N/A";

            // Search for realized JTextComponents
            int line = 0;
            int offset = -1;
            String selection = null;
            String visibleContent = null;
            String visibleRange = null;

            for (JTextComponent comp : EditorRegistry.componentList()) {
                if (NbEditorUtilities.getDataObject(comp.getDocument()) == dobj) {
                    Document doc = comp.getDocument();
                    Element root = doc.getDefaultRootElement();
                    
                    // Caret Info
                    offset = comp.getCaretPosition();
                    line = root.getElementIndex(offset) + 1;
                    
                    // Selection
                    selection = comp.getSelectedText();
                    
                    // Visible Snippet
                    try {
                        Rectangle vis = comp.getVisibleRect();
                        int startOff = comp.viewToModel2D(new Point2D.Double(vis.getX(), vis.getY()));
                        int endOff = comp.viewToModel2D(new Point2D.Double(vis.getX() + vis.getWidth(), vis.getY() + vis.getHeight()));
                        
                        int startIdx = root.getElementIndex(startOff);
                        int endIdx = root.getElementIndex(endOff);
                        visibleRange = (startIdx + 1) + "-" + (endIdx + 1);

                        StringBuilder visContent = new StringBuilder();
                        for (int i = startIdx; i <= endIdx; i++) {
                            Element lineElem = root.getElement(i);
                            visContent.append(doc.getText(lineElem.getStartOffset(), lineElem.getEndOffset() - lineElem.getStartOffset()));
                        }
                        visibleContent = visContent.toString();
                    } catch (Exception e) {
                        log.warn("Failed to extract visible snippet for {}", fo.getNameExt(), e);
                    }
                    break;
                }
            }

            sb.append("| ").append(fo.getPath()).append(" | ")
              .append(projectName).append(" | ")
              .append(modeName).append(" | ")
              .append(line > 0 ? line : "N/A").append(" | ")
              .append(offset >= 0 ? offset : "N/A").append(" | ")
              .append(dobj.isModified() ? "Y" : "N").append(" |\n");
            
            if (selection != null && !selection.isEmpty()) {
                snippets.add("**Selection in " + fo.getNameExt() + ":**\n```\n" + selection + "\n```");
            }
            
            if (visibleContent != null && !visibleContent.isBlank()) {
                snippets.add("**Visible Lines in " + fo.getNameExt() + " (" + visibleRange + "):**\n```\n" + visibleContent + "```");
            }
        }
        
        ragMessage.addTextPart(sb.toString());
        for (String snippet : snippets) {
            ragMessage.addTextPart(snippet);
        }
    }

    /**
     * Opens a specified file in the NetBeans editor and optionally scrolls to a specific line.
     * @param filePath The absolute path of the file to open.
     * @param scrollToLine The line number to scroll to (1-based).
     * @return a message indicating the result of the operation.
     * @throws Exception if an error occurs.
     */
    @AgiTool("Opens a specified file in the NetBeans editor and optionally scrolls to a specific line.")
    public String openFile(
            @AgiToolParam(value = "The absolute path of the file to open.", rendererId = "path") String filePath,
            @AgiToolParam("The line number to scroll to (1-based).") Integer scrollToLine) throws Exception {
        
        if (filePath == null || filePath.trim().isEmpty()) {
            return "Error: The 'filePath' parameter was not set.";
        }
        
        File file = new File(filePath);
        if (!file.exists()) {
            return "Error: File does not exist at path: " + filePath;
        }
        
        FileObject fileObject = FileUtil.toFileObject(FileUtil.normalizeFile(file));
        if (fileObject == null) {
            return "Error: Could not find or create a FileObject for: " + filePath;
        }
        
        DataObject dataObject = DataObject.find(fileObject);
        EditorCookie editorCookie = dataObject.getLookup().lookup(EditorCookie.class);
        
        if (editorCookie != null) {
            SwingUtils.runInEDT(() -> {
                try {
                    editorCookie.open();
                    if (scrollToLine != null && scrollToLine > 0) {
                        LineCookie lineCookie = dataObject.getLookup().lookup(LineCookie.class);
                        if (lineCookie != null) {
                            int lineIndex = scrollToLine - 1;
                            Line.Set lineSet = lineCookie.getLineSet();
                            if (lineIndex < lineSet.getLines().size()) {
                                Line line = lineSet.getLines().get(lineIndex);
                                line.show(ShowOpenType.OPEN, ShowVisibilityType.FOCUS);
                            }
                        }
                    }
                } catch (Exception e) {
                    log.error("Failed to navigate to line: " + scrollToLine, e);
                }
            });
            String scrollMessage = (scrollToLine != null) ? " and scroll to line " + scrollToLine : "";
            return "Successfully requested to open file: " + filePath + scrollMessage;
        } else {
            return "Error: The specified file is not an editable text file.";
        }
    }

    /**
     * Gets a list of all files open in the editor, including their path and unsaved changes status.
     * @return a string listing the open files.
     */
    @AgiTool("Gets a list of all files open in the editor")
    public String getOpenFiles() {
        final List<TopComponent> editors = getOpenEditors();
        if (editors.isEmpty()) {
            return "No files are currently open in the editor.";
        }

        StringBuilder sb = new StringBuilder();
        for (TopComponent tc : editors) {
            DataObject dobj = tc.getLookup().lookup(DataObject.class);
            if (dobj != null) {
                boolean modified = dobj.isModified();
                FileObject fo = dobj.getPrimaryFile();
                sb.append("File: ").append(fo.getPath())
                  .append(" [unsavedChanges=").append(modified).append("]")
                  .append("\n");
            }
        }
        return sb.toString();
    }

    /**
     * Closes all files currently open in the IDE.
     * @return a summary of the operation.
     */
    @AgiTool("Closes all files currently open in the IDE.")
    public String closeAllFiles() {
        final List<String> closedFiles = new ArrayList<>();
        try {
            SwingUtils.runInEDTAndWait(() -> {
                Set<TopComponent> opened = WindowManager.getDefault().getRegistry().getOpened();
                for (TopComponent tc : opened) {
                    if (isFileEditor(tc)) {
                        String name = tc.getDisplayName();
                        if (tc.close()) {
                            closedFiles.add(name);
                        }
                    }
                }
            });
        } catch (InterruptedException | InvocationTargetException e) {
            log.error("Failed to close all files", e);
            return "Error while closing files: " + e.getMessage();
        }
        return closedFiles.isEmpty() ? "No files were open to close." : "Closed the following files: " + String.join(", ", closedFiles);
    }

    /**
     * Gathers all TopComponents that are considered genuine file editors.
     * <p>
     * This method filters the global set of opened components to identify those
     * that wrap a {@link DataObject} and are intended for source editing.
     * </p>
     * 
     * @return A list of open editor TopComponents.
     */
    private List<TopComponent> getOpenEditors() {
        final List<TopComponent> editors = new ArrayList<>();
        try {
            SwingUtils.runInEDTAndWait(() -> {
                Set<TopComponent> opened = WindowManager.getDefault().getRegistry().getOpened();
                for (TopComponent tc : opened) {
                    if (isFileEditor(tc)) {
                        editors.add(tc);
                    }
                }
            });
        } catch (InterruptedException | InvocationTargetException e) {
            log.error("Failed to get open editors", e);
        }
        return editors;
    }

    /**
     * Determines if a given TopComponent is a file editor based on architectural heuristics.
     * <p>
     * A TopComponent is considered an editor if it has an associated {@link DataObject}
     * and either resides in the "editor" mode or is a multiview component (the standard
     * wrapper for NetBeans editors). Components belonging to the Anahata framework itself
     * (like {@link AgiTopComponent}) are explicitly excluded to prevent recursion.
     * </p>
     * 
     * @param tc The TopComponent to evaluate.
     * @return {@code true} if the component is a file editor, {@code false} otherwise.
     */
    private boolean isFileEditor(TopComponent tc) {
        if (tc instanceof AgiTopComponent || tc instanceof AsiCardsTopComponent) {
            return false;
        }

        String className = tc.getClass().getName();
        boolean isMultiview = className.contains("MultiViewCloneableTopComponent");

        Mode mode = WindowManager.getDefault().findMode(tc);
        String modeName = (mode != null) ? mode.getName() : "";

        DataObject dobj = tc.getLookup().lookup(DataObject.class);

        // Architectural rule: It's an editor if it has a DataObject AND
        // either is a multiview component OR is explicitly in the 'editor' mode.
        return dobj != null && (isMultiview || "editor".equals(modeName));
    }

    /**
     * Resolves the {@link EditorCookie} for a given NetBeans {@link FileObject}.
     *
     * @param fo The NetBeans FileObject to inspect.
     * @return The EditorCookie instance, or null if not found or unresolvable.
     */
    public static EditorCookie getEditorCookie(FileObject fo) {
        if (fo == null || !fo.isValid()) {
            return null;
        }
        try {
            DataObject dobj = DataObject.find(fo);
            return (dobj != null) ? dobj.getLookup().lookup(EditorCookie.class) : null;
        } catch (DataObjectNotFoundException e) {
            log.warn("DataObject not found for {}: {}", fo.getNameExt(), e.getMessage());
            return null;
        }
    }

    /**
     * Checks if a file is currently open in an active, visible NetBeans UI editor tab.
     *
     * @param fo The NetBeans FileObject to check.
     * @return true if the file is open in a visible/opened TopComponent in the UI editor.
     */
    public static boolean isFileOpenInEditorTab(FileObject fo) {
        return isFileOpenInEditorTab(getEditorCookie(fo));
    }

    /**
     * Checks if an EditorCookie is currently open in an active, visible NetBeans UI editor tab.
     *
     * @param ec The EditorCookie to inspect.
     * @return true if the cookie has an open pane in a visible/opened TopComponent in the UI editor.
     */
    public static boolean isFileOpenInEditorTab(EditorCookie ec) {
        if (ec == null || ec.getOpenedPanes() == null) {
            return false;
        }
        for (JEditorPane pane : ec.getOpenedPanes()) {
            if (pane.isShowing()) {
                return true;
            }
            Container parent = pane.getParent();
            while (parent != null) {
                if (parent instanceof TopComponent tc && tc.isOpened()) {
                    return true;
                }
                parent = parent.getParent();
            }
        }
        return false;
    }
}
