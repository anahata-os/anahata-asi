/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.toolkit;

import java.util.List;
import java.util.stream.Collectors;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.AbstractAsiContainer;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.BasicContextProvider;
import uno.anahata.asi.agi.context.ContextManager;
import uno.anahata.asi.agi.message.AbstractMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.BlobPart;
import uno.anahata.asi.agi.message.ModelTextPart;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.message.TextPart;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;

/**
 * Hierarchical {@link uno.anahata.asi.agi.context.ContextProvider} giving a parent AGI live,
 * toggleable, token-budgeted visibility into one of its spawned child AGI sessions.
 * <p>
 * Stores <b>only</b> {@link #childSessionId} (never a direct {@link Agi} reference) so Kryo
 * serialization remains completely free of cross-session reference cycles. Scope settings
 * (metadata, summary, managed resources, and backwards token-budgeted trailing history) can be
 * tuned independently per child session.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@Getter
public class ChildAgiContextProvider extends BasicContextProvider {

    /**
     * The unique session UUID of the spawned child AGI (soft reference — zero hard Agi pointer).
     */
    private final String childSessionId;

    /**
     * Whether to include core child session metadata (model, status, context usage, history length).
     */
    private boolean includeMetadata = true;

    /**
     * Whether to include the child AGI's task dashboard / conversation summary.
     */
    private boolean includeSummary = true;

    /**
     * Whether to include the child AGI's managed resources table. Defaults to {@code false} to keep
     * parent prompts lean when children hold large file sets.
     */
    private boolean includeResources = false;

    /**
     * Maximum trailing conversation history token budget to include walking backwards from the child's
     * latest message ({@code 0} omits history; {@code < 0} includes all). Defaults to {@code 2000}.
     */
    private int historyMaxTokens = 2000;

    /**
     * Whether completed tool call summaries are included in the trailing history slice.
     */
    private boolean includeToolCalls = false;

    /**
     * Whether model reasoning thought parts are included in the trailing history slice.
     */
    private boolean includeThoughts = false;

    /**
     * Constructs a new ChildAgiContextProvider bound under an {@link AsiContainer} toolkit.
     *
     * @param parentToolkit The owning {@link AsiContainer} toolkit context provider.
     * @param childSessionId The unique UUID of the spawned child AGI session.
     * @param initialDisplayName The initial human-readable display name of the child session.
     */
    public ChildAgiContextProvider(AsiContainer parentToolkit, String childSessionId, String initialDisplayName) {
        super(
                "ChildAgi." + childSessionId,
                "Child AGI: " + initialDisplayName,
                "Live scope-configurable telemetry and trailing history for child AGI session " + childSessionId
        );
        this.parent = parentToolkit;
        this.childSessionId = childSessionId;
    }

    /**
     * Resolves the live child {@link Agi} dynamically from the container registry without holding
     * a persistent object reference.
     *
     * @return The active child {@link Agi}, or {@code null} if disposed or not currently registered.
     */
    public Agi resolveChildAgi() {
        if (!(getParentProvider() instanceof AsiContainer ac)) {
            return null;
        }
        AbstractAsiContainer container = ac.getAsiContainer();
        if (container == null) {
            return null;
        }
        return container.getActiveAgis().stream()
                .filter(a -> childSessionId.equals(a.getConfig().getSessionId()))
                .findFirst()
                .orElse(null);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Dynamically reflects the child AGI's current display name (nickname or short ID).
     * </p>
     */
    @Override
    public String getName() {
        Agi child = resolveChildAgi();
        return child != null ? "Child AGI: " + child.getDisplayName() : super.getName();
    }

    /**
     * Toggles whether metadata headers are included and notifies listeners.
     *
     * @param includeMetadata {@code true} to include child metadata.
     */
    public void setIncludeMetadata(boolean includeMetadata) {
        boolean old = this.includeMetadata;
        if (old != includeMetadata) {
            this.includeMetadata = includeMetadata;
            propertyChangeSupport.firePropertyChange("includeMetadata", old, includeMetadata);
        }
    }

    /**
     * Toggles whether the child's task summary is included and notifies listeners.
     *
     * @param includeSummary {@code true} to include the child's summary.
     */
    public void setIncludeSummary(boolean includeSummary) {
        boolean old = this.includeSummary;
        if (old != includeSummary) {
            this.includeSummary = includeSummary;
            propertyChangeSupport.firePropertyChange("includeSummary", old, includeSummary);
        }
    }

    /**
     * Toggles whether the child's managed resources table is included and notifies listeners.
     *
     * @param includeResources {@code true} to include the managed resources table.
     */
    public void setIncludeResources(boolean includeResources) {
        boolean old = this.includeResources;
        if (old != includeResources) {
            this.includeResources = includeResources;
            propertyChangeSupport.firePropertyChange("includeResources", old, includeResources);
        }
    }

    /**
     * Updates the trailing conversation history token budget and notifies listeners.
     *
     * @param historyMaxTokens Maximum trailing history tokens ({@code 0} = none, {@code > 0} = token cap).
     */
    public void setHistoryMaxTokens(int historyMaxTokens) {
        int clamped = Math.max(0, historyMaxTokens);
        int old = this.historyMaxTokens;
        if (old != clamped) {
            this.historyMaxTokens = clamped;
            propertyChangeSupport.firePropertyChange("historyMaxTokens", old, clamped);
        }
    }

    /**
     * Toggles whether completed tool calls are included in the trailing history slice.
     *
     * @param includeToolCalls {@code true} to include completed tool calls.
     */
    public void setIncludeToolCalls(boolean includeToolCalls) {
        boolean old = this.includeToolCalls;
        if (old != includeToolCalls) {
            this.includeToolCalls = includeToolCalls;
            propertyChangeSupport.firePropertyChange("includeToolCalls", old, includeToolCalls);
        }
    }

    /**
     * Toggles whether model thought parts are included in the trailing history slice.
     *
     * @param includeThoughts {@code true} to include reasoning thought parts.
     */
    public void setIncludeThoughts(boolean includeThoughts) {
        boolean old = this.includeThoughts;
        if (old != includeThoughts) {
            this.includeThoughts = includeThoughts;
            propertyChangeSupport.firePropertyChange("includeThoughts", old, includeThoughts);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Emits scoped metadata, task dashboard summary, optional managed resources table, and
     * token-budgeted trailing conversation history for this child AGI.
     * </p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) {
        Agi child = resolveChildAgi();
        if (child == null) {
            ragMessage.addTextPart("### Child AGI (`" + childSessionId + "`)\n- **Status**: Inactive / Disposed\n");
            return;
        }

        StringBuilder sb = new StringBuilder();
        sb.append("### Child AGI: ").append(child.getDisplayName())
                .append(" (`").append(childSessionId).append("`)\n");

        if (includeMetadata) {
            String modelId = child.getSelectedModel() != null ? child.getSelectedModel().getModelId() : "None";
            String providerUuid = (child.getSelectedModel() != null && child.getSelectedModel().getProvider() != null)
                    ? child.getSelectedModel().getProvider().getUuid()
                    : "None";
            sb.append("- **Status**: ").append(child.getStatusManager().getCurrentStatus())
                    .append(" | **Open**: ").append(child.isOpen())
                    .append(" | **Model**: `").append(modelId).append("` (`").append(providerUuid)
                    .append("`, Thinking: ").append(child.getRequestConfig().getThinkingLevel()).append(")\n");
            sb.append("- **History**: ").append(child.getContextManager().getHistory().size()).append(" msgs")
                    .append(" | **Resources**: ").append(child.getResourceManager().getResourcesList().size())
                    .append(" | **Context**: ").append(String.format("%.1f%%", child.getContextWindowUsage() * 100.0))
                    .append("\n");
            String toolkits = child.getToolManager().getEnabledToolkits().stream()
                    .map(tk -> tk.getName())
                    .collect(Collectors.joining(", "));
            sb.append("- **Enabled Toolkits**: ").append(toolkits.isEmpty() ? "None" : toolkits).append("\n");
        }

        if (includeSummary) {
            String summary = child.getConversationSummary();
            sb.append("- **Summary**: ").append(summary != null && !summary.isBlank() ? summary : "No summary available.").append("\n");
        }

        if (includeResources) {
            List<Resource> resources = child.getResourceManager().getResourcesList();
            if (!resources.isEmpty()) {
                sb.append("\n#### Managed Resources (").append(resources.size()).append(")\n");
                sb.append("| Name | UUID | Role | Providing | Mime |\n");
                sb.append("|---|---|---|---|---|\n");
                for (Resource r : resources) {
                    sb.append("| ").append(r.getName())
                            .append(" | `").append(r.getId()).append("`")
                            .append(" | ").append(r.getRole())
                            .append(" | ").append(r.isProviding())
                            .append(" | ").append(r.getMimeType())
                            .append(" |\n");
                }
            }
        }

        if (historyMaxTokens > 0) {
            List<AbstractMessage> slice = ContextManager.selectTrailingHistory(
                    child, historyMaxTokens, includeToolCalls, includeThoughts, false);
            if (!slice.isEmpty()) {
                sb.append("\n#### Trailing History (").append(slice.size())
                        .append(" msg(s), budget ").append(historyMaxTokens).append(" tokens)\n");
                boolean includePruned = child.getRequestConfig().isIncludePruned();
                for (AbstractMessage msg : slice) {
                    sb.append("\n**[Msg #").append(msg.getSequentialId())
                            .append(" | ").append(msg.getRole())
                            .append(" | ").append(msg.getFrom()).append("]**\n");
                    for (AbstractPart part : msg.getParts(includePruned)) {
                        if (part instanceof ModelTextPart mtp && mtp.isThought() && !includeThoughts) {
                            continue;
                        }
                        if (part instanceof AbstractToolCall<?, ?> call) {
                            if (!includeToolCalls) {
                                continue;
                            }
                            sb.append("- Tool `").append(call.getToolName()).append("` [")
                                    .append(call.getResponse().getStatus()).append("]\n");
                        } else if (part instanceof BlobPart) {
                            continue;
                        } else if (part instanceof TextPart tp && tp.getText() != null && !tp.getText().isBlank()) {
                            sb.append(tp.getText().trim()).append("\n");
                        }
                    }
                }
            }
        }

        ragMessage.addTextPart(sb.toString().trim());
    }
}
