/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.persistence;

import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import lombok.Getter;
import lombok.Setter;
import lombok.experimental.Accessors;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.message.AbstractMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.BlobPart;
import uno.anahata.asi.agi.message.ModelTextPart;
import uno.anahata.asi.agi.message.UserTextPart;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.internal.TextUtils;

/**
 * Plain-text companion serializer for AGI sessions.
 * <p>
 * Serializes an active {@link Agi} session into a lightweight, version-immune plain-text
 * backup ("just-in-case" format) containing metadata, active context providers, and
 * chronological dialogue turns.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@Getter
@Setter
@Accessors(chain = true)
public class AgiPlainTextSerializer {

    /**
     * Reusable default serializer instance.
     */
    private static final AgiPlainTextSerializer INSTANCE = new AgiPlainTextSerializer();

    /**
     * Whether to include model reasoning thoughts in the backup. Defaults to false.
     */
    private boolean includeThoughts = false;

    /**
     * Whether to include tool call invocations in the backup. Defaults to true.
     */
    private boolean includeToolCalls = true;

    /**
     * Whether to include the active context providers table in the backup header. Defaults to true.
     */
    private boolean includeContextProviders = true;

    /**
     * Gets the global default serializer instance.
     *
     * @return The singleton serializer instance.
     */
    public static AgiPlainTextSerializer getInstance() {
        return INSTANCE;
    }

    /**
     * Constructs a new plain-text serializer with default settings.
     */
    public AgiPlainTextSerializer() {
    }

    /**
     * Serializes an AGI session into the standard just-in-case plain-text format.
     *
     * @param agi The AGI session to serialize.
     * @return The formatted plain-text backup string.
     */
    public String serialize(Agi agi) {
        StringBuilder sb = new StringBuilder();
        String sessionId = agi.getConfig().getSessionId();
        String nick = agi.getNickname() != null ? agi.getNickname() : agi.getDisplayName();
        String model = agi.getSelectedModel() != null ? agi.getSelectedModel().getModelId() : "N/A";

        sb.append("================================================================================\n");
        sb.append("ANAHATA AGI SESSION BACKUP: ").append(sessionId).append("\n");
        sb.append("Nickname   : ").append(nick).append("\n");
        sb.append("Model ID   : ").append(model).append("\n");
        sb.append("Saved At   : ").append(Instant.now().toString()).append("\n");
        sb.append("================================================================================\n\n");

        if (includeContextProviders && agi.getContextManager() != null) {
            sb.append("### Active Context Providers\n\n");
            sb.append("| ID | Name | Description | Providing |\n");
            sb.append("|---|---|---|---|\n");

            List<ContextProvider> activeProviders = new ArrayList<>();
            for (ContextProvider rootProvider : agi.getContextManager().getProviders()) {
                for (ContextProvider cp : rootProvider.getFlattenedHierarchy(true)) {
                    if (cp.isProviding()) {
                        activeProviders.add(cp);
                    }
                }
            }

            for (ContextProvider cp : activeProviders) {
                String id = cp.getFullyQualifiedId();
                String name = cp.getName() != null ? cp.getName().replace("|", "\\|").replace("\n", " ").trim() : "";
                String desc = cp.getDescription() != null ? cp.getDescription().replace("|", "\\|").replace("\n", " ").trim() : "";
                if (desc.length() > 100) {
                    desc = desc.substring(0, 97) + "...";
                }
                String providingStr = cp.isEffectivelyProviding() ? "true" : "false";

                sb.append("| `").append(id).append("` | ")
                  .append(name).append(" | ")
                  .append(desc).append(" | ")
                  .append(providingStr).append(" |\n");
            }
            sb.append("\n\n");
        }

        sb.append("================================================================================\n");
        sb.append("CONVERSATION\n");
        sb.append("================================================================================\n");

        List<AbstractMessage> history = agi.getContextManager().getHistory();
        int turnCount = 0;
        for (AbstractMessage msg : history) {
            if (msg.isEffectivelyPruned()) {
                continue;
            }

            long msgId = msg.getSequentialId();
            String from = (msg.getFrom() != null && !msg.getFrom().isBlank()) ? msg.getFrom() : msg.getRole().name();

            StringBuilder turnContent = new StringBuilder();
            for (AbstractPart part : msg.getParts()) {
                if (part.isEffectivelyPruned()) {
                    continue;
                }

                if (part instanceof UserTextPart utp) {
                    String t = utp.getText();
                    if (t != null && !t.isBlank()) {
                        if (turnContent.length() > 0) {
                            turnContent.append("\n\n");
                        }
                        turnContent.append(t.trim());
                    }
                } else if (part instanceof ModelTextPart mtp) {
                    if (mtp.isThought()) {
                        if (includeThoughts) {
                            String t = mtp.getText();
                            if (t != null && !t.isBlank()) {
                                if (turnContent.length() > 0) {
                                    turnContent.append("\n\n");
                                }
                                turnContent.append("[Thought]\n").append(t.trim());
                            }
                        }
                    } else {
                        String t = mtp.getText();
                        if (t != null && !t.isBlank()) {
                            if (turnContent.length() > 0) {
                                turnContent.append("\n\n");
                            }
                            turnContent.append(t.trim());
                        }
                    }
                } else if (part instanceof BlobPart bp) {
                    if (turnContent.length() > 0) {
                        turnContent.append("\n\n");
                    }
                    turnContent.append("[Attachment: ").append(bp.getMimeType())
                               .append(" (").append(bp.getData() != null ? bp.getData().length : 0).append(" bytes)]");
                } else if (part instanceof AbstractToolCall tc) {
                    if (includeToolCalls) {
                        if (turnContent.length() > 0) {
                            turnContent.append("\n\n");
                        }
                        String argsSummary = TextUtils.formatValue(tc.getEffectiveArgs());
                        if (argsSummary.length() > 200) {
                            argsSummary = argsSummary.substring(0, 197) + "...";
                        }
                        turnContent.append("[Tool Call: ").append(tc.getToolName()).append("(").append(argsSummary).append(")]");
                    }
                }
            }

            if (turnContent.length() == 0 && !msg.getParts().isEmpty()) {
                for (AbstractPart part : msg.getParts()) {
                    if (part instanceof AbstractToolCall tc) {
                        if (turnContent.length() > 0) {
                            turnContent.append(", ");
                        }
                        turnContent.append(tc.getToolName());
                    }
                }
                if (turnContent.length() > 0) {
                    turnContent.insert(0, "[Executed Tools: ").append("]");
                }
            }

            turnCount++;
            sb.append("\n--- [#" + msgId + "][" + from + "] ---\n");
            if (turnContent.length() > 0) {
                sb.append(turnContent.toString().trim()).append("\n");
            } else {
                sb.append("[No text parts]\n");
            }
        }

        sb.append("\n================================================================================\n");
        sb.append("END OF CONVERSATION (Total Active Messages in Context: ").append(turnCount).append(")\n");
        sb.append("================================================================================\n");

        return sb.toString();
    }
}
