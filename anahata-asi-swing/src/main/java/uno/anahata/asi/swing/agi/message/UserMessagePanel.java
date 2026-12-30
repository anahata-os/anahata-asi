/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.message;

import java.awt.Color;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.BorderFactory;
import javax.swing.border.Border;
import lombok.NonNull;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.BlobPart;
import uno.anahata.asi.agi.message.TextPart;
import uno.anahata.asi.agi.message.UserMessage;
import uno.anahata.asi.swing.agi.AgiPanel;

/**
 * A concrete implementation of {@link AbstractMessagePanel} specifically for rendering
 * {@link UserMessage} instances in the conversation history.
 *
 * @author anahata
 */
public class UserMessagePanel extends AbstractMessagePanel<UserMessage> {

    /**
     * Constructs a new UserMessagePanel.
     *
     * @param agiPanel The parent agi panel.
     * @param message The user message to render.
     */
    public UserMessagePanel(@NonNull AgiPanel agiPanel, @NonNull UserMessage message) {
        super(agiPanel, message);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Displays a clean, privacy-safe {@code "User"} sender label in the chat UI
     * so OS usernames and hostnames are never leaked during screen recordings.
     * </p>
     */
    @Override
    protected String getHeaderSender() {
        String color = message.isEffectivelyPruned() ? "#888888" : "#444444";
        return "<font color='" + color + "'><b>User</b></font> ";
    }

    /**
     * {@inheritDoc}
     * <p>
     * Appends message depth, pruned part count (when any parts are effectively pruned),
     * total token count, and per-modality token breakdown (e.g. {@code TEXT}, {@code IMAGE},
     * {@code AUDIO}, {@code VIDEO}, {@code PDF}) whenever binary attachments are present.
     * </p>
     */
    @Override
    protected String getHeaderSuffix() {
        boolean showPruned = agiConfig.isShowPruned();
        long prunedCount = message.getParts().stream().filter(AbstractPart::isEffectivelyPruned).count();
        Map<String, Integer> modalityTokens = new LinkedHashMap<>();
        boolean hasNonText = false;

        for (AbstractPart part : message.getParts(showPruned)) {
            int tokens = part.getTokenCount();
            String bucket = classifyPartModality(part);
            if (!"TEXT".equals(bucket)) {
                hasNonText = true;
            }
            modalityTokens.merge(bucket, tokens, Integer::sum);
        }

        StringBuilder sb = new StringBuilder();
        sb.append(String.format(" <font color='#aaaaaa' size='3'><i>(Depth: %d", message.getDepth()));
        if (prunedCount > 0) {
            sb.append(" • ").append(prunedCount).append(" pruned");
        }
        sb.append(")</i></font> ");

        int totalTokens = message.getTokenCount(showPruned);
        if (hasNonText && !modalityTokens.isEmpty()) {
            String breakdown = modalityTokens.entrySet().stream()
                    .filter(e -> e.getValue() > 0)
                    .map(e -> String.format("%s: %,d", e.getKey(), e.getValue()))
                    .collect(Collectors.joining(", "));
            sb.append(String.format("<font color='#888888'><b>[%,d | %s]</b></font>", totalTokens, breakdown));
        } else {
            sb.append(String.format("<font color='#888888'><b>[%,d]</b></font>", totalTokens));
        }
        return sb.toString();
    }

    /**
     * Classifies a user message part into a compact modality bucket for header telemetry.
     *
     * @param part The part to classify.
     * @return Uppercase modality label ({@code TEXT}, {@code IMAGE}, {@code AUDIO}, {@code VIDEO}, {@code PDF}, or {@code FILE}).
     */
    private static String classifyPartModality(AbstractPart part) {
        if (part instanceof TextPart) {
            return "TEXT";
        }
        if (part instanceof BlobPart bp) {
            String mime = bp.getMimeType() != null ? bp.getMimeType().toLowerCase() : "";
            if (mime.startsWith("image/")) {
                return "IMAGE";
            }
            if (mime.startsWith("audio/")) {
                return "AUDIO";
            }
            if (mime.startsWith("video/")) {
                return "VIDEO";
            }
            if (mime.equals("application/pdf")) {
                return "PDF";
            }
            return "FILE";
        }
        return "OTHER";
    }

    /** 
     * {@inheritDoc} 
     * <p>Returns the user header background color.</p>
     */
    @Override
    protected Color getHeaderStartColor() {
        return agiConfig.getTheme().getUserHeaderBg();
    }

    /** 
     * {@inheritDoc} 
     * <p>Returns the user content background color.</p>
     */
    @Override
    protected Color getHeaderEndColor() {
        return agiConfig.getTheme().getUserContentBg();
    }

    /** 
     * {@inheritDoc} 
     * <p>Returns the user header foreground color.</p>
     */
    @Override
    protected Color getHeaderForegroundColor() {
        return agiConfig.getTheme().getUserHeaderFg();
    }

    /** 
     * {@inheritDoc} 
     * <p>Returns the user message border.</p>
     */
    @Override
    protected Border getMessageBorder() {
        return BorderFactory.createLineBorder(agiConfig.getTheme().getUserBorder(), 1, true);
    }
}
