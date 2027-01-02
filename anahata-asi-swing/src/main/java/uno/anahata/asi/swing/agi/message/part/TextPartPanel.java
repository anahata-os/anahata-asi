/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.message.part;

import java.awt.Component;
import java.awt.FlowLayout;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import javax.swing.Box;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JPanel;
import lombok.Getter;
import lombok.NonNull;
import uno.anahata.asi.agi.message.TextPart;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.message.part.text.CodeBlockSegmentRenderer;
import uno.anahata.asi.swing.agi.message.part.text.AbstractTextSegmentRenderer;
import uno.anahata.asi.swing.agi.message.part.text.TextSegmentDescriptor;
import uno.anahata.asi.swing.agi.message.part.text.TextSegmentType;
import uno.anahata.asi.swing.icons.AudioModalityIcon;
import uno.anahata.asi.swing.icons.StopIcon;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.yam.tools.Speech;

/**
 * Renders a {@link uno.anahata.asi.agi.message.TextPart} into a list of JComponents,
 * handling markdown and code block rendering.
 * <p>
 * This panel supports incremental updates and <b>Higher-Level Persistence</b>: 
 * if a user edits a code block segment, this panel detects the save event, 
 * rebuilds the full markdown text, and updates the underlying model.
 * </p>
 *
 * @author anahata
 */
@Getter
public class TextPartPanel extends AbstractPartPanel<TextPart> {

    /** 
     * Regex pattern for identifying code blocks in markdown. 
     * It captures the language, the content, and the optional closing backticks.
     */
    private static final Pattern CODE_BLOCK_PATTERN = Pattern.compile("```([^\\s\\n]*)\\r?\\n([\\s\\S]*?)(?:\\r?\\n(```)|(```)|\\z)");

    /**
     * Cache of segment renderers to support incremental updates.
     */
    private final List<AbstractTextSegmentRenderer> cachedSegmentRenderers = new ArrayList<>();
    /**
     * The markdown text that was last rendered.
     */
    private String lastRenderedMarkdownText;

    /**
     * Header action button invoking {@link Speech} to read this text part aloud
     * (or stop active speech).
     */
    private JButton readAloudButton;

    /**
     * Constructs a new TextPartPanel.
     *
     * @param agiPanel The agi panel instance.
     * @param part The TextPart to be rendered.
     */
    public TextPartPanel(@NonNull AgiPanel agiPanel, @NonNull TextPart part) {
        super(agiPanel, part);
        Speech speech = agiPanel.getAgi().getToolkit(Speech.class).orElse(null);
        if (speech != null) {
            readAloudButton = new JButton(new AudioModalityIcon(14));
            agiConfig.forceSquare(readAloudButton, 14);
            readAloudButton.setToolTipText("Read Aloud (via Speech toolkit)");
            readAloudButton.addActionListener(e -> {
                if (speech.isSpeaking()) {
                    speech.stopSpeaking();
                } else {
                    speech.speakAsync(part.getText());
                }
            });
            new EdtPropertyChangeListener(this, speech, "speaking", evt -> {
                boolean active = Boolean.TRUE.equals(evt.getNewValue());
                readAloudButton.setIcon(active ? new StopIcon(14) : new AudioModalityIcon(14));
                readAloudButton.setToolTipText(active ? "Stop Reading Aloud" : "Read Aloud (via Speech toolkit)");
            });

            JPanel leftPanel = new JPanel(new FlowLayout(FlowLayout.LEFT, 4, 0));
            leftPanel.setOpaque(false);
            leftPanel.add(getCopyButton());
            leftPanel.add(readAloudButton);
            setLeftDecoration(leftPanel);
        }
    }

    /**
     * {@inheritDoc}
     * This method performs a diffing operation to reuse and update existing components
     * incrementally instead of clearing the entire panel.
     */
    @Override
    protected void renderContent() {
        String markdownText = part.getText();

        // Early exit if markdown text hasn't changed since last render
        if (Objects.equals(markdownText, lastRenderedMarkdownText)) {
            return;
        }
        lastRenderedMarkdownText = markdownText;

        if (markdownText == null || markdownText.trim().isEmpty()) {
            cachedSegmentRenderers.clear(); 
            getCentralContainer().removeAll();
            getCentralContainer().revalidate();
            getCentralContainer().repaint();
            return;
        }

        boolean isThought = part.isThought();
        List<TextSegmentDescriptor> newSegmentDescriptors = parseSegmentDescriptors(markdownText);

        // Perform diffing and update cachedSegmentRenderers
        updateCachedSegmentRenderers(newSegmentDescriptors, isThought);

        // Ensure components are in the correct order and add/remove incrementally
        for (int i = 0; i < cachedSegmentRenderers.size(); i++) {
            AbstractTextSegmentRenderer segmentRenderer = cachedSegmentRenderers.get(i);
            JComponent component = segmentRenderer.getComponent(); 
            if (component != null) {
                component.setAlignmentX(Component.LEFT_ALIGNMENT);
                if (i >= getCentralContainer().getComponentCount() || getCentralContainer().getComponent(i) != component) {
                    getCentralContainer().add(component, i);
                }
            }
        }
        
        // Remove trailing components (leftovers from previous renders with more segments)
        while (getCentralContainer().getComponentCount() > cachedSegmentRenderers.size()) {
            getCentralContainer().remove(getCentralContainer().getComponentCount() - 1);
        }
        
        // Add vertical glue to push content to the top
        getCentralContainer().add(Box.createVerticalGlue());

        getCentralContainer().revalidate();
        getCentralContainer().repaint();
    }

    /**
     * Parses the given markdown text into a list of {@link TextSegmentDescriptor}s.
     * This method identifies code blocks and regular text segments.
     *
     * @param markdownText The markdown text to parse.
     * @return A list of TextSegmentDescriptors.
     */
    private static List<TextSegmentDescriptor> parseSegmentDescriptors(String markdownText) {
        List<TextSegmentDescriptor> descriptors = new ArrayList<>();
        Matcher matcher = CODE_BLOCK_PATTERN.matcher(markdownText);
        int lastEnd = 0;

        while (matcher.find()) {
            // Preceding text segment
            if (matcher.start() > lastEnd) {
                String textSegmentContent = markdownText.substring(lastEnd, matcher.start());
                descriptors.add(new TextSegmentDescriptor(TextSegmentType.TEXT, textSegmentContent, null, true));
            }

            // Code block segment
            String language = matcher.group(1);
            String code = matcher.group(2);
            // If the closing backticks (group 3 or 4) are found, the block is closed.
            boolean closed = (matcher.group(3) != null && !matcher.group(3).isEmpty()) 
                    || (matcher.group(4) != null && !matcher.group(4).isEmpty());
            descriptors.add(new TextSegmentDescriptor(TextSegmentType.CODE, code, language, closed));

            lastEnd = matcher.end();
        }

        // Remaining text segment
        if (lastEnd < markdownText.length()) {
            String textSegmentContent = markdownText.substring(lastEnd);
            descriptors.add(new TextSegmentDescriptor(TextSegmentType.TEXT, textSegmentContent, null, false));
        }
        return descriptors;
    }

    /**
     * Performs a diffing operation to update the {@code cachedSegmentRenderers} list.
     * It reuses existing renderers, creates new ones, and removes old ones as needed.
     *
     * @param newSegmentDescriptors The list of segment descriptors parsed from the current markdown text.
     * @param isThought True if the text represents a model thought, false otherwise.
     */
    private void updateCachedSegmentRenderers(List<TextSegmentDescriptor> newSegmentDescriptors, boolean isThought) {
        boolean needsFullRebuild = false;

        if (newSegmentDescriptors.size() != cachedSegmentRenderers.size()) {
            needsFullRebuild = true;
        } else {
            for (int i = 0; i < newSegmentDescriptors.size(); i++) {
                TextSegmentDescriptor newDescriptor = newSegmentDescriptors.get(i);
                AbstractTextSegmentRenderer cachedRenderer = cachedSegmentRenderers.get(i);

                // Check if the cached renderer matches the new descriptor
                if (!cachedRenderer.matches(newDescriptor)) {
                    needsFullRebuild = true;
                    break;
                }
            }
        }

        if (needsFullRebuild) {
            cachedSegmentRenderers.clear();
            for (TextSegmentDescriptor descriptor : newSegmentDescriptors) {
                AbstractTextSegmentRenderer renderer = descriptor.createRenderer(agiPanel, isThought);
                
                // HIGHER-LEVEL PERSISTENCE: Listen for save events in code blocks
                if (renderer instanceof CodeBlockSegmentRenderer acb) {
                    acb.setEditable(true);
                    acb.setOnSave(content -> updateModelFromSegments());
                }
                
                renderer.render(); // CRITICAL: Initialize the component
                cachedSegmentRenderers.add(renderer);
            }
        } else {
            // Sizes and types/languages match, update content of existing renderers
            for (int i = 0; i < newSegmentDescriptors.size(); i++) {
                TextSegmentDescriptor newDescriptor = newSegmentDescriptors.get(i);
                AbstractTextSegmentRenderer cachedRenderer = cachedSegmentRenderers.get(i);
                cachedRenderer.setClosed(newDescriptor.closed());
                cachedRenderer.updateContent(newDescriptor.content());
                cachedRenderer.render(); // Call render to update the component if content changed
            }
        }
    }

    /**
     * {@inheritDoc}
     * <p>Overridden to propagate Look and Feel updates to all active text segment renderers.</p>
     */
    @Override
    public void updateUI() {
        super.updateUI();
        if (cachedSegmentRenderers != null) {
            for (AbstractTextSegmentRenderer renderer : cachedSegmentRenderers) {
                renderer.updateTheme();
            }
        }
    }

    /**
     * Rebuilds the full markdown string from all current segment renderers 
     * and updates the underlying {@link TextPart} model.
     */
    private void updateModelFromSegments() {
        String fullText = cachedSegmentRenderers.stream().map(r -> {
            if (r instanceof CodeBlockSegmentRenderer acb) {
                return "```" + acb.getLanguage() + "\n" + acb.getCurrentContent() + "\n```";
            }
            return r.getCurrentContent();
        }).collect(Collectors.joining());
        
        lastRenderedMarkdownText = fullText;
        part.setText(fullText);
    }
}
