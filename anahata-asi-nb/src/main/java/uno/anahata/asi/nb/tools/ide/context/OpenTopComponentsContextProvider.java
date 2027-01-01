/* Licensed under the Apache License, Version 2.0 */
package uno.anahata.asi.nb.tools.ide.context;

import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.context.BasicContextProvider;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.nb.tools.ide.NetBeansTopComponents;

/**
 * Provides a real-time Markdown table of all open TopComponents (windows) in the IDE.
 * 
 * @author anahata
 */
@Slf4j
public class OpenTopComponentsContextProvider extends BasicContextProvider {

    /**
     * Constructs a new provider for open TopComponents.
     */
    public OpenTopComponentsContextProvider() {
        super("netbeans-open-topcomponents", "Open TopComponents", "A real-time Markdown table of all open TopComponents (windows) in the IDE.");
        setProviding(false);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Injects a Markdown table representing the current state of all open TopComponents 
     * into the RAG message. This allows the ASI to understand the user's visual workspace.
     * </p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        ragMessage.addTextPart(NetBeansTopComponents.getMarkdownReport());
    }
}
