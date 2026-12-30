/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.gemini;

import java.util.List;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.TokenizerType;
import java.util.ArrayList;

/**
 * The concrete implementation of the {@code AbstractAgiProvider} for the Google
 * Gemini API. This class manages the native {@code Client} instance and handles
 * the discovery and listing of available Gemini models.
 *
 * @author anahata-gemini-pro-2.5
 */
@Getter
@Slf4j
public class GeminiGoogleCloudExpressAIProvider extends GeminiAiProvider {


    /**
     * Constructs a new Gemini Express provider with the stable UUID 
     * 'GeminiGCExpress' and specialized Google Cloud acquisition URI.
     */
    public GeminiGoogleCloudExpressAIProvider() {
        super("GeminiGCExpress", "Google Cloud Express Mode", true);
        setDescription("Google Vertex AI Express Mode. 90 days free trial on pro models 1M tokens context window.");
        setTokenizerType(TokenizerType.GEMINI);
        setKeysAcquisitionUri("https://console.cloud.google.com/expressmode");
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Returns a hardcoded manifest of {@link HardcodedGeminiModel} 
     * instances because Vertex Express mode does not support model discovery.
     * </p>
     */
    @Override
    public List<? extends AbstractModel> listModels() {
        List<HardcodedGeminiModel> manifest = new ArrayList<>();
        
        manifest.add(createModel("gemini-3.8-flash", "Gemini 3.8 Flash", "3.0", 1048576, 65536));
        manifest.add(createModel("gemini-3.7-flash", "Gemini 3.7 Flash", "3.7-flash-08-2026", 1048576, 65536));
        manifest.add(createModel("gemini-3.6-flash", "Gemini 3.6 Flash", "3.6-flash-07-2026", 1048576, 65536));
        manifest.add(createModel("gemini-3.5-flash", "Gemini 3.5 Flash", "3.5-flash-05-2026", 1048576, 65536));
        manifest.add(createModel("gemini-3.5-flash-lite", "Gemini 3.5 Flash Lite", "3.5-flash-lite-07-2026", 1048576, 65536));
        manifest.add(createModel("gemini-3.1-pro-preview", "Gemini 3.1 Pro Preview", "3.1-pro-preview-01-2026", 1048576, 65536));
        manifest.add(createModel("gemini-3.1-flash-lite", "Gemini 3.1 Flash Lite", "3.1-flash-lite-05-2026", 1048576, 65536));
        manifest.add(createModel("gemini-3.1-flash-image", "Nano Banana 2", "3.0", 65536, 65536));
        manifest.add(createModel("gemini-3.1-flash-lite-image", "Nano Banana 2 Lite", "3.0", 65536, 65536));
        manifest.add(createModel("gemini-3-pro-image", "Nano Banana Pro", "3.0", 131072, 32768));
        manifest.add(createModel("gemini-3-flash-preview", "Gemini 3 Flash Preview", "3-flash-preview-12-2025", 1048576, 65536));
        manifest.add(createModel("gemini-3-pro-preview", "Gemini 3 Pro (Preview)", "v3.0", 1048576, 65536));
        manifest.add(createModel("gemini-4-argon", "Gemini 4 Argon", "v4.0", 1048576, 32768));
        manifest.add(createModel("gemini-4-carbon", "Gemini 4 Carbon", "v4.0", 1048576, 32768));
        manifest.add(createModel("gemini-4-neon", "Gemini 4 Neon", "v4.0", 1048576, 65536));
        manifest.add(createModel("gemini-4-helium", "Gemini 4 Helium", "v4.0", 1048576, 65536));
        manifest.add(createModel("gemini-4-hydrogen", "Gemini 4 Hydrogen", "v4.0", 1048576, 65536));
        manifest.add(createModel("gemini-4-live", "Gemini 4 Live", "v4.0", 131072, 65536));
        manifest.add(createModel("gemini-4-1-live", "Gemini 4-1 Live", "v4.0", 131072, 65536));
        

        return manifest;
    }

    /**
     * Internal factory method to create a HardcodedGeminiModel with 
     * pre-defined capabilities.
     * @param id          The model identifier.
     * @param name        The display name.
     * @param version     The version string.
     * @param inputLimit  The context window limit.
     * @param outputLimit The single-turn output limit.
     * @return A configured HardcodedGeminiModel.
     */
    private HardcodedGeminiModel createModel(String id, String name, String version, int inputLimit, int outputLimit) {
        HardcodedGeminiModel m = new HardcodedGeminiModel(this, id);
        m.setDisplayName(name);
        m.setVersion(version);
        m.setMaxInputTokens(inputLimit);
        m.setMaxOutputTokens(outputLimit);
        m.setSupportedActions(id.contains("live")
                ? List.of("bidiGenerateContent", "countTokens")
                : List.of("generateContent", "countTokens"));
        return m;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Provides a template configuration for the Gemini api_keys.txt file.
     * </p>
     */
    @Override
    public String getApiKeyHint() {
        return "# Google Cloud Express Mode API Key Configuration\n"
                + "# -----------------------------\n"
                + "# Add one key per line.\n"
                + "# Lines starting with '#' are discarded.\n"
                + "# You can put comments after each key using '//'.\n"
                + "\n"
                + "AQ.Ab8RN6Iadadadadad123123j9HoXaQPi_01aqh9A// main_key\n"
                + "AQ.Ab8RN6Ieoomc123312313cFmlfSZiTRj9HoXaQPi_01aqh9A // backup_key";
    }

    /*
    public static void main(String[] args) {
        Chat chat = c.chats.create("gemini-3-flash-preview");
        GenerateContentResponse resp = chat.sendMessage("hi");
        System.out.println(resp);
    }*/
}
