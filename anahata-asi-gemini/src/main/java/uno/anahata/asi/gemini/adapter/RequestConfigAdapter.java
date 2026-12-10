/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.gemini.adapter;

import com.google.genai.types.ComputerUse;
import com.google.genai.types.Content;
import com.google.genai.types.EnterpriseWebSearch;
import com.google.genai.types.FileSearch;
import com.google.genai.types.FunctionCallingConfig;
import com.google.genai.types.FunctionCallingConfigMode;
import com.google.genai.types.FunctionDeclaration;
import com.google.genai.types.GenerateContentConfig;
import com.google.genai.types.GoogleMaps;
import com.google.genai.types.GoogleSearch;
import com.google.genai.types.GoogleSearchRetrieval;
import com.google.genai.types.Part;
import com.google.genai.types.ThinkingConfig;
import com.google.genai.types.Tool;
import com.google.genai.types.ToolCodeExecution;
import com.google.genai.types.ToolConfig;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.stream.Collectors;
import lombok.AccessLevel;
import lombok.NoArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.internal.TokenizerUtils;
import uno.anahata.asi.agi.provider.RequestConfig;
import uno.anahata.asi.agi.provider.ThinkingLevel;
import uno.anahata.asi.agi.provider.ServerTool;
import uno.anahata.asi.agi.provider.TokenizerType;
import uno.anahata.asi.agi.tool.spi.AbstractTool;

/**
 * A focused adapter responsible for converting our model-agnostic RequestConfig
 * into a Google GenAI GenerateContentConfig.
 *
 * @author anahata-gemini-pro-2.5
 */
@NoArgsConstructor(access = AccessLevel.PRIVATE)
@Slf4j
public final class RequestConfigAdapter {

    /**
     * Converts an Anahata RequestConfig to a native Google GenAI 
     * GenerateContentConfig.
     * <p>Implementation details: This method performs high-fidelity mapping of the system instructions,
     * thinking levels, tool declarations (both local Java tools and server-side capabilities), and
     * candidate counts/sampling parameters.</p>
     * @param requestConfig The Anahata config to convert.
     * @return The corresponding GenerateContentConfig.
     */
        public static GenerateContentConfig toGoogle(RequestConfig requestConfig) {
        log.info("Generating GenerateContentConfig for " + requestConfig);

        GenerateContentConfig.Builder builder = GenerateContentConfig.builder();

        builder.shouldReturnHttpResponse(false);
        builder.clearHttpOptions();

        AbstractModel model = requestConfig.getAgi() != null ? requestConfig.getAgi().getSelectedModel() : null;
        TokenizerType tokenizerType = model != null ? model.getTokenizerType() : TokenizerType.GEMINI;

        if (!requestConfig.getSystemInstructions().isEmpty()) {
            List<Part> parts = new ArrayList<>();
            for (String si : requestConfig.getSystemInstructions()) {
               parts.add(Part.fromText(si));
            }

            Content sysInstContent = Content.builder().role("system").parts(parts).build();
            String rawJson = sysInstContent.toJson();
            int tokenCount = model != null ? model.countTokens(rawJson) : TokenizerUtils.countTokens(rawJson, tokenizerType);

            requestConfig.setSystemInstructionsRawJson(rawJson);
            requestConfig.setSystemInstructionsTokenCount(tokenCount);
            log.info("System Instructions: {} tokens", tokenCount);

            builder.systemInstruction(sysInstContent);
        }

        List<uno.anahata.asi.agi.provider.ResponseModality> modalities = requestConfig.getResponseModalities();
        if (modalities != null && !modalities.isEmpty()) {
            builder.responseModalities(modalities.stream().map(Enum::name).collect(Collectors.toList()));
        } else {
            builder.responseModalities("TEXT");
        }

        // Adapt Thinking Config based on session settings and thinking level
        ThinkingConfig.Builder thinkingBuilder = ThinkingConfig.builder();
        boolean includeThoughts = requestConfig.getAgi().getConfig().isIncludeThoughts();


        ThinkingLevel ourLevel = requestConfig.getThinkingLevel();
        if (ourLevel != null && ourLevel != ThinkingLevel.THINKING_LEVEL_UNSPECIFIED) {
            com.google.genai.types.ThinkingLevel.Known googleLevel = switch (ourLevel) {
                case NONE, MINIMAL -> com.google.genai.types.ThinkingLevel.Known.MINIMAL;
                case LOW -> com.google.genai.types.ThinkingLevel.Known.LOW;
                case MEDIUM -> com.google.genai.types.ThinkingLevel.Known.MEDIUM;
                case HIGH -> com.google.genai.types.ThinkingLevel.Known.HIGH;
                case XHIGH -> com.google.genai.types.ThinkingLevel.Known.XHIGH;
                default -> com.google.genai.types.ThinkingLevel.Known.THINKING_LEVEL_UNSPECIFIED;
            };
            thinkingBuilder.thinkingLevel(new com.google.genai.types.ThinkingLevel(googleLevel));
        }

        builder.thinkingConfig(thinkingBuilder.includeThoughts(includeThoughts).build());

        Optional.ofNullable(requestConfig.getTemperature()).ifPresent(builder::temperature);
        Optional.ofNullable(requestConfig.getMaxOutputTokens()).ifPresent(builder::maxOutputTokens);

        // Fix: topK and topP are Floats in the Gemini API, but Integer/Float in our core model.
        // We must convert Integer topK to Float for the builder.
        Optional.ofNullable(requestConfig.getTopK()).map(Integer::floatValue).ifPresent(builder::topK);
        Optional.ofNullable(requestConfig.getTopP()).ifPresent(builder::topP);

        if (requestConfig.getCandidateCount() != null) {
            builder.candidateCount(requestConfig.getCandidateCount());
        }

        MediaResolution ourResolution = requestConfig.getMediaResolution();
        com.google.genai.types.MediaResolution.Known googleRes = switch (ourResolution) {
            case MEDIA_RESOLUTION_UNSPECIFIED -> com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_UNSPECIFIED;
            case LOW -> com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_LOW;
            case MEDIUM -> com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_MEDIUM;
            case HIGH, ULTRA_HIGH -> com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_HIGH;
        };
        builder.mediaResolution(googleRes);

        List<? extends AbstractTool> localTools = requestConfig.getLocalTools();
        if (localTools != null && !localTools.isEmpty()) {
            log.info("Local tools enabled, adding " + localTools.size() + " tools");
            List<FunctionDeclaration> declarations = new ArrayList<>();

            boolean useNativeSchemas = requestConfig.isUseNativeSchemas();

            for (AbstractTool<?, ?> tool : localTools) {
                FunctionDeclaration fd = new GeminiFunctionDeclarationAdapter(tool, useNativeSchemas).toGoogle();
                if (fd != null) {
                    //String rawJson = fd.toJson();
                    //int tokenCount = model != null ? model.countTokens(rawJson) : TokenizerUtils.countTokens(rawJson, tokenizerType);
                    // Note: We don't have a direct way to set this back on the tool here without casting,
                    // but we log it for now. The tool itself should ideally hold its provider-specific count.
                    //log.debug("Tool {}: {} tokens", tool.getName(), tokenCount);
                    declarations.add(fd);
                }
            }

            if (!declarations.isEmpty()) {
                Tool tool = Tool.builder().functionDeclarations(declarations).build();
                builder.tools(tool);

                FunctionCallingConfig.Builder fccb = FunctionCallingConfig.builder();

                fccb.mode(FunctionCallingConfigMode.Known.AUTO);

                ToolConfig tc = ToolConfig.builder()
                                .functionCallingConfig(fccb.build())
                        .build();
                builder.toolConfig(tc);
            }
        } else if (requestConfig.isServerToolsEnabled()) {
            List<ServerTool> enabledTools = requestConfig.getEnabledServerTools();
            if (enabledTools != null && !enabledTools.isEmpty()) {
                log.info("Server tools enabled, adding {} tools", enabledTools.size());
                Tool.Builder toolBuilder = Tool.builder();
                for (ServerTool st : enabledTools) {
                    Object id = st.getId();
                    if (id == GoogleSearch.class) {
                        toolBuilder.googleSearch(GoogleSearch.builder().build());
                    } else if (id == GoogleSearchRetrieval.class) {
                        toolBuilder.googleSearchRetrieval(GoogleSearchRetrieval.builder().build());
                    } else if (id == ToolCodeExecution.class) {
                        toolBuilder.codeExecution(ToolCodeExecution.builder().build());
                    } else if (id == GoogleMaps.class) {
                        toolBuilder.googleMaps(GoogleMaps.builder().build());
                    } else if (id == EnterpriseWebSearch.class) {
                        toolBuilder.enterpriseWebSearch(EnterpriseWebSearch.builder().build());
                    } else if (id == FileSearch.class) {
                        toolBuilder.fileSearch(FileSearch.builder().build());
                    } else if (id == ComputerUse.class) {
                        toolBuilder.computerUse(ComputerUse.builder().build());
                    }
                }
                builder.tools(toolBuilder.build());
            }
        } else {
            log.info("Both local and server tools are disabled.");
        }

        return builder.build();
    }
}
