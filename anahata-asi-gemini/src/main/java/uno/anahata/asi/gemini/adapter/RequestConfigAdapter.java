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
import com.google.genai.types.ImageSearch;
import com.google.genai.types.Part;
import com.google.genai.types.PrebuiltVoiceConfig;
import com.google.genai.types.SearchTypes;
import com.google.genai.types.SpeechConfig;
import com.google.genai.types.ThinkingConfig;
import com.google.genai.types.Tool;
import com.google.genai.types.ToolCodeExecution;
import com.google.genai.types.ToolConfig;
import com.google.genai.types.UrlContext;
import com.google.genai.types.VoiceConfig;
import com.google.genai.types.WebSearch;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.stream.Collectors;
import lombok.AccessLevel;
import lombok.NoArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.internal.TokenizerUtils;
import uno.anahata.asi.agi.provider.RequestConfig;
import uno.anahata.asi.agi.provider.ResponseModality;
import uno.anahata.asi.agi.provider.ThinkingLevel;
import uno.anahata.asi.agi.provider.ServerTool;
import uno.anahata.asi.agi.provider.TokenizerType;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.gemini.GeminiModel;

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
     * <p>
     * Implementation details: This method performs high-fidelity mapping of the
     * system instructions, thinking levels, tool declarations (both local Java
     * tools and server-side capabilities), and candidate counts/sampling
     * parameters.</p>
     *
     * @param requestConfig The Anahata config to convert.
     * @return The corresponding GenerateContentConfig.
     */
    public static GenerateContentConfig toGoogle(RequestConfig requestConfig) {
        log.info("Generating GenerateContentConfig for " + requestConfig);

        GenerateContentConfig.Builder builder = GenerateContentConfig.builder();

        builder.shouldReturnHttpResponse(false);
        builder.clearHttpOptions();

        GeminiModel model = (GeminiModel) requestConfig.getAgi().getSelectedModel();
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

        List<ResponseModality> modalities = requestConfig.getResponseModalities();
        if (modalities != null && !modalities.isEmpty()) {
            builder.responseModalities(modalities.stream().map(Enum::name).collect(Collectors.toList()));
            if (modalities.contains(ResponseModality.AUDIO) && StringUtils.isNotBlank(requestConfig.getVoiceName())) {
                builder.speechConfig(SpeechConfig.builder()
                        .voiceConfig(VoiceConfig.builder()
                                .prebuiltVoiceConfig(PrebuiltVoiceConfig.builder()
                                        .voiceName(requestConfig.getVoiceName().trim())
                                        .build())
                                .build())
                        .build());
            }
        } else {
            builder.responseModalities("TEXT");
        }

        builder.thinkingConfig(toGoogleThinkingConfig(requestConfig));

        Optional.ofNullable(requestConfig.getTemperature()).ifPresent(builder::temperature);
        Optional.ofNullable(requestConfig.getMaxOutputTokens()).ifPresent(builder::maxOutputTokens);

        // Fix: topK and topP are Floats in the Gemini API, but Integer/Float in our core model.
        // We must convert Integer topK to Float for the builder.
        Optional.ofNullable(requestConfig.getTopK()).map(Integer::floatValue).ifPresent(builder::topK);
        Optional.ofNullable(requestConfig.getTopP()).ifPresent(builder::topP);

        if (requestConfig.getCandidateCount() != null) {
            builder.candidateCount(requestConfig.getCandidateCount());
        }

        builder.mediaResolution(toGoogleMediaResolution(requestConfig.getMediaResolution()));

        List<Tool> tools = new ArrayList<>();
        boolean hasLocalDeclarations = false;
        boolean hasServerTools = false;
        boolean isVertex = model != null && model.getProvider().isVertex();

        List<? extends AbstractTool> localTools = requestConfig.getLocalTools();
        if (localTools != null && !localTools.isEmpty()) {
            log.info("Local tools enabled, adding " + localTools.size() + " tools");
            List<FunctionDeclaration> declarations = new ArrayList<>();

            boolean useNativeSchemas = requestConfig.isUseNativeSchemas();

            for (AbstractTool<?, ?> tool : localTools) {
                FunctionDeclaration fd = new GeminiFunctionDeclarationAdapter(tool, useNativeSchemas).toGoogle();
                if (fd != null) {
                    declarations.add(fd);
                }
            }

            if (!declarations.isEmpty()) {
                tools.add(Tool.builder().functionDeclarations(declarations).build());
                hasLocalDeclarations = true;
            }
        }

        if (requestConfig.isServerToolsEnabled()) {
            List<ServerTool> enabledTools = requestConfig.getEnabledServerTools();
            if (enabledTools != null && !enabledTools.isEmpty()) {
                log.info("Server tools enabled, adding {} tools (vertex={})", enabledTools.size(), isVertex);
                for (ServerTool st : enabledTools) {
                    Object id = st.getId();
                    if (id == GoogleSearch.class) {
                        SearchTypes.Builder searchTypes = SearchTypes.builder()
                                .webSearch(WebSearch.builder().build());
                        if (!isVertex) {
                            searchTypes.imageSearch(ImageSearch.builder().build());
                        }
                        tools.add(Tool.builder()
                                .googleSearch(GoogleSearch.builder().searchTypes(searchTypes.build()).build())
                                .build());
                        hasServerTools = true;
                    } else if (id == UrlContext.class) {
                        tools.add(Tool.builder().urlContext(UrlContext.builder().build()).build());
                        hasServerTools = true;
                    } else if (id == GoogleMaps.class) {
                        tools.add(Tool.builder()
                                .googleMaps(GoogleMaps.builder().enableWidget(true).build())
                                .build());
                        hasServerTools = true;
                    } else if (id == ToolCodeExecution.class) {
                        tools.add(Tool.builder().codeExecution(ToolCodeExecution.builder().build()).build());
                        hasServerTools = true;
                    } else if (id == GoogleSearchRetrieval.class) {
                        tools.add(Tool.builder().googleSearchRetrieval(GoogleSearchRetrieval.builder().build()).build());
                        hasServerTools = true;
                    } else if (id == EnterpriseWebSearch.class) {
                        tools.add(Tool.builder().enterpriseWebSearch(EnterpriseWebSearch.builder().build()).build());
                        hasServerTools = true;
                    } else if (id == FileSearch.class) {
                        tools.add(Tool.builder().fileSearch(FileSearch.builder().build()).build());
                        hasServerTools = true;
                    } else if (id == ComputerUse.class) {
                        tools.add(Tool.builder().computerUse(ComputerUse.builder().build()).build());
                        hasServerTools = true;
                    }
                }
            }
        }

        if (!tools.isEmpty()) {
            builder.tools(tools);
            ToolConfig.Builder tcb = ToolConfig.builder();
            if (hasLocalDeclarations) {
                tcb.functionCallingConfig(FunctionCallingConfig.builder()
                        .mode(FunctionCallingConfigMode.Known.AUTO)
                        .build());
            }
            if (hasServerTools && !isVertex) {
                tcb.includeServerSideToolInvocations(true);
            }
            builder.toolConfig(tcb.build());
        } else {
            log.info("Both local and server tools are disabled.");
        }

        return builder.build();
    }

    /**
     * Converts Anahata's {@link ThinkingLevel} and {@code includeThoughts} session setting into a native
     * Google GenAI {@link ThinkingConfig}. Shared by both REST ({@code generateContent}) and Live WebSocket setups.
     *
     * @param requestConfig The session request configuration.
     * @return The corresponding native {@link ThinkingConfig}.
     */
    public static ThinkingConfig toGoogleThinkingConfig(RequestConfig requestConfig) {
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
        return thinkingBuilder.includeThoughts(includeThoughts).build();
    }

    /**
     * Converts Anahata's {@link MediaResolution} enum into the native Google GenAI enum
     * (clamping {@code ULTRA_HIGH} to {@code MEDIA_RESOLUTION_HIGH} at the global config level).
     *
     * @param resolution The Anahata media resolution.
     * @return The corresponding native GenAI {@code MediaResolution.Known} value.
     */
    public static com.google.genai.types.MediaResolution.Known toGoogleMediaResolution(MediaResolution resolution) {
        if (resolution == null) {
            return com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_UNSPECIFIED;
        }
        return switch (resolution) {
            case MEDIA_RESOLUTION_UNSPECIFIED -> com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_UNSPECIFIED;
            case LOW -> com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_LOW;
            case MEDIUM -> com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_MEDIUM;
            case HIGH, ULTRA_HIGH -> com.google.genai.types.MediaResolution.Known.MEDIA_RESOLUTION_HIGH;
        };
    }
}
