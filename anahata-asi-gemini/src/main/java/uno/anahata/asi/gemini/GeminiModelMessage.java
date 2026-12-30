/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.gemini;

import com.google.genai.types.Blob;
import com.google.genai.types.Candidate;
import com.google.genai.types.Citation;
import com.google.genai.types.CodeExecutionResult;
import com.google.genai.types.ExecutableCode;
import com.google.genai.types.FunctionCall;
import com.google.genai.types.GroundingChunk;
import com.google.genai.types.GroundingChunkImage;
import com.google.genai.types.GroundingChunkMaps;
import com.google.genai.types.GroundingChunkMapsPlaceAnswerSources;
import com.google.genai.types.GroundingChunkMapsPlaceAnswerSourcesAuthorAttribution;
import com.google.genai.types.GroundingChunkMapsPlaceAnswerSourcesReviewSnippet;
import com.google.genai.types.GroundingChunkMapsRoute;
import com.google.genai.types.Part;
import com.google.genai.types.ToolCall;
import com.google.genai.types.ToolResponse;
import com.google.genai.types.ToolType;
import com.google.genai.types.UrlContextMetadata;
import com.google.genai.types.UrlMetadata;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.stream.Collectors;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.message.AbstractModelMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.code.HostedCodeExecutionCallPart;
import uno.anahata.asi.agi.message.code.HostedCodeExecutionResultPart;
import uno.anahata.asi.agi.message.tool.AbstractHostedToolPart;
import uno.anahata.asi.agi.message.tool.HostedToolCallPart;
import uno.anahata.asi.agi.message.tool.HostedToolResultPart;
import uno.anahata.asi.agi.provider.FinishReason;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.message.web.GroundingImageSource;
import uno.anahata.asi.agi.message.web.GroundingMapsSource;
import uno.anahata.asi.agi.message.web.GroundingMetadata;
import uno.anahata.asi.agi.message.web.GroundingSource;
import uno.anahata.asi.agi.message.web.UrlContextEntry;

/**
 * An object-oriented representation of a ModelMessage derived from the Gemini provider.
 * This class encapsulates the logic for constructing a valid ModelMessage from a
 * Gemini Content object, ensuring the parent message is created before its parts.
 *
 * @author anahata-ai
 */
@Slf4j
@Getter
public class GeminiModelMessage extends AbstractModelMessage<GeminiResponse> {

    /** The original, native Candidate object from the Google GenAI API. */
    private final transient Candidate geminiCandidate;
    
    /**
     * Constructs a GeminiModelMessage for streaming, without an initial candidate.
     * 
     * @param agi The parent agi session.
     * @param modelId The ID of the model.
     */
    public GeminiModelMessage(Agi agi, String modelId) {
        super(agi, modelId);
        this.geminiCandidate = null;
        setStreaming(true);
    }

    /**
     * Constructs a GeminiModelMessage, encapsulating the conversion logic.
     *
     * @param agi          The parent agi session.
     * @param modelId       The ID of the model that generated the content.
     * @param candidate The source Gemini Candidate object.
     * @param response The GeminiResponse that returned this message.
     */
    public GeminiModelMessage(Agi agi, String modelId, Candidate candidate, GeminiResponse response) {
        super(agi, response.getModelVersion() != null ? response.getModelVersion() : modelId);
        this.geminiCandidate = candidate;
        setResponse(response);

        candidate.groundingMetadata().ifPresent(gm ->
            setGroundingMetadata(GroundingMetadata.merge(getGroundingMetadata(), toAnahataGroundingMetadata(gm))));
        candidate.urlContextMetadata().ifPresent(ucm ->
            setGroundingMetadata(GroundingMetadata.merge(getGroundingMetadata(), toAnahataUrlContextMetadata(ucm))));

        setFinishReason(toAnahataFinishReason(candidate.finishReason().orElse(null)));
        candidate.finishMessage().ifPresent(this::setFinishMessage);
        candidate.safetyRatings().ifPresent(sr -> setSafetyRatings(sr.stream()
            .map(s -> s.category().map(c -> c.knownEnum().name()).orElse("") + ":" + s.probability().map(p -> p.knownEnum().name()).orElse(""))
            .collect(Collectors.joining(", "))));

        int promptTokens = 0;
        int completionTokens = candidate.tokenCount().orElse(0);
        if (completionTokens <= 0 && response.getUsageMetadata() != null) {
            promptTokens = response.getUsageMetadata().getPromptTokenCount();
            completionTokens = response.getUsageMetadata().getCandidatesTokenCount();
        }
        setBilledPromptTokens(promptTokens);
        setBilledCompletionTokens(completionTokens);

        setCitationMetadata(candidate.citationMetadata()
            .map(cm -> cm.citations().orElse(List.of()).stream()
                .map(Citation::uri)
                .filter(Optional::isPresent)
                .map(Optional::get)
                .collect(Collectors.joining(", ")))
            .orElse(""));

        candidate.content().ifPresent(content -> content.parts().ifPresent(parts -> parts.stream()
            .map(this::toAnahataPart)
            .filter(Objects::nonNull)
            .collect(Collectors.toList())));
    }

    /**
     * Converts a Google GenAI Part to an Anahata AbstractPart within the context of this message.
     * <p>Implementation details: This method encapsulates the logic previously in PartAdapter 
     * and FunctionCallAdapter, handling text, thoughts, tool calls, and multimodal data.</p>
     * @param googlePart The Google part to convert.
     * @return The corresponding Anahata AbstractPart, or null if unsupported.
     */
    public AbstractPart toAnahataPart(Part googlePart) {
        byte[] thoughtSignature = googlePart.thoughtSignature().orElse(null);

        if (googlePart.text().isPresent()) {
            String text = googlePart.text().get();
            
            // As requested, all model text parts should be ModelTextPart.
            // Extract optional thought metadata.
            boolean thought = googlePart.thought().orElse(false);
            
            return addTextPart(text, thoughtSignature, thought);
        }
        if (googlePart.functionCall().isPresent()) {
            AbstractToolCall toolCall = toAnahataToolCall(googlePart.functionCall().get());
            toolCall.setThoughtSignature(thoughtSignature); // Directly set, no cast needed
            return toolCall;
        }
        
        if (googlePart.executableCode().isPresent()) {
            ExecutableCode code = googlePart.executableCode().get();
            String source = code.code().orElse("");
            String lang = code.language().map(l -> l.knownEnum().name().toLowerCase()).orElse("python");
            var ret = new HostedCodeExecutionCallPart(this, source, lang, thoughtSignature);
            ret.setProviderId(code.id().orElse(null));
            return ret;
        }
        
        if (googlePart.codeExecutionResult().isPresent()) {
            CodeExecutionResult result = googlePart.codeExecutionResult().get();
            String output = result.output().orElse("");
            var ret = new HostedCodeExecutionResultPart(this, output, thoughtSignature);
            ret.setProviderId(result.id().orElse(null));
            //try to set up the parent child relationship based on matching ids
            for (AbstractPart p: getParts(true)) {
                if (p instanceof HostedCodeExecutionCallPart c) {
                    if (Objects.equals(c.getProviderId(), ret.getProviderId())) {
                        ret.setParentCall(c);
                    }
                }
            }
            return ret;
        }
        if (googlePart.toolCall().isPresent()) {
            ToolCall toolCall = googlePart.toolCall().get();
            String id = toolCall.id().orElse(null);
            String toolType = toolCall.toolType().map(GeminiModelMessage::toToolTypeName).orElse("TOOL_TYPE_UNSPECIFIED");
            Map<String, Object> args = toolCall.args().orElse(null);
            return new HostedToolCallPart(this, toolType, args, id, thoughtSignature);
        }
        if (googlePart.toolResponse().isPresent()) {
            ToolResponse toolResponse = googlePart.toolResponse().get();
            String id = toolResponse.id().orElse(null);
            String toolType = toolResponse.toolType().map(GeminiModelMessage::toToolTypeName).orElse("TOOL_TYPE_UNSPECIFIED");
            Map<String, Object> response = toolResponse.response().orElse(null);
            HostedToolResultPart ret = new HostedToolResultPart(this, toolType, response, id, thoughtSignature);
            if (id != null) {
                for (AbstractPart p : getParts(true)) {
                    if (p instanceof HostedToolCallPart c && Objects.equals(c.getProviderId(), id)) {
                        ret.setParentCall(c);
                        break;
                    }
                }
            }
            return ret;
        }
        if (googlePart.inlineData().isPresent()) {
            Blob googleBlob = googlePart.inlineData().get();
            return addBlobPart(googleBlob.mimeType().orElse("application/octet-stream"), googleBlob.data().orElse(new byte[0]), thoughtSignature);
        }
        Part sanitized = thoughtSignature != null ? googlePart.toBuilder().clearThoughtSignature().build() : googlePart;
        String sigSummary = thoughtSignature != null ? AbstractHostedToolPart.formatByteSize(thoughtSignature.length) : "none";
        log.warn("Unsupported Gemini Part type for Anahata conversion (sig: {}), skipping: {}", sigSummary, sanitized);
        return null;
    }

    /**
     * Converts a Google GenAI FunctionCall to an Anahata AbstractToolCall.
     * @param googleFc The FunctionCall received from the Google API.
     * @return A new AbstractToolCall.
     */
    private AbstractToolCall toAnahataToolCall(FunctionCall googleFc) {
        String name = googleFc.name().orElse("");
        Map<String, Object> args = googleFc.args().orElse(Map.of());
        String id = googleFc.id().orElse(null);

        // The ToolManager is accessible via the Agi reference in the message.
        AbstractToolCall call = getAgi().getToolManager().createToolCall(this, id, name, args);
        call.setRawCallJson(googleFc.toJson());
        return call;
    }
    
    /**
     * Converts Google's GroundingMetadata to Anahata's domain model, capturing
     * web sources, image sources, Google Maps places/routes, search queries,
     * and optional Maps widget context tokens with deduplication.
     *
     * @param gm The Google GroundingMetadata object.
     * @return The Anahata GroundingMetadata object.
     */
    public static GroundingMetadata toAnahataGroundingMetadata(com.google.genai.types.GroundingMetadata gm) {
        List<String> webSearchQueries = gm.webSearchQueries().orElse(List.of());
        List<String> imageSearchQueries = gm.imageSearchQueries().orElse(List.of());
        List<String> supportingTexts = gm.groundingSupports().orElse(List.of()).stream()
            .filter(gs -> gs.segment().isPresent() && gs.segment().get().text().isPresent())
            .map(gs -> gs.segment().get().text().get())
            .toList();

        List<GroundingSource> webSources = new ArrayList<>();
        List<GroundingImageSource> imageSources = new ArrayList<>();
        List<GroundingMapsSource> mapsSources = new ArrayList<>();

        for (GroundingChunk gc : gm.groundingChunks().orElse(List.of())) {
            if (gc.web().isPresent()) {
                webSources.add(GroundingSource.builder()
                    .title(gc.web().get().title().orElse("Unknown"))
                    .uri(gc.web().get().uri().orElse(""))
                    .build());
            }
            if (gc.image().isPresent()) {
                GroundingChunkImage img = gc.image().get();
                imageSources.add(GroundingImageSource.builder()
                    .sourceUri(img.sourceUri().orElse(null))
                    .imageUri(img.imageUri().orElse(null))
                    .title(img.title().orElse(null))
                    .domain(img.domain().orElse(null))
                    .build());
            }
            if (gc.maps().isPresent()) {
                mapsSources.add(toAnahataMapsSource(gc.maps().get()));
            }
        }

        String searchEntryPointHtml = gm.searchEntryPoint()
            .flatMap(sep -> sep.renderedContent())
            .orElse(null);

        String mapsWidgetToken = gm.googleMapsWidgetContextToken().orElse(null);

        return GroundingMetadata.builder()
            .webSearchQueries(webSearchQueries)
            .imageSearchQueries(imageSearchQueries)
            .supportingTexts(supportingTexts)
            .sources(webSources)
            .imageSources(imageSources)
            .mapsSources(mapsSources)
            .searchEntryPointHtml(searchEntryPointHtml)
            .googleMapsWidgetContextToken(mapsWidgetToken)
            .rawJson(gm.toJson())
            .build();
    }

    /**
     * Converts Google's {@link UrlContextMetadata} into a partial Anahata
     * {@link GroundingMetadata} carrying URL retrieval outcomes so it merges
     * seamlessly with search or Maps grounding chunks.
     *
     * @param ucm The native Gemini URL context metadata object.
     * @return A partial {@link GroundingMetadata} containing URL context entries.
     */
    public static GroundingMetadata toAnahataUrlContextMetadata(UrlContextMetadata ucm) {
        List<UrlContextEntry> entries = new ArrayList<>();
        for (UrlMetadata meta : ucm.urlMetadata().orElse(List.of())) {
            String url = meta.retrievedUrl().orElse(null);
            String status = meta.urlRetrievalStatus()
                .map(s -> s.knownEnum() != null ? s.knownEnum().name() : s.toString())
                .orElse(null);
            if (url != null || status != null) {
                entries.add(UrlContextEntry.builder()
                    .retrievedUrl(url)
                    .status(status)
                    .build());
            }
        }
        return GroundingMetadata.builder()
            .urlContextEntries(entries)
            .rawJson(ucm.toJson())
            .build();
    }

    /**
     * Converts a Gemini {@link GroundingChunkMaps} payload into Anahata's
     * {@link GroundingMapsSource} model, including review snippets and routing info.
     *
     * @param maps The native Gemini Maps grounding chunk.
     * @return The mapped {@link GroundingMapsSource}.
     */
    private static GroundingMapsSource toAnahataMapsSource(GroundingChunkMaps maps) {
        String flagContentUri = null;
        List<GroundingMapsSource.ReviewSnippet> reviewSnippets = new ArrayList<>();

        if (maps.placeAnswerSources().isPresent()) {
            GroundingChunkMapsPlaceAnswerSources pas = maps.placeAnswerSources().get();
            flagContentUri = pas.flagContentUri().orElse(null);
            List<GroundingChunkMapsPlaceAnswerSourcesReviewSnippet> rawSnippets =
                pas.reviewSnippets().orElseGet(() -> pas.reviewSnippet().orElse(List.of()));
            for (GroundingChunkMapsPlaceAnswerSourcesReviewSnippet rs : rawSnippets) {
                String authorName = rs.authorAttribution()
                    .flatMap(GroundingChunkMapsPlaceAnswerSourcesAuthorAttribution::displayName)
                    .orElse(null);
                reviewSnippets.add(GroundingMapsSource.ReviewSnippet.builder()
                    .reviewId(rs.reviewId().orElse(null))
                    .title(rs.title().orElse(null))
                    .review(rs.review().orElse(null))
                    .authorName(authorName)
                    .relativePublishTimeDescription(rs.relativePublishTimeDescription().orElse(null))
                    .googleMapsUri(rs.googleMapsUri().orElse(null))
                    .flagContentUri(rs.flagContentUri().orElse(null))
                    .build());
            }
        }

        GroundingMapsSource.RouteInfo routeInfo = null;
        if (maps.route().isPresent()) {
            GroundingChunkMapsRoute route = maps.route().get();
            routeInfo = GroundingMapsSource.RouteInfo.builder()
                .distanceMeters(route.distanceMeters().orElse(null))
                .duration(route.duration().map(Duration::toString).orElse(null))
                .encodedPolyline(route.encodedPolyline().orElse(null))
                .build();
        }

        return GroundingMapsSource.builder()
            .placeId(maps.placeId().orElse(null))
            .title(maps.title().orElse("Unknown Place"))
            .uri(maps.uri().orElse(null))
            .text(maps.text().orElse(null))
            .flagContentUri(flagContentUri)
            .reviewSnippets(reviewSnippets.isEmpty() ? null : reviewSnippets)
            .route(routeInfo)
            .build();
    }

    /**
     * Resolves a Gemini {@link ToolType} to its canonical uppercase identifier string,
     * preserving unknown future values via {@code toString()}.
     *
     * @param toolType The native Gemini tool type wrapper.
     * @return The resolved tool type identifier string.
     */
    private static String toToolTypeName(ToolType toolType) {
        if (toolType.knownEnum() != ToolType.Known.TOOL_TYPE_UNSPECIFIED) {
            return toolType.knownEnum().name();
        }
        return toolType.toString();
    }

    /**
     * Maps a Google GenAI FinishReason to the Anahata FinishReason enum.
     * @param fr The Google FinishReason object.
     * @return The corresponding Anahata FinishReason.
     */
    public static FinishReason toAnahataFinishReason(com.google.genai.types.FinishReason fr) {
        if (fr == null) {
            return FinishReason.GOD_KNOWS;
        }
        
        try {
            return FinishReason.valueOf(fr.knownEnum().name());
        } catch (IllegalArgumentException e) {
            log.warn("Unknown Gemini finish reason: {}. Mapping to GOD_FUCKING_KNOWS.", fr.knownEnum().name());
            return FinishReason.GOD_KNOWS;
        }
    }
}
