/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.gemini;

import com.google.genai.types.Candidate;
import com.google.genai.types.GenerateContentResponse;
import com.google.genai.types.GenerateContentResponsePromptFeedback;
import com.google.genai.types.GenerateContentResponseUsageMetadata;
import com.google.genai.types.ModalityTokenCount;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Collectors;
import lombok.Getter;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.provider.Response;
import uno.anahata.asi.agi.message.ResponseUsageMetadata;

/**
 * A specialized, object-oriented Response class for the Gemini provider.
 * It encapsulates all the logic for converting a native Google GenerateContentResponse
 * into the Anahata domain model, making it a self-contained and reusable component.
 *
 * @author anahata
 */
@Getter
public class GeminiResponse extends Response<GeminiModelMessage> {

    /**
     * The original, native response object from the Google GenAI API. transient to avoid 
     * serialization of SDK types.
     */
    private final transient GenerateContentResponse genaiResponse;

    // --- Final fields to hold the converted data ---
    /**
     * The list of converted model messages.
     */
    private final List<GeminiModelMessage> candidates;
    /**
     * The converted usage metadata.
     */
    private final ResponseUsageMetadata usageMetadata;
    /**
     * Optional feedback from the safety filters.
     */
    private final Optional<String> promptFeedback;
    /**
     * The model version used for this specific generation.
     */
    private final String modelVersion;

    /**
     * Constructs a GeminiResponse, performing the full conversion from the native
     * Google GenAI response to the Anahata domain model.
     *
     * @param agi          The parent agi session, required for constructing model messages.
     * @param modelId       The ID of the model that generated this response.
     * @param genaiResponse The native response object from the API.
     */
    public GeminiResponse(Agi agi, String modelId, GenerateContentResponse genaiResponse) {
        this.genaiResponse = genaiResponse;
        this.modelVersion = genaiResponse.modelVersion().orElse(modelId);

        this.usageMetadata = genaiResponse.usageMetadata()
            .map(this::convertUsageMetadata)
            .orElse(ResponseUsageMetadata.builder().build());

        List<Candidate> googleCandidates = genaiResponse.candidates().orElse(Collections.emptyList());
        this.candidates = googleCandidates.stream()
            .map(candidate -> {
                GeminiModelMessage msg = new GeminiModelMessage(agi, modelVersion, candidate, this);
                if (msg.getTokenCount(false) <= 0 && googleCandidates.size() == 1) {
                    msg.setBilledPromptTokens(usageMetadata.getPromptTokenCount());
                    msg.setBilledCompletionTokens(usageMetadata.getCandidatesTokenCount());
                }
                return msg;
            })
            .collect(Collectors.toList());

        this.promptFeedback = genaiResponse.promptFeedback()
            .flatMap(GenerateContentResponsePromptFeedback::blockReasonMessage);
    }

    /**
     * Converts a native optional list of {@link ModalityTokenCount} entries into an uppercase
     * modality-to-token-count map for {@link ResponseUsageMetadata}.
     *
     * @param tokenCounts Optional SDK list of modality token counts.
     * @return Populated modality map (empty if absent or no positive counts).
     */
    public static Map<String, Integer> toModalityMap(Optional<List<ModalityTokenCount>> tokenCounts) {
        Map<String, Integer> details = new HashMap<>();
        if (tokenCounts != null && tokenCounts.isPresent()) {
            for (ModalityTokenCount mtc : tokenCounts.get()) {
                String modality = mtc.modality().map(m -> m.knownEnum().name()).orElse("");
                int count = mtc.tokenCount().orElse(0);
                if (!modality.isEmpty() && count > 0) {
                    details.merge(modality, count, Integer::sum);
                }
            }
        }
        return details;
    }

    /**
     * Converts the native GenAI usage metadata to the V2 core model.
     * @param genaiUsage The native usage metadata.
     * @return The V2 {@code ResponseUsageMetadata}.
     */
    private ResponseUsageMetadata convertUsageMetadata(GenerateContentResponseUsageMetadata genaiUsage) {
        return ResponseUsageMetadata.builder()
            .promptTokenCount(genaiUsage.promptTokenCount().orElse(0))
            .candidatesTokenCount(genaiUsage.candidatesTokenCount().orElse(0))
            .cachedContentTokenCount(genaiUsage.cachedContentTokenCount().orElse(0))
            .thoughtsTokenCount(genaiUsage.thoughtsTokenCount().orElse(0))
            .toolUsePromptTokenCount(genaiUsage.toolUsePromptTokenCount().orElse(0))
            .totalTokenCount(genaiUsage.totalTokenCount().orElse(0))
            .promptTokensDetails(toModalityMap(genaiUsage.promptTokensDetails()))
            .cacheTokensDetails(toModalityMap(genaiUsage.cacheTokensDetails()))
            .candidatesTokensDetails(toModalityMap(genaiUsage.candidatesTokensDetails()))
            .toolUsePromptTokensDetails(toModalityMap(genaiUsage.toolUsePromptTokensDetails()))
            .rawJson(genaiUsage.toJson())
            .build();
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public int getTotalTokenCount() {
        return usageMetadata.getTotalTokenCount();
    }
}
