/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.gemini.adapter;

import com.google.genai.types.Blob;
import com.google.genai.types.CodeExecutionResult;
import com.google.genai.types.ExecutableCode;
import com.google.genai.types.FunctionCall;
import com.google.genai.types.FunctionResponse;
import com.google.genai.types.FunctionResponsePart;
import com.google.genai.types.Language;
import com.google.genai.types.Outcome;
import com.google.genai.types.MediaProcessing;
import com.google.genai.types.Part;
import com.google.genai.types.PartMediaResolution;
import com.google.genai.types.PartMediaResolutionLevel;
import com.google.genai.types.ToolCall;
import com.google.genai.types.ToolResponse;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.internal.JacksonUtils;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.BlobPart;
import uno.anahata.asi.agi.message.ModelBlobPart;
import uno.anahata.asi.agi.message.code.HostedCodeExecutionCallPart;
import uno.anahata.asi.agi.message.code.HostedCodeExecutionResultPart;
import uno.anahata.asi.agi.message.tool.HostedToolCallPart;
import uno.anahata.asi.agi.message.tool.HostedToolResultPart;
import uno.anahata.asi.agi.message.ModelTextPart;
import uno.anahata.asi.agi.message.TextPart;
import uno.anahata.asi.agi.message.ThoughtSignature;
import uno.anahata.asi.agi.provider.MediaProcessingMode;
import uno.anahata.asi.agi.provider.MediaResolution;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.tool.spi.AbstractToolResponse;
import uno.anahata.asi.agi.tool.ToolResponseAttachment;

/**
 * An object-oriented adapter that converts a single Anahata AbstractPart into a
 * native Google GenAI Part. This class handles simple, one-to-one conversions
 * and the complex conversion of {@link AbstractToolResponse} into a single,
 * rich {@code FunctionResponse} part.
 *
 * @author anahata-ai
 */
@Slf4j
@RequiredArgsConstructor
public class GeminiPartAdapter {
    /**
     * The Anahata part instance to be converted.
     */
    private final AbstractPart anahataPart;
    /**
     * Whether to include the cryptographic thought signature in the converted part.
     */
    private final boolean includeThoughtSignature;

    /**
     * Constructs a new part adapter with default settings (thought signature included).
     * @param anahataPart The part to adapt.
     */
    public GeminiPartAdapter(AbstractPart anahataPart) {
        this(anahataPart, true);
    }

    /**
     * Performs the conversion for simple, one-to-one Anahata parts.
     *
     * @return The corresponding Google GenAI Part, or null if unsupported.
     */
    public Part toGoogle() {
        Part.Builder partBuilder = Part.builder();

        if (includeThoughtSignature && anahataPart instanceof ThoughtSignature ts && ts.hasThoughtSignature()) {
            byte[] thoughtSignature = ts.getThoughtSignature();
            if (thoughtSignature != null) {
                partBuilder.thoughtSignature(thoughtSignature);
            }
        }

        if (anahataPart instanceof ModelTextPart) {
            ModelTextPart modelText = (ModelTextPart) anahataPart;
            partBuilder.text(modelText.getText());
            partBuilder.thought(modelText.isThought());
            return partBuilder.build();
        }
        if (anahataPart instanceof TextPart) {
            return Part.fromText(((TextPart) anahataPart).getText());
        }
        if (anahataPart instanceof HostedCodeExecutionCallPart mccp) {
            Language.Known l = mccp.getLanguage().toLowerCase().equals("python") ? Language.Known.PYTHON : Language.Known.LANGUAGE_UNSPECIFIED;
            ExecutableCode.Builder ecb = ExecutableCode.builder()
                    .code(mccp.getText())
                    .language(l);
            return partBuilder.executableCode(ecb.build()).build();
        }
        if (anahataPart instanceof HostedCodeExecutionResultPart mcop) {
            //map anahata outcomes to genai outcomes
            Outcome.Known o = Outcome.Known.OUTCOME_UNSPECIFIED;

            if (null != mcop.getOutcome()) {
                switch (mcop.getOutcome()) {
                    case FAILED ->
                        o = Outcome.Known.OUTCOME_FAILED;
                    case TIMEOUT ->
                        o = Outcome.Known.OUTCOME_DEADLINE_EXCEEDED;
                    case OK ->
                        o = Outcome.Known.OUTCOME_OK;
                    default -> {
                    }
                }
            }
            CodeExecutionResult.Builder cerb = CodeExecutionResult.builder()
                    .outcome(o)
                    .output(mcop.getText());
            return partBuilder.codeExecutionResult(cerb.build()).build();
        }
        if (anahataPart instanceof HostedToolCallPart htc) {
            ToolCall.Builder tcb = ToolCall.builder().toolType(htc.getToolType());
            if (htc.getProviderId() != null) {
                tcb.id(htc.getProviderId());
            }
            if (htc.getArgs() != null && !htc.getArgs().isEmpty()) {
                Map<String, Object> safeArgs = (Map<String, Object>) JacksonUtils.toJsonPrimitives(htc.getArgs());
                tcb.args(safeArgs);
            }
            return partBuilder.toolCall(tcb.build()).build();
        }
        if (anahataPart instanceof HostedToolResultPart htr) {
            ToolResponse.Builder trb = ToolResponse.builder().toolType(htr.getToolType());
            if (htr.getProviderId() != null) {
                trb.id(htr.getProviderId());
            }
            if (htr.getResponse() != null && !htr.getResponse().isEmpty()) {
                Map<String, Object> safeResponse = (Map<String, Object>) JacksonUtils.toJsonPrimitives(htr.getResponse());
                trb.response(safeResponse);
            }
            return partBuilder.toolResponse(trb.build()).build();
        }
        if (anahataPart instanceof ModelBlobPart) {
            ModelBlobPart modelBlob = (ModelBlobPart) anahataPart;
            partBuilder.inlineData(Blob.builder()
                    .data(modelBlob.getData())
                    .mimeType(modelBlob.getMimeType())
                    .build());
            applyMediaResolution(partBuilder, modelBlob);
            applyMediaProcessing(partBuilder, modelBlob);
            return partBuilder.build();
        }
        if (anahataPart instanceof BlobPart) {
            BlobPart blob = (BlobPart) anahataPart;
            partBuilder.inlineData(Blob.builder()
                    .data(blob.getData())
                    .mimeType(blob.getMimeType())
                    .build());
            applyMediaResolution(partBuilder, blob);
            applyMediaProcessing(partBuilder, blob);
            return partBuilder.build();
        }
        if (anahataPart instanceof AbstractToolCall) {
            AbstractToolCall toolCall = (AbstractToolCall) anahataPart;

            Map<String, Object> safeArgs = (Map<String, Object>) JacksonUtils.toJsonPrimitives(toolCall.getEffectiveArgs());

            FunctionCall.Builder fcBuilder = FunctionCall.builder()
                    .name(toolCall.getToolName())
                    .args(safeArgs);

            if (toolCall.getId() != null) {
                fcBuilder.id(toolCall.getId());
            }

            return partBuilder.functionCall(fcBuilder.build()).build();
        }

        log.warn("Unsupported Anahata Part type for Google conversion, skipping: {}", anahataPart.getClass().getSimpleName());
        return null;
    }

    /**
     * Maps an Anahata MediaResolution setting from a BlobPart onto a Google Part.Builder.
     * <p>
     * If the part has no explicit override, inherits the default from the session RequestConfig.
     * If the resolved resolution is ULTRA_HIGH on a non-image resource (such as a PDF),
     * safely clamps to HIGH per Google GenAI API specifications.
     * </p>
     *
     * @param partBuilder The Google Part builder.
     * @param blob The source BlobPart.
     */
    private static void applyMediaResolution(Part.Builder partBuilder, BlobPart blob) {
        MediaResolution res = blob.getMediaResolution();
        if ((res == null || res == MediaResolution.MEDIA_RESOLUTION_UNSPECIFIED)
                && blob.getMessage() != null && blob.getMessage().getAgi() != null) {
            res = blob.getMessage().getAgi().getRequestConfig().getMediaResolution();
        }

        if (res != null && res != MediaResolution.MEDIA_RESOLUTION_UNSPECIFIED) {
            boolean isImage = blob.getMimeType() != null && blob.getMimeType().toLowerCase().startsWith("image/");
            PartMediaResolutionLevel.Known level = switch (res) {
                case LOW -> PartMediaResolutionLevel.Known.MEDIA_RESOLUTION_LOW;
                case MEDIUM -> PartMediaResolutionLevel.Known.MEDIA_RESOLUTION_MEDIUM;
                case HIGH -> PartMediaResolutionLevel.Known.MEDIA_RESOLUTION_HIGH;
                case ULTRA_HIGH -> isImage
                        ? PartMediaResolutionLevel.Known.MEDIA_RESOLUTION_ULTRA_HIGH
                        : PartMediaResolutionLevel.Known.MEDIA_RESOLUTION_HIGH;
                default -> null;
            };
            if (level != null) {
                partBuilder.mediaResolution(PartMediaResolution.builder().level(level).build());
            }
        }
    }

    /**
     * Maps an Anahata MediaProcessingMode setting from a video BlobPart onto a Google Part.Builder.
     * <p>
     * If the part has no explicit override, inherits the default from the session RequestConfig.
     * Only applies to video MIME types per Google GenAI API specifications.
     * </p>
     *
     * @param partBuilder The Google Part builder.
     * @param blob The source BlobPart.
     */
    private static void applyMediaProcessing(Part.Builder partBuilder, BlobPart blob) {
        if (blob.getMimeType() != null && blob.getMimeType().toLowerCase().startsWith("video/")) {
            MediaProcessingMode mode = blob.getMediaProcessingMode();
            if ((mode == null || mode == MediaProcessingMode.MEDIA_PROCESSING_MODE_UNSPECIFIED)
                    && blob.getMessage() != null && blob.getMessage().getAgi() != null) {
                mode = blob.getMessage().getAgi().getRequestConfig().getMediaProcessingMode();
            }

            if (mode != null && mode != MediaProcessingMode.MEDIA_PROCESSING_MODE_UNSPECIFIED) {
                MediaProcessing.Known googleMode = switch (mode) {
                    case STATIC -> MediaProcessing.Known.STATIC;
                    case AGENTIC -> MediaProcessing.Known.AGENTIC;
                    default -> null;
                };
                if (googleMode != null) {
                    partBuilder.mediaProcessing(googleMode);
                }
            }
        }
    }

    /**
     * Converts an AbstractToolResponse into the main Google FunctionResponse Part,
     * including attachments.
     * 
     * @param anahataResponse The rich response POJO.
     * @return The corresponding Google FunctionResponse Part.
     */
    public static Part toGoogleFunctionResponsePart(AbstractToolResponse<?> anahataResponse) {
        return toGoogleFunctionResponsePart(anahataResponse, true);
    }

    /**
     * Converts an AbstractToolResponse into a Google FunctionResponse Part,
     * with optional inclusion of binary attachments.
     * 
     * @param anahataResponse The rich response POJO.
     * @param includeAttachments If true, converts and attaches binary attachments.
     *                           If false, builds the function response without attachments
     *                           (used for text-only token counting to avoid base64 inflation).
     * @return The corresponding Google FunctionResponse Part.
     */
    public static Part toGoogleFunctionResponsePart(AbstractToolResponse<?> anahataResponse, boolean includeAttachments) {
        // FINAL GATE: We send the ENTIRE rich response object (status, result, errors, etc.) 
        // as the JSON response. This gives the model full visibility into the execution.
        Map<String, Object> responseMap = (Map<String, Object>) JacksonUtils.toJsonPrimitives(anahataResponse);
        
        List<FunctionResponsePart> attachmentParts = new ArrayList<>();
        if (includeAttachments && anahataResponse.getAttachments() != null) {
            for (ToolResponseAttachment attachment : anahataResponse.getAttachments()) {
                attachmentParts.add(toGoogleAttachmentPart(attachment));
            }
        }

        // 3. Build the FunctionResponse
        FunctionResponse.Builder frb = FunctionResponse.builder()
            .name(anahataResponse.getCall().getToolName())
            .response(responseMap);

        if (includeAttachments && !attachmentParts.isEmpty()) {
            frb.parts(attachmentParts);
        }
        
        if (anahataResponse.getCall().getId() != null) {
            frb.id(anahataResponse.getCall().getId());
        }
        
        return Part.builder().functionResponse(frb.build()).build();
    }
    
    /**
     * Converts an Anahata attachment into a native Google FunctionResponsePart.
     * @param attachment The rich attachment.
     * @return The native attachment part.
     */
    private static FunctionResponsePart toGoogleAttachmentPart(ToolResponseAttachment attachment) {
        return FunctionResponsePart.fromBytes(attachment.getData(), attachment.getMimeType());
    }
}
