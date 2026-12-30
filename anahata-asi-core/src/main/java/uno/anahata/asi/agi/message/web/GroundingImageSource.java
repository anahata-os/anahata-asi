/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.message.web;

import lombok.Builder;
import lombok.Value;

/**
 * Represents a single image grounding source returned by web/image search tools
 * such as Gemini's {@code googleSearch.imageSearch}.
 *
 * @author anahata
 */
@Value
@Builder
public class GroundingImageSource {

    /**
     * The URI of the web page hosting the image.
     */
    String sourceUri;

    /**
     * The direct URI of the image asset itself.
     */
    String imageUri;

    /**
     * The display title or caption of the image result.
     */
    String title;

    /**
     * The source domain name hosting the image.
     */
    String domain;
}
