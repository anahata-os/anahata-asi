/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.message.web;

import java.util.List;
import lombok.Builder;
import lombok.Value;

/**
 * Represents a single Google Maps grounding chunk, capturing place details,
 * review snippets, flagging URIs, and optional routing metadata.
 *
 * @author anahata
 */
@Value
@Builder
public class GroundingMapsSource {

    /**
     * The unique Google Maps place identifier.
     */
    String placeId;

    /**
     * The human-readable place title.
     */
    String title;

    /**
     * The canonical Google Maps URI for the place.
     */
    String uri;

    /**
     * Descriptive grounding text associated with the place.
     */
    String text;

    /**
     * Optional URI allowing users to flag inaccurate place content.
     */
    String flagContentUri;

    /**
     * Optional review snippets contributing to the grounding answer.
     */
    List<ReviewSnippet> reviewSnippets;

    /**
     * Optional routing metrics returned for directions/routing queries.
     */
    RouteInfo route;

    /**
     * Summarizes an individual review snippet associated with a Maps place.
     */
    @Value
    @Builder
    public static class ReviewSnippet {

        /**
         * The review snippet identifier.
         */
        String reviewId;

        /**
         * The review snippet title.
         */
        String title;

        /**
         * The excerpted review text.
         */
        String review;

        /**
         * The display name of the review author, if available.
         */
        String authorName;

        /**
         * Human-readable relative publish time description.
         */
        String relativePublishTimeDescription;

        /**
         * The direct Google Maps URI for the review.
         */
        String googleMapsUri;

        /**
         * Optional URI allowing users to flag the review.
         */
        String flagContentUri;
    }

    /**
     * Captures route metrics returned alongside a Maps grounding chunk.
     */
    @Value
    @Builder
    public static class RouteInfo {

        /**
         * Total route distance in meters.
         */
        Integer distanceMeters;

        /**
         * Formatted travel duration (ISO-8601 duration string from SDK).
         */
        String duration;

        /**
         * Encoded polyline geometry for the route.
         */
        String encodedPolyline;
    }
}
