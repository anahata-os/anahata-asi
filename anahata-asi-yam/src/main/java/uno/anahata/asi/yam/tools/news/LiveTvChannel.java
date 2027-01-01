/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

/**
 * Metadata descriptor for a legal free-to-air live TV, public camera, or space stream.
 *
 * @author anahata
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class LiveTvChannel {

    /** Stable channel slug identifier. */
    private String id;

    /** Human-readable broadcast channel name. */
    private String name;

    /** Public HLS ({@code .m3u8}), DASH ({@code .mpd}), or HTTP stream URL. */
    private String streamUrl;

    /** Two-letter country code or origin label. */
    private String country;

    /** Primary broadcast language code. */
    private String language;

    /** Stream category ({@code NEWS}, {@code CITY_CAM}, {@code SPACE}, {@code SPORTS}). */
    private String category;

    /** Optional channel logo image URL. */
    private String logoUrl;

    /** Optional WGS-84 latitude for globe marker placement. */
    private Double latitude;

    /** Optional WGS-84 longitude for globe marker placement. */
    private Double longitude;

    /** Optional external WebVTT closed-caption URL. */
    private String captionUrl;
}
