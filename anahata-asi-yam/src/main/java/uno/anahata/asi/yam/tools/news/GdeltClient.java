/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import java.net.URI;
import java.net.URLEncoder;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;

/**
 * Zero-key HTTP client for GDELT v2 DOC, GEO, and closed-caption TV transcript queries.
 *
 * @author anahata
 */
public final class GdeltClient {

    /** Shared Jackson mapper for GeoJSON responses. */
    private static final ObjectMapper MAPPER = new ObjectMapper();

    /** GDELT v2 Document API base URL. */
    private static final String DOC_BASE = "https://api.gdeltproject.org/api/v2/doc/doc";

    /** GDELT v2 Geo API base URL. */
    private static final String GEO_BASE = "https://api.gdeltproject.org/api/v2/geo/geo";

    /** GDELT v2 Television closed-caption search base URL. */
    private static final String TV_BASE = "https://api.gdeltproject.org/api/v2/tv/tv";

    /** Utility class; prevent instantiation. */
    private GdeltClient() {
    }

    /**
     * Searches GDELT v2 DOC, GEO, or TV transcripts.
     *
     * @param client Shared JDK HTTP client.
     * @param query Search query expression.
     * @param timespan Timespan token (e.g., {@code 24h}, {@code 7d}, {@code 1w}).
     * @param mode Query surface ({@code doc}, {@code geo}, or {@code tv}).
     * @param maxItems Maximum number of items returned.
     * @return Normalized {@link NewsItem} entries (geo-tagged when {@code mode=geo}).
     * @throws Exception If the HTTP call or JSON parse fails.
     */
    public static List<NewsItem> search(HttpClient client, String query, String timespan,
            String mode, int maxItems) throws Exception {
        String safeSpan = (timespan == null || timespan.isBlank()) ? "24h" : timespan.trim();
        String safeMode = (mode == null || mode.isBlank()) ? "doc" : mode.trim().toLowerCase();
        int limit = Math.max(1, Math.min(maxItems, 50));
        String encodedQuery = URLEncoder.encode(query, StandardCharsets.UTF_8);

        String url = switch (safeMode) {
            case "geo" -> GEO_BASE + "?query=" + encodedQuery + "&timespan=" + safeSpan
                    + "&format=GeoJSON&maxpoints=" + limit;
            case "tv" -> TV_BASE + "?query=" + encodedQuery + "&timespan=" + safeSpan
                    + "&mode=ClipGallery&format=json&maxrecords=" + limit;
            default -> DOC_BASE + "?query=" + encodedQuery + "&timespan=" + safeSpan
                    + "&mode=artlist&format=json&sort=datedesc&maxrecords=" + limit;
        };

        HttpRequest req = HttpRequest.newBuilder(URI.create(url))
                .timeout(Duration.ofSeconds(15))
                .header("User-Agent", "AnahataASI-News/1.0 (+https://anahata.uno)")
                .GET()
                .build();
        HttpResponse<byte[]> resp = client.send(req, HttpResponse.BodyHandlers.ofByteArray());
        if (resp.statusCode() < 200 || resp.statusCode() >= 300) {
            throw new IllegalStateException("GDELT HTTP " + resp.statusCode() + " for " + url);
        }

        if ("geo".equals(safeMode)) {
            return parseGeoJson(resp.body(), query, limit);
        }
        if ("tv".equals(safeMode)) {
            return parseTvJson(resp.body(), limit);
        }
        NewsFeed synthetic = new NewsFeed("gdelt-" + FeedParser.slugify(query), "GDELT", url,
                "GDELT", NewsFeed.FeedType.GDELT, false, 900);
        return FeedParser.parseGdeltJson(synthetic, resp.body());
    }

    /**
     * Parses GDELT GeoJSON features with WGS-84 coordinates.
     *
     * @param body Raw GeoJSON bytes.
     * @param query Original query string.
     * @param limit Maximum items to retain.
     * @return Geo-tagged news items.
     * @throws Exception On malformed JSON.
     */
    private static List<NewsItem> parseGeoJson(byte[] body, String query, int limit) throws Exception {
        JsonNode root = MAPPER.readTree(body);
        JsonNode features = root.path("features");
        List<NewsItem> items = new ArrayList<>();
        if (!features.isArray()) {
            return items;
        }
        long now = System.currentTimeMillis();
        for (JsonNode f : features) {
            if (items.size() >= limit) {
                break;
            }
            JsonNode coords = f.path("geometry").path("coordinates");
            if (!coords.isArray() || coords.size() < 2) {
                continue;
            }
            double lon = coords.get(0).asDouble();
            double lat = coords.get(1).asDouble();
            JsonNode props = f.path("properties");
            String name = FeedParser.cleanText(props.path("name").asText(query));
            String html = FeedParser.cleanText(props.path("html").asText(""));
            int count = props.path("count").asInt(1);
            String id = FeedParser.sha256("gdelt-geo|" + query + "|" + name + "|" + lat + "|" + lon);
            items.add(new NewsItem(id, name + " (" + count + " mentions)", html,
                    "https://api.gdeltproject.org/", "GDELT GEO", "gdelt-geo", "WORLD",
                    now, null, null, lat, lon, name, null, List.of("gdelt", "geo")));
        }
        return items;
    }

    /**
     * Parses GDELT TV closed-caption clip gallery JSON results.
     *
     * @param body Raw JSON bytes.
     * @param limit Maximum items to retain.
     * @return TV transcript clip items.
     * @throws Exception On malformed JSON.
     */
    private static List<NewsItem> parseTvJson(byte[] body, int limit) throws Exception {
        JsonNode root = MAPPER.readTree(body);
        JsonNode clips = root.path("clips");
        List<NewsItem> items = new ArrayList<>();
        if (!clips.isArray()) {
            return items;
        }
        for (JsonNode c : clips) {
            if (items.size() >= limit) {
                break;
            }
            String station = c.path("station").asText("TV");
            String show = c.path("show").asText("");
            String snippet = FeedParser.cleanText(c.path("snippet").asText(""));
            String previewUrl = FeedParser.canonicalizeUrl(c.path("preview_url").asText(""));
            String thumb = c.path("preview_thumb").asText(null);
            long ts = FeedParser.parseTimestamp(c.path("date").asText(""));
            String title = station + (show.isBlank() ? "" : " — " + show);
            String id = FeedParser.sha256(previewUrl.isBlank() ? title + "|" + snippet : previewUrl);
            items.add(new NewsItem(id, title, snippet, previewUrl, station, "gdelt-tv", "TV_TRANSCRIPT",
                    ts, "en", thumb, null, null, null, null, List.of("gdelt", "tv")));
        }
        return items;
    }
}
