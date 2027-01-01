/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import java.io.ByteArrayInputStream;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Instant;
import java.time.LocalDateTime;
import java.time.OffsetDateTime;
import java.time.ZoneOffset;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HexFormat;
import java.util.List;
import java.util.Locale;
import java.util.regex.Pattern;
import javax.xml.XMLConstants;
import javax.xml.parsers.DocumentBuilderFactory;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.text.StringEscapeUtils;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.Node;
import org.w3c.dom.NodeList;

/**
 * Pure-Java, XXE-hardened parser for RSS 2.0, Atom 1.0, OPML, JSON Feed, Open-Meteo JSON,
 * and readability-stripped HTML article bodies.
 *
 * @author anahata
 */
@Slf4j
public final class FeedParser {

    /** Shared Jackson mapper for JSON feeds and Open-Meteo payloads. */
    private static final ObjectMapper MAPPER = new ObjectMapper();

    /** Regex stripping script, style, and non-content blocks from HTML. */
    private static final Pattern STRIP_BLOCKS = Pattern.compile(
            "(?is)<(script|style|noscript|svg|nav|footer|header|aside|form)[^>]*>.*?</\\1>");

    /** Regex stripping HTML tags. */
    private static final Pattern HTML_TAGS = Pattern.compile("(?s)<[^>]+>");

    /** Regex collapsing consecutive whitespace. */
    private static final Pattern WHITESPACE = Pattern.compile("\\s+");

    /** Utility class; prevent instantiation. */
    private FeedParser() {
    }

    /**
     * Parses raw feed bytes according to the owning {@link NewsFeed#getFeedType()}.
     *
     * @param feed Owning feed metadata.
     * @param body Raw UTF-8 response payload.
     * @return Parsed and normalized list of news items.
     * @throws Exception If the XML or JSON payload is malformed.
     */
    public static List<NewsItem> parse(NewsFeed feed, byte[] body) throws Exception {
        return switch (feed.getFeedType()) {
            case JSON_FEED -> parseJsonFeed(feed, body);
            case OPEN_METEO -> parseOpenMeteo(feed, body);
            case GDELT -> parseGdeltJson(feed, body);
            case RSS_ATOM, GOOGLE_NEWS -> parseXmlFeed(feed, body);
        };
    }

    /**
     * Parses an RSS 2.0, Atom 1.0, YouTube Atom, or Google News RSS document safely.
     *
     * @param feed Owning feed metadata.
     * @param body Raw XML bytes.
     * @return Parsed news items.
     * @throws Exception If XML parsing fails.
     */
    public static List<NewsItem> parseXmlFeed(NewsFeed feed, byte[] body) throws Exception {
        Document doc = parseXmlDocument(body);
        Element root = doc.getDocumentElement();
        String rootName = localName(root);
        List<NewsItem> items = new ArrayList<>();

        if ("feed".equalsIgnoreCase(rootName)) {
            NodeList entries = root.getElementsByTagNameNS("*", "entry");
            if (entries.getLength() == 0) {
                entries = root.getElementsByTagName("entry");
            }
            for (int i = 0; i < entries.getLength(); i++) {
                Element entry = (Element) entries.item(i);
                String title = cleanText(childText(entry, "title"));
                String link = extractAtomLink(entry);
                String summary = cleanText(firstNonBlank(
                        childText(entry, "summary"),
                        childText(entry, "content"),
                        childText(entry, "description")));
                String pubStr = firstNonBlank(childText(entry, "published"), childText(entry, "updated"));
                long pubMs = parseTimestamp(pubStr);
                String image = extractImageUrl(entry);
                if (!title.isBlank() || !link.isBlank()) {
                    String canonical = canonicalizeUrl(link.isBlank() ? feed.getUrl() + "#" + title : link);
                    items.add(new NewsItem(sha256(canonical), title, truncate(summary, 500), canonical,
                            feed.getName(), feed.getId(), feed.getCategory(), pubMs,
                            null, image, feed.getLatitude(), feed.getLongitude(),
                            feed.getLocationName(), null, Collections.emptyList()));
                }
            }
            return items;
        }

        NodeList rssItems = root.getElementsByTagName("item");
        for (int i = 0; i < rssItems.getLength(); i++) {
            Element item = (Element) rssItems.item(i);
            String title = cleanText(childText(item, "title"));
            String link = firstNonBlank(childText(item, "link"), childText(item, "guid"));
            String desc = cleanText(firstNonBlank(
                    childText(item, "description"),
                    childText(item, "encoded"),
                    childText(item, "summary")));
            String pubStr = firstNonBlank(
                    childText(item, "pubDate"),
                    childText(item, "date"),
                    childText(item, "published"));
            long pubMs = parseTimestamp(pubStr);
            String image = extractImageUrl(item);
            if (!title.isBlank() || !link.isBlank()) {
                String canonical = canonicalizeUrl(link.isBlank() ? feed.getUrl() + "#" + title : link);
                items.add(new NewsItem(sha256(canonical), title, truncate(desc, 500), canonical,
                        feed.getName(), feed.getId(), feed.getCategory(), pubMs,
                        null, image, feed.getLatitude(), feed.getLongitude(),
                        feed.getLocationName(), null, Collections.emptyList()));
            }
        }
        return items;
    }

    /**
     * Parses a JSON Feed 1.0/1.1 document.
     *
     * @param feed Owning feed metadata.
     * @param body Raw JSON bytes.
     * @return Parsed news items.
     * @throws Exception If JSON parsing fails.
     */
    public static List<NewsItem> parseJsonFeed(NewsFeed feed, byte[] body) throws Exception {
        JsonNode root = MAPPER.readTree(body);
        JsonNode arr = root.path("items");
        List<NewsItem> items = new ArrayList<>();
        if (!arr.isArray()) {
            return items;
        }
        for (JsonNode n : arr) {
            String title = cleanText(n.path("title").asText(""));
            String url = n.path("url").asText(n.path("external_url").asText(""));
            String summary = cleanText(firstNonBlank(
                    n.path("summary").asText(""),
                    n.path("content_text").asText(""),
                    n.path("content_html").asText("")));
            long pubMs = parseTimestamp(firstNonBlank(
                    n.path("date_published").asText(""),
                    n.path("date_modified").asText("")));
            String image = blankToNull(n.path("image").asText(n.path("banner_image").asText("")));
            String canonical = canonicalizeUrl(url.isBlank() ? feed.getUrl() + "#" + n.path("id").asText(title) : url);
            items.add(new NewsItem(sha256(canonical), title, truncate(summary, 500), canonical,
                    feed.getName(), feed.getId(), feed.getCategory(), pubMs,
                    null, image, feed.getLatitude(), feed.getLongitude(),
                    feed.getLocationName(), null, Collections.emptyList()));
        }
        return items;
    }

    /**
     * Parses an Open-Meteo {@code forecast} or {@code air-quality} JSON response into a
     * geo-tagged {@link NewsItem}.
     *
     * @param feed Owning weather station feed.
     * @param body Raw JSON payload from Open-Meteo.
     * @return Single-element list holding the latest observation item.
     * @throws Exception If JSON parsing fails.
     */
    public static List<NewsItem> parseOpenMeteo(NewsFeed feed, byte[] body) throws Exception {
        JsonNode root = MAPPER.readTree(body);
        double lat = root.has("latitude") ? root.get("latitude").asDouble() : (feed.getLatitude() != null ? feed.getLatitude() : 0.0);
        double lon = root.has("longitude") ? root.get("longitude").asDouble() : (feed.getLongitude() != null ? feed.getLongitude() : 0.0);
        String label = feed.getLocationName() != null ? feed.getLocationName() : feed.getName();
        JsonNode cur = root.path("current");
        if (cur.isMissingNode() || cur.isNull()) {
            cur = root.path("current_weather");
        }
        StringBuilder sb = new StringBuilder();
        if (cur.has("temperature_2m")) {
            sb.append(String.format(Locale.US, "Temp %.1f°C", cur.get("temperature_2m").asDouble()));
        } else if (cur.has("temperature")) {
            sb.append(String.format(Locale.US, "Temp %.1f°C", cur.get("temperature").asDouble()));
        }
        if (cur.has("apparent_temperature")) {
            sb.append(String.format(Locale.US, " (feels %.1f°C)", cur.get("apparent_temperature").asDouble()));
        }
        if (cur.has("relative_humidity_2m")) {
            sb.append(String.format(Locale.US, " · RH %d%%", cur.get("relative_humidity_2m").asInt()));
        }
        if (cur.has("precipitation")) {
            sb.append(String.format(Locale.US, " · Precip %.1f mm", cur.get("precipitation").asDouble()));
        }
        if (cur.has("wind_speed_10m")) {
            sb.append(String.format(Locale.US, " · Wind %.1f km/h", cur.get("wind_speed_10m").asDouble()));
        } else if (cur.has("windspeed")) {
            sb.append(String.format(Locale.US, " · Wind %.1f km/h", cur.get("windspeed").asDouble()));
        }
        if (cur.has("wind_gusts_10m")) {
            sb.append(String.format(Locale.US, " (gusts %.1f)", cur.get("wind_gusts_10m").asDouble()));
        }
        if (cur.has("pressure_msl")) {
            sb.append(String.format(Locale.US, " · %.0f hPa", cur.get("pressure_msl").asDouble()));
        }
        if (cur.has("weather_code")) {
            sb.append(" · ").append(describeWmoCode(cur.get("weather_code").asInt()));
        }
        if (cur.has("european_aqi")) {
            sb.append(String.format(Locale.US, " · EU AQI %d", cur.get("european_aqi").asInt()));
        }
        if (cur.has("pm2_5")) {
            sb.append(String.format(Locale.US, " · PM2.5 %.1f", cur.get("pm2_5").asDouble()));
        }
        if (cur.has("pm10")) {
            sb.append(String.format(Locale.US, " · PM10 %.1f", cur.get("pm10").asDouble()));
        }
        String obsTime = cur.path("time").asText("");
        long ts = obsTime.isBlank() ? System.currentTimeMillis() : parseTimestamp(obsTime);
        String summary = sb.length() == 0 ? "Weather observation updated." : sb.toString();
        String title = label + ": " + summary;
        String id = sha256(feed.getId() + "|" + obsTime + "|" + lat + "|" + lon);
        return List.of(new NewsItem(id, title, summary, feed.getUrl(), "Open-Meteo",
                feed.getId(), "WEATHER", ts, "en", null, lat, lon, label, null, List.of("weather")));
    }

    /**
     * Parses GDELT v2 DOC API {@code artlist} JSON articles into {@link NewsItem}s.
     *
     * @param feed Owning feed descriptor (may be synthetic for ad-hoc queries).
     * @param body Raw JSON bytes from GDELT.
     * @return Parsed article items.
     * @throws Exception If JSON parsing fails.
     */
    public static List<NewsItem> parseGdeltJson(NewsFeed feed, byte[] body) throws Exception {
        JsonNode root = MAPPER.readTree(body);
        JsonNode articles = root.path("articles");
        List<NewsItem> items = new ArrayList<>();
        if (articles.isArray()) {
            for (JsonNode a : articles) {
                String title = cleanText(a.path("title").asText(""));
                String url = canonicalizeUrl(a.path("url").asText(""));
                String domain = a.path("domain").asText(feed.getName());
                String lang = blankToNull(a.path("language").asText(""));
                String image = blankToNull(a.path("socialimage").asText(""));
                String seenDate = a.path("seendate").asText("");
                long ts = parseGdeltDate(seenDate);
                Double tone = a.has("tone") && a.get("tone").isNumber() ? a.get("tone").asDouble() : null;
                if (!url.isBlank() && !title.isBlank()) {
                    items.add(new NewsItem(sha256(url), title, "GDELT source: " + domain, url,
                            domain, feed.getId(), feed.getCategory(), ts, lang, image,
                            null, null, blankToNull(a.path("sourcecountry").asText("")), tone, List.of("gdelt")));
                }
            }
        }
        return items;
    }

    /**
     * Parses an OPML subscription document into {@link NewsFeed} entries.
     *
     * @param opmlBytes Raw OPML XML payload.
     * @param defaultCategory Fallback category when no parent outline text is present.
     * @return Discovered syndication feeds.
     * @throws Exception If XML parsing fails.
     */
    public static List<NewsFeed> parseOpml(byte[] opmlBytes, String defaultCategory) throws Exception {
        Document doc = parseXmlDocument(opmlBytes);
        NodeList outlines = doc.getElementsByTagName("outline");
        List<NewsFeed> feeds = new ArrayList<>();
        for (int i = 0; i < outlines.getLength(); i++) {
            Element el = (Element) outlines.item(i);
            String xmlUrl = el.getAttribute("xmlUrl");
            if (xmlUrl == null || xmlUrl.isBlank()) {
                continue;
            }
            String title = firstNonBlank(el.getAttribute("title"), el.getAttribute("text"), xmlUrl);
            String category = defaultCategory;
            if (el.getParentNode() instanceof Element parent && "outline".equalsIgnoreCase(localName(parent))) {
                String pText = firstNonBlank(parent.getAttribute("title"), parent.getAttribute("text"));
                if (!pText.isBlank()) {
                    category = pText.toUpperCase(Locale.ROOT).replaceAll("[^A-Z0-9]+", "_");
                }
            }
            String slug = slugify(title);
            feeds.add(new NewsFeed(slug, title, xmlUrl.trim(), category, NewsFeed.FeedType.RSS_ATOM, true, 900));
        }
        return feeds;
    }

    /**
     * Extracts readable plain text from an HTML article body without external dependencies.
     *
     * @param html Raw HTML string.
     * @return Readability-stripped text capped to keep prompt usage compact.
     */
    public static String extractReadableText(String html) {
        if (html == null || html.isBlank()) {
            return "";
        }
        String withoutBlocks = STRIP_BLOCKS.matcher(html).replaceAll(" ");
        String plain = cleanText(withoutBlocks);
        return truncate(plain, 12000);
    }

    /**
     * Strips HTML tags, decodes common entities, and collapses whitespace.
     *
     * @param raw Possibly HTML-formatted string.
     * @return Normalized plain text.
     */
    public static String cleanText(String raw) {
        if (raw == null || raw.isBlank()) {
            return "";
        }
        String noTags = HTML_TAGS.matcher(raw).replaceAll(" ");
        String decoded = StringEscapeUtils.unescapeHtml4(noTags);
        return WHITESPACE.matcher(decoded).replaceAll(" ").trim();
    }

    /**
     * Removes common tracking query parameters to normalize URLs before
     * deduplication.
     *
     * @param url Raw URL string.
     * @return Canonical URL string.
     */
    public static String canonicalizeUrl(String url) {
        if (url == null || url.isBlank()) {
            return "";
        }
        String trimmed = url.trim();
        try {
            URI uri = URI.create(trimmed);
            String query = uri.getRawQuery();
            if (query != null && !query.isBlank()) {
                List<String> kept = new ArrayList<>();
                for (String part : query.split("&")) {
                    String lower = part.toLowerCase(Locale.ROOT);
                    if (!lower.startsWith("utm_") && !lower.startsWith("fbclid=")
                            && !lower.startsWith("gclid=") && !lower.startsWith("ref=")) {
                        kept.add(part);
                    }
                }
                String cleanQuery = kept.isEmpty() ? null : String.join("&", kept);
                return new URI(uri.getScheme(), uri.getAuthority(), uri.getPath(), cleanQuery, null).toString();
            }
            return new URI(uri.getScheme(), uri.getAuthority(), uri.getPath(), null, null).toString();
        } catch (Exception e) {
            log.debug("Could not canonicalize URL '{}': {}", trimmed, e.getMessage());
            return trimmed;
        }
    }

    /**
     * Computes a lowercase SHA-256 hex digest of UTF-8 input text.
     *
     * @param input Input string.
     * @return Hex-encoded SHA-256 hash.
     */
    public static String sha256(String input) {
        try {
            MessageDigest md = MessageDigest.getInstance("SHA-256");
            byte[] digest = md.digest(input.getBytes(StandardCharsets.UTF_8));
            return HexFormat.of().formatHex(digest);
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException("SHA-256 unavailable", e);
        }
    }

    /**
     * Converts an arbitrary label into a compact lowercase identifier slug.
     *
     * @param label Display text.
     * @return URL-safe slug capped at 48 characters.
     */
    public static String slugify(String label) {
        String s = label == null ? "feed" : label.toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9]+", "-");
        s = s.replaceAll("^-+|-+$", "");
        if (s.isBlank()) {
            return "feed-" + Integer.toUnsignedString(label == null ? 0 : label.hashCode(), 16);
        }
        return s.length() > 48 ? s.substring(0, 48) : s;
    }

    /**
     * Parses RFC-1123, ISO-8601, or local ISO date-time strings into epoch
     * milliseconds.
     *
     * @param raw Raw timestamp text.
     * @return Epoch milliseconds, or current time when blank/unrecognized.
     */
    public static long parseTimestamp(String raw) {
        if (raw == null || raw.isBlank()) {
            return System.currentTimeMillis();
        }
        String s = raw.trim();
        try {
            return Instant.parse(s).toEpochMilli();
        } catch (DateTimeParseException e) {
            log.trace("Timestamp '{}' is not ISO Instant", s);
        }
        try {
            return ZonedDateTime.parse(s, DateTimeFormatter.RFC_1123_DATE_TIME).toInstant().toEpochMilli();
        } catch (DateTimeParseException e) {
            log.trace("Timestamp '{}' is not RFC-1123", s);
        }
        try {
            return OffsetDateTime.parse(s).toInstant().toEpochMilli();
        } catch (DateTimeParseException e) {
            log.trace("Timestamp '{}' is not ISO OffsetDateTime", s);
        }
        try {
            return LocalDateTime.parse(s).toInstant(ZoneOffset.UTC).toEpochMilli();
        } catch (DateTimeParseException e) {
            log.debug("Unrecognized feed timestamp '{}'; falling back to current epoch time", s);
        }
        return System.currentTimeMillis();
    }

    /**
     * Parses GDELT compact timestamp format ({@code yyyyMMdd'T'HHmmss'Z'}).
     *
     * @param seenDate Raw GDELT {@code seendate}.
     * @return Epoch milliseconds.
     */
    private static long parseGdeltDate(String seenDate) {
        if (seenDate == null || seenDate.length() < 15) {
            return System.currentTimeMillis();
        }
        try {
            DateTimeFormatter fmt = DateTimeFormatter.ofPattern("yyyyMMdd'T'HHmmss'Z'").withZone(ZoneOffset.UTC);
            return ZonedDateTime.parse(seenDate.trim(), fmt).toInstant().toEpochMilli();
        } catch (DateTimeParseException e) {
            log.debug("Unrecognized GDELT date '{}': {}", seenDate, e.getMessage());
            return System.currentTimeMillis();
        }
    }

    /**
     * Translates a WMO weather interpretation code into a concise label.
     *
     * @param code WMO numeric code.
     * @return Human-readable sky condition.
     */
    private static String describeWmoCode(int code) {
        return switch (code) {
            case 0 -> "Clear";
            case 1, 2 -> "Partly cloudy";
            case 3 -> "Overcast";
            case 45, 48 -> "Fog";
            case 51, 53, 55, 56, 57 -> "Drizzle";
            case 61, 63, 65, 66, 67 -> "Rain";
            case 71, 73, 75, 77 -> "Snow";
            case 80, 81, 82 -> "Showers";
            case 95, 96, 99 ->
                "Thunderstorm";
            default ->
                "WMO " + code;
        };
    }

    /**
     * Builds an XXE-safe DOM document from raw XML bytes.
     *
     * @param body XML bytes.
     * @return Parsed DOM {@link Document}.
     * @throws Exception On malformed XML.
     */
    private static Document parseXmlDocument(byte[] body) throws Exception {
        int offset = 0;
        if (body.length >= 3
                && (body[0] & 0xFF) == 0xEF
                && (body[1] & 0xFF) == 0xBB
                && (body[2] & 0xFF) == 0xBF) {
            offset = 3;
        }
        DocumentBuilderFactory dbf = DocumentBuilderFactory.newInstance();
        dbf.setNamespaceAware(true);
        dbf.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true);
        dbf.setFeature("http://xml.org/sax/features/external-general-entities", false);
        dbf.setFeature("http://xml.org/sax/features/external-parameter-entities", false);
        dbf.setFeature("http://apache.org/xml/features/nonvalidating/load-external-dtd", false);
        dbf.setAttribute(XMLConstants.ACCESS_EXTERNAL_DTD, "");
        dbf.setAttribute(XMLConstants.ACCESS_EXTERNAL_SCHEMA, "");
        dbf.setXIncludeAware(false);
        dbf.setExpandEntityReferences(false);
        return dbf.newDocumentBuilder().parse(new ByteArrayInputStream(body, offset, body.length - offset));
    }

    /**
     * Returns the first non-blank direct child element text matching the local name.
     *
     * @param parent Parent XML element.
     * @param targetLocalName Expected local tag name.
     * @return Child text content or empty string.
     */
    private static String childText(Element parent, String targetLocalName) {
        NodeList children = parent.getChildNodes();
        for (int i = 0; i < children.getLength(); i++) {
            Node n = children.item(i);
            if (n instanceof Element el && targetLocalName.equalsIgnoreCase(localName(el))) {
                String text = el.getTextContent();
                if (text != null && !text.isBlank()) {
                    return text.trim();
                }
            }
        }
        return "";
    }

    /**
     * Extracts the preferred {@code alternate} link href from an Atom entry element.
     *
     * @param entry Atom entry element.
     * @return Extracted href URL or empty string.
     */
    private static String extractAtomLink(Element entry) {
        NodeList children = entry.getChildNodes();
        String fallback = "";
        for (int i = 0; i < children.getLength(); i++) {
            Node n = children.item(i);
            if (n instanceof Element el && "link".equalsIgnoreCase(localName(el))) {
                String href = el.getAttribute("href");
                String rel = el.getAttribute("rel");
                if (href != null && !href.isBlank()) {
                    if (rel == null || rel.isBlank() || "alternate".equalsIgnoreCase(rel)) {
                        return href.trim();
                    }
                    fallback = href.trim();
                }
            }
        }
        return fallback;
    }

    /**
     * Extracts an optional image URL from RSS enclosure or Media RSS tags.
     *
     * @param parent Item or entry element.
     * @return Image URL or {@code null}.
     */
    private static String extractImageUrl(Element parent) {
        NodeList children = parent.getChildNodes();
        for (int i = 0; i < children.getLength(); i++) {
            Node n = children.item(i);
            if (n instanceof Element el) {
                String ln = localName(el);
                if ("thumbnail".equalsIgnoreCase(ln) || "content".equalsIgnoreCase(ln)) {
                    String url = el.getAttribute("url");
                    String type = el.getAttribute("type");
                    if (url != null && !url.isBlank()
                            && (type == null || type.isBlank() || type.startsWith("image/"))) {
                        return url.trim();
                    }
                } else if ("enclosure".equalsIgnoreCase(ln)) {
                    String url = el.getAttribute("url");
                    String type = el.getAttribute("type");
                    if (url != null && !url.isBlank() && type != null && type.startsWith("image/")) {
                        return url.trim();
                    }
                }
            }
        }
        return null;
    }

    /**
     * Resolves an XML element's local name without namespace prefix.
     *
     * @param el XML element.
     * @return Unprefixed local tag name.
     */
    private static String localName(Element el) {
        String ln = el.getLocalName();
        if (ln != null) {
            return ln;
        }
        String tn = el.getTagName();
        int colon = tn.indexOf(':');
        return colon >= 0 ? tn.substring(colon + 1) : tn;
    }

    /**
     * Returns the first non-blank value among the supplied candidates.
     *
     * @param values Candidate strings.
     * @return First non-blank value or empty string.
     */
    private static String firstNonBlank(String... values) {
        for (String v : values) {
            if (v != null && !v.isBlank()) {
                return v.trim();
            }
        }
        return "";
    }

    /**
     * Converts blank strings to {@code null}.
     *
     * @param value Input string.
     * @return Trimmed string or {@code null}.
     */
    private static String blankToNull(String value) {
        return (value == null || value.isBlank()) ? null : value.trim();
    }

    /**
     * Truncates text safely to a maximum character count.
     *
     * @param value Input text.
     * @param maxChars Maximum length.
     * @return Truncated text with ellipsis when shortened.
     */
    private static String truncate(String value, int maxChars) {
        if (value == null || value.length() <= maxChars) {
            return value == null ? "" : value;
        }
        return value.substring(0, Math.max(0, maxChars - 1)).trim() + "…";
    }
}
