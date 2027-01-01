/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.net.URI;
import java.net.URLEncoder;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.tool.AgiTool;
import uno.anahata.asi.agi.tool.AgiToolException;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AnahataToolkit;
import uno.anahata.asi.agi.tool.ToolPermission;
import uno.anahata.asi.internal.TimeUtils;

/**
 * Pure-Java open news, RSS/Atom, OPML, GDELT v2, Open-Meteo weather/air-quality,
 * readability extraction, and legal free-to-air live TV toolkit.
 * <p>
 * Designed to stay quiet by default ({@code autoRefreshEnabled = false}) so fresh sessions
 * never emit unexpected outbound HTTP traffic until explicitly refreshed or scheduled.
 * All prompt augmentation reads strictly from the warm SSD-backed {@link NewsFeedStore}.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@AgiToolkit("Pure-Java news aggregator for RSS/Atom, Google News, GDELT v2, Open-Meteo weather/AQI, article reading, and legal FTA live TV streams.")
public class News extends AnahataToolkit {


    /** Maximum headlines injected into the ambient RAG digest. */
    @Getter
    private int maxDigestItems = 15;

    /** Whether scheduled background polling runs automatically (false = airgapped/on-demand default). */
    @Getter
    private boolean autoRefreshEnabled = false;

    /** Background polling cadence in seconds when {@link #autoRefreshEnabled} is true. */
    @Getter
    private int refreshIntervalSeconds = 900;

    /** Active free-to-air live TV channel ID currently selected for playback.
     */
    @Getter
    private String activeChannelId;

    /**
     * Thread-safe flag indicating whether a feed refresh batch is currently
     * executing.
     */
    private transient AtomicBoolean refreshing = new AtomicBoolean(false);

    /**
     * Returns whether a feed refresh pass is currently executing.
     *
     * @return {@code true} when a refresh pass is in flight.
     */
    public boolean isRefreshing() {
        return refreshing != null && refreshing.get();
    }
    /** Shared SSD-backed store holding feeds, items, channels, and HTTP audit records. */
    private transient NewsFeedStore store;

    /** Lazily created JDK HTTP client following standard redirects. */
    private transient HttpClient httpClient;

    /** Background scheduler driving optional auto-refresh passes. */
    private transient ScheduledExecutorService scheduler;

    // =========================================================================
    // 1. Lifecycle Hooks
    // =========================================================================
    /**
     * {@inheritDoc}
     * <p>
     * Clears transient networking and scheduler references after Kryo
     * deserialization.</p>
     */
    @Override
    public void rebind() {
        super.rebind();
        this.httpClient = null;
        this.scheduler = null;
        this.store = null;
        this.refreshing = new AtomicBoolean(false);
    }

    /**
     * {@inheritDoc}
     * <p>Loads the warm SSD cache and starts the background poller only when enabled.</p>
     */
    @Override
    public void postActivate() {
        super.postActivate();
        getStore();
        if (autoRefreshEnabled) {
            startScheduler();
        }
    }

    /**
     * {@inheritDoc}
     * <p>Stops the background scheduler and clears active playback state on session shutdown.</p>
     */
    @Override
    public void shutdown() {
        super.shutdown();
        stopScheduler();
        stopLiveTv();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Provides concise operational guidance for the News toolkit's airgapped
     * caching policy and open intelligence tools.</p>
     *
     * @return System instructions describing the News toolkit.
     */
    @Override
    public List<String> getSystemInstructions() {
        return Collections.singletonList("""
                ### News Toolkit Instructions:
                - **Airgapped/On-Demand Default**: `autoRefreshEnabled` defaults to `false`; `populateMessage` strictly reads the warm container-scoped SSD cache with zero outbound HTTP latency. Call `refreshFeeds` to perform fast parallel conditional HTTP (`ETag`/`If-Modified-Since` 304) updates.
                - **Open Sources**: Supports RSS 2.0, Atom 1.0, YouTube channel Atom feeds, JSON Feed, OPML import, Google News RSS search (`searchGoogleNews`), zero-key GDELT v2 (`searchGdelt` with `doc`, `geo`, or `tv` transcript modes), Open-Meteo weather + EU AQI (`getWeather`), clean readability extraction (`readArticle`), and curated legal Free-to-Air HLS Live TV streams (`listLiveTvChannels`, `watchLiveTv`, `captureTvFrame`).""");
    }
    // =========================================================================
    // 2. Prompt Augmentation (Strictly Non-Blocking Cache Read)
    // =========================================================================

    /**
     * {@inheritDoc}
     * <p>
     * Injects a compact cached news digest and per-feed health telemetry
     * without network I/O.</p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        NewsFeedStore s = getStore();
        long now = System.currentTimeMillis();
        long freshCount = 0;
        long errorCount = 0;
        for (NewsFeed f : s.getFeeds()) {
            String badge = f.getHealthBadge(now);
            if ("🟢".equals(badge)) {
                freshCount++;
            } else if ("🔴".equals(badge)) {
                errorCount++;
            }
        }

        StringBuilder sb = new StringBuilder("\n## News & Weather Cache\n");
        sb.append("- **Auto-Refresh**: ").append(autoRefreshEnabled ? "ON (" + refreshIntervalSeconds + "s)" : "OFF (on-demand / airgapped default)").append("\n");
        sb.append("- **Feeds**: ").append(s.getFeeds().size()).append(" configured | 🟢 ").append(freshCount)
                .append(" fresh | 🔴 ").append(errorCount).append(" error | **Cached Items**: ").append(s.getItems().size()).append("\n");
        sb.append("- **Live TV Channels**: ").append(s.getChannels().size())
                .append(activeChannelId != null ? " | **Active**: `" + activeChannelId + "`" : "").append("\n");

        List<NewsItem> top = s.queryItems(null, null, Math.min(maxDigestItems, 20), 0);
        if (!top.isEmpty()) {
            sb.append("\n### Latest Cached Headlines\n");
            for (NewsItem item : top) {
                sb.append("- [").append(item.getCategory()).append(" · ")
                        .append(TimeUtils.formatCompactTimestamp(item.getPublishedAtEpochMs()))
                        .append("] **").append(item.getTitle()).append("** — ")
                        .append(item.getSourceName()).append("\n");
            }
        }
        ragMessage.addTextPart(sb.toString());
    }

    // =========================================================================
    // 3. @AgiTool Methods
    // =========================================================================

    /**
     * Queries the warm SSD news cache with optional category, keyword, and
     * recency filters.
     *
     * @param category Optional category filter (e.g., {@code WORLD},
     * {@code JAVA_AI}, {@code WEATHER}).
     * @param query Optional case-insensitive text query.
     * @param maxItems Maximum results (default 20).
     * @param sinceHours Optional lookback window in hours ({@code <= 0} returns
     * all).
     * @return Matching cached {@link NewsItem} entries.
     */
    @AgiTool(value = "Queries cached news, RSS, and weather items without network I/O.", permission = ToolPermission.APPROVE_ALWAYS)
    public List<NewsItem> getHeadlines(
            @AgiToolParam(value = "Optional category (WORLD, JAVA_AI, SECURITY, SCIENCE, WEATHER, GDELT, SEARCH).", required = false) String category,
            @AgiToolParam(value = "Optional case-insensitive substring query.", required = false) String query,
            @AgiToolParam(value = "Maximum items to return (1-100).", required = false) Integer maxItems,
            @AgiToolParam(value = "Optional lookback window in hours (0 for all).", required = false) Integer sinceHours) {
        return getStore().queryItems(category, query, maxItems != null ? maxItems : 20, sinceHours != null ? sinceHours : 0);
    }

    /**
     * Executes a conditional HTTP refresh ({@code ETag} / {@code If-Modified-Since}) across enabled feeds.
     *
     * @param category Optional category filter ({@code null} refreshes all enabled feeds).
     * @param force Bypass conditional cache headers when true.
     * @return Per-feed HTTP audit records.
     */
    @AgiTool(value = "Refreshes enabled news and weather feeds using conditional HTTP 304 caching.", permission = ToolPermission.APPROVE_ALWAYS)
    public List<CacheAuditRecord> refreshFeeds(
            @AgiToolParam(value = "Optional category filter; omit to refresh all enabled feeds.", required = false) String category,
            @AgiToolParam(value = "Bypass ETag / If-Modified-Since headers when true.", required = false) Boolean force) {
        return runRefreshSync(category, Boolean.TRUE.equals(force));
    }

    /**
     * Enables or disables automatic background feed polling.
     *
     * @param enabled True to enable periodic background polling, false for airgapped/on-demand mode.
     * @param intervalSeconds Optional polling cadence in seconds (minimum 60).
     * @return Confirmation status string.
     */
    @AgiTool(value = "Enables or disables automatic background polling for news and weather feeds.", permission = ToolPermission.PROMPT)
    public String setAutoRefreshEnabled(
            @AgiToolParam(value = "True to enable periodic background polling.", required = true) boolean enabled,
            @AgiToolParam(value = "Polling interval in seconds (min 60).", required = false) Integer intervalSeconds) {
        boolean old = this.autoRefreshEnabled;
        this.autoRefreshEnabled = enabled;
        if (intervalSeconds != null && intervalSeconds >= 60) {
            this.refreshIntervalSeconds = intervalSeconds;
        }
        if (enabled) {
            startScheduler();
        } else {
            stopScheduler();
        }
        propertyChangeSupport.firePropertyChange("autoRefreshEnabled", old, enabled);
        return "News auto-refresh " + (enabled ? "ENABLED (" + this.refreshIntervalSeconds + "s)." : "DISABLED (on-demand).");
    }

    /**
     * Adds or updates a feed subscription.
     *
     * @param name Display name.
     * @param url Feed URL.
     * @param category Category tag.
     * @param feedType Optional feed wire format (defaults to {@code RSS_ATOM}).
     * @param pollIntervalSeconds Optional cadence in seconds (defaults to 900).
     * @return Added {@link NewsFeed} descriptor.
     */
    @AgiTool(value = "Adds or updates a news, RSS/Atom, JSON Feed, or Open-Meteo subscription.", permission = ToolPermission.PROMPT)
    public NewsFeed addFeed(
            @AgiToolParam(value = "Display name of the feed.", required = true) String name,
            @AgiToolParam(value = "HTTP/HTTPS URL of the feed.", required = true, rendererId = "uri") String url,
            @AgiToolParam(value = "Category tag (e.g. WORLD, JAVA_AI, SECURITY, SCIENCE, WEATHER).", required = true) String category,
            @AgiToolParam(value = "Optional feed type (RSS_ATOM, JSON_FEED, GOOGLE_NEWS, GDELT, OPEN_METEO).", required = false) NewsFeed.FeedType feedType,
            @AgiToolParam(value = "Optional polling interval in seconds.", required = false) Integer pollIntervalSeconds) {
        if (url == null || (!url.startsWith("http://") && !url.startsWith("https://"))) {
            throw new AgiToolException("Feed URL must start with http:// or https://");
        }
        NewsFeed feed = new NewsFeed(
                FeedParser.slugify(name),
                name.trim(),
                url.trim(),
                category.trim().toUpperCase(Locale.ROOT),
                feedType != null ? feedType : NewsFeed.FeedType.RSS_ATOM,
                true,
                pollIntervalSeconds != null && pollIntervalSeconds >= 60 ? pollIntervalSeconds : 900
        );
        getStore().upsertFeed(feed);
        propertyChangeSupport.firePropertyChange("feeds", null, feed);
        return feed;
    }

    /**
     * Removes a feed subscription by its slug ID.
     *
     * @param feedId Feed identifier.
     * @return Confirmation string.
     */
    @AgiTool(value = "Removes a configured news feed subscription by ID.", permission = ToolPermission.PROMPT)
    public String removeFeed(
            @AgiToolParam(value = "The feed ID to remove.", required = true) String feedId) {
        boolean removed = getStore().removeFeed(feedId);
        if (!removed) {
            throw new AgiToolException("Feed not found: " + feedId);
        }
        propertyChangeSupport.firePropertyChange("feeds", feedId, null);
        return "Removed feed: " + feedId;
    }

    /**
     * Imports RSS/Atom subscriptions from a local OPML file path or HTTP/HTTPS URL.
     *
     * @param opmlPathOrUrl Local path or remote OPML URL.
     * @param defaultCategory Fallback category when outlines are ungrouped.
     * @return Summary of imported feeds.
     * @throws Exception If reading or XML parsing fails.
     */
    @AgiTool(value = "Imports RSS/Atom subscriptions from a local OPML file or remote OPML URL.", permission = ToolPermission.PROMPT)
    public String importOpml(
            @AgiToolParam(value = "Absolute file path or HTTP/HTTPS URL to an OPML file.", required = true) String opmlPathOrUrl,
            @AgiToolParam(value = "Fallback category tag.", required = false) String defaultCategory) throws Exception {
        byte[] bytes;
        if (opmlPathOrUrl.startsWith("http://") || opmlPathOrUrl.startsWith("https://")) {
            HttpRequest req = HttpRequest.newBuilder(URI.create(opmlPathOrUrl))
                    .timeout(Duration.ofSeconds(15))
                    .header("User-Agent", "AnahataASI-News/1.0 (+https://anahata.uno)")
                    .GET()
                    .build();
            HttpResponse<byte[]> resp = getHttpClient().send(req, HttpResponse.BodyHandlers.ofByteArray());
            if (resp.statusCode() < 200 || resp.statusCode() >= 300) {
                throw new AgiToolException("OPML fetch failed with HTTP " + resp.statusCode());
            }
            bytes = resp.body();
        } else {
            bytes = Files.readAllBytes(Path.of(opmlPathOrUrl));
        }
        String fallbackCat = (defaultCategory == null || defaultCategory.isBlank()) ? "IMPORTED" : defaultCategory.trim().toUpperCase(Locale.ROOT);
        List<NewsFeed> imported = FeedParser.parseOpml(bytes, fallbackCat);
        for (NewsFeed f : imported) {
            getStore().upsertFeed(f);
        }
        propertyChangeSupport.firePropertyChange("feeds", null, imported.size());
        return "Imported " + imported.size() + " feeds from OPML.";
    }

    /**
     * Executes a one-shot Google News RSS search and merges results into the
     * local cache.
     *
     * @param maxItems Maximum items to return.
     * @param language ISO language code (default {@code en}).
     * @param country ISO country code (default {@code US}).
     * @param query Search query text.
     * @return Matching news items.
     * @throws java.lang.Exception On network or parse failure.
     */
    @AgiTool(value = "Runs a live Google News RSS search for breaking topics and caches deduplicated hits.", permission = ToolPermission.APPROVE_ALWAYS)
    public List<NewsItem> searchGoogleNews(
            @AgiToolParam(value = "Search query string.", required = true) String query,
            @AgiToolParam(value = "Language code (default en).", required = false) String language,
            @AgiToolParam(value = "Country code (default US).", required = false) String country,
            @AgiToolParam(value = "Maximum items to return (default 15).", required = false) Integer maxItems) throws Exception {
        String lang = (language == null || language.isBlank()) ? "en" : language.trim().toLowerCase(Locale.ROOT);
        String gl = (country == null || country.isBlank()) ? "US" : country.trim().toUpperCase(Locale.ROOT);
        int limit = maxItems != null ? Math.max(1, Math.min(maxItems, 50)) : 15;
        String url = "https://news.google.com/rss/search?q=" + URLEncoder.encode(query, StandardCharsets.UTF_8)
                + "&hl=" + lang + "&gl=" + gl + "&ceid=" + gl + ":" + lang;
        HttpRequest req = HttpRequest.newBuilder(URI.create(url))
                .timeout(Duration.ofSeconds(15))
                .header("User-Agent", "AnahataASI-News/1.0 (+https://anahata.uno)")
                .GET()
                .build();
        HttpResponse<byte[]> resp = getHttpClient().send(req, HttpResponse.BodyHandlers.ofByteArray());
        if (resp.statusCode() < 200 || resp.statusCode() >= 300) {
            throw new AgiToolException("Google News HTTP " + resp.statusCode());
        }
        NewsFeed synthetic = new NewsFeed("gnews-" + FeedParser.slugify(query), "Google News (" + query + ")",
                url, "SEARCH", NewsFeed.FeedType.GOOGLE_NEWS, false, 900);
        List<NewsItem> parsed = FeedParser.parseXmlFeed(synthetic, resp.body());
        if (parsed.size() > limit) {
            parsed = new ArrayList<>(parsed.subList(0, limit));
        }
        getStore().mergeItems(parsed);
        getStore().saveItems();
        propertyChangeSupport.firePropertyChange("items", null, parsed.size());
        return parsed;
    }

    /**
     * Queries GDELT v2 DOC articles, GEO map points, or TV closed-caption transcripts.
     *
     * @param query Search query expression.
     * @param timespan Window such as {@code 24h} or {@code 7d}.
     * @param mode {@code doc}, {@code geo}, or {@code tv}.
     * @param maxItems Maximum results (default 15).
     * @return Normalized GDELT items.
     * @throws Exception On network or parse error.
     */
    @AgiTool(value = "Queries GDELT v2 DOC articles, GEO coordinates, or TV closed-caption transcripts (zero API key).", permission = ToolPermission.APPROVE_ALWAYS)
    public List<NewsItem> searchGdelt(
            @AgiToolParam(value = "GDELT search query.", required = true) String query,
            @AgiToolParam(value = "Timespan token (e.g. 24h, 7d).", required = false) String timespan,
            @AgiToolParam(value = "Query surface: doc, geo, or tv.", required = false) String mode,
            @AgiToolParam(value = "Maximum items (1-50).", required = false) Integer maxItems) throws Exception {
        List<NewsItem> results = GdeltClient.search(getHttpClient(), query, timespan, mode,
                maxItems != null ? maxItems : 15);
        getStore().mergeItems(results);
        getStore().saveItems();
        propertyChangeSupport.firePropertyChange("items", null, results.size());
        return results;
    }

    /**
     * Fetches live weather and European air-quality metrics from Open-Meteo for
     * any WGS-84 coordinate.
     *
     * @param locationName Human-readable place label.
     * @param latitude WGS-84 latitude.
     * @param longitude WGS-84 longitude.
     * @return Geo-tagged weather and air-quality summary items.
     * @throws Exception On HTTP or JSON failure.
     */
    @AgiTool(value = "Fetches live Open-Meteo weather and air-quality telemetry for any WGS-84 coordinate.", permission = ToolPermission.APPROVE_ALWAYS)
    public List<NewsItem> getWeather(
            @AgiToolParam(value = "Location label (e.g. 'London' or 'New York').", required = true) String locationName,
            @AgiToolParam(value = "WGS-84 latitude.", required = true) double latitude,
            @AgiToolParam(value = "WGS-84 longitude.", required = true) double longitude) throws Exception {
        String weatherUrl = String.format(Locale.US,
                "https://api.open-meteo.com/v1/forecast?latitude=%.4f&longitude=%.4f&current=temperature_2m,apparent_temperature,relative_humidity_2m,precipitation,weather_code,wind_speed_10m,wind_gusts_10m,pressure_msl&timezone=auto",
                latitude, longitude);
        String aqiUrl = String.format(Locale.US,
                "https://air-quality-api.open-meteo.com/v1/air-quality?latitude=%.4f&longitude=%.4f&current=european_aqi,pm10,pm2_5",
                latitude, longitude);

        String slug = FeedParser.slugify(locationName);
        List<String[]> endpoints = List.of(
                new String[]{"meteo-" + slug, locationName, weatherUrl},
                new String[]{"meteo-aqi-" + slug, locationName + " (Air Quality)", aqiUrl}
        );

        List<NewsItem> out = new ArrayList<>();
        for (String[] ep : endpoints) {
            HttpRequest req = HttpRequest.newBuilder(URI.create(ep[2]))
                    .timeout(Duration.ofSeconds(12))
                    .header("User-Agent", "AnahataASI-News/1.0 (+https://anahata.uno)")
                    .GET()
                    .build();
            HttpResponse<byte[]> resp = getHttpClient().send(req, HttpResponse.BodyHandlers.ofByteArray());
            if (resp.statusCode() >= 200 && resp.statusCode() < 300) {
                NewsFeed station = new NewsFeed(ep[0], ep[1], ep[2], "WEATHER", NewsFeed.FeedType.OPEN_METEO, false, 3600);
                station.setLatitude(latitude);
                station.setLongitude(longitude);
                station.setLocationName(ep[1]);
                out.addAll(FeedParser.parseOpenMeteo(station, resp.body()));
            }
        }
        if (out.isEmpty()) {
            throw new AgiToolException("Open-Meteo returned no data for " + locationName);
        }
        getStore().mergeItems(out);
        getStore().saveItems();
        propertyChangeSupport.firePropertyChange("items", null, out.size());
        return out;
    }

    /**
     * Downloads an article page and extracts clean readability-stripped plain text.
     *
     * @param url Target HTTP/HTTPS article URL.
     * @return Clean plain-text article content.
     * @throws Exception On network or decoding failure.
     */
    @AgiTool(value = "Fetches an article URL and extracts clean plain-text content without scripts or nav chrome.", permission = ToolPermission.APPROVE_ALWAYS)
    public String readArticle(
            @AgiToolParam(value = "Article HTTP/HTTPS URL.", required = true, rendererId = "uri") String url) throws Exception {
        HttpRequest req = HttpRequest.newBuilder(URI.create(url))
                .timeout(Duration.ofSeconds(15))
                .header("User-Agent", "Mozilla/5.0 (compatible; AnahataASI-News/1.0; +https://anahata.uno)")
                .GET()
                .build();
        HttpResponse<String> resp = getHttpClient().send(req, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8));
        if (resp.statusCode() < 200 || resp.statusCode() >= 300) {
            throw new AgiToolException("Article fetch failed with HTTP " + resp.statusCode());
        }
        return FeedParser.extractReadableText(resp.body());
    }

    /**
     * Lists configured free-to-air live TV channels with optional country or category filter.
     *
     * @param filter Optional substring matching country, language, category, or name.
     * @return Matching live TV channels.
     */
    @AgiTool(value = "Lists curated and imported legal free-to-air live TV streams.", permission = ToolPermission.APPROVE_ALWAYS)
    public List<LiveTvChannel> listLiveTvChannels(
            @AgiToolParam(value = "Optional country, language, category, or name filter.", required = false) String filter) {
        String f = (filter == null || filter.isBlank()) ? null : filter.trim().toLowerCase(Locale.ROOT);
        List<LiveTvChannel> out = new ArrayList<>();
        for (LiveTvChannel ch : getStore().getChannels()) {
            if (f == null || (ch.getName() + " " + ch.getCountry() + " " + ch.getCategory() + " " + ch.getLanguage())
                    .toLowerCase(Locale.ROOT).contains(f)) {
                out.add(ch);
            }
        }
        return out;
    }

    /**
     * Adds or updates a legal free-to-air live TV stream descriptor.
     *
     * @param id Stable channel ID.
     * @param name Display name.
     * @param streamUrl HLS/DASH/HTTP stream URL.
     * @param country Country code.
     * @param language Language code.
     * @param category Stream category.
     * @param latitude Optional WGS-84 latitude.
     * @param longitude Optional WGS-84 longitude.
     * @return Stored channel descriptor.
     */
    @AgiTool(value = "Adds or updates a free-to-air live TV channel in the local catalog.", permission = ToolPermission.PROMPT)
    public LiveTvChannel addLiveTvChannel(
            @AgiToolParam(value = "Channel slug ID.", required = true) String id,
            @AgiToolParam(value = "Display name.", required = true) String name,
            @AgiToolParam(value = "HLS (.m3u8), DASH (.mpd), or HTTP stream URL.", required = true, rendererId = "uri") String streamUrl,
            @AgiToolParam(value = "Country code (e.g. GB, FR, DE, JP).", required = false) String country,
            @AgiToolParam(value = "Language code (e.g. en, fr, de, ja).", required = false) String language,
            @AgiToolParam(value = "Category (NEWS, CITY_CAM, SPACE, SPORTS).", required = false) String category,
            @AgiToolParam(value = "Optional WGS-84 latitude.", required = false) Double latitude,
            @AgiToolParam(value = "Optional WGS-84 longitude.", required = false) Double longitude) {
        LiveTvChannel ch = new LiveTvChannel(FeedParser.slugify(id), name.trim(), streamUrl.trim(),
                country != null ? country.trim().toUpperCase(Locale.ROOT) : "INT",
                language, category != null ? category.trim().toUpperCase(Locale.ROOT) : "NEWS",
                null, latitude, longitude, null);
        getStore().upsertChannel(ch);
        propertyChangeSupport.firePropertyChange("channels", null, ch);
        return ch;
    }

    /**
     * Imports free-to-air channels from an M3U playlist file or URL (e.g. {@code iptv-org/iptv}).
     *
     * @param pathOrUrl Local file path or HTTPS playlist URL.
     * @param defaultCountry Country fallback code.
     * @param maxChannels Maximum channels to import (default 30).
     * @return Import summary message.
     * @throws Exception On read/fetch failure.
     */
    @AgiTool(value = "Imports public free-to-air channels from a local or remote M3U playlist.", permission = ToolPermission.PROMPT)
    public String importM3uChannels(
            @AgiToolParam(value = "Local path or HTTPS URL of an M3U playlist.", required = true) String pathOrUrl,
            @AgiToolParam(value = "Fallback country code.", required = false) String defaultCountry,
            @AgiToolParam(value = "Maximum channels to import (default 30).", required = false) Integer maxChannels) throws Exception {
        String text;
        if (pathOrUrl.startsWith("http://") || pathOrUrl.startsWith("https://")) {
            HttpRequest req = HttpRequest.newBuilder(URI.create(pathOrUrl))
                    .timeout(Duration.ofSeconds(15))
                    .header("User-Agent", "AnahataASI-News/1.0 (+https://anahata.uno)")
                    .GET()
                    .build();
            HttpResponse<String> resp = getHttpClient().send(req, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8));
            if (resp.statusCode() < 200 || resp.statusCode() >= 300) {
                throw new AgiToolException("M3U fetch failed with HTTP " + resp.statusCode());
            }
            text = resp.body();
        } else {
            text = Files.readString(Path.of(pathOrUrl), StandardCharsets.UTF_8);
        }
        int limit = maxChannels != null ? Math.max(1, Math.min(maxChannels, 200)) : 30;
        List<LiveTvChannel> parsed = LiveTvCatalog.parseM3u(text,
                defaultCountry != null ? defaultCountry.trim().toUpperCase(Locale.ROOT) : "INT", limit);
        for (LiveTvChannel ch : parsed) {
            getStore().upsertChannel(ch);
        }
        propertyChangeSupport.firePropertyChange("channels", null, parsed.size());
        return "Imported " + parsed.size() + " live TV channels.";
    }

    /**
     * Marks a free-to-air channel as active so the Swing {@code LiveTvPipWindow} opens and streams it.
     *
     * @param channelId Channel ID or exact display name.
     * @return Confirmation string.
     */
    @AgiTool(value = "Selects a free-to-air live TV channel for playback in the floating Live TV PiP window.", permission = ToolPermission.PROMPT)
    public String watchLiveTv(
            @AgiToolParam(value = "Channel ID or name.", required = true) String channelId) {
        LiveTvChannel ch = getStore().findChannel(channelId);
        if (ch == null) {
            throw new AgiToolException("Live TV channel not found: " + channelId);
        }
        String old = this.activeChannelId;
        this.activeChannelId = ch.getId();
        propertyChangeSupport.firePropertyChange("activeChannelId", old, ch.getId());
        return "Live TV active channel set to: " + ch.getName() + " (" + ch.getStreamUrl() + ")";
    }

    /**
     * Stops any active live TV stream selection.
     *
     * @return Confirmation string.
     */
    @AgiTool(value = "Stops the currently active live TV playback.", permission = ToolPermission.APPROVE_ALWAYS)
    public String stopLiveTv() {
        String old = this.activeChannelId;
        this.activeChannelId = null;
        if (old != null) {
            propertyChangeSupport.firePropertyChange("activeChannelId", old, null);
        }
        return "Live TV stopped.";
    }

    /**
     * Captures a single PNG keyframe from a live TV stream via {@code ffmpeg}
     * and attaches it directly to the tool response for multimodal inspection.
     *
     * @param channelId Channel ID or name.
     * @return Summary containing the captured temporary file path.
     * @throws Exception If {@code ffmpeg} fails or is unavailable.
     */
    @AgiTool(value = "Captures a single PNG frame from an FTA live TV stream using ffmpeg and attaches it to chat.", permission = ToolPermission.APPROVE_ALWAYS)
    public String captureTvFrame(
            @AgiToolParam(value = "Channel ID or name.", required = true) String channelId) throws Exception {
        LiveTvChannel ch = getStore().findChannel(channelId);
        if (ch == null) {
            throw new AgiToolException("Live TV channel not found: " + channelId);
        }
        Path snapshotsDir = getStore().getBaseDir().resolve("snapshots");
        Files.createDirectories(snapshotsDir);
        Path snapshot = snapshotsDir.resolve("tv-" + ch.getId() + "-" + System.currentTimeMillis() + ".png");
        ProcessBuilder pb = new ProcessBuilder("ffmpeg", "-y", "-loglevel", "error",
                "-i", ch.getStreamUrl(), "-frames:v", "1", snapshot.toString());
        Process proc = pb.start();
        boolean done = proc.waitFor(15, TimeUnit.SECONDS);
        if (!done) {
            proc.destroyForcibly();
            throw new AgiToolException("ffmpeg snapshot timed out after 15s for " + ch.getName());
        }
        if (proc.exitValue() != 0 || !Files.exists(snapshot) || Files.size(snapshot) == 0) {
            throw new AgiToolException("ffmpeg failed to capture frame for " + ch.getName());
        }
        byte[] png = Files.readAllBytes(snapshot);
        addAttachment(png, "image/png", snapshot, null, null);
        return "Captured frame from " + ch.getName() + " (" + png.length + " bytes) -> " + snapshot;
    }

    // =========================================================================
    // 4. Shared Helpers for Swing UI & Downstream Consumers
    // =========================================================================
    /**
     * Returns the container-scoped SSD-backed {@link NewsFeedStore}, shared
     * safely across all AGI sessions within the same ASI container while
     * remaining completely isolated across multiple containers in the same JVM.
     *
     * @return Active container-scoped news feed store.
     */
    public synchronized NewsFeedStore getStore() {
        if (store == null) {
            store = (NewsFeedStore) getAsiContainerMap().computeIfAbsent("newsFeedStore", k -> {
                try {
                    return new NewsFeedStore(getAsiContainer().getContainerRootSubdirectory("news"));
                } catch (IOException e) {
                    throw new UncheckedIOException("Failed to initialize News cache directory", e);
                }
            });
        }
        return store;
    }

    /**
     * Runs a synchronous refresh and notifies Swing listeners before and after
     * completion.
     *
     * @param category Optional category filter.
     * @param force Bypass conditional headers when true.
     * @return Audit records generated.
     */
    public List<CacheAuditRecord> runRefreshSync(String category, boolean force) {
        if (refreshing == null) {
            refreshing = new AtomicBoolean(false);
        }
        if (!refreshing.compareAndSet(false, true)) {
            return List.of();
        }
        propertyChangeSupport.firePropertyChange("refreshing", false, true);
        try {
            List<CacheAuditRecord> audit = getStore().refresh(getHttpClient(), category, force);
            propertyChangeSupport.firePropertyChange("items", null, getStore().getItems().size());
            propertyChangeSupport.firePropertyChange("audit", null, audit);
            return audit;
        } finally {
            refreshing.set(false);
            propertyChangeSupport.firePropertyChange("refreshing", true, false);
        }
    }

    /**
     * Toggles a single feed's enabled state and persists the updated manifest.
     *
     * @param feedId Feed slug ID.
     * @param enabled Desired enabled flag.
     */
    public void setFeedEnabled(String feedId, boolean enabled) {
        for (NewsFeed feed : getStore().getFeeds()) {
            if (feed.getId().equalsIgnoreCase(feedId)) {
                feed.setEnabled(enabled);
                getStore().saveFeeds();
                propertyChangeSupport.firePropertyChange("feeds", null, feedId);
                return;
            }
        }
    }

    /**
     * Lazily constructs the transient JDK HTTP client with normal redirect following.
     *
     * @return Shared {@link HttpClient}.
     */
    private synchronized HttpClient getHttpClient() {
        if (httpClient == null) {
            httpClient = HttpClient.newBuilder()
                    .followRedirects(HttpClient.Redirect.NORMAL)
                    .connectTimeout(Duration.ofSeconds(10))
                    .build();
        }
        return httpClient;
    }

    /**
     * Starts the periodic daemon refresh scheduler if not already active.
     */
    private synchronized void startScheduler() {
        stopScheduler();
        scheduler = Executors.newSingleThreadScheduledExecutor(r -> {
            Thread t = new Thread(r, "anahata-news-poller");
            t.setDaemon(true);
            return t;
        });
        long period = Math.max(60, refreshIntervalSeconds);
        scheduler.scheduleAtFixedRate(() -> {
            try {
                runRefreshSync(null, false);
            } catch (Exception e) {
                log.warn("Scheduled news refresh failed: {}", e.getMessage());
            }
        }, 5, period, TimeUnit.SECONDS);
    }

    /**
     * Stops the periodic daemon refresh scheduler cleanly.
     */
    private synchronized void stopScheduler() {
        if (scheduler != null) {
            scheduler.shutdownNow();
            scheduler = null;
        }
    }
}
