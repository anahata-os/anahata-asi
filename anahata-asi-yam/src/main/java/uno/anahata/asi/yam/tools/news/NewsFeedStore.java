/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import com.fasterxml.jackson.core.type.TypeReference;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.SerializationFeature;
import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.Callable;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;

/**
 * Container-scoped SSD-backed cache, conditional HTTP (ETag /
 * If-Modified-Since) fetcher, deduplicator, and audit store for the
 * {@link News} toolkit.
 */
@Slf4j
public class NewsFeedStore {

    /** Maximum number of cached news items persisted on disk. */
    private static final int MAX_CACHED_ITEMS = 600;

    /** Maximum number of HTTP audit records kept in rolling memory/disk history. */
    private static final int MAX_AUDIT_RECORDS = 150;

    /** Pretty-printing Jackson mapper for human-readable SSD cache JSON files. */
    private static final ObjectMapper MAPPER = new ObjectMapper().enable(SerializationFeature.INDENT_OUTPUT);

    /** Root cache directory on local disk. */
    @Getter
    private final Path baseDir;

    /** Configured feed subscriptions. */
    @Getter
    private final CopyOnWriteArrayList<NewsFeed> feeds = new CopyOnWriteArrayList<>();

    /** Deduplicated, recency-sorted cached items. */
    @Getter
    private final CopyOnWriteArrayList<NewsItem> items = new CopyOnWriteArrayList<>();

    /** Configured free-to-air live TV channels. */
    @Getter
    private final CopyOnWriteArrayList<LiveTvChannel> channels = new CopyOnWriteArrayList<>();

    /** Rolling HTTP ingestion audit history. */
    @Getter
    private final CopyOnWriteArrayList<CacheAuditRecord> auditLog = new CopyOnWriteArrayList<>();


    /**
     * Constructs a store rooted at a custom directory (useful for isolated tests).
     *
     * @param baseDir Target persistence directory.
     */
    public NewsFeedStore(Path baseDir) {
        this.baseDir = baseDir;
        loadFromDisk();
    }

    /**
     * Loads persisted feeds, cached items, TV channels, and audit records, seeding verified
     * defaults when the cache directory is initialized for the first time.
     */
    public synchronized void loadFromDisk() {
        try {
            Files.createDirectories(baseDir);
            List<NewsFeed> loadedFeeds = readJson(baseDir.resolve("feeds.json"), new TypeReference<>() {});
            feeds.clear();
            feeds.addAll(loadedFeeds != null && !loadedFeeds.isEmpty() ? loadedFeeds : defaultFeeds());

            List<NewsItem> loadedItems = readJson(baseDir.resolve("items.json"), new TypeReference<>() {});
            items.clear();
            if (loadedItems != null) {
                items.addAll(loadedItems);
            }

            List<LiveTvChannel> loadedChannels = readJson(baseDir.resolve("tv_channels.json"), new TypeReference<>() {});
            channels.clear();
            channels.addAll(loadedChannels != null && !loadedChannels.isEmpty() ? loadedChannels : LiveTvCatalog.defaults());

            List<CacheAuditRecord> loadedAudit = readJson(baseDir.resolve("audit.json"), new TypeReference<>() {});
            auditLog.clear();
            if (loadedAudit != null) {
                auditLog.addAll(loadedAudit);
            }

            if (loadedFeeds == null || loadedFeeds.isEmpty()) {
                saveFeeds();
            }
            if (loadedChannels == null || loadedChannels.isEmpty()) {
                saveChannels();
            }
        } catch (IOException e) {
            log.warn("Failed initializing NewsFeedStore at {}: {}", baseDir, e.getMessage());
            if (feeds.isEmpty()) {
                feeds.addAll(defaultFeeds());
            }
            if (channels.isEmpty()) {
                channels.addAll(LiveTvCatalog.defaults());
            }
        }
    }

    /**
     * Returns clean, neutral international default feeds spanning global news,
     * Java/AI engineering, cybersecurity, space science, and a UTC weather
     * reference station.
     *
     * @return Seeded default feed list.
     */
    public static List<NewsFeed> defaultFeeds() {
        List<NewsFeed> list = new ArrayList<>();
        list.add(new NewsFeed("bbc-world", "BBC World News",
                "https://feeds.bbci.co.uk/news/world/rss.xml", "WORLD", NewsFeed.FeedType.RSS_ATOM, true, 1800));
        list.add(new NewsFeed("dw-top", "DW Top Stories",
                "https://rss.dw.com/xml/rss-en-top", "WORLD", NewsFeed.FeedType.RSS_ATOM, true, 1800));
        list.add(new NewsFeed("aljazeera-all", "Al Jazeera English",
                "https://www.aljazeera.com/xml/rss/all.xml", "WORLD", NewsFeed.FeedType.RSS_ATOM, true, 1800));
        list.add(new NewsFeed("inside-java", "Inside Java",
                "https://inside.java/feed.xml", "JAVA_AI", NewsFeed.FeedType.RSS_ATOM, true, 3600));
        list.add(new NewsFeed("hn-frontpage", "Hacker News",
                "https://hnrss.org/frontpage", "JAVA_AI", NewsFeed.FeedType.RSS_ATOM, true, 1800));
        list.add(new NewsFeed("arxiv-ai", "arXiv cs.AI",
                "https://rss.arxiv.org/rss/cs.AI", "JAVA_AI", NewsFeed.FeedType.RSS_ATOM, true, 3600));
        list.add(new NewsFeed("cisa-advisories", "CISA Cybersecurity Advisories",
                "https://www.cisa.gov/cybersecurity-advisories/all.xml", "SECURITY", NewsFeed.FeedType.RSS_ATOM, true, 3600));
        list.add(new NewsFeed("nasa-breaking", "NASA Breaking News",
                "https://www.nasa.gov/rss/dyn/breaking_news.rss", "SCIENCE", NewsFeed.FeedType.RSS_ATOM, true, 3600));

        NewsFeed utcWeather = new NewsFeed("meteo-greenwich", "Open-Meteo Greenwich (UTC)",
                "https://api.open-meteo.com/v1/forecast?latitude=51.4779&longitude=-0.0015&current=temperature_2m,apparent_temperature,relative_humidity_2m,precipitation,weather_code,wind_speed_10m,wind_gusts_10m,pressure_msl&timezone=UTC",
                "WEATHER", NewsFeed.FeedType.OPEN_METEO, true, 3600);
        utcWeather.setLatitude(51.4779);
        utcWeather.setLongitude(-0.0015);
        utcWeather.setLocationName("Greenwich, UTC");
        list.add(utcWeather);
        return list;
    }

    /**
     * Refreshes all enabled feeds matching an optional category filter using
     * conditional HTTP headers.
     *
     * @param client JDK HTTP client.
     * @param categoryFilter Optional category filter ({@code null} or blank
     * refreshes all enabled).
     * @param force Bypass {@code ETag} / {@code If-Modified-Since} headers when
     * true.
     * @return Audit records generated by this refresh pass.
     */
    public List<CacheAuditRecord> refresh(HttpClient client, String categoryFilter, boolean force) {
        String normCat = (categoryFilter == null || categoryFilter.isBlank()) ? null : categoryFilter.trim().toUpperCase(Locale.ROOT);
        List<NewsFeed> targets = new ArrayList<>();
        for (NewsFeed feed : feeds) {
            if (!feed.isEnabled()) {
                continue;
            }
            if (normCat != null && !normCat.equalsIgnoreCase(feed.getCategory())) {
                continue;
            }
            targets.add(feed);
        }

        List<CacheAuditRecord> results = new ArrayList<>(targets.size());
        List<NewsItem> newlyParsed = Collections.synchronizedList(new ArrayList<>());

        if (!targets.isEmpty()) {
            try (ExecutorService exec = Executors.newVirtualThreadPerTaskExecutor()) {
                List<Callable<CacheAuditRecord>> tasks = new ArrayList<>(targets.size());
                for (NewsFeed feed : targets) {
                    tasks.add(() -> fetchSingleFeed(client, feed, force, newlyParsed));
                }
                List<Future<CacheAuditRecord>> futures = exec.invokeAll(tasks);
                for (Future<CacheAuditRecord> future : futures) {
                    CacheAuditRecord rec = future.get();
                    results.add(rec);
                    auditLog.add(0, rec);
                }
            } catch (Exception e) {
                log.warn("Parallel news feed refresh encountered an error: {}", e.getMessage());
            }
        }

        while (auditLog.size() > MAX_AUDIT_RECORDS) {
            auditLog.remove(auditLog.size() - 1);
        }
        if (!newlyParsed.isEmpty()) {
            mergeItems(newlyParsed);
            saveItems();
        }
        saveFeeds();
        saveAudit();
        return results;
    }

    /**
     * Fetches one feed conditionally, updating telemetry fields and appending parsed items.
     *
     * @param client JDK HTTP client.
     * @param feed Target feed.
     * @param force Skip conditional headers when true.
     * @param sink Destination list for newly parsed items.
     * @return Resulting audit entry.
     */
    private CacheAuditRecord fetchSingleFeed(HttpClient client, NewsFeed feed, boolean force, List<NewsItem> sink) {
        long startNs = System.nanoTime();
        long nowMs = System.currentTimeMillis();
        try {
            HttpRequest.Builder reqBuilder = HttpRequest.newBuilder(URI.create(feed.getUrl()))
                    .timeout(Duration.ofSeconds(15))
                    .header("User-Agent", "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36 AnahataASI-News/1.0")
                    .header("Accept", "application/rss+xml, application/atom+xml, application/xml, application/json, text/xml, */*")
                    .GET();
            if (!force && feed.getEtag() != null && !feed.getEtag().isBlank()) {
                reqBuilder.header("If-None-Match", feed.getEtag());
            }
            if (!force && feed.getLastModifiedHeader() != null && !feed.getLastModifiedHeader().isBlank()) {
                reqBuilder.header("If-Modified-Since", feed.getLastModifiedHeader());
            }

            HttpResponse<byte[]> resp = client.send(reqBuilder.build(), HttpResponse.BodyHandlers.ofByteArray());
            long latencyMs = (System.nanoTime() - startNs) / 1_000_000L;
            int status = resp.statusCode();
            byte[] body = resp.body() != null ? resp.body() : new byte[0];

            feed.setLastFetchedAtEpochMs(nowMs);
            feed.setLastHttpStatus(status);
            feed.setLastLatencyMs(latencyMs);

            if (status == 304) {
                feed.setLastError(null);
                return new CacheAuditRecord(feed.getId(), feed.getUrl(), 304, 0, latencyMs,
                        feed.getLastItemCount(), nowMs, true, null);
            }
            if (status < 200 || status >= 300 || body.length == 0) {
                String err = status == 202 || body.length == 0
                        ? "Empty body (HTTP " + status + ")"
                        : "HTTP " + status;
                feed.setLastBytes(body.length);
                feed.setLastError(err);
                return new CacheAuditRecord(feed.getId(), feed.getUrl(), status, body.length,
                        latencyMs, 0, nowMs, false, err);
            }

            resp.headers().firstValue("etag").ifPresent(feed::setEtag);
            resp.headers().firstValue("last-modified").ifPresent(feed::setLastModifiedHeader);

            List<NewsItem> parsed = FeedParser.parse(feed, body);
            feed.setLastBytes(body.length);
            feed.setLastItemCount(parsed.size());
            feed.setLastError(null);
            sink.addAll(parsed);

            return new CacheAuditRecord(feed.getId(), feed.getUrl(), status, body.length,
                    latencyMs, parsed.size(), nowMs, true, null);
        } catch (Exception e) {
            long latencyMs = (System.nanoTime() - startNs) / 1_000_000L;
            String err = e.getClass().getSimpleName() + ": " + e.getMessage();
            feed.setLastFetchedAtEpochMs(nowMs);
            feed.setLastHttpStatus(0);
            feed.setLastLatencyMs(latencyMs);
            feed.setLastError(err);
            return new CacheAuditRecord(feed.getId(), feed.getUrl(), 0, 0, latencyMs, 0, nowMs, false, err);
        }
    }

    /**
     * Merges incoming items into the cache deduplicating by canonical SHA-256 ID and normalized title.
     *
     * @param incoming Newly fetched items.
     */
    public synchronized void mergeItems(List<NewsItem> incoming) {
        Map<String, NewsItem> byId = new LinkedHashMap<>();
        Set<String> seenTitles = new LinkedHashSet<>();

        for (NewsItem item : incoming) {
            String titleKey = normalizeTitleKey(item.getTitle());
            if (!byId.containsKey(item.getId()) && (titleKey.isEmpty() || seenTitles.add(titleKey))) {
                byId.put(item.getId(), item);
            }
        }
        for (NewsItem existing : items) {
            String titleKey = normalizeTitleKey(existing.getTitle());
            if (!byId.containsKey(existing.getId()) && (titleKey.isEmpty() || seenTitles.add(titleKey))) {
                byId.put(existing.getId(), existing);
            }
        }

        List<NewsItem> merged = new ArrayList<>(byId.values());
        merged.sort(Comparator.comparingLong(NewsItem::getPublishedAtEpochMs).reversed());
        if (merged.size() > MAX_CACHED_ITEMS) {
            merged = new ArrayList<>(merged.subList(0, MAX_CACHED_ITEMS));
        }
        items.clear();
        items.addAll(merged);
    }

    /**
     * Filters cached items by optional category, substring query, recency window, and limit.
     *
     * @param category Optional category match.
     * @param query Optional case-insensitive text query across title, summary, and source.
     * @param maxItems Maximum items to return.
     * @param sinceHours Optional lookback horizon in hours ({@code <= 0} disables time filter).
     * @return Matching items sorted newest first.
     */
    public List<NewsItem> queryItems(String category, String query, int maxItems, int sinceHours) {
        String cat = (category == null || category.isBlank()) ? null : category.trim();
        String q = (query == null || query.isBlank()) ? null : query.trim().toLowerCase(Locale.ROOT);
        long cutoff = sinceHours > 0 ? System.currentTimeMillis() - sinceHours * 3_600_000L : 0L;
        int limit = Math.max(1, Math.min(maxItems, 200));

        List<NewsItem> out = new ArrayList<>();
        for (NewsItem item : items) {
            if (cat != null && !cat.equalsIgnoreCase(item.getCategory())) {
                continue;
            }
            if (cutoff > 0L && item.getPublishedAtEpochMs() < cutoff) {
                continue;
            }
            if (q != null) {
                String hay = (item.getTitle() + " " + item.getSummary() + " " + item.getSourceName()).toLowerCase(Locale.ROOT);
                if (!hay.contains(q)) {
                    continue;
                }
            }
            out.add(item);
            if (out.size() >= limit) {
                break;
            }
        }
        return out;
    }

    /**
     * Returns all cached items that carry valid WGS-84 spatial coordinates for {@code anahata-universe}.
     *
     * @return Geo-tagged news and weather items.
     */
    public List<NewsItem> getGeoTaggedItems() {
        List<NewsItem> geo = new ArrayList<>();
        for (NewsItem item : items) {
            if (item.getLatitude() != null && item.getLongitude() != null) {
                geo.add(item);
            }
        }
        return geo;
    }

    /**
     * Adds or replaces a feed subscription by ID and persists the updated manifest.
     *
     * @param feed Feed definition to store.
     */
    public synchronized void upsertFeed(NewsFeed feed) {
        feeds.removeIf(existing -> existing.getId().equalsIgnoreCase(feed.getId())
                || existing.getUrl().equalsIgnoreCase(feed.getUrl()));
        feeds.add(feed);
        saveFeeds();
    }

    /**
     * Removes a feed subscription by ID.
     *
     * @param feedId Feed slug ID.
     * @return True if a feed was removed.
     */
    public synchronized boolean removeFeed(String feedId) {
        boolean removed = feeds.removeIf(existing -> existing.getId().equalsIgnoreCase(feedId));
        if (removed) {
            saveFeeds();
        }
        return removed;
    }

    /**
     * Adds or replaces a live TV channel by ID and persists the catalog.
     *
     * @param channel Channel descriptor to store.
     */
    public synchronized void upsertChannel(LiveTvChannel channel) {
        channels.removeIf(existing -> existing.getId().equalsIgnoreCase(channel.getId()));
        channels.add(channel);
        saveChannels();
    }

    /**
     * Finds a live TV channel by ID or display name.
     *
     * @param idOrName Lookup key.
     * @return Matching channel or {@code null}.
     */
    public LiveTvChannel findChannel(String idOrName) {
        if (idOrName == null || idOrName.isBlank()) {
            return null;
        }
        for (LiveTvChannel ch : channels) {
            if (ch.getId().equalsIgnoreCase(idOrName) || ch.getName().equalsIgnoreCase(idOrName)) {
                return ch;
            }
        }
        return null;
    }

    /**
     * Persists feed definitions atomically to disk.
     */
    public synchronized void saveFeeds() {
        writeJsonAtomic(baseDir.resolve("feeds.json"), new ArrayList<>(feeds));
    }

    /**
     * Persists cached news items atomically to disk.
     */
    public synchronized void saveItems() {
        writeJsonAtomic(baseDir.resolve("items.json"), new ArrayList<>(items));
    }

    /**
     * Persists live TV channel metadata atomically to disk.
     */
    public synchronized void saveChannels() {
        writeJsonAtomic(baseDir.resolve("tv_channels.json"), new ArrayList<>(channels));
    }

    /**
     * Persists HTTP ingestion audit records atomically to disk.
     */
    public synchronized void saveAudit() {
        writeJsonAtomic(baseDir.resolve("audit.json"), new ArrayList<>(auditLog));
    }

    /**
     * Normalizes a headline for cross-feed title deduplication.
     *
     * @param title Raw headline text.
     * @return Lowercase alphanumeric fingerprint.
     */
    private static String normalizeTitleKey(String title) {
        if (title == null) {
            return "";
        }
        return title.toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9]+", " ").trim();
    }

    /**
     * Deserializes JSON from disk if present.
     *
     * @param path Source file path.
     * @param type Target generic type reference.
     * @param <T> Return type.
     * @return Parsed object or {@code null} when absent or invalid.
     */
    private <T> T readJson(Path path, TypeReference<T> type) {
        if (!Files.exists(path)) {
            return null;
        }
        try {
            return MAPPER.readValue(Files.readAllBytes(path), type);
        } catch (Exception e) {
            log.warn("Could not read {}: {}", path, e.getMessage());
            return null;
        }
    }

    /**
     * Atomically writes JSON to disk using a sibling temporary file.
     *
     * @param target Destination path.
     * @param value Value to serialize.
     */
    private void writeJsonAtomic(Path target, Object value) {
        Path tmp = null;
        try {
            Files.createDirectories(target.getParent());
            tmp = Files.createTempFile(target.getParent(), target.getFileName().toString() + ".", ".tmp");
            byte[] bytes = MAPPER.writeValueAsBytes(value);
            Files.write(tmp, bytes);
            try {
                Files.move(tmp, target, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
            } catch (IOException atomicEx) {
                log.debug("Atomic move unavailable for {} ({}); falling back to standard replace move", target, atomicEx.getMessage());
                Files.move(tmp, target, StandardCopyOption.REPLACE_EXISTING);
            }
            tmp = null;
        } catch (IOException e) {
            log.warn("Failed writing {}: {}", target, e.getMessage());
        } finally {
            if (tmp != null) {
                try {
                    Files.deleteIfExists(tmp);
                } catch (IOException cleanupEx) {
                    log.debug("Failed deleting temp file {}: {}", tmp, cleanupEx.getMessage());
                }
            }
        }
    }
}
