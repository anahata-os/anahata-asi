/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
# ASI News Toolkit & `anahata-universe` Alignment Plan (`anahata-asi-yam` + `anahata-asi-swing`)

> **Status:** Planned (implement right after committing the current `v1.6.4` batch).  
> **Target Modules:** `anahata-asi-yam` (`uno.anahata.asi.yam.tools.news`) + `anahata-asi-swing` (`uno.anahata.asi.swing.toolkit.news`)  
> **Downstream Consumers:** AGI Prompt Context (`ContextProvider`), `anahata-universe` / `anahata-earth` (spatial data sources & live city/TV feeds), and `anahata-asi-tv` (automated daily/sports/news broadcasts).

---

## 1. Architectural Vision: Pure-Java Open Cyber News Engine (Zero Paid Keys)

Instead of paying for rate-limited commercial news aggregators (which mostly repackage RSS with 24-hour lag), **`News`** taps all five open layers of the modern cyber news ecosystem directly using only JDK `HttpClient`, `javax.xml.parsers`, `Jackson`, `Jsoup`, and existing `JavaFX MediaPlayer` (zero new heavy Maven dependencies):

| Layer | Protocols & Free Upstream Sources | Refresh / Latency | Key Capabilities |
|---|---|---|---|
| **1. Syndication Backbone** | RSS 2.0, Atom 1.0, JSON Feed, OPML packs, Google News RSS (`news.google.com/rss/search`), YouTube Channel Atom (`feeds/videos.xml?channel_id=...`), Reddit `.rss`, Inside.java, Hacker News, arXiv, CISA/CERT-EU, BBC/DW/Al Jazeera/NASA | 1–15 min (`ETag` + `If-Modified-Since`) | Structured editorial feeds with conditional HTTP 304 caching and canonical URL + normalized title deduplication |
| **2. Global Event Firehoses** | **GDELT v2 DOC / GEO / TV API**, Open-Meteo weather, USGS Earthquakes, NASA FIRMS, Wikimedia EventStreams (SSE) | 5 sec – 15 min | Geo-tagged global events (`lat`, `lon`, `tone`, `country`) and searchable 24/7 cable TV closed-caption transcripts (CNN, BBC, Fox, Al Jazeera, etc.) |
| **3. Fast Micro-Wires & Odds** | Bluesky Jetstream (public WebSocket JSON), Mastodon RSS/SSE, Polymarket / Kalshi public JSON odds | Seconds | Earliest breaking-news signal + probability calibration to cut through clickbait |
| **4. Reader Extraction** | Pure-Java Jsoup article readability extractor | On demand | Clean plain-text article body without ads/chrome (or falls back gracefully when paywalled) |
| **5. Live 24/7 FTA TV & City Streams** | Public HLS (`.m3u8`) & DASH (`.mpd`) streams + `iptv-org/iptv` curated free-to-air news playlists (France 24 EN, DW, Euronews, Al Jazeera, NHK World, NASA TV, London / global public live streams) | Real-time | Native **JavaFX `MediaPlayer`** playback inside a floating PiP / Swing window + optional WebVTT/CEA-608 caption reader and FFmpeg keyframe/chyron capture for multimodal AI turns |

---

## 2. Core Domain Model (`uno.anahata.asi.yam.tools.news`)

All domain records are clean, immutable, Kryo-friendly, and **universe-ready** (carrying optional spatial coordinates and source metadata so `anahata-universe` can adapt to them directly without duplicating parsers):

1. **`NewsFeed`** (persisted config entity):
   - `id`, `name`, `url`, `category` (e.g., `WORLD`, `JAVA_AI`, `SECURITY`, `SCIENCE`, `FINANCE`, `WEATHER`), `feedType` (`RSS_ATOM`, `JSON_FEED`, `GOOGLE_NEWS`, `GDELT`, `OPEN_METEO`), `enabled`, `pollIntervalSeconds`, `etag`, `lastModifiedHeader`, `lastFetchedAt`, `lastError`.
2. **`NewsItem`** (immutable record — single source of truth across AGI, Universe, and TV):
   - `id` (SHA-256 of canonical link), `title`, `summary`, `url`, `sourceName`, `feedId`, `category`, `publishedAt` (`Instant`), `language`, `imageUrl`, optional **`Double latitude`**, **`Double longitude`**, **`String locationName`**, **`Double tone`** (GDELT sentiment), `tags`.
3. **`LiveTvChannel`** (persisted config entity):
   - `id`, `name`, `streamUrl` (`.m3u8` / `.mpd` / RTSP / HTTP), `country`, `language`, `category` (`NEWS`, `CITY_CAM`, `SPACE`, `SPORTS`), `logoUrl`, optional **`Double latitude`**, **`Double longitude`**, `captionUrl` (WebVTT if separate).
4. **`NewsFeedStore` & `FeedFetcher`** (container-scoped SSD cache under `getAsiContainer().getContainerRootSubdirectory("news")`):
   - Conditional HTTP (`ETag` / `If-Modified-Since`), JSON cache manifest, deduplication, and non-blocking background polling daemon (stopped cleanly in `News.shutdown()`).

---

## 3. `News` Toolkit (`AnahataToolkit` + `ContextProvider`)

- **Ambient `ContextProvider` (`populateMessage`):**
  - Injects a compact, configurable **Live News Digest** (top `maxDigestItems`, default 15–20, filtered by enabled categories + optional breaking-news pin) with zero blocking network I/O on the turn thread (reads strictly from the warm background cache; includes staleness age & per-feed health).
  - Supports child `ContextProvider`s or category toggles so users can mute noisy feeds per session.
- **Discrete `@AgiTool` Methods:**
  - `getHeadlines(category, query, maxItems, sinceHours)` — instant filtered query across cached items.
  - `refreshFeeds(category)` — triggers immediate conditional refresh.
  - `addFeed(name, url, category, pollIntervalSeconds)` / `removeFeed(feedId)` / `importOpml(opmlPathOrUrl)` — manages subscriptions (ships with neutral international defaults: BBC World, DW, Al Jazeera, Inside Java, Hacker News, arXiv cs.AI, CISA, NASA, UTC weather).
  - `searchGoogleNews(query, language, country, maxItems)` — one-shot Google News RSS search for breaking topics.
  - `searchGdelt(query, timespan, mode, maxItems)` — queries GDELT v2 DOC / GEO / **TV closed-caption transcripts**.
  - `readArticle(url)` — clean Jsoup text extraction.
  - `listLiveTvChannels(countryOrCategory)` / `addLiveTvChannel(...)` / `watchLiveTv(channelId)` / `stopLiveTv()` / `captureTvFrame(channelId)` — manages and plays 24/7 FTA HLS news & city streams via JavaFX + optional keyframe snapshot for multimodal analysis.

---

## 4. `NewsUI` (`uno.anahata.asi.swing.toolkit.news`)

Follows the exact same agnostic `ToolkitUI<News>` pattern as `RadioUI`, `ScreensUI`, and `WebcamUI` (registered in `AbstractSwingAsiContainer`):
- **`NewsIcon`** (`AbstractAnahataIcon`): crisp vector newspaper / live-antenna icon with active breaking/streaming badge for `ToolbarPanel`, `ContextPanel`, and standalone frames.
- **`NewsPanel`**:
  - **Headlines Tab**: searchable, category-filtered `JXTable` with source badge, relative time, clickable browser open, and *"Load Article into Context"* action.
  - **Feeds & OPML Tab**: add/remove/toggle feeds, set poll interval & digest limit, import OPML, view `ETag`/HTTP status/latency audit.
  - **Live TV Tab**: channel list (France 24 EN, DW, Euronews, Al Jazeera, NHK World, NASA TV, London live streams) with embedded **JavaFX `MediaPlayer`** / floating always-on-top PiP window (mirroring `WebcamPipWindow`) and *"Snapshot to Chat"* button.

---

## 5. Alignment & Adaptation Plan with `anahata-universe` & `anahata-asi-tv`

### How `anahata-universe` Currently Structures Data Sources
From our inspection of `/home/pablo/NetBeansProjects/anahata-universe`:
- `anahata-universe-core` stays **100% planet- and domain-agnostic** (`SpatialEntity`, `BodyLayer`, `HoverCardBuilder`, `CatalogManifest`, `CelestialCatalogIngestionProvider`).
- Concrete data sources in `anahata-universe-solar` (`CelesTrakDataSource`, `CelesTrakSatcatDataSource`, `CneosFireballDataSource`) follow a clean local-SSD-cached async fetch + audit log pattern (`~/.anahata/universe/cache/...`, HTTP status, byte size, latency, record count, `🟢 Fresh` / `🔴 Error` status in `DataCatalogConsole`).
- Downstream Earth/city layers (`anahata-earth`, `tasks.md §7.2 Global Optical Webcams & Traffic CCTV`, London live TVs / traffic cams) need **zero duplicated RSS/GDELT/HLS parsing**.

### Clean Adaptation Strategy (`anahata-universe` adapts to `anahata-asi-yam` `News`)
1. **`News` owns all ingestion, caching, ETag/304 polling, deduplication, GDELT geo-coding, and HLS channel catalogs** in `anahata-asi-yam` (which `anahata-universe` / `anahata-earth` can depend on as a clean library, or consume via a shared `NewsFeedStore` facade).
2. **`NewsItem` & `LiveTvChannel` carry native WGS-84 spatial fields** (`Double latitude`, `Double longitude`, `String locationName`, `Double tone`) plus `CacheAuditRecord` telemetry (`url`, `httpStatus`, `bytes`, `latencyMs`, `recordCount`, `fresh`) so `anahata-universe`'s `DataCatalogConsole` can display news & live TV data sources right alongside `CelesTrakDataSource` and `CneosFireballDataSource` with identical `🟢/🔴` health badges!
3. **Adapter layer in `anahata-earth` / `anahata-universe`:**
   - `NewsSpatialLayer` wraps `NewsFeedStore.getGeoTaggedItems()` → emits `SpatialEntity` pins (`category = "NEWS"`) onto the 3D Earth globe, pulsing by recency and colored by GDELT tone.
   - `LiveTvCameraLayer` wraps `LiveTvChannel` (including curated London live TVs & public city/traffic cams) → renders clickable 3D ground markers (`category = "LIVE_TV"` / `"WEBCAM"`) whose `HoverCardBuilder` previews the live HLS snapshot / stream!
4. **`anahata-asi-tv` alignment:**
   - Replaces ad-hoc RSS/ESPN/Open-Meteo scraping in individual video modules (like `AnahataRadar.java` and `VaticiniosIngest.java`) by querying `News` / `NewsFeedStore` directly for verified, cached, deduplicated headlines and weather.

---

## 6. Execution Sequence
1. Finish & commit the current `v1.6.4` batch (`Live Models`, `IdeHandle` ACID cache, `AsiContainerUpgrade`, `ProviderLedStripPanel` + `ContextProviderUiRegistry`, `CwGcPanel`, `Webcam` auto-rehook, EDT freeze fixes).
2. Implement `uno.anahata.asi.yam.tools.news` (`News`, `NewsFeed`, `NewsItem`, `LiveTvChannel`, `NewsFeedStore`, `FeedParser`, `GdeltClient`, `LiveTvCatalog`) in `anahata-asi-yam`.
3. Implement `NewsIcon`, `NewsPanel`, `LiveTvPipWindow`, and `NewsUI` in `anahata-asi-swing` and register in `AbstractSwingAsiContainer` + `NetBeansAgiConfig` / `AsiDesktopAgiConfig` / `IntellijAgiConfig`.
4. Adapt `anahata-universe` / `anahata-earth` and `AnahataRadar` to consume `News` as the single source of truth.
