/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
# Anahata ASI Yam (`anahata-asi-yam`)

> [!IMPORTANT]
> This file is an extension of the `anahata.md` in the parent project. Always keep the root `anahata.md` in context as it contains the master Coding Principles and Javadoc Standards.

Yet Another Module for experimental and multimodal tools (Chrome automation, Audio processing, News, Radio, YouTube, Gmail, etc).

## Module Governance & Architectural Standards
1. **Strict Review Stewardship**: All changes and commits to `anahata-asi-yam` must meet full ASI-grade core standards (`anahata.md`) and be reviewed directly in the main engineering session before committing. Sub-AGIs working on downstream media/universe projects must never modify or commit to `anahata-asi-yam`.
2. **Zero Hardcoded Filesystem Paths (Multi-Container Safety)**: Never hardcode `~/.anahata/...` paths inside toolkits or stores. Always resolve persistence directories through `getAsiContainer().getContainerRootSubdirectory("<subdir>")` (and share container-scoped stores via `getAsiContainerMap()`) so multiple `AbstractAsiContainer` instances can coexist cleanly inside a single JVM.
3. **Neutral International Defaults (Strict Anonymity)**: Never ship personal, regional, local-city, or single-country default feeds, weather stations, TV channels, or locale presets in public open-source code. Default catalogs (`NewsFeedStore`, `LiveTvCatalog`, `Radio`) must use clean, neutral international English sources and UTC/global reference stations.

## Pending Roadmap — YouTube Toolkit (`YouTube.java`)

### Actual Google Cloud Quota Breakdown (Verified 2026-12-31)
- `Video Uploads per day`: **100** (NOT limited to 6/day by a 1,600-unit charge on `Queries per day` — 6 uploads used `6%` / 6 of 100!)
- `Queries per day`: **10,000** (6 uploads + thumbnails + playlists + telemetry used `3,228` / `32.28%`)
- `Search Queries per day`: **100** (separate dedicated bucket for `youtube.search.list`)
- `Video Batch Get Stats Queries per day`: **10,000**
- `Video Uploads per minute`: **100** | `Search Queries per minute`: **100** | `Batch Get Stats per minute`: **600**

### Planned Tools (Search, Tag Discovery & Analytics)
Note: `youtube.search.list` does **not** return search volumes or keyword difficulty; it returns matching videos/channels/playlists by query, `order`, `publishedAfter`, `regionCode`, and `videoDuration`. Pairing it with `videos.list` batch stats and YouTube Autocomplete unlocks real growth intel:

1. **`searchTrendingVideos(q, order, daysBack, regionCode, shortsOnly, maxResults)`**
   - Uses `search.list` (`100/day`) + `videos.list` (`10,000/day`).
   - **Rationale:** Scout breakout Shorts/videos in target niches (compute views-per-hour, duration, title patterns, and tags) and check how crowded a breaking topic is before producing a video. Never use `search.list` to list our own channel uploads (`playlistItems.list` on the uploads playlist is cheaper).
2. **`suggestYouTubeTags(seed, lang, regionCode)`**
   - Uses YouTube Autocomplete (`https://suggestqueries.google.com/complete/search?client=youtube&ds=yt&q=...`) — **0 API quota**.
   - **Rationale:** Surfaces ranked, real-time phrases viewers are actively typing in YouTube search for stronger titles, descriptions, and tags.
3. **`getVideoAnalytics(videoIds, startDate, endDate)`** *(requires YouTube Analytics API + `yt-analytics.readonly` OAuth scope)*
   - **Rationale:** The Data API only exposes lifetime totals (`views`, `likes`, `comments`). Analytics API unlocks true time-windowed cohorts (e.g., exact 38-hour A/B curves), impressions, CTR, average % viewed / retention, and actual `YT_SEARCH` traffic terms.
4. **Optional Companion — Cross-Post Helper (`Mastodon` / `PeerTube`)**
   - **Rationale:** Mirror public YouTube uploads natively (MP4 + alt text + `Idempotency-Key`) to `@AnahataASI` and PeerTube automatically so channel growth isn't isolated to one platform.
