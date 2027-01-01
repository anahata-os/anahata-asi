/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import java.util.ArrayList;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Curated legal free-to-air HLS news, public city, and space live streams plus M3U parsing
 * compatible with {@code iptv-org/iptv} playlists.
 *
 * @author anahata
 */
public final class LiveTvCatalog {

    /** Regex extracting {@code tvg-logo} attribute from M3U {@code #EXTINF} lines. */
    private static final Pattern LOGO_PATTERN = Pattern.compile("tvg-logo=\"([^\"]*)\"");

    /** Regex extracting {@code group-title} attribute from M3U {@code #EXTINF} lines. */
    private static final Pattern GROUP_PATTERN = Pattern.compile("group-title=\"([^\"]*)\"");

    /** Utility class; prevent instantiation. */
    private LiveTvCatalog() {
    }

    /**
     * Returns the default curated catalog of public free-to-air HLS news and
     * space streams.
     *
     * @return Default {@link LiveTvChannel} list with optional WGS-84
     * coordinates.
     */
    public static List<LiveTvChannel> defaults() {
        List<LiveTvChannel> list = new ArrayList<>();
        list.add(new LiveTvChannel("france24-en", "France 24 English",
                "https://live.france24.com/hls/live/2037218-b/F24_EN_HI_HLS/master_5000.m3u8", "FR", "en", "NEWS", null, 48.8566, 2.3522, null));
        list.add(new LiveTvChannel("dw-en", "DW News (English)",
                "https://dwamdstream102.akamaized.net/hls/live/2015525/dwstream102/index.m3u8", "DE", "en", "NEWS", null, 52.5200, 13.4050, null));
        list.add(new LiveTvChannel("aljazeera-en", "Al Jazeera English",
                "https://live-hls-apps-aje-fa.getaj.net/AJE/index.m3u8", "QA", "en", "NEWS", null, 25.2854, 51.5310, null));
        list.add(new LiveTvChannel("nhk-world-en", "NHK World Japan (English)",
                "https://nhkwlive-ojp.akamaized.net/hls/live/2003459/nhkwlive-ojp-en/index.m3u8", "JP", "en", "NEWS", null, 35.6762, 139.6503, null));
        list.add(new LiveTvChannel("euronews-en", "Euronews English",
                "https://rakuten-euronews-1-gb.samsung.wurl.tv/manifest/playlist.m3u8", "INT", "en", "NEWS", null, 45.7640, 4.8357, null));
        return list;
    }

    /**
     * Parses an M3U playlist (such as {@code iptv-org/iptv} free-to-air news lists).
     *
     * @param m3uText Raw M3U file content.
     * @param defaultCountry Fallback country tag.
     * @param maxChannels Maximum channels to import.
     * @return Parsed live TV channel descriptors.
     */
    public static List<LiveTvChannel> parseM3u(String m3uText, String defaultCountry, int maxChannels) {
        List<LiveTvChannel> channels = new ArrayList<>();
        if (m3uText == null || m3uText.isBlank()) {
            return channels;
        }
        String[] lines = m3uText.split("\\R");
        String pendingName = null;
        String pendingLogo = null;
        String pendingGroup = "NEWS";

        for (String rawLine : lines) {
            if (channels.size() >= maxChannels) {
                break;
            }
            String line = rawLine.trim();
            if (line.startsWith("#EXTINF:")) {
                int comma = line.lastIndexOf(',');
                pendingName = comma >= 0 ? line.substring(comma + 1).trim() : "Channel";
                Matcher lm = LOGO_PATTERN.matcher(line);
                pendingLogo = lm.find() ? lm.group(1) : null;
                Matcher gm = GROUP_PATTERN.matcher(line);
                pendingGroup = gm.find() && !gm.group(1).isBlank() ? gm.group(1).toUpperCase() : "NEWS";
            } else if (!line.isEmpty() && !line.startsWith("#") && pendingName != null) {
                if (line.startsWith("http://") || line.startsWith("https://")) {
                    channels.add(new LiveTvChannel(FeedParser.slugify(pendingName), pendingName, line,
                            defaultCountry, null, pendingGroup, pendingLogo, null, null, null));
                }
                pendingName = null;
                pendingLogo = null;
                pendingGroup = "NEWS";
            }
        }
        return channels;
    }
}
