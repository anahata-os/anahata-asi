package uno.anahata.asi.internal;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.BasicFileAttributes;
import java.time.Duration;
import java.time.Instant;
import java.time.LocalDate;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.Locale;
import java.util.concurrent.TimeUnit;
import org.apache.commons.lang3.time.DurationFormatUtils;

/**
 * Utility class for time-related formatting.
 * @author AI
 */
public class TimeUtils {

    /** Standard thread-safe formatter for compact hours-minutes-seconds representations. */
    private static final DateTimeFormatter TIME_FORMATTER = DateTimeFormatter.ofPattern("HH:mm:ss");
    /** Thread-safe formatter for month-day with full time for dates within the current year. */
    private static final DateTimeFormatter DATE_TIME_FORMATTER = DateTimeFormatter.ofPattern("MMM dd HH:mm:ss");
    /** Thread-safe formatter for timestamps from prior years.
               */
    private static final DateTimeFormatter FULL_DATE_TIME_FORMATTER = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss");

    /**
     * Ultra-compact formatter for timestamps from prior calendar years (e.g.
     * {@code 25-11-04}).
     */
    private static final DateTimeFormatter COMPACT_PAST_YEAR_FORMATTER = DateTimeFormatter.ofPattern("yy-MM-dd", Locale.US);
    /**
     * Ultra-compact formatter for timestamps occurring earlier in the current calendar year (e.g. {@code Dec 27}).
     */
    private static final DateTimeFormatter COMPACT_YEAR_DATE_FORMATTER = DateTimeFormatter.ofPattern("MMM d", Locale.US);
    /**
     * Ultra-compact formatter for timestamps occurring on the current calendar day (e.g. {@code 19:19}).
     */
    private static final DateTimeFormatter COMPACT_TIME_FORMATTER = DateTimeFormatter.ofPattern("HH:mm", Locale.US);
    /**
     * Formats a duration in milliseconds into a HH:MM:SS string.
     *
     * @param millis The duration in milliseconds.
     * @return A string formatted as HH:MM:SS.
     */
    public static String formatMillis(long millis) {
        long hours = TimeUnit.MILLISECONDS.toHours(millis);
        long minutes = TimeUnit.MILLISECONDS.toMinutes(millis) % 60;
        long seconds = TimeUnit.MILLISECONDS.toSeconds(millis) % 60;
        return String.format("%02d:%02d:%02d", hours, minutes, seconds);
    }

    /**
     * Formats a duration in milliseconds into a concise string like "1h 2m 3s".
     * Omits zero-value components.
     *
     * @param millis The duration in milliseconds.
     * @return A concise, human-readable time string.
     */
    public static String formatMillisConcise(long millis) {
        if (millis < 1000) {
            return "0s";
        }
        // Use Apache Commons Lang to create a format like "1 hour 2 minutes 3 seconds"
        // and then abbreviate it.
        String formatted = DurationFormatUtils.formatDurationWords(millis, true, true);
        return formatted
                .replace(" hours", "h")
                .replace(" hour", "h")
                .replace(" minutes", "m")
                .replace(" minute", "m")
                .replace(" seconds", "s")
                .replace(" second", "s");
    }

    /**
     * Formats a duration in milliseconds into a human-readable string (e.g., "120ms", "1.52s", "1m 32s").
     * @param millis The duration in milliseconds.
     * @return A formatted string.
     */
    public static String formatDuration(long millis) {
        if (millis < 1000) {
            return millis + "ms";
        }
        if (millis < 60000) {
            return String.format("%.2fs", millis / 1000.0);
        }
        long minutes = millis / 60000;
        long seconds = (millis % 60000) / 1000;
        return String.format("%dm %ds", minutes, seconds);
    }

    /**
     * Formats an Instant into a compact, smart string. It shows only the time for today's dates
     * and a short date format for all other dates.
     * @param timestamp The Instant to format.
     * @return A compact, formatted date/time string.
     */
    public static String formatSmartTimestamp(Instant timestamp) {
        if (timestamp == null) {
            return "N/A";
        }
        ZonedDateTime zdt = timestamp.atZone(ZoneId.systemDefault());
        LocalDate messageDate = zdt.toLocalDate();
        LocalDate today = LocalDate.now(ZoneId.systemDefault());

        if (messageDate.equals(today)) {
            return TIME_FORMATTER.format(zdt);
        } else if (messageDate.getYear() == today.getYear()) {
            return DATE_TIME_FORMATTER.format(zdt);
        } else {
            return FULL_DATE_TIME_FORMATTER.format(zdt);
        }
    }

    /**
     * Reads filesystem creation and modification times in a single
     * {@link BasicFileAttributes} call and formats them using compact adaptive
     * stamps ({@code c:<date> m:<date>}, collapsing identical stamps to
     * {@code cm:<date>}).
     *
     * @param showCreated Whether to include the file creation timestamp.
     * @param showModified Whether to include the file last-modified timestamp.
     * @param path The local filesystem path to inspect.
     * @return A compact formatted timestamp fragment, or an empty string if
     * neither flag is enabled or attributes cannot be read.
     */
    public static String formatFileTimestamps(Path path, boolean showCreated, boolean showModified) {
        if (path == null || (!showCreated && !showModified)) {
            return "";
        }
        try {
            BasicFileAttributes attrs = Files.readAttributes(path, BasicFileAttributes.class);
            String created = showCreated && attrs.creationTime() != null
                    ? formatCompactTimestamp(attrs.creationTime().toInstant())
                    : null;
            String modified = showModified && attrs.lastModifiedTime() != null
                    ? formatCompactTimestamp(attrs.lastModifiedTime().toInstant())
                    : null;
            if (created != null && modified != null) {
                if (created.equals(modified)) {
                    return "cm:" + modified;
                }
                return "c:" + created + " m:" + modified;
            }
            if (created != null) {
                return "c:" + created;
            }
            if (modified != null) {
                return "m:" + modified;
            }
        } catch (IOException e) {
            return "";
        }
        return "";
    }
    /**
     * Formats an epoch millisecond timestamp using {@link #formatCompactTimestamp(Instant)}.
     * @param epochMillis Epoch milliseconds.
     * @return A compact adaptive timestamp string, or {@code "N/A"} if non-positive.
     */
    public static String formatCompactTimestamp(long epochMillis) {
        return epochMillis > 0L ? formatCompactTimestamp(Instant.ofEpochMilli(epochMillis)) : "N/A";
    }
    /**
     * Formats an {@link Instant} into a token-efficient adaptive timestamp: {@code HH:mm} for today, {@code MMM d} for earlier this year, and {@code yy-MM-dd} for prior years. <p>Omitting seconds cuts prompt token consumption by ~65% and stabilizes Zone 1 KV-cache hashes across turns.</p>
     * @param timestamp The {@link Instant} to format.
     * @return A compact adaptive timestamp string, or {@code "N/A"} if null.
     */
    public static String formatCompactTimestamp(Instant timestamp) {
        if (timestamp == null) {
            return "N/A";
        }
        ZonedDateTime zdt = timestamp.atZone(ZoneId.systemDefault());
        LocalDate date = zdt.toLocalDate();
        LocalDate today = LocalDate.now(ZoneId.systemDefault());

        if (date.equals(today)) {
            return COMPACT_TIME_FORMATTER.format(zdt);
        } else if (date.getYear() == today.getYear()) {
            return COMPACT_YEAR_DATE_FORMATTER.format(zdt);
        } else {
            return COMPACT_PAST_YEAR_FORMATTER.format(zdt);
        }
    }
    /**
     * Calculates and formats the elapsed time between two Instants.
     * @param start The start time.
     * @param end The end time.
     * @return A formatted duration string, or "N/A" if either timestamp is null.
     */
    public static String getElapsedString(Instant start, Instant end) {
        if (start == null || end == null) {
            return "N/A";
        }
        long elapsedMillis = Duration.between(start, end).toMillis();
        return formatDuration(elapsedMillis);
    }
}
