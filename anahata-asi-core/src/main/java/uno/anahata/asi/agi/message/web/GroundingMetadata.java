/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.message.web;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Objects;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import lombok.Builder;
import lombok.Value;
import org.apache.commons.lang3.ObjectUtils;
import org.apache.commons.lang3.StringUtils;

/**
 * Metadata about the grounding sources, search queries, Maps places, and URL
 * context entries used by the model during generation.
 *
 * @author anahata
 */
@Value
@Builder
public class GroundingMetadata {

    /**
     * Web search queries executed or suggested by the model.
     */
    List<String> webSearchQueries;

    /**
     * Image search queries executed or suggested by the model.
     */
    List<String> imageSearchQueries;

    /**
     * Text segments from grounding sources that directly support the response.
     */
    List<String> supportingTexts;

    /**
     * Web sources (citations) used for grounding.
     */
    List<GroundingSource> sources;

    /**
     * Image sources returned by image search grounding.
     */
    List<GroundingImageSource> imageSources;

    /**
     * Place and routing entries returned by Google Maps grounding.
     */
    List<GroundingMapsSource> mapsSources;

    /**
     * URL retrieval outcomes returned by server-side URL context tools.
     */
    List<UrlContextEntry> urlContextEntries;

    /**
     * Rendered HTML for the Google Search entry point (the "Google Search" chip).
     */
    String searchEntryPointHtml;

    /**
     * Optional opaque context token used to render an interactive Google Maps widget.
     */
    String googleMapsWidgetContextToken;

    /**
     * The raw JSON representation of the native grounding/context metadata object.
     */
    String rawJson;

    /**
     * Merges an incoming {@link GroundingMetadata} snapshot with an existing
     * one, preserving insertion order and deduplicating queries, supporting
     * texts, sources, Maps entries, and URL context entries across streaming
     * chunks.
     *
     * @param existing The previously recorded metadata, or {@code null}.
     * @param incoming The newly arrived metadata snapshot, or {@code null}.
     * @return The merged and deduplicated metadata instance, or
     * {@code existing} when {@code incoming} is {@code null}.
     */
    public static GroundingMetadata merge(GroundingMetadata existing, GroundingMetadata incoming) {
        if (incoming == null) {
            return existing;
        }
        return GroundingMetadata.builder()
                .webSearchQueries(mergeStrings(
                        existing != null ? existing.webSearchQueries : null, incoming.webSearchQueries))
                .imageSearchQueries(mergeStrings(
                        existing != null ? existing.imageSearchQueries : null, incoming.imageSearchQueries))
                .supportingTexts(mergeSupportingTexts(
                        existing != null ? existing.supportingTexts : null, incoming.supportingTexts))
                .sources(mergeByKey(
                        existing != null ? existing.sources : null, incoming.sources,
                        s -> StringUtils.firstNonBlank(s.getUri(), s.getTitle())))
                .imageSources(mergeByKey(
                        existing != null ? existing.imageSources : null, incoming.imageSources,
                        s -> StringUtils.firstNonBlank(s.getImageUri(), s.getSourceUri())))
                .mapsSources(mergeByKey(
                        existing != null ? existing.mapsSources : null, incoming.mapsSources,
                        s -> StringUtils.firstNonBlank(s.getPlaceId(), s.getUri(), s.getTitle())))
                .urlContextEntries(mergeByKey(
                        existing != null ? existing.urlContextEntries : null, incoming.urlContextEntries,
                        UrlContextEntry::getRetrievedUrl))
                .searchEntryPointHtml(ObjectUtils.firstNonNull(
                        incoming.searchEntryPointHtml, existing != null ? existing.searchEntryPointHtml : null))
                .googleMapsWidgetContextToken(ObjectUtils.firstNonNull(
                        incoming.googleMapsWidgetContextToken, existing != null ? existing.googleMapsWidgetContextToken : null))
                .rawJson(ObjectUtils.firstNonNull(
                        incoming.rawJson, existing != null ? existing.rawJson : null))
                .build();
    }

    /**
     * Merges and deduplicates non-blank strings across two nullable lists in encounter order.
     *
     * @param first  The first list (may be {@code null}).
     * @param second The second list (may be {@code null}).
     * @return An order-preserving list of unique non-blank strings.
     */
    private static List<String> mergeStrings(List<String> first, List<String> second) {
        return Stream.of(first, second)
                .filter(Objects::nonNull)
                .flatMap(List::stream)
                .filter(StringUtils::isNotBlank)
                .distinct()
                .toList();
    }

    /**
     * Merges supporting text segments across streaming chunks, collapsing
     * progressive prefix extensions in place so a longer streamed sentence
     * replaces its earlier truncated prefix instead of appearing twice.
     *
     * @param first The previously accumulated supporting text segments (may be
     * {@code null}).
     * @param second The newly arrived supporting text segments (may be
     * {@code null}).
     * @return An order-preserving list of deduplicated, prefix-collapsed
     * supporting text segments.
     */
    private static List<String> mergeSupportingTexts(List<String> first, List<String> second) {
        List<String> merged = new ArrayList<>();
        Stream.of(first, second)
                .filter(Objects::nonNull)
                .flatMap(List::stream)
                .map(String::trim)
                .filter(StringUtils::isNotBlank)
                .forEach(candidate -> {
                    for (int i = 0; i < merged.size(); i++) {
                        String existing = merged.get(i);
                        if (existing.equals(candidate) || existing.startsWith(candidate)) {
                            return;
                        }
                        if (candidate.startsWith(existing)) {
                            merged.set(i, candidate);
                            merged.subList(i + 1, merged.size()).removeIf(candidate::startsWith);
                            return;
                        }
                    }
                    merged.add(candidate);
                });
        return List.copyOf(merged);
    }
    /**
     * Merges and deduplicates typed entries across two nullable lists by a derived key, preserving first-seen order.
     *
     * @param <T>          The element type.
     * @param first        The first list (may be {@code null}).
     * @param second       The second list (may be {@code null}).
     * @param keyExtractor Function producing the deduplication key for each entry.
     * @return An order-preserving list of unique entries.
     */
    private static <T> List<T> mergeByKey(List<T> first, List<T> second, Function<T, String> keyExtractor) {
        return new ArrayList<>(Stream.of(first, second)
                .filter(Objects::nonNull)
                .flatMap(List::stream)
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(
                        item -> ObjectUtils.firstNonNull(keyExtractor.apply(item), item.toString()),
                        Function.identity(),
                        (firstSeen, duplicate) -> firstSeen,
                        LinkedHashMap::new))
                .values());
    }
}
