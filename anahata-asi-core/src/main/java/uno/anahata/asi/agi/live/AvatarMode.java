/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.live;

import lombok.AllArgsConstructor;
import lombok.Getter;
import uno.anahata.asi.Displayable;

/**
 * Selects how visual avatar synthesis is configured for an active {@link LiveSession}.
 *
 * @author anahata
 */
@Getter
@AllArgsConstructor
public enum AvatarMode implements Displayable {

    /**
     * Disables avatar video generation and operates in audio-only mode.
     */
    NONE("Off (Audio Only)"),

    /**
     * Uses a provider-hosted prebuilt avatar selected via {@link LiveSessionConfig#getAvatarName()}.
     */
    PREBUILT("Provider Prebuilt Avatar"),

    /**
     * Uses a customized reference portrait image (either {@link LiveSessionConfig#getAvatarReferenceImagePath()}
     * or the bundled default {@link LiveSessionConfig#DEFAULT_AVATAR_RESOURCE}).
     */
    CUSTOM_IMAGE("Custom Reference Image");

    /**
     * Human-readable display label for UI selectors.
     */
    private final String displayValue;
}
