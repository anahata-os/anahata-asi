/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.resources.handle;

import java.io.Serializable;
import lombok.AllArgsConstructor;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;

/**
 * Configuration DTO defining the annex granularity scope for {@link IdeHandle} instances.
 * <p>
 * Controls whether live working tree diffs, chronological VCS and Local History revisions,
 * and static code inspection hints are evaluated and included in the resource prompt annex.
 * </p>
 *
 * @author anahata
 */
@Getter
@Setter
@NoArgsConstructor
@AllArgsConstructor
public class IdeHandleAnnexScope implements Serializable {

    /**
     * Copy constructor for cloning an existing annex scope.
     *
     * @param other The existing scope to copy from.
     */
    public IdeHandleAnnexScope(IdeHandleAnnexScope other) {
        if (other != null) {
            this.diffToHead = other.diffToHead;
            this.historyItems = other.historyItems;
            this.includeHints = other.includeHints;
        }
    }
    private boolean diffToHead = true;

    /**
     * Number of chronological VCS and Local History entries to include (0 or negative to disable).
     * Defaults to 10.
     */
    private int historyItems = 10;

    /**
     * Whether to include live IDE inspection hints and compiler diagnostics.
     * Defaults to false to eliminate Javac lock contention and turn execution delays.
     */
    private boolean includeHints = false;
}
