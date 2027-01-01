/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.status;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import lombok.Getter;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;

/**
 * Manages and broadcasts the real-time operational status of an Agi session.
 * <p>
 * This manager acts as the 'Voice of Anahata', utilizing a {@link uno.anahata.asi.agi.event.PropertyChangeSource}
 * to provide reactive updates to the UI layer. It tracks state transitions, 
 * performance metrics, and coordinates the retry logic for API failures.
 * </p>
 * 
 * @author anahata
 */
@Slf4j
@Getter
public class StatusManager extends BasicPropertyChangeSource {

    /** The orchestrator session instance managed by this status tracker. */
    private final Agi agi;
    /** List of all recorded API errors captured during this session. */
    private final List<ApiErrorRecord> apiErrors = new ArrayList<>();

    /**
     * The current real-time operational status of the AGI session.
     */
    private volatile AgiStatus currentStatus = AgiStatus.IDLE; 
    /**
     * The epoch timestamp of the most recent status transition.
     */
    private volatile long statusChangeTime = System.currentTimeMillis();
    /**
     * The duration of the last completed execution phase, in milliseconds.
     */
    private volatile long lastOperationDuration;
    /**
     * The current active backoff duration in milliseconds for transient API
     * retries.
     */
    private volatile long currentBackoffAmount; 

    /**
     * Constructs a new StatusManager bound to an active Agi session.
     *
     * @param agi The active Agi orchestrator.
     */
    public StatusManager(@NonNull Agi agi) {
        this.agi = agi;
    }

    /**
     * Fires a status change event.
     *
     * @param newStatus The new status.
     */
    public void fireStatusChanged(AgiStatus newStatus) {
        fireStatusChanged(newStatus, null);
    }

    /**
     * Fires a status change event, optionally with a detail message.
     *
     * @param newStatus The new status.
     * @param detailMessage A detail message (e.g., for tool execution).
     */
    public void fireStatusChanged(AgiStatus newStatus, String detailMessage) {
        AgiStatus oldStatus = this.currentStatus;

        if (this.currentStatus != newStatus) {
            log.debug("Status changed from {} to {}", this.currentStatus, newStatus);
            this.currentStatus = newStatus;
            this.statusChangeTime = System.currentTimeMillis();
        }

        if (newStatus == AgiStatus.IDLE) { 
            this.lastOperationDuration = System.currentTimeMillis() - statusChangeTime;
        } else {
            this.lastOperationDuration = 0;
        }

        // Notify PropertyChangeListeners (Reactive UI)
        propertyChangeSupport.firePropertyChange("currentStatus", oldStatus, newStatus);
    }

    /**
     * Records an API error and sets the agi status.
     *
     * @param errorRecord The ApiErrorRecord to record.
     * @param status The new agi status to set.
     * @param detailMessage A detail message for the status change.
     */
    public void fireApiError(ApiErrorRecord errorRecord, AgiStatus status, String detailMessage) {
        synchronized (apiErrors) {
            apiErrors.add(errorRecord);
        }
        this.currentBackoffAmount = errorRecord.getBackoffAmount();
        fireStatusChanged(status, detailMessage);
    }

    /**
     * Gets an unmodifiable snapshot copy of all recorded API errors.
     * <p>
     * Synchronizes on the backing list before copying so callers (such as the
     * Swing EDT) can safely iterate without encountering a
     * {@link java.util.ConcurrentModificationException} while background retry
     * threads add or clear error records.
     * </p>
     *
     * @return An unmodifiable snapshot list of the recorded errors.
     */
    public List<ApiErrorRecord> getApiErrors() {
        synchronized (apiErrors) {
            return Collections.unmodifiableList(new ArrayList<>(apiErrors));
        }
    }
    
    /**
     * Clears all recorded API errors. This should be called upon a successful
     * API response.
     */
    public void clearApiErrors() {
        synchronized (apiErrors) {
            apiErrors.clear();
        }
        this.currentBackoffAmount = 0;
    }

    /**
     * Resets the status manager to its initial state.
     */
    public void reset() {
        this.currentStatus = AgiStatus.IDLE;
        this.statusChangeTime = System.currentTimeMillis();
        this.lastOperationDuration = 0;
        synchronized (apiErrors) {
            this.apiErrors.clear();
        }
        this.currentBackoffAmount = 0;
    }
}
