/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.live;

import java.beans.PropertyChangeListener;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.locks.ReentrantLock;
import java.util.stream.Collectors;
import lombok.Getter;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextManager;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.context.ContextProviderExecution;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;
import uno.anahata.asi.agi.message.AbstractMessage;
import uno.anahata.asi.agi.message.AbstractModelMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.BlobPart;
import uno.anahata.asi.agi.message.ModelTextPart;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.message.ResponseUsageMetadata;
import uno.anahata.asi.agi.message.TextPart;
import uno.anahata.asi.agi.message.UserMessage;
import uno.anahata.asi.agi.message.UserTextPart;
import uno.anahata.asi.agi.status.AgiStatus;
import uno.anahata.asi.agi.tool.ToolExecutionStatus;
import uno.anahata.asi.agi.tool.ToolPermission;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.tool.spi.AbstractToolResponse;

/**
 * Universal, model-agnostic abstract base implementation for {@link LiveSession}.
 * <p>
 * Centralizes all core business logic across providers:
 * </p>
 * <ul>
 *   <li>Resolving effective tool response scheduling (handling automatic escalation to {@link LiveResponseScheduling#INTERRUPT} on failure).</li>
 *   <li>Real-time metabolic token and volume accounting across communication pipes via {@link LiveSessionTally}.</li>
 *   <li>Atomic sequential transmission of multi-part {@link ContextProvider} batches via a fair {@link ReentrantLock}.</li>
 *   <li>Session lifecycle state tracking and safe closure.</li>
 * </ul>
 *
 * @author anahata
 */
@Slf4j
@Getter
public abstract class AbstractLiveSession extends BasicPropertyChangeSource implements LiveSession {

    /**
     * The parent AGI session orchestrator.
     */
    protected final Agi agi;

    /**
     * The live session configuration blueprint.
     */
    protected final LiveSessionConfig config;

    /**
     * The event listener for incoming server messages, audio output, and tool calls.
     */
    protected final LiveSessionListener listener;

    /**
     * Real-time metabolic accounting ledger tracking bytes, frames, and tokens per pipe.
     */
    protected final LiveSessionTally tally;

    /**
     * Fair reentrant lock guaranteeing atomic, non-interleaved transmission of multi-part context provider batches.
     */
    protected final ReentrantLock realtimeChannelLock = new ReentrantLock(true);

    /**
     * Default pause in milliseconds between completed continuous context provider rounds.
     */
    private static final long CONTEXT_ROUND_INTERVAL_MS = 1000L;

    /**
     * Ratio threshold below which a drop in reported prompt token count is interpreted as
     * server-side sliding window compression, triggering automatic ContextProvider re-sync.
     */
    private static final double COMPRESSION_DROP_RATIO = 0.70;

    /**
     * Minimum cooldown in milliseconds between automatic compression-triggered hash clears
     * to prevent sawtooth oscillation when large providers rapidly re-trigger sliding window drops.
     */
    private static final long COMPRESSION_RESYNC_COOLDOWN_MS = 30_000L;

    /**
     * Guard to prevent duplicate closures.
     */
    protected final AtomicBoolean closed = new AtomicBoolean(false);

    /**
     * Tool call IDs cancelled by the server so late or interrupted responses are suppressed on the wire.
     */
    private final Set<String> cancelledCallIds = ConcurrentHashMap.newKeySet();

    /**
     * Tool call IDs whose responses have already been streamed over this live session, guaranteeing
     * at-most-once wire transmission per tool call.
     */
    private final Set<String> dispatchedCallIds = ConcurrentHashMap.newKeySet();

    /**
     * Active transient status listeners subscribed to tool responses created during this live session.
     * Cleaned up automatically on terminal dispatch and on {@link #close()}.
     */
    private final Map<AbstractToolResponse<?>, PropertyChangeListener> toolResponseListeners = new ConcurrentHashMap<>();

    /**
     * Last transmitted FNV-1a content hashes keyed by provider fully-qualified ID so unchanged
     * context providers are not redundantly re-sent on every continuous round.
     */
    private final Map<String, Long> lastTransmittedHashes = new ConcurrentHashMap<>();

    /**
     * Most recently reported non-zero prompt token count from the live server, used to detect
     * sliding-window context compression drops.
     */
    private volatile int lastReportedPromptTokens = 0;

    /**
     * Epoch timestamp of the most recent automatic compression-triggered hash clear.
     */
    private volatile long lastCompressionResyncAtMs = 0L;

    /**
     * 64-bit FNV-1a hash of the most recently transmitted aggregated system
     * instructions so {@code contextUpdate} is only sent when instructions
     * actually change.
     */
    private volatile long lastSystemInstructionsHash = 0L;
    /**
     * 64-bit FNV-1a hash of the most recently transmitted active tool
     * declarations so {@code contextUpdate.tools} is only sent when enabled
     * tools or server tools change.
     */
    private volatile long lastToolsHash = 0L;
    /**
     * Monitor guarding turn pointer transitions across incoming server events and user submissions.
     */
    protected final Object turnLock = new Object();

    /**
     * Whether the underlying connection is established and actively streaming.
     */
    protected volatile boolean active = false;

    /**
     * Background virtual thread executing continuous context provider rounds while streaming.
     */
    private volatile Thread contextRoundThread;

    /**
     * The canonical UserMessage actively accumulating user speech transcription deltas for the current turn.
     */
    private volatile UserMessage activeUserMessage;

    /**
     * The canonical UserTextPart actively accumulating user speech text deltas.
     */
    private volatile UserTextPart activeUserTextPart;

    /**
     * The canonical model message actively accumulating vocalizations, reasoning thoughts, and tool calls.
     */
    private volatile AbstractModelMessage<?> activeModelMessage;

    /**
     * The ModelTextPart actively accumulating model reasoning thoughts for the active turn.
     */
    private volatile ModelTextPart activeThoughtPart;

    /**
     * The ModelTextPart actively accumulating spoken model speech transcriptions for the active turn.
     */
    private volatile ModelTextPart activeSpokenPart;

    /**
     * Constructs a new AbstractLiveSession.
     *
     * @param agi The parent AGI session.
     * @param config The live session configuration.
     * @param listener The callback listener.
     */
    public AbstractLiveSession(@NonNull Agi agi, @NonNull LiveSessionConfig config, @NonNull LiveSessionListener listener) {
        this.agi = agi;
        this.config = config;
        this.listener = listener;
        this.tally = new LiveSessionTally();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Records audio volume in the tally and delegates to {@link #dispatchAudio(byte[])}.
     * </p>
     */
    @Override
    public void sendAudio(byte[] pcm16kData) {
        if (!isActive() || pcm16kData == null || pcm16kData.length == 0) {
            return;
        }
        int estimatedTokens = Math.max(1, pcm16kData.length / 1000);
        tally.recordAudio(pcm16kData.length, estimatedTokens);
        dispatchAudio(pcm16kData);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Records video frame count in the tally and delegates to {@link #dispatchVideoFrame(byte[])}.
     * </p>
     */
    @Override
    public void sendVideoFrame(byte[] jpegData) {
        if (!isActive() || jpegData == null || jpegData.length == 0) {
            return;
        }
        tally.recordVideoFrame(258);
        dispatchVideoFrame(jpegData);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Records text characters in the tally and delegates to {@link #dispatchText(String)}.
     * </p>
     */
    @Override
    public void sendText(String text) {
        if (!isActive() || text == null || text.isBlank()) {
            return;
        }
        int estimatedTokens = Math.max(1, text.length() / 4);
        tally.recordText(text.length(), estimatedTokens);
        dispatchText(text);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Records user message parts in the tally and delegates to {@link #dispatchUserMessage(UserMessage, boolean)}.
     * </p>
     */
    @Override
    public void sendUserMessage(UserMessage userMessage, boolean turnComplete) {
        if (!isActive() || userMessage == null || userMessage.isEmpty()) {
            return;
        }
        String text = userMessage.asText(true);
        tally.recordText(text.length(), Math.max(1, text.length() / 4));
        dispatchUserMessage(userMessage, turnComplete);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Evaluates effective response scheduling (handling automatic escalation to
     * {@link LiveResponseScheduling#INTERRUPT} on failure), records the dispatch in
     * the tally, and delegates to {@link #dispatchToolResponse(AbstractToolResponse, LiveResponseScheduling)}.
     * </p>
     */
    @Override
    public void sendToolResponse(AbstractToolResponse<?> toolResponse) {
        if (!isActive() || toolResponse == null) {
            return;
        }

        String callId = toolResponse.getCall() != null ? toolResponse.getCall().getId() : null;
        if (callId != null && cancelledCallIds.remove(callId)) {
            log.info("Skipping live toolResponse for server-cancelled call id: {}", callId);
            return;
        }

        LiveResponseScheduling effectiveScheduling = toolResponse.getScheduling() != null
                ? toolResponse.getScheduling()
                : (config.getDefaultScheduling() != null ? config.getDefaultScheduling() : LiveResponseScheduling.WHEN_IDLE);

        if (config.isInterruptOnError() && toolResponse.getStatus() == ToolExecutionStatus.FAILED) {
            effectiveScheduling = LiveResponseScheduling.INTERRUPT;
        }

        tally.recordToolResponse(toolResponse.getTokenCount());
        toolResponse.addLog("Streaming live tool response [callId=" + callId + ", status=" + toolResponse.getStatus() + ", scheduling=" + effectiveScheduling + "]");
        dispatchToolResponse(toolResponse, effectiveScheduling);
        propertyChangeSupport.firePropertyChange("lastDispatchedToolCall", null, toolResponse.getCall());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Closes any active model turn, appends the user message to canonical conversation history,
     * and transmits it over the live channel.
     * </p>
     */
    @Override
    public void submitUserMessage(@NonNull UserMessage userMessage, boolean turnComplete) {
        if (!isActive() || userMessage.isEmpty()) {
            return;
        }
        synchronized (turnLock) {
            finalizeActiveModelMessage(false);
            resetTurnPointers();
            agi.getContextManager().addMessage(userMessage);
        }
        sendUserMessage(userMessage, turnComplete);
    }

    /**
     * Handles completion of a fresh provider live handshake.
     */
    protected void handleConnected() {
        handleConnected(false);
    }

    /**
     * Handles completion of the provider live handshake: marks the session
     * active, transitions {@link AgiStatus} to
     * {@link AgiStatus#LIVE_STREAMING}, optionally replays prior conversation
     * history on fresh connections, launches the continuous context provider
     * round loop, and notifies the listener.
     *
     * @param resumed {@code true} if reconnected via a server session
     * resumption handle (skipping history replay).
     */
    protected void handleConnected(boolean resumed) {
        this.active = true;
        this.lastSystemInstructionsHash = computeStringsHash(agi.getContextManager().getSystemInstructions());
        this.lastToolsHash = computeToolsHash();
        agi.getStatusManager().fireStatusChanged(AgiStatus.LIVE_STREAMING);
        if (!resumed && config.isReplayHistoryOnConnect()) {
            replayPriorHistory();
        }
        startContextRoundLoop();
        listener.onConnected();
    }

    /**
     * Replays trailing conversation history messages into a freshly established
     * live session walking backwards from the most recent message until
     * {@link LiveSessionConfig#getHistoryReplayMaxTokens()} is reached,
     * honoring the configured replay part filters.
     */
    private void replayPriorHistory() {
        List<AbstractMessage> selected = ContextManager.selectTrailingHistory(
                agi,
                config.getHistoryReplayMaxTokens(),
                config.isReplayIncludeToolCalls(),
                config.isReplayIncludeThoughts(),
                config.isReplayIncludeMedia());
        if (selected.isEmpty()) {
            return;
        }
        log.info("Replaying {} prior conversation message(s) (budget={}) into Live session (toolCalls={}, thoughts={}, media={}).",
                selected.size(), config.getHistoryReplayMaxTokens(),
                config.isReplayIncludeToolCalls(), config.isReplayIncludeThoughts(), config.isReplayIncludeMedia());
        dispatchHistoryReplay(selected);
    }

    /**
     * Handles incoming live token usage telemetry from the provider, detecting server-side
     * sliding-window compression drops and automatically clearing transmitted provider hashes
     * (bounded by {@link #COMPRESSION_RESYNC_COOLDOWN_MS}) so active workspace context re-syncs
     * without inducing sawtooth oscillation.
     *
     * @param usageMetadata The latest comprehensive usage metadata reported by the provider.
     */
    protected void handleTokenUsageUpdate(@NonNull ResponseUsageMetadata usageMetadata) {
        int promptTokens = usageMetadata.getPromptTokenCount();
        int previousPrompt = this.lastReportedPromptTokens;
        long now = System.currentTimeMillis();
        if (previousPrompt > 0 && promptTokens > 0
                && promptTokens < (int) (previousPrompt * COMPRESSION_DROP_RATIO)
                && (now - lastCompressionResyncAtMs) >= COMPRESSION_RESYNC_COOLDOWN_MS) {
            this.lastCompressionResyncAtMs = now;
            log.info("Detected Live context window compression drop ({} -> {} prompt tokens). Clearing transmitted hashes to re-sync ContextProviders.",
                    previousPrompt, promptTokens);
            clearTransmittedHashes();
        }
        if (promptTokens > 0) {
            this.lastReportedPromptTokens = promptTokens;
        }
        agi.setLastUsageMetadata(usageMetadata);
        listener.onTokenUsageUpdate(usageMetadata);
    }

    /**
     * Handles an incoming Speech-to-Text (STT) delta for the user's spoken input.
     * <p>
     * Closes any active model turn first so subsequent model responses and tool calls attach
     * to a fresh model message below this user message, preserving strict turn alternation.
     * </p>
     *
     * @param userTranscriptDelta The transcribed user speech chunk.
     */
    protected void handleUserTranscriptionDelta(String userTranscriptDelta) {
        if (userTranscriptDelta == null || userTranscriptDelta.isEmpty()) {
            return;
        }
        synchronized (turnLock) {
            if (activeModelMessage != null) {
                finalizeActiveModelMessage(false);
                activeThoughtPart = null;
                activeSpokenPart = null;
            }
            if (activeUserMessage == null) {
                activeUserMessage = new UserMessage(agi);
                activeUserTextPart = (UserTextPart) activeUserMessage.addTextPart(userTranscriptDelta);
                agi.getContextManager().addMessage(activeUserMessage);
            } else {
                activeUserTextPart.appendText(userTranscriptDelta);
            }
        }
        listener.onUserTranscriptionDelta(userTranscriptDelta);
    }

    /**
     * Handles an incoming textual delta for the model's spoken output transcription or reasoning thoughts.
     * <p>
     * Reuses the trailing {@link ModelTextPart} of the active model message when its thought flag matches
     * so barge-in interruptions and consecutive speech bursts do not fragment into dozens of tiny parts.
     * </p>
     *
     * @param textDelta The text chunk emitted by the model.
     * @param isThought Whether the delta represents internal reasoning rather than spoken output.
     */
    protected void handleTextDelta(String textDelta, boolean isThought) {
        if (textDelta == null || textDelta.isEmpty()) {
            return;
        }
        synchronized (turnLock) {
            AbstractModelMessage<?> amm = getOrCreateActiveModelMessage();
            if (isThought) {
                if (activeThoughtPart == null) {
                    ModelTextPart trailing = findTrailingModelTextPart(amm, true);
                    if (trailing != null) {
                        activeThoughtPart = trailing;
                        appendWithBoundary(activeThoughtPart, textDelta, "\n");
                    } else {
                        activeThoughtPart = amm.addTextPart(textDelta, null, true);
                    }
                } else {
                    activeThoughtPart.appendText(textDelta);
                }
            } else {
                if (activeSpokenPart == null) {
                    ModelTextPart trailing = findTrailingModelTextPart(amm, false);
                    if (trailing != null) {
                        activeSpokenPart = trailing;
                        appendWithBoundary(activeSpokenPart, textDelta, " ");
                    } else {
                        activeSpokenPart = amm.addTextPart(textDelta, null, false);
                    }
                } else {
                    activeSpokenPart.appendText(textDelta);
                }
            }
        }
        listener.onTextDelta(textDelta, isThought);
    }

    /**
     * Finds the last part of a model message if it is a {@link ModelTextPart} matching {@code isThought}.
     *
     * @param amm The active model message.
     * @param isThought Whether to match reasoning thoughts ({@code true}) or spoken output ({@code false}).
     * @return The trailing matching {@link ModelTextPart}, or {@code null} if none matches.
     */
    private static ModelTextPart findTrailingModelTextPart(AbstractModelMessage<?> amm, boolean isThought) {
        List<AbstractPart> parts = amm.getParts();
        if (!parts.isEmpty() && parts.get(parts.size() - 1) instanceof ModelTextPart mtp && mtp.isThought() == isThought) {
            return mtp;
        }
        return null;
    }

    /**
     * Appends {@code delta} onto an existing {@link ModelTextPart}, inserting {@code separator} only when
     * neither side already provides boundary whitespace.
     *
     * @param part Target text part.
     * @param delta Incoming text delta.
     * @param separator Boundary separator string.
     */
    private static void appendWithBoundary(ModelTextPart part, String delta, String separator) {
        String existing = part.getText();
        if (existing != null && !existing.isEmpty()
                && !Character.isWhitespace(existing.charAt(existing.length() - 1))
                && !Character.isWhitespace(delta.charAt(0))) {
            part.appendText(separator + delta);
        } else {
            part.appendText(delta);
        }
    }

    /**
     * Returns the current active model message for this live turn, closing any open user speech
     * turn and creating a new provider-specific {@link AbstractModelMessage} if none is active.
     *
     * @return The active model message bound to the current turn.
     */
    protected AbstractModelMessage<?> getOrCreateActiveModelMessage() {
        synchronized (turnLock) {
            activeUserMessage = null;
            activeUserTextPart = null;
            if (activeModelMessage == null) {
                List<AbstractMessage> history = agi.getContextManager().getHistory();
                if (!history.isEmpty() && history.get(history.size() - 1) instanceof AbstractModelMessage<?> lastAmm) {
                    lastAmm.setStreaming(true);
                    agi.setActiveTurnMessage(lastAmm);
                    activeModelMessage = lastAmm;
                } else {
                    AbstractModelMessage<?> created = createModelMessage();
                    created.setStreaming(true);
                    agi.getContextManager().addMessage(created);
                    agi.setActiveTurnMessage(created);
                    activeModelMessage = created;
                }
            }
            return activeModelMessage;
        }
    }

    /**
     * Handles tool calls emitted by the model during the active live turn: subscribes transiently to
     * every tool response's {@code "status"} property change event (dispatching immediately for calls
     * already rejected at creation such as {@code DENY} or {@code NOT_FOUND}), notifies listeners, and
     * executes eligible {@link ToolPermission#APPROVE_ALWAYS} calls immediately on the session executor.
     *
     * @param modelMessage The owning active model message.
     * @param toolCalls The tool calls attached to the model message.
     */
    protected void handleToolCalls(@NonNull AbstractModelMessage<?> modelMessage, @NonNull List<AbstractToolCall<?, ?>> toolCalls) {
        for (AbstractToolCall<?, ?> call : toolCalls) {
            observeLiveToolResponse(call.getResponse());
        }
        modelMessage.getPropertyChangeSupport().firePropertyChange("remainingTools", null, modelMessage.getRemainingToolCallsCount());
        listener.onToolCalls(toolCalls);
        if (!agi.getConfig().isLocalToolsEnabled() || !agi.getConfig().isAutoReplyTools()) {
            return;
        }
        for (AbstractToolCall<?, ?> call : toolCalls) {
            if (call.getId() != null && cancelledCallIds.contains(call.getId())) {
                continue;
            }
            if (call.getTool().getPermission() == ToolPermission.APPROVE_ALWAYS
                    && call.getResponse().getStatus() == ToolExecutionStatus.PENDING) {
                agi.getExecutor().submit(() -> {
                    AbstractToolResponse<?> response = call.getResponse();
                    response.execute();
                    if (response.getStatus() == ToolExecutionStatus.EXECUTED) {
                        call.setExpanded(false);
                    }
                    modelMessage.getPropertyChangeSupport().firePropertyChange("remainingTools", null, modelMessage.getRemainingToolCallsCount());
                });
            }
        }
    }

    /**
     * Subscribes a transient status listener to a tool response originated in this live session so
     * completion via auto-execution, manual UI execution, or user decline automatically streams the
     * wire response back to the live model.
     *
     * @param response The tool response to observe.
     */
    private void observeLiveToolResponse(@NonNull AbstractToolResponse<?> response) {
        if (isTerminalToolStatus(response.getStatus())) {
            dispatchLiveToolResponseOnce(response);
            return;
        }
        PropertyChangeListener statusListener = evt -> {
            ToolExecutionStatus newStatus = (ToolExecutionStatus) evt.getNewValue();
            if (isTerminalToolStatus(newStatus)) {
                detachToolResponseListener(response);
                dispatchLiveToolResponseOnce(response);
            }
        };
        PropertyChangeListener previous = toolResponseListeners.put(response, statusListener);
        if (previous != null) {
            response.removePropertyChangeListener("status", previous);
        }
        response.addPropertyChangeListener("status", statusListener);
        if (isTerminalToolStatus(response.getStatus())) {
            detachToolResponseListener(response);
            dispatchLiveToolResponseOnce(response);
        }
    }

    /**
     * Dispatches a live tool response over the wire at most once per call ID.
     *
     * @param response The completed or rejected tool response.
     */
    private void dispatchLiveToolResponseOnce(@NonNull AbstractToolResponse<?> response) {
        String callId = response.getCall().getId();
        if (callId != null && !dispatchedCallIds.add(callId)) {
            return;
        }
        sendToolResponse(response);
    }

    /**
     * Detaches a single tracked status listener from a tool response.
     *
     * @param response The tool response to unbind.
     */
    private void detachToolResponseListener(@NonNull AbstractToolResponse<?> response) {
        PropertyChangeListener removed = toolResponseListeners.remove(response);
        if (removed != null) {
            response.removePropertyChangeListener("status", removed);
        }
    }

    /**
     * Detaches all remaining live tool response listeners during session teardown to prevent memory leaks.
     */
    private void detachAllToolResponseListeners() {
        for (Map.Entry<AbstractToolResponse<?>, PropertyChangeListener> entry : toolResponseListeners.entrySet()) {
            entry.getKey().removePropertyChangeListener("status", entry.getValue());
        }
        toolResponseListeners.clear();
    }

    /**
     * Determines whether a tool execution status represents a terminal outcome eligible for live dispatch.
     *
     * @param status The execution status to check.
     * @return {@code true} if the status is terminal (not {@code null}, {@code PENDING}, or {@code EXECUTING}).
     */
    private static boolean isTerminalToolStatus(ToolExecutionStatus status) {
        return status != null && status != ToolExecutionStatus.PENDING && status != ToolExecutionStatus.EXECUTING;
    }

    /**
     * Handles a server-issued tool call cancellation by targeting only the specified call IDs,
     * interrupting any in-flight execution threads, marking pending calls as
     * {@link ToolExecutionStatus#INTERRUPTED}, and suppressing their wire responses.
     *
     * @param callIds The provider tool call IDs to cancel.
     */
    protected void handleToolCallCancellation(List<String> callIds) {
        if (callIds == null || callIds.isEmpty()) {
            return;
        }
        cancelledCallIds.addAll(callIds);
        int matched = 0;
        List<AbstractMessage> history = agi.getContextManager().getHistory();
        for (int i = history.size() - 1; i >= 0 && matched < callIds.size(); i--) {
            if (!(history.get(i) instanceof AbstractModelMessage<?> amm)) {
                continue;
            }
            for (AbstractToolCall<?, ?> call : amm.getToolCalls()) {
                String id = call.getId();
                if (id == null || !callIds.contains(id)) {
                    continue;
                }
                matched++;
                AbstractToolResponse<?> response = call.getResponse();
                ToolExecutionStatus status = response.getStatus();
                if (status == ToolExecutionStatus.PENDING) {
                    response.setStatus(ToolExecutionStatus.INTERRUPTED);
                    call.setExpanded(false);
                    log.info("Cancelled pending live tool call id={} ({})", id, call.getToolName());
                } else if (status == ToolExecutionStatus.EXECUTING) {
                    Thread t = response.getThread();
                    if (t != null && t.isAlive()) {
                        log.info("Interrupting executing live tool call id={} ({})", id, call.getToolName());
                        response.stop();
                    }
                }
            }
        }
    }

    /**
     * Handles completion of the active model turn, auto-saving canonical history and resetting turn pointers.
     */
    protected void handleTurnComplete() {
        boolean hadModelMessage;
        synchronized (turnLock) {
            hadModelMessage = activeModelMessage != null;
            if (hadModelMessage) {
                finalizeActiveModelMessage(false);
            }
            resetTurnPointers();
        }
        if (hadModelMessage) {
            agi.autoSave("live turn completed");
        }
        listener.onTurnComplete();
    }

    /**
     * Handles a barge-in interruption from the user, stopping pending tool execution on the
     * active model message, resetting turn pointers, and notifying the listener (so audio buffers flush).
     */
    protected void handleInterrupted() {
        synchronized (turnLock) {
            if (activeModelMessage != null) {
                finalizeActiveModelMessage(true);
            }
            resetTurnPointers();
        }
        listener.onInterrupted();
    }

    /**
     * Marks the active model message as no longer streaming, optionally halting pending tool execution,
     * and clears the reference. Caller must hold {@link #turnLock}.
     *
     * @param stopPending Whether to stop any pending tool calls on the message.
     */
    private void finalizeActiveModelMessage(boolean stopPending) {
        if (activeModelMessage != null) {
            activeModelMessage.setStreaming(false);
            if (stopPending) {
                activeModelMessage.stopRunningAllPending();
            }
            activeModelMessage = null;
        }
    }

    /**
     * Clears all active turn message and part pointers. Caller must hold {@link #turnLock}.
     */
    protected void resetTurnPointers() {
        this.activeUserMessage = null;
        this.activeUserTextPart = null;
        this.activeModelMessage = null;
        this.activeThoughtPart = null;
        this.activeSpokenPart = null;
    }

    /**
     * Starts the background virtual thread that continuously evaluates all effectively providing
     * {@link ContextProvider}s in parallel rounds and streams each completed batch atomically.
     */
    private void startContextRoundLoop() {
        stopContextRoundLoop();
        lastTransmittedHashes.clear();
        this.contextRoundThread = Thread.ofVirtual().name("anahata-live-context-loop").start(() -> {
            log.info("Started continuous live ContextProvider round loop.");
            while (isActive() && !Thread.currentThread().isInterrupted()) {
                try {
                    long roundStart = System.currentTimeMillis();
                    runContextRound();
                    long targetIntervalMs = config.getVideoFps() > 0.0f
                            ? Math.max(100L, Math.round(1000.0f / config.getVideoFps()))
                            : CONTEXT_ROUND_INTERVAL_MS;
                    long elapsed = System.currentTimeMillis() - roundStart;
                    long sleepMs = Math.max(50L, targetIntervalMs - elapsed);
                    Thread.sleep(sleepMs);
                } catch (InterruptedException ie) {
                    Thread.currentThread().interrupt();
                    break;
                } catch (Throwable t) {
                    log.error("Error in live ContextProvider round loop: {}", t.getMessage(), t);
                }
            }
            log.info("Stopped continuous live ContextProvider round loop.");
        });
    }

    /**
     * {@inheritDoc}
     * <p>
     * Clears cached provider content hashes so the next continuous live round re-transmits all
     * active context providers (e.g. after server-side sliding window compression or manual refresh).
     * </p>
     */
    @Override
    public void clearTransmittedHashes() {
        lastTransmittedHashes.clear();
    }

    /**
     * Stops the continuous context provider round loop if currently running.
     */
    private void stopContextRoundLoop() {
        Thread thread = this.contextRoundThread;
        this.contextRoundThread = null;
        if (thread != null) {
            thread.interrupt();
        }
    }

    /**
     * Executes a single parallel evaluation round across all active
     * {@link ContextProvider}s, streaming each provider's AI header and
     * generated parts as soon as it finishes.
     */
    private void runContextRound() {
        syncPreambleIfChanged();
        ContextManager contextManager = agi.getContextManager();
        List<ContextProvider> activeProviders = contextManager.getActiveProviders();
        if (activeProviders.isEmpty()) {
            return;
        }

        List<ContextProviderExecution> executions = new ArrayList<>(activeProviders.size());
        Map<String, ContextProviderExecution> executionMap = new LinkedHashMap<>();
        for (ContextProvider provider : activeProviders) {
            ContextProviderExecution exec = new ContextProviderExecution(provider);
            executions.add(exec);
            executionMap.put(provider.getFullyQualifiedId(), exec);
        }
        contextManager.setActiveExecutions(executions);

        List<CompletableFuture<Void>> futures = activeProviders.stream()
                .map(provider -> CompletableFuture.runAsync(
                        () -> executeLiveContextProvider(provider, executionMap.get(provider.getFullyQualifiedId())),
                        agi.getExecutor()))
                .collect(Collectors.toList());

        CompletableFuture.allOf(futures.toArray(new CompletableFuture[0])).join();
    }

    /**
     * Detects mutations to the session's aggregated system instructions or
     * active tool declarations (e.g. toggling toolkits or editing
     * {@code anahata.md}) and pushes a single atomic {@code contextUpdate}
     * containing only the changed preamble fields.
     */
    private void syncPreambleIfChanged() {
        if (!config.isSyncContextUpdatesLive()) {
            return;
        }
        List<String> instructions = agi.getContextManager().getSystemInstructions();
        long sysHash = computeStringsHash(instructions);
        long toolsHash = computeToolsHash();
        boolean sysChanged = (sysHash != lastSystemInstructionsHash);
        boolean toolsChanged = (toolsHash != lastToolsHash);
        if (!sysChanged && !toolsChanged) {
            return;
        }
        String joined = null;
        if (sysChanged) {
            lastSystemInstructionsHash = sysHash;
            String candidate = String.join("\n\n", instructions);
            if (!candidate.isBlank()) {
                joined = candidate;
            }
        }
        if (toolsChanged) {
            lastToolsHash = toolsHash;
        }
        if (joined != null || toolsChanged) {
            log.info("Detected Live preamble change (systemInstructionsChanged={}, toolsChanged={}). Sending contextUpdate.",
                    joined != null, toolsChanged);
            sendContextUpdate(joined, toolsChanged);
        }
    }

    /**
     * Computes a fast 64-bit FNV-1a hash over an ordered list of instruction
     * strings.
     *
     * @param strings The list of strings to hash.
     * @return The computed 64-bit hash.
     */
    private static long computeStringsHash(List<String> strings) {
        long hash = 0xcbf29ce484222325L;
        for (String s : strings) {
            if (s != null) {
                for (int i = 0; i < s.length(); i++) {
                    hash ^= s.charAt(i);
                    hash *= 0x100000001b3L;
                }
            }
            hash ^= 0x1f;
            hash *= 0x100000001b3L;
        }
        return hash;
    }

    /**
     * Computes a fast 64-bit FNV-1a hash over the currently active local and
     * server tool configuration.
     *
     * @return The computed 64-bit tools hash.
     */
    private long computeToolsHash() {
        List<String> sigs = new ArrayList<>();
        sigs.add("local=" + agi.getConfig().isLocalToolsEnabled());
        sigs.add("server=" + agi.getRequestConfig().isServerToolsEnabled());
        if (agi.getConfig().isLocalToolsEnabled()) {
            for (AbstractTool<?, ?> tool : agi.getToolManager().getEnabledTools()) {
                sigs.add(tool.getName() + ":" + tool.getDescription());
            }
        }
        return computeStringsHash(sigs);
    }
    /**
     * Evaluates an individual {@link ContextProvider} during a live round, updates its execution
     * telemetry, and atomically transmits its AI header and parts if non-empty.
     *
     * @param provider The context provider to evaluate.
     * @param execution The tracking descriptor exposed for UI indicator strips.
     */
    private void executeLiveContextProvider(ContextProvider provider, ContextProviderExecution execution) {
        if (!isActive()) {
            return;
        }
        execution.setStatus(ContextProviderExecution.Status.RUNNING);
        RagMessage subMessage = new RagMessage(agi);
        long start = System.currentTimeMillis();
        try {
            provider.populateMessage(subMessage);
            List<AbstractPart> parts = subMessage.getParts();
            long contentHash = ContextManager.computePartsHash(parts);
            String providerId = provider.getFullyQualifiedId();
            Long previousHash = lastTransmittedHashes.get(providerId);
            boolean changed = !parts.isEmpty() && (previousHash == null || previousHash != contentHash);
            execution.setContentChanged(changed);
            if (changed && isActive()) {
                execution.setStatus(ContextProviderExecution.Status.TRANSMITTING);
                transmitProviderBatch(provider, parts);
                lastTransmittedHashes.put(providerId, contentHash);
            } else if (parts.isEmpty()) {
                lastTransmittedHashes.remove(providerId);
            }
            long duration = System.currentTimeMillis() - start;
            int tokens = 0;
            if (agi.getSelectedModel() != null) {
                for (AbstractPart part : parts) {
                    tokens += part.getTokenCount();
                }
            }
            execution.setDurationMillis(duration);
            execution.setTokenCount(tokens);
            execution.setContentHash(contentHash);
            execution.setGeneratedParts(parts);
            execution.setStatus(ContextProviderExecution.Status.COMPLETED);
        } catch (Throwable e) {
            log.error("Error executing live context provider {}: {}", provider.getName(), e.getMessage(), e);
            execution.setDurationMillis(System.currentTimeMillis() - start);
            execution.setErrorMessage(e.getMessage());
            execution.setStatus(ContextProviderExecution.Status.FAILED);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Records preamble updates in the tally and delegates to
     * {@link #dispatchContextUpdate(String, boolean)}.</p>
     *
     * @param updatedSystemInstruction The updated system instruction string, or
     * {@code null} to leave unchanged.
     * @param includeTools {@code true} to include updated tool declarations.
     */
    @Override
    public void sendContextUpdate(String updatedSystemInstruction, boolean includeTools) {
        boolean hasSys = updatedSystemInstruction != null && !updatedSystemInstruction.isBlank();
        if (!isActive() || (!hasSys && !includeTools)) {
            return;
        }
        if (hasSys) {
            int tokens = Math.max(1, updatedSystemInstruction.length() / 4);
            tally.recordSystemInstructionUpdate(tokens);
        }
        dispatchContextUpdate(hasSys ? updatedSystemInstruction : null, includeTools);
    }

    /**
     * Transmits a complete batch of generated parts from an individual {@link ContextProvider}
     * atomically across the appropriate real-time channels using a fair {@link ReentrantLock}
     * to prevent interleaving.
     * <p>
     * Always emits the provider's AI header ({@link ContextProvider#getHeader()}) over the
     * real-time text channel first so pure-blob providers (such as {@code Screens} or {@code Webcam})
     * are unambiguously identified by the model before their binary frames arrive.
     * </p>
     *
     * @param provider The originating context provider.
     * @param parts The generated parts to transmit.
     */
    public void transmitProviderBatch(@NonNull ContextProvider provider, List<AbstractPart> parts) {
        if (!isActive() || parts == null || parts.isEmpty()) {
            return;
        }

        realtimeChannelLock.lock();
        try {
            String header = provider.getHeader();
            if (header != null && !header.isBlank()) {
                tally.recordText(header.length(), Math.max(1, header.length() / 4));
                dispatchRealtimeText(header);
            }
            for (AbstractPart part : parts) {
                if (part instanceof TextPart tp) {
                    String text = tp.getText();
                    if (text != null && !text.isBlank()) {
                        tally.recordText(text.length(), Math.max(1, text.length() / 4));
                        dispatchRealtimeText(text);
                    }
                } else if (part instanceof BlobPart bp) {
                    String mime = bp.getMimeType() != null ? bp.getMimeType().toLowerCase() : "";
                    byte[] data = bp.getData();
                    if (data == null || data.length == 0) {
                        continue;
                    }
                    if (mime.startsWith("image/")) {
                        tally.recordVideoFrame(258);
                        dispatchVideoFrame(data, mime);
                    } else if (mime.startsWith("audio/")) {
                        sendAudio(data);
                    } else if (mime.equals("application/pdf")) {
                        UserMessage docTurn = new UserMessage(agi);
                        docTurn.addPart(bp);
                        sendUserMessage(docTurn, false);
                    }
                }
            }
        } finally {
            realtimeChannelLock.unlock();
        }
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isActive() {
        return active && !closed.get();
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void close() {
        if (closed.compareAndSet(false, true)) {
            log.info("Closing live session: {}", getClass().getSimpleName());
            active = false;
            lastReportedPromptTokens = 0;
            lastCompressionResyncAtMs = 0L;
            stopContextRoundLoop();
            detachAllToolResponseListeners();
            synchronized (turnLock) {
                finalizeActiveModelMessage(false);
                resetTurnPointers();
            }
            disconnect();
            agi.getStatusManager().fireStatusChanged(AgiStatus.IDLE);
        }
    }

    /**
     * Replays prior conversation history messages into a freshly established live session
     * (with {@code turnComplete = false}) honoring {@link LiveSessionConfig} replay filters.
     *
     * @param messages The ordered prior conversation messages to seed into the live model.
     */
    protected abstract void dispatchHistoryReplay(List<AbstractMessage> messages);

    /**
     * Creates a new provider-specific {@link AbstractModelMessage} bound to this session.
     *
     * @return The newly instantiated model message.
     */
    protected abstract AbstractModelMessage<?> createModelMessage();

    /**
     * Dispatches non-turn-completing real-time text (such as context provider AI headers and
     * ambient telemetry text parts) across the provider-specific streaming channel.
     *
     * @param text The real-time text payload.
     */
    protected abstract void dispatchRealtimeText(String text);

    /**
     * Dispatches an image frame with its explicit MIME type across the provider-specific transport.
     * Defaults to {@link #dispatchVideoFrame(byte[])} for transports that only accept a single format.
     *
     * @param imageData The encoded image bytes.
     * @param mimeType The image MIME type (e.g. {@code image/png}, {@code image/jpeg}).
     */
    protected void dispatchVideoFrame(byte[] imageData, String mimeType) {
        dispatchVideoFrame(imageData);
    }

    /**
     * Dispatches raw 16kHz PCM audio bytes across the provider-specific transport.
     *
     * @param pcm16kData The 16kHz PCM audio bytes.
     */
    protected abstract void dispatchAudio(byte[] pcm16kData);

    /**
     * Dispatches a JPEG-encoded video frame across the provider-specific transport.
     *
     * @param jpegData The JPEG image bytes.
     */
    protected abstract void dispatchVideoFrame(byte[] jpegData);

    /**
     * Dispatches a discrete text prompt across the provider-specific transport.
     *
     * @param text The text string.
     */
    protected abstract void dispatchText(String text);

    /**
     * Dispatches an interactive user message turn across the provider-specific transport.
     *
     * @param userMessage The user message.
     * @param turnComplete Whether generation should start immediately.
     */
    protected abstract void dispatchUserMessage(UserMessage userMessage, boolean turnComplete);

    /**
     * Dispatches an executed tool response with its resolved scheduling strategy across the provider-specific transport.
     *
     * @param toolResponse The tool response.
     * @param effectiveScheduling The resolved scheduling strategy.
     */
    protected abstract void dispatchToolResponse(AbstractToolResponse<?> toolResponse, LiveResponseScheduling effectiveScheduling);

    /**
     * Dispatches updated system instructions and/or active tool declarations
     * across the provider-specific transport.
     *
     * @param includeTools {@code true} to transmit the refreshed active tool
     * declarations.
     * @param updatedSystemInstruction The updated system instruction string, or
     * {@code null} if unchanged.
     */
    protected abstract void dispatchContextUpdate(String updatedSystemInstruction, boolean includeTools);

    /**
     * Disconnects the underlying WebSocket or network connection.
     */
    protected abstract void disconnect();
}
