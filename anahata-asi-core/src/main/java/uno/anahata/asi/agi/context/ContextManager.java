/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.context;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicLong;
import java.util.stream.Collectors;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.exception.ExceptionUtils;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.core.CoreContextProvider;
import uno.anahata.asi.agi.message.AbstractMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;
import uno.anahata.asi.agi.message.BlobPart;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.message.TextPart;
import uno.anahata.asi.persistence.Rebindable;
import java.util.Locale;
import uno.anahata.asi.agi.message.ModelTextPart;
import uno.anahata.asi.agi.message.ThoughtSignatureStore;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.resource.ResourceRole;
import uno.anahata.asi.agi.tool.ToolExecutionStatus;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;

/**
 * The definitive manager for an Agi session's context in the V2 architecture.
 * <p>
 * This manager orchestrates the 'Working Memory' of Anahata, maintaining the 
 * conversation history, coordinating Retrieval-Augmented Generation (RAG), 
 * and enforcing context window limits via the {@link ContextWindowGarbageCollector}.
 * </p>
 * 
 * @author anahata
 */
@Slf4j
@Getter
public class ContextManager extends BasicPropertyChangeSource implements Rebindable {

    /**
     * The parent agi session.
     */
    private final Agi agi;

    /**
     * The canonical conversation history. Uses CopyOnWriteArrayList to allow
     * thread-safe iteration during background serialization (e.g., auto-save)
     * without blocking streaming updates.
     */
    private final List<AbstractMessage> history = new CopyOnWriteArrayList<>();

    /**
     * The specialized garbage collector for this context.
     */
    private final ContextWindowGarbageCollector garbageCollector = new ContextWindowGarbageCollector(this);

    /**
     * Counter for assigning unique, sequential IDs to messages.
     */
    private final AtomicLong messageIdCounter = new AtomicLong(0);

    /**
     * Counter for assigning unique, sequential IDs to parts.
     */
    private final AtomicLong partIdCounter = new AtomicLong(0);

    /**
     * List of registered context providers.
     */
    private final List<ContextProvider> providers = new ArrayList<>();

    /**
     * Registry of rolling content stability and execution metrics for all context providers.
     */
    private final Map<String, ProviderVolatilityRecord> volatilityStats = new LinkedHashMap<>();

    /**
     * Active provider execution descriptors for real-time UI telemetry and LED indicator monitoring.
     */
    private final List<ContextProviderExecution> activeExecutions = new CopyOnWriteArrayList<>();

    /**
     * The maximum number of tokens for the context window.
     */
    @Setter
    private int contextWindowSize;

    /**
     * Constructs a new ContextManager.
     *
     * @param agi The parent agi session.
     */
    public ContextManager(@NonNull Agi agi) {
        this.agi = agi;
    }

    /**
     * Initializes the manager and registers default providers.
     */
    public void init() {
        registerContextProvider(new CoreContextProvider(agi));
        registerContextProvider(agi.getToolManager());
        registerContextProvider(agi.getResourceManager());
    }

    /**
     * Clears the entire conversation history and resets all internal counters
     * to zero. Fires a property change event for the "history" property.
     */
    public void clear() {
        history.clear();
        messageIdCounter.set(0);
        partIdCounter.set(0);
        garbageCollector.clearLog();
        ThoughtSignatureStore.deleteAll(agi);
        log.info("ContextManager cleared for session {}", agi.getConfig().getSessionId());
        propertyChangeSupport.firePropertyChange("history", null, history);
    }

    /**
     * Resets the cached token counts on all messages and parts currently
     * resident in the conversation history, forcing a lazy, background recalculation.
     */
    public void resetTokenCounts() {
        history.forEach(AbstractMessage::resetTokenCounts);
    }
    /**
     * Registers a new context provider.
     *
     * @param provider The provider to register.
     */
    public void registerContextProvider(ContextProvider provider) {
        providers.add(provider);
        log.info("Registered context provider: {}", provider.getName());
    }

    /**
     * Gets the list of system instructions by processing all enabled providers.
     *
     * @return A list of formatted system instruction strings.
     */
    public List<String> getSystemInstructions() {
        List<String> allSystemInstructions = new ArrayList<>();

        for (ContextProvider rootProvider : providers) {
            for (ContextProvider provider : rootProvider.getFlattenedHierarchy(true)) {
                if (provider.isProviding()) {
                    try {
                        List<String> instructions = provider.getSystemInstructions();
                        if (!instructions.isEmpty()) {
                            allSystemInstructions.add(provider.getHeader());
                            allSystemInstructions.addAll(instructions);
                        }
                    } catch (Exception e) {
                        log.error("Error executing system instruction provider: {}", provider.getName(), e);
                        allSystemInstructions.add("Exception getting content from system instructions provider: " + provider.getName()
                                + "\n" + ExceptionUtils.getStackTrace(e));
                    }
                }
            }
        }

        return allSystemInstructions;
    }

    /**
     * Collects all effectively providing context providers across the registered provider hierarchy
     * in canonical traversal order.
     *
     * @return The flat list of active, providing context providers.
     */
    public List<ContextProvider> getActiveProviders() {
        List<ContextProvider> activeProviders = new ArrayList<>();
        for (ContextProvider rootProvider : providers) {
            for (ContextProvider provider : rootProvider.getFlattenedHierarchy(true)) {
                if (provider.isProviding()) {
                    activeProviders.add(provider);
                }
            }
        }
        return activeProviders;
    }

    /**
     * Replaces the current batch of active provider execution trackers and fires a property change event
     * so UI indicator strips update reactively.
     *
     * @param executions The new execution tracking descriptors for the current turn or live round.
     */
    public void setActiveExecutions(List<ContextProviderExecution> executions) {
        synchronized (activeExecutions) {
            activeExecutions.clear();
            if (executions != null && !executions.isEmpty()) {
                activeExecutions.addAll(executions);
            }
        }
        propertyChangeSupport.firePropertyChange("activeExecutions", null, getActiveExecutions());
    }

    /**
     * Builds the final, filtered list of messages to be sent to the API, assembling
     * Zone 1 (Stable Prefix), Zone 2 (Conversation History), and Zone 3 (Ephemeral Suffix),
     * recording provider volatility statistics for this turn.
     *
     * @return The filtered list of messages.
     */
    public List<AbstractMessage> buildVisibleHistory() {
        return buildVisibleHistory(true);
    }

    /**
     * Builds the final, filtered list of messages to be sent to the API, assembling
     * Zone 1 (Stable Prefix), Zone 2 (Conversation History), and Zone 3 (Ephemeral Suffix).
     *
     * @param recordVolatility Whether unchanged providers should increment their
     * {@code turnsUnchanged} stability counters (set to {@code false} on API retries
     * to prevent false promotion of volatile providers into Zone 1).
     * @return The filtered list of messages.
     */
    public List<AbstractMessage> buildVisibleHistory(boolean recordVolatility) {
        List<ContextProvider> activeProviders = getActiveProviders();

        RagExecutionMode mode = agi.getConfig().getRagExecutionMode();
        AbstractModel model = agi.getSelectedModel();
        List<ProviderRagResult> results = new ArrayList<>();

        List<ContextProviderExecution> executions = new ArrayList<>();
        Map<String, ContextProviderExecution> executionMap = new LinkedHashMap<>();
        for (ContextProvider p : activeProviders) {
            ContextProviderExecution exec = new ContextProviderExecution(p);
            executions.add(exec);
            executionMap.put(p.getFullyQualifiedId(), exec);
        }
        setActiveExecutions(executions);

        if (mode == RagExecutionMode.PARALLEL && !activeProviders.isEmpty()) {
            List<CompletableFuture<ProviderRagResult>> futures = activeProviders.stream()
                    .map(p -> CompletableFuture.supplyAsync(() -> executeProvider(p, model, executionMap.get(p.getFullyQualifiedId()), recordVolatility), agi.getExecutor()))
                    .collect(Collectors.toList());

            try {
                CompletableFuture.allOf(futures.toArray(new CompletableFuture[0])).join();
            } catch (Throwable t) {
                futures.forEach(f -> f.cancel(true));
                if (t.getCause() instanceof InterruptedException || t instanceof InterruptedException) {
                    Thread.currentThread().interrupt();
                    throw new RuntimeException("RAG message generation interrupted", t);
                }
                log.warn("Exception during concurrent RAG generation: {}", t.getMessage());
            }

            for (CompletableFuture<ProviderRagResult> future : futures) {
                results.add(future.join());
            }
        } else {
            for (ContextProvider provider : activeProviders) {
                results.add(executeProvider(provider, model, executionMap.get(provider.getFullyQualifiedId()), recordVolatility));
            }
        }

        int promotionTurns = agi.getConfig().getStabilityPromotionTurns();
        List<ProviderRagResult> prefixResults = new ArrayList<>();
        List<ProviderRagResult> suffixResults = new ArrayList<>();

        for (ProviderRagResult res : results) {
            PromptZonePreference pref = res.provider().getPromptZonePreference();
            int turnsUnchanged = res.record() != null ? res.record().getTurnsUnchanged() : 0;

            boolean placeInPrefix = (pref == PromptZonePreference.BEFORE_HISTORY)
                    || (pref == PromptZonePreference.AUTO && turnsUnchanged >= promotionTurns);

            if (placeInPrefix) {
                prefixResults.add(res);
            } else {
                suffixResults.add(res);
            }
        }

        // Sort prefixResults by turnsUnchanged DESC to ensure the most stable context sits at the head
        prefixResults.sort(Comparator.comparingInt((ProviderRagResult r) -> r.record() != null ? r.record().getTurnsUnchanged() : 0).reversed());

        List<AbstractMessage> visibleHistory = new ArrayList<>();

        // Zone 1: Prompt Prefix (Before History)
        RagMessage beforeHistory = buildBeforeHistoryRagMessage(prefixResults);
        if (!beforeHistory.getParts().isEmpty()) {
            visibleHistory.add(beforeHistory);
        }

        // Zone 2: Conversation History
        visibleHistory.addAll(history);

        // Zone 3: Prompt Suffix (After History)
        RagMessage afterHistory = buildAfterHistoryRagMessage(suffixResults, results);
        if (!afterHistory.getParts().isEmpty()) {
            visibleHistory.add(afterHistory);
        }

        log.debug("Built visible history with {} messages (total history: {})", visibleHistory.size(), history.size());
        return visibleHistory;
    }

    /**
     * Builds Zone 1 (Stable Prefix) RAG message containing pre-history workspace context.
     *
     * @param prefixResults The evaluated provider results routed to Zone 1.
     * @return The populated prefix RagMessage.
     */
    public RagMessage buildBeforeHistoryRagMessage(List<ProviderRagResult> prefixResults) {
        RagMessage prefix = new RagMessage(agi);
        if (prefixResults.isEmpty()) {
            return prefix;
        }
        prefix.addTextPart("--- **ANAHATA ASI FRAMEWORK: WORKSPACE CONTEXT (PROMPT PREFIX)** ---\n"
                + "[Runtime Topology: This message is synthetically positioned at index 0 (before conversation history) to maximize KV cache hits for stable workspace context.\n"
                + "CRITICAL LIFECYCLE AWARENESS: This content was freshly evaluated and generated by the Anahata runtime during the AWAKENING_KUNDALINI phase, AFTER all tool executions on the previous turn completed. "
                + "Even though it sits before conversation history in prompt layout, its contents represent the latest, real-time state of active ContextProviders and managed resources.\n"
                + "This is NOT direct input from the human user. Never greet, acknowledge, or reply to this framework message; focus your response on the user's prompt.]");

        for (ProviderRagResult res : prefixResults) {
            for (AbstractPart part : res.parts()) {
                part.setMessage(null);
                prefix.addPart(part);
            }
        }
        return prefix;
    }

    /**
     * Builds Zone 3 (Ephemeral Suffix) RAG message containing post-history telemetry and the execution table.
     *
     * @param suffixResults The evaluated provider results routed to Zone 3.
     * @param allResults All evaluated provider results for compiling the telemetry summary table.
     * @return The populated suffix RagMessage.
     */
    public RagMessage buildAfterHistoryRagMessage(List<ProviderRagResult> suffixResults, List<ProviderRagResult> allResults) {
        RagMessage suffix = new RagMessage(agi);
        suffix.addTextPart("--- **ANAHATA ASI FRAMEWORK: LIVE TURN TELEMETRY (PROMPT SUFFIX)** ---\n"
                + "[Runtime Topology: This message is synthetically positioned at the terminal end of the prompt (after conversation history) to isolate volatile telemetry, preventing real-time metrics from invalidating the prompt prefix cache.\n"
                + "CRITICAL LIFECYCLE AWARENESS: This content was evaluated by the Anahata runtime during the AWAKENING_KUNDALINI phase, immediately prior to model invocation. "
                + "It contains ephemeral environment telemetry, live process states, active tool execution context, and the terminal provider execution telemetry table.\n"
                + "This is NOT direct input from the human user. Never greet, acknowledge, or reply to this framework message; focus your response on the user's prompt.]");

        for (ProviderRagResult res : suffixResults) {
            for (AbstractPart part : res.parts()) {
                part.setMessage(null);
                suffix.addPart(part);
            }
        }

        // Telemetry Table at the absolute terminal tail
        StringBuilder table = new StringBuilder("\n### Context Provider Execution Telemetry\n");
        table.append("| Provider | Zone | Stable Turns | Duration | Tokens |\n");
        table.append("|---|---|---|---|---|\n");
        int promotionTurns = agi.getConfig().getStabilityPromotionTurns();
        for (ProviderRagResult res : allResults) {
            PromptZonePreference pref = res.provider().getPromptZonePreference();
            int turnsUnchanged = res.record() != null ? res.record().getTurnsUnchanged() : 0;
            boolean inPrefix = (pref == PromptZonePreference.BEFORE_HISTORY)
                    || (pref == PromptZonePreference.AUTO && turnsUnchanged >= promotionTurns);
            String zone = inPrefix ? "ZONE 1 (PREFIX)" : "ZONE 3 (SUFFIX)";
            long dur = res.record() != null ? res.record().getLastDurationMillis() : 0;
            int tok = res.record() != null ? res.record().getLastTokenCount() : 0;
            table.append(String.format(Locale.US, "| %s | %s | %d | %dms | %,d |\n",
                    res.provider().getName(), zone, turnsUnchanged, dur, tok));
        }
        suffix.addTextPart(table.toString());

        return suffix;
    }

    /**
     * Constructs a legacy RAG message aggregating all active context providers.
     *
     * @return A fully populated RagMessage.
     */
    public RagMessage buildRagMessage() {
        long ts = System.currentTimeMillis();
        List<ContextProvider> activeProviders = getActiveProviders();
        AbstractModel model = agi.getSelectedModel();
        List<ProviderRagResult> results = new ArrayList<>();
        for (ContextProvider provider : activeProviders) {
            results.add(executeProvider(provider, model));
        }
        RagMessage msg = buildAfterHistoryRagMessage(results, results);
        log.info("buildRagMessage took {} ms.", System.currentTimeMillis() - ts);
        return msg;
    }

    /**
     * Executes an individual context provider in complete isolation, populating a thread-confined
     * sub-message, measuring duration and token counts safely without concurrency hazards.
     *
     * @param provider The context provider to execute.
     * @param model The active model for token counting, or null.
     * @param execution The active execution tracking descriptor, or null.
     * @param recordVolatility Whether unchanged content should advance {@code turnsUnchanged}.
     * @return The populated result descriptor.
     */
    private ProviderRagResult executeProvider(ContextProvider provider, AbstractModel model, ContextProviderExecution execution, boolean recordVolatility) {
        if (execution != null) {
            execution.setStatus(ContextProviderExecution.Status.RUNNING);
        }
        RagMessage subMessage = new RagMessage(agi);
        long start = System.currentTimeMillis();
        try {
            if (provider instanceof Resource res && res.getRole() == ResourceRole.SYSTEM_INSTRUCTION) {
                if (execution != null) {
                    execution.setDurationMillis(System.currentTimeMillis() - start);
                    execution.setTokenCount(0);
                    execution.setContentHash(0L);
                    execution.setGeneratedParts(Collections.emptyList());
                    execution.setStatus(ContextProviderExecution.Status.COMPLETED);
                }
                return new ProviderRagResult(provider, Collections.emptyList(), null);
            }
            subMessage.addTextPart(provider.getHeader());
            provider.populateMessage(subMessage);
            long duration = System.currentTimeMillis() - start;

            int tokens = 0;
            if (model != null) {
                for (AbstractPart part : subMessage.getParts()) {
                    tokens += part.getTokenCount();
                }
            }

            // 64-bit FNV-1a content hash of generated parts
            long contentHash = computePartsHash(subMessage.getParts());
            String key = provider.getFullyQualifiedId() + ":rag";

            ProviderVolatilityRecord record;
            synchronized (volatilityStats) {
                record = volatilityStats.get(key);
                if (record == null) {
                    record = ProviderVolatilityRecord.builder()
                            .lastContentHash(contentHash)
                            .turnsUnchanged(0)
                            .lastModified(System.currentTimeMillis())
                            .lastDurationMillis(duration)
                            .lastTokenCount(tokens)
                            .build();
                    volatilityStats.put(key, record);
                } else {
                    if (record.getLastContentHash() == contentHash && contentHash != 0L) {
                        if (recordVolatility) {
                            record.setTurnsUnchanged(record.getTurnsUnchanged() + 1);
                        }
                    } else {
                        record.setTurnsUnchanged(0);
                        record.setLastContentHash(contentHash);
                        record.setLastModified(System.currentTimeMillis());
                    }
                    record.setLastDurationMillis(duration);
                    record.setLastTokenCount(tokens);
                }
            }

            if (execution != null) {
                execution.setDurationMillis(duration);
                execution.setTokenCount(tokens);
                execution.setContentHash(contentHash);
                execution.setGeneratedParts(subMessage.getParts());
                execution.setStatus(ContextProviderExecution.Status.COMPLETED);
            }

            return new ProviderRagResult(provider, subMessage.getParts(), record);
        } catch (Throwable e) {
            log.error("Error populating rag message for provider: {}", provider.getName(), e);
            if (execution != null) {
                execution.setDurationMillis(System.currentTimeMillis() - start);
                execution.setErrorMessage(e.getMessage());
                execution.setStatus(ContextProviderExecution.Status.FAILED);
            }
            subMessage.addTextPart("\nError populating rag message for provider: " + provider.getName()
                    + "\n" + ExceptionUtils.getStackTrace(e));
            return new ProviderRagResult(provider, subMessage.getParts(), null);
        }
    }

    /**
     * Executes an individual context provider in complete isolation without an execution tracker.
     *
     * @param provider The context provider to execute.
     * @param model The active model for token counting, or null.
     * @return The populated result descriptor.
     */
    private ProviderRagResult executeProvider(ContextProvider provider, AbstractModel model) {
        return executeProvider(provider, model, null, false);
    }

    /**
     * Computes a fast 64-bit FNV-1a hash over all text and binary content across parts.
     *
     * @param parts The list of parts to hash.
     * @return The 64-bit FNV-1a hash.
     */
    public static long computePartsHash(List<AbstractPart> parts) {
        long hash = 0xcbf29ce484222325L;
        for (AbstractPart part : parts) {
            if (part instanceof TextPart tp) {
                String text = tp.getText();
                if (text != null) {
                    for (int i = 0; i < text.length(); i++) {
                        hash ^= text.charAt(i);
                        hash *= 0x100000001b3L;
                    }
                }
            } else if (part instanceof BlobPart bp) {
                byte[] data = bp.getData();
                if (data != null) {
                    for (byte b : data) {
                        hash ^= (b & 0xff);
                        hash *= 0x100000001b3L;
                    }
                }
            }
        }
        return hash;
    }

    /**
     * Immutable result descriptor capturing the output parts and volatility record
     * populated by an individual {@link ContextProvider} during RAG assembly.
     */
    private record ProviderRagResult(
            ContextProvider provider,
            List<AbstractPart> parts,
            ProviderVolatilityRecord record
    ) {}

    /**
     * The definitive method for adding any message to the agi history.
     *
     * @param message The message to add.
     */
    public void addMessage(AbstractMessage message) {
        addMessageInternal(message);
        hardPrune();
    }

    /**
     * Assigns sequential IDs to the message and all its parts.
     *
     * @param msg The message to identify.
     */
    private void identifyMessage(AbstractMessage msg) {
        if (msg.getSequentialId() == 0) {
            msg.setSequentialId(messageIdCounter.incrementAndGet());
        }
        for (AbstractPart part : msg.getParts()) {
            identifyPart(part);
        }
    }

    /**
     * Assigns a sequential ID to a single part if it doesn't already have one.
     *
     * @param part The part to identify.
     */
    public void identifyPart(AbstractPart part) {
        if (part.getSequentialId() == 0) {
            part.setSequentialId(partIdCounter.incrementAndGet());
        }
    }

    /**
     * Adds a message to the history without triggering hard pruning.
     *
     * @param message The message to add.
     */
    private void addMessageInternal(AbstractMessage message) {
        if (!history.contains(message)) {
            identifyMessage(message);
            log.info("Adding message {} to history", message.getSequentialId());
            history.add(message);
        }
        propertyChangeSupport.firePropertyChange("history", null, history);
    }

    /**
     * Removes a message from the history.
     * <p>
     * If the message being removed is currently the active turn message, this
     * clears the active turn message reference and re-checks tool prompt
     * completion.
     * </p>
     *
     * @param message The message to remove.
     */
    public void removeMessage(AbstractMessage message) {
        if (history.remove(message)) {
            message.deleteThoughtSignatures();
            log.info("Removed message {} from history.", message.getSequentialId());
            if (agi.getActiveTurnMessage() == message) {
                log.info("Removed message {} was the activeTurnMessage. Clearing activeTurnMessage.", message.getSequentialId());
                agi.setActiveTurnMessage(null);
                agi.checkToolPromptCompletion();
            }
            propertyChangeSupport.firePropertyChange("history", null, history);
        }
    }

    /**
     * Performs a hard prune on the entire agi history. In the strict atomic
     * model, messages stay structurally intact until all their parts are
     * collectable.
     */
    private void hardPrune() {
        List<AbstractMessage> toRemove = history.stream()
                .filter(AbstractMessage::isGarbageCollectable)
                .collect(Collectors.toList());

        for (AbstractMessage msg : toRemove) {
            log.info("Garbage collecting message turn {} ({} tokens recycled)", msg.getSequentialId(), msg.getTokenCount(true));
            garbageCollector.recordCollection(msg);
            history.remove(msg);
            msg.deleteThoughtSignatures();
        }

        if (!toRemove.isEmpty()) {
            propertyChangeSupport.firePropertyChange("history", null, history);
        }
    }

    /**
     * Gets the complete, canonical conversation history for this session.
     *
     * @return A synchronized, unmodifiable list of all messages.
     */
    public List<AbstractMessage> getHistory() {
        return Collections.unmodifiableList(history);
    }

    /**
     * Selects trailing conversation history messages from {@code targetAgi}
     * walking backwards from the most recent message until {@code maxTokens} is
     * reached ({@code 0} = all qualifying messages), honoring the supplied part
     * filters.
     * <p>
     * Shared by both full-duplex Live history replay and
     * {@link uno.anahata.asi.toolkit.ChildAgiContextProvider}.</p>
     *
     * @param includeToolCalls Whether completed tool call/response pairs count
     * toward eligibility and token budget.
     * @param maxTokens Maximum token budget walking backwards from the newest
     * message ({@code 0} selects all).
     * @param targetAgi The AGI session whose canonical history should be
     * sliced.
     * @param includeThoughts Whether model reasoning thought parts count toward
     * eligibility and token budget.
     * @param includeMedia Whether binary {@link BlobPart} attachments count
     * toward eligibility and token budget.
     * @return Chronologically ordered list of selected trailing messages.
     */
    public static List<AbstractMessage> selectTrailingHistory(Agi targetAgi, int maxTokens, boolean includeToolCalls, boolean includeThoughts, boolean includeMedia) {
        List<AbstractMessage> history = targetAgi.getContextManager().getHistory();
        if (history.isEmpty()) {
            return Collections.emptyList();
        }
        boolean includePruned = targetAgi.getRequestConfig().isIncludePruned();
        List<AbstractMessage> selected = new ArrayList<>();
        int accumulatedTokens = 0;
        for (int i = history.size() - 1; i >= 0; i--) {
            AbstractMessage msg = history.get(i);
            int msgTokens = estimateMessageTokens(msg, includePruned, includeToolCalls, includeThoughts, includeMedia);
            if (msgTokens <= 0) {
                continue;
            }
            if (maxTokens > 0 && accumulatedTokens + msgTokens > maxTokens && !selected.isEmpty()) {
                break;
            }
            selected.add(msg);
            accumulatedTokens += msgTokens;
        }
        Collections.reverse(selected);
        return selected;
    }

    /**
     * Estimates the token contribution of an individual historical message
     * under explicit part-inclusion filters.
     *
     * @param includePruned Whether effectively pruned parts are included.
     * @param includeToolCalls Whether completed tool calls are included.
     * @param message The message to evaluate.
     * @param includeThoughts Whether model thought parts are included.
     * @param includeMedia Whether binary {@link BlobPart}s are included.
     * @return Estimated token count for qualifying parts, or {@code 0} if no
     * parts qualify.
     */
    public static int estimateMessageTokens(AbstractMessage message, boolean includePruned, boolean includeToolCalls, boolean includeThoughts, boolean includeMedia) {
        int tokens = 0;
        for (AbstractPart part : message.getParts(includePruned)) {
            if (part instanceof ModelTextPart mtp && mtp.isThought() && !includeThoughts) {
                continue;
            }
            if (part instanceof AbstractToolCall<?, ?> call) {
                if (!includeToolCalls) {
                    continue;
                }
                ToolExecutionStatus st = call.getResponse().getStatus();
                if (st == ToolExecutionStatus.PENDING || st == ToolExecutionStatus.EXECUTING) {
                    continue;
                }
            }
            if (part instanceof BlobPart && !includeMedia) {
                continue;
            }
            tokens += Math.max(1, part.getTokenCount());
        }
        return tokens;
    }
    /**
     * Gets the current total token count of all parts in the context.
     *
     * @return The total token count.
     */
    public int getLastTotalTokenCount() {
        return agi.getLastTotalTokenCount();
    }

    /**
     * Gets the effective maximum number of tokens allowed in the context window
     * for the currently selected model and session configuration.
     *
     * @return The effective token threshold.
     */
    public int getTokenThreshold() {
        return agi.getConfig().getEffectiveTokenThreshold();
    }
}
