# Anahata ASI Toolkit & Skills Specification (`anahata-skills.md`)

This document is the authoritative developer specification and AI skills handbook for designing, implementing, and maintaining **Anahata Toolkits (`@AgiToolkit`)**, **Agentic Tools (`@AgiTool`)**, **Context Providers (`ContextProvider`)**, and **Custom UI Strategies** across all host environments (NetBeans Platform, IntelliJ IDEA, and Standalone Desktop).

When building custom capabilities for Anahata ASI, developers or AI sub-agents can load this document directly into active context as a managed URL resource:
```java
// Load into active session context via URL
Resources.loadResources(["https://asi.anahata.uno/anahata-skills.md"]);
```

---

## 1. Architectural Foundations

Anahata ASI is a pure-Java, model-agnostic artificial super intelligence framework. Tool calling in Anahata is **domain-driven, type-safe, and fully governed**:

1. **Typed Java Methods over Raw Scripting**:
   - In Anahata, tools are standard Java methods annotated with `@AgiTool` residing within an `@AgiToolkit` class.
   - The framework reflects over method signatures, parameter annotations (`@AgiToolParam`), and domain POJOs/Records, generating OpenAPI 3-compliant JSON schemas via `SchemaProvider`.
   - The LLM receives standard JSON schemas and returns structured tool call requests. The framework validates arguments, executes the Java method, and marshals results back to the model.
2. **Dynamic Scripting vs. Domain Toolkits**:
   - Dynamic compilation (`DesktopJava`, `NbJava`) is strictly an optional development and ad-hoc scripting tool.
   - For mission-critical, enterprise, financial, or legal systems (e.g., Trust Accounting, ERP, Medical Records), dynamic execution should remain disabled or restricted. Domain capabilities must be exposed through hardened, compiled `@AgiToolkit` classes that delegate directly to existing business services.
3. **Session State Persistence (Kryo)**:
   - Anahata automatically serializes the entire `Agi` session graph (messages, resources, toolkits, telemetry) to `.kryo` binary files on disk on every turn.
   - Any non-serializable fields (database connections, network sockets, thread pools, Swing listeners) **must be marked `transient`** and recovered during lifecycle hooks.
4. **Reactive Property Change Notifications**:
   - Toolkits and context providers implement `PropertyChangeSource` and fire `PropertyChangeEvent`s so the host UI (e.g. `JXTreeTable`, cards dashboard, status indicators) updates live without polling or manual refreshes.

---

## 2. Kryo Serialization & The Two-Stage Deserialization Lifecycle

Anahata passivates and serializes the entire `Agi` session graph to a `.kryo` binary file in `~/.anahata/asi/<host>/sessions/` on every turn and after tool runs. To maintain clean state without memory leaks or corrupted sessions, you must master the serialization rules:

### 2.1. The `transient` Rule
Fields marked with the Java `transient` keyword are **strictly skipped by Kryo during serialization**.
* **Must be `transient`**:
  * Sockets, HTTP clients (`HttpClient`), open files, streams.
  * Thread pools, `ExecutorService`, background `Future<?>` tasks.
  * Database connections (`Connection`, connection pools).
  * Swing / AWT components, frames, dialogs, and UI listeners.
  * `PropertyChangeSupport` instances.
* **Should NOT be `transient` (Persisted State)**:
  * Business identifiers (e.g. `activeMatterId`, `currentStationUrl`).
  * User preferences and toggle flags.
  * Counters, audit identifiers, and persistent metrics.

### 2.2. Stage 1: `rebind()` (Early-Stage Local Recovery)
Declared in the `uno.anahata.asi.persistence.Rebindable` interface.
- **Trigger**: Invoked by Kryo's `RebindableWrapperSerializer` *immediately* as soon as your specific object is deserialized, **before** the rest of the session graph or the parent container is built.
- **Rule**: Strictly reserved for re-instantiating local transient fields.
- **CRITICAL**: Always call `super.rebind()` first!
  > [!NOTE]
  > **Zero Boilerplate for `PropertyChangeSupport`:**  
  > `AnahataToolkit` and `BasicPropertyChangeSource` already re-instantiate `this.propertyChangeSupport = new PropertyChangeSupport(this)` automatically in their own `rebind()`! You do **NOT** need to write that line in your toolkits. Subclasses only use `rebind()` to reset their own custom transient fields.
- Never call `getAsiContainer()`, `getAgi()`, or sibling toolkits inside `rebind()` because those external objects are not yet bound.

```java
@Override
public void rebind() {
    super.rebind(); // CRITICAL: Always call super.rebind() first!
    // propertyChangeSupport is ALREADY re-instantiated by super.rebind().
    // You only reset your own custom transient fields here:
    this.httpClient = null; // Will be lazily recreated on first call
}
```

### 2.3. Stage 2: `postActivate()` (Late-Stage Environmental Recovery)
Declared in `AnahataToolkit`.
- **Trigger**: Invoked by the framework *after* the entire `Agi` session graph is fully reconstructed and authoritatively bound to the host `AsiContainer` via `bindToContainer()`.
- **Rule**: The safe, authoritative place to run recovery logic that depends on:
  - The parent `Agi` session (`getAgi()`) and container (`getAsiContainer()`).
  - Sibling toolkits via `getToolkit(OtherToolkit.class)`.
  - Re-establishing database connections or resuming background playback tasks.

```java
@Override
public void postActivate() {
    super.postActivate(); // Always call super.postActivate()
    // Safe to look up sibling services, container attributes, or restart streams
    if (this.playing && this.currentStationUrl != null) {
        start(this.currentStationUrl);
    }
}
```

---

## 3. Reactive UI Updates via `PropertyChangeSource`

Every `AnahataToolkit` extends `ToolContext` and implements `PropertyChangeSource`:
```java
protected transient PropertyChangeSupport propertyChangeSupport = new PropertyChangeSupport(this);
```

### 3.1. Why `propertyChangeSupport` MUST be `transient`
If `propertyChangeSupport` was serialized, Kryo would attempt to serialize all attached Swing listeners (e.g., `AgiPanel`, `ContextTreeTableModel`, `JXTreeTable`). This would either fail with `NotSerializableException` or corrupt the session with stale, detached UI instances after an IDE reload! `super.rebind()` cleanly recreates a fresh `PropertyChangeSupport` instance upon deserialization.

### 3.2. Firing Events on Domain State Changes
Whenever an `@AgiTool` method or background event mutates state that the user or UI observes, always fire a property change event:
```java
public void setSelectedOutputDevice(AudioDevice device) {
    AudioDevice old = this.selectedOutputDevice;
    if (!Objects.equals(old, device)) {
        this.selectedOutputDevice = device;
        propertyChangeSupport.firePropertyChange("selectedOutputDevice", old, device);
    }
}
```

### 3.3. Thread Safety & EDT Dispatch
Host UI components attach listeners using `EdtPropertyChangeListener`, ensuring that even when a tool executes on a background AI worker thread, the UI listener is dispatched safely on the Swing Event Dispatch Thread (EDT).

---

## 4. Standard Toolkit Blueprint & Method Sequencing

Every custom toolkit must extend `uno.anahata.asi.agi.tool.AnahataToolkit` and follow this exact method order:

```java
package com.mycompany.app.toolkit;

import java.io.IOException;
import java.nio.file.Path;
import java.util.Collections;
import java.util.List;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.tool.AgiTool;
import uno.anahata.asi.agi.tool.AgiToolParam;
import uno.anahata.asi.agi.tool.AgiToolkit;
import uno.anahata.asi.agi.tool.AnahataToolkit;
import uno.anahata.asi.agi.tool.ToolPermission;
import uno.anahata.asi.agi.tool.AgiToolException;

/**
 * Enterprise legal matter management and trust accounting toolkit.
 */
@Slf4j
@AgiToolkit("Enterprise Legal Practice and Trust Accounting Management Toolkit.")
public class MatterToolkit extends AnahataToolkit {

    // Persistent state: Automatically preserved by Kryo across turns and restarts
    private String activeMatterId;

    // Transient state: Skipped by Kryo, restored in lifecycle hooks
    private transient MatterService matterService;

    // =========================================================================
    // 1. Lifecycle Hooks: rebind() and postActivate()
    // =========================================================================

    /**
     * {@inheritDoc}
     * <p>Early stage: Rebinds parent state and clears custom transient variables.</p>
     */
    @Override
    public void rebind() {
        super.rebind(); // CRITICAL: Always call super.rebind() first!
        // No need to recreate propertyChangeSupport — super.rebind() already does that!
    }

    /**
     * {@inheritDoc}
     * <p>Late stage: Connects to matter service after the container is bound.</p>
     */
    @Override
    public void postActivate() {
        super.postActivate();
        this.matterService = MatterServiceLocator.getService();
    }

    // =========================================================================
    // 2. Prompt Augmentation: getSystemInstructions() & populateMessage()
    // =========================================================================

    /**
     * {@inheritDoc}
     * <p>Contributes modular system instructions for legal matter compliance.</p>
     */
    @Override
    public List<String> getSystemInstructions() {
        return Collections.singletonList(
            "### Matter & Trust Accounting Rules\n" +
            "- Always verify trust ledger balance before proposing any disbursement.\n" +
            "- Never initiate transactions on closed or archived legal matters."
        );
    }

    /**
     * {@inheritDoc}
     * <p>Injects live matter status and trust balance into the RAG workspace context.</p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        StringBuilder sb = new StringBuilder("## Matter Telemetry\n");
        sb.append("- **Active Matter**: ").append(activeMatterId != null ? activeMatterId : "None Selected").append("\n");
        if (activeMatterId != null && matterService != null) {
            sb.append("- **Trust Balance**: ").append(matterService.getTrustBalanceFormatted(activeMatterId)).append("\n");
        }
        ragMessage.addTextPart(sb.toString());
    }

    // =========================================================================
    // 3. @AgiTool Methods (Public Actions)
    // =========================================================================

    /**
     * Queries high-level summary and trust ledger balance for a matter.
     *
     * @param matterId The matter identifier.
     * @return The matter summary DTO.
     * @throws Exception If matter lookup fails.
     */
    @AgiTool(value = "Retrieves high-level summary and trust ledger balance for a matter.", permission = ToolPermission.APPROVE_ALWAYS)
    public MatterSummary getMatterSummary(
            @AgiToolParam(value = "The unique matter identifier (e.g. 'MAT-2026-001').", required = true) String matterId) throws Exception {
        
        log("Loading matter summary for: " + matterId); // Appears in UI 'Logs' tab
        MatterSummary summary = matterService.findSummary(matterId);
        
        String oldMatter = this.activeMatterId;
        this.activeMatterId = matterId;
        propertyChangeSupport.firePropertyChange("activeMatterId", oldMatter, matterId);
        
        return summary;
    }

    /**
     * Transfers funds from client trust ledger to business account for billed fees.
     *
     * @param matterId The target matter ID.
     * @param amountCents The amount in cents.
     * @param invoiceRef The invoice reference number.
     * @return Transaction confirmation report.
     * @throws Exception If transfer validation or execution fails.
     */
    @AgiTool(value = "Transfers funds from client trust ledger to business account for billed fees.", permission = ToolPermission.PROMPT)
    public String transferTrustToBusiness(
            @AgiToolParam(value = "The target matter ID.", required = true) String matterId,
            @AgiToolParam(value = "The amount in cents.", required = true) long amountCents,
            @AgiToolParam(value = "The invoice reference number.", required = true) String invoiceRef) throws Exception {
        
        if (amountCents <= 0) {
            error("Validation error: Transfer amount must be strictly positive.");
            throw new AgiToolException("Invalid transfer amount: " + amountCents);
        }

        log("Executing trust transfer of " + amountCents + " cents for invoice " + invoiceRef);
        TransactionReceipt receipt = matterService.transferFunds(matterId, amountCents, invoiceRef);

        // Attach receipt artifact directly to the tool response!
        Path pdfPath = receipt.generatePdfReceipt();
        addAttachment(pdfPath);

        return "Transfer successful. Transaction ID: " + receipt.getTransactionId();
    }

    // =========================================================================
    // 4. Helper Methods & Private Implementation
    // =========================================================================

    public String getActiveMatterId() {
        return activeMatterId;
    }
}
```

---

## 5. Standalone Context Providers & Hierarchies

Not every context contributor is a toolkit with executable methods. Anahata supports pure **Context Providers** (`ContextProvider`) that act as ambient sensors or telemetry feeders.

### 5.1. Implementing a Standalone Context Provider
Extend `BasicContextProvider` to inherit standard identification, hierarchy, and property change support:

```java
package com.mycompany.app.context;

import uno.anahata.asi.agi.context.BasicContextProvider;
import uno.anahata.asi.agi.context.PromptZonePreference;
import uno.anahata.asi.agi.message.RagMessage;

public class DatabaseStatusContextProvider extends BasicContextProvider {

    public DatabaseStatusContextProvider() {
        super("db-status", "Database Status", "Monitors active connection pool health.");
        // Set prompt zone preference: stable context can promote to Zone 1
        setPromptZonePreference(PromptZonePreference.AUTO);
    }

    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        int active = PoolManager.getActiveConnections();
        int idle = PoolManager.getIdleConnections();
        ragMessage.addTextPart(String.format("### Database Pool Health\n- Active: %,d | Idle: %,d\n", active, idle));
    }
}
```

### 5.2. Child Providers (`childrenProviders`) & Dynamic Trees
Toolkits and parent providers can expose dynamic sub-providers (e.g. `NbTerminal` manages `TerminalTab`s, `Screens` manages displays/regions, `ResourceManager` manages `Resource`s and `DirectoryTreeContextProvider`s):
* In `AnahataToolkit`, the child list is protected:
  ```java
  protected List<ContextProvider> childrenProviders = new CopyOnWriteArrayList<>();
  ```
* **Why `CopyOnWriteArrayList`?**  
  UI threads or background events may register or remove children (e.g., closing a terminal tab or plugging in a monitor) while the AI execution thread is concurrently iterating over the hierarchy during RAG message generation. `CopyOnWriteArrayList` eliminates `ConcurrentModificationException` without lock convoys.

---

## 6. Prompt Zone Engine & KV-Cache Caching (`PromptZonePreference`)

Anahata ASI optimizes prompt layout using a 4-zone topology to maximize Large Language Model Key-Value (KV) cache reuse:

| Zone | Name | Position | Volatility Strategy |
|---|---|---|---|
| **Zone 0** | System Instructions | Top-level directives | Immutable system prompt blocks and project `anahata.md` guidelines. |
| **Zone 1** | Prompt Prefix (`BEFORE_HISTORY`) | Sits *before* conversation history | High-stability workspace context (code files, structural models). Maximizes KV-cache hits across turns. |
| **Zone 2** | Conversation History | Middle | Chronological message sequence (`UserMessage`, `AbstractModelMessage`). |
| **Zone 3** | Prompt Suffix (`AFTER_HISTORY`) | Terminal end of prompt | Volatile telemetry, live process states, active tool execution context, and execution timing tables. |

### How `PromptZonePreference` Works:
* `BEFORE_HISTORY`: Forces context into Zone 1 (Prompt Prefix).
* `AFTER_HISTORY`: Forces context into Zone 3 (Prompt Suffix).
* `AUTO` (Default): The Anahata Volatility Engine computes rolling 64-bit FNV-1a content hashes. If a provider's output remains identical for `stabilityPromotionTurns` (default 3 turns), it is automatically promoted to Zone 1! If its content changes frequently, it stays in Zone 3 to avoid busting the prefix cache.

---

## 7. Human-in-the-Loop Governance & Tool Permissions

Every `@AgiTool` declares an initial `ToolPermission` policy:

| Permission | Behavior | Recommended Use Cases |
|---|---|---|
| **`ToolPermission.APPROVE_ALWAYS`** | Tool executes immediately and autonomously without pausing for human review. | Read-only queries, SQL `SELECT` queries, telemetry lookups, directory tree scans, document inspections. |
| **`ToolPermission.PROMPT`** | Pauses execution. The UI renders the tool call with interactive argument cards, proposed diffs, and **Run** / **Decline** buttons. The user can review, edit arguments, or decline. | Financial disbursements, database mutations (`INSERT`/`UPDATE`/`DELETE`), Git commits/pushes, email sending, file deletion. |
| **`ToolPermission.DENY`** | Completely blocks tool execution and excludes it from the AI model's function declarations. | Restricted administrative tools, production resets, credential exports. |

Users can override permissions per-tool or globally in the **Session Settings** or **Container Preferences** dialogs.

---

## 8. ToolContext Superpowers

Because `AnahataToolkit` extends `ToolContext`, your tools have access to contextual runtime facilities:

### 8.1. UI Feedback Streams
* **`log(String message)`**: Emits a timestamped log to the UI tool response **Logs** tab. The AI model sees this in its response object.
* **`error(String message)` / `error(Throwable t)`**: Emits an error to the UI tool response **Errors** tab.
* **`AgiToolException(String cleanMessage)`**: Throwing an `AgiToolException` communicates a concise, user-friendly business error to the model without dumping an unsightly Java stack trace.

### 8.2. Response Binary Attachments
Tools can generate and attach binary artifacts (images, PDFs, audio, generated files) directly to the conversational response:
```java
// Attach a file path with auto-detected MIME type
Path chartFile = generateReportChart();
addAttachment(chartFile);

// Attach raw bytes with explicit MIME
byte[] pngData = renderDiagram();
addAttachment(pngData, "image/png");
```

### 8.3. Cross-Turn State & Attribute Maps
* **`getTurnMap()`**: Request-scoped map for sharing state across tool calls within the same execution turn.
* **`getSessionMap()`**: Session-scoped map that persists across turns.
* **`getAsiContainerMap()`**: Container-scoped map shared across all active AGI sessions.

### 8.4. Thread-Safe Subthread Context Propagation
If your tool spawns background worker threads (e.g. `CompletableFuture`, `ExecutorService`), thread-local context must be propagated:
```java
// Pattern 1: Capture snapshot before entering subthread
final ToolContext ctx = getToolContext();
getExecutorService().submit(() -> {
    ctx.log("Background processing complete.");
});

// Pattern 2: Built-in runAsync helper
runAsync("audit-task", () -> {
    log("Direct logging from context-bound worker thread.");
});

// Pattern 3: Swing EDT execution (DesktopToolContext)
runInEdtAndWait(() -> {
    log("Safely updating Swing components with full context propagation!");
    myComponent.setText("Updated");
});
```

---

## 9. Master Coding Principles & Corner Cases

All toolkits must adhere strictly to Anahata's master coding principles:

1. **🚨 Zero FQNs Anywhere (Imports Mandatory)**:
   Never write fully qualified class names in method bodies, parameter types, or return types (e.g., no `uno.anahata.asi.foo.Bar b = ...`). Always add the appropriate `import` statement at the top of the file.
2. **🚨 Zero Defensive Null Checks on Managed Framework References (Fail Fast)**:
   In Anahata, foundational references (`getAgi()`, `getAsiContainer()`, `getResourceManager()`, `toolManager`) are guaranteed non-null by contract. Never check internal framework singletons for null (e.g. no `if (getAgi() == null) return;`). Let the JVM throw the `NullPointerException` immediately so defects are exposed and fixed.
3. **Mandatory Javadoc Above Annotations**:
   Comprehensive Javadocs are mandatory for **all** visibilities (`public`, `protected`, `package-private`, `private`). Comments must always be placed **above** all annotations:
   ```java
   /**
    * Queries active invoices for the matter.
    *
    * @param matterId The matter identifier.
    * @return List of pending invoice records.
    */
   @AgiTool("Queries active invoices.")
   public List<InvoiceRecord> getInvoices(@AgiToolParam("Matter ID") String matterId) { ... }
   ```
4. **Lombok Purity**:
   Do not manually write boilerplate getters, setters, or constructors that `@Getter`, `@Setter`, or `@NoArgsConstructor` generate.
5. **No Swallowing Exceptions**:
   Never catch and ignore exceptions. Either allow them to propagate cleanly (the framework intercepts, formats, and logs them) or throw an `AgiToolException` for user-facing errors.

---

## 10. Host Application Integration & Launch Pipelines

### 10.1. Standalone Desktop (`AsiDesktopAsiContainer`)
Extend `AsiDesktopAsiContainer` and `AsiDesktopAgiConfig`:
```java
public class MyDesktopAgiConfig extends AsiDesktopAgiConfig {
    public MyDesktopAgiConfig(AbstractAsiContainer container) {
        super(container);
        getToolClasses().add(MatterToolkit.class);
    }
}

public class MyDesktopContainer extends AsiDesktopAsiContainer {
    public MyDesktopContainer() throws IOException {
        super("MyDesktopApp");
    }

    @Override
    public AgiConfig createNewAgiConfig() {
        return new MyDesktopAgiConfig(this);
    }
}
```

### 10.2. NetBeans Platform / RCP Applications
In a NetBeans Platform application or module:
1. Extend `NetBeansAgiConfig`:
   ```java
   public class MyNetBeansAgiConfig extends NetBeansAgiConfig {
       public MyNetBeansAgiConfig(AbstractAsiContainer container) {
           super(container);
           getToolClasses().add(MatterToolkit.class);
       }
   }
   ```
2. Dock or open the assistant window via `AgiTopComponent`:
   ```java
   Agi agi = AnahataInstaller.getContainer().createNewAgi();
   AgiTopComponent tc = new AgiTopComponent(agi);
   tc.open();
   tc.requestActive();
   ```

### 10.3. IntelliJ IDEA (`IntellijAsiContainer`)
In an IntelliJ plugin:
1. Extend `IntellijAgiConfig` and add toolkits to `getToolClasses()`.
2. Register the tool window via `AnahataToolWindowFactory`.

### 10.4. Dynamic Runtime Registration
Toolkits can also be registered dynamically into an existing session at runtime:
```java
Agi agi = getAgi();
agi.getToolManager().registerToolkit(new MatterToolkit());
```

---

## 11. Custom UI Strategies (ToolkitUI, ContextProviderUI & ParameterRenderers)

Anahata ASI features a pluggable, decoupled Swing UI architecture. If your custom toolkit or context provider has a specialized visual presentation in the **Context Explorer** or within tool call cards, you can register custom UI strategies without coupling your domain models to Swing.

### 11.1. Custom Toolkit UI (`ToolkitUI` & `AbstractToolkitRenderer`)
To provide a dedicated Swing management console for your toolkit (like the `RadioRenderer` for the `Radio` toolkit):
1. Create a Swing panel extending `AbstractToolkitRenderer<T>`:
   ```java
   public class MatterToolkitPanel extends AbstractToolkitRenderer<MatterToolkit> {
       public MatterToolkitPanel(MatterToolkit toolkit) {
           super(toolkit);
           setLayout(new BorderLayout());
           add(new JLabel("Active Matter: " + toolkit.getActiveMatterId()), BorderLayout.CENTER);
       }

       @Override
       public void propertyChange(PropertyChangeEvent evt) {
           // Reactively update Swing components when toolkit fires property change events!
           if ("activeMatterId".equals(evt.getPropertyName())) {
               // Update UI
           }
       }
   }
   ```
2. Implement `ToolkitUI<T>`:
   ```java
   public class MatterToolkitUI implements ToolkitUI<MatterToolkit> {
       @Override
       public ToolkitRenderer<MatterToolkit> createRenderer(MatterToolkit toolkit) {
           return new MatterToolkitPanel(toolkit);
       }
   }
   ```
3. Register into `ToolkitUiRegistry` (typically in your container's static initializer):
   ```java
   ToolkitUiRegistry.getInstance().register(MatterToolkit.class, new MatterToolkitUI());
   ```

### 11.2. Custom Context Provider UI (`ContextProviderUI` & `AbstractContextProviderPanel`)
To provide a dedicated Swing details panel when your custom `ContextProvider` is selected in the **Context Explorer TreeTable**:
1. Create a Swing panel extending `AbstractContextProviderPanel<T>`:
   ```java
   public class DatabaseStatusPanel extends AbstractContextProviderPanel<DatabaseStatusContextProvider> {
       public DatabaseStatusPanel(DatabaseStatusContextProvider provider) {
           super(provider);
           // Build UI components
       }

       @Override
       public void propertyChange(PropertyChangeEvent evt) {
           // Handle live updates
       }
   }
   ```
2. Implement `ContextProviderUI<T>`:
   ```java
   public class DatabaseStatusUI implements ContextProviderUI<DatabaseStatusContextProvider> {
       @Override
       public AbstractContextProviderPanel<DatabaseStatusContextProvider> createRenderer(DatabaseStatusContextProvider provider) {
           return new DatabaseStatusPanel(provider);
       }
   }
   ```
3. Register into `ContextProviderUiRegistry`:
   ```java
   ContextProviderUiRegistry.getInstance().register(DatabaseStatusContextProvider.class, new DatabaseStatusUI());
   ```

### 11.3. Custom Tool Parameter Renderers (`ParameterRenderer` & `ParameterRendererFactory`)
To customize how specific tool arguments render inside the chat's tool call cards (e.g. interactive chip pills, side-by-side diffs, code viewers, or custom tables):
1. Implement `ParameterRenderer<T>` or extend `AbstractParameterRenderer<T>`:
   ```java
   public class MatterIdChipRenderer extends AbstractChipParameterRenderer {
       @Override
       protected String getDisplayValue(Object value) {
           return "📁 Matter: " + value;
       }
   }
   ```
2. Register in `ParameterRendererFactory`:
   * **By DTO Class**:
     ```java
     ParameterRendererFactory.register(MatterSummary.class, MatterSummaryRenderer.class);
     ```
   * **By Custom Renderer ID** (matching `@AgiToolParam(rendererId = "matterId")`):
     ```java
     ParameterRendererFactory.registerById("matterId", MatterIdChipRenderer.class);
     ```

### 11.4. Custom AI Provider Configuration Panels (`AiProviderUiRegistry`)
To provide a dedicated Swing configuration and monitoring panel for custom AI providers in the **Settings Command Center**:
1. Create a panel extending `AbstractAiProviderPanel<T>`:
   ```java
   public class MyProviderPanel extends AbstractAiProviderPanel<MyCustomAiProvider> {
       public MyProviderPanel(MyCustomAiProvider provider) {
           super(provider);
           // Build UI components for API keys, endpoint URLs, model pulling meters, etc.
       }
   }
   ```
2. Register in `AiProviderUiRegistry` (typically in container initialization):
   ```java
   AiProviderUiRegistry.getInstance().register(MyCustomAiProvider.class, MyProviderPanel.class);
   ```

### 11.5. Host Theming & Look-and-Feel Hooks (`SwingAgiConfig`)
Host environments customize iconography, dark-mode heuristics, and button geometry by overriding instance methods on `SwingAgiConfig`:
- **`isDark()`**: Override with host-native dark theme detection (e.g. querying `!JBColor.isBright()` in IntelliJ or relative luminance of `Panel.background` in FlatLaf).
- **`getActionIcon(ActionIconKey key, int size)`**: Maps semantic actions (`SEND`, `STOP`, `ATTACH`, `SCREENSHOT`, etc.) to theme-adaptive platform icons (e.g. IntelliJ's `AllIcons` in `IntellijAgiConfig` vs Anahata vector icons).
- **`createSquareButton(ActionIconKey key, int size, String tooltip)`**: Configures toolbar buttons to match host geometry (such as constraining square dimensions for IntelliJ's New UI).
- **`createCustomConfigPanel()`**: Injects host-specific tabs into the session configuration dialog (e.g. `IdeHandleAnnexScopePanel` in `IdeAgiConfig` for fine-tuning Git diff and inspection scope).
- **`onAgiPanelInitialized(AgiPanel agiPanel)`**: Lifecycle hook called immediately after an `AgiPanel` finishes building components. Use this to install platform-specific key bindings (e.g. custom clipboard paste actions) or focus listeners without coupling core Swing to host IDE APIs.

### 11.6. Host Native Media Viewers (`createHostMediaViewer`)
Host containers can provide hardware-accelerated or platform-native viewers for audio, video, or documents:
- Override `createHostMediaViewer(byte[] data, String mimeType, String displayName, URI sourceUri, AgiPanel agiPanel)` in your container:
  ```java
  @Override
  public MediaViewerComponent createHostMediaViewer(byte[] data, String mimeType, String displayName, URI sourceUri, AgiPanel agiPanel) {
      if (mimeType.startsWith("video/") && JBCefApp.isSupported()) {
          JcefMediaViewerImpl viewer = new JcefMediaViewerImpl(agiPanel);
          viewer.load(data, mimeType, displayName, sourceUri);
          return viewer;
      }
      return null; // Fallback to standard JavaFX, JavaSound, or PDF viewer
  }
  ```

---

For technical support, feature requests, or community discussions, email **support@anahata.uno** or visit [https://discord.gg/gwGWWxPUXE](https://discord.gg/gwGWWxPUXE).

*Força Barça y Visca Catalunya!*
