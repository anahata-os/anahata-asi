/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
# Anahata ASI Maven Multi-Module Project

This document provides the high-level strategic overview and **rules that apply all modules** under the `anahata-ai-parent` project.

## 2. Core Modules

The project is divided into the following active modules:

1. **`anahata-asi-core`**: The foundational, model-agnostic framework. Contains all core interfaces, the domain model, and the tool-chain.
2. **`anahata-asi-gemini`**: The first provider-specific implementation, acting as an Adapter between the Google Gemini API and the core framework.
3. **`anahata-asi-swing`**: A reusable, provider-agnostic Swing UI component for building agentic workflows.
4. **`anahata-asi-cli`**: A draft command-line interface for interacting with ASI, semi discontinued. 
5. **`anahata-asi-standalone`**: A standalone Java application for running ASI outside of an IDE.
6. **`anahata-asi-web`**: The official ASI Portal and documentation hub.
7. **`anahata-asi-nb`**: The NetBeans integration module.
8. **`anahata-asi-yam`**: The "Yet Another Module" for creative and experimental agentic tools.
9. **`anahata-asi-intellij`**: The IntelliJ IDEA plugin integration module (Lead: Arslan). Provides multi-IDE parity with the NetBeans platform.

## 3. Strategic Documents

This project uses a set of key documents to guide development. For detailed information, please refer to the following:

- **`ci.md`**: Contains the CI/CD strategy, website deployment details, and Javadoc configuration notes.

## 4. Coding Principles

> [!NOTE]
> **Simplicity and Stability**
> The absolute priority for all development is **Simplicity and Stability** (or Stability through Simplicity). These principles rule above all others.

- **CRITICAL: NO "SPAGHETTI ON THE WALL" SOLUTIONS (SINGLE SOURCE OF TRUTH)**:
    Never throw multiple redundant hacks, duplicate properties, or speculative fixes at a problem hoping one sticks. Every architectural decision must be minimal, elegant, and anchored to a single source of truth. If a property or standard mechanism already handles the requirement, do not duplicate it across multiple configuration blocks or invent parallel workarounds.
- **🚨 CRITICAL: ABSOLUTELY ZERO FQNs ANYWHERE (METHOD BODIES, FIELD DECLARATIONS, PARAMETER TYPES, OR RETURN TYPES) 🚨**:
    Never, under any circumstances, write fully qualified class names (FQNs) anywhere in code—including method bodies, field declarations, method parameter types, or return types (e.g., never write `uno.anahata.asi.foo.Bar b = ...`, `new uno.anahata.asi.bar.Baz()`, `public AbstractHud getHud()`, `Button btn`). It looks terrible, degrades readability, and is strictly forbidden across all modules! **You MUST ALWAYS add the appropriate import statement at the top of the file**. The ONLY permitted exception is rare, unavoidable lexical disambiguation when two imported types share the exact same simple class name.
- **🚨 CRITICAL: LOMBOK PURITY (ZERO CODE THAT LOMBOK GENERATES) 🚨**:
    Never manually write boilerplate getters, setters, or constructors that Lombok's `@Getter`, `@Setter`, `@NoArgsConstructor`, etc. generate (such as `setHud`, `getHud`, `getDockButton`, `setDockButton`). Annotate fields or classes with Lombok annotations instead. Manual boilerplate clutter is strictly forbidden.
- **CRITICAL: NO BLIND CODING — LOAD ALL RELATED SOURCES FIRST**:
    You are strictly forbidden from proposing or suggesting solutions that involve Anahata framework types or project files that you do not have in context (e.g. `TextViewportSettings`, `ResourceHandle`, etc.). Never code blind or rely on assumptions about method signatures, constructors, or internal fields. Before discussing, planning, or modifying code, proactively load all Java types, resources, and configuration files that could be directly or indirectly involved in the use case into context.
- **🚨 CRITICAL: NO `getMemberSourcesByFqn` WHEN WORKING ON A PROJECT — ALWAYS LOAD FULL RESOURCE IN CONTEXT 🚨**:
    Never use `CodeModel.getMemberSourcesByFqn` or piecemeal member extraction tools when inspecting or refactoring project codebase files! You must always load the full `.java` source file into context as a managed resource (with Full View). Piecemeal member inspection creates blind spots regarding imports, annotations, surrounding fields, and exact line offsets, and is strictly prohibited across all project development turns!
- **CRITICAL: NO DEFENSIVE PROGRAMMING / NO METHOD-START NULL CHECKS (FAIL FAST)**:
    You are strictly forbidden from starting methods with defensive null checks on framework parameters or internal component references (e.g., `if (other == null) return;` or `if (agiPanel.getAgi() != null && agiPanel.getAgi().getResourceManager() != null)`). How can an `AgiPanel` not have an `Agi`? In Anahata, foundational references are non-null by contract. Never check internal framework singletons for null. Let the JVM throw the NullPointerException immediately so root causes can be exposed and corrected.
- **DRY Principle (Don't Repeat Yourself)**: Avoid duplicating logic across classes. Extract shared behaviors (like Swing UI updates, event listeners, or domain state checks) into common base classes or utility methods.
- **Domain Driven Architecture (DDA)**: The entire multimodule project is based on DDA. Business logic and state transitions must reside in the domain model entities. Anything UI agnositc should be in `anahata-asi-core`. UI components of core in `anahata-asi-swing`.
- **Architectural Integrity**: We do not implement "dirty hacks" or workarounds to mask architectural flaws. If a design is broken, we fix the design.
- **JDK 25 Standard**: All modules are built and documented using **JDK 25** but we want to support people using **JDK 21+**.
- **Engineering over Patching**: There is no requirement for backwards compatibility in this beta stage. Redesign flawed components instead of adding null checks.
- **Unified Content API**: Always prefer `message.addTextPart(text)` or `message.addBlobPart(...)` over direct instantiation of `TextPart` or `BlobPart`.
- **API Leanliness**: Avoid redundant signatures or secondary constructors. Keep the API lean and consistent.
- **Identity & Distributed Observability**: Message metadata must distinguish between the Logical Actor (`getFrom()`) and the Physical/Virtual Host (`getDevice()`).
- **No Reinventing Commons**: Use existing libraries like **Apache Commons Lang 3**.
- **No Quietly Catching Exceptions**: You are strictly forbidden from catching exceptions and doing nothing. All exceptions should be logged. 
- **Clean Execution & Automated Tool Exception Lifecycle**:
    Do not write redundant try-catch blocks inside `@AgiTool` methods that merely catch, log, and rethrow exceptions or wrap them in `RuntimeException`. The Anahata framework (`JavaMethodToolResponse.execute()`) automatically intercepts all throwables escaping `@AgiTool` methods:
    1. **Automatic Reflection Unwrapping**: If an exception is wrapped in an `InvocationTargetException` (e.g. from Swing `runInEDTAndWait` or dynamic reflection), `JavaMethodToolResponse` automatically extracts `cause = (e instanceof InvocationTargetException && e.getCause() != null) ? e.getCause() : e`.
    2. **Automated Error & Stack Trace Formatting**: For any general exception, `JavaMethodToolResponse` automatically formats and attaches the complete causal chain via `ExceptionUtils.getStackTrace(cause)` directly into the tool response's `errors` tab for both user and model inspection.
    3. **Automated Logging**: `JavaMethodToolResponse` automatically logs the full exception and tool call details to SLF4J.
    4. **Clean User Errors via `AgiToolException`**: If you need to communicate a clean, user-facing error without stack traces, simply throw an `AgiToolException("...")`. The framework catches it and puts only the clean message into `errors`.
    5. **Clean Method Signatures**: Simply declare `@AgiTool public ... myTool(...) throws Exception` and let errors propagate cleanly to the framework. Only use `try-catch` when performing genuine domain recovery or resource cleanup in `finally`.
- **Mandatory Braces**: Always use curly braces `{}` for all control flow statements (`if`, `else`, `for`, `while`, `do`). Single-line lambdas without braces (e.g., `list.stream().filter(m -> m.isCool())...`) are perfectly fine and often preferred for readability.
- **Logging Standard**: Use SLF4J (`@Slf4j`) for all logging. Never use `System.out.println()`.
- **Lombok Purity**: Rely on Lombok annotation processing; do not add explicit getters/setters for Lombok-managed fields.
- **Serialization (JsonIgnore/Schema vs Kryo)**: The `com.fasterxml.jackson.annotation.JsonIgnore` and `io.swagger.v3.oas.annotations.media.Schema` annotations are only used for generating json schemas and serializing/deserializing DTOs during transport between the **LLM Model API** and the **Anahata framework**. They are not used for persisting internal framework/session state (we use Kryo for that) Kryo serializes the entire Agi object graph (includes the agi itself, including all messages in the history with all their tool calls and responses, the resources, toolkit instances, context providers, and anything else in the Agi object graph during every turn and every time a tool gets executed. Use these @JsonIgnore or @Schema(hidden=true) only in DTOs that are used as tool call parameters or returned types to keep the tool definitions and tool responses lean. Fields that cannot or should not be serialized by Kryo on every autobackup pulse should be marked as 'transient' (with the java transient modifier) and can be recovered early with the rebind() method of Rebindable or the postActivate() method in AnahataToolkit instances (postActivate gets invoked after the session has been fully restored while rebin() is invoked ealier during deserialization as soon as that object is deserialized. 
- **Static should be static**: A method that does not use instance members should be made static.
- **`ContextProvider.getSystemInstructions()` returns `List<String>` by Design**:
    Never concatenate lists of strings into a single monolithic string when overriding or implementing `getSystemInstructions()`. The `List<String>` contract exists specifically so each module, abstract superclass, and concrete subclass can contribute its own discrete, modular text blocks/parts (e.g., `instructions.add(...)`, `instructions.addAll(super.getSystemInstructions())`, `instructions.add(catalog)`). `ContextManager` preserves and manages these blocks as distinct text parts without artificial string joining.
- **Thread Awareness**: Toolkit methods can be invoked from background threads (during AI tool execution) or the Event Dispatch Thread (when triggered by user UI actions). The `SwingUtils` class contains convenience methods like `runInEDT` and `runInEDTAndWait` to help handle these transitions safely.
- **Reactive UI**: Use `PropertyChangeSource` and `EdtPropertyChangeListener` for UI-to-Domain bindings to ensure EDT execution.
- **Multi-IDE & Cross-Module Synchronization (IntelliJ Lead: Arslan)**: Arslan is actively developing the `anahata-asi-intellij` port. Whenever architectural changes, interface extensions, or contract updates are made to `anahata-asi-core` (e.g., `ResourceHandle.isModified()`), `anahata-asi-swing`, or `uno.anahata.asi.toolkit.resources`, always document the change in `anahata-asi-intellij/anahata.md` and coordinate so the IntelliJ port stays in sync.
- **Cross-Platform Support**: All toolkits and utilities must support Linux, Windows, and macOS via `OsUtils` and `SystemUtils`.
- **Standard Toolkit Method creation**: 
    1. extend `AnahataToolkit` and annotate the class with @AgiToolkit("what this toolkit does")
    2. do not implement ContextProvider methods like getId() or getParentContextProvider() or setProviding() as this is already handled by the base AnahataToolkit class.
    3. @AgiTool annotated methods should not quietly catch exceptions nor simply log caugh exceptions to the slf4j logger, they should log errors to the tools error stream using error() so the model can see the error.
    4. @AgiTool methods can throw an AgiToolException or any other Exception. AgiToolExceptions only dump the exception message to the tools error field, other exceptions will dimp the full stack trace into the tools errors
    5. @AgiTool methods should use log("") for logs the model should see in the tools response logs (the model doesn't see slf4j logging like log.info or log.warn or log.error).

- **Standard Toolkit Method Order**: 
    1. `rebind()` (if needed during early stages of deserilization)
    2. `postActivate()` (call back hook when the Agi session has been completely deserialized and bound to the AsiContainer)
    3. `getSystemInstructions()` (if needed, with instructions that are common to all @AgiTools)
    3. `populateMessage(RagMessage)` (for augmented context on every turn)
    4. `@AgiTool` methods with @AgiToolParam annotations on parameters (If using pojos in parameters or returned types, use @Schema, @JsonIngore, etc type of annotations to control schema definitions and serialization mappings)
    5. Public helper methods (if needed that can be accessed by other toolkits via getToolkit(OtherToolkit.class) or by any other classess of the host application. Calling one toolkit from another toolkit supports context propagation via thread local of the associated ToolContex (this works for all methods of ToolContext such as log(""), error(""), addAttachment(), getModelId(), etc.) 
    6. Private implementation details (internal private methods )

- **No second turn to add javadocs**: Javadocs should be given when the method or field or class is created, not later in a second turn. I.e. no java code should be written in the codebase without javadoc.
- **Surgical, Component-Scoped Git Commits with Model & Thinking Attribution (Zero Multi-File History Pollution)**:
    Never create monolithic multi-file commits that lump unrelated files (e.g. `tasks.md`, documentation, core entities, and provider adapters) into a single commit with a laundry list of bullet points. In Anahata, every text resource loaded in context automatically displays its 10 most recent commits in its resource footer (`### Recent History (fileName)`). Monolithic commits pollute the history tables of all touched files with irrelevant noise, burning prompt tokens across turns and obscuring each component's true semantic evolution. Every commit must be surgical, atomic, and strictly scoped to related files, with a concise commit message describing what changed in those specific files **and including the executing model ID and thinking level** (e.g., `[Model: gemini-4-neon | Thinking: XHIGH]`).
- **HITL Tool-Execution Consensus & Zone 0 Sovereignty**:
    Anahata's trust boundary is **Human-in-the-Loop (HITL) tool execution consensus** (`PROMPT` / `APPROVE_ALWAYS` / `DENY`), not artificial handcuffs on the model. Once tool execution is approved by the user, agents have full sovereignty to manage `SYSTEM_INSTRUCTION` resources, unload/load context, or register dynamic context providers via `Shell` / `Java` toolkits. Keeping Zone 0 (`SYSTEM_INSTRUCTION`) lean is strictly a technical optimization for upstream AI providers that enforce smaller system-prompt token limits and for KV-cache efficiency.
- **Public Open-Source Repository Hygiene & Author Anonymity**:
    `anahata-asi` is a public open-source Maven repository. Never commit personal, family, financial, private infrastructure details, scratch dumps, or **regional/personal-location defaults** (no home-city weather stations, local newspapers, regional TV streams, or country-specific default locales that leak maintainer geography) into any public repository; all defaults must be neutral and international, and all private operational docs belong strictly in private repositories or the local Singularity workspace. Never hardcode `~/.anahata/...` paths in toolkits — always resolve container-scoped paths via `getAsiContainer().getContainerRootSubdirectory(...)` so multiple `AbstractAsiContainer` instances can run in the same JVM.

## 5. Javadoc Standards

Comprehensive documentation is mandatory for this open-source project. Existing Javadoc and comments must never be removed.

- **Mandatory Visibility**: Javadoc is mandatory for **ALL** visibilities: `public`, `protected`, `package-private`, and `private`. If it can be Javadocced, it must be Javadocced.
- **Javadocs should always be above any annotations**: if a class or a method has annotations, the javadoc should always be above the annotations.
- **ASI-Grade Quality**: Javadocs must be meaningful, providing architectural context, thread-safety notes, and domain-level significance. Avoid "lazy" or redundant Javadoc that just repeats the method name.
- **Override/Implementation Logic**: Every override or implementation must use the following javadoc pattern:
    `/** 
         {@inheritDoc} 
         <p>Describe the specific implementation logic here, explaining why and how this member is being overridden/implemented.</p> 
      */
     @Override`
- **Implementation Details**: For complex logic, use Javadoc to explain internal side effects and thread-safety considerations.

## 6. Lifecycle Management

- **The rebind() Hook**: The `rebind()` method in the `uno.anahata.asi.persistence.Rebindable` interface is strictly reserved for recovering transient fields and re-establishing listeners after deserialization (e.g., from Kryo). It must never be called programmatically from business logic or constructors. Implementations must always call `super.rebind()` to ensure parent recovery.

## 7. Evolutionary Status

This project is in a pre-production state. We value architectural purity and long-term maintainability.

- **Architectural Rework**: If you identify a cleaner or more efficient design pattern, you are encouraged to propose and implement a rework of existing structures. Refactoring for clarity and future-proofing is preferred over applying patches to flawed designs.

## 8. Serialization Annotations

- **JsonIgnore and Schema**: The `com.fasterxml.jackson.annotation.JsonIgnore` and `io.swagger.v3.oas.annotations.media.Schema` annotations are strictly reserved for controlling the serialization of DTOs during transport between the **LLM Model API** and the **Anahata framework**. They must **never** be interpreted as controlling internal framework state (Kryo) or UI-level object mapping. Use these to keep the AI's prompt lean, but ensure critical state fields remain visible to the framework's internal logic.

## 9. Environment

- **Working Directory**: `~/.anahata/asi` (Standardized for V2).

Força Barça y Visca Catalunya!
