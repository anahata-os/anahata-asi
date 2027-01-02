/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi;

import java.beans.PropertyChangeListener;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.nio.file.attribute.BasicFileAttributes;
import org.apache.commons.io.FileUtils;
import uno.anahata.asi.persistence.AgiPlainTextSerializer;
import java.time.Instant;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Properties;
import java.util.UUID;
import java.util.function.Consumer;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.stream.Collectors;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Stream;
import lombok.Getter;
import lombok.NonNull;
import lombok.SneakyThrows;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.AgiConfig;
import uno.anahata.asi.agi.message.UserMessage;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.resource.handle.ResourceHandle;
import uno.anahata.asi.agi.provider.AbstractAiProvider;
import uno.anahata.asi.agi.status.AgiStatus;
import uno.anahata.asi.persistence.kryo.KryoUtils;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;
import uno.anahata.asi.agi.message.ThoughtSignatureStore;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.ResponseModality;

/**
 * A hybrid static/instance class for managing global and application-specific
 * configurations.
 * <ul>
 * <li><b>Static methods</b> provide access to the root Anahata AI working
 * directory and its global subdirectories.</li>
 * <li><b>An instance</b> of this class represents the configuration for a
 * specific host application (e.g., "netbeans", "standalone"), managing its
 * unique preferences and its own application-specific subdirectories.</li>
 * </ul>
 *
 * @author anahata-gemini-pro-2.5
 */
@Getter
@Slf4j
public abstract class AbstractAsiContainer extends BasicPropertyChangeSource {

    // --- STATIC METHODS FOR GLOBAL ACCESS ---
    /**
     * Static initializer to ensure the root working directory exists and is
     * accessible.
     */
    static {
        try {
            Files.createDirectories(getWorkDir());
        } catch (IOException e) {
            throw new RuntimeException("Could not create root work dir: " + getWorkDir(), e);
        }
    }

    /**
     * Map tracking active property change listeners per session to allow clean
     * detaching on unregistration.
     */
    private final Map<String, PropertyChangeListener> sessionListeners = new ConcurrentHashMap<>();

    /**
     * The unique identifier for this ASI container instance (e.g.,
     * {@code "netbeans"}, {@code "AsiDesktop"}, {@code "customer-acme"}). Used
     * to resolve container-specific subdirectories within the root Anahata
     * working directory unless {@link #customRootDirectory} is explicitly supplied.
     */
    private final String asiContainerId;

    /**
     * Optional explicit base directory overriding
     * {@code ~/.anahata/asi/<asiContainerId>} so multiple independent ASI
     * containers can run isolated anywhere on disk within the same JVM.
     */
    private final Path customRootDirectory;
    /**
     * The persistent preferences for this container instance.
     */
    //private final AsiContainerPreferences preferences;
    /**
     * The list of currently active agi sessions managed by this container.
     */
    private final List<Agi> activeAgis = new ArrayList<>();

    /**
     * The list of reusable AGI session templates managed by this container.
     */
    private final List<Agi> templates = new ArrayList<>();

    /**
     * A master registry of AI provider instances.
     * <p>
     * Keyed by the provider's unique UUID. These instances are shared across
     * all sessions managed by this container.</p>
     */
    private final Map<String, AbstractAiProvider> providerRegistry = new ConcurrentHashMap<>();

    /**
     * A shared executor for container-level background tasks.
     */
    private final ExecutorService executor;

    /**
     * JVM-wide registry of active {@link AbstractAsiContainer} instances keyed by {@link #asiContainerId}, enabling multi-container coexistence and cross-container discovery inside a single JVM.
     */
    private static final Map<String, AbstractAsiContainer> ACTIVE_CONTAINERS = new ConcurrentHashMap<>();
    /**
     * A JVM-scoped map for tools to store and share objects across all
     * containers, sessions, and turns. This map is thread-safe.
     */
    public static Map applicationAttributes = new ConcurrentHashMap();

    /**
     * A container-scoped map for tools to store objects across all sessions and
     * turns within this specific host application. This map is thread-safe.
     */
    public Map containerAttributes = new ConcurrentHashMap();

    /**
     * Container-level operational notifications and boot diagnostic records.
     */
    private final List<String> notifications = new CopyOnWriteArrayList<>();

    /**
     * Timestamp formatter used to archive unloadable Kryo files and crashed plain-text backups in place.
     */
    private static final DateTimeFormatter CRASH_ARCHIVE_FORMAT = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss");

    /**
     * Flag controlling the execution loop of the background key file watcher
     * daemon thread.
     */
    private volatile boolean keyWatcherRunning = true;

    /**
     * Dedicated daemon thread polling provider API key files on disk.
     */
    private Thread keyWatcherThread;

    /**
     * Creates a container instance with the specified identifier rooted under
     * {@code ~/.anahata/asi/<asiContainerId>}.
     *
     * @param asiContainerId A unique identifier for this ASI container instance
     * (e.g., {@code "netbeans"}, {@code "AsiDesktop"}).
     */
    public AbstractAsiContainer(String asiContainerId) {
        this(asiContainerId, null);
    }

    /**
     * Creates a container instance with an explicit container identifier and
     * optional custom root directory on disk, loading persisted providers and
     * templates and registering this container in the JVM-wide active registry.
     *
     * @param customRootDirectory Optional explicit base directory on disk, or
     * {@code null} to use {@code ~/.anahata/asi/<asiContainerId>}.
     * @param asiContainerId Unique identifier for this ASI container instance.
     */
    @SneakyThrows
    public AbstractAsiContainer(@NonNull String asiContainerId, Path customRootDirectory) {
        this.asiContainerId = asiContainerId;
        this.customRootDirectory = customRootDirectory;
        this.executor = AsiExecutors.newCachedThreadPoolExecutor(asiContainerId);
        ACTIVE_CONTAINERS.put(asiContainerId, this);

        // Populate the registry from persisted providers on disk
        int diskProviders = loadProvidersFromDisk();
        log.info("Loaded {} AI Providers from disk for ASI container '{}'", diskProviders, asiContainerId);

        int diskTemplates = loadTemplatesFromDisk();
        log.info("Loaded {} AGI Templates from disk for ASI container '{}'", diskTemplates, asiContainerId);

        startKeyFileWatcherThread();
    }

    /**
     * Returns an immutable snapshot of all active {@link AbstractAsiContainer}
     * instances registered in this JVM.
     *
     * @return List of active containers in this JVM.
     */
    public static List<AbstractAsiContainer> getActiveContainers() {
        return List.copyOf(ACTIVE_CONTAINERS.values());
    }

    /**
     * Looks up an active {@link AbstractAsiContainer} in this JVM by its
     * {@link #asiContainerId}.
     *
     * @param asiContainerId The container identifier.
     * @return The matching container, or {@code null} if not registered.
     */
    public static AbstractAsiContainer getActiveContainer(String asiContainerId) {
        if (asiContainerId == null || asiContainerId.isBlank()) {
            return null;
        }
        return ACTIVE_CONTAINERS.get(asiContainerId);
    }
    /**
     * Scans the container's providers directory and loads all serialized AI
     * provider entities.
     *
     * @return The number of providers loaded from disk.
     */
    @SneakyThrows
    public int loadProvidersFromDisk() {
        Path providersDir = getProvidersDir();

        int loadedCount = 0;
        try (Stream<Path> stream = Files.list(providersDir)) {
            List<Path> files = stream.filter(p -> !Files.isDirectory(p))
                    .filter(p -> p.toString().endsWith(".kryo"))
                    .collect(Collectors.toList());

            for (Path file : files) {
                AbstractAiProvider provider;
                try {
                    provider = KryoUtils.loadFromFile(file, AbstractAiProvider.class);
                } catch (Throwable t) {
                    log.error("Failed to deserialize provider from {}. Moving to unloadable directory.", file, t);
                    try {
                        Path unloadablePath = getUnloadableProvidersDir().resolve(file.getFileName());
                        Files.move(file, unloadablePath, StandardCopyOption.REPLACE_EXISTING);
                        log.info("Moved incompatible provider to: {}", unloadablePath);
                        addNotification("Incompatible AI provider moved to unloadable: " + file.getFileName());
                    } catch (IOException e) {
                        log.error("Failed to move incompatible provider to unloadable directory: {}", file, e);
                    }
                    continue;
                }

                provider.setAsiContainer(this);
                try {
                    log.info("Initializing: {}", provider);
                    provider.initialize();
                } catch (Exception e) {
                    log.error("Provider '{}' failed to initialize and was disabled", provider.getProviderId(), e);
                    provider.setEnabled(false);
                    addNotification("Provider '" + provider.getDisplayName() + "' failed to initialize: " + e.getMessage());
                }
                providerRegistry.put(provider.getUuid(), provider);
                loadedCount++;
            }
        }
        return loadedCount;
    }

    /**
     * Adds an operational notification or startup diagnostic message.
     *
     * @param notification The diagnostic message to record.
     */
    public void addNotification(String notification) {
        if (notification != null && !notification.isBlank()) {
            log.info("[Notification] {}", notification);
            this.notifications.add(notification);
            propertyChangeSupport.firePropertyChange("notifications", null, getNotifications());
        }
    }

    /**
     * Clears all recorded operational notifications.
     */
    public void clearNotifications() {
        this.notifications.clear();
        propertyChangeSupport.firePropertyChange("notifications", null, getNotifications());
    }

    /**
     * Gets an unmodifiable copy of all recorded operational notifications.
     *
     * @return List of notification messages.
     */
    public List<String> getNotifications() {
        return Collections.unmodifiableList(new ArrayList<>(notifications));
    }

    /**
     * Gets all loaded models across all providers from memory.
     *
     * @param providerEnabled if true, filters to only effectively enabled
     * providers (enabled with valid API keys).
     * @param modelEnabled if true, filters to only enabled models
     * (model.isEnabled()).
     * @return an aggregated list of matching models.
     */
    public List<AbstractModel> getAllModels(boolean providerEnabled, boolean modelEnabled) {
        return getAllProviders().stream()
                .filter(p -> !providerEnabled || p.isEffectivelyEnabled())
                .flatMap(p -> (modelEnabled ? p.getEnabledModels() : p.getModels()).stream())
                .collect(Collectors.toList());
    }

    /**
     * Gets all loaded models across all providers from memory.
     *
     * @param providerEnabled if true, filters to only effectively enabled
     * providers.
     * @return an aggregated list of all models.
     */
    public List<AbstractModel> getAllModels(boolean providerEnabled) {
        return getAllModels(providerEnabled, false);
    }

    /**
     * Gets all display models (both local registered and cached API models)
     * across all providers.
     *
     * @return List of all display models across all providers.
     */
    public List<AbstractModel> getAllDisplayModels() {
        return getAllProviders().stream()
                .flatMap(p -> p.getAllDisplayModels().stream())
                .collect(Collectors.toList());
    }

    /**
     * Finds and filters models across providers matching a regex/text query AND
     * all requested response modalities.
     *
     * @param query Optional regex or keyword query.
     * @param modalities Optional list of response modalities (e.g. [IMAGE,
     * AUDIO]).
     * @param enabledOnly If true, filters to only effectively enabled providers
     * (enabled with valid API keys).
     * @return A list of matching {@link AbstractModel} instances across
     * matching providers.
     */
    public List<AbstractModel> findModels(String query, List<ResponseModality> modalities, boolean enabledOnly) {
        return getAllProviders().stream()
                .filter(p -> !enabledOnly || p.isEffectivelyEnabled())
                .flatMap(p -> p.findModels(query, modalities).stream())
                .collect(Collectors.toList());
    }

    /**
     * Retrieves a shared provider instance from the master registry by its
     * UUID.
     * <p>
     * Implementation details: This is the authoritative way to resolve
     * providers. If the UUID is {@code null}, this method returns
     * {@code null}.</p>
     *
     * @param uuid The unique UUID of the provider instance.
     * @return The shared provider instance, or {@code null} if not found.
     */
    public AbstractAiProvider getProvider(String uuid) {
        if (uuid == null) {
            return null;
        }
        return providerRegistry.get(uuid);
    }

    /**
     * Gets an unmodifiable list of all registered provider instances.
     *
     * @return All providers sorted by priority and display name.
     */
    public List<AbstractAiProvider> getAllProviders() {
        return providerRegistry.values().stream()
                .sorted(Comparator.comparingInt(AbstractAiProvider::getPriority)
                        .thenComparing(AbstractAiProvider::getDisplayName, String.CASE_INSENSITIVE_ORDER))
                .collect(Collectors.toList());
    }

    /**
     * Registers a new provider instance in the master registry, binds its
     * container reference, and persists it directly to disk in the container's
     * providers directory.
     *
     * @param provider The provider instance to register.
     */
    public void registerProvider(@NonNull AbstractAiProvider provider) {
        log.info("Registering AI provider instance: {} ({})", provider.getDisplayName(), provider.getUuid());
        provider.setAsiContainer(this);
        providerRegistry.put(provider.getUuid(), provider);
        try {
            provider.persist();
        } catch (IOException e) {
            log.error("Failed to persist newly registered provider: {}", provider.getUuid(), e);
        }
    }

    /**
     * Unregisters a provider instance, removing it from the registry and the
     * persistent preferences.
     *
     * @param uuid The UUID of the provider to unregister.
     */
    public void unregisterProvider(String uuid) {
        log.info("Unregistering AI provider instance: {}", uuid);
        AbstractAiProvider provider = providerRegistry.remove(uuid);
        log.info("Unregistered AI provider instance: {}", provider);
    }

    /**
     * Finds a registered provider instance of a specific class.
     *
     * @param <T> The provider type.
     * @param providerClass The class to look for.
     * @return The first matching instance, or null if none registered.
     */
    public <T extends AbstractAiProvider> T getProviderByClass(Class<T> providerClass) {
        return providerRegistry.values().stream()
                .filter(providerClass::isInstance)
                .map(providerClass::cast)
                .findFirst()
                .orElse(null);
    }

    /**
     * Resolves the implementation version of the foundational Anahata ASI Core
     * framework.
     * <p>
     * Extracts the version from the package manifest of
     * {@link AbstractAsiContainer} or from the Maven {@code pom.properties}
     * packaged into the Core artifact at build time.
     * </p>
     *
     * @return The Core implementation version string, or {@code null} if
     * running in an unpackaged test environment.
     */
    public static String getAsiCoreImplementationVersion() {
        Package pkg = AbstractAsiContainer.class.getPackage();
        if (pkg != null) {
            String implVer = pkg.getImplementationVersion();
            if (implVer != null && !implVer.isBlank()) {
                return implVer;
            }
        }
        try (var is = AbstractAsiContainer.class.getResourceAsStream("/uno/anahata/asi/version.properties")) {
            if (is != null) {
                Properties props = new Properties();
                props.load(is);
                String pomVer = props.getProperty("version");
                if (pomVer != null && !pomVer.isBlank()) {
                    return pomVer;
                }
            }
        } catch (Exception e) {
            log.debug("Could not read Core version.properties: {}", e.getMessage());
        }
        return null;
    }

    /**
     * Resolves the Maven Group ID of this container artifact.
     * <p>
     * Defaults to {@code "uno.anahata"}.
     * <b>Development Notice:</b> This method is used in development mode to
     * locate {@code pom.properties} on the classpath when running directly off
     * {@code target/classes}.
     * </p>
     *
     * @return The Maven groupId string.
     */
    public String getMavenGroupId() {
        return "uno.anahata";
    }

    /**
     * Resolves the Maven Artifact ID of this specific host container module.
     * <p>
     * <b>Development Notice:</b> Subclasses representing specific host
     * environments (e.g. {@code anahata-asi-desktop}, {@code anahata-asi-nb})
     * should override this method so that
     * {@link #getContainerImplementationVersion()} can fish the build version
     * from {@code /META-INF/maven/<groupId>/<artifactId>/pom.properties} when
     * running directly off {@code target/classes} in development mode.
     * </p>
     *
     * @return The Maven artifactId string, or {@code null} if unknown.
     */
    public String getMavenArtifactId() {
        return null;
    }

    /**
     * Resolves the implementation version of this specific host container
     * artifact.
     * <p>
     * <b>Resolution Hierarchy:</b>
     * <ol>
     * <li>Queries {@code getClass().getPackage().getImplementationVersion()}
     * (active in packaged production JARs and NBMs).</li>
     * <li>In development mode (when running off {@code target/classes}), fishes
     * the version from
     * {@code /META-INF/maven/<getMavenGroupId()>/<getMavenArtifactId()>/pom.properties}
     * on the classpath.</li>
     * <li>Falls back to {@link #getAsiCoreImplementationVersion()}.</li>
     * </ol>
     *
     * @return The container implementation version string, or {@code null} if
     * unresolved.
     */
    public String getContainerImplementationVersion() {
        Package pkg = getClass().getPackage();
        if (pkg != null) {
            String implVer = pkg.getImplementationVersion();
            if (implVer != null && !implVer.isBlank()) {
                return implVer;
            }
        }

        String groupId = getMavenGroupId();
        String artifactId = getMavenArtifactId();
        if (groupId != null && artifactId != null) {
            String resPath = "/META-INF/maven/" + groupId + "/" + artifactId + "/pom.properties";
            try (var is = getClass().getResourceAsStream(resPath)) {
                if (is != null) {
                    var props = new Properties();
                    props.load(is);
                    String pomVer = props.getProperty("version");
                    if (pomVer != null && !pomVer.isBlank()) {
                        return pomVer;
                    }
                }
            } catch (Exception ignored) {
            }
        }

        return getAsiCoreImplementationVersion();
    }

    /**
     * Resolves the clean container version string used for the container
     * directory.
     * <p>
     * Discards any qualifiers or build timestamps after the first dash ('-').
     * For example, '1.2.0-20260904' or '1.2.0-SNAPSHOT' becomes '1.2.0'.
     * </p>
     *
     * @return The clean version string, or {@code null} if unresolved.
     */
    public String getContainerVersion() {
        String ver = getContainerImplementationVersion();
        if (ver == null || ver.isBlank()) {
            return null;
        }
        int dashIdx = ver.indexOf('-');
        return (dashIdx != -1) ? ver.substring(0, dashIdx).trim() : ver.trim();
    }

    /**
     * Resolves the unversioned base directory for this container (either
     * {@link #customRootDirectory} when explicitly configured or
     * {@code ~/.anahata/asi/<asiContainerId>}).
     *
     * @return The verified base directory path.
     * @throws java.io.IOException If creating the directory fails.
     */
    protected Path resolveContainerBaseDirectory() throws IOException {
        if (customRootDirectory != null) {
            return ensureDir(customRootDirectory);
        }
        return getWorkDirSubDir(asiContainerId);
    }

    /**
     * Gets the root working directory for this specific host application
     * instance. e.g., ~/.anahata/asi/netbeans or ~/.anahata/asi/netbeans/1.2.0
     *
     * @return The application-specific working directory path.
     * @throws IOException If creating the directory fails.
     */
    public Path getContainerRootDirectory() throws IOException {
        Path base = resolveContainerBaseDirectory();
        String version = getContainerVersion();
        if (version != null && !version.isBlank()) {
            Path dir = getSubdirectory(base, version);
            if (!AsiContainerProperties.exists(dir)) {
                AsiContainerProperties.save(dir, version, asiContainerId, Instant.now());
            }
            return dir;
        }
        return base;
    }

    /**
     * Gets a named subdirectory within this host application's working
     * directory, creating it if it doesn't exist. e.g.,
     * ~/.anahata/asi/netbeans/sessions
     *
     * @param name The name of the subdirectory.
     * @return The Path to the application-specific subdirectory.
     * @throws IOException If creating the directory fails.
     */
    public Path getContainerRootSubdirectory(String name) throws IOException {
        return getSubdirectory(getContainerRootDirectory(), name);
    }

    /**
     * Retrieves the creation time of this container's directory from metadata
     * or filesystem attributes.
     *
     * @return The creation {@link Instant}, or {@code null} if it could not be
     * determined.
     */
    public Instant getContainerCreationTime() {
        try {
            Path dir = getContainerRootDirectory();
            Optional<AsiContainerProperties> propsOpt = AsiContainerProperties.load(dir);
            if (propsOpt.isPresent() && propsOpt.get().getCreationTime() != null) {
                return propsOpt.get().getCreationTime();
            }
            BasicFileAttributes attrs = Files.readAttributes(dir, BasicFileAttributes.class);
            return attrs.creationTime().toInstant();
        } catch (Exception e) {
            log.warn("Could not read creation time for container directory: {}", e.getMessage());
            return null;
        }
    }

    /**
     * Gets the directory where persisted AI provider entities are stored.
     *
     * @return The providers directory path.
     * @throws IOException If creating the directory fails.
     */
    public Path getProvidersDir() throws IOException {
        return getContainerRootSubdirectory("providers");
    }

    /**
     * Gets the directory where AI provider entities that failed to load are
     * moved.
     *
     * @return The unloadable providers directory path.
     * @throws IOException If creating the directory fails.
     */
    public Path getUnloadableProvidersDir() throws IOException {
        return getSubdirectory(getProvidersDir(), "unloadable");
    }

    /**
     * Gets the directory where AGI session templates are stored.
     *
     * @return The templates directory path.
     * @throws IOException If creating the directory fails.
     */
    public Path getTemplatesDir() throws IOException {
        return getContainerRootSubdirectory("templates");
    }

    /**
     * Gets the directory where active AGI template directories are stored.
     *
     * @return The active templates directory path.
     * @throws IOException If creating the directory fails.
     */
    public Path getActiveTemplatesDir() throws IOException {
        return getSubdirectory(getTemplatesDir(), "active");
    }

    /**
     * Gets the directory where disposed AGI templates are moved.
     *
     * @return The disposed templates directory path.
     * @throws IOException If creating the directory fails.
     */
    public Path getDisposedTemplatesDir() throws IOException {
        return getSubdirectory(getTemplatesDir(), "disposed");
    }

    /**
     * Gets the directory where AGI templates that failed to load are moved.
     *
     * @return The unloadable templates directory path.
     * @throws IOException If creating the directory fails.
     */
    public Path getUnloadableTemplatesDir() throws IOException {
        return getSubdirectory(getTemplatesDir(), "unloadable");
    }

    /**
     * Creates a new agi session blueprint. Overridden by concrete containers to
     * provide product-specific configurations (e.g., NetBeansAgiConfig).
     *
     * @return The new agi configuration.
     */
    public abstract AgiConfig createNewAgiConfig();

    /**
     * Gets an unmodifiable list of all registered AI providers that are
     * effectively enabled (the provider is enabled and either does not require
     * an API key or has valid keys configured).
     *
     * @return A list of effectively enabled providers.
     */
    public List<AbstractAiProvider> getEffectivelyEnabledProviders() {
        return getAllProviders().stream()
                .filter(AbstractAiProvider::isEffectivelyEnabled)
                .collect(Collectors.toList());
    }

    /**
     * Checks if any of the AI providers configured in the global template have
     * at least one valid API key.
     *
     * @return true if keys are configured, false otherwise.
     */
    public boolean hasAnyProviderConfigured() {
        return !getEffectivelyEnabledProviders().isEmpty();
    }

    /**
     * Authoritatively creates, configures, registers, and opens a brand-new Agi
     * session using the user's preferred template.
     *
     * @return The newly created and opened Agi session.
     */
    public final Agi createNewAgi() {
        Agi defaultTemplate = getDefaultTemplate();
        if (defaultTemplate != null) {
            return createNewAgiFromTemplate(defaultTemplate);
        }
        return createNewAgi(createNewAgiConfig());
    }

    /**
     * Authoritatively creates, configures, registers, and opens a brand-new Agi
     * session using the clean framework config, bypassing any default template.
     *
     * @return The newly created and opened Agi session.
     */
    public final Agi createNewBlankAgi() {
        return createNewAgi(createNewAgiConfig());
    }

    /**
     * Authoritatively creates, configures, registers, and opens a brand-new Agi
     * session with the provided configuration.
     * <p>
     * Implementation details: This method orchestrates the creation, initial
     * setup, pooling, and initial opening in one atomic weld. It is the primary
     * entry point for spawning new intelligence instances.</p>
     *
     * @param config The session configuration.
     * @return The newly created and opened Agi session.
     */
    public final Agi createNewAgi(AgiConfig config) {
        Agi agi = new Agi(config);
        configureNewAgi(agi);
        registerActiveAgi(agi);
        open(agi);
        return agi;
    }

    /**
     * authoritatively requests that the specified agi session be opened and
     * brought to the front in the host UI.
     *
     * @param agi The agi session to open.
     */
    public void open(@NonNull Agi agi) {
        boolean stateChanged = !agi.isOpen();
        if (stateChanged) {
            log.info("Requesting open for session: {}", agi.getShortId());
            agi.setOpen(true);
        }

        // Always invoke the hook: if it's already open, the environment 
        // uses this to 'Focus' (select the tab).
        onAgiOpened(agi);
    }

    /**
     * Authoritatively requests that the specified agi session's UI tab or
     * window be closed.
     *
     * @param agi The agi session to close.
     */
    public void close(@NonNull Agi agi) {
        if (!agi.isOpen()) {
            return;
        }

        log.info("Requesting close for session: {}", agi.getShortId());
        agi.setOpen(false);
        onAgiClosed(agi);
    }

    /**
     * Retrieves the platform-specific UI component associated with an Agi
     * session.
     *
     * @param agi The session.
     * @return The UI component (e.g., AgiPanel or AgiTopComponent).
     */
    public abstract Object getUI(Agi agi);

    /**
     * Internal logic for session pooling and common hook invocation.
     *
     * @param agi The session to register.
     */
    private void registerActiveAgi(Agi agi) {
        synchronized (activeAgis) {
            for (Agi existing : activeAgis) {
                if (existing.getConfig().getSessionId().equals(agi.getConfig().getSessionId())) {
                    log.warn("Agi session {} already registered. Skipping.", agi.getConfig().getSessionId());
                    return;
                }
            }
            List<Agi> old = new ArrayList<>(activeAgis);
            activeAgis.add(agi);

            // Common hook for host-aware onboarding
            onAgiRegistered(agi);

            propertyChangeSupport.firePropertyChange("activeAgis", old, Collections.unmodifiableList(activeAgis));
            log.info("Registered agi session: {}", agi.getConfig().getSessionId());
        }
    }

    /**
     * Authoritatively clones an existing Agi session or template.
     * <p>
     * Implementation details: Performs a deep clone using Kryo, assigns the new
     * session ID, and updates the nickname. By placing this logic in the core
     * container, we ensure architectural purity across different UI frameworks.
     * </p>
     *
     * @param agi The source Agi session to clone.
     * @param newSessionId Optional custom ID for the cloned session or
     * template. If null or blank, a random UUID is generated.
     * @return The newly cloned and registered Agi session.
     */
    public Agi cloneAgi(@NonNull Agi agi, String newSessionId) {
        log.info("Cloning {}: {}", isTemplate(agi) ? "template" : "session", agi.getConfig().getSessionId());
        try {
            Path sourceDir = getAgiDir(agi);
            Agi clonedAgi = KryoUtils.clone(agi);

            String targetId = (newSessionId != null && !newSessionId.isBlank())
                    ? newSessionId
                    : UUID.randomUUID().toString();
            clonedAgi.getConfig().setSessionId(targetId);

            clonedAgi.bindToContainer(this);

            String currentNick = clonedAgi.getNickname();
            if (currentNick != null && !currentNick.isBlank()) {
                clonedAgi.setNickname(currentNick + " (Clone)");
            } else {
                clonedAgi.setNickname("Clone");
            }

            if (isTemplate(agi)) {
                registerTemplate(clonedAgi);
                ThoughtSignatureStore.copyAll(sourceDir, getAgiDir(clonedAgi));
                saveAgi(clonedAgi);
            } else {
                registerActiveAgi(clonedAgi);
                ThoughtSignatureStore.copyAll(sourceDir, getAgiDir(clonedAgi));
                saveAgi(clonedAgi);
                open(clonedAgi);
            }

            log.info("Cloned successfully into: {}", targetId);
            return clonedAgi;
        } catch (Exception e) {
            log.error("Failed to clone session {}", agi.getConfig().getSessionId(), e);
            throw new RuntimeException("Failed to clone session", e);
        }
    }

    /**
     * Authoritatively clones an existing Agi session or template with an
     * auto-generated UUID.
     *
     * @param agi The source Agi session to clone.
     * @return The newly cloned and registered Agi session.
     */
    public Agi cloneAgi(@NonNull Agi agi) {
        return AbstractAsiContainer.this.cloneAgi(agi, null);
    }

    /**
     * Unregisters a agi session from this configuration and triggers host-aware
     * cleanup hooks.
     *
     * @param agi The agi session to unregister.
     */
    public void unregisterAgi(Agi agi) {
        synchronized (activeAgis) {
            List<Agi> old = new ArrayList<>(activeAgis);
            if (activeAgis.remove(agi)) {
                onAgiUnregistered(agi);
                propertyChangeSupport.firePropertyChange("activeAgis", old, Collections.unmodifiableList(activeAgis));
                log.info("Unregistered agi session: {}", agi.getConfig().getSessionId());
            }
        }
    }

    /**
     * Gets an unmodifiable list of all active agi sessions.
     *
     * @return The list of active agis.
     */
    public List<Agi> getActiveAgis() {
        synchronized (activeAgis) {
            return Collections.unmodifiableList(new ArrayList<>(activeAgis));
        }
    }

    /**
     * Retrieves an active Agi instance from the container pool by its unique
     * UUID / session ID.
     *
     * @param uuid The unique UUID or session ID of the Agi instance.
     * @return The matching Agi instance, or {@code null} if not found or if
     * uuid is null.
     */
    public Agi getAgi(String uuid) {
        if (uuid == null || uuid.isBlank()) {
            throw new IllegalArgumentException("AGI UUID cannot be null or blank");
        }
        synchronized (activeAgis) {
            Agi agi = activeAgis.stream()
                    .filter(a -> uuid.equals(a.getConfig().getSessionId()))
                    .findFirst()
                    .orElse(null);
            if (agi == null) {
                throw new IllegalArgumentException("No active AGI session found with UUID: " + uuid);
            }
            return agi;
        }
    }

    /**
     * Retrieves all active Agi sessions spawned by a specific parent.
     *
     * @param parentUuid The UUID of the parent session.
     * @return A list of child sessions.
     */
    public List<Agi> getChildrenAgis(String parentUuid) {
        if (parentUuid == null) {
            return Collections.emptyList();
        }
        synchronized (activeAgis) {
            return activeAgis.stream()
                    .filter(a -> parentUuid.equals(a.getConfig().getParentUuid()))
                    .toList();
        }
    }

    /**
     * Gets an unmodifiable list of all agi sessions that are currently
     * logically open in the host UI.
     *
     * @return The list of open agis.
     */
    public List<Agi> getOpenAgis() {
        synchronized (activeAgis) {
            return activeAgis.stream()
                    .filter(Agi::isOpen)
                    .toList();
        }
    }

    /**
     * Resolves in-context resources under a given filesystem path across all
     * open AGI sessions.
     *
     * @param path The filesystem path to check.
     * @return A map of open AGI sessions to their matching resources (only
     * sessions with matching items).
     */
    public Map<Agi, List<Resource>> getSessionResourcesUnderPath(@NonNull Path path) {
        Map<Agi, List<Resource>> result = new LinkedHashMap<>();
        for (Agi agi : getOpenAgis()) {
            List<Resource> found = agi.getResourceManager().findUnderPath(path);
            if (!found.isEmpty()) {
                result.put(agi, found);
            }
        }
        return result;
    }

    /**
     * Hook invoked whenever a session enters the active pool.
     * <p>
     * Implementation details: Attaches a reactive bridge listener to the
     * session and its {@link uno.anahata.asi.agi.resource.ResourceManager}.
     * Whenever resources are registered or unregistered (via drag-and-drop,
     * context menu, or AI tool calls), or when the session nickname or
     * visibility changes, {@link #onSessionContextChanged(Agi, String)} is
     * invoked.
     * </p>
     *
     * @param agi The registered session.
     */
    public void onAgiRegistered(Agi agi) {
        PropertyChangeListener listener = evt -> {
            String prop = evt.getPropertyName();
            boolean isVisibilityChange = "open".equals(prop);
            if (isVisibilityChange || agi.isOpen()) {
                if ("nickname".equals(prop) || "resources".equals(prop) || isVisibilityChange) {
                    onSessionContextChanged(agi, prop);
                }
            }
        };

        agi.getResourceManager().addPropertyChangeListener("resources", listener);
        agi.addPropertyChangeListener(listener);
        sessionListeners.put(agi.getConfig().getSessionId(), listener);
    }

    /**
     * Hook invoked whenever a session is removed from the active pool.
     * <p>
     * Implementation details: Detaches the reactive bridge listener from the
     * session and its resource manager, then notifies
     * {@link #onSessionContextChanged(Agi, String)} to allow host IDEs to clear
     * stale badges.
     * </p>
     *
     * @param agi The unregistered session.
     */
    public void onAgiUnregistered(Agi agi) {
        PropertyChangeListener listener = sessionListeners.remove(agi.getConfig().getSessionId());
        if (listener != null) {
            agi.getResourceManager().removePropertyChangeListener("resources", listener);
            agi.removePropertyChangeListener(listener);
        }
        onSessionContextChanged(agi, null);
    }

    /**
     * Hook invoked whenever an AGI session's context, resources, nickname, or
     * visibility state changes, or when a session is unregistered.
     * <p>
     * Subclasses (such as NetBeans and IntelliJ containers) override this
     * method to trigger host IDE project view tree repaints.
     * </p>
     *
     * @param agi The session whose state changed.
     * @param propertyName The property that changed ("resources", "nickname",
     * "open", or null on unregistration).
     */
    protected void onSessionContextChanged(Agi agi, String propertyName) {
    }

    /**
     * Hook invoked to perform initial post-birth configuration of a new Agi.
     * <p>
     * Implementation details: Applies the global default provider and model
     * from preferences if they are configured.
     * </p>
     *
     * @param agi The new session.
     */
    protected void configureNewAgi(Agi agi) {
        if (agi.getConfig().getSelectedModelRef() != null) {
            log.info("Applying DNA-defined default model ({}) to new session", agi.getConfig().getSelectedModelRef());
            agi.getConfig().getSelectedModelRef().resolve().ifPresent(agi::setSelectedModel);
        }
    }

    /**
     * Hook invoked when a session has been logically opened.
     *
     * @param agi The opened session.
     */
    protected abstract void onAgiOpened(Agi agi);

    /**
     * Hook invoked when a session has been logically closed.
     *
     * @param agi The closed session.
     */
    protected abstract void onAgiClosed(Agi agi);

    // --- SESSION PERSISTENCE ---
    /**
     * Gets the directory where active agi sessions are stored.
     *
     * @return The sessions directory path.
     */
    @SneakyThrows
    public Path getSessionsDir() {
        return getContainerRootSubdirectory("sessions");
    }

    /**
     * Gets the directory where active agi session directories are stored.
     *
     * @return The active sessions directory path.
     */
    @SneakyThrows
    public Path getActiveSessionsDir() {
        return getSubdirectory(getSessionsDir(), "active");
    }

    /**
     * Gets the directory where manually saved agi sessions are stored.
     *
     * @return The saved sessions directory path.
     */
    @SneakyThrows
    public Path getSavedSessionsDir() {
        return getSubdirectory(getSessionsDir(), "saved");
    }

    /**
     * Gets the directory where disposed agi sessions are moved.
     *
     * @return The disposed sessions directory path.
     */
    @SneakyThrows
    public Path getDisposedSessionsDir() {
        return getSubdirectory(getSessionsDir(), "disposed");
    }


    /**
     * Ensures that a given directory exists on disk, creating it if missing.
     *
     * @param dir The directory path to verify and create.
     * @return The verified directory path.
     * @throws IOException If creating the directory fails.
     */
    public static Path ensureDir(Path dir) throws IOException {
        if (!Files.exists(dir)) {
            Files.createDirectories(dir);
        }
        return dir;
    }

    /**
     * Resolves a named subdirectory against a parent path, ensuring it exists
     * on disk.
     *
     * @param parent The parent directory path.
     * @param subdirName The name of the child directory.
     * @return The verified subdirectory path.
     * @throws IOException If directory creation fails.
     */
    public static Path getSubdirectory(Path parent, String subdirName) throws IOException {
        Path dir = parent.resolve(subdirName);
        return ensureDir(dir);
    }

    /**
     * Performs an automatic backup of the session using Kryo serialization.
     * <p>
     * Implementation details: Only proceeds if the agi is in a stable state
     * (IDLE, TOOL_PROMPT, etc.) to prevent serialization during volatile
     * operations like streaming.</p>
     *
     * @param agi The agi session to save.
     * @param reason A description of why the save was triggered.
     */
    public void autoSaveSession(Agi agi, String reason) throws IOException {
        AgiStatus status = agi.getStatusManager().getCurrentStatus();

        boolean isStable = status == AgiStatus.IDLE
                || status == AgiStatus.TOOL_PROMPT
                || status == AgiStatus.CANDIDATE_CHOICE_PROMPT
                || status == AgiStatus.ERROR
                || status == AgiStatus.AUTO_EXECUTING_TOOLS
                || status == AgiStatus.MAX_RETRIES_REACHED;

        if (!isStable) {
            log.info("Skipping {} auto-save for session {} - agi is currently in volatile state: {}",
                    reason, agi.getConfig().getSessionId(), status);
            return;
        }

        log.info("auto-save for {} {} - status: {} - reason: {}",
                isTemplate(agi) ? "template" : "session", agi.getConfig().getSessionId(), status, reason);

        saveAgi(agi);
    }

    /**
     * Gets the primary persistence directory for the given AGI session or
     * template.
     *
     * @param agi The AGI instance.
     * @return The templates directory if template, or sessions directory if
     * active session.
     * @throws IOException If creating the directory fails.
     */
    public Path getPersistenceDir(Agi agi) throws IOException {
        return isTemplate(agi) ? getActiveTemplatesDir() : getActiveSessionsDir();
    }

    /**
     * Gets the dedicated directory for the specified AGI session or template on
     * disk.
     *
     * @param agi The AGI instance.
     * @return The directory path.
     * @throws IOException If creating the directory fails.
     */
    public Path getAgiDir(@NonNull Agi agi) throws IOException {
        Path base = getPersistenceDir(agi);
        Path dir = base.resolve(agi.getConfig().getSessionId());
        return ensureDir(dir);
    }

    /**
     * Saves the AGI instance to its designated persistence directory.
     *
     * @param agi The AGI instance to save.
     * @throws IOException If saving fails.
     */
    public void saveAgi(Agi agi) throws IOException {
        saveAgiTo(agi, getPersistenceDir(agi));
    }

    /**
     * Manually saves the session to the 'saved' directory, or to templates if
     * template.
     *
     * @param agi The agi session to save.
     */
    public void manualSaveSession(Agi agi) throws IOException {
        if (isTemplate(agi)) {
            saveAgi(agi);
        } else {
            saveAgi(agi);
            Path sourceDir = getAgiDir(agi);
            Path destDir = getSavedSessionsDir().resolve(agi.getConfig().getSessionId());
            ensureDir(destDir);
            FileUtils.copyDirectory(sourceDir.toFile(), destDir.toFile());
            log.info("Manually saved session {} directory to {}", agi.getConfig().getSessionId(), destDir);
        }
    }

    /**
     * Serializes and saves an Agi session to its dedicated directory in
     * parallel (Kryo binary and just-in-case plain-text) using the container's
     * executor.
     *
     * @param agi The Agi session to save.
     * @param dir The destination base directory.
     * @throws IOException If saving fails.
     */
    private void saveAgiTo(Agi agi, Path dir) throws IOException {
        synchronized (agi) {
            String sessionId = agi.getConfig().getSessionId();
            Path agiDir = dir.resolve(sessionId);
            ensureDir(agiDir);

            Path kryoFile = agiDir.resolve(sessionId + ".kryo");
            Path textFile = agiDir.resolve(sessionId + "-just-in-case.txt");

            log.info("Saving session {} in parallel to {}", sessionId, agiDir);

            CompletableFuture<Void> kryoTask = CompletableFuture.runAsync(() -> {
                try {
                    KryoUtils.saveToFile(agi, kryoFile);
                } catch (Exception e) {
                    log.error("Failed to save Kryo file for session {}", sessionId, e);
                }
            }, getExecutor());

            CompletableFuture<Void> textTask = CompletableFuture.runAsync(() -> {
                try {
                    String text = AgiPlainTextSerializer.getInstance().serialize(agi);
                    Files.writeString(textFile, text, StandardCharsets.UTF_8);
                } catch (Exception e) {
                    log.error("Failed to save just-in-case text file for session {}", sessionId, e);
                }
            }, getExecutor());

            CompletableFuture.allOf(kryoTask, textTask).join();
        }
    }

    /**
     * Permanently disposes of a agi session or template, shutting it down and
     * moving its directory (or legacy file) to the 'disposed' directory.
     *
     * @param agi The agi session to dispose.
     */
    @SneakyThrows
    public void dispose(Agi agi) {
        String sessionId = agi.getConfig().getSessionId();
        log.info("Disposing {}: {}", isTemplate(agi) ? "template" : "session", sessionId);

        // 0. Authoritatively close the UI if it's open
        close(agi);

        // 1. Shutdown the agi (stops executors, etc.)
        agi.shutdown();

        // 2. Move directory from active to disposed
        Path activeDir = isTemplate(agi)
                ? getActiveTemplatesDir().resolve(sessionId)
                : getActiveSessionsDir().resolve(sessionId);

        Path disposedDir = isTemplate(agi)
                ? getDisposedTemplatesDir().resolve(sessionId)
                : getDisposedSessionsDir().resolve(sessionId);

        if (Files.exists(activeDir)) {
            Files.move(activeDir, disposedDir, StandardCopyOption.REPLACE_EXISTING);
            log.info("Moved directory to disposed: {}", disposedDir);
        }

        // 3. Unregister from list (fires property change)
        if (isTemplate(agi)) {
            unregisterTemplate(agi);
        } else {
            unregisterAgi(agi);
        }
    }

    /**
     * Imports an Agi session from an external file. The session is assigned a
     * new ID to avoid collisions and registered as a new active agi.
     *
     * @param path The path to the serialized session file.
     * @return The imported Agi session.
     * @throws IOException If reading the session file fails.
     */
    public Agi importSession(Path path) throws IOException {
        log.info("Importing session from {}", path);
        Agi agi = KryoUtils.loadFromFile(path, Agi.class);

        // Always generate a new session ID for imported sessions to avoid collisions
        agi.getConfig().setSessionId(UUID.randomUUID().toString());

        agi.bindToContainer(this);
        registerActiveAgi(agi);
        Path sourceDir = path.getParent();
        if (sourceDir != null) {
            ThoughtSignatureStore.copyAll(sourceDir, getAgiDir(agi));
        }
        return agi;
    }

    /**
     * Deserializes an Agi instance from a file and rebinds it to this container.
     * <p>
     * On Kryo deserialization failure:
     * <ul>
     *   <li>For templates, moves the incompatible template directory to {@code templates/unloadable/}.</li>
     *   <li>For active sessions, performs <b>in-place same-UUID recovery</b> inside the existing
     *   session directory so all per-AGI artifacts (classpaths, compiled sources, profiles, work files)
     *   and parent/UI UUID references remain intact: renames {@code <uuid>.kryo} to
     *   {@code <uuid>-unloadable-<timestamp>.kryo}, renames any {@code <uuid>-just-in-case.txt} to
     *   {@code <uuid>-crashed-<timestamp>-just-in-case.txt} so subsequent auto-saves cannot overwrite it,
     *   and initializes a fresh AGI with the same UUID and the backup attached as a loaded resource.</li>
     * </ul>
     * </p>
     *
     * @param path The path to the serialized AGI file.
     * @return The loaded (or in-place recovered) Agi instance, or null if template loading or recovery failed.
     */
    public Agi loadAgi(Path path) {
        try {
            log.info("Loading AGI from {}", path);
            Agi agi = KryoUtils.loadFromFile(path, Agi.class);
            agi.bindToContainer(this);
            return agi;
        } catch (Throwable t) {
            log.error("Failed to load AGI from {}.", path, t);
            try {
                Path sessionDir = path.getParent();
                boolean isTemplate = path.startsWith(getTemplatesDir());
                if (isTemplate) {
                    Path destDir = getUnloadableTemplatesDir().resolve(sessionDir.getFileName());
                    if (Files.exists(sessionDir)) {
                        Files.move(sessionDir, destDir, StandardCopyOption.REPLACE_EXISTING);
                        log.info("Moved incompatible template directory to: {}", destDir);
                        addNotification("Incompatible template moved to unloadable: " + sessionDir.getFileName());
                    }
                    return null;
                }
                return recoverCrashedSessionInPlace(path, sessionDir, t);
            } catch (Exception e) {
                log.error("Failed to recover incompatible AGI at {}: {}", path, e.getMessage(), e);
            }
            return null;
        }
    }

    /**
     * Performs in-place same-UUID recovery for a session whose {@code .kryo} file failed to
     * deserialize, preserving the entire session directory and safely archiving both the unloadable
     * Kryo file and the previous {@code just-in-case.txt} backup before persisting the fresh session.
     *
     * @param kryoPath The path to the unloadable {@code <uuid>.kryo} file.
     * @param sessionDir The existing session directory under {@code sessions/active/<uuid>/}.
     * @param cause The deserialization failure cause.
     * @return The newly initialized, persisted recovery {@link Agi} sharing the original UUID.
     * @throws IOException If archiving files or saving the recovered session fails.
     */
    private Agi recoverCrashedSessionInPlace(Path kryoPath, Path sessionDir, Throwable cause) throws IOException {
        String sessionId = sessionDir.getFileName().toString();
        String ts = CRASH_ARCHIVE_FORMAT.format(LocalDateTime.now());

        Path archivedKryo = sessionDir.resolve(sessionId + "-unloadable-" + ts + ".kryo");
        if (Files.exists(kryoPath)) {
            Files.move(kryoPath, archivedKryo, StandardCopyOption.REPLACE_EXISTING);
            log.info("Archived unloadable Kryo file in place: {} -> {}", kryoPath, archivedKryo);
        }

        Path liveBackup = sessionDir.resolve(sessionId + "-just-in-case.txt");
        Path archivedBackup = null;
        String originalNickname = null;
        if (Files.isRegularFile(liveBackup)) {
            archivedBackup = sessionDir.resolve(sessionId + "-crashed-" + ts + "-just-in-case.txt");
            Files.move(liveBackup, archivedBackup, StandardCopyOption.REPLACE_EXISTING);
            log.info("Preserved crashed just-in-case backup in place: {} -> {}", liveBackup, archivedBackup);
            originalNickname = extractNicknameFromBackup(archivedBackup);
        }

        AgiConfig config = createNewAgiConfig();
        config.setSessionId(sessionId);
        Agi recovered = new Agi(config);
        configureNewAgi(recovered);

        StringBuilder noticeText = new StringBuilder();
        noticeText.append("Serialized AGI could not be restored (`")
                .append(cause.getClass().getSimpleName())
                .append(": ")
                .append(cause.getMessage())
                .append("`).\n\n")
                .append("- Unloadable Kryo archived in place: `").append(archivedKryo.getFileName()).append("`\n")
                .append("- Session directory preserved intact: `").append(sessionDir).append("`\n");

        if (archivedBackup != null) {
            ResourceHandle handle = recovered.getConfig().createResourceHandle(archivedBackup.toUri());
            Resource backupResource = new Resource(handle);
            recovered.getResourceManager().register(backupResource, "In-place crash recovery backup");
            noticeText.append("- Plain-text backup preserved & loaded in context: `")
                    .append(archivedBackup.getFileName())
                    .append("`\n\nCheck the attached `just-in-case` file to recover where this session left off.");
        } else {
            noticeText.append("\nNo `just-in-case.txt` backup was found in this session directory.");
        }

        UserMessage notice = new UserMessage(recovered);
        notice.addTextPart(noticeText.toString());
        recovered.getContextManager().addMessage(notice);

        String recoveredNick = (originalNickname != null && !originalNickname.isBlank())
                ? originalNickname + " (Recovered)"
                : "Recovered " + recovered.getShortId();
        recovered.setNickname(recoveredNick);
        recovered.setOpen(true);
        saveAgi(recovered);

        addNotification("Recovered crashed session in place (same UUID): " + recoveredNick + " [" + sessionId + "]");
        log.info("Recovered crashed session {} in place as '{}'.", sessionId, recoveredNick);
        return recovered;
    }

    /**
     * Parses the original session nickname from the header of a plain-text {@code just-in-case.txt} backup.
     *
     * @param backupFile The archived plain-text backup path.
     * @return The extracted nickname, or {@code null} if not present.
     */
    private static String extractNicknameFromBackup(Path backupFile) {
        try (Stream<String> lines = Files.lines(backupFile, StandardCharsets.UTF_8)) {
            return lines.limit(12)
                    .filter(line -> line.startsWith("Nickname"))
                    .map(line -> {
                        int colon = line.indexOf(':');
                        return colon >= 0 ? line.substring(colon + 1).trim() : "";
                    })
                    .filter(s -> !s.isBlank())
                    .findFirst()
                    .orElse(null);
        } catch (IOException e) {
            log.warn("Could not parse nickname from backup {}: {}", backupFile, e.getMessage());
            return null;
        }
    }

    /**
     * Automatically migrates legacy flat {@code <id>.kryo} (and optional {@code <id>-just-in-case.txt})
     * files from a container persistence root (e.g. {@code sessions/} or {@code templates/}) into the
     * per-entity directory layout ({@code active/<id>/<id>.kryo}) so upgrades and plugin reloads never
     * lose existing sessions.
     *
     * @param legacyParentDir The parent persistence directory (e.g. {@code sessions/} or {@code templates/}).
     * @param activeDir The target {@code active/} directory.
     */
    private void migrateLegacyFlatKryoFiles(Path legacyParentDir, Path activeDir) {
        if (!Files.exists(legacyParentDir)) {
            return;
        }
        try (Stream<Path> stream = Files.list(legacyParentDir)) {
            List<Path> flatKryos = stream
                    .filter(Files::isRegularFile)
                    .filter(p -> p.getFileName().toString().endsWith(".kryo"))
                    .toList();
            for (Path flatKryo : flatKryos) {
                String fileName = flatKryo.getFileName().toString();
                String id = fileName.substring(0, fileName.length() - ".kryo".length());
                Path targetDir = ensureDir(activeDir.resolve(id));
                Path targetKryo = targetDir.resolve(fileName);
                if (!Files.exists(targetKryo)) {
                    Files.move(flatKryo, targetKryo, StandardCopyOption.REPLACE_EXISTING);
                    log.info("Migrated legacy flat Kryo file {} -> {}", flatKryo, targetKryo);
                    Path flatJustInCase = legacyParentDir.resolve(id + "-just-in-case.txt");
                    if (Files.isRegularFile(flatJustInCase)) {
                        Files.move(flatJustInCase, targetDir.resolve(flatJustInCase.getFileName()), StandardCopyOption.REPLACE_EXISTING);
                    }
                }
            }
        } catch (IOException e) {
            log.error("Failed migrating legacy flat Kryo files from {}: {}", legacyParentDir, e.getMessage(), e);
        }
    }

    /**
     * Scans a directory for session directories in parallel using the
     * container's executor, deserializes each via {@link #loadAgi(Path)}, and
     * invokes the registration callback as each finishes loading.
     *
     * @param dir The directory to load from.
     * @param registrationCallback The callback to invoke for each successfully
     * loaded AGI.
     * @return The count of successfully loaded AGIs.
     */
    public int loadAgis(Path dir, Consumer<Agi> registrationCallback) {
        if (!Files.exists(dir)) {
            return 0;
        }
        AtomicInteger count = new AtomicInteger(0);
        try (Stream<Path> stream = Files.list(dir)) {
            List<Path> kryoFiles = stream
                    .filter(Files::isDirectory)
                    .map(subDir -> subDir.resolve(subDir.getFileName().toString() + ".kryo"))
                    .filter(Files::exists)
                    .toList();

            if (kryoFiles.isEmpty()) {
                return 0;
            }

            List<CompletableFuture<Void>> futures = kryoFiles.stream()
                    .map(p -> CompletableFuture.runAsync(() -> {
                        Agi agi = loadAgi(p);
                        if (agi != null) {
                            registrationCallback.accept(agi);
                            count.incrementAndGet();
                        }
                    }, getExecutor()))
                    .toList();

            CompletableFuture.allOf(futures.toArray(new CompletableFuture[0])).join();
        } catch (IOException e) {
            log.error("Failed to list directory: {}", dir, e);
        }
        return count.get();
    }

    /**
     * Scans the active sessions directory and loads all serialized active Agi
     * sessions. Automatically migrates legacy flat {@code .kryo} files and
     * recovers any unloadable sessions in place under their original UUID and directory.
     *
     * @return The number of sessions loaded or recovered.
     */
    @SneakyThrows
    public int loadSessions() {
        Path activeDir = getActiveSessionsDir();
        migrateLegacyFlatKryoFiles(getSessionsDir(), activeDir);
        return loadAgis(activeDir, this::registerActiveAgi);
    }

    // --- TEMPLATE MANAGEMENT ---
    /**
     * Checks if the given session is an AGI template managed by this container.
     *
     * @param agi The AGI session to check.
     * @return true if the session is registered in the templates list.
     */
    public boolean isTemplate(@NonNull Agi agi) {
        synchronized (templates) {
            return templates.contains(agi);
        }
    }

    /**
     * Scans the active templates directory and loads all serialized AGI
     * templates into memory, automatically migrating legacy flat template files.
     *
     * @return The number of templates loaded from disk.
     */
    @SneakyThrows
    public int loadTemplatesFromDisk() {
        Path activeDir = getActiveTemplatesDir();
        migrateLegacyFlatKryoFiles(getTemplatesDir(), activeDir);
        return loadAgis(activeDir, this::registerTemplate);
    }

    /**
     * Gets an unmodifiable list of all registered AGI templates.
     *
     * @return List of AGI templates.
     */
    public List<Agi> getTemplates() {
        synchronized (templates) {
            return Collections.unmodifiableList(new ArrayList<>(templates));
        }
    }

    /**
     * Finds the default template whose session ID is "default"
     * (case-insensitive).
     *
     * @return The default template, or null if none is configured.
     */
    public Agi getDefaultTemplate() {
        synchronized (templates) {
            return templates.stream()
                    .filter(t -> "default".equalsIgnoreCase(t.getConfig().getSessionId()))
                    .findFirst()
                    .orElse(null);
        }
    }

    /**
     * Registers a template instance into the container's template registry and
     * fires a property change event. If a template with the same session ID
     * already exists, it is replaced.
     *
     * @param templateAgi The template to register.
     */
    public void registerTemplate(@NonNull Agi templateAgi) {
        synchronized (templates) {
            List<Agi> old = new ArrayList<>(templates);
            templates.removeIf(t -> t.getConfig().getSessionId().equals(templateAgi.getConfig().getSessionId()));
            templates.add(templateAgi);
            propertyChangeSupport.firePropertyChange("templates", old, Collections.unmodifiableList(templates));
            log.info("Registered AGI template: {}", templateAgi.getConfig().getSessionId());
        }
    }

    /**
     * Unregisters a template from the container's template registry and fires a
     * property change event.
     *
     * @param templateAgi The template to unregister.
     */
    public void unregisterTemplate(Agi templateAgi) {
        synchronized (templates) {
            List<Agi> old = new ArrayList<>(templates);
            if (templates.remove(templateAgi)) {
                propertyChangeSupport.firePropertyChange("templates", old, Collections.unmodifiableList(templates));
                log.info("Unregistered AGI template: {}", templateAgi.getConfig().getSessionId());
            }
        }
    }

    /**
     * Authoritatively creates and opens a new active AGI session cloned
     * directly from a template file on disk.
     *
     * @param templateId The unique ID of the template.
     * @return The newly created, active, and opened AGI session.
     */
    public Agi createNewAgiFromTemplate(String templateId) {
        log.info("Creating new AGI session from template: {}", templateId);
        try {
            Path templateDir = getActiveTemplatesDir().resolve(templateId);
            Path file = templateDir.resolve(templateId + ".kryo");
            Agi newAgi = KryoUtils.loadFromFile(file, Agi.class);
            String newSessionId = UUID.randomUUID().toString();
            newAgi.getConfig().setSessionId(newSessionId);
            newAgi.getConfig().setParentUuid(null);
            newAgi.bindToContainer(this);
            registerActiveAgi(newAgi);
            ThoughtSignatureStore.copyAll(templateDir, getAgiDir(newAgi));
            saveAgi(newAgi);
            open(newAgi);
            return newAgi;
        } catch (Exception e) {
            log.error("Failed to create AGI from template {}", templateId, e);
            throw new RuntimeException("Failed to create AGI from template", e);
        }
    }

    /**
     * Authoritatively creates and opens a new active AGI session cloned from a
     * template instance.
     *
     * @param templateAgi The template to clone from.
     * @return The newly created, active, and opened AGI session.
     */
    public Agi createNewAgiFromTemplate(Agi templateAgi) {
        return createNewAgiFromTemplate(templateAgi.getConfig().getSessionId());
    }

    /**
     * Creates and saves a new template cloned from an active AGI session,
     * preserving its nickname.
     *
     * @param sessionAgi The source session to base the template on.
     * @param templateId The unique template ID (used as sessionId and
     * filename).
     * @return The created template Agi.
     * @throws IOException If saving fails.
     */
    public Agi createTemplateFromSession(@NonNull Agi sessionAgi, @NonNull String templateId) throws IOException {
        Path sourceDir = getAgiDir(sessionAgi);
        Agi templateAgi = KryoUtils.clone(sessionAgi);
        templateAgi.getConfig().setSessionId(templateId);
        templateAgi.getConfig().setParentUuid(null);
        templateAgi.setOpen(false);
        templateAgi.setStagedUserMessage(null);
        templateAgi.bindToContainer(this);
        registerTemplate(templateAgi);
        ThoughtSignatureStore.copyAll(sourceDir, getAgiDir(templateAgi));
        saveAgi(templateAgi);
        return templateAgi;
    }

    /**
     * Creates, configures, and saves a fresh new template.
     *
     * @param templateId The unique template ID.
     * @return The created template Agi.
     * @throws IOException If saving fails.
     */
    public Agi createTemplate(@NonNull String templateId) throws IOException {
        AgiConfig config = createNewAgiConfig();
        config.setSessionId(templateId);
        Agi templateAgi = new Agi(config);
        configureNewAgi(templateAgi);
        registerTemplate(templateAgi);
        saveAgi(templateAgi);
        return templateAgi;
    }

    /**
     * Starts a dedicated low-priority daemon thread that polls API key files
     * once per second.
     * <p>
     * This ensures that external edits to key files on disk are detected within
     * 1 second without placing any synchronous disk I/O onto the Swing Event
     * Dispatch Thread (EDT).
     * </p>
     */
    private void startKeyFileWatcherThread() {
        keyWatcherThread = new Thread(() -> {
            while (!Thread.currentThread().isInterrupted() && keyWatcherRunning) {
                try {
                    Thread.sleep(1000);
                } catch (InterruptedException e) {
                    break;
                }
                for (AbstractAiProvider provider : providerRegistry.values()) {
                    try {
                        provider.reloadKeyPoolIfNeeded();
                    } catch (Throwable t) {
                        log.warn("Error checking key file for provider {}: {}", provider.getUuid(), t.getMessage());
                    }
                }
            }
        }, "anahata-asi-key-file-watcher");
        keyWatcherThread.setDaemon(true);
        keyWatcherThread.setPriority(Thread.MIN_PRIORITY);
        keyWatcherThread.start();
    }

    /**
     * Shuts down the container, interrupts the key watcher thread, and
     * terminates the shared executor.
     */
    public void shutdown() {
        log.info("Shutting down AsiContainer: {}", asiContainerId);
        ACTIVE_CONTAINERS.remove(asiContainerId, this);
        keyWatcherRunning = false;
        if (keyWatcherThread != null) {
            keyWatcherThread.interrupt();
            keyWatcherThread = null;
        }
        executor.shutdownNow();
    }

    /**
     * Gets the root Anahata AI working directory (e.g., ~/.anahata/asi or
     * $SNAP_USER_DATA/.anahata/asi).
     *
     * @return The root working directory path.
     */
    public static Path getWorkDir() {
        String snapUserData = System.getenv("SNAP_USER_DATA");
        if (snapUserData != null && !snapUserData.isBlank()) {
            return Paths.get(snapUserData, ".anahata", "asi");
        }
        return Paths.get(System.getProperty("user.home"), ".anahata", "asi");
    }

    /**
     * Gets a named subdirectory within the global root working directory,
     * creating it if it doesn't exist. This is used for shared resources like
     * provider configurations. e.g., ~/.anahata/asi/gemini
     *
     * @param name The name of the subdirectory.
     * @return The Path object for the subdirectory.
     */
    @SneakyThrows
    public static Path getWorkDirSubDir(String name) {
        return getSubdirectory(getWorkDir(), name);
    }
}
