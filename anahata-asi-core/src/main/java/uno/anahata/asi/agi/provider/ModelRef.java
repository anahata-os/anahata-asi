/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.provider;

import java.io.Serializable;
import java.util.Optional;
import lombok.AccessLevel;
import lombok.EqualsAndHashCode;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.NonNull;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.AbstractAsiContainer;

/**
 * Container-scoped soft reference identifying an AI model by its owning
 * provider UUID and model identifier.
 * <p>
 * Designed for Kryo persistence across sessions, templates, and toolkits (such
 * as {@code AgiConfig} and {@code Speech}) without serializing live
 * {@link AbstractModel} or {@link AbstractAiProvider} object graphs. Holds a
 * {@code transient} reference to the owning {@link AbstractAsiContainer} so
 * multiple independent ASI containers can coexist cleanly inside the same JVM.
 * </p>
 *
 * @author anahata
 */
@Getter
@NoArgsConstructor(access = AccessLevel.PROTECTED)
@EqualsAndHashCode(of = {"providerUuid", "modelId"})
public class ModelRef implements Serializable {

    /**
     * Transient reference to the owning container used for live provider and
     * model resolution. Restored via {@link #bind(AbstractAsiContainer)} after
     * deserialization.
     */
    private transient AbstractAsiContainer asiContainer;

    /**
     * The unique UUID of the target {@link AbstractAiProvider}.
     */
    private String providerUuid;

    /**
     * The provider-scoped model identifier (e.g.
     * {@code "models/gemini-flash-latest"} or {@code "gemini-4-neon"}).
     */
    private String modelId;

    /**
     * Constructs a container-bound {@code ModelRef} from explicit provider UUID
     * and model ID coordinates.
     *
     * @param asiContainer The owning ASI container.
     * @param providerUuid The unique UUID of the AI provider.
     * @param modelId The model identifier within that provider.
     */
    public ModelRef(@NonNull AbstractAsiContainer asiContainer, String providerUuid, String modelId) {
        this.asiContainer = asiContainer;
        this.providerUuid = StringUtils.trimToNull(providerUuid);
        this.modelId = StringUtils.trimToNull(modelId);
    }

    /**
     * Constructs a container-bound {@code ModelRef} from a live
     * {@link AbstractModel} instance.
     *
     * @param model The live model to reference.
     */
    public ModelRef(@NonNull AbstractModel model) {
        this(model.getProvider().getAsiContainer(), model.getProvider().getUuid(), model.getModelId());
    }

    /**
     * Binds or rebinds this reference to its owning
     * {@link AbstractAsiContainer} after Kryo deserialization.
     *
     * @param asiContainer The owning ASI container.
     */
    public void bind(@NonNull AbstractAsiContainer asiContainer) {
        this.asiContainer = asiContainer;
    }

    /**
     * Checks whether either the provider UUID or model ID is missing.
     *
     * @return {@code true} if this reference does not identify a concrete
     * model.
     */
    public boolean isEmpty() {
        return StringUtils.isBlank(providerUuid) || StringUtils.isBlank(modelId);
    }

    /**
     * Resolves the referenced {@link AbstractAiProvider} within the bound
     * {@link AbstractAsiContainer}.
     *
     * @return The matching provider, or {@code null} if {@link #providerUuid}
     * is blank or unregistered in the container.
     */
    public AbstractAiProvider resolveProvider() {
        if (StringUtils.isBlank(providerUuid)) {
            return null;
        }
        return asiContainer.getProvider(providerUuid);
    }

    /**
     * Resolves the live {@link AbstractModel} within the bound
     * {@link AbstractAsiContainer}.
     *
     * @return An {@link Optional} containing the resolved model, or empty if
     * the reference is empty or the provider/model is not currently registered.
     */
    public Optional<AbstractModel> resolve() {
        if (isEmpty()) {
            return Optional.empty();
        }
        AbstractAiProvider provider = resolveProvider();
        if (provider == null) {
            return Optional.empty();
        }
        return provider.getModel(modelId);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Formats the reference as {@code "providerUuid/modelId"} or
     * {@code "(none)"} when empty.
     * </p>
     */
    @Override
    public String toString() {
        return isEmpty() ? "(none)" : providerUuid + "/" + modelId;
    }
}
