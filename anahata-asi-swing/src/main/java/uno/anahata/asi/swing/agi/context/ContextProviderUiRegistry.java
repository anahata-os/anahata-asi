/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.context;

import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.Image;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import javax.swing.BorderFactory;
import javax.swing.Icon;
import javax.swing.JCheckBox;
import javax.swing.JComponent;
import javax.swing.JFrame;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.resource.ResourceManager;
import uno.anahata.asi.agi.tool.AnahataToolkit;
import uno.anahata.asi.agi.tool.ToolManager;
import uno.anahata.asi.agi.tool.spi.AbstractToolkit;
import uno.anahata.asi.agi.tool.spi.java.JavaObjectToolkit;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.resources.ResourceManagerPanel;
import uno.anahata.asi.swing.agi.resources.ResourcePanel;
import uno.anahata.asi.swing.icons.AtomsIcon;
import uno.anahata.asi.swing.icons.IconProvider;
import uno.anahata.asi.swing.icons.IconUtils;
import uno.anahata.asi.swing.icons.PrismIcon;
import uno.anahata.asi.swing.internal.ClassHierarchyMap;
import uno.anahata.asi.swing.toolkit.render.ToolkitUiRegistry;
import uno.anahata.asi.toolkit.ChildAgiContextProvider;

/**
 * A singleton registry for mapping context provider classes to their
 * specialized {@link ContextProviderUI} strategies.
 * <p>
 * Manages the resolution of both specialized tree nodes and detail panels for
 * context providers, supporting hierarchical lookup using
 * {@link ClassHierarchyMap}.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ContextProviderUiRegistry {

    private static final ContextProviderUiRegistry INSTANCE = new ContextProviderUiRegistry();

    /**
     * Constructs the singleton registry and registers built-in UI strategies
     * (such as {@link ToolManager}).
     */
    private ContextProviderUiRegistry() {
        register(ToolManager.class, new ContextProviderUI<>() {
            @Override
            public JPanel createPanel(ToolManager tm, ContextPanel contextPanel) {
                JPanel panel = new JPanel(new FlowLayout(FlowLayout.LEFT, 4, 2));
                panel.setOpaque(false);
                JCheckBox wrapCheck = new JCheckBox("Wrap Response Schemas");
                wrapCheck.setOpaque(false);
                wrapCheck.setToolTipText("If enabled, tool response schemas include the full JavaMethodToolResponse structure. If disabled, only the raw return type is shown.");
                wrapCheck.setSelected(tm.isWrapResponseSchemas());
                wrapCheck.addActionListener(e -> tm.setWrapResponseSchemas(wrapCheck.isSelected()));
                panel.add(wrapCheck);
                return panel;
            }

            @Override
            public Icon getIcon(ToolManager provider, AgiPanel agiPanel, int iconSize) {
                return new AtomsIcon(iconSize);
            }
        });

        register(ChildAgiContextProvider.class, new ContextProviderUI<>() {
            @Override
            public JPanel createPanel(ChildAgiContextProvider provider, ContextPanel contextPanel) {
                ChildAgiContextProviderPanel panel = new ChildAgiContextProviderPanel();
                return panel.createProviderPanel(provider, contextPanel);
            }

            @Override
            public Icon getIcon(ChildAgiContextProvider provider, AgiPanel agiPanel, int iconSize) {
                return IconUtils.getIcon("v2/anahata.png", iconSize, iconSize);
            }
        });
    }

    public static ContextProviderUiRegistry getInstance() {
        return INSTANCE;
    }

    private final ClassHierarchyMap<ContextProvider, ContextProviderUI<ContextProvider>> uis = new ClassHierarchyMap<>(ContextProvider.class);

    @SuppressWarnings("unchecked")
    public <T extends ContextProvider> void register(Class<T> providerClass, ContextProviderUI<T> ui) {
        uis.put(providerClass, (ContextProviderUI<ContextProvider>) ui);
    }

    @SuppressWarnings("unchecked")
    public AbstractContextNode<?> createNode(AgiPanel agiPanel, ContextProvider provider) {
        if (provider != null) {
            Optional<ContextProviderUI<ContextProvider>> uiOpt = uis.find(provider.getClass());
            if (uiOpt.isPresent()) {
                return uiOpt.get().createNode(agiPanel, provider);
            }
        }
        return null;
    }

    @SuppressWarnings("unchecked")
    public Optional<JPanel> createRenderer(ContextProvider provider, ContextPanel parent) {
        if (provider != null) {
            Optional<ContextProviderUI<ContextProvider>> uiOpt = uis.find(provider.getClass());
            if (uiOpt.isPresent()) {
                JPanel panel = uiOpt.get().createPanel(provider, parent);
                return Optional.ofNullable(panel);
            }
        }
        return Optional.empty();
    }

    /**
     * Returns whether the given {@link ContextProvider} supports explicit
     * removal from the active AGI session context.
     *
     * @param provider The context provider to check.
     * @return {@code true} if removable via its registered
     * {@link ContextProviderUI}.
     */
    public boolean isRemovable(ContextProvider provider) {
        if (provider == null) {
            return false;
        }
        return uis.find(provider.getClass())
                .map(ui -> ui.isRemovable(provider))
                .orElse(false);
    }

    /**
     * Removes one or more removable {@link ContextProvider}s from context by
     * grouping them per {@link ContextProviderUI} strategy and invoking each
     * strategy's batched {@link ContextProviderUI#removeProviders} hook.
     *
     * @param providers The context providers to remove.
     * @param contextPanel The parent ContextPanel.
     */
    public void removeProviders(List<ContextProvider> providers, ContextPanel contextPanel) {
        if (providers == null || providers.isEmpty()) {
            return;
        }
        Map<ContextProviderUI<ContextProvider>, List<ContextProvider>> grouped = new LinkedHashMap<>();
        for (ContextProvider provider : providers) {
            uis.find(provider.getClass()).ifPresent(ui -> {
                if (ui.isRemovable(provider)) {
                    grouped.computeIfAbsent(ui, k -> new ArrayList<>()).add(provider);
                }
            });
        }
        for (Map.Entry<ContextProviderUI<ContextProvider>, List<ContextProvider>> entry : grouped.entrySet()) {
            entry.getKey().removeProviders(entry.getValue(), contextPanel);
        }
    }

    /**
     * Applies a batched {@code providing} toggle across multiple
     * {@link ContextProvider}s, delegating to specialized
     * {@link ContextProviderUI#setProvidingBatch} hooks where available and
     * falling back to individual {@link ContextProvider#setProviding(boolean)}
     * calls otherwise.
     *
     * @param providers The context providers to update.
     * @param contextPanel The parent ContextPanel.
     * @param providing The desired {@code providing} state.
     */
    public void setProvidingBatch(List<ContextProvider> providers, boolean providing, ContextPanel contextPanel) {
        if (providers == null || providers.isEmpty()) {
            return;
        }
        Map<ContextProviderUI<ContextProvider>, List<ContextProvider>> grouped = new LinkedHashMap<>();
        List<ContextProvider> fallback = new ArrayList<>();
        for (ContextProvider provider : providers) {
            Optional<ContextProviderUI<ContextProvider>> uiOpt = uis.find(provider.getClass());
            if (uiOpt.isPresent()) {
                grouped.computeIfAbsent(uiOpt.get(), k -> new ArrayList<>()).add(provider);
            } else {
                fallback.add(provider);
            }
        }
        for (Map.Entry<ContextProviderUI<ContextProvider>, List<ContextProvider>> entry : grouped.entrySet()) {
            if (!entry.getKey().setProvidingBatch(entry.getValue(), providing, contextPanel)) {
                fallback.addAll(entry.getValue());
            }
        }
        for (ContextProvider provider : fallback) {
            provider.setProviding(providing);
        }
    }
    /**
     * Resolves the owning {@link AbstractToolkit} wrapper when a context
     * provider is a toolkit or an {@link AnahataToolkit} registered in
     * {@link ToolManager}.
     *
     * @param agi The active AGI session.
     * @param provider The context provider to inspect.
     * @return The matching {@link AbstractToolkit}, or {@code null} if not a
     * toolkit.
     */
    public AbstractToolkit<?> resolveToolkit(ContextProvider provider, Agi agi) {
        if (provider instanceof AbstractToolkit<?> tk) {
            return tk;
        }
        if (provider instanceof AnahataToolkit) {
            for (AbstractToolkit<?> tk : agi.getToolManager().getToolkits().values()) {
                if (tk instanceof JavaObjectToolkit jot && jot.getToolkitInstance() == provider) {
                    return tk;
                }
            }
        }
        return null;
    }

    /**
     * Resolves the authoritative icon for any {@link ContextProvider} across
     * the Context Explorer tree and standalone inspection frames.
     *
     * @param iconSize The nominal square icon dimension in pixels.
     * @param provider The context provider to resolve an icon for.
     * @param agiPanel The parent AGI panel.
     * @return The resolved icon, or {@code null} if no specialized icon
     * applies.
     */
    public Icon resolveIcon(ContextProvider provider, AgiPanel agiPanel, int iconSize) {
        if (provider == null) {
            return null;
        }
        Optional<ContextProviderUI<ContextProvider>> uiOpt = uis.find(provider.getClass());
        if (uiOpt.isPresent()) {
            Icon custom = uiOpt.get().getIcon(provider, agiPanel, iconSize);
            if (custom != null) {
                return custom;
            }
        }
        if (provider instanceof ResourceManager) {
            return new PrismIcon(iconSize);
        }
        AbstractToolkit<?> toolkit = resolveToolkit(provider, agiPanel.getAgi());
        if (toolkit != null) {
            Icon tkIcon = ToolkitUiRegistry.getInstance().getIcon(toolkit, iconSize);
            if (tkIcon != null) {
                return tkIcon;
            }
        }
        IconProvider iconProvider = agiPanel.getAgiConfig().getIconProvider();
        if (iconProvider != null) {
            return iconProvider.getIconFor(provider);
        }
        return null;
    }

    /**
     * Applies the appropriate single- or multi-resolution window icon for a
     * {@link ContextProvider} onto a standalone {@link JFrame}.
     *
     * @param frame The target frame.
     * @param agiPanel The parent AGI panel.
     * @param provider The context provider being displayed.
     */
    public void applyWindowIcon(JFrame frame, ContextProvider provider, AgiPanel agiPanel) {
        List<Image> scalableImages = IconUtils.toWindowImages(size -> resolveScalableIcon(provider, agiPanel, size));
        if (!scalableImages.isEmpty()) {
            frame.setIconImages(scalableImages);
            return;
        }
        Icon icon = resolveIcon(provider, agiPanel, 32);
        if (icon == null && resolveToolkit(provider, agiPanel.getAgi()) != null) {
            icon = IconUtils.getIcon("java.png", 32);
        }
        if (icon != null) {
            IconUtils.applyWindowIcon(frame, icon);
        }
    }

    /**
     * Resolves size-parameterized vector or toolkit icons suitable for
     * multi-resolution OS window icon sets.
     *
     * @param provider The context provider being inspected.
     * @param iconSize The target square dimension in pixels.
     * @param agiPanel The parent AGI panel.
     * @return A scalable icon at {@code iconSize}, or {@code null} to fall back
     * to raster/host icon lookup.
     */
    private Icon resolveScalableIcon(ContextProvider provider, AgiPanel agiPanel, int iconSize) {
        Optional<ContextProviderUI<ContextProvider>> uiOpt = uis.find(provider.getClass());
        if (uiOpt.isPresent()) {
            Icon custom = uiOpt.get().getIcon(provider, agiPanel, iconSize);
            if (custom != null) {
                return custom;
            }
        }
        if (provider instanceof ResourceManager) {
            return new PrismIcon(iconSize);
        }
        AbstractToolkit<?> toolkit = resolveToolkit(provider, agiPanel.getAgi());
        if (toolkit != null) {
            return ToolkitUiRegistry.getInstance().getIcon(toolkit, iconSize);
        }
        return null;
    }

    /**
     * Opens a dedicated standalone {@link JFrame} presenting the appropriate UI
     * panel and window icon for any {@link ContextProvider}, unifying panel and
     * icon resolution across the status LED strip and Context Explorer.
     *
     * @param agiPanel The parent AGI panel.
     * @param provider The context provider to inspect.
     */
    public void openInFrame(ContextProvider provider, AgiPanel agiPanel) {
        ContextPanel contextPanel = agiPanel.getContextPanel();
        JFrame frame = new JFrame(provider.getName() + " - " + agiPanel.getAgi().getDisplayName());
        frame.setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);

        JComponent content;
        if (provider instanceof Resource res) {
            ResourcePanel panel = new ResourcePanel(agiPanel);
            panel.setResource(res);
            content = wrapScrollPane(panel);
        } else if (provider instanceof ResourceManager rm) {
            ResourceManagerPanel panel = new ResourceManagerPanel(agiPanel, contextPanel);
            panel.setResourceManager(rm);
            content = wrapScrollPane(panel);
        } else {
            AbstractToolkit<?> toolkit = resolveToolkit(provider, agiPanel.getAgi());
            if (toolkit != null && ToolkitUiRegistry.getInstance().createRenderer(toolkit, agiPanel).isPresent()) {
                JTabbedPane tabs = new JTabbedPane();
                ToolkitPanel tkPanel = new ToolkitPanel(contextPanel);
                tkPanel.setToolkit(toolkit);
                tabs.addTab("Toolkit UI", wrapScrollPane(tkPanel));

                ContextProviderPanel cpPanel = new ContextProviderPanel(contextPanel);
                cpPanel.setContextProvider(provider);
                tabs.addTab("Context Preview", wrapScrollPane(cpPanel));
                content = tabs;
            } else {
                ContextProviderPanel cpPanel = new ContextProviderPanel(contextPanel);
                cpPanel.setContextProvider(provider);
                content = wrapScrollPane(cpPanel);
            }
        }

        applyWindowIcon(frame, provider, agiPanel);
        frame.setContentPane(content);
        frame.setSize(new Dimension(860, 620));
        frame.setLocationRelativeTo(agiPanel);
        frame.setVisible(true);
    }

    /**
     * Wraps a detail panel in a clean borderless {@link JScrollPane} with smooth scroll increments.
     * @param panel The panel to wrap.
     * @return The configured scroll pane.
     */
    private static JScrollPane wrapScrollPane(JPanel panel) {
        JScrollPane sp = new JScrollPane(panel);
        sp.setBorder(BorderFactory.createEmptyBorder());
        sp.setViewportBorder(BorderFactory.createEmptyBorder());
        sp.getVerticalScrollBar().setUnitIncrement(16);
        return sp;
    }
}
