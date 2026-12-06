/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.icons;

import java.awt.Color;
import java.awt.Component;
import java.awt.Graphics2D;
import java.awt.Image;
import java.awt.RenderingHints;
import java.awt.image.BufferedImage;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import javax.swing.GrayFilter;
import javax.swing.Icon;
import javax.swing.ImageIcon;
import lombok.experimental.UtilityClass;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.provider.ResponseModality;

/**
 * A utility class for loading, scaling, and managing a global registry of icons.
 * <p>
 * This class provides high-quality icon scaling by leveraging the legacy 
 * {@link Image#SCALE_SMOOTH} algorithm, which has proven to produce superior 
 * results for small UI icons compared to single-step Graphics2D scaling.
 * </p>
 * 
 * @author anahata
 */
@Slf4j
@UtilityClass
public class IconUtils {

    /** A global registry for mapping icon IDs to actual Icon objects. */
    private static final Map<String, Icon> ICON_REGISTRY = new ConcurrentHashMap<>();

    /**
     * Cache key identifying a scaled icon by its resource name and dimensions.
     *
     * @param name The icon resource name.
     * @param width The target width in pixels.
     * @param height The target height in pixels.
     */
    private record IconCacheKey(String name, int width, int height) {
    }

    /** 
     * In-memory cache for scaled {@link ImageIcon} instances to prevent repeated 
     * disk I/O, decoding, and {@link Image#SCALE_SMOOTH} downsampling on UI threads. 
     */
    private static final Map<IconCacheKey, ImageIcon> SCALED_ICON_CACHE = new ConcurrentHashMap<>();

    /**
     * Registers an icon in the global registry.
     * @param id The unique identifier for the icon.
     * @param icon The icon object.
     */
    public static void registerIcon(String id, Icon icon) {
        if (id != null && icon != null) {
            ICON_REGISTRY.put(id, icon);
            log.debug("Registered icon with ID: {}", id);
        }
    }

    /**
     * Retrieves an icon from the global registry or loads it from the classpath.
     * 
     * @param idOrName The icon ID or the resource name (e.g., "attach.png").
     * @return The Icon, or null if not found.
     */
    public static Icon getIcon(String idOrName) {
        if (idOrName == null) {
            return null;
        }
        
        // 1. Check registry
        Icon registered = ICON_REGISTRY.get(idOrName);
        if (registered != null) {
            return registered;
        }
        
        // 2. Fallback to classpath loading (default size 24x24)
        return getIcon(idOrName, 24, 24);
    }

    /**
     * Retrieves a square icon of the specified size.
     * @param idOrName The icon ID or resource name.
     * @param size The desired width and height.
     * @return The scaled Icon.
     */
    public static Icon getIcon(String idOrName, int size) {
        return getIcon(idOrName, size, size);
    }

    /**
     * Loads an icon from the classpath resources and scales it to the specified size.
     * <p>
     * Implementation details: Uses {@link Image#getScaledInstance(int, int, int)} 
     * with {@link Image#SCALE_SMOOTH} to ensure the best possible quality for 
     * small icons, matching the visual fidelity of the V1 architecture.
     * </p>
     *
     * @param name The name of the icon file.
     * @param width The desired width.
     * @param height The desired height.
     * @return A scaled ImageIcon, or null if the resource is not found.
     */
    public static ImageIcon getIcon(String name, int width, int height) {
        if (name == null) {
            return null;
        }

        IconCacheKey cacheKey = new IconCacheKey(name, width, height);
        ImageIcon cached = SCALED_ICON_CACHE.get(cacheKey);
        if (cached != null) {
            return cached;
        }

        try {
            java.net.URL resource = IconUtils.class.getResource("/icons/" + name);
            if (resource == null) {
                log.warn("Icon resource not found: /icons/{}", name);
                return null;
            }
            
            ImageIcon originalIcon = new ImageIcon(resource);
            if (originalIcon.getImageLoadStatus() == java.awt.MediaTracker.ERRORED) {
                log.error("Failed to load original icon: {}", name);
                return null;
            }

            // If the size matches, return as is
            if (originalIcon.getIconWidth() == width && originalIcon.getIconHeight() == height) {
                SCALED_ICON_CACHE.put(cacheKey, originalIcon);
                return originalIcon;
            }
            
            // Scale the image
            Image scaledImage = originalIcon.getImage().getScaledInstance(width, height, Image.SCALE_SMOOTH);
            
            // Wrap in a new ImageIcon to trigger and wait for the scaling process
            ImageIcon scaledIcon = new ImageIcon(scaledImage);
            if (scaledIcon.getImageLoadStatus() == java.awt.MediaTracker.ERRORED) {
                log.error("Failed to scale icon: {}", name);
                return null;
            }
            
            SCALED_ICON_CACHE.put(cacheKey, scaledIcon);
            return scaledIcon;
        } catch (Exception e) {
            log.error("Error loading icon: {}", name, e);
            return null;
        }
    }

    /**
     * Converts any standard Swing Icon to a java.awt.Image.
     * <p>
     * Implementation details: If the icon is an instance of {@link ImageIcon}, 
     * it returns the underlying image directly. Otherwise, it creates a 
     * {@link BufferedImage} and paints the icon into it. This allows 
     * programmatic icons to be used for window icons and other native-facing 
     * APIs.
     * </p>
     * 
     * @param icon The icon to convert.
     * @return The resulting Image, or null if the input was null.
     */
    public static Image toImage(Icon icon) {
        if (icon == null) {
            return null;
        }
        
        if (icon instanceof ImageIcon imageIcon) {
            return imageIcon.getImage();
        }

        int w = icon.getIconWidth();
        int h = icon.getIconHeight();
        
        // Safety guard for uninitialized or zero-sized icons
        if (w <= 0 || h <= 0) {
            w = 1; h = 1; 
        }

        BufferedImage image = new BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB);
        Graphics2D g = image.createGraphics();
        
        // Use high-quality rendering for the capture
        g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
        g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY);
        
        icon.paintIcon(new Component() {}, g, 0, 0);
        g.dispose();
        
        return image;
    }

    /**
     * Creates a disabled (grayed out and semi-transparent) version of the given icon.
     * 
     * @param icon The original icon.
     * @return The disabled icon.
     */
    public static Icon getDisabledIcon(Icon icon) {
        if (icon == null) {
            return null;
        }
        
        int w = icon.getIconWidth();
        int h = icon.getIconHeight();
        if (w <= 0 || h <= 0) {
            return icon;
        }
        
        BufferedImage image = new BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB);
        Graphics2D g = image.createGraphics();
        icon.paintIcon(new Component() {}, g, 0, 0);
        g.dispose();
        
        Image grayImage = GrayFilter.createDisabledImage(image);
        return new ImageIcon(grayImage);
    }

    /**
     * Gets a list of images for the Anahata logo in various sizes.
     * This is useful for setting the window icon, allowing the OS to choose the best size.
     * 
     * @return A list of logo images.
     */
    public static List<Image> getLogoImages() {
        List<Image> images = new ArrayList<>();
        int[] sizes = {16, 32, 48, 64, 128, 256};
        for (int size : sizes) {
            // FIXED: Use the v2 path to avoid shadowing
            ImageIcon icon = getIcon("v2/anahata.png", size, size);
            if (icon != null) {
                images.add(icon.getImage());
            }
        }
        return images;
    }

    /**
     * Creates an icon for adding items to the context by overlaying a small 
     * Anahata badge on a large blue '+' symbol.
     * 
     * @return The 'Add to Context' icon.
     */
    public static Icon getAddIcon() {
        return getSymbolBaseIcon(true);
    }

    /**
     * Creates an icon for removing items from the context by overlaying a small 
     * Anahata badge on a large red '-' symbol.
     * 
     * @return The 'Remove from Context' icon.
     */
    public static Icon getRemoveIcon() {
        return getSymbolBaseIcon(false);
    }

    /**
     * Internal helper to create an icon with a symbol base and an Anahata badge.
     * 
     * @param isAdd True for '+', false for '-'.
     * @return The combined icon.
     */
    private static Icon getSymbolBaseIcon(boolean isAdd) {
        // FIXED: Use the v2 path to avoid shadowing
        ImageIcon badgeIcon = getIcon("v2/anahata.png", 8, 8);
        if (badgeIcon == null) {
            return null;
        }
        
        BufferedImage combined = new BufferedImage(16, 16, BufferedImage.TYPE_INT_ARGB);
        Graphics2D g = combined.createGraphics();
        
        // Use crisp rendering for the symbols
        g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_OFF);
        
        int symbolSize = 12;
        int thickness = 3;
        int offset = 1; // North-West offset to fit the badge

        if (isAdd) {
            g.setColor(new Color(0, 102, 204)); // Lighter Barsa Blue
            // Horizontal bar
            g.fillRect(offset, offset + (symbolSize / 2) - (thickness / 2), symbolSize, thickness);
            // Vertical bar
            g.fillRect(offset + (symbolSize / 2) - (thickness / 2), offset, thickness, symbolSize);
        } else {
            g.setColor(new Color(165, 0, 68)); // Dark Barsa Red
            // Horizontal bar
            g.fillRect(offset, offset + (symbolSize / 2) - (thickness / 2), symbolSize, thickness);
        }
        
        // Draw the Anahata badge in the bottom-right corner
        g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
        g.drawImage(badgeIcon.getImage(), 8, 8, null);

        g.dispose();
        return new ImageIcon(combined);
    }

    /**
     * Returns the appropriate vector icon for a given ResponseModality.
     *
     * @param size The size of the icon in pixels.
     * @param modality The response modality.
     * @return The vector icon representing the modality, or null if modality is
     * null.
     */
    public static Icon getModalityIcon(ResponseModality modality, int size) {
        if (modality == null) {
            return null;
        }
        return switch (modality) {
            case TEXT ->
                new TextModalityIcon(size);
            case IMAGE ->
                new ImageModalityIcon(size);
            case AUDIO ->
                new AudioModalityIcon(size);
            case VIDEO ->
                new VideoModalityIcon(size);
        };
    }

    /**
     * Returns the default 16px vector icon for a given ResponseModality.
     *
     * @param modality The response modality.
     * @return The vector icon representing the modality.
     */
    public static Icon getModalityIcon(ResponseModality modality) {
        return getModalityIcon(modality, 16);
    }
}
