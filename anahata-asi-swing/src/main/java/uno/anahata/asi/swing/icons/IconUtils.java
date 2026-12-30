/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.icons;

import java.awt.Color;
import java.awt.Component;
import java.awt.Graphics2D;
import java.awt.Image;
import java.awt.MediaTracker;
import java.awt.RenderingHints;
import java.awt.Window;
import java.awt.image.BufferedImage;
import java.awt.image.DataBufferInt;
import java.net.URL;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.IntFunction;
import java.util.zip.CRC32;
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
     * @param name The icon resource name or classpath path.
     * @param width The target width in pixels.
     * @param height The target height in pixels.
     */
    private record IconCacheKey(String name, int width, int height) {
    }

    /**
     * Content-addressed cache key identifying a disabled derivative icon by its dimensions
     * and the CRC-32 checksum of its rendered ARGB pixels, ensuring dynamic icons
     * (such as badge counters or active state indicators) never return stale cached images.
     *
     * @param width The icon width in pixels.
     * @param height The icon height in pixels.
     * @param crc32 The CRC-32 checksum of the icon's ARGB pixel buffer.
     */
    private record DisabledIconKey(int width, int height, long crc32) {
    }

    /**
     * Sentinel stored in {@link #SCALED_ICON_CACHE} for missing or invalid resources so
     * failed lookups do not repeat disk I/O or log spam on every UI paint.
     */
    private static final ImageIcon MISSING_ICON = new ImageIcon();

    /**
     * Shared lightweight dummy component passed to {@link Icon#paintIcon} when rasterizing
     * dynamic vector icons to a {@link BufferedImage}.
     */
    private static final Component PAINT_TARGET = new Component() {
    };

    /**
     * In-memory cache for synchronous {@link BufferedImage}-backed {@link ImageIcon} instances
     * to prevent repeated disk I/O, decoding, and {@link Image#SCALE_SMOOTH} downsampling on UI threads.
     */
    private static final Map<IconCacheKey, ImageIcon> SCALED_ICON_CACHE = new ConcurrentHashMap<>();

    /**
     * Content-addressed in-memory cache for disabled (desaturated, semi-transparent) icon derivatives
     * keyed by pixel CRC-32 checksum.
     */
    private static final Map<DisabledIconKey, ImageIcon> DISABLED_ICON_CACHE = new ConcurrentHashMap<>();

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
     * @param idOrName The icon ID or the resource name (e.g., "java.png").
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
        return getClasspathImageIcon("/icons/" + name, width, height);
    }

    /**
     * Loads and caches a classpath banner image scaled proportionally to the requested target width.
     *
     * @param resourcePath The absolute classpath resource path (e.g. {@code "/banners/aiproviders/Foo.png"}).
     * @param targetWidth The desired width in pixels.
     * @return A cached, synchronous {@link BufferedImage}-backed {@link ImageIcon}, or {@code null} if unavailable.
     */
    public static ImageIcon getBannerIcon(String resourcePath, int targetWidth) {
        if (resourcePath == null || targetWidth <= 0) {
            return null;
        }
        return getClasspathImageIcon(resourcePath, targetWidth, -1);
    }

    /**
     * Loads, optionally scales, and materializes a classpath image resource into a synchronous
     * {@link BufferedImage}-backed {@link ImageIcon}, caching both hits and misses.
     *
     * @param resourcePath The absolute classpath resource path.
     * @param width The desired width in pixels.
     * @param height The desired height in pixels, or {@code <= 0} to preserve the original aspect ratio.
     * @return The cached {@link ImageIcon}, or {@code null} if the resource cannot be loaded.
     */
    private static ImageIcon getClasspathImageIcon(String resourcePath, int width, int height) {
        IconCacheKey cacheKey = new IconCacheKey(resourcePath, width, height);
        ImageIcon cached = SCALED_ICON_CACHE.get(cacheKey);
        if (cached != null) {
            return cached == MISSING_ICON ? null : cached;
        }

        try {
            URL resource = IconUtils.class.getResource(resourcePath);
            if (resource == null) {
                log.warn("Icon resource not found: {}", resourcePath);
                SCALED_ICON_CACHE.put(cacheKey, MISSING_ICON);
                return null;
            }

            ImageIcon originalIcon = new ImageIcon(resource);
            if (originalIcon.getImageLoadStatus() == MediaTracker.ERRORED || originalIcon.getIconWidth() <= 0) {
                log.error("Failed to load original icon: {}", resourcePath);
                SCALED_ICON_CACHE.put(cacheKey, MISSING_ICON);
                return null;
            }

            int targetHeight = height > 0
                    ? height
                    : Math.max(1, (int) Math.round(originalIcon.getIconHeight() * ((double) width / originalIcon.getIconWidth())));

            Image sourceImage = (originalIcon.getIconWidth() == width && originalIcon.getIconHeight() == targetHeight)
                    ? originalIcon.getImage()
                    : originalIcon.getImage().getScaledInstance(width, targetHeight, Image.SCALE_SMOOTH);

            ImageIcon loaded = new ImageIcon(sourceImage);
            if (loaded.getImageLoadStatus() == MediaTracker.ERRORED) {
                log.error("Failed to scale icon: {}", resourcePath);
                SCALED_ICON_CACHE.put(cacheKey, MISSING_ICON);
                return null;
            }

            BufferedImage materialized = toBufferedImage(loaded.getImage(), width, targetHeight);
            ImageIcon result = new ImageIcon(materialized);
            SCALED_ICON_CACHE.put(cacheKey, result);
            return result;
        } catch (Exception e) {
            log.error("Error loading icon: {}", resourcePath, e);
            SCALED_ICON_CACHE.put(cacheKey, MISSING_ICON);
            return null;
        }
    }

    /**
     * Copies a loaded AWT {@link Image} into a synchronous {@link BufferedImage#TYPE_INT_ARGB}
     * raster so Swing rendering never triggers asynchronous {@code ToolkitImage} repaint passes.
     *
     * @param image The loaded source image.
     * @param width The target width in pixels.
     * @param height The target height in pixels.
     * @return A synchronous {@code TYPE_INT_ARGB} {@link BufferedImage}.
     */
    private static BufferedImage toBufferedImage(Image image, int width, int height) {
        if (image instanceof BufferedImage bi && bi.getType() == BufferedImage.TYPE_INT_ARGB
                && bi.getWidth() == width && bi.getHeight() == height) {
            return bi;
        }
        BufferedImage buffered = new BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB);
        Graphics2D g = buffered.createGraphics();
        g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BICUBIC);
        g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY);
        g.drawImage(image, 0, 0, width, height, null);
        g.dispose();
        return buffered;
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
        
        icon.paintIcon(PAINT_TARGET, g, 0, 0);
        g.dispose();
        
        return image;
    }

    /**
     * Renders a size-parameterized vector or bitmap icon factory at standard OS window icon
     * resolutions ({@code 16}, {@code 32}, {@code 48}, {@code 64} px) for crisp titlebar and
     * taskbar display via {@link Window#setIconImages(List)}.
     *
     * @param iconFactory Function producing an {@link Icon} for the requested square pixel size.
     * @return List of rendered {@link Image} instances (empty if the factory returns {@code null}).
     */
    public static List<Image> toWindowImages(IntFunction<Icon> iconFactory) {
        List<Image> images = new ArrayList<>();
        if (iconFactory == null) {
            return images;
        }
        int[] sizes = {16, 32, 48, 64};
        for (int size : sizes) {
            Icon icon = iconFactory.apply(size);
            if (icon != null) {
                Image img = toImage(icon);
                if (img != null) {
                    images.add(img);
                }
            }
        }
        return images;
    }

    /**
     * Applies an {@link Icon} as the window icon of the specified {@link Window}, if non-null.
     *
     * @param window The target Swing/AWT window or frame.
     * @param icon The icon to convert and apply, or {@code null} to leave default unchanged.
     */
    public static void applyWindowIcon(Window window, Icon icon) {
        if (window == null || icon == null) {
            return;
        }
        Image img = toImage(icon);
        if (img != null) {
            window.setIconImage(img);
        }
    }

    /**
     * Returns a cached, synchronous disabled (desaturated and gently faded) derivative of the
     * given icon.
     * <p>
     * Uses a CRC-32 checksum over the icon's rendered {@code TYPE_INT_ARGB} pixels as the cache
     * key so dynamic icons (such as screen-share badge counts or active radio indicators)
     * automatically invalidate whenever their visual content changes, while static icons resolve
     * in sub-microsecond time without invoking asynchronous {@code ToolkitImage} / {@code GrayFilter}
     * pipelines.
     * </p>
     *
     * @param icon The original icon.
     * @return The cached disabled {@link ImageIcon}, or {@code null} if {@code icon} is {@code null}.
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

        BufferedImage source;
        if (icon instanceof ImageIcon imageIcon
                && imageIcon.getImage() instanceof BufferedImage bi
                && bi.getType() == BufferedImage.TYPE_INT_ARGB
                && bi.getWidth() == w
                && bi.getHeight() == h) {
            source = bi;
        } else {
            source = new BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB);
            Graphics2D g = source.createGraphics();
            g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
            icon.paintIcon(PAINT_TARGET, g, 0, 0);
            g.dispose();
        }

        int[] pixels = ((DataBufferInt) source.getRaster().getDataBuffer()).getData();
        long crc = computeArgbCrc32(pixels);
        DisabledIconKey key = new DisabledIconKey(w, h, crc);
        return DISABLED_ICON_CACHE.computeIfAbsent(key, k -> new ImageIcon(toDisabledBufferedImage(pixels, w, h)));
    }

    /**
     * Computes a CRC-32 checksum over a raw {@code TYPE_INT_ARGB} pixel buffer.
     *
     * @param pixels The packed ARGB pixel array.
     * @return The 32-bit unsigned CRC checksum stored in a {@code long}.
     */
    private static long computeArgbCrc32(int[] pixels) {
        CRC32 crc = new CRC32();
        byte[] buf = new byte[pixels.length * 4];
        for (int i = 0; i < pixels.length; i++) {
            int p = pixels[i];
            int offset = i * 4;
            buf[offset] = (byte) (p >>> 24);
            buf[offset + 1] = (byte) (p >>> 16);
            buf[offset + 2] = (byte) (p >>> 8);
            buf[offset + 3] = (byte) p;
        }
        crc.update(buf);
        return crc.getValue();
    }

    /**
     * Synchronously produces a desaturated, semi-transparent {@code TYPE_INT_ARGB}
     * {@link BufferedImage} suited for both light and dark Look-and-Feels without
     * spawning AWT background image producer threads.
     *
     * @param srcPixels The source ARGB pixel buffer.
     * @param width The image width in pixels.
     * @param height The image height in pixels.
     * @return A newly rendered disabled {@link BufferedImage}.
     */
    private static BufferedImage toDisabledBufferedImage(int[] srcPixels, int width, int height) {
        BufferedImage disabled = new BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB);
        int[] dstPixels = ((DataBufferInt) disabled.getRaster().getDataBuffer()).getData();
        for (int i = 0; i < srcPixels.length; i++) {
            int argb = srcPixels[i];
            int a = (argb >>> 24) & 0xFF;
            if (a == 0) {
                dstPixels[i] = 0;
                continue;
            }
            int r = (argb >>> 16) & 0xFF;
            int g = (argb >>> 8) & 0xFF;
            int b = argb & 0xFF;
            int gray = (30 * r + 59 * g + 11 * b) / 100;
            int fadedAlpha = (a * 145) / 255;
            dstPixels[i] = (fadedAlpha << 24) | (gray << 16) | (gray << 8) | gray;
        }
        return disabled;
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
