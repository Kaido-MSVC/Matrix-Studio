using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Media;
using Windows.UI;
using Windows.UI.ViewManagement;

namespace MatrixStudio.Gui;

/// <summary>
/// Colours for the visualizers. Light and dark use validated data colours (identity is never colour-only:
/// basis vectors carry i / j labels, the original shape is dashed). In a contrast theme every colour
/// comes from the user's system colours instead.
/// </summary>
internal sealed record PlotColors(Color Grid, Color Axis, Color Transformed, Color BasisI, Color BasisJ,
    Color Shape, Color ShapeFill, Color Text, Color Popup, Color PopupText, Color PopupBorder, bool HighContrast, bool DarkSurface)
{
    /// <summary>
    /// The third basis vector of the 3D plot. Light #A8327A and dark #EE82C0 reach 5.7:1 and 6.5:1 against the
    /// plot board (i: 4.8 / 5.5, j: 5.9 / 5.7). In a contrast theme it is the window text colour, dotted, so
    /// it differs from i (solid) and j (dashed) by more than colour.
    /// </summary>
    public Color BasisK { get; init; }

    /// <summary>Dash pattern for k in a contrast theme (i is solid, j dashed).</summary>
    public static readonly double[] BasisKDash = [0.5, 1.5];

    private static readonly AccessibilitySettings accessibility = new();
    private static readonly UISettings settings = new();

    public static bool IsHighContrast => accessibility.HighContrast;

    public static PlotColors For(FrameworkElement element)
    {
        if (accessibility.HighContrast)
        {
            Color text = System("SystemColorWindowTextColor"), window = System("SystemColorWindowColor");
            Color highlight = System("SystemColorHighlightColor"), link = System("SystemColorHotlightColor");
            Color gray = System("SystemColorGrayTextColor");
            return new(gray, text, text, highlight, link, link, Color.FromArgb(0, 0, 0, 0), text, window, text, text,
                true, Luminance(window) < 0.5) { BasisK = text };
        }
        return element.ActualTheme == ElementTheme.Dark
            ? new(Rgb(0x34, 0x44, 0x50), Rgb(0x70, 0x80, 0x8C), Rgb(0xA8, 0xB4, 0xBE), Rgb(0xE5, 0x7A, 0x35),
                Rgb(0x9D, 0x8C, 0xF5), Rgb(0x2D, 0xB3, 0xA6), Color.FromArgb(0x48, 0x2D, 0xB3, 0xA6), Rgb(0xE6, 0xEC, 0xF0),
                Rgb(0x2B, 0x2B, 0x2B), Microsoft.UI.Colors.White, Rgb(0x55, 0x55, 0x55), false, true) { BasisK = Rgb(0xEE, 0x82, 0xC0) }
            : new(Rgb(0xD3, 0xDC, 0xE2), Rgb(0x8A, 0x98, 0xA2), Rgb(0x4B, 0x5A, 0x66), Rgb(0xC2, 0x41, 0x0C),
                Rgb(0x5B, 0x4B, 0xC4), Rgb(0x00, 0x8F, 0x7F), Color.FromArgb(0x3A, 0x00, 0x8F, 0x7F), Rgb(0x1A, 0x1A, 0x1A),
                Rgb(0xFC, 0xFC, 0xFC), Rgb(0x1A, 0x1A, 0x1A), Rgb(0xC4, 0xC4, 0xC4), false, false) { BasisK = Rgb(0xA8, 0x32, 0x7A) };
    }

    /// <summary>
    /// Calls <paramref name="changed"/> on the element's UI thread when system colours change, which includes
    /// switching a contrast theme on or off. (AccessibilitySettings.HighContrastChanged cannot be subscribed
    /// in an unpackaged desktop app; UISettings.ColorValuesChanged can, and fires on a worker thread.)
    /// </summary>
    public static void WatchContrast(FrameworkElement element, Action changed)
    {
        var queue = element.DispatcherQueue;
        bool attached = false;   // Loaded can fire more than once; subscribe only once
        void Handler(UISettings sender, object args) => queue.TryEnqueue(() => changed());
        element.Loaded += (_, _) =>
        {
            if (attached) return;
            settings.ColorValuesChanged += Handler;
            attached = true;
        };
        element.Unloaded += (_, _) =>
        {
            // A cached page can be loaded again before its previous Unloaded arrives: keep the subscription then.
            if (!attached || element.IsLoaded) return;
            settings.ColorValuesChanged -= Handler;
            attached = false;
        };
    }

    public static SolidColorBrush Brush(Color color) => new(color);

    private static Color Rgb(byte r, byte g, byte b) => Color.FromArgb(255, r, g, b);

    private static Color System(string key) =>
        Application.Current.Resources.TryGetValue(key, out var value) && value is Color color ? color : Microsoft.UI.Colors.Black;

    private static double Luminance(Color c) => (0.2126 * c.R + 0.7152 * c.G + 0.0722 * c.B) / 255;
}
