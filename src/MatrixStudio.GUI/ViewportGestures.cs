using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using Windows.Foundation;
using Windows.System;

namespace MatrixStudio.Gui;

/// <summary>
/// Shared pan / zoom input for the heatmap and the 2D transform plot, so both behave the same:
/// wheel zooms about the cursor, left-drag pans, double-click or 0 / Home resets,
/// arrow keys pan and + / − zoom about the centre.
/// </summary>
internal sealed class ViewportGestures
{
    public const double KeyPanStep = 40;
    private readonly FrameworkElement surface;
    private readonly Func<bool> active;
    private readonly Action<double, double> pan;
    private readonly Action<Point, double> zoom;
    private readonly Action reset;
    private readonly Action<Point?> hover;
    private bool dragging;
    private Point last;

    /// <param name="surface">Element that receives pointer input; positions are relative to it.</param>
    /// <param name="keyTarget">Focusable control that receives keyboard input.</param>
    /// <param name="active">False while there is nothing to navigate.</param>
    /// <param name="pan">Moves the content by (dx, dy) DIPs.</param>
    /// <param name="zoom">Zooms by a factor about a point of the surface.</param>
    /// <param name="hover">Pointer position for a readout, or null to hide it.</param>
    public ViewportGestures(FrameworkElement surface, Control keyTarget, Func<bool> active,
        Action<double, double> pan, Action<Point, double> zoom, Action reset, Action<Point?> hover)
    {
        this.surface = surface;
        this.active = active;
        this.pan = pan;
        this.zoom = zoom;
        this.reset = reset;
        this.hover = hover;
        keyTarget.IsTabStop = true;
        keyTarget.UseSystemFocusVisuals = true;
        surface.PointerPressed += (_, e) =>
        {
            keyTarget.Focus(FocusState.Pointer);
            var point = e.GetCurrentPoint(surface);
            if (!active() || !point.Properties.IsLeftButtonPressed) return;
            dragging = surface.CapturePointer(e.Pointer);
            last = point.Position;
            hover(null);
            e.Handled = true;
        };
        surface.PointerMoved += (_, e) =>
        {
            if (!active()) return;
            var position = e.GetCurrentPoint(surface).Position;
            if (!dragging)
            {
                hover(position);
                return;
            }
            pan(position.X - last.X, position.Y - last.Y);
            last = position;
        };
        surface.PointerReleased += (_, e) =>
        {
            if (!dragging) return;
            dragging = false;
            surface.ReleasePointerCapture(e.Pointer);
        };
        surface.PointerCaptureLost += (_, _) => dragging = false;
        surface.PointerExited += (_, _) => { if (!dragging) hover(null); };
        surface.PointerWheelChanged += (_, e) =>
        {
            if (!active()) return;
            var point = e.GetCurrentPoint(surface);
            zoom(point.Position, WheelFactor(point.Properties.MouseWheelDelta));
            hover(point.Position);
            e.Handled = true;
        };
        surface.DoubleTapped += (_, e) =>
        {
            if (!active()) return;
            reset();
            e.Handled = true;
        };
        keyTarget.KeyDown += OnKeyDown;
    }

    public static double WheelFactor(int delta) => Math.Pow(1.2, delta / 120.0);

    private void OnKeyDown(object sender, KeyRoutedEventArgs e)
    {
        if (!active()) return;
        var center = new Point(surface.ActualWidth / 2, surface.ActualHeight / 2);
        switch (e.Key)
        {
            case VirtualKey.Left: pan(KeyPanStep, 0); break;
            case VirtualKey.Right: pan(-KeyPanStep, 0); break;
            case VirtualKey.Up: pan(0, KeyPanStep); break;
            case VirtualKey.Down: pan(0, -KeyPanStep); break;
            case VirtualKey.Add or (VirtualKey)187: zoom(center, 1.25); break;      // numpad + or =/+
            case VirtualKey.Subtract or (VirtualKey)189: zoom(center, 0.8); break;  // numpad − or -/_
            case VirtualKey.Number0 or VirtualKey.NumberPad0 or VirtualKey.Home: reset(); break;
            default: return;
        }
        hover(null);
        e.Handled = true;
    }
}
