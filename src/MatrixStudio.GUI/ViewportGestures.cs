using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using Windows.Foundation;
using Microsoft.UI.Input;
using Windows.System;
using Windows.UI.Core;

namespace MatrixStudio.Gui;

/// <summary>
/// Shared pan / zoom input for the heatmap and the 2D transform plot, so both behave the same:
/// wheel zooms about the cursor, left-drag pans, double-click or 0 / Home resets,
/// arrow keys pan and + / − zoom about the centre.
/// With an orbit action (the 3D plot) left-drag and the arrow keys orbit instead, while right-drag,
/// Shift + left-drag and Shift + arrow keys pan.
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
    private readonly Action<double, double>? orbit;
    private bool dragging, orbiting;
    private Point last;

    /// <param name="surface">Element that receives pointer input; positions are relative to it.</param>
    /// <param name="keyTarget">Focusable control that receives keyboard input.</param>
    /// <param name="active">False while there is nothing to navigate.</param>
    /// <param name="pan">Moves the content by (dx, dy) DIPs.</param>
    /// <param name="zoom">Zooms by a factor about a point of the surface.</param>
    /// <param name="hover">Pointer position for a readout, or null to hide it.</param>
    /// <param name="orbit">Turns the view by a (dx, dy) DIP drag; null (the 2D plot, the heatmap) keeps the 2D gestures.</param>
    public ViewportGestures(FrameworkElement surface, Control keyTarget, Func<bool> active,
        Action<double, double> pan, Action<Point, double> zoom, Action reset, Action<Point?> hover,
        Action<double, double>? orbit = null)
    {
        this.orbit = orbit;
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
            if (!active()) return;
            if (orbit is null)
            {
                if (!point.Properties.IsLeftButtonPressed) return;
            }
            else if (point.Properties.IsLeftButtonPressed)
                orbiting = !e.KeyModifiers.HasFlag(VirtualKeyModifiers.Shift);
            else if (point.Properties.IsRightButtonPressed)
                orbiting = false;
            else return;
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
            if (orbiting && orbit is not null) orbit(position.X - last.X, position.Y - last.Y);
            else pan(position.X - last.X, position.Y - last.Y);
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

    private static bool IsDown(VirtualKey key) =>
        InputKeyboardSource.GetKeyStateForCurrentThread(key).HasFlag(CoreVirtualKeyStates.Down);

    private void OnKeyDown(object sender, KeyRoutedEventArgs e)
    {
        if (!active()) return;
        // Ctrl+0 goes to the About page (v0.4.0); only a plain 0 resets the view.
        if (e.Key is VirtualKey.Number0 or VirtualKey.NumberPad0 && IsDown(VirtualKey.Control)) return;
        var center = new Point(surface.ActualWidth / 2, surface.ActualHeight / 2);
        // In 3D the arrow keys orbit, and pan with Shift.
        var move = orbit is not null && !IsDown(VirtualKey.Shift) ? orbit : pan;
        switch (e.Key)
        {
            case VirtualKey.Left: move(KeyPanStep, 0); break;
            case VirtualKey.Right: move(-KeyPanStep, 0); break;
            case VirtualKey.Up: move(0, KeyPanStep); break;
            case VirtualKey.Down: move(0, -KeyPanStep); break;
            case VirtualKey.Add or (VirtualKey)187: zoom(center, 1.25); break;      // numpad + or =/+
            case VirtualKey.Subtract or (VirtualKey)189: zoom(center, 0.8); break;  // numpad − or -/_
            case VirtualKey.Number0 or VirtualKey.NumberPad0 or VirtualKey.Home: reset(); break;
            default: return;
        }
        hover(null);
        e.Handled = true;
    }
}
