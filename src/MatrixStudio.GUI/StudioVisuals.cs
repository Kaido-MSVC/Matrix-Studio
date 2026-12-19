using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using Microsoft.UI.Xaml.Media;
using Windows.System;

namespace MatrixStudio.Gui;

internal static class StudioVisuals
{
    public static Style Style(string key) => (Style)Application.Current.Resources[key];

    public static TextBlock Section(string text) => new() { Text = text, Style = Style("StudioSectionStyle") };
    public static TextBlock Caption(string text) => new() { Text = text, Style = Style("StudioCaptionStyle") };
    public static Border Surface(UIElement child) => new() { Child = child, Style = Style("StudioCardStyle") };

    public static Border Mark(string value) => new()
    {
        Style = Style("StudioMarkStyle"),
        Child = new TextBlock { Text = value, Style = Style("StudioMarkTextStyle") },
        VerticalAlignment = VerticalAlignment.Center
    };

    public static CommandBar Toolbar() => new()
    {
        Background = new SolidColorBrush(Microsoft.UI.Colors.Transparent),
        DefaultLabelPosition = CommandBarDefaultLabelPosition.Collapsed,
        ClosedDisplayMode = AppBarClosedDisplayMode.Compact
    };

    /// <param name="shortcut">
    /// Keyboard shortcut of the command. With one, no ToolTip is set: the button's default ToolTip shows the label
    /// followed by the key combination (an explicit ToolTip would hide it).
    /// </param>
    public static AppBarButton Tool(string label, Symbol icon, string? id = null, KeyboardAccelerator? shortcut = null)
    {
        var button = new AppBarButton { Label = label, Icon = new SymbolIcon(icon), IsCompact = true, MinWidth = 40 };
        AutomationProperties.SetName(button, label);
        if (shortcut is null) ToolTipService.SetToolTip(button, label);
        else button.KeyboardAccelerators.Add(shortcut);
        if (id is not null) AutomationProperties.SetAutomationId(button, id);
        return button;
    }

    /// <summary>
    /// Takes over what is typed in a NumberBox. The control does so itself only after Enter or the loss of focus, which can
    /// come after the Click of the button pressed next; until then both Value and Text are the old ones. Call this
    /// before reading Value in a button. Setting Text validates it and raises ValueChanged.
    /// </summary>
    public static void Commit(NumberBox box)
    {
        if (Input(box) is { } input && input.Text != box.Text) box.Text = input.Text;

        static TextBox? Input(DependencyObject parent)
        {
            for (int i = 0; i < VisualTreeHelper.GetChildrenCount(parent); i++)
            {
                var child = VisualTreeHelper.GetChild(parent, i);
                if ((child as TextBox ?? Input(child)) is { } found) return found;
            }
            return null;
        }
    }

    public static KeyboardAccelerator Shortcut(VirtualKey key, VirtualKeyModifiers modifiers = VirtualKeyModifiers.None) =>
        new() { Key = key, Modifiers = modifiers };

    public static Border Bracketed(Grid numbers, Grid? columnHeaders = null, Grid? rowHeaders = null)
    {
        var layout = new Grid { ColumnSpacing = 5, RowSpacing = 3 };
        layout.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        layout.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        layout.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        layout.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        layout.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        layout.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });

        if (columnHeaders is not null) Place(layout, columnHeaders, 0, 2);
        if (rowHeaders is not null) Place(layout, rowHeaders, 1, 0);
        Place(layout, new Border { Style = Style("StudioBracketStyle"), BorderThickness = new Thickness(2, 2, 0, 2) }, 1, 1);
        Place(layout, numbers, 1, 2);
        Place(layout, new Border { Style = Style("StudioBracketStyle"), BorderThickness = new Thickness(0, 2, 2, 2) }, 1, 3);
        return new Border { Style = Style("StudioBoardStyle"), Child = layout };
    }

    public static FontIcon Chevron(string glyph) => new()
    {
        FontFamily = new FontFamily("Segoe Fluent Icons"), Glyph = glyph, FontSize = 12
    };

    public static void Place(Grid grid, FrameworkElement child, int row, int column)
    {
        Grid.SetRow(child, row);
        Grid.SetColumn(child, column);
        grid.Children.Add(child);
    }
}
