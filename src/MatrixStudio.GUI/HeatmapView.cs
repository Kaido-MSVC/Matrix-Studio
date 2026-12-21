using System.Globalization;
using System.Runtime.InteropServices;
using System.Runtime.InteropServices.WindowsRuntime;
using MatrixStudio.Core;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Media;
using Microsoft.UI.Xaml.Media.Imaging;
using Windows.Foundation;

namespace MatrixStudio.Gui;

/// <summary>
/// Reusable matrix heatmap. Each cell is one source pixel; the visible bitmap is drawn at the
/// viewport's physical resolution by nearest-neighbour sampling, so cells stay sharp at any zoom
/// (WinUI's Image control only offers smooth interpolation when it stretches a bitmap).
/// </summary>
internal sealed class HeatmapView : UserControl
{
    private const double GridLineZoom = 12;      // physical pixels per cell before cell gaps appear
    private const int MaxPixels = 4096;          // per axis, guards against huge viewports
    private readonly LocalText text;
    private readonly Grid viewport = new() { Background = new SolidColorBrush(Microsoft.UI.Colors.Transparent) };
    private readonly Image image = new() { Stretch = Stretch.Fill, HorizontalAlignment = HorizontalAlignment.Left, VerticalAlignment = VerticalAlignment.Top };
    private readonly Canvas overlay = new() { IsHitTestVisible = false };
    private readonly Border hover = new() { Padding = new Thickness(8, 4, 8, 4), CornerRadius = new CornerRadius(4), BorderThickness = new Thickness(1), Visibility = Visibility.Collapsed };
    private readonly TextBlock hoverText = new() { FontSize = 13 };
    private readonly TextBlock sizeCaption;
    private readonly TextBlock emptyCaption;
    private readonly ComboBox scalePicker = new() { MinWidth = 120 };
    private readonly Image legendBar = new() { Stretch = Stretch.Fill, Width = 14 };
    private readonly Canvas legendLabels = new() { Width = 72 };
    private readonly Grid legend = new() { ColumnSpacing = 6, Margin = new Thickness(12, 0, 0, 0) };

    private double[,]? values;
    private string[][]? labels;
    private uint[] cellColors = [];
    private uint[] frame = [];
    private int[] columnIndex = [];
    private WriteableBitmap? bitmap;
    private HeatmapScale? scale;
    private HeatmapScaleKind scaleKind = HeatmapScaleKind.Linear;
    private double zoom = 1, offsetX, offsetY;      // DIPs per cell; DIP position of cell (0, 0)
    private bool viewFitted, renderQueued;

    public HeatmapView(LocalText text)
    {
        this.text = text;
        AutomationProperties.SetName(this, text.Get("Matrix heatmap", "矩陣熱力圖", "行列ヒートマップ"));

        sizeCaption = StudioVisuals.Caption("");
        sizeCaption.VerticalAlignment = VerticalAlignment.Center;
        emptyCaption = StudioVisuals.Caption(text.Get("No matrix to display.", "沒有可顯示的矩陣。", "表示する行列がありません。"));
        emptyCaption.HorizontalAlignment = HorizontalAlignment.Center;
        emptyCaption.VerticalAlignment = VerticalAlignment.Center;

        scalePicker.Items.Add(text.Get("Linear", "線性", "線形"));
        scalePicker.Items.Add(text.Get("Symlog", "對稱對數", "対称対数"));
        scalePicker.SelectedIndex = 0;
        AutomationProperties.SetName(scalePicker, text.Get("Color scale", "色階", "カラースケール"));
        AutomationProperties.SetAutomationId(scalePicker, "heatmap-scale");
        ToolTipService.SetToolTip(scalePicker, text.Get("Symlog spreads values that span many orders of magnitude.",
            "對稱對數色階適合跨越多個數量級的數值。", "対称対数は桁が大きく異なる値の比較に向いています。"));
        scalePicker.SelectionChanged += (_, _) => ScaleKind = scalePicker.SelectedIndex == 1 ? HeatmapScaleKind.SymLog : HeatmapScaleKind.Linear;

        string resetLabel = text.Get("Reset view", "重設視角", "表示をリセット");
        var reset = new Button { Content = new SymbolIcon(Symbol.Refresh) };
        AutomationProperties.SetName(reset, resetLabel);
        AutomationProperties.SetAutomationId(reset, "heatmap-reset");
        ToolTipService.SetToolTip(reset, resetLabel + " (0)");
        reset.Click += (_, _) => ResetView();

        var tools = new StackPanel { Orientation = Orientation.Horizontal, Spacing = 8, Margin = new Thickness(0, 0, 0, 8) };
        tools.Children.Add(scalePicker);
        tools.Children.Add(reset);
        tools.Children.Add(sizeCaption);

        hover.Child = hoverText;
        overlay.Children.Add(hover);
        viewport.Children.Add(image);
        viewport.Children.Add(emptyCaption);
        viewport.Children.Add(overlay);
        AutomationProperties.SetAutomationId(viewport, "heatmap-viewport");

        legend.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        legend.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        StudioVisuals.Place(legend, legendBar, 0, 0);
        StudioVisuals.Place(legend, legendLabels, 0, 1);
        AutomationProperties.SetName(legend, text.Get("Color legend", "色階圖例", "凡例"));
        legend.Visibility = Visibility.Collapsed;

        var body = new Grid();
        body.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        body.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        StudioVisuals.Place(body, new Border { Style = StudioVisuals.Style("StudioBoardStyle"), Padding = new Thickness(0), Child = viewport }, 0, 0);
        StudioVisuals.Place(body, legend, 0, 1);

        var root = new Grid();
        root.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        root.RowDefinitions.Add(new RowDefinition { Height = new GridLength(1, GridUnitType.Star) });
        StudioVisuals.Place(root, tools, 0, 0);
        StudioVisuals.Place(root, body, 1, 0);
        Content = root;

        // Drawn inside the layout pass, so the first frame at a new size already shows the map.
        viewport.SizeChanged += (_, _) => { if (!viewFitted) FitView(); Render(); };
        legendLabels.SizeChanged += (_, _) => LayoutLegend();
        _ = new ViewportGestures(viewport, this, () => values is not null, Pan, ZoomAt, ResetView, ShowHover);
        ActualThemeChanged += (_, _) => Recolor();
        PlotColors.WatchContrast(this, Recolor);
        Loaded += (_, _) => { ApplyHoverTheme(); Recolor(); };
    }

    public HeatmapScaleKind ScaleKind
    {
        get => scaleKind;
        set
        {
            if (scaleKind == value) return;
            scaleKind = value;
            scalePicker.SelectedIndex = value == HeatmapScaleKind.SymLog ? 1 : 0;
            Recolor();
        }
    }

    /// <summary>Shows numeric data. Optional labels (same shape) are shown on hover instead of the raw value.</summary>
    public void SetData(double[,] data, string[][]? cellLabels = null)
    {
        ArgumentNullException.ThrowIfNull(data);
        if (data.GetLength(0) == 0 || data.GetLength(1) == 0) throw new ArgumentException("A non-empty matrix is required.", nameof(data));
        values = data;
        labels = cellLabels is not null && cellLabels.Length == data.GetLength(0) && cellLabels.All(row => row?.Length == data.GetLength(1))
            ? cellLabels : null;
        cellColors = new uint[data.Length];
        hover.Visibility = Visibility.Collapsed;   // the readout described the previous data
        sizeCaption.Text = $"{data.GetLength(0)} × {data.GetLength(1)}";
        emptyCaption.Visibility = Visibility.Collapsed;
        legend.Visibility = Visibility.Visible;
        viewFitted = false;
        Recolor();
        FitView();
        Render();   // at once rather than a frame later, so the board is not shown empty
    }

    /// <summary>Shows a Core result matrix; text cells are parsed off the UI thread.</summary>
    public async Task SetDataAsync(ResultMatrix matrix)
    {
        ArgumentNullException.ThrowIfNull(matrix);
        var data = await Task.Run(() => HeatmapData.FromCells(matrix.Cells));
        SetData(data, matrix.Display);
    }

    /// <summary>Removes the data and shows the empty caption.</summary>
    public void Clear()
    {
        values = null;
        labels = null;
        cellColors = [];
        scale = null;
        image.Source = null;
        bitmap = null;
        hover.Visibility = Visibility.Collapsed;
        sizeCaption.Text = "";
        emptyCaption.Visibility = Visibility.Visible;
        legend.Visibility = Visibility.Collapsed;
    }

    public void ResetView()
    {
        FitView();
        QueueRender();
    }

    // A contrast theme picks the data palette whose neutral matches the system window colour.
    private HeatmapPalette Palette => PlotColors.For(this).DarkSurface ? HeatmapPalette.Dark : HeatmapPalette.Light;

    private void Recolor()
    {
        ApplyHoverTheme();
        if (values is null) return;
        scale = HeatmapScale.ForData(values, scaleKind, Palette);
        scale.MapAll(values, cellColors);
        DrawLegend();
        ApplyHoverTheme();
        QueueRender();
    }

    private void ApplyHoverTheme()
    {
        // Opaque colours keyed to this element's theme (the window can override the app theme),
        // so the readout stays legible over any cell colour; system colours in a contrast theme.
        var colors = PlotColors.For(this);
        hover.Background = PlotColors.Brush(colors.Popup);
        hover.BorderBrush = PlotColors.Brush(colors.PopupBorder);
        hoverText.Foreground = PlotColors.Brush(colors.PopupText);
    }

    private void FitView()
    {
        if (values is null || viewport.ActualWidth <= 0 || viewport.ActualHeight <= 0) return;
        int rows = values.GetLength(0), columns = values.GetLength(1);
        zoom = Math.Min(viewport.ActualWidth / columns, viewport.ActualHeight / rows);
        offsetX = (viewport.ActualWidth - columns * zoom) / 2;
        offsetY = (viewport.ActualHeight - rows * zoom) / 2;
        viewFitted = true;
    }

    private (double Min, double Max) ZoomLimits()
    {
        int rows = values!.GetLength(0), columns = values.GetLength(1);
        double fit = Math.Min(viewport.ActualWidth / columns, viewport.ActualHeight / rows);
        return (fit / 2, Math.Max(fit * 2, 96));
    }

    private void QueueRender()
    {
        if (renderQueued) return;
        renderQueued = true;
        DispatcherQueue.TryEnqueue(() =>
        {
            renderQueued = false;
            Render();
        });
    }

    private void Render()
    {
        if (values is null || XamlRoot is null || viewport.ActualWidth <= 0 || viewport.ActualHeight <= 0) return;
        double dpi = XamlRoot.RasterizationScale;
        int width = Math.Clamp((int)Math.Ceiling(viewport.ActualWidth * dpi), 1, MaxPixels);
        int height = Math.Clamp((int)Math.Ceiling(viewport.ActualHeight * dpi), 1, MaxPixels);
        if (bitmap is null || bitmap.PixelWidth != width || bitmap.PixelHeight != height)
        {
            bitmap = new WriteableBitmap(width, height);
            frame = new uint[width * height];
            columnIndex = new int[width];
            image.Source = bitmap;
        }
        image.Width = width / dpi;
        image.Height = height / dpi;

        int rows = values.GetLength(0), columns = values.GetLength(1);
        bool gaps = zoom * dpi >= GridLineZoom;
        double cellPixels = zoom * dpi, originX = offsetX * dpi, originY = offsetY * dpi;
        for (int x = 0; x < width; x++)
        {
            double position = (x + 0.5 - originX) / cellPixels;
            int column = (int)Math.Floor(position);
            columnIndex[x] = column < 0 || column >= columns || (gaps && position - column < 1 / cellPixels) ? -1 : column;
        }
        var span = frame.AsSpan();
        for (int y = 0; y < height; y++)
        {
            var line = span.Slice(y * width, width);
            double position = (y + 0.5 - originY) / cellPixels;
            int row = (int)Math.Floor(position);
            if (row < 0 || row >= rows || (gaps && position - row < 1 / cellPixels))
            {
                line.Clear();
                continue;
            }
            var cells = cellColors.AsSpan(row * columns, columns);
            for (int x = 0; x < width; x++)
            {
                int column = columnIndex[x];
                line[x] = column < 0 ? 0u : cells[column];
            }
        }
        using (var stream = bitmap.PixelBuffer.AsStream())
            stream.Write(MemoryMarshal.AsBytes(span));
        bitmap.Invalidate();
    }

    private void DrawLegend()
    {
        if (scale is null) return;
        const int steps = 256;
        var gradient = new WriteableBitmap(1, steps);
        var pixels = new uint[steps];
        for (int i = 0; i < steps; i++) pixels[i] = scale.ColorAt(1 - 2.0 * i / (steps - 1)).ToBgra();
        using (var stream = gradient.PixelBuffer.AsStream())
            stream.Write(MemoryMarshal.AsBytes(pixels.AsSpan()));
        gradient.Invalidate();
        legendBar.Source = gradient;

        legendLabels.Children.Clear();
        foreach (double position in new[] { 1, 0.5, 0, -0.5, -1 })
        {
            var label = StudioVisuals.Caption(FormatValue(scale.Denormalize(position)));
            label.Tag = position;
            legendLabels.Children.Add(label);
        }
        LayoutLegend();
    }

    private void LayoutLegend()
    {
        double height = legendLabels.ActualHeight;
        foreach (var child in legendLabels.Children)
        {
            if (child is not TextBlock label || label.Tag is not double position) continue;
            label.Measure(new Size(double.PositiveInfinity, double.PositiveInfinity));
            double top = (1 - position) / 2 * height - label.DesiredSize.Height / 2;
            Canvas.SetTop(label, Math.Clamp(top, 0, Math.Max(0, height - label.DesiredSize.Height)));
        }
    }

    // + 0.0: a negative zero is shown as 0 (v1.0, as every floating-point output).
    private static string FormatValue(double value) => (value + 0.0).ToString("G3", CultureInfo.InvariantCulture);

    private void Pan(double dx, double dy)
    {
        offsetX += dx;
        offsetY += dy;
        QueueRender();
    }

    private void ShowHover(Point? at)
    {
        if (at is not { } position || values is null)
        {
            hover.Visibility = Visibility.Collapsed;
            return;
        }
        int rows = values.GetLength(0), columns = values.GetLength(1);
        int row = (int)Math.Floor((position.Y - offsetY) / zoom);
        int column = (int)Math.Floor((position.X - offsetX) / zoom);
        if (row < 0 || row >= rows || column < 0 || column >= columns)
        {
            hover.Visibility = Visibility.Collapsed;
            return;
        }
        string value = labels?[row][column] ?? (values[row, column] + 0.0).ToString("G10", CultureInfo.InvariantCulture);
        if (string.IsNullOrWhiteSpace(value)) value = text.Get("(empty)", "（空白）", "（空欄）");
        else if (double.IsNaN(values[row, column])) value += text.Get(" (not a number)", "（非數值）", "（数値ではありません）");
        hoverText.Text = text.Get($"Row {row + 1}, column {column + 1}: {value}",
            $"第 {row + 1} 列、第 {column + 1} 欄：{value}", $"{row + 1} 行 {column + 1} 列：{value}");
        hover.Visibility = Visibility.Visible;
        hover.Measure(new Size(double.PositiveInfinity, double.PositiveInfinity));
        double left = position.X + 14, top = position.Y + 18;
        if (left + hover.DesiredSize.Width > viewport.ActualWidth) left = position.X - hover.DesiredSize.Width - 8;
        if (top + hover.DesiredSize.Height > viewport.ActualHeight) top = position.Y - hover.DesiredSize.Height - 8;
        Canvas.SetLeft(hover, Math.Max(0, left));
        Canvas.SetTop(hover, Math.Max(0, top));
    }

    private void ZoomAt(Point anchor, double factor)
    {
        var (min, max) = ZoomLimits();
        double next = Math.Clamp(zoom * factor, min, max);
        offsetX = anchor.X - (anchor.X - offsetX) * (next / zoom);
        offsetY = anchor.Y - (anchor.Y - offsetY) * (next / zoom);
        zoom = next;
        QueueRender();
    }
}
