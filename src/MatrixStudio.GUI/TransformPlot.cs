using MatrixStudio.Core;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Media;
using Microsoft.UI.Xaml.Shapes;
using Windows.Foundation;
using MatrixTransform = MatrixStudio.Core.MatrixTransform;   // not Microsoft.UI.Xaml.Media.MatrixTransform
using Path = Microsoft.UI.Xaml.Shapes.Path;

namespace MatrixStudio.Gui;

internal enum PlotShape { Square = 0, Triangle = 1, LShape = 2 }

/// <summary>
/// Draws a 2D transformation on a Canvas: the original grid (faint), the transformed grid, the basis
/// vectors i and j with arrow heads, and a sample shape before (dashed) and after. Every point goes through
/// MatrixTransform.Apply; points at infinity are dropped and lines are split where w changes sign,
/// so no NaN or unbounded coordinate ever reaches a Shape.
/// </summary>
internal sealed class TransformPlot : UserControl
{
    private const int GridExtent = 10;      // grid lines at −10 … 10
    private const int LineSamples = 80;     // samples per grid line; projective images bend through these
    private const int EdgeSamples = 24;     // samples per shape edge or basis vector
    private const double ArrowLength = 11, ArrowWidth = 5;
    private enum Layer { Grid, Axis, Shape, BasisI, BasisJ }

    private readonly Grid surface = new() { Background = PlotColors.Brush(Microsoft.UI.Colors.Transparent) };
    private readonly Canvas canvas = new() { IsHitTestVisible = false };
    private readonly Path originalGrid = new() { StrokeThickness = 1 };
    private readonly Path originalAxes = new() { StrokeThickness = 1.5 };
    private readonly Path originalShape = new() { StrokeThickness = 1.5, StrokeDashArray = [4, 3] };
    private readonly Path transformedGrid = new() { StrokeThickness = 1, Opacity = 0.7 };
    private readonly Path transformedAxes = new() { StrokeThickness = 2 };
    private readonly Path transformedShape = new() { StrokeThickness = 2.5 };
    private readonly Path basisI = new() { StrokeThickness = 3 };
    private readonly Path basisJ = new() { StrokeThickness = 3 };
    private readonly Polygon arrowI = new(), arrowJ = new();
    private readonly TextBlock labelI = new() { Text = "i", FontWeight = Microsoft.UI.Text.FontWeights.SemiBold, FontSize = 15 };
    private readonly TextBlock labelJ = new() { Text = "j", FontWeight = Microsoft.UI.Text.FontWeights.SemiBold, FontSize = 15 };
    private readonly List<(int Start, int Count, Layer Layer)> ranges = [];
    private double[,] world = new double[0, 2];
    private bool[] worldFinite = [];
    private double[] worldWeights = [];
    private TransformedPoints? transformed;
    private PlotView view = new(40, 0, 0);
    private bool viewMoved, renderQueued;
    private Size lastSize;

    public TransformPlot(LocalText text)
    {
        AutomationProperties.SetName(this, text.Get("Transformation plot", "變換圖", "変換の図"));
        AutomationProperties.SetAutomationId(this, "transform-plot");
        foreach (var element in new UIElement[] { originalGrid, originalAxes, originalShape, transformedGrid, transformedAxes,
                     transformedShape, basisI, basisJ, arrowI, arrowJ, labelI, labelJ })
            canvas.Children.Add(element);
        surface.Children.Add(canvas);
        Content = new Border { Style = StudioVisuals.Style("StudioBoardStyle"), Padding = new Thickness(0), Child = surface };
        surface.SizeChanged += (_, args) => OnResized(args.NewSize);
        _ = new ViewportGestures(surface, this, () => transformed is not null, Pan, ZoomAt, ResetView, _ => { });
        ActualThemeChanged += (_, _) => ApplyColors();
        PlotColors.WatchContrast(this, ApplyColors);
        // DPI or window changes. The page is cached and re-entered, so Loaded and Unloaded repeat (and Unloaded
        // can arrive after the next Loaded): keep exactly one subscription while loaded, none otherwise.
        void RootChanged(XamlRoot sender, XamlRootChangedEventArgs args) => QueueRender();
        XamlRoot? root = null;
        Loaded += (_, _) =>
        {
            ApplyColors();
            if (root is not null) root.Changed -= RootChanged;
            root = XamlRoot;
            if (root is not null) root.Changed += RootChanged;
        };
        Unloaded += (_, _) =>
        {
            if (IsLoaded) return;   // already back in the tree
            if (root is not null) root.Changed -= RootChanged;
            root = null;
        };
        BuildScene(PlotShape.LShape);
    }

    public PlotShape Shape { get; private set; } = PlotShape.LShape;

    /// <summary>Warnings from the last MatrixTransform.Apply call (English Core text).</summary>
    public IReadOnlyList<string> Warnings => transformed?.Warnings ?? [];

    /// <summary>Transforms the scene with the matrix and redraws. The view is kept unless it was never moved.</summary>
    public void SetTransform(TransformMatrix matrix, PlotShape shape)
    {
        if (shape != Shape) BuildScene(shape);
        transformed = MatrixTransform.Apply(matrix, world);
        if (!viewMoved) FitView();
        Render();   // at once, so the plot is never shown empty (a queued render would land a frame later)
    }

    public void ResetView()
    {
        viewMoved = false;
        FitView();
        QueueRender();
    }

    /// <summary>World samples: grid lines, axes, the shape outline and both basis vectors, as one Apply batch.</summary>
    private void BuildScene(PlotShape shape)
    {
        Shape = shape;
        ranges.Clear();
        var points = new List<PlotPoint>();
        void Add(Layer layer, Action fill)
        {
            int start = points.Count;
            fill();
            ranges.Add((start, points.Count - start, layer));
        }
        for (int k = -GridExtent; k <= GridExtent; k++)
        {
            var layer = k == 0 ? Layer.Axis : Layer.Grid;
            int line = k;
            Add(layer, () => PlotGeometry.Sample(points, line, -GridExtent, line, GridExtent, LineSamples));
            Add(layer, () => PlotGeometry.Sample(points, -GridExtent, line, GridExtent, line, LineSamples));
        }
        PlotPoint[] outline = shape switch
        {
            PlotShape.Square => [new(0, 0), new(1, 0), new(1, 1), new(0, 1)],
            PlotShape.Triangle => [new(0, 0), new(1, 0), new(0.3, 0.9)],
            // Asymmetric on purpose: a reflection visibly mirrors the foot of the L.
            _ => [new(0, 0), new(0.9, 0), new(0.9, 0.3), new(0.3, 0.3), new(0.3, 1.2), new(0, 1.2)]
        };
        Add(Layer.Shape, () =>
        {
            for (int i = 0; i < outline.Length; i++)
            {
                var (a, b) = (outline[i], outline[(i + 1) % outline.Length]);
                PlotGeometry.Sample(points, a.X, a.Y, b.X, b.Y, EdgeSamples);
                points.RemoveAt(points.Count - 1);   // the next edge starts at this vertex
            }
            points.Add(outline[0]);
        });
        Add(Layer.BasisI, () => PlotGeometry.Sample(points, 0, 0, 1, 0, EdgeSamples));
        Add(Layer.BasisJ, () => PlotGeometry.Sample(points, 0, 0, 0, 1, EdgeSamples));
        world = new double[points.Count, 2];
        for (int i = 0; i < points.Count; i++) (world[i, 0], world[i, 1]) = (points[i].X, points[i].Y);
        worldFinite = Enumerable.Repeat(true, points.Count).ToArray();
        worldWeights = Enumerable.Repeat(1.0, points.Count).ToArray();
    }

    private void OnResized(Size size)
    {
        if (!viewMoved) FitView();
        else if (lastSize.Width > 0)
            view = view.Pan((size.Width - lastSize.Width) / 2, (size.Height - lastSize.Height) / 2);   // keep the centre
        lastSize = size;
        surface.Clip = new RectangleGeometry { Rect = new Rect(0, 0, size.Width, size.Height) };
        Render();   // inside the layout pass, so the first frame at this size already shows the plot
    }

    /// <summary>Fits the original unit region and the visible part of the transformed shape and basis.</summary>
    private void FitView()
    {
        double width = surface.ActualWidth, height = surface.ActualHeight;
        if (width <= 0 || height <= 0) return;
        double minX = -2.5, maxX = 2.5, minY = -2.5, maxY = 2.5;
        if (transformed is { } result)
        {
            foreach (var (start, count, layer) in ranges)
            {
                if (layer is Layer.Grid or Layer.Axis) continue;
                for (int i = start; i < start + count; i++)
                {
                    if (!result.Finite[i]) continue;
                    double x = result.Points[i, 0], y = result.Points[i, 1];
                    if (Math.Abs(x) > 50 || Math.Abs(y) > 50) continue;   // near-infinite projective points
                    (minX, maxX, minY, maxY) = (Math.Min(minX, x), Math.Max(maxX, x), Math.Min(minY, y), Math.Max(maxY, y));
                }
            }
        }
        view = PlotView.Fit(minX, maxX, minY, maxY, width, height, 28);
    }

    private (double Min, double Max) ScaleLimits() => (2, 4000);

    private void Pan(double dx, double dy)
    {
        viewMoved = true;
        view = view.Pan(dx, dy);
        QueueRender();
    }

    private void ZoomAt(Point anchor, double factor)
    {
        viewMoved = true;
        var (min, max) = ScaleLimits();
        view = view.ZoomAt(anchor.X, anchor.Y, factor, min, max);
        QueueRender();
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
        double width = surface.ActualWidth, height = surface.ActualHeight;
        if (transformed is not { } result || width <= 0 || height <= 0) return;
        // Clip generously beyond the viewport: lines stay straight while panning and coordinates stay bounded.
        var clip = new PlotRect(0, 0, width, height).Inflate(Math.Max(width, height));
        originalGrid.Data = Geometry(world, worldFinite, worldWeights, Layer.Grid, clip, out _);
        originalAxes.Data = Geometry(world, worldFinite, worldWeights, Layer.Axis, clip, out _);
        originalShape.Data = Geometry(world, worldFinite, worldWeights, Layer.Shape, clip, out _);
        transformedGrid.Data = Geometry(result.Points, result.Finite, result.Weights, Layer.Grid, clip, out _);
        transformedAxes.Data = Geometry(result.Points, result.Finite, result.Weights, Layer.Axis, clip, out _);
        transformedShape.Data = Geometry(result.Points, result.Finite, result.Weights, Layer.Shape, clip, out bool whole, fill: true);
        transformedShape.Fill = whole ? PlotColors.Brush(PlotColors.For(this).ShapeFill) : null;
        DrawBasis(result, Layer.BasisI, basisI, arrowI, labelI, clip);
        DrawBasis(result, Layer.BasisJ, basisJ, arrowJ, labelJ, clip);
    }

    /// <param name="whole">True when the layer is a single unbroken, unclipped polyline (safe to fill).</param>
    private PathGeometry Geometry(double[,] points, bool[] finite, double[] weights, Layer layer, PlotRect clip,
        out bool whole, bool fill = false)
    {
        var geometry = new PathGeometry();
        int pieces = 0, drawn = 0, expected = 0;
        foreach (var (start, count, kind) in ranges)
        {
            if (kind != layer) continue;
            expected += count;
            foreach (var line in PlotGeometry.Project(points, finite, weights, start, count, view, clip))
            {
                pieces++;
                drawn += line.Length;
                geometry.Figures.Add(Figure(line, fill));
            }
        }
        whole = pieces == 1 && drawn == expected;
        if (fill && !whole)
            foreach (var figure in geometry.Figures) figure.IsFilled = false;
        return geometry;
    }

    private static PathFigure Figure(PlotPoint[] line, bool fill)
    {
        var segment = new PolyLineSegment();
        for (int i = 1; i < line.Length; i++) segment.Points.Add(new Point(line[i].X, line[i].Y));
        var figure = new PathFigure { StartPoint = new Point(line[0].X, line[0].Y), IsClosed = false, IsFilled = fill };
        figure.Segments.Add(segment);
        return figure;
    }

    private void DrawBasis(TransformedPoints result, Layer layer, Path stroke, Polygon arrow, TextBlock label, PlotRect clip)
    {
        stroke.Data = Geometry(result.Points, result.Finite, result.Weights, layer, clip, out bool whole);
        var (start, count, _) = ranges.First(range => range.Layer == layer);
        var tip = view.ToScreen(result.Points[start + count - 1, 0], result.Points[start + count - 1, 1]);
        var before = view.ToScreen(result.Points[start + count - 2, 0], result.Points[start + count - 2, 1]);
        double dx = tip.X - before.X, dy = tip.Y - before.Y, length = Math.Sqrt(dx * dx + dy * dy);
        bool visible = whole && length > 1e-9 && clip.Contains(tip);
        arrow.Visibility = label.Visibility = visible ? Visibility.Visible : Visibility.Collapsed;
        if (!visible) return;
        double ux = dx / length, uy = dy / length;
        arrow.Points =
        [
            new Point(tip.X, tip.Y),
            new Point(tip.X - ux * ArrowLength - uy * ArrowWidth, tip.Y - uy * ArrowLength + ux * ArrowWidth),
            new Point(tip.X - ux * ArrowLength + uy * ArrowWidth, tip.Y - uy * ArrowLength - ux * ArrowWidth)
        ];
        Canvas.SetLeft(label, tip.X + ux * 8 - 4);
        Canvas.SetTop(label, tip.Y + uy * 8 - 10);
    }

    private void ApplyColors()
    {
        var colors = PlotColors.For(this);
        originalGrid.Stroke = PlotColors.Brush(colors.Grid);
        originalAxes.Stroke = PlotColors.Brush(colors.Axis);
        originalShape.Stroke = PlotColors.Brush(colors.Axis);
        transformedGrid.Stroke = PlotColors.Brush(colors.Transformed);
        transformedAxes.Stroke = PlotColors.Brush(colors.Transformed);
        transformedShape.Stroke = PlotColors.Brush(colors.Shape);
        transformedGrid.Opacity = colors.HighContrast ? 1 : 0.7;
        basisI.Stroke = arrowI.Fill = PlotColors.Brush(colors.BasisI);
        basisJ.Stroke = arrowJ.Fill = PlotColors.Brush(colors.BasisJ);
        basisJ.StrokeDashArray = colors.HighContrast ? [3, 1.5] : [];   // i and j differ by more than colour
        labelI.Foreground = labelJ.Foreground = PlotColors.Brush(colors.Text);
        QueueRender();
    }
}
