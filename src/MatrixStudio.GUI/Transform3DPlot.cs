using System.Diagnostics;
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

internal enum PlotSolid { LBlock = 0, Cube = 1 }

/// <summary>
/// Draws a 3D transformation on a Canvas: the xy grid (z = 0) before (faint) and after, the original x, y, z axes,
/// the unit cube before (dashed) and after, a sample solid with translucent faces sorted far to near, and the
/// basis vectors i, j, k with arrow heads and labels. Points go through MatrixTransform.Apply only when the
/// matrix or the solid changes; moving the camera only projects again. Linear and affine maps keep lines
/// straight, so each line is sampled at its two end points; a projective map samples every line densely and
/// splits it where it passes through infinity. Lines are clipped at the camera's near plane before the
/// perspective division, then to the viewport, so no NaN or unbounded coordinate reaches a Shape.
/// </summary>
internal sealed class Transform3DPlot : UserControl
{
    private const int GridExtent = 5;        // xy grid lines at −5 … 5
    private const int DenseLineSamples = 80; // samples per grid line of a projective map
    private const int DenseEdgeSamples = 24; // samples per edge or basis vector of a projective map
    private const double ArrowLength = 11, ArrowWidth = 5;
    private const double DegreesPerDip = 0.3;
    private enum Layer { Grid, Axes, Cube, Face, BasisI, BasisJ, BasisK }

    private readonly Grid surface = new() { Background = PlotColors.Brush(Microsoft.UI.Colors.Transparent) };
    private readonly Canvas canvas = new() { IsHitTestVisible = false };
    private readonly Path originalGrid = new() { StrokeThickness = 1 };
    private readonly Path originalAxes = new() { StrokeThickness = 1.5 };
    private readonly Path originalCube = new() { StrokeThickness = 1.5, StrokeDashArray = [4, 3] };
    private readonly Path originalSolid = new() { StrokeThickness = 1, StrokeDashArray = [2, 3] };
    private readonly Path transformedGrid = new() { StrokeThickness = 1, Opacity = 0.7 };
    private readonly Path transformedCube = new() { StrokeThickness = 2 };
    private readonly Path[] faces = [.. Enumerable.Range(0, 8).Select(_ => new Path { StrokeThickness = 1.5 })];
    private readonly Path basisI = new() { StrokeThickness = 3 }, basisJ = new() { StrokeThickness = 3 }, basisK = new() { StrokeThickness = 3 };
    private readonly Polygon arrowI = new(), arrowJ = new(), arrowK = new();
    private readonly TextBlock labelI = Label("i"), labelJ = Label("j"), labelK = Label("k");
    private readonly TextBlock labelX = Label("x", 13), labelY = Label("y", 13), labelZ = Label("z", 13);
    private readonly List<(int Start, int Count, Layer Layer)> ranges = [];
    private double[,] world = new double[0, 3];
    private bool[] worldFinite = [];
    private double[] worldWeights = [];
    private TransformedPoints? transformed;
    private PlotCamera camera = PlotCamera.Default();
    private bool viewMoved, renderQueued, dense, sceneBuilt;
    private PlotSolid solid = PlotSolid.LBlock;

    public Transform3DPlot(LocalText text)
    {
        AutomationProperties.SetName(this, text.Get("3D transformation plot", "3D 變換圖", "3D 変換の図"));
        AutomationProperties.SetAutomationId(this, "transform3d-plot");
        foreach (var element in new UIElement[] { originalGrid, originalAxes, transformedGrid, originalCube, originalSolid })
            canvas.Children.Add(element);
        for (int i = 0; i < faces.Length; i++)
        {
            canvas.Children.Add(faces[i]);
            Canvas.SetZIndex(faces[i], 10 + i);
        }
        foreach (var element in new UIElement[] { transformedCube, basisI, basisJ, basisK, arrowI, arrowJ, arrowK,
                     labelI, labelJ, labelK, labelX, labelY, labelZ })
        {
            canvas.Children.Add(element);
            Canvas.SetZIndex(element, 30);
        }
        surface.Children.Add(canvas);
        Content = new Border { Style = StudioVisuals.Style("StudioBoardStyle"), Padding = new Thickness(0), Child = surface };
        surface.SizeChanged += (_, args) => OnResized(args.NewSize);
        _ = new ViewportGestures(surface, this, () => transformed is not null, Pan, Zoom, ResetView, _ => { }, Orbit);
        ActualThemeChanged += (_, _) => ApplyColors();
        PlotColors.WatchContrast(this, ApplyColors);
        // DPI or window changes; the page is cached, so keep exactly one subscription while loaded (see TransformPlot).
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
            if (IsLoaded) return;
            if (root is not null) root.Changed -= RootChanged;
            root = null;
        };
    }

    /// <summary>Warnings from the last MatrixTransform.Apply call (English Core text).</summary>
    public IReadOnlyList<string> Warnings => transformed?.Warnings ?? [];

    public bool Orthographic
    {
        get => camera.Orthographic;
        set
        {
            if (camera.Orthographic == value) return;
            camera = camera with { Orthographic = value };
            if (!viewMoved) FitView();
            QueueRender();
        }
    }

    /// <summary>
    /// Transforms the scene with the matrix and redraws at once. A projective map (analysis.IsProjective)
    /// samples every line densely; otherwise two end points per line are enough.
    /// </summary>
    public void SetTransform(TransformMatrix matrix, TransformAnalysis analysis, PlotSolid shape)
    {
        if (!sceneBuilt || shape != solid || analysis.IsProjective != dense) BuildScene(shape, analysis.IsProjective);
        transformed = MatrixTransform.Apply(matrix, world);
        if (!viewMoved) FitView();
        Render();   // at once, so the plot is never shown empty
    }

    public void ResetView()
    {
        viewMoved = false;
        camera = PlotCamera.Default(camera.Orthographic);
        FitView();
        QueueRender();
    }

    private static TextBlock Label(string value, double size = 15) =>
        new() { Text = value, FontWeight = Microsoft.UI.Text.FontWeights.SemiBold, FontSize = size };

    /// <summary>World samples of every layer, as one Apply batch.</summary>
    private void BuildScene(PlotSolid shape, bool projective)
    {
        solid = shape;
        dense = projective;
        sceneBuilt = true;
        int lineSamples = projective ? DenseLineSamples : 1, edgeSamples = projective ? DenseEdgeSamples : 1;
        ranges.Clear();
        var points = new List<(double X, double Y, double Z)>();
        void Add(Layer layer, Action fill)
        {
            int start = points.Count;
            fill();
            ranges.Add((start, points.Count - start, layer));
        }
        void Segment(Layer layer, (double, double, double) a, (double, double, double) b, int samples) =>
            Add(layer, () => PlotGeometry.Sample3D(points, a, b, samples));
        for (int k = -GridExtent; k <= GridExtent; k++)
        {
            Segment(Layer.Grid, (k, -GridExtent, 0), (k, GridExtent, 0), lineSamples);
            Segment(Layer.Grid, (-GridExtent, k, 0), (GridExtent, k, 0), lineSamples);
        }
        Segment(Layer.Axes, (-GridExtent, 0, 0), (GridExtent, 0, 0), 1);
        Segment(Layer.Axes, (0, -GridExtent, 0), (0, GridExtent, 0), 1);
        Segment(Layer.Axes, (0, 0, -GridExtent), (0, 0, GridExtent), 1);
        // The unit cube: its image is the parallelepiped spanned by i, j, k, whose volume is |det|.
        for (int a = 0; a < 2; a++)
            for (int b = 0; b < 2; b++)
            {
                Segment(Layer.Cube, (0, a, b), (1, a, b), edgeSamples);
                Segment(Layer.Cube, (a, 0, b), (a, 1, b), edgeSamples);
                Segment(Layer.Cube, (a, b, 0), (a, b, 1), edgeSamples);
            }
        foreach (var face in Faces(shape))
            Add(Layer.Face, () =>
            {
                for (int i = 0; i < face.Length; i++)
                {
                    PlotGeometry.Sample3D(points, face[i], face[(i + 1) % face.Length], edgeSamples);
                    points.RemoveAt(points.Count - 1);   // the next edge starts at this vertex
                }
                points.Add(face[0]);
            });
        Segment(Layer.BasisI, (0, 0, 0), (1, 0, 0), edgeSamples);
        Segment(Layer.BasisJ, (0, 0, 0), (0, 1, 0), edgeSamples);
        Segment(Layer.BasisK, (0, 0, 0), (0, 0, 1), edgeSamples);
        world = new double[points.Count, 3];
        for (int i = 0; i < points.Count; i++) (world[i, 0], world[i, 1], world[i, 2]) = points[i];
        worldFinite = Enumerable.Repeat(true, points.Count).ToArray();
        worldWeights = Enumerable.Repeat(1.0, points.Count).ToArray();
    }

    /// <summary>
    /// Faces of the sample solid, each a closed vertex loop. The L block is the 2D page's L (asymmetric, so a
    /// reflection shows) extruded 0.5 along z: 6 side faces and 2 caps.
    /// </summary>
    private static List<(double X, double Y, double Z)[]> Faces(PlotSolid shape)
    {
        (double X, double Y)[] outline = shape == PlotSolid.Cube
            ? [(0, 0), (1, 0), (1, 1), (0, 1)]
            : [(0, 0), (0.9, 0), (0.9, 0.3), (0.3, 0.3), (0.3, 1.2), (0, 1.2)];
        double height = shape == PlotSolid.Cube ? 1 : 0.5;
        var result = new List<(double, double, double)[]>
        {
            outline.Select(p => (p.X, p.Y, 0.0)).ToArray(),
            outline.Select(p => (p.X, p.Y, height)).ToArray()
        };
        for (int i = 0; i < outline.Length; i++)
        {
            var (a, b) = (outline[i], outline[(i + 1) % outline.Length]);
            result.Add([(a.X, a.Y, 0), (b.X, b.Y, 0), (b.X, b.Y, height), (a.X, a.Y, height)]);
        }
        return result;
    }

    private void OnResized(Size size)
    {
        if (!viewMoved) FitView();
        surface.Clip = new RectangleGeometry { Rect = new Rect(0, 0, size.Width, size.Height) };
        Render();   // inside the layout pass, so the first frame at this size already shows the plot
    }

    /// <summary>Fits the region around the unit cube and the visible part of the transformed cube, solid and basis.</summary>
    private void FitView()
    {
        double width = surface.ActualWidth, height = surface.ActualHeight;
        if (width <= 0 || height <= 0) return;
        double minX = -1.2, maxX = 1.6, minY = -1.2, maxY = 1.6, minZ = -0.6, maxZ = 1.4;
        if (transformed is { } result)
            foreach (var (start, count, layer) in ranges)
            {
                if (layer is Layer.Grid or Layer.Axes) continue;
                for (int i = start; i < start + count; i++)
                {
                    if (!result.Finite[i]) continue;
                    double x = result.Points[i, 0], y = result.Points[i, 1], z = result.Points[i, 2];
                    if (Math.Abs(x) > 50 || Math.Abs(y) > 50 || Math.Abs(z) > 50) continue;   // near-infinite projective points
                    (minX, maxX) = (Math.Min(minX, x), Math.Max(maxX, x));
                    (minY, maxY) = (Math.Min(minY, y), Math.Max(maxY, y));
                    (minZ, maxZ) = (Math.Min(minZ, z), Math.Max(maxZ, z));
                }
            }
        camera = camera.Fit(minX, maxX, minY, maxY, minZ, maxZ, width, height);
    }

    private void Orbit(double dx, double dy)
    {
        camera = camera.Orbit(-dx * DegreesPerDip, dy * DegreesPerDip);
        QueueRender();
    }

    private void Pan(double dx, double dy)
    {
        viewMoved = true;
        camera = camera.Pan(dx, dy, Math.Max(1, surface.ActualHeight));
        QueueRender();
    }

    private void Zoom(Point anchor, double factor)
    {
        viewMoved = true;
        camera = camera.Dolly(factor);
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
#if DEBUG
        long started = Stopwatch.GetTimestamp();
#endif
        var clip = new PlotRect(0, 0, width, height).Inflate(Math.Max(width, height));
        originalGrid.Data = Geometry(world, worldFinite, worldWeights, Layer.Grid, clip, out _);
        originalAxes.Data = Geometry(world, worldFinite, worldWeights, Layer.Axes, clip, out _);
        originalCube.Data = Geometry(world, worldFinite, worldWeights, Layer.Cube, clip, out _);
        originalSolid.Data = Geometry(world, worldFinite, worldWeights, Layer.Face, clip, out _);
        transformedGrid.Data = Geometry(result.Points, result.Finite, result.Weights, Layer.Grid, clip, out _);
        transformedCube.Data = Geometry(result.Points, result.Finite, result.Weights, Layer.Cube, clip, out _);
        DrawFaces(result, clip);
        DrawBasis(result, Layer.BasisI, basisI, arrowI, labelI, clip);
        DrawBasis(result, Layer.BasisJ, basisJ, arrowJ, labelJ, clip);
        DrawBasis(result, Layer.BasisK, basisK, arrowK, labelK, clip);
        PlaceLabel(labelX, GridExtent + 0.4, 0, 0, width, height);
        PlaceLabel(labelY, 0, GridExtent + 0.4, 0, width, height);
        PlaceLabel(labelZ, 0, 0, GridExtent + 0.4, width, height);
#if DEBUG
        Debug.WriteLine($"Transform3DPlot.Render {Stopwatch.GetElapsedTime(started).TotalMilliseconds:F2} ms, {world.GetLength(0)} points, dense={dense}");
#endif
    }

    /// <param name="whole">True when the layer is a single unbroken, unclipped polyline (safe to fill).</param>
    private PathGeometry Geometry(double[,] points, bool[] finite, double[] weights, Layer layer, PlotRect clip, out bool whole)
    {
        var geometry = new PathGeometry();
        whole = true;
        foreach (var (start, count, kind) in ranges)
            if (kind == layer) AddRange(geometry, points, finite, weights, start, count, clip, fill: false, ref whole);
        return geometry;
    }

    private void AddRange(PathGeometry geometry, double[,] points, bool[] finite, double[] weights, int start, int count,
        PlotRect clip, bool fill, ref bool whole)
    {
        var lines = PlotGeometry.ProjectPolyline3D(points, finite, weights, start, count, camera,
            surface.ActualWidth, surface.ActualHeight, clip);
        if (lines.Count != 1 || lines[0].Length != count) whole = false;
        foreach (var line in lines)
        {
            var segment = new PolyLineSegment();
            for (int i = 1; i < line.Length; i++) segment.Points.Add(new Point(line[i].X, line[i].Y));
            var figure = new PathFigure { StartPoint = new Point(line[0].X, line[0].Y), IsClosed = false, IsFilled = fill };
            figure.Segments.Add(segment);
            geometry.Figures.Add(figure);
        }
    }

    /// <summary>
    /// The solid's faces, one Path each, drawn far to near by the depth of their centres (painter's algorithm).
    /// A face that passes through infinity or is cut by the near plane or the viewport keeps its edges but no fill.
    /// </summary>
    private void DrawFaces(TransformedPoints result, PlotRect clip)
    {
        var basis = camera.Basis();
        var order = new List<(double Depth, int Start, int Count)>();
        foreach (var (start, count, layer) in ranges)
        {
            if (layer != Layer.Face) continue;
            double depth = 0;
            int finite = 0;
            for (int i = start; i < start + count; i++)
            {
                if (!result.Finite[i]) continue;
                depth += basis.ToCamera(result.Points[i, 0], result.Points[i, 1], result.Points[i, 2]).Depth;
                finite++;
            }
            order.Add((finite > 0 ? depth / finite : double.MaxValue, start, count));
        }
        order.Sort((a, b) => b.Depth.CompareTo(a.Depth));
        var fill = PlotColors.Brush(PlotColors.For(this).ShapeFill);
        for (int f = 0; f < faces.Length; f++)
        {
            if (f >= order.Count)
            {
                faces[f].Data = null;
                continue;
            }
            var geometry = new PathGeometry();
            bool whole = true;
            AddRange(geometry, result.Points, result.Finite, result.Weights, order[f].Start, order[f].Count, clip, fill: true, ref whole);
            if (!whole)
                foreach (var figure in geometry.Figures) figure.IsFilled = false;
            faces[f].Data = geometry;
            faces[f].Fill = whole ? fill : null;
        }
    }

    private void DrawBasis(TransformedPoints result, Layer layer, Path stroke, Polygon arrow, TextBlock label, PlotRect clip)
    {
        stroke.Data = Geometry(result.Points, result.Finite, result.Weights, layer, clip, out bool whole);
        var (start, count, _) = ranges.First(range => range.Layer == layer);
        var visible = false;
        if (whole)
        {
            var basis = camera.Basis();
            var tip3 = basis.ToCamera(result.Points[start + count - 1, 0], result.Points[start + count - 1, 1], result.Points[start + count - 1, 2]);
            var before3 = basis.ToCamera(result.Points[start + count - 2, 0], result.Points[start + count - 2, 1], result.Points[start + count - 2, 2]);
            if (camera.Orthographic || (tip3.Depth >= camera.Near && before3.Depth >= camera.Near))
            {
                var tip = camera.ToScreen(tip3, surface.ActualWidth, surface.ActualHeight);
                var before = camera.ToScreen(before3, surface.ActualWidth, surface.ActualHeight);
                double dx = tip.X - before.X, dy = tip.Y - before.Y, length = Math.Sqrt(dx * dx + dy * dy);
                if (length > 1e-9 && clip.Contains(tip))
                {
                    visible = true;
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
            }
        }
        arrow.Visibility = label.Visibility = visible ? Visibility.Visible : Visibility.Collapsed;
    }

    /// <summary>Places an axis label at a world point, hidden behind the camera or outside the plot.</summary>
    private void PlaceLabel(TextBlock label, double x, double y, double z, double width, double height)
    {
        var p = camera.ToCamera(x, y, z);
        bool visible = camera.Orthographic || p.Depth >= camera.Near;
        if (visible)
        {
            var screen = camera.ToScreen(p, width, height);
            visible = screen.X >= 0 && screen.X <= width - 8 && screen.Y >= 0 && screen.Y <= height - 16;
            if (visible)
            {
                Canvas.SetLeft(label, screen.X - 4);
                Canvas.SetTop(label, screen.Y - 9);
            }
        }
        label.Visibility = visible ? Visibility.Visible : Visibility.Collapsed;
    }

    private void ApplyColors()
    {
        var colors = PlotColors.For(this);
        originalGrid.Stroke = PlotColors.Brush(colors.Grid);
        originalAxes.Stroke = PlotColors.Brush(colors.Axis);
        originalCube.Stroke = PlotColors.Brush(colors.Axis);
        originalSolid.Stroke = PlotColors.Brush(colors.Axis);
        transformedGrid.Stroke = PlotColors.Brush(colors.Transformed);
        transformedCube.Stroke = PlotColors.Brush(colors.Transformed);
        foreach (var face in faces) face.Stroke = PlotColors.Brush(colors.Shape);
        transformedGrid.Opacity = colors.HighContrast ? 1 : 0.7;
        basisI.Stroke = arrowI.Fill = PlotColors.Brush(colors.BasisI);
        basisJ.Stroke = arrowJ.Fill = PlotColors.Brush(colors.BasisJ);
        basisK.Stroke = arrowK.Fill = PlotColors.Brush(colors.BasisK);
        basisJ.StrokeDashArray = colors.HighContrast ? [3, 1.5] : [];   // i, j and k differ by more than colour
        basisK.StrokeDashArray = colors.HighContrast ? [.. PlotColors.BasisKDash] : [];
        foreach (var label in new[] { labelI, labelJ, labelK, labelX, labelY, labelZ }) label.Foreground = PlotColors.Brush(colors.Text);
        QueueRender();
    }
}
