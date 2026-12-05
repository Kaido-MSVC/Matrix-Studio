using System.Diagnostics;
using System.Globalization;
using System.Text;
using MatrixStudio.Core;
using Microsoft.UI.Xaml.Markup;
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
    private const double AxisLabelAt = 1.5;  // the x, y, z labels sit this far out on the original axes
    private const double ProjectiveFitLimit = 3;   // a projective image is fitted within ±3 of the origin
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
    private readonly List<(int Start, int Count, Layer Layer)> ranges = [], originalRanges = [];
    private double[,] original = new double[0, 3];
    private bool[] originalFinite = [];
    private double[] originalWeights = [];
    private readonly StringBuilder markup = new();
    private SolidColorBrush? faceFill;
    private double[,] world = new double[0, 3];
    private bool[] worldFinite = [];
    private bool[] worldCorners = [];   // see PlotGeometry.ProjectPolyline3D; original samples need no mask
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
#if DEBUG
            WriteRenderLog();
#endif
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

    /// <summary>
    /// World samples of every layer: densely sampled for a projective map (one Apply batch), and a sparse copy for
    /// the original scene, whose lines are straight in any case.
    /// </summary>
    private void BuildScene(PlotSolid shape, bool projective)
    {
        solid = shape;
        dense = projective;
        sceneBuilt = true;
        (world, worldCorners) = Sample(shape, projective ? DenseLineSamples : 1, projective ? DenseEdgeSamples : 1, ranges);
        (original, _) = Sample(shape, 1, 1, originalRanges);
        worldFinite = Enumerable.Repeat(true, world.GetLength(0)).ToArray();
        worldWeights = Enumerable.Repeat(1.0, world.GetLength(0)).ToArray();
        originalFinite = Enumerable.Repeat(true, original.GetLength(0)).ToArray();
        originalWeights = Enumerable.Repeat(1.0, original.GetLength(0)).ToArray();
    }

    /// <returns>The samples, and which of them are corners (ends of a straight edge) of the original scene.</returns>
    private static (double[,] Points, bool[] Corners) Sample(PlotSolid shape, int lineSamples, int edgeSamples,
        List<(int Start, int Count, Layer Layer)> ranges)
    {
        ranges.Clear();
        var points = new List<(double X, double Y, double Z)>();
        var corners = new List<bool>();
        void Edge((double, double, double) a, (double, double, double) b, int samples)
        {
            PlotGeometry.Sample3D(points, a, b, samples);
            for (int i = 0; i <= samples; i++) corners.Add(i == 0 || i == samples);
        }
        void Add(Layer layer, Action fill)
        {
            int start = points.Count;
            fill();
            ranges.Add((start, points.Count - start, layer));
        }
        void Segment(Layer layer, (double, double, double) a, (double, double, double) b, int samples) =>
            Add(layer, () => Edge(a, b, samples));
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
                    Edge(face[i], face[(i + 1) % face.Length], edgeSamples);
                    points.RemoveAt(points.Count - 1);   // the next edge starts at this vertex
                    corners.RemoveAt(corners.Count - 1);
                }
                points.Add(face[0]);
                corners.Add(true);
            });
        Segment(Layer.BasisI, (0, 0, 0), (1, 0, 0), edgeSamples);
        Segment(Layer.BasisJ, (0, 0, 0), (0, 1, 0), edgeSamples);
        Segment(Layer.BasisK, (0, 0, 0), (0, 0, 1), edgeSamples);
        var result = new double[points.Count, 3];
        for (int i = 0; i < points.Count; i++) (result[i, 0], result[i, 1], result[i, 2]) = points[i];
        return (result, [.. corners]);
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

    /// <summary>
    /// Fits the bounding box of the original and transformed unit cube, solid and basis vectors, plus the axis
    /// labels. The −5 … 5 grid is left out (it may run off the plot); of a projective image only finite points
    /// within ±ProjectiveFitLimit count.
    /// </summary>
    private void FitView()
    {
        double width = surface.ActualWidth, height = surface.ActualHeight;
        if (width <= 0 || height <= 0) return;
        // The original cube, solid and basis lie in [0, 1] × [0, 1.2] × [0, 1]; the labels sit at AxisLabelAt.
        double minX = 0, maxX = AxisLabelAt, minY = 0, maxY = AxisLabelAt, minZ = 0, maxZ = AxisLabelAt;
        if (transformed is { } result)
            foreach (var (start, count, layer) in ranges)
            {
                if (layer is Layer.Grid or Layer.Axes) continue;
                for (int i = start; i < start + count; i++)
                {
                    if (!result.Finite[i]) continue;
                    double x = result.Points[i, 0], y = result.Points[i, 1], z = result.Points[i, 2];
                    // Near the plane sent to infinity a projective image runs off towards infinity; fitting those
                    // points would shrink everything else to a dot, so a projective map fits only its part near the grid.
                    if (dense && (Math.Abs(x) > ProjectiveFitLimit || Math.Abs(y) > ProjectiveFitLimit || Math.Abs(z) > ProjectiveFitLimit)) continue;
                    (minX, maxX) = (Math.Min(minX, x), Math.Max(maxX, x));
                    (minY, maxY) = (Math.Min(minY, y), Math.Max(maxY, y));
                    (minZ, maxZ) = (Math.Min(minZ, z), Math.Max(maxZ, z));
                }
            }
        camera = camera.Fit(minX, maxX, minY, maxY, minZ, maxZ, width, height);
    }

    /// <summary>Fits the view to the content again on the next transform (a preset was applied), keeping the angles.</summary>
    public void FitOnNextTransform() => viewMoved = false;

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

    /// <summary>
    /// Draws once in the next frame. Orbiting can deliver input faster than the display refreshes; drawing from a
    /// DispatcherQueue callback then rendered several times per frame and stalled on the frame commit (about 25 ms
    /// every few frames in the v0.4.0 measurement), so the 3D plot renders from CompositionTarget.Rendering instead,
    /// subscribed only while a frame is pending.
    /// </summary>
    private void QueueRender()
    {
        if (renderQueued) return;
        renderQueued = true;
        CompositionTarget.Rendering += OnRendering;
    }

    private void OnRendering(object? sender, object args)
    {
        CompositionTarget.Rendering -= OnRendering;
        renderQueued = false;
        Render();
    }

    private void Render()
    {
        double width = surface.ActualWidth, height = surface.ActualHeight;
        if (transformed is not { } result || width <= 0 || height <= 0) return;
#if DEBUG
        long started = Stopwatch.GetTimestamp();
#endif
        var clip = new PlotRect(0, 0, width, height).Inflate(Math.Max(width, height));
        originalGrid.Data = Geometry(originalRanges, original, originalFinite, originalWeights, Layer.Grid, clip, out _);
        originalAxes.Data = Geometry(originalRanges, original, originalFinite, originalWeights, Layer.Axes, clip, out _);
        originalCube.Data = Geometry(originalRanges, original, originalFinite, originalWeights, Layer.Cube, clip, out _);
        originalSolid.Data = Geometry(originalRanges, original, originalFinite, originalWeights, Layer.Face, clip, out _);
        transformedGrid.Data = Geometry(ranges, result.Points, result.Finite, result.Weights, Layer.Grid, clip, out _);
        transformedCube.Data = Geometry(ranges, result.Points, result.Finite, result.Weights, Layer.Cube, clip, out _);
        DrawFaces(result, clip);
        DrawBasis(result, Layer.BasisI, basisI, arrowI, labelI, clip);
        DrawBasis(result, Layer.BasisJ, basisJ, arrowJ, labelJ, clip);
        DrawBasis(result, Layer.BasisK, basisK, arrowK, labelK, clip);
        PlaceLabel(labelX, AxisLabelAt, 0, 0, width, height);
        PlaceLabel(labelY, 0, AxisLabelAt, 0, width, height);
        PlaceLabel(labelZ, 0, 0, AxisLabelAt, width, height);
#if DEBUG
        // Debug builds only: the render time for the performance check (docs/VALIDATION.md). Kept in memory and
        // written once on Unloaded (WriteRenderLog), so no file I/O or string building happens inside a frame.
        if (renderLogCount < renderLog.Length)
            renderLog[renderLogCount++] = new RenderSample(started, Stopwatch.GetTimestamp() - started, convertTicks,
                world.GetLength(0), dense, GC.CollectionCount(0), GC.CollectionCount(2));
        convertTicks = 0;
#endif
    }

    /// <param name="whole">True when the layer is a single unbroken, unclipped polyline (safe to fill).</param>
    private Geometry? Geometry(List<(int Start, int Count, Layer Layer)> layers, double[,] points, bool[] finite, double[] weights, Layer layer, PlotRect clip, out bool whole)
    {
        markup.Clear();
        whole = true;
        foreach (var (start, count, kind) in layers)
            if (kind == layer) AddRange(points, finite, weights, start, count, clip, ref whole);
        return Markup();
    }

    /// <summary>Appends the projected polylines of one range to <see cref="markup"/> as path markup (M x,y L x,y …).</summary>
    private void AddRange(double[,] points, bool[] finite, double[] weights, int start, int count, PlotRect clip, ref bool whole)
    {
        // Only the transformed scene (dense for a projective map) skips samples between corners.
        var corners = ReferenceEquals(points, original) ? null : worldCorners;
        var lines = PlotGeometry.ProjectPolyline3D(points, finite, weights, start, count, camera,
            surface.ActualWidth, surface.ActualHeight, clip, corners);
        int kept = count;
        if (corners is not null)
        {
            kept = 0;
            for (int i = start; i < start + count; i++) if (corners[i]) kept++;
        }
        if (lines.Count != 1 || lines[0].Length != kept) whole = false;
        foreach (var line in lines)
        {
            markup.Append('M');
            for (int i = 0; i < line.Length; i++)
            {
                if (i == 1) markup.Append(" L");
                markup.Append(' ');
                AppendNumber(line[i].X);
                markup.Append(',');
                AppendNumber(line[i].Y);
            }
            markup.Append(' ');
        }
    }

    /// <summary>
    /// Appends a coordinate with 0.1 DIP resolution as fixed-point digits (faster than general number formatting;
    /// clipping keeps every coordinate within a few thousand DIPs).
    /// </summary>
    private void AppendNumber(double value)
    {
        long tenths = (long)Math.Round(value * 10);
        if (tenths < 0)
        {
            markup.Append('-');
            tenths = -tenths;
        }
        markup.Append(tenths / 10).Append('.').Append((char)('0' + tenths % 10));
    }

    /// <summary>
    /// Turns the markup into one Geometry with a single call. XamlBindingHelper.ConvertValue is the public API that
    /// XAML-compiled code uses to convert attribute strings (here, path markup as in Path.Data="M 0,0 L …"), so the
    /// geometry is parsed natively in one interop call. Building PathGeometry, PathFigure and PolyLineSegment
    /// objects point by point instead made each frame create hundreds of WinRT objects and thousands of interop
    /// calls; the resulting blocking full (Gen2) garbage collections cost 20–25 ms every few frames while orbiting.
    /// </summary>
    private Geometry? Markup()
    {
        if (markup.Length == 0) return null;
#if DEBUG
        long started = Stopwatch.GetTimestamp();
        var geometry = (Geometry)XamlBindingHelper.ConvertValue(typeof(Geometry), markup.ToString());
        convertTicks += Stopwatch.GetTimestamp() - started;
        return geometry;
#else
        return (Geometry)XamlBindingHelper.ConvertValue(typeof(Geometry), markup.ToString());
#endif
    }

#if DEBUG
    private long convertTicks;   // time spent in ConvertValue during one Render (Debug measurement only)

    private readonly record struct RenderSample(long Started, long RenderTicks, long ConvertTicks, int Points, bool Dense, int Gen0, int Gen2);

    private readonly RenderSample[] renderLog = new RenderSample[8192];   // preallocated; samples past the end are dropped
    private int renderLogCount;

    /// <summary>Writes the frames recorded while the page was shown to %TEMP%\MatrixStudio-render3d.csv (overwritten).</summary>
    private void WriteRenderLog()
    {
        if (renderLogCount == 0) return;
        var text = new StringBuilder();
        for (int i = 0; i < renderLogCount; i++)
        {
            var s = renderLog[i];
            text.Append(CultureInfo.InvariantCulture, $"{Stopwatch.GetElapsedTime(renderLog[0].Started, s.Started).TotalMilliseconds:F1},")
                .Append(CultureInfo.InvariantCulture, $"{Stopwatch.GetElapsedTime(0, s.RenderTicks).TotalMilliseconds:F3},{s.Points},{s.Dense},")
                .Append(CultureInfo.InvariantCulture, $"{Stopwatch.GetElapsedTime(0, s.ConvertTicks).TotalMilliseconds:F3},{s.Gen0},{s.Gen2}\n");
        }
        renderLogCount = 0;
        try { System.IO.File.WriteAllText(System.IO.Path.Combine(System.IO.Path.GetTempPath(), "MatrixStudio-render3d.csv"), text.ToString()); }
        catch (System.IO.IOException) { }
    }
#endif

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
        faceFill ??= PlotColors.Brush(PlotColors.For(this).ShapeFill);
        for (int f = 0; f < faces.Length; f++)
        {
            if (f >= order.Count)
            {
                faces[f].Data = null;
                continue;
            }
            markup.Clear();
            bool whole = true;
            AddRange(result.Points, result.Finite, result.Weights, order[f].Start, order[f].Count, clip, ref whole);
            faces[f].Data = Markup();
            var fill = whole ? faceFill : null;
            if (!ReferenceEquals(faces[f].Fill, fill)) faces[f].Fill = fill;
        }
    }

    private void DrawBasis(TransformedPoints result, Layer layer, Path stroke, Polygon arrow, TextBlock label, PlotRect clip)
    {
        stroke.Data = Geometry(ranges, result.Points, result.Finite, result.Weights, layer, clip, out bool whole);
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
        var faceStroke = PlotColors.Brush(colors.Shape);
        foreach (var face in faces)
        {
            face.Stroke = faceStroke;
            if (face.Fill is not null) face.Fill = null;   // set again by the next render with the new fill brush
        }
        faceFill = PlotColors.Brush(colors.ShapeFill);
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
