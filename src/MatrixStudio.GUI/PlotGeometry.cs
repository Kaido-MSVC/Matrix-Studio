using System.Globalization;

namespace MatrixStudio.Gui;

public readonly record struct PlotPoint(double X, double Y);

/// <summary>Axis-aligned rectangle in screen DIPs.</summary>
public readonly record struct PlotRect(double Left, double Top, double Right, double Bottom)
{
    public PlotRect Inflate(double margin) => new(Left - margin, Top - margin, Right + margin, Bottom + margin);
    public bool Contains(PlotPoint p) => p.X >= Left && p.X <= Right && p.Y >= Top && p.Y <= Bottom;
}

/// <summary>
/// World ↔ screen mapping with the y-axis pointing up: screen = origin + (x, −y) · scale.
/// Scale is DIPs per world unit; the origin is where world (0, 0) appears on screen.
/// </summary>
public readonly record struct PlotView(double Scale, double OriginX, double OriginY)
{
    public PlotPoint ToScreen(double x, double y) => new(OriginX + x * Scale, OriginY - y * Scale);

    public PlotPoint ToWorld(double screenX, double screenY) => new((screenX - OriginX) / Scale, (OriginY - screenY) / Scale);

    public PlotView Pan(double dx, double dy) => this with { OriginX = OriginX + dx, OriginY = OriginY + dy };

    /// <summary>Zooms by factor, clamped to [min, max], keeping the world point under the anchor still.</summary>
    public PlotView ZoomAt(double anchorX, double anchorY, double factor, double min, double max)
    {
        double next = Math.Clamp(Scale * factor, min, max);
        double ratio = next / Scale;
        return new(next, anchorX - (anchorX - OriginX) * ratio, anchorY - (anchorY - OriginY) * ratio);
    }

    /// <summary>Fits the world box into a width × height viewport with the given padding (DIPs), centred.</summary>
    public static PlotView Fit(double minX, double maxX, double minY, double maxY, double width, double height, double padding)
    {
        double spanX = Math.Max(maxX - minX, 1e-9), spanY = Math.Max(maxY - minY, 1e-9);
        double scale = Math.Max(1e-9, Math.Min((width - 2 * padding) / spanX, (height - 2 * padding) / spanY));
        double centerX = (minX + maxX) / 2, centerY = (minY + maxY) / 2;
        return new(scale, width / 2 - centerX * scale, height / 2 + centerY * scale);
    }
}

public static class PlotGeometry
{
    /// <summary>
    /// Splits samples [start, start + count) of one polyline into drawable runs (start index, length ≥ 2).
    /// A run ends at a point that maps to infinity, or where w changes sign between neighbours:
    /// a projective map sends such a segment through infinity, so joining its end points would draw
    /// a false straight line across the plot.
    /// </summary>
    public static List<(int Start, int Length)> Runs(bool[] finite, double[] weights, int start, int count)
    {
        var runs = new List<(int, int)>();
        int runStart = -1;
        for (int i = start; i < start + count; i++)
        {
            bool breakBefore = runStart >= 0 && (!finite[i] || Math.Sign(weights[i]) != Math.Sign(weights[i - 1]));
            if (breakBefore)
            {
                if (i - runStart >= 2) runs.Add((runStart, i - runStart));
                runStart = -1;
            }
            if (runStart < 0 && finite[i]) runStart = i;
        }
        if (runStart >= 0 && start + count - runStart >= 2) runs.Add((runStart, start + count - runStart));
        return runs;
    }

    /// <summary>Liang–Barsky clip of segment a–b to the rectangle. Returns false when nothing is visible.</summary>
    public static bool Clip(ref PlotPoint a, ref PlotPoint b, PlotRect rect)
    {
        double dx = b.X - a.X, dy = b.Y - a.Y, t0 = 0, t1 = 1;
        ReadOnlySpan<double> p = [-dx, dx, -dy, dy];
        ReadOnlySpan<double> q = [a.X - rect.Left, rect.Right - a.X, a.Y - rect.Top, rect.Bottom - a.Y];
        for (int i = 0; i < 4; i++)
        {
            if (p[i] == 0)
            {
                if (q[i] < 0) return false;
                continue;
            }
            double t = q[i] / p[i];
            if (p[i] < 0) { if (t > t1) return false; if (t > t0) t0 = t; }
            else { if (t < t0) return false; if (t < t1) t1 = t; }
        }
        var start = new PlotPoint(a.X + t0 * dx, a.Y + t0 * dy);
        var end = new PlotPoint(a.X + t1 * dx, a.Y + t1 * dy);
        a = start;
        b = end;
        return true;
    }

    /// <summary>
    /// Projects samples [start, start + count) of transformed points to screen polylines, split at infinity
    /// and clipped to the rectangle, so every returned coordinate is finite and bounded.
    /// </summary>
    public static List<PlotPoint[]> Project(double[,] points, bool[] finite, double[] weights, int start, int count,
        PlotView view, PlotRect clip)
    {
        var result = new List<PlotPoint[]>();
        foreach (var (runStart, length) in Runs(finite, weights, start, count))
        {
            var current = new List<PlotPoint>();
            for (int i = runStart; i < runStart + length - 1; i++)
            {
                var a0 = view.ToScreen(points[i, 0], points[i, 1]);
                var b0 = view.ToScreen(points[i + 1, 0], points[i + 1, 1]);
                var (a, b) = (a0, b0);
                if (!double.IsFinite(a.X + a.Y + b.X + b.Y) || !Clip(ref a, ref b, clip))
                {
                    Flush(result, current);
                    continue;
                }
                // Continue the polyline only when this segment starts where the previous one ended unclipped.
                if (current.Count == 0 || a != a0) { Flush(result, current); current.Add(a); }
                current.Add(b);
                if (b != b0) Flush(result, current);
            }
            Flush(result, current);
        }
        return result;
    }

    private static void Flush(List<PlotPoint[]> result, List<PlotPoint> current)
    {
        if (current.Count >= 2) result.Add([.. current]);
        current.Clear();
    }

    /// <summary>Appends a straight segment from (x0, y0) to (x1, y1) as samples + 1 evenly spaced points.</summary>
    public static void Sample(List<PlotPoint> target, double x0, double y0, double x1, double y1, int samples)
    {
        for (int i = 0; i <= samples; i++)
        {
            double t = (double)i / samples;
            target.Add(new(x0 + (x1 - x0) * t, y0 + (y1 - y0) * t));
        }
    }

    /// <summary>Formats a preset entry for the editor: round-off below 1e-12 becomes 0, others use 12 significant digits.</summary>
    public static string FormatCell(double value) =>
        Math.Abs(value) < 1e-12 ? "0" : Math.Round(value, 12).ToString("G12", CultureInfo.InvariantCulture);
}
