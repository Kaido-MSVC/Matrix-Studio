namespace MatrixStudio.Gui;

/// <summary>
/// Decides when a result output is shown as a summary instead of the paged value grid.
/// </summary>
/// <remarks>
/// The paged grid only builds one 10 × 8 page, so its UI cost does not grow with the result
/// (measured 31–39 ms from 100 × 100 to 1000 × 1000). What grows is everything around it: copying
/// the output as TSV (156 ms and a 37 MB string at 1000 × 1000) and the fact that more than 100,000
/// values cannot usefully be read page by page. 100,000 cells is also the calculation-history budget,
/// so an output above it is the one that pushes older entries out of the history.
/// </remarks>
public static class ResultPresentation
{
    public const long LargeCellThreshold = 100_000;

    public static bool IsLarge(int rows, int columns) => (long)rows * columns > LargeCellThreshold;

    public static bool IsLarge(string[][] cells) => cells is { Length: > 0 } && cells[0] is { } first && IsLarge(cells.Length, first.Length);
}

/// <summary>Size, extremes and Frobenius norm of a result output, read from its full-precision cells.</summary>
public sealed record MatrixSummary(int Rows, int Columns, double? Minimum, double? Maximum, double? Frobenius, long NonNumeric)
{
    /// <param name="cells">Output cells: invariant decimals or exact fractions.</param>
    /// <param name="withNorm">False in exact mode, where a floating-point norm would misrepresent the result.</param>
    public static MatrixSummary From(string[][] cells, bool withNorm)
    {
        ArgumentNullException.ThrowIfNull(cells);
        int rows = cells.Length, columns = rows == 0 ? 0 : cells[0].Length;
        double min = double.PositiveInfinity, max = double.NegativeInfinity;
        // Scaled sum of squares (as in LAPACK's dnrm2), so large entries cannot overflow the norm.
        double scale = 0, sumOfSquares = 1;
        long numeric = 0, missing = 0;
        foreach (var row in cells)
            foreach (string cell in row)
            {
                double value = HeatmapData.Parse(cell);
                if (!double.IsFinite(value))
                {
                    missing++;
                    continue;
                }
                numeric++;
                if (value < min) min = value;
                if (value > max) max = value;
                if (!withNorm || value == 0) continue;
                double magnitude = Math.Abs(value);
                if (scale < magnitude)
                {
                    sumOfSquares = 1 + sumOfSquares * (scale / magnitude) * (scale / magnitude);
                    scale = magnitude;
                }
                else sumOfSquares += (magnitude / scale) * (magnitude / scale);
            }
        double? norm = !withNorm || numeric == 0 ? null : scale * Math.Sqrt(sumOfSquares);
        return numeric == 0
            ? new(rows, columns, null, null, norm, missing)
            : new(rows, columns, min, max, norm, missing);
    }
}
