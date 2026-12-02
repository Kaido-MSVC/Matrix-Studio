using System.Globalization;
using System.Numerics;

namespace MatrixStudio.Gui;

public enum HeatmapScaleKind { Linear = 0, SymLog = 1 }

/// <summary>An opaque sRGB color.</summary>
public readonly record struct HeatmapColor(byte R, byte G, byte B)
{
    /// <summary>Packed as the BGRA8 bytes WriteableBitmap expects (little-endian uint, alpha 255).</summary>
    public uint ToBgra() => 0xFF000000u | ((uint)R << 16) | ((uint)G << 8) | B;

    public static HeatmapColor FromHex(uint rgb) => new((byte)(rgb >> 16), (byte)(rgb >> 8), (byte)rgb);
}

/// <summary>Two poles and a neutral gray midpoint. Light mode uses dark poles, dark mode bright ones.</summary>
public sealed record HeatmapPalette(HeatmapColor Negative, HeatmapColor Neutral, HeatmapColor Positive, HeatmapColor Missing)
{
    public static HeatmapPalette Light { get; } = new(HeatmapColor.FromHex(0x1D5FAD), HeatmapColor.FromHex(0xEFEFEF),
        HeatmapColor.FromHex(0xB42A2B), HeatmapColor.FromHex(0x9A9A9A));

    public static HeatmapPalette Dark { get; } = new(HeatmapColor.FromHex(0x338CED), HeatmapColor.FromHex(0x383838),
        HeatmapColor.FromHex(0xEB6263), HeatmapColor.FromHex(0x707070));
}

/// <summary>
/// Symmetric diverging scale: value 0 maps to the neutral color, ±MaxAbs to the poles.
/// Normalize returns a position in [-1, 1]; Map turns it into a color.
/// </summary>
public sealed class HeatmapScale
{
    private const int Steps = 256;
    private readonly HeatmapColor[] negative = new HeatmapColor[Steps + 1];
    private readonly HeatmapColor[] positive = new HeatmapColor[Steps + 1];
    private readonly double logRange;

    public HeatmapScale(double maxAbs, HeatmapScaleKind kind, HeatmapPalette palette, double? threshold = null)
    {
        if (!double.IsFinite(maxAbs) || maxAbs < 0) throw new ArgumentOutOfRangeException(nameof(maxAbs));
        MaxAbs = maxAbs;
        Kind = kind;
        Palette = palette;
        Threshold = threshold is double t && double.IsFinite(t) && t > 0 ? t : Math.Max(maxAbs * 1e-3, double.Epsilon);
        logRange = Math.Log10(1 + MaxAbs / Threshold);
        for (int i = 0; i <= Steps; i++)
        {
            negative[i] = Mix(palette.Neutral, palette.Negative, (double)i / Steps);
            positive[i] = Mix(palette.Neutral, palette.Positive, (double)i / Steps);
        }
    }

    public double MaxAbs { get; }
    public HeatmapScaleKind Kind { get; }
    public HeatmapPalette Palette { get; }
    /// <summary>Symlog linear threshold: values within ±Threshold are mapped almost linearly.</summary>
    public double Threshold { get; }

    /// <summary>
    /// Builds a scale from the finite values of the data. The symlog threshold is the smallest
    /// non-zero magnitude, but at most twelve decades below the largest, so tiny outliers do not flatten the map.
    /// </summary>
    public static HeatmapScale ForData(double[,] values, HeatmapScaleKind kind, HeatmapPalette palette)
    {
        ArgumentNullException.ThrowIfNull(values);
        double max = 0, min = double.PositiveInfinity;
        foreach (double v in values)
        {
            if (!double.IsFinite(v) || v == 0) continue;
            double a = Math.Abs(v);
            if (a > max) max = a;
            if (a < min) min = a;
        }
        double? threshold = max > 0 ? Math.Max(min, max * 1e-12) : null;
        return new HeatmapScale(max, kind, palette, threshold);
    }

    /// <summary>Position in [-1, 1]; NaN stays NaN. An all-zero scale maps everything to 0.</summary>
    public double Normalize(double value)
    {
        if (double.IsNaN(value)) return double.NaN;
        if (double.IsPositiveInfinity(value)) return 1;
        if (double.IsNegativeInfinity(value)) return -1;
        if (value == 0 || MaxAbs == 0) return 0;
        double t = Kind == HeatmapScaleKind.Linear
            ? value / MaxAbs
            : Math.Sign(value) * Math.Log10(1 + Math.Abs(value) / Threshold) / logRange;
        return Math.Clamp(t, -1, 1);
    }

    /// <summary>Inverse of Normalize, for legend ticks.</summary>
    public double Denormalize(double position)
    {
        double t = Math.Clamp(position, -1, 1);
        if (t == 0 || MaxAbs == 0) return 0;
        return Kind == HeatmapScaleKind.Linear
            ? t * MaxAbs
            : Math.Sign(t) * Threshold * (Math.Pow(10, Math.Abs(t) * logRange) - 1);
    }

    public HeatmapColor ColorAt(double position)
    {
        if (double.IsNaN(position)) return Palette.Missing;
        int index = (int)Math.Round(Math.Abs(Math.Clamp(position, -1, 1)) * Steps);
        return position < 0 ? negative[index] : positive[index];
    }

    public HeatmapColor Map(double value) => ColorAt(Normalize(value));

    /// <summary>Fills one packed BGRA pixel per cell, row-major.</summary>
    public void MapAll(double[,] values, uint[] destination)
    {
        int rows = values.GetLength(0), columns = values.GetLength(1);
        if (destination.Length < rows * columns) throw new ArgumentException("Destination is too small.", nameof(destination));
        for (int r = 0; r < rows; r++)
            for (int c = 0; c < columns; c++)
                destination[r * columns + c] = Map(values[r, c]).ToBgra();
    }

    /// <summary>Interpolates in OKLab so both arms change lightness evenly.</summary>
    private static HeatmapColor Mix(HeatmapColor from, HeatmapColor to, double amount)
    {
        var a = ToOkLab(from);
        var b = ToOkLab(to);
        return FromOkLab(a + (b - a) * (float)amount);
    }

    private static float ToLinear(byte channel)
    {
        float c = channel / 255f;
        return c <= 0.04045f ? c / 12.92f : MathF.Pow((c + 0.055f) / 1.055f, 2.4f);
    }

    private static byte FromLinear(float c)
    {
        c = Math.Clamp(c, 0f, 1f);
        float s = c <= 0.0031308f ? c * 12.92f : 1.055f * MathF.Pow(c, 1 / 2.4f) - 0.055f;
        return (byte)Math.Round(Math.Clamp(s, 0f, 1f) * 255);
    }

    private static Vector3 ToOkLab(HeatmapColor color)
    {
        float r = ToLinear(color.R), g = ToLinear(color.G), b = ToLinear(color.B);
        float l = MathF.Cbrt(0.4122214708f * r + 0.5363325363f * g + 0.0514459929f * b);
        float m = MathF.Cbrt(0.2119034982f * r + 0.6806995451f * g + 0.1073969566f * b);
        float s = MathF.Cbrt(0.0883024619f * r + 0.2817188376f * g + 0.6299787005f * b);
        return new(0.2104542553f * l + 0.7936177850f * m - 0.0040720468f * s,
            1.9779984951f * l - 2.4285922050f * m + 0.4505937099f * s,
            0.0259040371f * l + 0.7827717662f * m - 0.8086757660f * s);
    }

    private static HeatmapColor FromOkLab(Vector3 lab)
    {
        float l = lab.X + 0.3963377774f * lab.Y + 0.2158037573f * lab.Z;
        float m = lab.X - 0.1055613458f * lab.Y - 0.0638541728f * lab.Z;
        float s = lab.X - 0.0894841775f * lab.Y - 1.2914855480f * lab.Z;
        l *= l * l; m *= m * m; s *= s * s;
        return new(FromLinear(4.0767416621f * l - 3.3077115913f * m + 0.2309699292f * s),
            FromLinear(-1.2684380046f * l + 2.6097574011f * m - 0.3413193965f * s),
            FromLinear(-0.0041960863f * l - 0.7034186147f * m + 1.7076147010f * s));
    }
}

/// <summary>Converts result-matrix text cells (invariant decimals or exact fractions) to doubles.</summary>
public static class HeatmapData
{
    public static double[,] FromCells(string[][] cells)
    {
        ArgumentNullException.ThrowIfNull(cells);
        if (cells.Length == 0 || cells[0] is not { Length: > 0 }) throw new ArgumentException("A non-empty matrix is required.");
        int rows = cells.Length, columns = cells[0].Length;
        var values = new double[rows, columns];
        for (int r = 0; r < rows; r++)
        {
            if (cells[r]?.Length != columns) throw new ArgumentException("Matrix rows must have the same length.");
            for (int c = 0; c < columns; c++) values[r, c] = Parse(cells[r][c]);
        }
        return values;
    }

    /// <summary>Parses "1.5", "-2/3" or a big fraction; unreadable text becomes NaN (drawn as missing).</summary>
    public static double Parse(string? text)
    {
        if (string.IsNullOrWhiteSpace(text)) return double.NaN;
        int slash = text.IndexOf('/');
        if (slash < 0)
            return double.TryParse(text, NumberStyles.Float, CultureInfo.InvariantCulture, out double v) ? v : double.NaN;
        if (!BigInteger.TryParse(text.AsSpan(0, slash), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, out var n) ||
            !BigInteger.TryParse(text.AsSpan(slash + 1), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, out var d) ||
            d.IsZero)
            return double.NaN;
        if (n.IsZero) return 0;
        double direct = (double)n / (double)d;
        if (double.IsFinite(direct) && direct != 0) return direct;
        // Numerator or denominator beyond double range: divide in log space.
        int sign = n.Sign * d.Sign;
        return sign * Math.Exp(BigInteger.Log(BigInteger.Abs(n)) - BigInteger.Log(BigInteger.Abs(d)));
    }
}
