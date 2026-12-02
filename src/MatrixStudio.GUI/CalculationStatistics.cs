using System.Globalization;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>Size of one input matrix; an empty name marks a generated matrix.</summary>
public readonly record struct InputSize(string Name, int Rows, int Columns);

/// <summary>What the result area reports about one Core calculation.</summary>
public sealed record CalculationStatistics(TimeSpan Elapsed, IReadOnlyList<InputSize> Inputs, ArithmeticMode Mode,
    int Precision, double? RelativeResidual, IReadOnlyList<string> Warnings)
{
    public static CalculationStatistics From(CalculationRequest request, CalculationResult result, TimeSpan elapsed)
    {
        var inputs = new List<InputSize>();
        if (request.A is { Length: > 0 } a && a[0] is { } firstA) inputs.Add(new("A", a.Length, firstA.Length));
        if (request.B is { Length: > 0 } b && b[0] is { } firstB) inputs.Add(new("B", b.Length, firstB.Length));
        if (inputs.Count == 0) inputs.Add(new("", request.Rows, request.Columns));
        return new(elapsed, inputs, request.Mode, request.Precision,
            result.RelativeResidual.HasValue ? result.RelativeResidual.Value : null, result.Warnings.ToArray());
    }

    public static string FormatElapsed(TimeSpan elapsed)
    {
        double ms = elapsed.TotalMilliseconds;
        return ms switch
        {
            < 1 => ms.ToString("0.000", CultureInfo.InvariantCulture) + " ms",
            < 1000 => ms.ToString("0.0", CultureInfo.InvariantCulture) + " ms",
            _ => elapsed.TotalSeconds.ToString("0.00", CultureInfo.InvariantCulture) + " s"
        };
    }

    /// <summary>Label/value pairs in display order. The warning messages themselves are shown as InfoBars.</summary>
    internal IReadOnlyList<(string Label, string Value)> Describe(LocalText text)
    {
        string inputs = string.Join(", ", Inputs.Select(item =>
            $"{(item.Name.Length == 0 ? text.Get("Generated", "產生", "生成") : item.Name)} {item.Rows} × {item.Columns}"));
        var lines = new List<(string, string)>
        {
            (text.Get("Time", "耗時", "所要時間"), FormatElapsed(Elapsed)),
            (text.Get("Input", "輸入尺寸", "入力サイズ"), inputs),
            (text.Get("Mode", "運算模式", "計算モード"), Mode == ArithmeticMode.Exact
                ? text.Get("Exact fractions", "精確分數", "厳密な分数")
                : text.Get("Floating point", "浮點數", "浮動小数点")),
            (text.Get("Display precision", "顯示精度", "表示精度"), Mode == ArithmeticMode.Exact
                ? text.Get("Not rounded", "不捨入", "丸めなし")
                : text.Get($"{Precision} significant digits", $"{Precision} 位有效數字", $"有効数字 {Precision} 桁"))
        };
        if (RelativeResidual is double residual)
            lines.Add((text.Get("Relative residual", "相對殘差", "相対残差"), residual.ToString("G4", CultureInfo.InvariantCulture)));
        lines.Add((text.Get("Warnings", "警告", "警告"), Warnings.Count == 0
            ? text.Get("None", "無", "なし")
            : text.Get($"{Warnings.Count} (see below)", $"{Warnings.Count} 則（見下方）", $"{Warnings.Count} 件（下記参照）")));
        return lines;
    }
}
