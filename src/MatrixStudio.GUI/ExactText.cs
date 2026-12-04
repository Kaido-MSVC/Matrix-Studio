using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>
/// How an exact result cell is shown: the fraction or its repeating decimal, per the "Exact results" setting, with
/// the other form in the ToolTip. Only "n/d" cells change; integers, floating-point values and text pass through, so
/// any result can go through here, whatever mode produced it. Copy, export and Use as A/B keep the cells themselves.
/// </summary>
internal static class ExactText
{
    /// <param name="Text">What the cell shows.</param>
    /// <param name="Detail">The other form ("= 2.(3)") or why there is none (too many digits); null if neither.</param>
    public readonly record struct Shown(string Text, string? Detail)
    {
        public string ToolTip => Detail is null ? Text : Text + Environment.NewLine + Detail;
    }

    public static Shown Cell(string value, bool repeating, LocalText text)
    {
        if (!value.Contains('/')) return new(value, null);
        string decimals = ExactFormat.ToRepeating(value, ExactFormat.DefaultMaxDigits);
        if (decimals == value)
            return new(value, text.Get($"More than {ExactFormat.DefaultMaxDigits} decimal digits; shown as a fraction.",
                $"小數超過 {ExactFormat.DefaultMaxDigits} 位，以分數顯示。", $"小数が {ExactFormat.DefaultMaxDigits} 桁を超えるため分数で表示します。"));
        return repeating ? new(decimals, "= " + value) : new(value, "= " + decimals);
    }
}
