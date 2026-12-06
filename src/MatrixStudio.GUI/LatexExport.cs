using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>A LaTeX text for the clipboard or a .tex file, with what the completion message should mention.</summary>
/// <param name="Shortened">The matrix was larger than the shown 20 × 10 and is written with \cdots / \vdots.</param>
/// <param name="LongEntries">A shown entry is long enough that the line may not fit the page width.</param>
public sealed record LatexText(string Text, bool Shortened, bool LongEntries);

/// <summary>
/// Glue between the GUI and Core's LatexFormat: picks the output, sets the options from the preferences and
/// measures the result for the completion message. Every LaTeX string itself comes from LatexFormat.
/// </summary>
public static class LatexExport
{
    /// <summary>
    /// A shown entry longer than this (as LaTeX) gets the "may not fit the page width" note. Ten entries of 40
    /// characters already fill an A4 line; a 64 × 64 integer inverse has entries of about 120 to 300 characters,
    /// while 6- to 10-digit decimals and small fractions stay well below.
    /// </summary>
    public const int LongEntry = 40;

    /// <summary>The options the preferences ask for; repeating decimals only for exact results.</summary>
    public static LatexOptions Options(Preferences preferences, ArithmeticMode mode) => new()
    {
        Environment = preferences.LatexEnvironment == 1 ? LatexEnvironment.PMatrix : LatexEnvironment.BMatrix,
        RepeatingDecimals = mode == ArithmeticMode.Exact && preferences.ExactDisplay == 1
    };

    /// <summary>The selected output of a result (clamped like Ctrl+E), or null when there is nothing to copy.</summary>
    public static ResultMatrix? Selected(CalculationResult? result, int selected) =>
        result?.Outputs is { Length: > 0 } outputs ? outputs[Math.Clamp(selected, 0, outputs.Length - 1)] : null;

    /// <summary>The clipboard snippet for one result output.</summary>
    public static LatexText Snippet(ResultMatrix output, string operation, ArithmeticMode mode, LatexOptions options) =>
        Measure(LatexFormat.Output(output, operation, mode, options), output.Display, options);

    /// <summary>The .tex document for one result output.</summary>
    public static LatexText Document(ResultMatrix output, string operation, ArithmeticMode mode, LatexOptions options) =>
        Measure(LatexFormat.Document(output, operation, mode, options), output.Display, options);

    /// <summary>
    /// The clipboard snippet (or .tex document) for an input matrix. Its cells are evaluated first with
    /// MatrixFiles.ToNumericCells; any cell that fails throws (naming the cell) and nothing is produced.
    /// </summary>
    public static LatexText Input(string[][] cells, string operand, ArithmeticMode mode, LatexOptions options, bool document,
        CancellationToken token = default)
    {
        var numbers = MatrixFiles.ToNumericCells(cells, mode, operand, token);
        return document ? InputDocument(numbers, operand, mode, options) : Measure(LatexFormat.Input(numbers, operand, mode, options), numbers, options);
    }

    /// <summary>The .tex document for an input matrix whose cells are already numbers (MatrixFiles.ToNumericCells).</summary>
    public static LatexText InputDocument(string[][] numbers, string operand, ArithmeticMode mode, LatexOptions options) =>
        Measure(LatexFormat.Document(numbers, operand, mode, options), numbers, options);

    /// <summary>
    /// The .tex report of a calculation (inputs, steps, result, warnings). request must be the one that produced
    /// result. Shortened: an input or output over 256 cells was larger than the shown 20 × 10 (steps are always
    /// written in full).
    /// </summary>
    public static LatexText Report(CalculationRequest request, CalculationResult result, LatexOptions options,
        CancellationToken token = default)
    {
        string latex = LatexFormat.Report(request, result, options, token);
        bool Large(string[][]? cells) => cells is { Length: > 0 } && cells[0] is { } first && cells.Length * first.Length > 256
            && (cells.Length > options.MaxRows || first.Length > options.MaxColumns);
        bool shortened = Large(request.A) || Large(request.B) || result.Outputs.Any(output => Large(output.Display));
        return new(latex, shortened, LongestEntry(latex) > LongEntry);
    }

    private static LatexText Measure(string latex, string[][] cells, LatexOptions options)
    {
        bool shortened = cells.Length > options.MaxRows || cells.Length > 0 && cells[0].Length > options.MaxColumns;
        return new(latex, shortened, LongestEntry(latex) > LongEntry);
    }

    /// <summary>
    /// The longest entry in the LaTeX: the cells between " &amp; " inside matrix (and augmented array) environments,
    /// or the number of a scalar snippet. Read from LatexFormat's own output, so the GUI does not repeat its elision
    /// rules. A report's text lines ("Mode: exact") have a colon, which no number has, and are not entries.
    /// </summary>
    public static int LongestEntry(string latex)
    {
        int longest = 0;
        bool inside = false;
        foreach (string raw in latex.Split('\n'))
        {
            string line = raw.TrimEnd('\r');
            if (line.Contains("\\begin{", StringComparison.Ordinal)
                && (line.EndsWith("matrix}", StringComparison.Ordinal) || line.Contains("\\begin{array}", StringComparison.Ordinal))) { inside = true; continue; }
            if (line.StartsWith("\\end{", StringComparison.Ordinal)) { inside = false; continue; }
            if (inside)
            {
                if (line.EndsWith(" \\\\", StringComparison.Ordinal)) line = line[..^3];
                foreach (string entry in line.Split(" & ")) longest = Math.Max(longest, entry.Length);
            }
            else if (line.Length > 0 && !line.StartsWith('%') && !line.StartsWith('\\') && !line.Contains(':'))
                longest = Math.Max(longest, line.Length);   // a scalar
        }
        return longest;
    }
}
