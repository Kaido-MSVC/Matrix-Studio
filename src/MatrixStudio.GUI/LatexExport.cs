using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>A LaTeX text for the clipboard or a .tex file, with what the completion message should mention.</summary>
/// <param name="Shortened">The matrix was larger than the shown 20 × 10 and is written with \cdots / \vdots.</param>
/// <param name="LongEntries">A shown entry is long enough that the line may not fit the page width.</param>
public sealed record LatexText(string Text, bool Shortened, bool LongEntries);

/// <summary>
/// Glue between the GUI and Core's LatexFormat: picks the output, sets the options from the preferences and
/// measures the result for the completion message. The LaTeX itself comes from LatexFormat, except the sum of squares
/// in StandardForm (its coefficients do).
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

    /// <summary>The clipboard snippet for one result output.</summary>
    public static LatexText Snippet(ResultMatrix output, string operation, ArithmeticMode mode, LatexOptions options) =>
        Measure(LatexFormat.Output(output, operation, mode, options), output.Display, options);

    /// <summary>The .tex document for one result output.</summary>
    public static LatexText Document(ResultMatrix output, string operation, ArithmeticMode mode, LatexOptions options) =>
        Measure(LatexFormat.Document(output, operation, mode, options), output.Display, options);

    /// <summary>The snippet for outputs shown together (the eigenvalue table of jordan), one after another.</summary>
    public static LatexText Snippet(IReadOnlyList<ResultMatrix> outputs, string operation, ArithmeticMode mode, LatexOptions options)
    {
        var parts = outputs.Select(output => Snippet(output, operation, mode, options)).ToArray();
        return new(string.Join("\n", parts.Select(part => part.Text)), parts.Any(part => part.Shortened), parts.Any(part => part.LongEntries));
    }

    /// <summary>The .tex document for outputs shown together: the document of the first with a display for each other one.</summary>
    public static LatexText Document(IReadOnlyList<ResultMatrix> outputs, string operation, ArithmeticMode mode, LatexOptions options)
    {
        const string end = "\\end{document}";
        var first = Document(outputs[0], operation, mode, options);
        var rest = outputs.Skip(1).Select(output =>
        {
            // A snippet is a comment line and the body.
            string snippet = Snippet(output, operation, mode, options).Text.TrimEnd('\n');
            int line = snippet.IndexOf('\n');
            return $"{snippet[..line]}\n\\[\n{snippet[(line + 1)..]}\n\\]\n";
        });
        return first with { Text = first.Text.Replace(end, string.Concat(rest) + end) };
    }

    /// <summary>
    /// The standard form of quadratic-form from the cells of its output D, as a snippet: "q = 2 y_1^{2} + …". The
    /// coefficients are written by LatexFormat.
    /// </summary>
    public static LatexText StandardForm(ResultMatrix d, LatexOptions options)
    {
        var sum = new System.Text.StringBuilder();
        bool single = true;
        for (int i = 0; i < d.Cells.Length; i++)
        {
            string cell = d.Cells[i][0];
            if (cell == "0") continue;
            bool negative = cell.StartsWith('-');
            string magnitude = negative ? cell[1..] : cell;
            string sign = negative ? single ? "-" : " - " : single ? "" : " + ";
            string coefficient = magnitude == "1" ? "" : LatexFormat.Cell(magnitude, options.RepeatingDecimals) + " ";
            sum.Append(sign).Append(coefficient).Append($"y_{{{i + 1}}}^{{2}}");
            single = false;
        }
        string formula = single ? "0" : sum.ToString();
        return new($"% Matrix Studio: standard form of q(x) = x^T A x with x = Py\nq = {formula}\n", false, false);
    }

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
        // v0.9.0: the document of a result with a parameter breaks what is too wide.
        return new(latex, shortened, result.Parameters is null && LongestEntry(latex) > LongEntry);
    }

    /// <summary>Every case of a result with a parameter, each with its condition, as one snippet (v0.9.0).</summary>
    public static LatexText Cases(CalculationResult result, string operation, LatexOptions options)
    {
        string latex = LatexFormat.Result(result, operation, ArithmeticMode.Exact, options);
        return new(latex, false, LongestEntry(latex) > LongEntry);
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
