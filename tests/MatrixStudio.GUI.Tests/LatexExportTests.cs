using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

[TestClass]
public sealed class LatexExportTests
{
    [TestMethod]
    public void EnvironmentPreferenceIsSavedAndDefaultsToBrackets()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "preferences.json");
            WorkspaceViewModel.SavePreferences(path, new Preferences(LatexEnvironment: 1));
            Assert.AreEqual(1, WorkspaceViewModel.ReadPreferences(path).LatexEnvironment);
            // A v0.3.0 file has no LatexEnvironment.
            File.WriteAllText(path, """{"Theme":0,"Language":"zh","Precision":10,"X":0,"Y":0,"Width":1220,"Height":850,"ExactDisplay":1}""");
            var old = WorkspaceViewModel.ReadPreferences(path);
            Assert.AreEqual(0, old.LatexEnvironment);
            CollectionAssert.AreEqual(Preferences.MatrixFormats, old.ExportFormats(), "v0.3.0 files keep the usual order");
            Assert.AreEqual(1, old.ExactDisplay);
            Assert.AreEqual(LatexEnvironment.BMatrix, LatexExport.Options(old, ArithmeticMode.Exact).Environment);
        }
        finally { folder.Delete(true); }
        var pmatrix = LatexExport.Options(new Preferences(ExactDisplay: 1, LatexEnvironment: 1), ArithmeticMode.Exact);
        Assert.AreEqual(LatexEnvironment.PMatrix, pmatrix.Environment);
        Assert.IsTrue(pmatrix.RepeatingDecimals);
        // Repeating decimals follow "Exact results", and only for exact results.
        Assert.IsFalse(LatexExport.Options(new Preferences(ExactDisplay: 1), ArithmeticMode.Float).RepeatingDecimals);
        Assert.IsFalse(LatexExport.Options(new Preferences(), ArithmeticMode.Exact).RepeatingDecimals);
    }

    [TestMethod]
    public void TheLastExportTypeIsListedFirst()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "preferences.json");
            WorkspaceViewModel.SavePreferences(path, new Preferences(ExportFormat: "tex"));
            CollectionAssert.AreEqual(new[] { "tex", "csv", "tsv", "json", "txt" }, WorkspaceViewModel.ReadPreferences(path).ExportFormats());
        }
        finally { folder.Delete(true); }
        CollectionAssert.AreEqual(new[] { "json", "csv", "tsv", "txt", "tex" }, new Preferences(ExportFormat: "json").ExportFormats());
        CollectionAssert.AreEqual(Preferences.MatrixFormats, new Preferences(ExportFormat: "exe").ExportFormats());
        CollectionAssert.AreEqual(Preferences.MatrixFormats, new Preferences(ExportFormat: null!).ExportFormats());
        // Reports share the remembered type when it is a report type.
        CollectionAssert.AreEqual(new[] { "tex", "txt", "json" }, new Preferences(ExportFormat: "tex").ReportFormatsOrdered());
        CollectionAssert.AreEqual(new[] { "json", "txt", "tex" }, new Preferences(ExportFormat: "json").ReportFormatsOrdered());
        CollectionAssert.AreEqual(Preferences.ReportFormats, new Preferences(ExportFormat: "csv").ReportFormatsOrdered());
    }

    [TestMethod]
    public void TheReportIsMeasuredOnItsEntriesOnly()
    {
        // Text lines ("Relative residual: ...") are not entries; the [A | I] array cells are.
        var request = new CalculationRequest { Operation = "inverse", Mode = ArithmeticMode.Exact, A = [["2", "1"], ["1", "3"]], ShowSteps = true };
        var report = LatexExport.Report(request, MatrixEngine.Calculate(request), LatexExport.Options(new Preferences(), ArithmeticMode.Exact));
        Assert.IsFalse(report.Shortened || report.LongEntries);
        Assert.AreEqual(@"-\frac{1}{5}".Length, LatexExport.LongestEntry(report.Text));
        var solve = new CalculationRequest { Operation = "solve", A = [["1", "2"], ["3", "4"]], B = [["1"], ["2"]], ShowSteps = true };
        var floatReport = LatexExport.Report(solve, MatrixEngine.Calculate(solve), LatexExport.Options(new Preferences(), ArithmeticMode.Float));
        StringAssert.Contains(floatReport.Text, "Relative residual: $");
        Assert.IsFalse(floatReport.LongEntries);
    }

    [TestMethod]
    public void TheSelectedOutputIsCopied()
    {
        var lu = MatrixEngine.Calculate(new CalculationRequest { Operation = "lu", A = [["4", "1"], ["2", "3"]] });
        var options = LatexExport.Options(new Preferences(), ArithmeticMode.Float);
        var second = LatexExport.Selected(lu, 1)!;
        var snippet = LatexExport.Snippet(second, "lu", ArithmeticMode.Float, options);
        Assert.Contains("L = \\begin{bmatrix}", snippet.Text);
        Assert.DoesNotContain("P = ", snippet.Text);
        Assert.DoesNotContain("U = ", snippet.Text);
        Assert.IsFalse(snippet.Shortened);
        Assert.IsFalse(snippet.LongEntries);
        // Out of range is clamped as for Ctrl+E; no result or no outputs gives nothing to copy.
        Assert.AreSame(lu.Outputs[^1], LatexExport.Selected(lu, 9));
        Assert.IsNull(LatexExport.Selected(null, 0));
        // The .tex file holds only that output, as a complete document.
        var document = LatexExport.Document(second, "lu", ArithmeticMode.Float, options).Text;
        Assert.StartsWith("% Matrix Studio ", document);
        Assert.Contains("\\documentclass{article}", document);
        Assert.AreEqual(1, document.Split("\\[").Length - 1);
    }

    [TestMethod]
    public void LargeAndLongResultsAreReported()
    {
        // A 21 × 21 random integer inverse: shortened (one row and column over), with fractions of 20-odd digits.
        // Small on purpose: tests run in parallel, and a 64 × 64 one would starve the timing-based cancel test.
        var random = new Random(99);
        var a = new string[21][];
        for (int r = 0; r < 21; r++)
        {
            a[r] = new string[21];
            for (int c = 0; c < 21; c++) a[r][c] = random.Next(-9, 10).ToString();
        }
        var inverse = MatrixEngine.Calculate(new CalculationRequest { Operation = "inverse", Mode = ArithmeticMode.Exact, A = a });
        var snippet = LatexExport.Snippet(inverse.Outputs[0], "inverse", ArithmeticMode.Exact, new LatexOptions());
        Assert.IsTrue(snippet.Shortened);
        Assert.IsTrue(snippet.LongEntries);
        Assert.IsGreaterThan(LatexExport.LongEntry, LatexExport.LongestEntry(snippet.Text));
        // A small scalar is neither.
        var det = MatrixEngine.Calculate(new CalculationRequest { Operation = "determinant", A = [["2", "0"], ["0", "3"]] });
        var scalar = LatexExport.Snippet(det.Outputs[0], "determinant", ArithmeticMode.Float, new LatexOptions());
        Assert.IsFalse(scalar.Shortened || scalar.LongEntries);
        Assert.AreEqual(1, LatexExport.LongestEntry(scalar.Text));
    }

    [TestMethod]
    public void AnInputWithABadCellIsNotCopied()
    {
        string[][] cells = [["1", "2pi"], ["1/0", "4"]];
        var error = Assert.ThrowsExactly<ArgumentException>(() =>
            LatexExport.Input(cells, "B", ArithmeticMode.Float, new LatexOptions(), false));
        var detail = (ExpressionException)error.InnerException!;
        Assert.AreEqual("B", detail.Operand);
        Assert.AreEqual(2, detail.Row);
        Assert.AreEqual(1, detail.Column);
        Assert.StartsWith("B[2,1]: ", error.Message);
        // Without the bad cell the expressions become numbers first.
        cells[1][0] = "1/4";
        var copied = LatexExport.Input(cells, "B", ArithmeticMode.Float, new LatexOptions(), false).Text;
        Assert.Contains("B = \\begin{bmatrix}", copied);
        Assert.Contains("6.28318530717958", copied);
        Assert.Contains("\n\\frac{1}{4} & 4\n", copied, copied);   // a plain fraction stays as typed
        Assert.Contains("\\end{document}", LatexExport.Input(cells, "B", ArithmeticMode.Float, new LatexOptions(), true).Text);
    }
}
