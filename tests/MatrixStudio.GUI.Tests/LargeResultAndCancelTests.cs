using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

[TestClass]
public sealed class LargeResultTests
{
    [TestMethod]
    public void ThresholdCountsCells()
    {
        Assert.IsFalse(ResultPresentation.IsLarge(316, 316));      // 99,856 cells: paged grid
        Assert.IsFalse(ResultPresentation.IsLarge(1000, 100));     // exactly 100,000: still paged
        Assert.IsTrue(ResultPresentation.IsLarge(1000, 101));
        Assert.IsTrue(ResultPresentation.IsLarge(100_001, 1));     // a long vector counts too
        Assert.IsTrue(ResultPresentation.IsLarge(2000, 2000));     // no int overflow in the product
        Assert.IsFalse(ResultPresentation.IsLarge([]));
        Assert.IsFalse(ResultPresentation.IsLarge([["1", "2"]]));
    }

    [TestMethod]
    public void SummaryReadsDecimalsFractionsAndGaps()
    {
        var summary = MatrixSummary.From([["3", "-4"], ["1/2", "x"]], withNorm: true);
        Assert.AreEqual(2, summary.Rows);
        Assert.AreEqual(2, summary.Columns);
        Assert.AreEqual(-4, summary.Minimum);
        Assert.AreEqual(3, summary.Maximum);
        Assert.AreEqual(Math.Sqrt(9 + 16 + 0.25), summary.Frobenius!.Value, 1e-12);
        Assert.AreEqual(1, summary.NonNumeric);

        var exact = MatrixSummary.From([["1/3", "2/3"]], withNorm: false);
        Assert.IsNull(exact.Frobenius);
        Assert.AreEqual(2.0 / 3, exact.Maximum!.Value, 1e-15);

        var empty = MatrixSummary.From([["", "abc"]], withNorm: true);
        Assert.IsNull(empty.Minimum);
        Assert.IsNull(empty.Frobenius);
        Assert.AreEqual(2, empty.NonNumeric);
    }

    [TestMethod]
    public void NormDoesNotOverflow()
    {
        var summary = MatrixSummary.From([["1e300", "1e300"], ["0", "-1e300"]], withNorm: true);
        Assert.AreEqual(Math.Sqrt(3) * 1e300, summary.Frobenius!.Value, 1e286);
        Assert.AreEqual(0, MatrixSummary.From([["0", "0"]], withNorm: true).Frobenius);
    }
}

[TestClass]
public sealed class CancelTests
{
    [TestMethod]
    public async Task CancelEndsTheWaitAndDiscardsTheResult()
    {
        var model = new WorkspaceViewModel();
        const int n = 600;
        model.A.Resize(n, n);
        var cells = model.A.Cells;
        for (int r = 0; r < n; r++)
            for (int c = 0; c < n; c++) cells[r][c] = ((r * 31 + c * 17) % 23 - 11).ToString(System.Globalization.CultureInfo.InvariantCulture);
        var running = model.CalculateAsync(new CalculationRequest { Operation = "svd", A = cells });
        Assert.IsTrue(model.IsBusy);
        Assert.IsFalse(model.CanCalculate);
        await Task.Delay(200);   // let the uninterruptible SVD call start; a 600 × 600 SVD runs for well over a second
        var cancelled = System.Diagnostics.Stopwatch.StartNew();
        model.Cancel();
        await Assert.ThrowsAsync<OperationCanceledException>(() => running);
        Assert.IsLessThan(500L, cancelled.ElapsedMilliseconds, "The wait must end without waiting for the SVD.");

        Assert.IsFalse(model.IsBusy);
        Assert.IsTrue(model.IsFinishingCancelled);
        Assert.IsFalse(model.CanCalculate, "No second calculation while the cancelled one still runs.");
        await Assert.ThrowsAsync<InvalidOperationException>(() => model.CalculateAsync(new CalculationRequest { Operation = "add", A = [["1"]], B = [["1"]] }));
        await model.WhenIdleAsync();
        Assert.IsFalse(model.IsFinishingCancelled);
        Assert.IsTrue(model.CanCalculate);
        Assert.IsNull(model.Result);
        Assert.IsEmpty(model.History);
    }
}
