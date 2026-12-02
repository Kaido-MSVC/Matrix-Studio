using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

[TestClass]
public sealed class StatisticsTests
{
    [TestMethod]
    public async Task CalculationRecordsStatistics()
    {
        var model = new WorkspaceViewModel();
        var request = new CalculationRequest { Operation = "solve", A = model.A.Cells, B = model.B.Cells, Precision = 6 };
        await model.CalculateAsync(request);
        var statistics = model.Statistics!;
        Assert.AreSame(statistics, model.History[0].Statistics);
        Assert.IsGreaterThanOrEqualTo(TimeSpan.Zero, statistics.Elapsed);
        CollectionAssert.AreEqual(new[] { new InputSize("A", 2, 2), new InputSize("B", 2, 2) }, statistics.Inputs.ToArray());
        Assert.AreEqual(ArithmeticMode.Float, statistics.Mode);
        Assert.IsTrue(statistics.RelativeResidual.HasValue);

        var lines = statistics.Describe(new LocalText("zh"));
        Assert.AreEqual("耗時", lines[0].Label);
        Assert.AreEqual("A 2 × 2, B 2 × 2", lines[1].Value);
        Assert.AreEqual("浮點數", lines[2].Value);
        Assert.AreEqual("6 位有效數字", lines[3].Value);
        Assert.AreEqual("相對殘差", lines[4].Label);
        Assert.AreEqual("無", lines[5].Value);
    }

    [TestMethod]
    public void DescribesGeneratorsExactModeAndWarnings()
    {
        var request = new CalculationRequest { Operation = "zeros", Rows = 3, Columns = 4 };
        var result = MatrixEngine.Calculate(request);
        request.Mode = ArithmeticMode.Exact;   // generators are float-only; only the description is under test
        var statistics = CalculationStatistics.From(request, result, TimeSpan.FromMilliseconds(1500));
        var english = statistics.Describe(new LocalText("en"));
        Assert.AreEqual("1.50 s", english[0].Value);
        Assert.AreEqual("Generated 3 × 4", english[1].Value);
        Assert.AreEqual("Exact fractions", english[2].Value);
        Assert.AreEqual("Not rounded", english[3].Value);
        Assert.IsFalse(english.Any(line => line.Label == "Relative residual"));

        var warned = statistics with { Warnings = ["one", "two"] };
        Assert.AreEqual("2 件（下記参照）", warned.Describe(new LocalText("ja"))[^1].Value);
        Assert.AreEqual("0.250 ms", CalculationStatistics.FormatElapsed(TimeSpan.FromMicroseconds(250)));
        Assert.AreEqual("12.3 ms", CalculationStatistics.FormatElapsed(TimeSpan.FromMilliseconds(12.3)));
    }
}

[TestClass]
public sealed class HeatmapScaleTests
{
    private static readonly HeatmapPalette palette = HeatmapPalette.Light;

    [TestMethod]
    public void LinearScaleIsSymmetricAroundNeutralZero()
    {
        var scale = HeatmapScale.ForData(new double[,] { { -2, 0 }, { 1, 4 } }, HeatmapScaleKind.Linear, palette);
        Assert.AreEqual(4, scale.MaxAbs);
        Assert.AreEqual(0, scale.Normalize(0));
        Assert.AreEqual(1, scale.Normalize(4));
        Assert.AreEqual(-0.5, scale.Normalize(-2));
        Assert.AreEqual(palette.Neutral, scale.Map(0));
        Assert.AreEqual(palette.Positive, scale.Map(4));
        Assert.AreEqual(palette.Negative, scale.Map(-4));
        // Equal magnitudes are equally far from neutral on both arms.
        Assert.AreEqual(-scale.Normalize(3), scale.Normalize(-3));
        Assert.AreEqual(2, scale.Denormalize(0.5), 1e-12);
        Assert.AreEqual(0xFFEFEFEFu, palette.Neutral.ToBgra());
    }

    [TestMethod]
    public void AllZeroMatrixIsNeutral()
    {
        var values = new double[3, 3];
        var scale = HeatmapScale.ForData(values, HeatmapScaleKind.SymLog, palette);
        Assert.AreEqual(0, scale.MaxAbs);
        var pixels = new uint[9];
        scale.MapAll(values, pixels);
        Assert.IsTrue(pixels.All(pixel => pixel == palette.Neutral.ToBgra()));
        Assert.AreEqual(0, scale.Denormalize(1));
    }

    [TestMethod]
    public void SymLogKeepsSmallValuesVisibleBesideExtremes()
    {
        var values = new double[,] { { 1e12, 1 }, { -1, double.NaN } };
        var linear = HeatmapScale.ForData(values, HeatmapScaleKind.Linear, palette);
        var symlog = HeatmapScale.ForData(values, HeatmapScaleKind.SymLog, palette);
        Assert.AreEqual(palette.Neutral, linear.Map(1));          // swamped by the extreme
        Assert.AreNotEqual(palette.Neutral, symlog.Map(1));       // still distinguishable
        Assert.AreEqual(1, symlog.Normalize(1e12), 1e-12);
        Assert.AreEqual(-symlog.Normalize(1), symlog.Normalize(-1), 1e-12);
        Assert.IsGreaterThan(symlog.Normalize(10), symlog.Normalize(100));
        Assert.AreEqual(1e6, symlog.Denormalize(symlog.Normalize(1e6)), 1e-3);
        Assert.AreEqual(palette.Missing, symlog.Map(double.NaN));
        Assert.AreEqual(1, linear.Normalize(double.PositiveInfinity));
    }

    [TestMethod]
    public void ParsesDecimalAndFractionCells()
    {
        var values = HeatmapData.FromCells([["1.5", "-2/3"], ["0", "x"]]);
        Assert.AreEqual(1.5, values[0, 0]);
        Assert.AreEqual(-2.0 / 3, values[0, 1], 1e-15);
        Assert.IsTrue(double.IsNaN(values[1, 1]));
        string huge = "1" + new string('0', 400);
        Assert.AreEqual(10, HeatmapData.Parse($"{huge}0/{huge}"), 1e-9);
        Assert.ThrowsExactly<ArgumentException>(() => HeatmapData.FromCells([["1", "2"], ["3"]]));
    }
}
