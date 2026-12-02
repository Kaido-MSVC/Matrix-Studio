using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

[TestClass]
public sealed class PlotGeometryTests
{
    [TestMethod]
    public void ViewMapsWorldToScreenWithYUpAndZoomsAboutAnchor()
    {
        var view = new PlotView(40, 200, 100);
        Assert.AreEqual(new PlotPoint(240, 20), view.ToScreen(1, 2));
        Assert.AreEqual(new PlotPoint(1, 2), view.ToWorld(240, 20));

        var zoomed = view.ZoomAt(240, 20, 2, 1, 1000);
        Assert.AreEqual(80, zoomed.Scale);
        Assert.AreEqual(new PlotPoint(240, 20), zoomed.ToScreen(1, 2));   // the point under the cursor stays put
        Assert.AreEqual(1000, view.ZoomAt(0, 0, 1e6, 1, 1000).Scale);     // clamped

        Assert.AreEqual(new PlotPoint(250, -10), view.Pan(10, -30).ToScreen(1, 2));

        var fit = PlotView.Fit(-1, 1, -1, 1, 400, 200, 0);
        Assert.AreEqual(100, fit.Scale);
        Assert.AreEqual(new PlotPoint(200, 100), fit.ToScreen(0, 0));
        Assert.AreEqual(new PlotPoint(300, 0), fit.ToScreen(1, 1));
    }

    [TestMethod]
    public void RunsSplitAtInfinityAndAtSignChangesOfW()
    {
        bool[] finite = [true, true, false, true, true, true, true];
        double[] weights = [1, 1, 0, 2, 0.5, -0.5, -1];
        var runs = PlotGeometry.Runs(finite, weights, 0, 7);
        CollectionAssert.AreEqual(new[] { (0, 2), (3, 2), (5, 2) }, runs.ToArray());
        // A run of a single point is not drawable.
        CollectionAssert.AreEqual(new[] { (4, 2) }, PlotGeometry.Runs([true, false, false, false, true, true], [1, 1, 1, 1, 1, 1], 0, 6).ToArray());
        Assert.IsEmpty(PlotGeometry.Runs([false, false], [0, 0], 0, 2));
    }

    [TestMethod]
    public void ClipKeepsVisiblePartAndRejectsOutside()
    {
        var rect = new PlotRect(0, 0, 100, 100);
        var a = new PlotPoint(-50, 50);
        var b = new PlotPoint(150, 50);
        Assert.IsTrue(PlotGeometry.Clip(ref a, ref b, rect));
        Assert.AreEqual(new PlotPoint(0, 50), a);
        Assert.AreEqual(new PlotPoint(100, 50), b);
        var c = new PlotPoint(-10, -10);
        var d = new PlotPoint(-5, 200);
        Assert.IsFalse(PlotGeometry.Clip(ref c, ref d, rect));
    }

    [TestMethod]
    public void ProjectiveLineIsSplitAndBounded()
    {
        // w = x + 1: the segment from x = 0 to x = −3 passes through infinity at x = −1.
        var projective = MatrixTransform.From2D(new double[,] { { 1, 0, 0 }, { 0, 1, 0 }, { 1, 0, 1 } });
        var samples = new List<PlotPoint>();
        PlotGeometry.Sample(samples, 0, 0.5, -3, 0.5, 30);
        var world = new double[samples.Count, 2];
        for (int i = 0; i < samples.Count; i++) (world[i, 0], world[i, 1]) = (samples[i].X, samples[i].Y);
        var result = MatrixTransform.Apply(projective, world);

        var view = new PlotView(50, 200, 200);
        var clip = new PlotRect(0, 0, 400, 400).Inflate(400);
        var lines = PlotGeometry.Project(result.Points, result.Finite, result.Weights, 0, samples.Count, view, clip);
        Assert.HasCount(2, lines);   // one piece on each side of the point at infinity
        foreach (var point in lines.SelectMany(line => line))
        {
            Assert.IsTrue(double.IsFinite(point.X) && double.IsFinite(point.Y));
            Assert.IsTrue(clip.Inflate(1e-9).Contains(point));
        }
        Assert.IsGreaterThan(0, result.InfiniteCount);   // the sample at x = −1 itself
    }

    [TestMethod]
    public void FormatsPresetCells()
    {
        Assert.AreEqual("0", PlotGeometry.FormatCell(Math.Cos(Math.PI / 2)));
        Assert.AreEqual("-1", PlotGeometry.FormatCell(-1.0000000000000002));
        Assert.AreEqual("0.707106781187", PlotGeometry.FormatCell(Math.Sqrt(0.5)));
    }
}
