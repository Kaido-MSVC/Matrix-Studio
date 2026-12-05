using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

[TestClass]
public sealed class Plot3DTests
{
    private const double Tolerance = 1e-9;

    private static PlotCamera Front(bool orthographic = false) =>
        // Looking from +x at the origin, 10 away, with a 90° field of view: right is +y, up is +z.
        new(0, 0, 10, 0, 0, 0, 90, orthographic);

    [TestMethod]
    public void ClipNearKeepsCutsOrDropsSegments()
    {
        CameraPoint a = new(1, 2, 5), b = new(3, 4, 6);
        Assert.IsTrue(PlotGeometry.ClipNear(ref a, ref b, 0.1));
        Assert.AreEqual(new CameraPoint(1, 2, 5), a);
        Assert.AreEqual(new CameraPoint(3, 4, 6), b);

        // One end behind the plane: that end moves onto it, along the segment.
        a = new(0, 0, -1);
        b = new(4, 2, 3);
        Assert.IsTrue(PlotGeometry.ClipNear(ref a, ref b, 1));
        Assert.AreEqual(2, a.X, Tolerance);
        Assert.AreEqual(1, a.Y, Tolerance);
        Assert.AreEqual(1, a.Depth, Tolerance);
        Assert.AreEqual(new CameraPoint(4, 2, 3), b);

        a = new(0, 0, -1);
        b = new(4, 2, 0.5);
        Assert.IsFalse(PlotGeometry.ClipNear(ref a, ref b, 1));

        // Through the camera: cut where it crosses the near plane, so the projected end stays on its own side
        // instead of flipping across the view.
        a = new(1, 0, 2);
        b = new(-1, 0, -2);
        Assert.IsTrue(PlotGeometry.ClipNear(ref a, ref b, 0.1));
        Assert.AreEqual(0.1, b.Depth, Tolerance);
        Assert.AreEqual(0.05, b.X, Tolerance);
        var camera = Front();
        Assert.IsTrue(camera.ToScreen(b, 200, 200).X > 100);
    }

    [TestMethod]
    public void CameraOrbitsAboutTheTargetWithZUp()
    {
        var camera = Front();
        AssertPoint(new(1, 0, 10), camera.ToCamera(0, 1, 0));
        AssertPoint(new(0, 1, 10), camera.ToCamera(0, 0, 1));
        AssertPoint(new(0, 0, 9), camera.ToCamera(1, 0, 0));
        // A quarter turn puts the camera on +y: +x is now on the left.
        var turned = camera.Orbit(90, 0);
        AssertPoint(new(-1, 0, 10), turned.ToCamera(1, 0, 0));
        AssertPoint(new(0, 0, 9), turned.ToCamera(0, 1, 0));
        // Looking down from 30° above: the target stays at the centre, z still points up on screen.
        var raised = camera.Orbit(0, 30);
        AssertPoint(new(0, 0, 10), raised.ToCamera(0, 0, 0));
        Assert.IsTrue(raised.ToCamera(0, 0, 1).Y > 0);
        Assert.AreEqual(89, camera.Orbit(0, 500).Pitch);
        Assert.AreEqual(-89, camera.Orbit(0, -500).Pitch);
        Assert.AreEqual(-170, camera.Orbit(190, 0).Yaw, Tolerance);
        var top = camera.Orbit(0, 500).ToCamera(1, 1, 1);
        Assert.IsTrue(double.IsFinite(top.X + top.Y + top.Depth));
        Assert.AreEqual(-35, PlotCamera.Default().Yaw);
        Assert.AreEqual(25, PlotCamera.Default().Pitch);
        Assert.IsFalse(PlotCamera.Default().Orthographic);
    }

    [TestMethod]
    public void PerspectiveAndOrthographicScreens()
    {
        // 90° field of view, 200 DIPs high, 10 away: 10 DIPs per unit at the target.
        var perspective = Front();
        var orthographic = Front(true);
        Assert.AreEqual(10, perspective.PixelsPerUnit(200), Tolerance);
        AssertScreen(new(160, 80), perspective.ToScreen(new(1, 2, 10), 300, 200));
        AssertScreen(new(160, 80), orthographic.ToScreen(new(1, 2, 10), 300, 200));
        // Twice as close: perspective doubles, orthographic does not change.
        AssertScreen(new(170, 60), perspective.ToScreen(new(1, 2, 5), 300, 200));
        AssertScreen(new(160, 80), orthographic.ToScreen(new(1, 2, 5), 300, 200));
        Assert.AreEqual(5, perspective.Dolly(2).Distance, Tolerance);
        Assert.AreEqual(PlotCamera.MinDistance, perspective.Dolly(1e9).Distance);
        // Panning by 10 DIPs moves the scene one unit with the pointer.
        var panned = perspective.Pan(10, -10, 200);
        AssertScreen(new(160, 90), panned.ToScreen(panned.ToCamera(0, 0, 0), 300, 200));
    }

    [TestMethod]
    public void FitShowsTheWholeBoxInBothProjections()
    {
        foreach (bool orthographic in new[] { false, true })
            foreach (var (width, height) in new[] { (400.0, 300.0), (300.0, 500.0) })
            {
                var camera = PlotCamera.Default(orthographic).Fit(-1, 3, -2, 2, 0, 1, width, height);
                Assert.AreEqual(1, camera.TargetX, Tolerance);
                Assert.AreEqual(0, camera.TargetY, Tolerance);
                Assert.AreEqual(0.5, camera.TargetZ, Tolerance);
                foreach (double x in new[] { -1.0, 3 })
                    foreach (double y in new[] { -2.0, 2 })
                        foreach (double z in new[] { 0.0, 1 })
                        {
                            var p = camera.ToCamera(x, y, z);
                            Assert.IsTrue(p.Depth > camera.Near);
                            var s = camera.ToScreen(p, width, height);
                            Assert.IsTrue(s.X > 0 && s.X < width && s.Y > 0 && s.Y < height, $"{x},{y},{z} → {s}");
                        }
            }
        // Perspective needs to stand farther back than orthographic for the same box.
        Assert.IsTrue(Front().Fit(-1, 1, -1, 1, -1, 1, 200, 200).Distance > Front(true).Fit(-1, 1, -1, 1, -1, 1, 200, 200).Distance);
    }

    [TestMethod]
    public void SkippingSamplesBetweenCornersKeepsTheSamePieces()
    {
        // The same projective line as below, with only its two ends marked as corners: every piece keeps its ends
        // (the samples next to the break) and drops the samples in between, which lie on the same straight line.
        int count = 81;
        var world = new double[count, 3];
        for (int i = 0; i < count; i++) (world[i, 0], world[i, 1], world[i, 2]) = (1, 0, 1 - 6.0 * i / (count - 1));
        var result = MatrixTransform.Apply(MatrixTransform.Perspective3D(2), world);
        var corners = new bool[count];
        corners[0] = corners[count - 1] = true;
        var clip = new PlotRect(0, 0, 400, 300).Inflate(400);
        foreach (bool orthographic in new[] { true, false })
        {
            var camera = PlotCamera.Default(orthographic).Fit(-3, 3, -3, 3, -3, 3, 400, 300);
            var dense = PlotGeometry.ProjectPolyline3D(result.Points, result.Finite, result.Weights, 0, count, camera, 400, 300, clip);
            var sparse = PlotGeometry.ProjectPolyline3D(result.Points, result.Finite, result.Weights, 0, count, camera, 400, 300, clip, corners);
            Assert.HasCount(dense.Count, sparse);
            for (int k = 0; k < dense.Count; k++)
            {
                Assert.IsLessThan(dense[k].Length, sparse[k].Length + 1);
                Assert.AreEqual(dense[k][0].X, sparse[k][0].X, 1e-6);
                Assert.AreEqual(dense[k][0].Y, sparse[k][0].Y, 1e-6);
                Assert.AreEqual(dense[k][^1].X, sparse[k][^1].X, 1e-6);
                Assert.AreEqual(dense[k][^1].Y, sparse[k][^1].Y, 1e-6);
            }
        }
    }

    [TestMethod]
    public void ProjectiveLinesBreakWhereWChangesSign()
    {
        // w = 1 + z/2 changes sign at z = −2 on the line x = 1, y = 0, z from 1 to −5.
        int count = 81;
        var world = new double[count, 3];
        for (int i = 0; i < count; i++) (world[i, 0], world[i, 1], world[i, 2]) = (1, 0, 1 - 6.0 * i / (count - 1));
        var result = MatrixTransform.Apply(MatrixTransform.Perspective3D(2), world);
        var clip = new PlotRect(0, 0, 400, 300).Inflate(400);
        foreach (bool orthographic in new[] { true, false })
        {
            var camera = PlotCamera.Default(orthographic).Fit(-3, 3, -3, 3, -3, 3, 400, 300);
            var lines = PlotGeometry.ProjectPolyline3D(result.Points, result.Finite, result.Weights, 0, count, camera, 400, 300, clip);
            Assert.IsTrue(lines.Count >= 2, $"orthographic = {orthographic}: {lines.Count} pieces");
            foreach (var line in lines)
                foreach (var p in line)
                    Assert.IsTrue(double.IsFinite(p.X + p.Y) && clip.Contains(p));
        }
        // An affine image of the same line stays one piece of two points.
        var straight = new double[2, 3] { { 1, 0, 1 }, { 1, 0, -5 } };
        var affine = MatrixTransform.Apply(MatrixTransform.Translation3D(1, 2, 3), straight);
        var one = PlotGeometry.ProjectPolyline3D(affine.Points, affine.Finite, affine.Weights, 0, 2, PlotCamera.Default(), 400, 300, clip);
        Assert.HasCount(1, one);
        Assert.HasCount(2, one[0]);
    }

    [TestMethod]
    public void ALinePassingTheCameraIsCutAtTheNearPlane()
    {
        // The camera sits at (10, 0, 0); this line runs from in front of it to behind it.
        var camera = Front();
        var points = new double[2, 3] { { -10, 1, 0 }, { 20, 1, 0 } };
        var clip = new PlotRect(0, 0, 200, 200).Inflate(200);
        var lines = PlotGeometry.ProjectPolyline3D(points, [true, true], [1, 1], 0, 2, camera, 200, 200, clip);
        Assert.HasCount(1, lines);
        // Both ends are right of centre (y = 1 is on the right); nothing wraps to the left side.
        Assert.IsTrue(lines[0].All(p => p.X > 100));
        // Orthographic needs no near plane: the whole line projects to one vertical position.
        var flat = PlotGeometry.ProjectPolyline3D(points, [true, true], [1, 1], 0, 2, Front(true), 200, 200, clip);
        Assert.HasCount(1, flat);
        Assert.AreEqual(110, flat[0][0].X, Tolerance);
        Assert.AreEqual(110, flat[0][1].X, Tolerance);
    }

    private static void AssertPoint(CameraPoint expected, CameraPoint actual)
    {
        Assert.AreEqual(expected.X, actual.X, Tolerance, $"X of {actual}");
        Assert.AreEqual(expected.Y, actual.Y, Tolerance, $"Y of {actual}");
        Assert.AreEqual(expected.Depth, actual.Depth, Tolerance, $"Depth of {actual}");
    }

    private static void AssertScreen(PlotPoint expected, PlotPoint actual)
    {
        Assert.AreEqual(expected.X, actual.X, Tolerance, $"X of {actual}");
        Assert.AreEqual(expected.Y, actual.Y, Tolerance, $"Y of {actual}");
    }
}
