using System.Globalization;
using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

/// <summary>
/// The workspaces in the folder "workspaces", each saved by the GUI of the released version in its name. Every later
/// version must open and calculate them. Add some from each release that has a new format version or operation;
/// never change or save over an existing one. Invoke-V090Smoke.ps1 opens the same files in the app.
/// </summary>
[TestClass]
public sealed class ReleasedWorkspaceTests
{
    private static string[] Files() =>
        [.. Directory.GetFiles(Path.Combine(AppContext.BaseDirectory, "workspaces"), "*.matrixstudio").Order(StringComparer.Ordinal)];

    private static CalculationResult Calculate(WorkspaceFile file)
    {
        var options = file.Options!;
        return MatrixEngine.Calculate(new CalculationRequest
        {
            Operation = file.Operation, Mode = file.Mode == "exact" ? ArithmeticMode.Exact : ArithmeticMode.Float, A = file.A, B = file.B,
            Scalar = options.Scalar, Exponent = int.Parse(options.Exponent, CultureInfo.InvariantCulture), ShowSteps = options.ShowSteps
        });
    }

    [TestMethod]
    public void EveryReleasedWorkspaceOpensAndCalculates()
    {
        var files = Files();
        Assert.IsGreaterThanOrEqualTo(22, files.Length);
        var versions = new SortedSet<int>();
        foreach (string path in files)
        {
            string name = Path.GetFileName(path);
            var file = WorkspaceViewModel.ReadWorkspace(path);
            versions.Add(file.Version);
            // Saved today, the same content gets the same number, so the older versions that could open it still can.
            var mode = file.Mode == "exact" ? ArithmeticMode.Exact : ArithmeticMode.Float;
            Assert.AreEqual(file.Version, WorkspaceViewModel.VersionFor(file.Operation, file.A, file.B, file.Options!.Scalar, mode), name);
            var result = Calculate(file);
            Assert.IsTrue(result.Outputs.Length > 0 || result.Cases is { Length: > 0 }, name);
        }
        CollectionAssert.AreEqual(new[] { 1, 2, 3, 4, 5, 6, 7 }, versions.ToArray());
    }

    [TestMethod]
    public void Version7KeepsItsMeaning()
    {
        WorkspaceFile Open(string name) => WorkspaceViewModel.ReadWorkspace(Files().Single(path => Path.GetFileName(path) == name + ".matrixstudio"));
        // (k − 1)²(k + 2): no inverse at 1 and −2.
        var inverse = Calculate(Open("v0.9.0-inverse-parametric-exact"));
        Assert.HasCount(3, inverse.Cases);
        // 4 − k²: positive definite between −2 and 2.
        var form = Calculate(Open("v0.9.0-quadratic-form-parametric-exact"));
        Assert.HasCount(5, form.Cases);
        var substitute = Calculate(Open("v0.9.0-substitute-exact"));
        Assert.AreEqual("-2,1/2;3,-4", string.Join(";", substitute.Outputs.Single().Cells.Select(row => string.Join(",", row))));
    }
}
