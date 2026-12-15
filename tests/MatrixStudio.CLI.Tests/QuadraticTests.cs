using System.Diagnostics;
using MatrixStudio.Core;
using Microsoft.FSharp.Core;

namespace MatrixStudio.Cli.Tests;

/// <summary>v0.7.0 stages 2 to 5: quadratic-form, min-poly, jordan, power-formula, matrix-exp, and refusing operations without a floating-point mode.</summary>
[TestClass]
public sealed class QuadraticTests
{
    private static async Task<(int Code, string Output, string Error)> Run(params string[] args)
    {
        var start = new ProcessStartInfo(Path.Combine(AppContext.BaseDirectory, "matrixstudio-cli.exe"))
        {
            RedirectStandardInput = true, RedirectStandardOutput = true, RedirectStandardError = true,
            StandardErrorEncoding = System.Text.Encoding.UTF8, StandardOutputEncoding = System.Text.Encoding.UTF8
        };
        foreach (string arg in args) start.ArgumentList.Add(arg);
        using var process = Process.Start(start)!;
        process.StandardInput.Close();
        var output = process.StandardOutput.ReadToEndAsync();
        var error = process.StandardError.ReadToEndAsync();
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(60));
        try { await process.WaitForExitAsync(timeout.Token); }
        catch (OperationCanceledException) { process.Kill(); throw; }
        return (process.ExitCode, await output, await error);
    }

    /// <summary>
    /// The order of the check, with the rule passed in. The file does not exist: opening it (which the count and the
    /// estimate need) would give exit code 3.
    /// </summary>
    [TestMethod]
    public void ExactOnlyIsRefusedBeforeAnyFileIsOpened()
    {
        static int Code(bool supportsFloat, string mode) => Program.runWith(FuncConvert.FromFunc((string _) => supportsFloat), "determinant",
            new Dictionary<string, string> { ["--mode"] = mode, ["--a"] = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.csv") },
            CancellationToken.None);
        Assert.AreEqual(4, Code(false, "float"));
        Assert.AreEqual(3, Code(true, "float"));
        Assert.AreEqual(3, Code(false, "exact"));
    }

    /// <summary>min-poly in floating point is refused at once, for a file over every limit of v0.6.0 too.</summary>
    [TestMethod]
    public async Task MinPolyNeedsExactMode()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            const int Order = 2500;
            var large = Path.Combine(folder.FullName, "large.csv");
            string line = string.Join(",", Enumerable.Repeat("0", Order));
            File.WriteAllLines(large, Enumerable.Repeat(line, Order));
            string missing = Path.Combine(folder.FullName, "missing.csv");
            foreach (string[] args in new[] {
                new[] { "--a", large }, ["--mode", "float", "--a", large, "--max-dim", "2500"], ["--mode", "float", "--a", missing] })
            {
                var refused = await Run(["min-poly", .. args]);
                Assert.AreEqual(4, refused.Code, refused.Error);
                // Nothing else: no estimate, no question, no limit.
                Assert.AreEqual("This operation requires exact mode.", refused.Error.Trim());
                Assert.AreEqual("", refused.Output);
            }
            Assert.AreEqual(3, (await Run("min-poly", "--mode", "exact", "--a", missing)).Code);

            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "2,1\n0,2\n");
            var exact = await Run("min-poly", "--mode", "exact", "--a", a, "--steps");
            Assert.AreEqual(0, exact.Code, exact.Error);
            Assert.StartsWith("not-diagonalizable", exact.Output);
            Assert.Contains("m(λ) = λ^2 - 4λ + 4 = (λ - 2)^2", exact.Output);
            Assert.Contains("the exponent of f1 in m(λ) is 2", exact.Output);
            Assert.Contains("min-poly (--mode exact only)", (await Run("--help")).Output);
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task JordanNeedsExactMode()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "1/2,1/3\n0,1/2\n");
            var refused = await Run("jordan", "--mode", "float", "--a", a);
            Assert.AreEqual(4, refused.Code);
            Assert.AreEqual("This operation requires exact mode.", refused.Error.Trim());
            var exact = await Run("jordan", "--mode", "exact", "--a", a, "--integer-basis", "--steps");
            Assert.AreEqual(0, exact.Code, exact.Error);
            Assert.StartsWith("not-diagonalizable", exact.Output);
            Assert.Contains($"P{Environment.NewLine}1 0{Environment.NewLine}0 3{Environment.NewLine}", exact.Output);
            Assert.Contains("(the chain times 3 for integer entries)", exact.Output);
            var latex = await Run("jordan", "--mode", "exact", "--a", a, "--report", "--format", "latex");
            Assert.AreEqual(0, latex.Code, latex.Error);
            Assert.Contains("\\operatorname{blocks}", latex.Output);
            Assert.Contains("jordan (--mode exact only)", (await Run("--help")).Output);
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task MatrixFunctions()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "2,1\n0,2\n");
            var refused = await Run("power-formula", "--a", a);
            Assert.AreEqual(4, refused.Code);
            Assert.AreEqual("This operation requires exact mode.", refused.Error.Trim());
            var power = await Run("power-formula", "--mode", "exact", "--a", a);
            Assert.AreEqual(0, power.Code, power.Error);
            Assert.StartsWith($"A^k = 2^k G1 + C(k,1) 2^(k-1) N1{Environment.NewLine}", power.Output);
            // A formula is never a CSV matrix; the rational and the floating-point results are.
            Assert.AreEqual(4, (await Run("matrix-exp", "--mode", "exact", "--a", a, "--format", "csv")).Code);
            var approximate = await Run("matrix-exp", "--a", a, "--format", "csv", "--max-dim", "2000");
            Assert.AreEqual(0, approximate.Code, approximate.Error);
            Assert.Contains("Estimated: under 1 s", approximate.Error);
            Assert.StartsWith("7.38905609893", approximate.Output);
            File.WriteAllText(a, "0,2\n0,0\n");
            var nilpotent = await Run("matrix-exp", "--mode", "exact", "--a", a, "--format", "csv");
            Assert.AreEqual($"1,2{Environment.NewLine}0,1", nilpotent.Output.Trim());
            // No exact form: both refuse.
            File.WriteAllText(a, "0,0,2\n1,0,0\n0,1,0\n");
            var formula = await Run("power-formula", "--mode", "exact", "--a", a);
            Assert.AreEqual(4, formula.Code);
            Assert.Contains("Use power with a fixed exponent.", formula.Error);
            var exponential = await Run("matrix-exp", "--mode", "exact", "--a", a);
            Assert.AreEqual(4, exponential.Code);
            Assert.Contains("Use floating-point mode.", exponential.Error);
            Assert.Contains("power-formula (--mode exact only)", (await Run("--help")).Output);
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task QuadraticFormInBothModes()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "0,1\n1,0\n");
            var exact = await Run("quadratic-form", "--mode", "exact", "--a", a);
            Assert.AreEqual(0, exact.Code, exact.Error);
            Assert.Contains("indefinite", exact.Error);
            Assert.Contains("q = 2y_1^2 - (1/2)y_2^2, x = Py", exact.Output);
            var steps = await Run("quadratic-form", "--mode", "exact", "--a", a, "--steps");
            Assert.Contains("2. R1 ← R1 + R2, C1 ← C1 + C2", steps.Output);
            File.WriteAllText(a, "2,1\n0,2\n");
            var approximate = await Run("quadratic-form", "--a", a);
            Assert.AreEqual(0, approximate.Code, approximate.Error);
            Assert.Contains("positive-definite", approximate.Error);
            Assert.Contains("Warning: A is not symmetric; the quadratic form uses (A + Aᵀ)/2.", approximate.Error);
            // Several outputs: not one CSV matrix.
            Assert.AreEqual(4, (await Run("quadratic-form", "--a", a, "--format", "csv")).Code);
            Assert.Contains("quadratic-form", (await Run("--help")).Output);
        }
        finally { folder.Delete(true); }
    }
}
