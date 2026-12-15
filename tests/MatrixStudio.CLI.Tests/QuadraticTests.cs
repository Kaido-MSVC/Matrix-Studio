using System.Diagnostics;
using MatrixStudio.Core;
using Microsoft.FSharp.Core;

namespace MatrixStudio.Cli.Tests;

/// <summary>v0.7.0 stage 2: quadratic-form, and refusing operations without a floating-point mode.</summary>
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
    /// No operation needs exact mode before stage 3, so the rule is passed in. The file does not exist: opening it
    /// (which the count and the estimate need) would give exit code 3.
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
