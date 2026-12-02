using System.Diagnostics;
using System.Text.Json;

namespace MatrixStudio.Cli.Tests;

[TestClass]
public sealed class CliTests
{
    private static async Task<(int Code, string Output, string Error)> Run(params string[] args)
    {
        string app = Path.Combine(AppContext.BaseDirectory, "matrixstudio-cli.exe");
        var start = new ProcessStartInfo(app) { RedirectStandardOutput = true, RedirectStandardError = true };
        foreach (string arg in args) start.ArgumentList.Add(arg);
        using var process = Process.Start(start)!;
        var output = process.StandardOutput.ReadToEndAsync();
        var error = process.StandardError.ReadToEndAsync();
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(20));
        try { await process.WaitForExitAsync(timeout.Token); }
        catch (OperationCanceledException) { process.Kill(); throw; }
        return (process.ExitCode, await output, await error);
    }

    [TestMethod]
    public async Task HelpVersionAndExitCodes()
    {
        Assert.Contains("multiply", (await Run("--help")).Output);
        Assert.Contains("v0.1.0", (await Run("--version")).Output);
        Assert.AreEqual(2, (await Run("imaginary-operation")).Code);
        Assert.AreEqual(2, (await Run("add")).Code);
        Assert.AreEqual(3, (await Run("rank", "--input", Path.Combine(Path.GetTempPath(), Guid.NewGuid() + ".csv"))).Code);
    }

    [TestMethod]
    public async Task ExactRrefBatchAndNoOverwrite()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "矩陣.csv");
            var output = Path.Combine(folder.FullName, "輸出.json");
            var job = Path.Combine(folder.FullName, "batch.json");
            File.WriteAllText(a, "1/2,2\n0,3");
            File.WriteAllText(job, """[{"a":"矩陣.csv","output":"輸出.json"}]""");
            string[] args = ["rref", "--batch", job, "--mode", "exact", "--steps", "--format", "json"];
            Assert.AreEqual(0, (await Run(args)).Code);
            var saved = File.ReadAllText(output);
            using var report = JsonDocument.Parse(saved);
            Assert.AreEqual("1", report.RootElement.GetProperty("Outputs")[0].GetProperty("Cells")[0][0].GetString());
            Assert.IsGreaterThan(1, report.RootElement.GetProperty("Steps").GetArrayLength());
            Assert.AreEqual(3, (await Run(args)).Code);
            Assert.AreEqual(saved, File.ReadAllText(output));
            Assert.AreEqual(2, (await Run("transpose", "--input", a, "--output", a, "--force")).Code);
            Assert.AreEqual("1/2,2\n0,3", File.ReadAllText(a));
            File.WriteAllText(a, "0,0\n0,0");
            Assert.AreEqual(4, (await Run("inverse", "--input", a)).Code);
        }
        finally { folder.Delete(true); }
    }
}
