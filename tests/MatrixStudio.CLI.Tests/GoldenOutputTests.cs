using System.Diagnostics;
using System.Text;

namespace MatrixStudio.Cli.Tests;

/// <summary>
/// The golden outputs in tests/golden (docs/COMPATIBILITY.md, section 9): each case of cases.txt runs the CLI and
/// compares what it writes with expected/, the product version aside. A failure says where the first difference is
/// and whether only the last digits of floating-point numbers differ (GoldenCompare).
/// </summary>
[TestClass]
public sealed class GoldenOutputTests
{
    private static string Folder
    {
        get
        {
            for (var directory = new DirectoryInfo(AppContext.BaseDirectory); directory is not null; directory = directory.Parent)
            {
                string golden = Path.Combine(directory.FullName, "tests", "golden");
                if (File.Exists(Path.Combine(golden, "cases.txt"))) return golden;
            }
            throw new DirectoryNotFoundException("tests/golden was not found above " + AppContext.BaseDirectory);
        }
    }

    public static IEnumerable<object[]> Cases() =>
        File.ReadAllLines(Path.Combine(Folder, "cases.txt"))
            .Where(line => line.Trim() is { Length: > 0 } text && !text.StartsWith('#'))
            .Select(line => line.Split((char[])[' ', '\t'], StringSplitOptions.RemoveEmptyEntries))
            .Select(parts => new object[] { parts[0], int.Parse(parts[1]), string.Join(' ', parts[2..]) });

    [TestMethod]
    [DynamicData(nameof(Cases))]
    public async Task OutputIsUnchanged(string name, int code, string arguments)
    {
        var folder = Directory.CreateTempSubdirectory("matrix-golden-");
        try
        {
            string output = Path.Combine(folder.FullName, name);
            var start = new ProcessStartInfo(Path.Combine(AppContext.BaseDirectory, "matrixstudio-cli.exe"))
            {
                RedirectStandardOutput = true, RedirectStandardError = true, StandardErrorEncoding = Encoding.UTF8
            };
            string inputs = Path.Combine(Folder, "inputs");
            foreach (string argument in arguments.Split(' ')) start.ArgumentList.Add(argument.Replace("{in}", inputs));
            start.ArgumentList.Add("--output");
            start.ArgumentList.Add(output);
            start.ArgumentList.Add("--force");
            using var process = Process.Start(start)!;
            var error = process.StandardError.ReadToEndAsync();
            await process.StandardOutput.ReadToEndAsync();
            using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(60));
            await process.WaitForExitAsync(timeout.Token);
            Assert.AreEqual(code, process.ExitCode, $"{name}: {await error}");
            if (code != 0)
            {
                Assert.IsFalse(File.Exists(output), $"{name}: exit code {code}, yet a file was written.");
                return;
            }
            string expected = Encoding.UTF8.GetString(File.ReadAllBytes(Path.Combine(Folder, "expected", name)));
            string actual = Encoding.UTF8.GetString(File.ReadAllBytes(output));
            var comparison = GoldenCompare.Compare(expected, actual, arguments.Contains("--mode exact"));
            if (comparison.Kind == GoldenDifference.Same) return;
            string kind = comparison.Kind == GoldenDifference.LastDigits
                ? "only the last digits of floating-point numbers differ (each by at most one unit of its last written digit): "
                  + "may be updated with a CHANGELOG entry (COMPATIBILITY sections 2 and 4)"
                : "a difference other than the last digits: judge it by COMPATIBILITY section 2";
            Assert.Fail($"{name}: {kind}. First difference at line {comparison.Line}, column {comparison.Column}: {comparison.Detail}. "
                + "Review with tests/golden/Update-Golden.ps1.");
        }
        finally { folder.Delete(true); }
    }
}
