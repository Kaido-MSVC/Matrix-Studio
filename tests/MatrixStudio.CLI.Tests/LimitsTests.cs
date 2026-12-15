using System.Diagnostics;
using MatrixStudio.Core;
using Microsoft.FSharp.Core;

namespace MatrixStudio.Cli.Tests;

/// <summary>v0.7.0 stage 1: --max-dim, --yes, the estimate before large calculations and running out of memory.</summary>
[TestClass]
public sealed class LimitsTests
{
    /// <summary>Runs the CLI with redirected (empty) input; heapLimit makes the runtime give it only so many bytes.</summary>
    private static async Task<(int Code, string Output, string Error)> Run(long? heapLimit, params string[] args)
    {
        string app = Path.Combine(AppContext.BaseDirectory, "matrixstudio-cli.exe");
        var start = new ProcessStartInfo(app) { RedirectStandardInput = true, RedirectStandardOutput = true, RedirectStandardError = true };
        start.StandardErrorEncoding = start.StandardOutputEncoding = System.Text.Encoding.UTF8;
        foreach (string arg in args) start.ArgumentList.Add(arg);
        if (heapLimit is { } bytes) start.Environment["DOTNET_GCHeapHardLimit"] = "0x" + bytes.ToString("X");
        using var process = Process.Start(start)!;
        process.StandardInput.Close();
        var output = process.StandardOutput.ReadToEndAsync();
        var error = process.StandardError.ReadToEndAsync();
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(60));
        try { await process.WaitForExitAsync(timeout.Token); }
        catch (OperationCanceledException) { process.Kill(); throw; }
        return (process.ExitCode, await output, await error);
    }

    private static int Count(string text, string part) => text.Split(part).Length - 1;

    [TestMethod]
    public async Task MaxDimSetsTheLimitBeforeParsing()
    {
        foreach (string value in new[] { "0", "10001", "-5", "many" })
            Assert.AreEqual(2, (await Run(null, "zeros", "--max-dim", value)).Code, value);
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            // "x" is not a number: the size is what gets reported, so nothing was parsed.
            var a = Path.Combine(folder.FullName, "A.csv");
            File.WriteAllText(a, string.Join("\n", Enumerable.Repeat("x", 2001)));
            var refused = await Run(null, "transpose", "--a", a);
            Assert.AreEqual(3, refused.Code);
            Assert.AreEqual("A.csv: 2001 × 1 exceeds the limit (2000 per axis); use --max-dim.", refused.Error.Trim());
            File.WriteAllText(a, string.Join("\n", Enumerable.Repeat("1", 2001)));
            var raised = await Run(null, "trace", "--a", a, "--max-dim", "2001");
            Assert.AreEqual(4, raised.Code, "read, then refused as not square");
            Assert.Contains("A square matrix is required.", raised.Error);
            // The GUI's 1,000,000 cells do not apply, and generators follow the same limit.
            var generated = await Run(null, "zeros", "--rows", "1001", "--columns", "1000", "--format", "csv");
            Assert.AreEqual(0, generated.Code, generated.Error);
            Assert.AreEqual("", generated.Error, "no estimate without an option or a reason to ask");
            Assert.AreEqual(4, (await Run(null, "zeros", "--rows", "2001", "--columns", "1")).Code);
            // Exact mode keeps 64 × 64 whatever --max-dim says.
            File.WriteAllText(a, string.Join("\n", Enumerable.Repeat("1", 65)));
            var exact = await Run(null, "transpose", "--a", a, "--mode", "exact", "--max-dim", "5000");
            Assert.AreEqual("Dimensions exceed bounds (64 per axis, 4096 cells).", exact.Error.Trim());
        }
        finally { folder.Delete(true); }
        string help = (await Run(null, "--help")).Output;
        Assert.Contains("--max-dim N", help);
        Assert.Contains("--yes", help);
    }

    [TestMethod]
    public async Task LargeCalculationsNeedConsent()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            // A generator of 10,000 × 10,000 would need far more than half of this heap: refused at once, as nobody can be asked.
            const long heap = 1L << 30;
            var refused = await Run(heap, "random", "--rows", "10000", "--columns", "10000", "--max-dim", "10000");
            Assert.AreEqual(2, refused.Code, refused.Error);
            Assert.AreEqual("", refused.Output);
            Assert.StartsWith("Estimated: ", refused.Error);
            Assert.Contains("add --yes", refused.Error);
            // The same in a batch, without --max-dim, by the time estimate: two files, one estimate. As after any other
            // error, the next job still runs, and the exit code is the highest one.
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, string.Join("\n", Enumerable.Repeat(string.Join(",", Enumerable.Repeat("1", 2000)), 2000)));
            var job = Path.Combine(folder.FullName, "jobs.json");
            string small2 = Path.Combine(folder.FullName, "small.csv"), first = Path.Combine(folder.FullName, "1.csv"), second = Path.Combine(folder.FullName, "2.csv");
            File.WriteAllText(small2, "2,0\n0,4\n");
            File.WriteAllText(job, """[{"a":"a.csv","b":"a.csv","output":"1.csv"},{"a":"small.csv","b":"small.csv","output":"2.csv"}]""");
            var batch = await Run(null, "solve", "--batch", job, "--format", "csv");
            Assert.AreEqual(2, batch.Code, batch.Error);
            Assert.AreEqual(1, Count(batch.Error, "Estimated: "));
            Assert.AreEqual(1, Count(batch.Error, "add --yes"));
            Assert.IsFalse(File.Exists(first));
            Assert.HasCount(2, File.ReadAllLines(second));
            File.WriteAllText(job, """[{"a":"a.csv","b":"a.csv"},{"a":"missing.csv","b":"small.csv"}]""");
            Assert.AreEqual(3, (await Run(null, "solve", "--batch", job)).Code, "too large (2), then a missing file (3)");
            // --yes answers the question and still prints the estimate, once for both inputs.
            File.WriteAllText(a, "1,2\n3,4\n");
            var small = await Run(null, "multiply", "--a", a, "--b", a, "--yes");
            Assert.AreEqual(0, small.Code, small.Error);
            Assert.AreEqual(1, Count(small.Error, "Estimated: under 1 s"));
            Assert.StartsWith("7 10", small.Output);
            string[] large = ["zeros", "--rows", "1200", "--columns", "1200", "--format", "csv"];
            Assert.AreEqual(2, (await Run(500L << 20, large)).Code);
            var accepted = await Run(500L << 20, [.. large, "--yes"]);
            Assert.AreEqual(0, accepted.Code, accepted.Error);
            Assert.AreEqual(1200, Count(accepted.Output, "\n"));
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task ScriptsOfV060AreNotStopped()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            static string Ones(int rows, int columns) => string.Join("\n", Enumerable.Repeat(string.Join(",", Enumerable.Repeat("1", columns)), rows));
            // Sizes that fail anyway are not estimated: the v0.6.0 message and exit code, not a question.
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, Ones(500, 2000));
            var eigen = await Run(null, "eigen", "--a", a);
            Assert.AreEqual(4, eigen.Code);
            Assert.AreEqual("A square matrix is required.", eigen.Error.Trim());
            // The same for files larger than v0.6.0 took; those are not even parsed ("x" is not a number).
            File.WriteAllText(a, Ones(1500, 1600).Replace('1', 'x'));
            var larger = await Run(null, "eigen", "--a", a);
            Assert.AreEqual(4, larger.Code);
            Assert.AreEqual("A square matrix is required.", larger.Error.Trim());
            // 1,000 × 1,000 subspaces with 1 GiB available: more than half by the estimate, but v0.6.0 took it, so it
            // runs. (All ones: rank 1, so the elimination itself is short.)
            const double gib = 1L << 30;
            Assert.IsTrue(Estimate.needsConsent(Estimate.cost("subspaces", 2, 3, 3, (1000, 1000), (0, 0)), FuncConvert.FromFunc(() => gib)));
            File.WriteAllText(a, Ones(1000, 1000));
            var subspaces = await Run(1L << 30, "subspaces", "--a", a, "--output", Path.Combine(folder.FullName, "out.txt"));
            Assert.AreEqual(0, subspaces.Code, subspaces.Error);
            Assert.DoesNotContain("Estimated", subspaces.Error);
            Assert.DoesNotContain("--yes", subspaces.Error);
        }
        finally { folder.Delete(true); }
    }

    /// <summary>What Estimate.sizeProblem says before loading must be what the calculation itself says.</summary>
    [TestMethod]
    public void SizeProblemsAreThoseOfTheCalculation()
    {
        // Small limits, so that results over them (kronecker, the m × m factors of SVD …) are covered too.
        var limits = new SizeLimits(6, 24, 4, 1000);
        static string[][] Matrix(int rows, int columns) =>
            Enumerable.Range(0, rows).Select(r => Enumerable.Range(0, columns).Select(c => r == c ? "3" : $"0.{(r * 5 + c * 3) % 7}").ToArray()).ToArray();
        string? Message(string operation, int rows, int columns, string[][] a, string[][] b, SizeLimits allowed)
        {
            try
            {
                MatrixEngine.Calculate(new CalculationRequest { Operation = operation, Rows = rows, Columns = columns, A = a, B = b, Limits = allowed, Seed = 1 });
                return null;
            }
            catch (ArgumentException error) { return error.Message; }
        }
        int[] sides = [1, 2, 3, 5];
        var seen = new HashSet<string>();
        var silent = new List<string>();
        // Estimates are for floating point: the operations without it are refused before them.
        foreach (string operation in MatrixEngine.Operations.Where(MatrixEngine.SupportsFloat))
            foreach (int m in sides) foreach (int n in sides) foreach (int p in sides) foreach (int q in sides)
            {
                if (m * n > 24 || p * q > 24) continue;
                bool takesA = MatrixEngine.RequiresA(operation), takesB = MatrixEngine.RequiresB(operation);
                string? expected = Estimate.sizeProblem(operation, p, q, takesA ? (m, n) : (0, 0), takesB ? (p, q) : (0, 0), limits);
                string? actual = Message(operation, p, q, takesA ? Matrix(m, n) : [], takesB ? Matrix(p, q) : [], limits);
                string name = $"{operation} {m} × {n}, {p} × {q}";
                if (expected is not null)
                {
                    Assert.AreEqual(expected, actual, name);
                    seen.Add(expected);
                }
                else if (actual is not null) silent.Add($"{name}: {actual}");
            }
        // Nothing the sizes alone decide is missing (dependence and invertibility can also come from the numbers).
        foreach (string message in seen.Where(text => !text.StartsWith("The vectors must be") && !text.StartsWith("Both bases")))
            Assert.IsFalse(silent.Any(text => text.EndsWith(message)), silent.FirstOrDefault(text => text.EndsWith(message)));
        foreach (string operation in new[] { "adjugate", "cramer", "char-poly" })
            Assert.AreEqual(Message(operation, 3, 3, Matrix(65, 65), Matrix(65, 1), SizeLimits.Default),
                Estimate.sizeProblem(operation, 3, 3, (65, 65), operation == "cramer" ? (65, 1) : (0, 0), SizeLimits.Default));
    }

    [TestMethod]
    public async Task OutOfMemoryIsAMessage()
    {
        // A heap of 100 MiB cannot hold 2,250,000 random cells as text; the machine's memory is not touched.
        var result = await Run(100L << 20, "random", "--rows", "1500", "--columns", "1500", "--format", "csv", "--yes");
        Assert.AreEqual(4, result.Code, result.Error);
        Assert.Contains("There is not enough memory for this calculation.", result.Error);
        Assert.AreEqual("", result.Output);
    }

    /// <summary>
    /// Scripts that worked with v0.6.0 must not stop at a question. Within its limits (2,000 per axis, 1,000,000
    /// cells) no operation is estimated at over a minute, nor at over half of AvailableGiB, and what v0.6.0 took is
    /// recognized (isWithinDefaults), so that a computer with less memory does not ask either. Estimates only.
    /// </summary>
    [TestMethod]
    public void SizesOfV060NeverAsk()
    {
        const double AvailableGiB = 4;
        var available = FuncConvert.FromFunc(() => AvailableGiB * (1L << 30));
        var limits = new SizeLimits(2000, 4_000_000, 1000, 1L << 28);
        double longest = 0, largest = 0;
        string slowest = "", biggest = "";
        var asking = new List<string>();
        foreach (string operation in MatrixEngine.Operations.Where(MatrixEngine.SupportsFloat))
            foreach (var (m, n) in new[] { (1000, 1000), (2000, 500), (500, 2000) })
                foreach (var b in new[] { (m, n), (n, m), (m, 1), (1, 1) })
                    foreach (int exponent in new[] { 2, -2, int.MaxValue, int.MinValue })
                    {
                        var a = MatrixEngine.RequiresA(operation) ? (m, n) : (0, 0);
                        var second = MatrixEngine.RequiresB(operation) ? b : (0, 0);
                        string name = $"{operation} {m} × {n}, B {b}, exponent {exponent}";
                        Assert.AreEqual(Estimate.sizeProblem(operation, m, n, a, second, SizeLimits.Default) is null,
                            Estimate.isWithinDefaults(operation, m, n, a, second), name);
                        if (Estimate.sizeProblem(operation, m, n, a, second, limits) is not null) continue;   // fails without a question
                        var cost = Estimate.cost(operation, exponent, m, n, a, second);
                        if (cost.Seconds > longest) (longest, slowest) = (cost.Seconds, name);
                        if (cost.Bytes > largest) (largest, biggest) = (cost.Bytes, name);
                        if (Estimate.needsConsent(cost, available)) asking.Add($"{name}: {Estimate.describe(cost, available.Invoke(null!))}");
                    }
        Assert.IsEmpty(asking, string.Join("\n", asking));
        TestContext.WriteLine($"Longest: {longest:0.0} s ({slowest}). Largest: {largest / (1L << 30):0.00} GiB ({biggest}).");
    }

    public required TestContext TestContext { get; set; }

    [TestMethod]
    public void EstimatesFollowTheMeasurements()
    {
        var limits = new SizeLimits(10_000, 100_000_000, 1000, 1L << 33);
        Estimate.Cost Cost(string operation, int n, int bColumns = 0) =>
            Estimate.cost(operation, 2, 3, 3, (n, n), (bColumns == 0 ? 0 : n, bColumns));
        // The report's table, plus the string pipeline; between 2,000 and 4,000 more than n³ alone.
        Assert.IsTrue(Cost("inverse", 2000).Seconds is > 35.7 and < 45);
        Assert.IsTrue(Cost("inverse", 4000).Seconds is > 298 and < 340);
        Assert.IsTrue(Cost("determinant", 3000).Seconds > 8.0 * 27 / 8);
        // Stage 2, end to end: 5.5 s and 198 MiB at 1,000, 34.8 s and 678 MiB at 2,000.
        Assert.IsTrue(Cost("quadratic-form", 1000) is { Seconds: > 4.5 and < 6.5, Bytes: > 180.0 * (1 << 20) and < 260.0 * (1 << 20) });
        Assert.IsTrue(Cost("quadratic-form", 2000) is { Seconds: > 31 and < 39, Bytes: > 600.0 * (1 << 20) and < 760.0 * (1 << 20) });
        double previous = 0;
        for (int n = 250; n <= 10_000; n += 250)
        {
            double seconds = Cost("lu", n).Seconds;
            Assert.IsGreaterThan(previous, seconds, $"{n}");
            previous = seconds;
        }
        // The default limit does not ask on time alone for the three operations of the report; 4,000 does.
        var plenty = FuncConvert.FromFunc(() => 64.0 * (1L << 30));
        foreach (string operation in new[] { "determinant", "lu", "inverse" })
        {
            Assert.IsFalse(Estimate.needsConsent(Cost(operation, 2000), plenty), operation);
            Assert.IsTrue(Estimate.needsConsent(Cost(operation, 4000), plenty), operation);
        }
        Assert.IsTrue(Estimate.needsConsent(Cost("inverse", 2000), FuncConvert.FromFunc(() => 2.0 * (1L << 30))), "half of 2 GiB");
        // A result over the limits is refused, not estimated.
        Assert.IsNotNull(Estimate.sizeProblem("random", 10_001, 10_000, (0, 0), (0, 0), limits));
        Assert.IsNotNull(Estimate.sizeProblem("kronecker", 3, 3, (200, 200), (200, 200), limits));
        Assert.IsNull(Estimate.sizeProblem("kronecker", 3, 3, (100, 100), (100, 100), limits));
        Assert.AreEqual("Estimated: 5 min, 2.0 GiB peak (available 9.8 GiB).",
            Estimate.describe(new Estimate.Cost(300, 2.0 * (1L << 30)), 9.8 * (1L << 30)));
    }
}
