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
        Assert.Contains("v1.0.0", (await Run("--version")).Output);
        Assert.AreEqual(2, (await Run("imaginary-operation")).Code);
        Assert.AreEqual(2, (await Run("add")).Code);
        Assert.AreEqual(3, (await Run("rank", "--input", Path.Combine(Path.GetTempPath(), Guid.NewGuid() + ".csv"))).Code);
    }

    [TestMethod]
    public async Task IndependenceWritesTheRank()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            // Independent vectors (the columns): one output, the rank, so CSV works.
            File.WriteAllText(a, "1,0\n1,1\n0,1\n");
            var csv = await Run("independence", "--input", a, "--mode", "exact", "--format", "csv");
            Assert.AreEqual(0, csv.Code, csv.Error);
            Assert.AreEqual("2", csv.Output.Trim());
            Assert.AreEqual("independent", csv.Error.Trim());
            // Dependent: rank and coefficients, two outputs, so CSV gives the v0.4.0 message.
            File.WriteAllText(a, "1,2,3\n4,5,6\n7,8,9\n");
            var dependent = await Run("independence", "--input", a, "--mode", "exact", "--format", "csv");
            Assert.AreEqual(4, dependent.Code);
            Assert.AreEqual("This result has 2 output matrices; CSV and TSV hold one. Use --format txt, json or latex.", dependent.Error.Trim());
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task CharPolyAndExactEigen()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            var output = Path.Combine(folder.FullName, "out.txt");
            string newline = Environment.NewLine;
            // char-poly TXT: the coefficients, then the polynomial (v0.6.0); CSV keeps the coefficients only.
            File.WriteAllText(a, "2,1,0\n1,2,1\n0,1,2\n");
            var text = await Run("char-poly", "--input", a, "--mode", "exact", "--output", output);
            Assert.AreEqual(0, text.Code, text.Error);
            Assert.AreEqual(string.Join(newline, "1 -6 10 -4", "p(λ) = λ^3 - 6λ^2 + 10λ - 4"), File.ReadAllText(output));
            var csv = await Run("char-poly", "--input", a, "--mode", "exact", "--format", "csv");
            Assert.AreEqual("1,-6,10,-4", csv.Output.Trim());
            File.WriteAllText(a, "1/2,0\n0,1\n");
            await Run("char-poly", "--input", a, "--mode", "exact", "--exact-format", "repeating", "--output", output, "--force");
            Assert.AreEqual(string.Join(newline, "1 -1.5 0.5", "p(λ) = λ^2 - 1.5λ + 0.5"), File.ReadAllText(output));
            // Exact eigen: a TXT report with the status, p(λ) as a polynomial and the radical eigenvalues.
            File.WriteAllText(a, "1,1\n1,0\n");
            var eigen = await Run("eigen", "--input", a, "--mode", "exact", "--output", output, "--force");
            Assert.AreEqual(0, eigen.Code, eigen.Error);
            Assert.AreEqual("diagonalizable", eigen.Error.Trim());
            string report = File.ReadAllText(output);
            StringAssert.StartsWith(report, "diagonalizable" + newline + "p(λ)" + newline + "1 -1 -1" + newline + "p(λ) = λ^2 - λ - 1" + newline + "λ" + newline + "(1+√5)/2" + newline + "(1-√5)/2");
            // The size limits: 33 × 33 exact eigen, 65 × 65 char-poly.
            File.WriteAllText(a, string.Join("\n", Enumerable.Range(0, 33).Select(i => string.Join(",", Enumerable.Range(0, 33).Select(j => i == j ? "1" : "0")))));
            var large = await Run("eigen", "--input", a, "--mode", "exact");
            Assert.AreEqual(4, large.Code);
            Assert.Contains("Exact eigenvalues support at most 32 × 32 matrices.", large.Error);
            // Help names both operations and the limits.
            string help = (await Run("--help")).Output;
            Assert.Contains("char-poly writes p(", help);
            Assert.Contains("eigen --mode exact: square A up to 32 x 32", help);
            Assert.Contains("up to 64 x 64", help);
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task MinorAndExpansionOptions()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "2,1,1\n1,3,2\n1,0,0\n");
            string newline = Environment.NewLine;
            var minor = await Run("minor", "--input", a, "--mode", "exact", "--entry", "1,2");
            Assert.AreEqual(0, minor.Code, minor.Error);
            Assert.AreEqual(string.Join(newline, "M[1,2]", "-2", "C[1,2]", "2", "", ""), minor.Output);
            var column = await Run("cofactor-expansion", "--input", a, "--mode", "exact", "--expand", "column:3");
            Assert.AreEqual(0, column.Code, column.Error);
            Assert.AreEqual(string.Join(newline, "det(A)", "-1", "terms", "-3", "2", "0", "", ""), column.Output);
            // A malformed value is a usage error (2); a value outside the matrix is Core's error (4).
            foreach (var bad in new[] { "1x2", "1,", ",2", "-1,2", "1,2,3" })
                Assert.AreEqual(2, (await Run("minor", "--input", a, "--entry", bad)).Code, bad);
            foreach (var bad in new[] { "row", "diagonal:1", "row:x", "column:-1" })
                Assert.AreEqual(2, (await Run("cofactor-expansion", "--input", a, "--expand", bad)).Code, bad);
            Assert.AreEqual(4, (await Run("minor", "--input", a, "--entry", "4,1")).Code);
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task ExactLu()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "0,2,1\n1,1,1\n2,1,3\n");
            string newline = Environment.NewLine;
            var report = await Run("lu", "--input", a, "--mode", "exact");
            Assert.AreEqual(0, report.Code, report.Error);
            Assert.AreEqual(string.Join(newline, "P", "0 1 0", "1 0 0", "0 0 1", "L", "1 0 0", "0 1 0", "2 -1/2 1",
                "U", "1 1 1", "0 2 1", "0 0 3/2", "", ""), report.Output);   // the report ends with a line break, then WriteLine's
            // Several outputs: CSV and TSV refuse them with the v0.4.0 message; a non-square matrix factors too.
            var csv = await Run("lu", "--input", a, "--mode", "exact", "--format", "csv");
            Assert.AreEqual(4, csv.Code);
            Assert.AreEqual("This result has 3 output matrices; CSV and TSV hold one. Use --format txt, json or latex.", csv.Error.Trim());
            File.WriteAllText(a, "1,2,0,1\n2,4,1,4\n3,6,1,5\n");
            var wide = await Run("lu", "--input", a, "--mode", "exact", "--format", "latex");
            Assert.AreEqual(0, wide.Code, wide.Error);
            foreach (string name in new[] { "P = ", "L = ", "U = " }) Assert.Contains(name + @"\begin{bmatrix}", wide.Output);
            Assert.AreEqual(4, (await Run("lu", "--input", a)).Code, "floating point stays square only");
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task ScalarExpressionAndCaret()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "1,1/2");
            var scaled = await Run("scale", "--input", a, "--scalar", "2pi", "--format", "csv");
            Assert.AreEqual(0, scaled.Code, scaled.Error);
            Assert.AreEqual(2 * Math.PI, double.Parse(scaled.Output.Split(',')[0], System.Globalization.CultureInfo.InvariantCulture), 1e-12);
            var exact = await Run("scale", "--input", a, "--scalar", "-1/3", "--mode", "exact", "--format", "csv");
            Assert.AreEqual("\"'-1/3\",\"'-1/6\"", exact.Output.Trim());
            var bad = await Run("scale", "--input", a, "--scalar", "2pie");
            Assert.AreEqual(4, bad.Code);
            var lines = bad.Error.Split('\n').Select(line => line.TrimEnd('\r')).ToArray();
            CollectionAssert.AreEqual(new[] { "Scalar: Unknown name 'pie' at character 2.", "  2pie", "   ^^^" }, lines[..3]);
            // v0.9.0: matrix files accept expressions.
            File.WriteAllText(a, "2pi,1");
            var read = await Run("transpose", "--input", a);
            Assert.AreEqual(0, read.Code, read.Error);
            Assert.StartsWith("6.283185307", read.Output);
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task ParameterAndSubstitute()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            var b = Path.Combine(folder.FullName, "b.csv");
            var output = Path.Combine(folder.FullName, "c.txt");
            File.WriteAllText(a, "k,1\n1,K");
            File.WriteAllText(b, "1\nk-1");
            // The matrix goes to stdout, the parameter to stderr as the status does.
            var product = await Run("multiply", "--a", a, "--b", b, "--mode", "exact");
            Assert.AreEqual((0, "2k-1\nk^2-k+1"), (product.Code, product.Output.Trim().ReplaceLineEndings("\n")), product.Error);
            Assert.AreEqual("parameter k", product.Error.Trim());
            Assert.AreEqual(0, (await Run("multiply", "--a", a, "--b", b, "--mode", "exact", "--output", output)).Code);
            Assert.AreEqual("11\n31", (await Run("substitute", "--input", output, "--mode", "exact", "--scalar", "6")).Output.Trim().ReplaceLineEndings("\n"));
            // The exit codes: usage 2, the file 3, the calculation 4.
            var missing = await Run("substitute", "--input", a, "--mode", "exact");
            Assert.AreEqual(2, missing.Code);
            StringAssert.Contains(missing.Error, "--scalar 2");
            var floating = await Run("transpose", "--input", a);
            Assert.AreEqual(4, floating.Code);
            StringAssert.StartsWith(floating.Error, "A[1,1]: The parameter 'k' needs exact mode.");
            File.WriteAllText(b, "1\nk+");
            var bad = await Run("multiply", "--a", a, "--b", b, "--mode", "exact");
            Assert.AreEqual((3, "b.csv: Row 2, column 1: A number or expression is missing at character 3."), (bad.Code, bad.Error.Trim()));
            File.WriteAllText(b, "t\n1");
            var second = await Run("multiply", "--a", a, "--b", b, "--mode", "exact");
            Assert.AreEqual(4, second.Code);
            StringAssert.StartsWith(second.Error, "B[1,1]: Only one parameter is allowed: found 'k' and 't'.");
        }
        finally { folder.Delete(true); }
    }

    /// <summary>v0.9.0: a rank by cases is text, JSON or LaTeX; CSV holds one matrix. A determinant also as a product.</summary>
    [TestMethod]
    public async Task RankByCasesAndDeterminant()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "k,1\n1,k");
            var rank = await Run("rank", "--input", a, "--mode", "exact");
            Assert.AreEqual(0, rank.Code, rank.Error);
            StringAssert.Contains(rank.Output.ReplaceLineEndings("\n"), "k ≠ 1, k ≠ -1: invertible\nrank\n2\n\nk = 1: singular\nrank\n1\n");
            var json = await Run("rank", "--input", a, "--mode", "exact", "--format", "json");
            using (var document = System.Text.Json.JsonDocument.Parse(json.Output))
                Assert.AreEqual(3, document.RootElement.GetProperty("Cases").GetArrayLength());
            var csv = await Run("rank", "--input", a, "--mode", "exact", "--format", "csv");
            Assert.AreEqual(4, csv.Code);
            StringAssert.Contains(csv.Error, "This result has 3 cases");
            var b = Path.Combine(folder.FullName, "b.csv");
            File.WriteAllText(b, "1\n1");
            var solve = await Run("solve", "--a", a, "--b", b, "--mode", "exact");
            Assert.AreEqual("depends-on-parameter\nparameter k\n\nk ≠ 1, k ≠ -1: unique\nsolution\n1/(k+1)\n1/(k+1)\n\nk = 1: infinite\nsolution\n1\n0\nnull-space\n-1\n1\n\nk = -1: inconsistent",
                solve.Output.Trim().ReplaceLineEndings("\n"), solve.Error);
            var independence = await Run("independence", "--input", a, "--mode", "exact");
            Assert.AreEqual("depends-on-parameter\nparameter k\n\nk ≠ 1, k ≠ -1: independent\nrank\n2\n\nk = 1: dependent\nrank\n1\ncoefficients\n-1\n1\n\nk = -1: dependent\nrank\n1\ncoefficients\n1\n1",
                independence.Output.Trim().ReplaceLineEndings("\n"), independence.Error);
            var characteristic = await Run("char-poly", "--input", a, "--mode", "exact");
            Assert.AreEqual("1 -2k k^2-1\np(λ) = λ^2 - 2kλ + k^2 - 1 = (λ - k - 1)(λ - k + 1)", characteristic.Output.Trim().ReplaceLineEndings("\n"), characteristic.Error);
            // One output and cases: everything is written, and CSV refuses.
            var form = await Run("quadratic-form", "--input", a, "--mode", "exact");
            StringAssert.Contains(form.Output, "k ∈ (-1, 1): indefinite", form.Error);
            StringAssert.Contains(form.Output, "positive-definite for k ∈ (1, ∞)");
            Assert.AreEqual(4, (await Run("quadratic-form", "--input", a, "--mode", "exact", "--format", "csv")).Code);
            var power = await Run("power", "--input", a, "--mode", "exact", "--exponent", "-1", "--format", "latex");
            StringAssert.Contains(power.Output, "\\dfrac{k}{(k - 1)(k + 1)}");
            var determinant = await Run("determinant", "--input", a, "--mode", "exact");
            Assert.AreEqual("k^2-1\ndet(A) = (k-1)(k+1)", determinant.Output.Trim().ReplaceLineEndings("\n"));
            // CSV: the polynomial only, with the apostrophe that keeps spreadsheets from reading it as something else.
            Assert.AreEqual("\"'k^2-1\"", (await Run("determinant", "--input", a, "--mode", "exact", "--format", "csv")).Output.Trim());
        }
        finally { folder.Delete(true); }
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

    [TestMethod]
    public async Task BatchPathThatIsNotTextExitsWithCode3()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            // An unpaired surrogate escape is valid JSON, but no path (v0.8.0: was an unhandled exception).
            var job = Path.Combine(folder.FullName, "batch.json");
            File.WriteAllText(job, """[{"a":"\ud800.csv"}]""");
            var run = await Run("transpose", "--batch", job);
            Assert.AreEqual(3, run.Code, run.Error);
            Assert.AreEqual("The batch path for a is not valid Unicode text.", run.Error.Trim());
            Assert.DoesNotContain("Unhandled", run.Error);
            // The same in a property name.
            File.WriteAllText(job, """[{"\ud800":"x.csv","a":"x.csv"}]""");
            run = await Run("transpose", "--batch", job);
            Assert.AreEqual(3, run.Code, run.Error);
            Assert.AreEqual("A property name in the batch file is not valid Unicode text.", run.Error.Trim());
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task ExactQrAndVectors()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "1,1,0\n1,0,1\n0,1,1\n");
            var qr = await Run("qr", "--input", a, "--mode", "exact", "--format", "json");
            Assert.AreEqual(0, qr.Code, qr.Error);
            using var report = JsonDocument.Parse(qr.Output);
            var outputs = report.RootElement.GetProperty("Outputs");
            Assert.AreEqual("Q R V ‖v‖²", string.Join(" ", outputs.EnumerateArray().Select(o => o.GetProperty("Name").GetString())));
            Assert.AreEqual("√2/2", outputs[0].GetProperty("Cells")[0][0].GetString());
            Assert.AreEqual("2√3/3", outputs[1].GetProperty("Cells")[2][2].GetString());
            // A vector: one output, so CSV works; the length of (1, 2, 3) is √14, quoted with the leading ' of every
            // cell that is not a plain decimal (as the v0.6.0 radicals).
            File.WriteAllText(a, "1,2,3\n");
            var length = await Run("length", "--input", a, "--mode", "exact", "--format", "csv");
            Assert.AreEqual(0, length.Code, length.Error);
            Assert.AreEqual("\"'√14\"", length.Output.Trim());
            var txt = await Run("length", "--input", a, "--mode", "exact", "--format", "txt");
            Assert.AreEqual("√14", txt.Output.Trim());
            // angle stays floating point only, with the v0.7.0 message.
            var angle = await Run("angle", "--a", a, "--b", a, "--mode", "exact");
            Assert.AreEqual(4, angle.Code);
            Assert.AreEqual("This operation is unavailable in exact mode.", angle.Error.Trim());
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task ProjectionMatrixAndExactLeastSquares()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            var b = Path.Combine(folder.FullName, "b.csv");
            File.WriteAllText(a, "1,1\n1,1\n1,1\n");
            File.WriteAllText(b, "1\n2\n4\n");
            // The new operation, both modes; one output, so CSV works.
            var exact = await Run("projection-matrix", "--input", a, "--mode", "exact", "--format", "csv");
            Assert.AreEqual(0, exact.Code, exact.Error);
            Assert.AreEqual("'1/3,'1/3,'1/3", exact.Output.Split('\n')[0].Trim().Replace("\"", ""));
            var floating = await Run("projection-matrix", "--input", a, "--format", "csv");
            Assert.AreEqual(0, floating.Code, floating.Error);
            Assert.StartsWith("0.333333333333333", floating.Output);
            var pinv = await Run("pinv", "--input", a, "--mode", "exact", "--format", "txt");
            Assert.AreEqual(0, pinv.Code, pinv.Error);
            Assert.AreEqual("1/6 1/6 1/6", pinv.Output.Split('\n')[0].Trim());
            // Exact least squares: four outputs, the minimum-norm solution first; no warning.
            var least = await Run("least-squares", "--a", a, "--b", b, "--mode", "exact", "--format", "json");
            Assert.AreEqual(0, least.Code, least.Error);
            Assert.AreEqual("least-squares", least.Error.Trim());
            using var report = JsonDocument.Parse(least.Output);
            var outputs = report.RootElement.GetProperty("Outputs");
            Assert.AreEqual("solution p e ‖e‖²", string.Join(" ", outputs.EnumerateArray().Select(o => o.GetProperty("Name").GetString())));
            Assert.AreEqual("7/6", outputs[0].GetProperty("Cells")[0][0].GetString());
            Assert.AreEqual("14/3", outputs[3].GetProperty("Cells")[0][0].GetString());
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task LdltAndExactCholesky()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var swap = Path.Combine(folder.FullName, "swap.csv");
            var two = Path.Combine(folder.FullName, "two.csv");
            var hyperbolic = Path.Combine(folder.FullName, "hyperbolic.csv");
            File.WriteAllText(swap, "0,1,2\n1,0,3\n2,3,1\n");
            File.WriteAllText(two, "2,1\n1,2\n");
            File.WriteAllText(hyperbolic, "0,1\n1,0\n");
            var ldlt = await Run("ldlt", "--input", swap, "--mode", "exact", "--format", "json");
            Assert.AreEqual(0, ldlt.Code, ldlt.Error);
            using (var report = JsonDocument.Parse(ldlt.Output))
            {
                var outputs = report.RootElement.GetProperty("Outputs");
                Assert.AreEqual("P L D", string.Join(" ", outputs.EnumerateArray().Select(o => o.GetProperty("Name").GetString())));
                Assert.AreEqual("-11/4", outputs[2].GetProperty("Cells")[2][2].GetString());
            }
            // No floating-point mode; no factorization: the calculation error code with the message.
            var floating = await Run("ldlt", "--input", swap, "--format", "txt");
            Assert.AreEqual(4, floating.Code);
            StringAssert.Contains(floating.Error, "This operation requires exact mode.");
            var none = await Run("ldlt", "--input", hyperbolic, "--mode", "exact", "--format", "txt");
            Assert.AreEqual(4, none.Code);
            StringAssert.Contains(none.Error, "quadratic-form");
            var cholesky = await Run("cholesky", "--input", two, "--mode", "exact", "--format", "txt");
            Assert.AreEqual(0, cholesky.Code, cholesky.Error);
            Assert.AreEqual("√2 0\n√2/2 √6/2", cholesky.Output.Replace("\r", "").Trim());
            var refused = await Run("cholesky", "--input", hyperbolic, "--mode", "exact", "--format", "txt");
            Assert.AreEqual(4, refused.Code);
            StringAssert.Contains(refused.Error, "A is indefinite (n₊ = 1, n₋ = 1, n₀ = 0)");
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task OrthogonalDiagonalization()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            var fibonacci = Path.Combine(folder.FullName, "fibonacci.csv");
            var nonsymmetric = Path.Combine(folder.FullName, "nonsymmetric.csv");
            File.WriteAllText(a, "2,1,0\n1,2,1\n0,1,2\n");
            File.WriteAllText(fibonacci, "1,1\n1,0\n");
            File.WriteAllText(nonsymmetric, "1,2\n3,4\n");
            var exact = await Run("orth-diag", "--input", a, "--mode", "exact", "--format", "json");
            Assert.AreEqual(0, exact.Code, exact.Error);
            using (var report = JsonDocument.Parse(exact.Output))
            {
                var outputs = report.RootElement.GetProperty("Outputs");
                Assert.AreEqual("Q D", string.Join(" ", outputs.EnumerateArray().Select(o => o.GetProperty("Name").GetString())));
                Assert.AreEqual("√2/2", outputs[0].GetProperty("Cells")[1][0].GetString());
                Assert.AreEqual("2+√2", outputs[1].GetProperty("Cells")[0][0].GetString());
            }
            // Level 2: the warning on standard error, V among the outputs.
            var level2 = await Run("orth-diag", "--input", fibonacci, "--mode", "exact", "--format", "txt");
            Assert.AreEqual(0, level2.Code, level2.Error);
            StringAssert.Contains(level2.Error, "Warning: Q has no exact form");
            StringAssert.Contains(level2.Output, "‖v‖²");
            var floating = await Run("orth-diag", "--input", a, "--format", "txt");
            Assert.AreEqual(0, floating.Code, floating.Error);
            StringAssert.Contains(floating.Output, "3.414213562");
            var refused = await Run("orth-diag", "--input", nonsymmetric, "--mode", "exact", "--format", "txt");
            Assert.AreEqual(4, refused.Code);
            StringAssert.Contains(refused.Error, "A is not symmetric");
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task ExactSvd()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            var quadratic = Path.Combine(folder.FullName, "quadratic.csv");
            File.WriteAllText(a, "3,0\n4,5\n");
            File.WriteAllText(quadratic, "1,1\n0,1\n");
            var exact = await Run("svd", "--input", a, "--mode", "exact", "--format", "json");
            Assert.AreEqual(0, exact.Code, exact.Error);
            using (var report = JsonDocument.Parse(exact.Output))
            {
                var outputs = report.RootElement.GetProperty("Outputs");
                Assert.AreEqual("U Σ Vᵀ", string.Join(" ", outputs.EnumerateArray().Select(o => o.GetProperty("Name").GetString())));
                Assert.AreEqual("3√5", outputs[1].GetProperty("Cells")[0][0].GetString());
            }
            // σ² only: the warning on standard error.
            var squares = await Run("svd", "--input", quadratic, "--mode", "exact", "--format", "txt");
            Assert.AreEqual(0, squares.Code, squares.Error);
            StringAssert.Contains(squares.Error, "Warning: Some σ² (the eigenvalues of AᵀA) are not rational");
            StringAssert.Contains(squares.Output, "(3+√5)/2");
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task ExactFormatOption()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "3,0\n0,8\n");
            string newline = Environment.NewLine;
            // The default stays exactly as before, and naming the default changes nothing.
            var plain = await Run("inverse", "--input", a, "--mode", "exact");
            Assert.AreEqual(0, plain.Code, plain.Error);
            Assert.AreEqual($"1/3 0{newline}0 1/8{newline}", plain.Output);
            Assert.AreEqual(plain.Output, (await Run("inverse", "--input", a, "--mode", "exact", "--exact-format", "fraction")).Output);
            // Repeating decimals in TXT output and TXT reports.
            var repeating = await Run("inverse", "--input", a, "--mode", "exact", "--exact-format", "repeating");
            Assert.AreEqual($"0.(3) 0{newline}0 0.125{newline}", repeating.Output);
            var report = await Run("inverse", "--input", a, "--mode", "exact", "--exact-format", "repeating", "--report");
            Assert.Contains($"result{newline}0.(3) 0{newline}0 0.125", report.Output);
            // CSV and JSON keep fractions; floating point ignores the option.
            var csv = await Run("inverse", "--input", a, "--mode", "exact", "--exact-format", "repeating", "--format", "csv");
            Assert.AreEqual("\"'1/3\",0\n0,\"'1/8\"".Replace("\n", newline) + newline, csv.Output);
            var json = await Run("inverse", "--input", a, "--mode", "exact", "--exact-format", "repeating", "--report", "--format", "json");
            Assert.AreEqual(json.Output, (await Run("inverse", "--input", a, "--mode", "exact", "--report", "--format", "json")).Output);
            Assert.AreEqual((await Run("inverse", "--input", a)).Output, (await Run("inverse", "--input", a, "--exact-format", "repeating")).Output);
            Assert.AreEqual(2, (await Run("inverse", "--input", a, "--exact-format", "decimal")).Code);
            Assert.Contains("--exact-format fraction|repeating", (await Run("--help")).Output);
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task LatexFormat()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-cli-");
        try
        {
            var a = Path.Combine(folder.FullName, "a.csv");
            File.WriteAllText(a, "3,0\n0,8\n");
            // One output: a comment line, then the bare environment; repeating decimals with --exact-format.
            var single = await Run("inverse", "--input", a, "--mode", "exact", "--format", "latex", "--exact-format", "repeating");
            Assert.AreEqual(0, single.Code, single.Error);
            string[] lines = single.Output.ReplaceLineEndings("\n").TrimEnd('\n').Split('\n');
            Assert.StartsWith("% Matrix Studio ", lines[0]);
            Assert.EndsWith(": inverse, 2 x 2, exact", lines[0]);
            CollectionAssert.AreEqual(new[] { @"\begin{bmatrix}", @"0.\overline{3} & 0 \\", @"0 & 0.125", @"\end{bmatrix}" }, lines[1..]);
            // Several outputs, each named; pmatrix on request; ASCII only.
            var lu = await Run("lu", "--input", a, "--format", "latex", "--latex-env", "pmatrix");
            Assert.AreEqual(0, lu.Code, lu.Error);
            foreach (string name in new[] { "P = ", "L = ", "U = " }) Assert.Contains(name + @"\begin{pmatrix}", lu.Output);
            Assert.IsTrue(lu.Output.All(c => c < 128), "ASCII only");
            // CSV and TSV hold one matrix: several outputs get a message naming the formats that work.
            var luCsv = await Run("lu", "--input", a, "--format", "csv");
            Assert.AreEqual(4, luCsv.Code);
            Assert.AreEqual("This result has 3 output matrices; CSV and TSV hold one. Use --format txt, json or latex.", luCsv.Error.Trim());
            Assert.AreEqual(2, (await Run("lu", "--input", a, "--format", "tsv", "--report")).Code);
            // A complete document, written through the usual file rules.
            var tex = Path.Combine(folder.FullName, "result.tex");
            var document = await Run("svd", "--input", a, "--format", "latex", "--latex-document", "--output", tex);
            Assert.AreEqual(0, document.Code, document.Error);
            string saved = File.ReadAllText(tex);
            Assert.Contains("\\documentclass{article}\n\\usepackage{amsmath}\n\\begin{document}", saved);
            Assert.AreEqual(3, saved.Split("\\[").Length - 1, "one display per output");
            Assert.AreEqual(3, (await Run("svd", "--input", a, "--format", "latex", "--latex-document", "--output", tex)).Code, "no overwrite without --force");
            // --report and --steps with latex write a complete report document: one paragraph per step, as TXT.
            var plain = await Run("inverse", "--input", a, "--mode", "exact", "--format", "latex", "--report");
            Assert.AreEqual(0, plain.Code, plain.Error);
            Assert.Contains("\\subsection*{Result}", plain.Output);
            Assert.DoesNotContain("\\paragraph{Step", plain.Output);
            var steps = await Run("inverse", "--input", a, "--mode", "exact", "--format", "latex", "--steps");
            Assert.AreEqual(0, steps.Code, steps.Error);
            Assert.AreEqual("", steps.Error, "a report prints nothing else, as TXT");
            var text = await Run("inverse", "--input", a, "--mode", "exact", "--steps");
            int textSteps = text.Output.ReplaceLineEndings("\n").Split('\n').Count(line => line.Length > 2 && char.IsAsciiDigit(line[0]) && line.Contains(". "));
            Assert.AreEqual(textSteps, steps.Output.Split("\\paragraph{Step ").Length - 1);
            Assert.Contains("\\left[\\begin{array}{cc|cc}", steps.Output);
            Assert.IsTrue(steps.Output.All(c => c < 128), "ASCII only");
            // CSV and TSV still cannot hold a report; a bad environment is a usage error.
            Assert.AreEqual(2, (await Run("inverse", "--input", a, "--format", "csv", "--report")).Code);
            Assert.AreEqual(2, (await Run("inverse", "--input", a, "--format", "latex", "--latex-env", "vmatrix")).Code);
            // Like --exact-format, the LaTeX options do not change other formats.
            Assert.AreEqual((await Run("inverse", "--input", a)).Output, (await Run("inverse", "--input", a, "--latex-env", "pmatrix", "--latex-document")).Output);
            Assert.Contains("--latex-env bmatrix|pmatrix", (await Run("--help")).Output);
            Assert.Contains("A latex report is a complete .tex file", (await Run("--help")).Output);
        }
        finally { folder.Delete(true); }
    }
}
