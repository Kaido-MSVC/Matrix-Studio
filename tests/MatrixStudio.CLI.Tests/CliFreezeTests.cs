using System.Diagnostics;

namespace MatrixStudio.Cli.Tests;

/// <summary>
/// The command line, frozen in v1.0 (docs/COMPATIBILITY.md, sections 1.1 and 1.2): operation names, option names,
/// default values and exit codes. 1.x may add to these lists, never take from them. The wording of --help and of the
/// messages is not frozen; only that --help names every operation and option.
/// </summary>
[TestClass]
public sealed class CliFreezeTests
{
    private static readonly string[] Operations =
    [
        "add", "subtract", "multiply", "scale", "divide", "power", "matrix-exp", "transpose", "substitute", "inverse", "pinv",
        "determinant", "minor", "cofactor-matrix", "adjugate", "cofactor-expansion", "rank", "trace", "norm", "norm-1", "norm-2",
        "norm-inf", "condition", "hadamard", "kronecker", "zeros", "identity", "ones", "diagonal", "random", "symmetric", "upper",
        "lower", "hilbert", "vector-add", "vector-subtract", "vector-scale", "dot", "outer", "cross", "length", "normalize", "angle",
        "project", "orthogonalize", "subspaces", "null-space", "independence", "span", "basis", "extend-basis", "coordinates",
        "change-of-basis", "lu", "qr", "cholesky", "ldlt", "quadratic-form", "svd", "eigen", "orth-diag", "char-poly", "min-poly",
        "jordan", "power-formula", "solve", "gaussian", "gauss-jordan", "ref", "rref", "least-squares", "projection-matrix", "cramer",
    ];

    private static readonly string[] Options =
    [
        "--input", "--a", "--b", "--batch", "--mode", "--precision", "--tolerance", "--scalar", "--exponent", "--rows", "--columns",
        "--min", "--max", "--seed", "--steps", "--report", "--max-dim", "--yes", "--format", "--output", "--force",
        "--exact-format", "--latex-env", "--latex-document", "--entry", "--expand", "--integer-basis", "--help", "--version",
    ];

    private static async Task<(int Code, string Output, string Error)> Run(params string[] args)
    {
        var start = new ProcessStartInfo(Path.Combine(AppContext.BaseDirectory, "matrixstudio-cli.exe"))
        {
            RedirectStandardOutput = true, RedirectStandardError = true,
            StandardOutputEncoding = System.Text.Encoding.UTF8, StandardErrorEncoding = System.Text.Encoding.UTF8
        };
        foreach (string arg in args) start.ArgumentList.Add(arg);
        using var process = Process.Start(start)!;
        var output = process.StandardOutput.ReadToEndAsync();
        var error = process.StandardError.ReadToEndAsync();
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(30));
        try { await process.WaitForExitAsync(timeout.Token); }
        catch (OperationCanceledException) { process.Kill(); throw; }
        return (process.ExitCode, await output, await error);
    }

    private static DirectoryInfo folder = null!;
    private static string In(string name) => Path.Combine(folder.FullName, name);

    [ClassInitialize]
    public static void Create(TestContext _)
    {
        folder = Directory.CreateTempSubdirectory("matrix-cli-freeze-");
        File.WriteAllText(In("spd.csv"), "2,1,0\n1,2,1\n0,1,2\n");
        File.WriteAllText(In("id.csv"), "1,0,0\n0,1,0\n0,0,1\n");
        File.WriteAllText(In("u.csv"), "1\n2\n3\n");
        File.WriteAllText(In("v.csv"), "0\n1\n1\n");
        File.WriteAllText(In("ind.csv"), "1,0\n0,1\n1,1\n");
        File.WriteAllText(In("big.csv"), "1E200,0,0\n0,1E200,0\n0,0,1E200\n");
        File.WriteAllText(In("singular.csv"), "1,2\n2,4\n");
        File.WriteAllText(In("two.csv"), "1,2\n3,4\n");
        File.WriteAllText(In("none.csv"), "1,1\n1,1\n");
        File.WriteAllText(In("none-b.csv"), "1\n2\n");
        File.WriteAllText(In("bad.csv"), "1,2\n3\n");
        File.WriteAllText(In("batch.json"), """[{ "a": "spd.csv" }]""");
    }

    [ClassCleanup]
    public static void Remove() => folder.Delete(true);

    /// <summary>The arguments that make operation succeed: A is a symmetric positive-definite 3 × 3 unless it needs other.</summary>
    private static string[] ArgumentsFor(string operation) => operation switch
    {
        "zeros" or "identity" or "ones" or "random" or "symmetric" or "upper" or "lower" or "hilbert" => [],
        "diagonal" => ["--input", In("u.csv")],
        "vector-add" or "vector-subtract" or "dot" or "outer" or "cross" or "angle" or "project" => ["--a", In("u.csv"), "--b", In("v.csv")],
        "vector-scale" or "length" or "normalize" => ["--input", In("u.csv")],
        "orthogonalize" or "extend-basis" => ["--input", In("ind.csv")],
        "solve" or "gaussian" or "gauss-jordan" or "least-squares" or "cramer" or "coordinates" or "span" => ["--a", In("spd.csv"), "--b", In("u.csv")],
        "add" or "subtract" or "multiply" or "divide" or "hadamard" or "kronecker" or "change-of-basis" => ["--a", In("spd.csv"), "--b", In("id.csv")],
        "min-poly" or "jordan" or "ldlt" or "power-formula" => ["--input", In("spd.csv"), "--mode", "exact"],
        "substitute" => ["--input", In("spd.csv"), "--mode", "exact", "--scalar", "2"],
        _ => ["--input", In("spd.csv")],
    };

    [TestMethod]
    public async Task EveryOperationNameStillWorks()
    {
        var failed = new List<string>();
        foreach (string operation in Operations)
        {
            var run = await Run([operation, .. ArgumentsFor(operation)]);
            if (run.Code != 0) failed.Add($"{operation}: exit {run.Code}, {run.Error.Trim()}");
        }
        Assert.IsEmpty(failed, string.Join(Environment.NewLine, failed));
    }

    [TestMethod]
    public async Task EveryOptionNameStillWorks()
    {
        string output = In("out.txt");
        var uses = new (string Option, string[] Arguments)[]
        {
            ("--input", ["rank", "--input", In("spd.csv")]),
            ("--a", ["add", "--a", In("spd.csv"), "--b", In("id.csv")]),
            ("--b", ["add", "--a", In("spd.csv"), "--b", In("id.csv")]),
            ("--batch", ["rank", "--batch", In("batch.json")]),
            ("--mode", ["rank", "--input", In("spd.csv"), "--mode", "exact"]),
            ("--precision", ["inverse", "--input", In("spd.csv"), "--precision", "5"]),
            ("--tolerance", ["rank", "--input", In("spd.csv"), "--tolerance", "1e-10"]),
            ("--scalar", ["scale", "--input", In("spd.csv"), "--scalar", "2pi"]),
            ("--exponent", ["power", "--input", In("spd.csv"), "--exponent", "3"]),
            ("--rows", ["zeros", "--rows", "2", "--columns", "4"]),
            ("--columns", ["zeros", "--rows", "2", "--columns", "4"]),
            ("--min", ["random", "--min", "-1", "--max", "1", "--seed", "7"]),
            ("--max", ["random", "--min", "-1", "--max", "1", "--seed", "7"]),
            ("--seed", ["random", "--min", "-1", "--max", "1", "--seed", "7"]),
            ("--steps", ["rref", "--input", In("spd.csv"), "--mode", "exact", "--steps"]),
            ("--report", ["rref", "--input", In("spd.csv"), "--report"]),
            ("--max-dim", ["rank", "--input", In("spd.csv"), "--max-dim", "10"]),
            ("--yes", ["rank", "--input", In("spd.csv"), "--yes"]),
            ("--format", ["inverse", "--input", In("spd.csv"), "--format", "tsv"]),
            ("--output", ["rank", "--input", In("spd.csv"), "--output", output, "--force"]),
            ("--force", ["rank", "--input", In("spd.csv"), "--output", output, "--force"]),
            ("--exact-format", ["inverse", "--input", In("spd.csv"), "--mode", "exact", "--exact-format", "repeating"]),
            ("--latex-env", ["inverse", "--input", In("spd.csv"), "--format", "latex", "--latex-env", "pmatrix"]),
            ("--latex-document", ["inverse", "--input", In("spd.csv"), "--format", "latex", "--latex-document"]),
            ("--entry", ["minor", "--input", In("spd.csv"), "--entry", "2,1"]),
            ("--expand", ["cofactor-expansion", "--input", In("spd.csv"), "--expand", "column:2"]),
            ("--integer-basis", ["null-space", "--input", In("singular.csv"), "--mode", "exact", "--integer-basis"]),
            ("--help", ["--help"]),
            ("--version", ["--version"]),
        };
        CollectionAssert.AreEquivalent(Options, uses.Select(use => use.Option).Distinct().ToArray());
        foreach (var (option, arguments) in uses)
        {
            var run = await Run(arguments);
            Assert.AreEqual(0, run.Code, $"{option}: {run.Error}");
        }
    }

    [TestMethod]
    public async Task DefaultsAreUnchanged()
    {
        // Leaving an option out writes exactly what giving its default writes.
        var defaults = new (string[] Without, string[] Given)[]
        {
            (["inverse", "--input", In("spd.csv")], ["--mode", "float", "--precision", "10", "--tolerance", "1e-12", "--format", "txt"]),
            (["inverse", "--input", In("spd.csv"), "--mode", "exact"], ["--exact-format", "fraction"]),
            (["inverse", "--input", In("spd.csv"), "--format", "latex"], ["--latex-env", "bmatrix"]),
            (["scale", "--input", In("spd.csv")], ["--scalar", "1"]),
            (["power", "--input", In("spd.csv")], ["--exponent", "2"]),
            (["zeros"], ["--rows", "3", "--columns", "3"]),
            (["random", "--seed", "1"], ["--min", "0", "--max", "1"]),
            (["minor", "--input", In("spd.csv")], ["--entry", "1,1"]),
            (["cofactor-expansion", "--input", In("spd.csv")], ["--expand", "row:1"]),
            (["rank", "--input", In("spd.csv")], ["--max-dim", "2000"]),
        };
        foreach (var (without, given) in defaults)
        {
            var plain = await Run(without);
            var explicitly = await Run([.. without, .. given]);
            Assert.AreEqual(0, plain.Code, string.Join(" ", without) + ": " + plain.Error);
            Assert.AreEqual(plain.Output, explicitly.Output, string.Join(" ", given));
        }
    }

    [TestMethod]
    public async Task ExitCodesKeepTheirMeaning()
    {
        string spd = In("spd.csv");
        // 2: the command line itself is wrong, found while reading the arguments. 4: the arguments are well formed, but
        // the calculation does not take them (a range, a size, a place outside the matrix, an expression with no value).
        // As v0.9.0 (COMPATIBILITY section 1.1).
        var cases = new (int Code, string What, string[] Arguments)[]
        {
            (0, "success", ["rank", "--input", spd]),
            (0, "solve without a solution: the status says it", ["solve", "--a", In("none.csv"), "--b", In("none-b.csv"), "--mode", "exact"]),
            (2, "unknown operation", ["imaginary-operation"]),
            (2, "unknown option", ["rank", "--input", spd, "--imaginary"]),
            (2, "--precision not an integer", ["rank", "--input", spd, "--precision", "abc"]),
            (2, "--exponent not an integer", ["power", "--input", spd, "--exponent", "abc"]),
            (2, "--tolerance not a number", ["rank", "--input", spd, "--tolerance", "abc"]),
            (2, "--mode not a known word", ["rank", "--input", spd, "--mode", "symbolic"]),
            (2, "--format not a known word", ["rank", "--input", spd, "--format", "xyz"]),
            (2, "--exact-format not a known word", ["rank", "--input", spd, "--exact-format", "x"]),
            (2, "--latex-env not a known word", ["rank", "--input", spd, "--latex-env", "x"]),
            (2, "--expand not row:I or column:J", ["cofactor-expansion", "--input", spd, "--expand", "x"]),
            (2, "--max-dim out of its range", ["rank", "--input", spd, "--max-dim", "0"]),
            (2, "missing input", ["rank"]),
            (3, "file not found", ["rank", "--input", In("missing.csv")]),
            (3, "file content not readable", ["rank", "--input", In("bad.csv")]),
            (4, "--precision 99", ["rank", "--input", spd, "--precision", "99"]),
            (4, "--precision 0", ["rank", "--input", spd, "--precision", "0"]),
            (4, "--tolerance 1", ["rank", "--input", spd, "--tolerance", "1"]),
            (4, "zeros --rows 0", ["zeros", "--rows", "0"]),
            (4, "zeros --rows 99999", ["zeros", "--rows", "99999"]),
            (4, "hilbert --rows 0", ["hilbert", "--rows", "0"]),
            (4, "random --min above --max", ["random", "--min", "2", "--max", "1"]),
            (4, "minor --entry outside the matrix", ["minor", "--input", spd, "--entry", "9,9"]),
            (4, "cofactor-expansion --expand outside the matrix", ["cofactor-expansion", "--input", spd, "--expand", "row:9"]),
            (4, "--scalar with no value", ["scale", "--input", spd, "--scalar", "abc"]),
            (4, "sizes do not match", ["add", "--a", In("spd.csv"), "--b", In("two.csv")]),
            (4, "not invertible", ["inverse", "--input", In("singular.csv")]),
            (4, "needs exact mode", ["min-poly", "--input", In("spd.csv")]),
            (4, "determinant out of the double range", ["determinant", "--input", In("big.csv")]),
            (4, "several outputs as CSV", ["lu", "--input", In("spd.csv"), "--format", "csv"]),
        };
        // 2 for a large calculation without consent: LimitsTests.LargeCalculationsNeedConsent. 130 (Ctrl+C) is not tested.
        foreach (var (code, what, arguments) in cases)
        {
            var run = await Run(arguments);
            Assert.AreEqual(code, run.Code, $"{what}: {run.Error}");
        }
    }

    [TestMethod]
    public async Task HelpNamesEveryOperationAndOption()
    {
        // Only this is frozen: the wording, order and explanations of --help may change in 1.x.
        var help = await Run("--help");
        Assert.AreEqual(0, help.Code);
        StringAssert.StartsWith(help.Output, "Matrix Studio v");
        foreach (string name in Operations.Concat(Options))
            Assert.IsTrue(System.Text.RegularExpressions.Regex.IsMatch(help.Output, $@"(?<![\w-]){System.Text.RegularExpressions.Regex.Escape(name)}(?![\w-])"), name);
        var version = await Run("--version");
        Assert.AreEqual(0, version.Code);
        StringAssert.StartsWith(version.Output, "Matrix Studio v");
    }
}
