using System.Text.RegularExpressions;
using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

/// <summary>
/// v0.8.0 in the GUI: places, modes, sizes and hints of the new operations and exact modes, what can be reused, output
/// names, steps and messages in three languages, and version-6 workspaces.
/// </summary>
[TestClass]
public sealed class V080Tests
{
    private static readonly LocalText En = new("en"), Zh = new("zh"), Ja = new("ja");

    private static string[][] Parse(string text) => text.Split('\n').Select(row => row.Split(',')).ToArray();

    private static CalculationResult Run(string operation, string a, string b = "1", bool steps = false, ArithmeticMode mode = ArithmeticMode.Exact) =>
        MatrixEngine.Calculate(new CalculationRequest { Operation = operation, Mode = mode, A = Parse(a), B = Parse(b), ShowSteps = steps, Scalar = "1/2" });

    private static string Square(int rows, int columns) =>
        string.Join("\n", Enumerable.Range(0, rows).Select(r => string.Join(",", Enumerable.Range(0, columns).Select(c => r == c ? "1" : "0"))));

    private const string Dependent = "1,2,0\n1,2,1\n0,0,1", Cubic = "2,1,0\n1,0,1\n0,1,1", Golden = "1,1\n1,0", Shear = "1,1\n0,1";

    /// <summary>An example of every exact operation that is new, with each of its levels and special cases.</summary>
    private static readonly (string Operation, string A, string B)[] Examples =
    [
        ("qr", "1,1,0\n1,0,1\n0,1,1", "1"), ("qr", Dependent, "1"), ("qr", "3,0\n4,5", "1"), ("orthogonalize", "1,1\n1,0\n0,1", "1"),
        ("vector-add", "1,2", "3,4"), ("vector-subtract", "1,2", "3,4"), ("vector-scale", "1,2", "1"), ("dot", "1,2", "3,4"),
        ("cross", "1,0,0", "0,1,0"), ("outer", "1,2", "3,4"), ("length", "1,2,3", "1"), ("length", "3,4", "1"), ("normalize", "1,2,3", "1"), ("project", "1,2", "3,4"),
        ("least-squares", "1,0\n1,1\n1,2", "1\n1\n4"), ("least-squares", "1,2\n2,4\n3,6", "1\n2\n4"), ("least-squares", "1,0\n1,1\n1,2", "1,0\n1,2\n4,1"),
        ("pinv", "1,2\n2,4\n3,6", "1"), ("pinv", "0,0\n0,0", "1"), ("projection-matrix", "1,0\n1,1\n1,2", "1"), ("projection-matrix", "0\n0", "1"),
        ("ldlt", "4,2\n2,3", "1"), ("ldlt", "0,1,1\n1,1,0\n1,0,0", "1"), ("ldlt", "1,1,-1\n1,1,-2\n-1,-2,1", "1"), ("cholesky", "2,1\n1,2", "1"), ("cholesky", "4,2\n2,5", "1"),
        ("orth-diag", "2,1,1\n1,2,1\n1,1,2", "1"), ("orth-diag", "2,1,0\n1,2,1\n0,1,2", "1"), ("orth-diag", Golden, "1"), ("orth-diag", Cubic, "1"),
        ("svd", "1,1\n0,1\n1,0", "1"), ("svd", "1,2\n2,4\n3,6", "1"), ("svd", "2,0,0\n0,1,0\n0,0,1", "1"), ("svd", Shear, "1"), ("svd", "1,1,0\n0,1,1\n0,0,1", "1")
    ];

    [TestMethod]
    public void PlacesModesAndSizes()
    {
        static string Before(string[] page, string operation) => page[Array.IndexOf(page, operation) - 1];
        Assert.AreEqual("eigen", Before(MatrixEngine.DecompositionOperations, "orth-diag"));
        Assert.AreEqual("cholesky", Before(MatrixEngine.DecompositionOperations, "ldlt"));
        Assert.AreEqual("least-squares", Before(MatrixEngine.EquationOperations, "projection-matrix"));

        foreach (string operation in OperationText.OrthogonalOperations.Concat(OperationText.NewExactOperations))
        {
            Assert.IsNull(OperationText.ModeProblem(operation, ArithmeticMode.Exact, Zh), operation);
            Assert.AreEqual(operation == "ldlt", OperationText.ModeProblem(operation, ArithmeticMode.Float, Zh) is not null, operation);
            foreach (var language in new[] { En, Zh, Ja }) Assert.AreNotEqual(operation, language.Operation(operation));
        }
        // 32 × 32: the same limit and text as Core, so as the CLI; a floating-point calculation has none here.
        foreach (string operation in new[] { "qr", "orthogonalize", "cholesky", "orth-diag", "svd" })
        {
            Assert.IsNull(OperationText.SizeProblem(operation, ArithmeticMode.Exact, 32, En, 32), operation);
            Assert.IsNull(OperationText.SizeProblem(operation, ArithmeticMode.Float, 33, En, 33), operation);
            string refused = Assert.ThrowsExactly<ArgumentException>(() => Run(operation, Square(33, 33))).Message;
            Assert.AreEqual(refused, OperationText.SizeProblem(operation, ArithmeticMode.Exact, 33, En, 33), operation);
            Assert.AreNotEqual(refused, OperationText.SizeProblem(operation, ArithmeticMode.Exact, 33, Zh, 33), operation);
        }
        Assert.AreEqual("精確的 QR 分解最多支援 32 列、32 行。", OperationText.SizeProblem("qr", ArithmeticMode.Exact, 2, Zh, 33));
        // 64 × 64: Core's message for every exact matrix, translated before v0.8.0.
        foreach (string operation in new[] { "ldlt", "pinv", "projection-matrix", "least-squares" })
        {
            Assert.IsNull(OperationText.SizeProblem(operation, ArithmeticMode.Exact, 64, En, 64), operation);
            string message = Assert.ThrowsExactly<ArgumentException>(() => Run(operation, Square(65, 65), Square(65, 1))).Message;
            Assert.AreNotEqual(message, OperationText.Message(message, Zh) ?? message, operation);
        }
        foreach (string operation in new[] { "qr", "orthogonalize", "svd", "orth-diag", "ldlt", "projection-matrix" })
            Assert.AreNotEqual(OperationText.OrthogonalHint(operation, ArithmeticMode.Exact, En), OperationText.OrthogonalHint(operation, ArithmeticMode.Exact, Zh), operation);
        // The hints of floating point stay.
        foreach (string operation in new[] { "qr", "orthogonalize", "svd", "cholesky", "least-squares" })
            Assert.IsNull(OperationText.OrthogonalHint(operation, ArithmeticMode.Float, Zh), operation);
    }

    [TestMethod]
    public void OnlyRationalOutputsAreReused()
    {
        foreach (var (operation, a, b) in Examples)
            foreach (var output in Run(operation, a, b).Outputs)
            {
                bool rational = output.Cells.All(row => row.All(cell => !ExactText.IsRadical(cell)));
                // Lists of eigenvalues and multiplicities are not offered, as λ and alg of exact eigen (v0.6.0).
                bool list = output.Name is "λ" or "alg" or "λ≈" or "σ²" or "σ²≈";
                Assert.AreEqual(rational && !list, output.CanReuse, $"{operation} {output.Name}");
                Assert.AreEqual(!rational, OperationText.ReuseNote(operation, output, Zh) is not null, $"{operation} {output.Name}");
                if (output.CanReuse)   // what Use as A puts in the editor calculates again
                    MatrixEngine.Calculate(new CalculationRequest { Operation = "transpose", Mode = ArithmeticMode.Exact, A = output.Cells });
            }
        ResultMatrix Output(string operation, string a, string name) => Run(operation, a).Outputs.Single(o => o.Name == name);
        StringAssert.StartsWith(OperationText.ReuseNote("svd", Output("svd", Shear, "σ²"), Zh), "含根式或複數");
        Assert.AreEqual("近似值不能送回 A／B。", OperationText.ReuseNote("orth-diag", Output("orth-diag", Cubic, "λ≈"), Zh));
        Assert.AreEqual("近似值不能送回 A／B。", OperationText.ReuseNote("svd", Output("svd", "1,1,0\n0,1,1\n0,0,1", "σ²≈"), Zh));
    }

    [TestMethod]
    public void OutputNames()
    {
        foreach (var (operation, a, b) in Examples)
            foreach (var output in Run(operation, a, b).Outputs)
            {
                string Title(LocalText language) => OperationText.OutputTitle(output, operation, language, mode: ArithmeticMode.Exact);
                Assert.AreNotEqual(output.Name, Title(Zh), operation);
                Assert.AreNotEqual(Title(En), Title(Zh), $"{operation} {output.Name}");
                Assert.AreNotEqual(Title(En), Title(Ja), $"{operation} {output.Name}");
            }
        Assert.AreEqual("奇異值平方 σ²", OperationText.OutputName("σ²", "svd", Zh, null, ArithmeticMode.Exact));
        Assert.AreEqual("近似的奇異值平方 σ²≈", OperationText.OutputName("σ²≈", "svd", Zh, null, ArithmeticMode.Exact));
        Assert.AreEqual("長度平方 ‖vₖ‖²", OperationText.OutputName("‖v‖²", "qr", Zh, null, ArithmeticMode.Exact));
        // Floating-point results keep the titles of v0.7.0; the new operations have theirs in both modes.
        Assert.AreEqual("Q", OperationText.OutputName("Q", "qr", Zh));
        // v1.0 (ROADMAP item 2): floating-point least squares has the exact mode's title instead of 「特解」.
        Assert.AreEqual("最小平方解 x̂", OperationText.OutputName("solution", "least-squares", Zh));
        Assert.AreEqual(OperationText.OutputName("solution", "least-squares", Ja, null, ArithmeticMode.Exact),
            OperationText.OutputName("solution", "least-squares", Ja));
        Assert.AreEqual(OperationText.OutputName("solution", "least-squares", En, null, ArithmeticMode.Exact),
            OperationText.OutputName("solution", "least-squares", En));
        Assert.AreEqual("Q（單位正交的特徵向量）", OperationText.OutputName("Q", "orth-diag", Zh));
    }

    [TestMethod]
    public void StepsAreExplainedInEveryLanguage()
    {
        // Formulas, matrix names and the names Gram, Schmidt and Cholesky aside, no English words.
        var allowed = new Regex(@"Gram–Schmidt|Cholesky|RREF|LDLᵀ|det|diag|[A-Z]+(?![a-z])|[A-Za-z]{1,2}(?![A-Za-z])");
        StepKind[] own = [StepKind.GramSchmidt, StepKind.LeastSquares, StepKind.FullRank, StepKind.SymmetricFactor, StepKind.OrthogonalDiagonal, StepKind.SingularValue];
        var seen = new HashSet<(StepKind, string)>();
        foreach (var (operation, a, b) in Examples)
            foreach (var step in Run(operation, a, b, true).Steps)
            {
                seen.Add((step.Kind, step.Reading ?? ""));
                foreach (var language in new[] { Zh, Ja })
                {
                    string shown = OperationText.Step(step, operation, language);
                    Assert.IsFalse(Regex.IsMatch(allowed.Replace(shown, ""), "[A-Za-z]"), $"{step.Kind} {step.Reading}: {shown}");
                    Assert.IsFalse(Regex.IsMatch(shown, @"v[0-9]|= *$|= *[；，、]"), $"{step.Kind} {step.Reading}: {shown}");
                }
                // A snapshot of a v0.8.0 step says what it is, except where the explanation starts with it.
                if (own.Contains(step.Kind) && MatrixFiles.ShowsSnapshot(step) && step.Reading is not ("rref" or "space" or "U" or "left-null"))
                    Assert.IsNotNull(OperationText.SnapshotName(step), $"{step.Kind} {step.Reading}");
            }
        foreach (var expected in new[]
        {
            (StepKind.GramSchmidt, "vector"), (StepKind.GramSchmidt, "dependent"), (StepKind.GramSchmidt, "normalize"), (StepKind.GramSchmidt, "R"),
            (StepKind.LeastSquares, "normal"), (StepKind.LeastSquares, "particular"), (StepKind.LeastSquares, "null-space"), (StepKind.LeastSquares, "minimum-norm"),
            (StepKind.LeastSquares, "projection"), (StepKind.LeastSquares, "error"),
            (StepKind.FullRank, "rref"), (StepKind.FullRank, "C"), (StepKind.FullRank, "F"), (StepKind.FullRank, "inverse-C"), (StepKind.FullRank, "inverse-F"),
            (StepKind.FullRank, "pinv"), (StepKind.FullRank, "P"),
            (StepKind.SymmetricFactor, "order"), (StepKind.SymmetricFactor, "L"), (StepKind.SymmetricFactor, "unit"), (StepKind.SymmetricFactor, "cholesky"),
            (StepKind.OrthogonalDiagonal, "P"), (StepKind.OrthogonalDiagonal, "vector"), (StepKind.OrthogonalDiagonal, "normalize"), (StepKind.OrthogonalDiagonal, "V"),
            (StepKind.OrthogonalDiagonal, "D"), (StepKind.OrthogonalDiagonal, "axes"), (StepKind.OrthogonalDiagonal, "unsplit"),
            (StepKind.SingularValue, "gram"), (StepKind.SingularValue, "characteristic"), (StepKind.SingularValue, "space"), (StepKind.SingularValue, "V"),
            (StepKind.SingularValue, "sigma"), (StepKind.SingularValue, "U"), (StepKind.SingularValue, "left-null"), (StepKind.SingularValue, "complete"),
            (StepKind.SingularValue, "Sigma"), (StepKind.SingularValue, "sigma2")
        }) Assert.Contains(expected, seen);

        // Some texts in full.
        string Text(string operation, string a, string reading, string b = "1", int skip = 0) =>
            OperationText.Step(Run(operation, a, b, true).Steps.Where(s => s.Reading == reading).Skip(skip).First(), operation, Zh);
        Assert.AreEqual("v₂ = a₂ − (1/2)v₁、‖v₂‖² = 3/2", Text("qr", "1,1,0\n1,0,1\n0,1,1", "vector", skip: 1));
        Assert.AreEqual("a₂ = 2v₁：與前面的行相依，略過", Text("qr", Dependent, "dependent"));
        Assert.AreEqual("AᵀA 為奇異矩陣：x₀ 是 x₂ 取 0 的解", Text("least-squares", "1,2\n2,4\n3,6", "particular", "1\n2\n4"));
        Assert.AreEqual("L = M√D：M 的第 k 行乘以 √dₖ；√d₁ = √2、√d₂ = √6/2", Text("cholesky", "2,1\n1,2", "cholesky"));
        Assert.AreEqual("主軸形式，x = Qy：q = xᵀAx = (2+√2)y₁² + 2y₂² + (2−√2)y₃²", Text("orth-diag", "2,1,0\n1,2,1\n0,1,2", "axes"));
        Assert.AreEqual("σₖ = √λₖ：σ₁ = √3、σ₂ = 1", Text("svd", "1,1\n0,1\n1,0", "sigma"));
        Assert.AreEqual("v₂ =", OperationText.SnapshotName(Run("qr", "1,1\n0,1", steps: true).Steps.Where(s => s.Reading == "vector").Skip(1).First()));
    }

    [TestMethod]
    public void MessagesAreTranslated()
    {
        string Refused(string operation, string a, string b = "1", ArithmeticMode mode = ArithmeticMode.Exact) =>
            Assert.ThrowsExactly<ArgumentException>(() => Run(operation, a, b, mode: mode)).Message;
        // From Core itself, so a changed text fails here.
        string[] messages =
        [
            .. Examples.SelectMany(e => Run(e.Operation, e.A, e.B, true).Warnings),
            .. Run("qr", "1,2,3\n2,4,6").Warnings,
            Refused("qr", "0,0\n0,0"), Refused("orthogonalize", "0"), Refused("normalize", "0,0"), Refused("project", "1,2", "0,0"),
            Refused("ldlt", "1,2\n3,4"), Refused("ldlt", "0,1\n1,0"), Refused("orth-diag", "1,2\n3,4"), Refused("orth-diag", "1,2\n3,4", mode: ArithmeticMode.Float),
            Refused("cholesky", "1,2\n3,4"), Refused("cholesky", "1,1\n1,1"), Refused("cholesky", "-1,0\n0,-1"), Refused("cholesky", "-1,0\n0,0"),
            Refused("cholesky", "1,2\n2,1"), Refused("cholesky", "1,2\n2,1", mode: ArithmeticMode.Float), Refused("cholesky", "1,2\n3,4", mode: ArithmeticMode.Float),
            // Core has no small example that reaches the search limit (LdltTests checks the text with a limit of 0).
            "The search for an order of the pivots stopped at its limit (4096 pivot sets) without deciding whether A has an LDLᵀ factorization with symmetric row and column swaps; it may still have one. quadratic-form diagonalizes A by congruence (PᵀAP = D), adding rows where swaps are not enough."
        ];
        foreach (string message in messages)
        {
            foreach (var language in new[] { Zh, Ja })
            {
                string? shown = OperationText.Message(message, language);
                Assert.IsNotNull(shown, message);
                Assert.AreNotEqual(message, shown);
                Assert.IsFalse(Regex.IsMatch(shown.Replace("Cholesky", ""), "[a-z]{4,}"), shown);
            }
            // The English window names operations as its list does, not by the CLI codes.
            Assert.IsFalse(Regex.IsMatch(OperationText.Message(message, En)!, "ldlt|quadratic-form|eigen gives"), message);
        }
        Assert.AreEqual("第 2、3 行與前面的行相依，已略過；Q 有 1 行。", OperationText.Message(Run("qr", "1,2,3\n2,4,6").Warnings.Single(), Zh));
        Assert.AreEqual("Cholesky 分解需要對稱正定矩陣，但 A 為不定（n₊ = 1、n₋ = 1、n₀ = 0）。若只用對稱對調就足夠，可以改用「LDLᵀ 分解」；「二次型與正定性」會列出慣性指數。",
            OperationText.Message(Refused("cholesky", "1,2\n2,1"), Zh));
    }

    [TestMethod]
    public void WorkspaceVersion6()
    {
        string[][] a = [["2", "1"], ["1", "2"]];
        foreach (string operation in MatrixEngine.Operations)
            foreach (var mode in new[] { ArithmeticMode.Exact, ArithmeticMode.Float })
            {
                // Exactly what v0.7.0 does not calculate: the three new operations, and the exact modes it lacked.
                bool expected = operation is "orth-diag" or "ldlt" or "projection-matrix" || mode == ArithmeticMode.Exact && operation is
                    "qr" or "orthogonalize" or "svd" or "cholesky" or "least-squares" or "pinv" or "vector-add" or "vector-subtract" or "vector-scale" or
                    "dot" or "cross" or "outer" or "length" or "normalize" or "project";
                Assert.AreEqual(expected, WorkspaceViewModel.VersionFor(operation, a, a, "1", mode) == 6, $"{operation} {mode}");
            }
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "svd.matrixstudio");
            var options = new WorkspaceOptions("1/3", "2", "3", "3", "0", "1", "7", "1e-9", true);
            WorkspaceViewModel.SaveWorkspace(path, new(6, a, [["pi"]], "exact", "svd", options));
            var loaded = WorkspaceViewModel.ReadWorkspace(path);
            Assert.AreEqual((6, "svd", "exact", options), (loaded.Version, loaded.Operation, loaded.Mode, loaded.Options!));
            CollectionAssert.AreEqual(a[1], loaded.A[1]);
            string saved = File.ReadAllText(path);
            foreach (int version in new[] { 1, 2, 3, 4, 5 })
            {
                File.WriteAllText(path, saved.Replace("\"Version\": 6", $"\"Version\": {version}"));
                Assert.AreEqual(version, WorkspaceViewModel.ReadWorkspace(path).Version);
            }
            foreach (int version in new[] { 0, 8 })
            {
                File.WriteAllText(path, saved.Replace("\"Version\": 6", $"\"Version\": {version}"));
                Assert.AreEqual("Unsupported workspace data.", Assert.ThrowsExactly<InvalidDataException>(() => WorkspaceViewModel.ReadWorkspace(path)).Message);
            }
        }
        finally { folder.Delete(true); }
    }
}
