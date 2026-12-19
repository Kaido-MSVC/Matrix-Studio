using System.Text.RegularExpressions;
using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

/// <summary>
/// v0.9.0 in the GUI: the parameter found in the inputs, the cases of a result, their steps and messages in three
/// languages, what can be reused, and version-7 workspaces.
/// </summary>
[TestClass]
public sealed class V090Tests
{
    private static readonly LocalText En = new("en"), Zh = new("zh"), Ja = new("ja");

    private static string[][] Parse(string text) => text.Split('\n').Select(row => row.Split(',')).ToArray();

    private static CalculationResult Run(string operation, string a, string b = "1", bool steps = false, string scalar = "2") =>
        MatrixEngine.Calculate(new CalculationRequest
        {
            Operation = operation, Mode = ArithmeticMode.Exact, A = Parse(a), B = Parse(b), ShowSteps = steps, Scalar = scalar, Exponent = -1
        });

    private static string Square(int size, string first) =>
        string.Join("\n", Enumerable.Range(0, size).Select(r => string.Join(",", Enumerable.Range(0, size).Select(c => r == c ? r == 0 ? first : "1" : "0"))));

    private const string Circulant = "k,1,1\n1,k,1\n1,1,k";

    /// <summary>Every operation with cases, its special values rational, irrational, of higher degree and absent.</summary>
    private static readonly (string Operation, string A, string B)[] Examples =
    [
        ("determinant", Circulant, "1"), ("rank", Circulant, "1"), ("rank", "k,1,0\n0,1,1", "1"), ("rank", "k^2+1,0\n0,1", "1"), ("rank", "k^3-k-1,0\n0,1", "1"),
        ("rank", "k,0,0\n0,k-1,0\n0,0,0", "1"), ("rank", "k,0,1\n0,1,0", "1"), ("rank", "k,k-1\n0,0", "1"),("inverse", Circulant, "1"), ("inverse", "k^2-2,0\n0,1", "1"), ("power", "k,1\n1,k", "1"),
        ("ref", Circulant, "1"), ("rref", "k,1\n1,k", "1"), ("rref", "k^2+1,1\n0,1", "1"), ("solve", Circulant, "1\n1\n1"), ("solve", "k,1\n1,k", "1\nk"),
        ("solve", "k^3-k-1,0\n0,1", "0\n1"), ("null-space", Circulant, "1"), ("independence", Circulant, "1"), ("independence", "k,0\n0,k^2-2", "1"),
        ("char-poly", Circulant, "1"), ("quadratic-form", "1,k\nk,4", "1"), ("quadratic-form", "k,1,0\n1,k,1\n0,1,k", "1"), ("quadratic-form", "k,k\nk,k", "1"),
        ("quadratic-form", "1,k\nk,k^2+1", "1"), ("quadratic-form", "k,1\n2,1", "1"), ("quadratic-form", "-k,0\n0,-k^2", "1"), ("substitute", Circulant, "1")
    ];

    [TestMethod]
    public void ParameterInTheInputs()
    {
        (string Text, bool Stops)? Hint(string operation, string a, string b = "1", string scalar = "1", ArithmeticMode mode = ArithmeticMode.Exact) =>
            OperationText.ParameterHint(operation, mode, Parse(a), Parse(b), scalar, Zh);
        Assert.AreEqual(("參數：k", false), Hint("determinant", Circulant));
        Assert.AreEqual(("參數：t", false), Hint("scale", "1,2", scalar: "t+1"));
        Assert.AreEqual(("參數：k。A 中的參數會換成代入值。", false), Hint("substitute", Circulant));
        Assert.AreEqual(("只能使用一個參數，但同時出現 k 與 t。", true), Hint("multiply", "k", "t"));
        Assert.AreEqual(("這個運算不支援參數 k，請先用「代入參數值」。", true), Hint("eigen", Circulant));
        Assert.IsTrue(Hint("determinant", Square(9, "k"))!.Value.Stops);
        Assert.IsFalse(Hint("quadratic-form", Square(6, "k"))!.Value.Stops);
        Assert.IsTrue(Hint("quadratic-form", Square(7, "k"))!.Value.Stops);
        // Nothing without one, in a cell that is not used, in floating point, or for a name and a typing error.
        Assert.IsNull(Hint("determinant", "1,2\n3,4"));
        Assert.IsNull(Hint("determinant", "1,2\n3,4", "k", "k"));
        Assert.IsNull(Hint("determinant", Circulant, mode: ArithmeticMode.Float));
        Assert.IsNull(Hint("determinant", "pi,k+\n1,2"));
        // What the hint stops, Core refuses.
        foreach (string operation in MatrixEngine.Operations.Where(MatrixEngine.RequiresA))
            foreach (int size in new[] { 2, 7, 9 })
            {
                string a = Square(size, "k");
                if (Hint(operation, a, a)!.Value.Stops) Assert.Throws<ArgumentException>(() => Run(operation, a, a), $"{operation} {size}");
            }
    }

    [TestMethod]
    public void CasesSayWhenAndWhat()
    {
        string[] Conditions(string operation, string a, LocalText text, string b = "1")
        {
            var result = Run(operation, a, b);
            return [.. result.Cases.Select(item => $"{OperationText.Condition(result.Parameters[0], item, text)}: {OperationText.CaseStatus(item, text)}")];
        }
        CollectionAssert.AreEqual(new[] { "k ≠ 1, k ≠ −2: 可逆", "k = 1: 奇異（不可逆）", "k = −2: 奇異（不可逆）" }, Conditions("inverse", Circulant, Zh));
        Assert.AreEqual("k³ − k − 1 = 0 (k ≈ 1.324717957): Singular (no inverse)", Conditions("rank", "k^3-k-1,0\n0,1", En)[1]);
        StringAssert.Contains(Conditions("independence", Circulant, Zh)[1], "只列出其中一組");
        StringAssert.StartsWith(Conditions("solve", Circulant, Ja, "1\n1\n1")[0], "k ≠ 1, k ≠ −2: ");

        var rank = OperationText.CaseTable(Run("rank", Circulant), "rank", Zh)!.Value;
        CollectionAssert.AreEqual(new[] { "k 的範圍", "秩", "矩陣" }, rank.Header);
        CollectionAssert.AreEqual(new[] { "k ≠ 1, k ≠ −2", "3", "可逆" }, rank.Rows[0]);
        Assert.HasCount(2, OperationText.CaseTable(Run("rank", "k,0,0\n0,k,1"), "rank", Zh)!.Value.Header);
        Assert.IsNull(OperationText.CaseTable(Run("inverse", Circulant), "inverse", Zh));

        var form = Run("quadratic-form", "1,k\nk,4");
        var regions = OperationText.CaseTable(form, "quadratic-form", Zh)!.Value;
        CollectionAssert.AreEqual(new[] { "k ∈ (−∞, −2)", "不定" }, regions.Rows[0]);
        CollectionAssert.AreEqual(new[] { "正定：k ∈ (−2, 2)", "負定：沒有這樣的實數 k" }, OperationText.DefiniteSummary(form, Zh).ToArray());
        var always = Run("quadratic-form", "1,k\nk,k^2+1");
        Assert.AreEqual("所有實數 k", OperationText.CaseTable(always, "quadratic-form", Zh)!.Value.Rows.Single()[0]);

        Assert.AreEqual("det(A) = (k − 1)²(k + 2)", OperationText.FactoredDeterminant(Run("determinant", Circulant).Outputs[0]));
        Assert.IsNull(OperationText.FactoredDeterminant(Run("determinant", "1,2\n3,4").Outputs[0]));
        // Every status and output name of the cases is translated.
        foreach (var (operation, a, b) in Examples)
            foreach (var item in Run(operation, a, b).Cases ?? [])
            {
                if (item.Status != "") Assert.AreNotEqual(OperationText.CaseStatus(item, En), OperationText.CaseStatus(item, Zh), $"{operation} {item.Status}");
                foreach (var output in item.Outputs)
                    Assert.AreNotEqual(OperationText.OutputTitle(output, operation, En, mode: ArithmeticMode.Exact),
                        OperationText.OutputTitle(output, operation, Zh, mode: ArithmeticMode.Exact), $"{operation} {output.Name}");
            }
    }

    [TestMethod]
    public void PolynomialOutputsAreReused()
    {
        foreach (var (operation, a, b) in Examples)
        {
            var result = Run(operation, a, b);
            foreach (var output in result.Outputs.Concat((result.Cases ?? []).SelectMany(item => item.Outputs)))
                if (output.CanReuse)
                {
                    MatrixEngine.Calculate(new CalculationRequest { Operation = "transpose", Mode = ArithmeticMode.Exact, A = output.Cells });
                    Assert.IsNull(OperationText.ReuseNote(operation, output, Zh, "k"), $"{operation} {output.Name}");
                }
                else if (!MatrixFiles.IsPolynomialOutput(output))
                    Assert.IsNotNull(OperationText.ReuseNote(operation, output, Zh, "k"), $"{operation} {output.Name}");
        }
        var inverse = Run("inverse", "k^2-2,0\n0,1").Cases[0].Outputs[0];
        Assert.AreEqual("分母含有 k，或次數超過輸入上限，不能送回 A／B。", OperationText.ReuseNote("inverse", inverse, Zh, "k"));
    }

    [TestMethod]
    public void StepsAreExplainedInEveryLanguage()
    {
        var allowed = new Regex(@"RREF|det|tr|[A-Z]+(?![a-z])|[A-Za-z]{1,2}(?![A-Za-z])");
        var seen = new HashSet<string>();
        foreach (var (operation, a, b) in Examples)
            foreach (var step in Run(operation, a, b, true).Steps)
            {
                if (step.Kind is StepKind.ParameterCase or StepKind.Substitution) seen.Add(step.Reading);
                // "C[1,1] ← A row 1 · B column 1" is in English in every language since v0.1.0.
                foreach (var language in step.Kind == StepKind.ProductCell ? [] : new[] { Zh, Ja })
                {
                    string shown = OperationText.Step(step, operation, language);
                    Assert.IsFalse(Regex.IsMatch(allowed.Replace(shown, ""), "[A-Za-z]"), $"{operation} {step.Kind} {step.Reading}: {shown}");
                    if (step.Kind == StepKind.ParameterCase)
                        Assert.IsFalse(shown.Contains('^') || shown.Contains('-'), $"{operation} {step.Reading}: {shown}");
                }
                if (OperationText.SignTable(step, Zh) is { } table)
                {
                    Assert.HasCount(table.Cells.Length, table.Labels);
                    Assert.AreEqual("二次型", table.Labels[^1]);
                    Assert.IsTrue(table.Cells[^1].All(cell => cell.Length >= 2 && !cell.Any(char.IsAsciiLetter)), string.Join(" ", table.Cells[^1]));
                }
            }
        string[] readings =
        [
            "value", "assume", "determinant", "minor", "unchanged", "roots", "no-real-root", "candidates", "same", "roots-status",
            "symmetric-part", "leading-minors", "all-minors", "minor-roots", "sign-table", "endpoint", "regions"
        ];
        CollectionAssert.IsSubsetOf(readings, seen.ToArray(), "missing: " + string.Join(", ", readings.Except(seen)));
        CollectionAssert.IsSubsetOf(seen.ToArray(), readings, "new: " + string.Join(", ", seen.Except(readings)));

        string[] Texts(string operation, string a, string reading) =>
            [.. Run(operation, a, steps: true).Steps.Where(s => s.Reading == reading).Select(s => OperationText.Step(s, operation, Zh))];
        Assert.AreEqual("結論：k ∈ (−∞, −2)：不定；k = −2：半正定；k ∈ (−2, 2)：正定；k = 2：半正定；k ∈ (2, ∞)：不定", Texts("quadratic-form", "1,k\nk,4", "regions").Single());
        Assert.AreEqual("順序主子式：Δ₁ = 1、Δ₂ = −k² + 4", Texts("quadratic-form", "1,k\nk,4", "leading-minors").Single());
        Assert.AreEqual("k = 2", Texts("substitute", Circulant, "value").Single());
    }

    [TestMethod]
    public void MessagesAreTranslated()
    {
        string[] warnings = [.. Examples.SelectMany(e => Run(e.Operation, e.A, e.B, true).Warnings).Distinct()];
        Assert.IsNotEmpty(warnings);
        string Described(Exception error, LocalText language) => ExpressionText.Find(error) is { } detail
            ? ExpressionText.Describe(detail, language, message => OperationText.Message(message, language) ?? message)
            : OperationText.Message(error.Message, language) ?? error.Message;
        ArgumentException[] refusals =
        [
            .. new[] { ("eigen", "k"), ("determinant", Square(9, "k")), ("quadratic-form", Square(7, "k")), ("quadratic-form", "k^3-k-1,0\n0,1"), ("determinant", "k,t\n1,1") }
                .Select(x => Assert.Throws<ArgumentException>(() => Run(x.Item1, x.Item2)))
        ];
        foreach (var error in warnings.Select(warning => new ArgumentException(warning)).Concat(refusals))
            foreach (var language in new[] { Zh, Ja })
                Assert.IsFalse(Regex.IsMatch(Described(error, language), "[a-z]{4,}"), Described(error, language));
        // No exact answer is a notice; a wrong input stays an error.
        Assert.IsTrue(OperationText.IsNotice(Assert.Throws<ArgumentException>(() => Run("quadratic-form", "k^3-k-1,0\n0,1"))));
        Assert.IsFalse(OperationText.IsNotice(Assert.Throws<ArgumentException>(() => Run("inverse", "k,k\nk,k"))));
        Assert.AreEqual("k² + 1 沒有實根，因此對實數 k 恆不為 0。", OperationText.Message(Run("rank", "k^2+1,0\n0,1").Warnings.First(OperationText.IsRemark), Zh));
    }

    [TestMethod]
    public void WorkspaceVersion7()
    {
        string[][] a = [["2", "1"], ["1", "2"]], k = [["k", "1"], ["1", "2"]];
        foreach (string operation in MatrixEngine.Operations)
            foreach (var mode in new[] { ArithmeticMode.Exact, ArithmeticMode.Float })
            {
                Assert.AreEqual(operation == "substitute", WorkspaceViewModel.VersionFor(operation, a, a, "1", mode) == 7, $"{operation} {mode}");
                Assert.AreEqual(7, WorkspaceViewModel.VersionFor(operation, k, a, "1", mode));
                Assert.AreEqual(7, WorkspaceViewModel.VersionFor(operation, a, k, "1", mode));
                Assert.AreEqual(7, WorkspaceViewModel.VersionFor(operation, a, a, "2k", mode));
            }
        // Names, errors and text are no parameter.
        Assert.AreNotEqual(7, WorkspaceViewModel.VersionFor("add", [["pi", "sqrt(2)"]], [["e", "abc"]], "1", ArithmeticMode.Float));
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "k.matrixstudio");
            var options = new WorkspaceOptions("t+1", "2", "3", "3", "0", "1", "7", "1e-9", true);
            WorkspaceViewModel.SaveWorkspace(path, new(7, k, a, "exact", "substitute", options));
            var loaded = WorkspaceViewModel.ReadWorkspace(path);
            Assert.AreEqual((7, "substitute", "exact", options), (loaded.Version, loaded.Operation, loaded.Mode, loaded.Options!));
            CollectionAssert.AreEqual(k[0], loaded.A[0]);
            File.WriteAllText(path, File.ReadAllText(path).Replace("\"Version\": 7", "\"Version\": 8"));
            Assert.AreEqual("Unsupported workspace data.", Assert.ThrowsExactly<InvalidDataException>(() => WorkspaceViewModel.ReadWorkspace(path)).Message);
        }
        finally { folder.Delete(true); }
    }
}
