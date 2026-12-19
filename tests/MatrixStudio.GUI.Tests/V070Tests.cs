using System.Text.RegularExpressions;
using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

/// <summary>
/// v0.7.0 in the GUI: modes, sizes and hints of the five operations, formulas with Unicode indices, the eigenvalue
/// table of jordan, the standard form, what can be reused or exported, steps and messages in three languages, and
/// version-5 workspaces.
/// </summary>
[TestClass]
public sealed class V070Tests
{
    private static readonly LocalText En = new("en"), Zh = new("zh"), Ja = new("ja");
    private static readonly string[] New = ["quadratic-form", "min-poly", "jordan", "power-formula", "matrix-exp"];

    private static string[][] Parse(string text) => text.Split('\n').Select(row => row.Split(',')).ToArray();

    private static CalculationResult Run(string operation, string a, bool steps = false, ArithmeticMode mode = ArithmeticMode.Exact, bool integer = false) =>
        MatrixEngine.Calculate(new CalculationRequest { Operation = operation, Mode = mode, A = Parse(a), ShowSteps = steps, IntegerBasis = integer });

    private static ResultMatrix Output(CalculationResult result, string name) => result.Outputs.Single(o => o.Name == name);

    private const string Blocks = "3,1,0,0\n0,3,0,0\n0,0,3,0\n0,0,0,2";          // 3 (blocks 2, 1), 2 (block 1)
    private const string Rotation = "1,-2\n2,1";                                 // 1 ± 2i
    private const string Fibonacci = "1,1\n1,0";
    private const string Cubic = "0,0,2\n1,0,0\n0,1,0";                          // λ³ − 2
    // λ⁴ − 10λ² + 1 twice (irreducible, but it may factor further as far as the program knows).
    private const string Quartic = "0,0,0,-1,0,0,0,0\n1,0,0,0,0,0,0,0\n0,1,0,10,0,0,0,0\n0,0,1,0,0,0,0,0\n0,0,0,0,0,0,0,-1\n0,0,0,0,1,0,0,0\n0,0,0,0,0,1,0,10\n0,0,0,0,0,0,1,0";
    private const string TwoCubics = "0,0,2,0,0,0\n1,0,0,0,0,0\n0,1,0,0,0,0\n0,0,0,0,0,2\n0,0,0,1,0,0\n0,0,0,0,1,0";
    private const string Nilpotent = "0,1,0\n0,0,1\n0,0,0";
    private const string ComplexBlocks = "0,-1,1,0\n1,0,0,1\n0,0,0,-1\n0,0,1,0"; // ±i, each with a block of size 2

    private static readonly string[] Examples = [Blocks, Rotation, Fibonacci, Cubic, Quartic, TwoCubics, Nilpotent, ComplexBlocks, "1/2,1\n0,1/3", "0,1\n0,0", "2,0\n0,2"];

    [TestMethod]
    public void ModesAndSizes()
    {
        foreach (string operation in New)
        {
            bool exactOnly = operation is "min-poly" or "jordan" or "power-formula";
            // A pure function of operation and mode: any order of choosing them gives the same answer, and going back to
            // exact mode always clears it.
            Assert.IsNull(OperationText.ModeProblem(operation, ArithmeticMode.Exact, Zh), operation);
            Assert.AreEqual(exactOnly ? "此運算須使用精確分數模式。" : null, OperationText.ModeProblem(operation, ArithmeticMode.Float, Zh), operation);
            foreach (var language in new[] { En, Ja })
                Assert.AreEqual(exactOnly, OperationText.ModeProblem(operation, ArithmeticMode.Float, language) is not null, operation);
            bool limited = exactOnly || operation == "matrix-exp";
            Assert.IsNull(OperationText.SizeProblem(operation, ArithmeticMode.Exact, 32, Zh), operation);
            Assert.AreEqual(limited, OperationText.SizeProblem(operation, ArithmeticMode.Exact, 33, Zh) is not null, operation);
            if (limited)
            {
                // The same text as Core's own refusal.
                string a = string.Join("\n", Enumerable.Repeat(string.Join(",", Enumerable.Repeat("1", 33)), 33));
                var error = Assert.ThrowsExactly<ArgumentException>(() => Run(operation, a));
                Assert.AreEqual(error.Message, OperationText.SizeProblem(operation, ArithmeticMode.Exact, 33, En));
            }
            foreach (var language in new[] { En, Zh, Ja }) Assert.AreNotEqual(operation, language.Operation(operation));
        }
        Assert.IsNull(OperationText.SizeProblem("matrix-exp", ArithmeticMode.Float, 1000, Zh));
        // The operations that need floating point keep their text (svd has an exact mode since v0.8.0; angle stays).
        Assert.AreEqual("此運算須使用浮點數模式。", OperationText.ModeProblem("angle", ArithmeticMode.Exact, Zh));
        Assert.IsNull(OperationText.ModeProblem("angle", ArithmeticMode.Float, Zh));
        Assert.IsNull(OperationText.ModeProblem("svd", ArithmeticMode.Exact, Zh));
        Assert.AreEqual("A = PJP⁻¹，J 為上 Jordan 區塊。", OperationText.Hint("jordan", Zh));
        Assert.IsNull(OperationText.Hint("lu", Zh));
        Assert.IsTrue(OperationText.ShowsIntegerBasis("jordan", ArithmeticMode.Exact));
        Assert.IsFalse(OperationText.ShowsIntegerBasis("jordan", ArithmeticMode.Float));
    }

    [TestMethod]
    public void FormulasUseUnicodeIndices()
    {
        string Formula(CalculationResult result) => OperationText.Formula(result.Outputs[0].Name, result.Outputs[0].Factors, false);
        Assert.AreEqual("3ᵏG₁ + C(k,1)·3ᵏ⁻¹N₁ + 2ᵏG₂", Formula(Run("power-formula", "2,0,0\n0,3,1\n0,0,3")));
        Assert.AreEqual("0ᵏG₁ + C(k,1)·0ᵏ⁻¹N₁ + C(k,2)·0ᵏ⁻²N₁²", Formula(Run("power-formula", Nilpotent)));
        string golden = Formula(Run("power-formula", Fibonacci));
        StringAssert.Contains(golden, "((1+√5)/2)ᵏG");
        StringAssert.Contains(golden, "((1-√5)/2)ᵏG");
        Assert.AreEqual("e(cos(2) X₁ − sin(2) Y₁)", Formula(Run("matrix-exp", Rotation)));
        string[] terms = ["1 2 3", "3 0 2", "4 1/2 1", "12 -1 1", "5 1/2 √3/2 √3", "7 0 1 1"];
        Assert.AreEqual("e²(G₁ + N₁ + N₁²/2!) + G₃ + N₃ + e^(1/2)·G₄ + e⁻¹G₁₂ + e^(1/2)(cos(√3/2) X₅ − √3 sin(√3/2) Y₅) + cos(1) X₇ − sin(1) Y₇",
            OperationText.Formula("e^A", terms, false));
        Assert.AreEqual("(0.5)ᵏG₁ + C(k,1)·(0.5)ᵏ⁻¹N₁", OperationText.Formula("A^k", ["1 1/2 2"], true));
        Assert.AreEqual("eᴬ", OperationText.FunctionName("e^A"));
    }

    [TestMethod]
    public void EigenvalueTableAndTitles()
    {
        var jordan = Run("jordan", Blocks);
        string[] Rows(CalculationResult result) => [.. OperationText.EigenvalueRows(result, true).Select(row => string.Join(" | ", row))];
        // Core's order; the zeros that fill up blocks are left out.
        CollectionAssert.AreEquivalent(new[] { "3 | 3 | 2 | 2, 1", "2 | 1 | 1 | 1" }, Rows(jordan));
        CollectionAssert.AreEqual(Output(jordan, "λ").Display.Select(r => r[0]).ToArray(), OperationText.EigenvalueRows(jordan, true).Select(r => r[0]).ToArray());
        // No exact form: λ≈ with their blocks and J, no P. Block sizes unknown: only λ and alg.
        var cubic = Run("jordan", Cubic);
        Assert.HasCount(3, Rows(cubic));
        Assert.IsTrue(Rows(cubic).All(row => row.StartsWith('≈') && row.EndsWith(" | 1 | 1 | 1")));
        Assert.IsFalse(cubic.Outputs.Any(o => o.Name == "P"));
        var unknown = Run("jordan", Quartic);
        if (!unknown.Outputs.Any(o => o.Name == "blocks")) Assert.HasCount(2, OperationText.EigenvalueColumns(unknown));

        var power = Run("power-formula", Blocks);
        string Title(CalculationResult result, string operation, string name, LocalText language) =>
            OperationText.OutputName(name, operation, language, OperationText.EigenvalueOf(result, name, language));
        string first = Output(power, "λ").Cells[0][0];
        Assert.AreEqual($"G₁（λ = {first}）", Title(power, "power-formula", "G1", Zh));
        Assert.AreEqual($"G₁ (λ = {first})", Title(power, "power-formula", "G1", En));
        var rotation = Run("matrix-exp", Rotation);
        Assert.AreEqual("X₁（λ₁ = 1+2i、λ₂ = 1−2i）", Title(rotation, "matrix-exp", "X1", Zh));
        Assert.AreEqual("Y₁ (λ₁ = 1+2i, λ₂ = 1−2i)", Title(rotation, "matrix-exp", "Y1", En));
        var unit = Run("matrix-exp", "0,-1\n1,0");
        StringAssert.Contains(Title(unit, "matrix-exp", "X1", En), "λ₁ = i, λ₂ = −i");
        // E1 of eigen and P of LU keep their names.
        Assert.AreEqual("3", OperationText.EigenvalueOf(Run("eigen", "3,0\n0,3"), "E1", Zh));
        Assert.AreEqual("P", OperationText.OutputName("P", "lu", Zh));
    }

    [TestMethod]
    public void StandardFormAndStatuses()
    {
        var form = Run("quadratic-form", "2,1\n1,2");
        Assert.AreEqual("q = 2y₁² + (3/2)y₂²", OperationText.StandardForm(OperationText.StandardFormSource(form)!, false));
        Assert.AreEqual("q = 2y₁² + 1.5y₂²", OperationText.StandardForm(OperationText.StandardFormSource(form)!, true));
        Assert.IsNull(OperationText.StandardFormSource(Run("quadratic-form", "2,1\n1,2", mode: ArithmeticMode.Float)));
        Assert.IsNull(OperationText.StandardFormSource(Run("eigen", "2,1\n1,2")));
        var options = new LatexOptions();
        string latex = LatexExport.StandardForm(OperationText.StandardFormSource(form)!, options).Text;
        StringAssert.Contains(latex, "q = 2 y_{1}^{2} + \\frac{3}{2} y_{2}^{2}");
        StringAssert.Contains(LatexExport.StandardForm(OperationText.StandardFormSource(Run("quadratic-form", "0,0\n0,-1"))!, options).Text, "= -y_{");
        foreach (string status in new[] { "positive-definite", "positive-semidefinite", "negative-definite", "negative-semidefinite", "indefinite", "zero" })
            foreach (var language in new[] { En, Zh, Ja })
                Assert.AreNotEqual(status, OperationText.Status(status, language));
        Assert.AreEqual("正定", OperationText.Status(form.Status, Zh));
        // The table as LaTeX: each column of it, in one snippet or one document.
        var columns = OperationText.EigenvalueColumns(Run("jordan", Blocks));
        Assert.HasCount(4, LatexExport.Snippet(columns, "jordan", ArithmeticMode.Exact, options).Text.Split('\n').Where(line => line.StartsWith('%')).ToArray());
        string document = LatexExport.Document(columns, "jordan", ArithmeticMode.Exact, options).Text;
        Assert.AreEqual((4, 4, 1), (Regex.Count(document, @"\\\["), Regex.Count(document, @"\\\]"), Regex.Count(document, @"\\end\{document\}")));
    }

    [TestMethod]
    public void FormulasAndRadicalsAreNotReused()
    {
        var preferences = new Preferences();
        foreach (var (operation, a) in new[] { ("power-formula", Fibonacci), ("matrix-exp", Fibonacci), ("matrix-exp", Rotation) })
        {
            var result = Run(operation, a);
            var formula = result.Outputs[0];
            Assert.IsTrue(MatrixFiles.IsFormulaOutput(formula));
            Assert.IsFalse(formula.CanReuse);
            Assert.AreEqual("公式不能送回 A／B，也不能匯出為 CSV 或 TSV。", OperationText.ReuseNote(operation, formula, Zh));
            CollectionAssert.AreEquivalent(new[] { "json", "txt", "tex" }, OperationText.ExportFormats(formula, preferences));
            foreach (string format in new[] { "csv", "tsv" })
            {
                string problem = OperationText.ExportProblem(formula, format)!;
                Assert.AreNotEqual(problem, OperationText.Message(problem, Zh));
                Assert.AreNotEqual(problem, OperationText.Message(problem, Ja));
            }
            Assert.IsNull(OperationText.ExportProblem(formula, "tex"));
        }
        // Matrices with square roots, complex values or ≈ are not reused, but can be saved as text, as in v0.6.0.
        var golden = Output(Run("power-formula", Fibonacci), "G1");
        Assert.IsFalse(golden.CanReuse);
        StringAssert.StartsWith(OperationText.ReuseNote("power-formula", golden, Zh), "含根式或複數");
        CollectionAssert.AreEqual(preferences.ExportFormats(), OperationText.ExportFormats(golden, preferences));
        Assert.IsNull(OperationText.ExportProblem(golden, "csv"));
        var approximate = Output(Run("jordan", Cubic), "J");
        Assert.IsFalse(approximate.CanReuse);
        Assert.AreEqual("近似值不能送回 A／B。", OperationText.ReuseNote("jordan", approximate, Zh));
        foreach (string name in new[] { "J", "P" })
        {
            var rational = Output(Run("jordan", Blocks), name);
            Assert.IsTrue(rational.CanReuse, name);
            Assert.IsNull(OperationText.ReuseNote("jordan", rational, Zh), name);
        }
    }

    [TestMethod]
    public void StepsAreExplainedInEveryLanguage()
    {
        // Formulas, matrix names and the names Jordan, Sylvester and Krylov aside, no English words.
        var allowed = new Regex(@"Jordan|Sylvester|Krylov|cos|sin|det|[A-Z]+(?![a-z])|[A-Za-z]{1,2}(?![A-Za-z])");
        StepKind[] own = [StepKind.MinimalExponent, StepKind.JordanRanks, StepKind.JordanChain, StepKind.SpectralTerm];
        var seen = new HashSet<(StepKind, string)>();
        foreach (string operation in New)
            foreach (string a in Examples.Concat(["2,1\n1,2", "0,1\n1,0", "-2,1\n1,-2", "1,2\n4,3"]))
            {
                CalculationResult result;
                try { result = Run(operation, a, true, integer: true); }
                catch (ArgumentException e)
                {
                    Assert.AreNotEqual(e.Message, OperationText.Message(e.Message, Zh));
                    Assert.IsNotNull(OperationText.Message(e.Message, Zh), e.Message);
                    continue;
                }
                foreach (string warning in result.Warnings)
                {
                    Assert.IsNotNull(OperationText.Message(warning, Zh), warning);
                    Assert.AreNotEqual(warning, OperationText.Message(warning, Zh), warning);
                    Assert.AreNotEqual(warning, OperationText.Message(warning, Ja), warning);
                }
                foreach (var output in result.Outputs.Where(o => !MatrixEngine.IsScalarOutput(operation, o)))
                    Assert.IsFalse(string.IsNullOrWhiteSpace(OperationText.OutputName(output.Name, operation, Zh)), output.Name);
                foreach (var step in result.Steps)
                {
                    seen.Add((step.Kind, step.Reading ?? ""));
                    foreach (var language in new[] { Zh, Ja })
                    {
                        string shown = OperationText.Step(step, operation, language);
                        Assert.IsFalse(Regex.IsMatch(allowed.Replace(shown, ""), "[A-Za-z]"), $"{step.Kind} {step.Reading}: {shown}");
                    }
                    if (own.Contains(step.Kind) && step.Reading is not ("formula" or "power"))
                        Assert.AreNotEqual(OperationText.Step(step, operation, En), OperationText.Step(step, operation, Ja), $"{step.Kind} {step.Reading}");
                }
            }
        // Every reading Core writes was met (krylov and factor-ranks of unknown sizes need a factor that may split).
        foreach (var expected in new[]
        {
            (StepKind.Congruence, "minors"), (StepKind.Congruence, "eliminate"), (StepKind.Congruence, "standard-form"), (StepKind.Congruence, "add"),
            (StepKind.MinimalExponent, "factor"), (StepKind.MinimalExponent, "ranks"), (StepKind.MinimalExponent, "krylov"), (StepKind.MinimalExponent, "minimal"),
            (StepKind.JordanRanks, "shift"), (StepKind.JordanRanks, "ranks"), (StepKind.JordanRanks, "conjugate"), (StepKind.JordanRanks, "factor"),
            (StepKind.JordanRanks, "factor-ranks"), (StepKind.JordanChain, "chain"), (StepKind.Diagonalize, "chains"), (StepKind.Diagonalize, "J"),
            (StepKind.Diagonalize, "J-approximate"), (StepKind.Diagonalize, "PJ"), (StepKind.SpectralTerm, "projection"), (StepKind.SpectralTerm, "nilpotent"),
            (StepKind.SpectralTerm, "conjugate"), (StepKind.SpectralTerm, "conjugate-nilpotent"), (StepKind.SpectralTerm, "real"),
            (StepKind.SpectralTerm, "imaginary"), (StepKind.SpectralTerm, "check"), (StepKind.SpectralTerm, "formula"), (StepKind.SpectralTerm, "power"),
            (StepKind.SpectralTerm, "series")
        }) Assert.Contains(expected, seen);

        // Some texts in full.
        var jordan = Run("jordan", "3,1\n0,3", true).Steps;
        string Text(IEnumerable<CalculationStep> steps, string reading, string operation) => OperationText.Step(steps.First(s => s.Reading == reading), operation, Zh);
        Assert.AreEqual("λ₁ = 3，代數重數 2：N₁ = A − λ₁I", Text(jordan, "shift", "jordan"));
        Assert.AreEqual("λ₁ 的第 1 條鏈，長度 2：N₁²v = 0、N₁v ≠ 0；N₁v、v 放在 P 的第 1～2 行", Text(jordan, "chain", "jordan"));
        Assert.AreEqual("PJ = AP（即上一步的矩陣），因此 A = PJP⁻¹", Text(jordan, "PJ", "jordan"));
        var form = Run("quadratic-form", "2,1\n1,2", true).Steps;
        Assert.AreEqual("順序主子式：Δ₁ = 2、Δ₂ = 3；全部為正，因此正定（Sylvester 判準）", Text(form, "minors", "quadratic-form"));
        Assert.AreEqual("配方，x = Py（P 見結果）：PᵀAP = D，q = 2y₁² + (3/2)y₂²；y₁ = x₁ + (1/2)x₂、y₂ = x₂；規範型 z₁² + z₂²", Text(form, "standard-form", "quadratic-form"));
        // The rows of the rank tables; every other snapshot is a matrix.
        CollectionAssert.AreEqual(new[] { "k", "N₁ᵏ 的秩", "大小 ≥ k 的區塊數", "大小 = k 的區塊數" }, OperationText.RowLabels(jordan.First(s => s.Reading == "ranks"), Zh));
        CollectionAssert.AreEqual(new[] { "k", "f₁(A)ᵏ 的秩" }, OperationText.RowLabels(Run("min-poly", "3,1\n0,3", true).Steps.First(s => s.Reading == "ranks"), Zh));
        Assert.IsNull(OperationText.RowLabels(jordan.First(s => s.Reading == "chain"), Zh));
        // The matrix and the formula of e^A.
        Assert.AreEqual("矩陣指數 eᴬ", OperationText.OutputTitle(Run("matrix-exp", Nilpotent).Outputs[0], "matrix-exp", Zh));
        Assert.AreEqual("eᴬ 的公式", OperationText.OutputTitle(Run("matrix-exp", "1,0\n0,2").Outputs[0], "matrix-exp", Zh));
        var series = Run("matrix-exp", Nilpotent, true).Steps;
        Assert.AreEqual("A³ = 0，所以 eᴬ = I + A + A²/2!", Text(series, "series", "matrix-exp"));
    }

    [TestMethod]
    public void MessagesAreTranslated()
    {
        string[] messages =
        [
            "This operation requires exact mode.", "A is not symmetric; the quadratic form uses (A + Aᵀ)/2.",
            "Some eigenvalues are close to the tolerance; whether they count as zero, and so the result, depends on it.",
            "The minimal polynomial supports at most 32 × 32 matrices.", "The Jordan form supports at most 32 × 32 matrices.",
            "The formula of a matrix power supports at most 32 × 32 matrices.", "The exact matrix exponential supports at most 32 × 32 matrices.",
            "P is not shown: some eigenvalues have no exact form.",
            "J and the block sizes are not shown: p(λ) has a repeated factor of degree 4 or more that may factor further.",
            "A formula for the matrix power needs eigenvalues with an exact form, but some are roots of a factor of degree 3 or more. Use power with a fixed exponent.",
            "The exact matrix exponential needs eigenvalues with an exact form, but some are roots of a factor of degree 3 or more. Use floating-point mode.",
            "The formula uses 0^0 = 1.", "The formula holds for k ≥ 2, with 0^0 = 1.", "The formula holds for k ≥ 31, with 0^0 = 1.",
            "Arithmetic produced an out-of-range result."
        ];
        foreach (string message in messages)
        {
            // The window writes 0⁰ in English too; the messages of Core (TXT, LaTeX, JSON) stay ASCII.
            Assert.AreEqual(message.Replace("0^0", "0⁰"), OperationText.Message(message, En), message);
            foreach (var language in new[] { Zh, Ja })
            {
                Assert.IsNotNull(OperationText.Message(message, language), message);
                Assert.AreNotEqual(message, OperationText.Message(message, language), message);
            }
        }
        Assert.AreEqual("公式適用於 k ≥ 2，並約定 0⁰ = 1。", OperationText.Message("The formula holds for k ≥ 2, with 0^0 = 1.", Zh));
        CollectionAssert.Contains(Run("power-formula", Nilpotent).Warnings, "The formula holds for k ≥ 2, with 0^0 = 1.");
        CollectionAssert.Contains(Run("quadratic-form", "1,2\n4,3").Warnings, messages[1]);
        // The numbers of the messages above come from Core itself.
        foreach (var (operation, a) in new[] { ("power-formula", Cubic), ("matrix-exp", Cubic) })
            CollectionAssert.Contains(messages, Assert.ThrowsExactly<ArgumentException>(() => Run(operation, a)).Message);
        Assert.AreEqual(messages[0], Assert.ThrowsExactly<ArgumentException>(() => Run("jordan", Blocks, mode: ArithmeticMode.Float)).Message);
        var overflow = Assert.ThrowsExactly<ArgumentException>(() => Run("matrix-exp", "1000,1\n0,1000", mode: ArithmeticMode.Float));
        Assert.IsNotNull(OperationText.Message(overflow.Message, Zh), overflow.Message);
    }

    [TestMethod]
    public void WorkspaceVersion5()
    {
        string[][] a = [["3", "1"], ["0", "3"]];
        foreach (string operation in New)
            foreach (var mode in new[] { ArithmeticMode.Exact, ArithmeticMode.Float })
                Assert.AreEqual(5, WorkspaceViewModel.VersionFor(operation, a, a, "1", mode), operation);
        // Every other operation keeps 1 to 4, or has 6 (V080Tests); substitute has 7 (V090Tests).
        foreach (string operation in MatrixEngine.Operations.Except([.. New, "substitute"]))
            foreach (var mode in new[] { ArithmeticMode.Exact, ArithmeticMode.Float })
            {
                int expected = OperationText.NeedsV080(operation, mode) ? 6 : operation == "char-poly" || operation == "eigen" && mode == ArithmeticMode.Exact ? 4 : OperationText.IsNew(operation) ? 3 : 1;
                int version = WorkspaceViewModel.VersionFor(operation, a, a, "1", mode);
                Assert.IsTrue(version == expected || expected == 1 && version == 2, $"{operation} {mode}: {version}");
            }
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "jordan.matrixstudio");
            WorkspaceViewModel.SaveWorkspace(path, new(5, a, a, "exact", "jordan", new("1", "2", "3", "3", "0", "1", "", "1e-12", true, IntegerBasis: true)));
            var loaded = WorkspaceViewModel.ReadWorkspace(path);
            Assert.AreEqual((5, "jordan", "exact", true, true), (loaded.Version, loaded.Operation, loaded.Mode, loaded.Options!.ShowSteps, loaded.Options.IntegerBasis));
            CollectionAssert.AreEqual(a[0], loaded.A[0]);
            string saved = File.ReadAllText(path);
            foreach (int version in new[] { 1, 2, 3, 4 })
            {
                File.WriteAllText(path, saved.Replace("\"Version\": 5", $"\"Version\": {version}"));
                Assert.AreEqual(version, WorkspaceViewModel.ReadWorkspace(path).Version);
            }
            // Damaged files are refused, never half loaded: cut off anywhere, missing or wrong fields, uneven rows, deep nesting.
            var damaged = Enumerable.Range(0, saved.Length - 2).Select(length => saved[..length]).ToList();
            foreach (string row in new[] { "null", "[]", "[null]", "[[]]", "[[\"1\"],[\"1\",\"2\"]]", "[[null]]", "[[1]]", "{}", "[[[\"1\"]]]", new string('[', 5000), $"[[\"{new string('1', 10_001)}\"]]" })
                damaged.Add($"{{\"Version\":5,\"A\":{row},\"B\":[[\"1\"]],\"Mode\":\"exact\",\"Operation\":\"jordan\",\"Options\":null}}");
            foreach (var (from, to) in new[] { ("\"jordan\"", "\"no-such\""), ("\"jordan\"", "null"), ("\"exact\"", "\"other\""), ("\"Exponent\": \"2\"", "\"Exponent\": null"),
                                               ("\"Exponent\": \"2\"", $"\"Exponent\": \"{new string('1', 261)}\""), ("\"Version\": 5", "\"Version\": 5000000000"), ("\"Version\": 5", "\"Version\": \"5\"") })
            {
                Assert.Contains(from, saved);
                damaged.Add(saved.Replace(from, to));
            }
            foreach (string text in damaged)
            {
                File.WriteAllText(path, text);
                try
                {
                    WorkspaceViewModel.ReadWorkspace(path);
                    Assert.Fail(text);
                }
                catch (Exception error) when (error is InvalidDataException or System.Text.Json.JsonException) { }
            }
            File.WriteAllText(path, saved.Replace("\"Version\": 5", "\"Version\": 8"));
            Assert.AreEqual("Unsupported workspace data.", Assert.ThrowsExactly<InvalidDataException>(() => WorkspaceViewModel.ReadWorkspace(path)).Message);
        }
        finally { folder.Delete(true); }
    }
}
