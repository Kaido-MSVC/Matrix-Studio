using System.Text.Json;
using System.Text.RegularExpressions;
using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

/// <summary>
/// v0.6.0 in the GUI: char-poly and exact eigen statuses, output names, step explanations and messages in three
/// languages, radical cells under "Exact results", Use as A/B, version-4 workspaces and the history.
/// </summary>
[TestClass]
public sealed class V060Tests
{
    private static readonly LocalText En = new("en"), Zh = new("zh"), Ja = new("ja");

    private static string[][] Parse(string text) => text.Split('\n').Select(row => row.Split(',')).ToArray();

    private static CalculationResult Exact(string operation, string a, bool steps = false) =>
        MatrixEngine.Calculate(new CalculationRequest { Operation = operation, Mode = ArithmeticMode.Exact, A = Parse(a), ShowSteps = steps });

    /// <summary>The eight cases of the report's example table, then a cubic factor and a larger mixed case.</summary>
    private static readonly string[] Examples =
    [
        "2,1\n1,2", "1,2,3\n0,4,5\n0,0,6", "3,1,1\n1,3,1\n1,1,3", "2,1\n0,2", "1,1\n1,0", "0,-1\n1,0", "2,1,0\n1,2,1\n0,1,2",
        "0,0,1\n1,0,1\n0,1,0"
    ];

    [TestMethod]
    public void StatusesAndNames()
    {
        Assert.AreEqual("可對角化：A = PDP⁻¹", OperationText.Status("diagonalizable", Zh));
        Assert.AreEqual("在 ℂ 上可對角化（有非實數特徵值，在 ℝ 上不可對角化）", OperationText.Status("diagonalizable-complex", Zh));
        Assert.AreEqual("不可對角化：有特徵值的幾何重數小於代數重數", OperationText.Status("not-diagonalizable", Zh));
        foreach (string status in new[] { "diagonalizable", "diagonalizable-complex", "not-diagonalizable" })
        {
            Assert.AreNotEqual(status, OperationText.Status(status, En));
            Assert.AreNotEqual(OperationText.Status(status, En), OperationText.Status(status, Ja));
        }
        Assert.AreEqual("特徵多項式 p(λ) = det(λI − A)", OperationText.OutputName("p(λ)", "char-poly", Zh));
        Assert.AreEqual("代數重數 alg", OperationText.OutputName("alg", "eigen", Zh));
        Assert.AreEqual("幾何的重複度 geo", OperationText.OutputName("geo", "eigen", Ja));
        Assert.AreEqual("特徵空間 E1，λ = (1+√5)/2", OperationText.OutputName("E1", "eigen", Zh, "(1+√5)/2"));
        Assert.AreEqual("Eigenspace E12", OperationText.OutputName("E12", "eigen", En));
        Assert.AreEqual("未分解的因式 q1(λ)", OperationText.OutputName("q1(λ)", "eigen", Zh));
        Assert.AreEqual("近似特徵值 λ≈", OperationText.OutputName("λ≈", "eigen", Zh));
        Assert.AreEqual("P（特徵向量為各行）", OperationText.OutputName("P", "eigen", Zh));
        // Other operations keep their names: P of LU, E1 nowhere else.
        Assert.AreEqual("P", OperationText.OutputName("P", "lu", Zh));
        Assert.AreEqual("E1", OperationText.OutputName("E1", "rref", Zh));
        Assert.AreEqual("特徵多項式", Zh.Operation("char-poly"));
        Assert.AreEqual("固有多項式", Ja.Operation("char-poly"));
    }

    [TestMethod]
    public void StepsAreExplainedInEveryLanguage()
    {
        // Every step of the examples (and of char-poly in both modes): Chinese and Japanese texts have no English words
        // (formulas, matrix names and RREF aside), and no step falls back to the English description.
        var results = Examples.Select(a => Exact("eigen", a, true))
            .Concat(Examples.Select(a => Exact("char-poly", a, true)))
            .Append(MatrixEngine.Calculate(new CalculationRequest { Operation = "char-poly", Mode = ArithmeticMode.Float, A = Parse("1,2\n3,4.5"), ShowSteps = true }))
            .Append(MatrixEngine.Calculate(new CalculationRequest
            {
                Operation = "eigen", Mode = ArithmeticMode.Exact, A = Parse("1,1\n1,0"), ShowSteps = true, IntegerBasis = true
            }))
            .ToArray();
        var allowed = new Regex(@"det|tr|[A-Z]+(?![a-z])|[A-Za-z]{1,2}(?![A-Za-z])");
        int count = 0;
        foreach (var result in results)
            foreach (var step in result.Steps)
            {
                count++;
                foreach (var language in new[] { Zh, Ja })
                {
                    string shown = OperationText.Step(step, "eigen", language);
                    Assert.IsFalse(Regex.IsMatch(allowed.Replace(shown, ""), "[A-Za-z]"), shown);
                }
                if (step.Kind is StepKind.CharPolyTerm or StepKind.SyntheticDivision or StepKind.QuadraticRoots or StepKind.Diagonalize)
                    Assert.AreNotEqual(step.Description, OperationText.Step(step, "eigen", Zh), step.Description);
            }
        Assert.IsGreaterThan(150, count);
        // Some texts in full.
        var sym3 = Exact("eigen", "2,1,0\n1,2,1\n0,1,2", true).Steps;
        string Zh_(string reading) => OperationText.Step(sym3.First(s => s.Reading == reading), "eigen", Zh);
        Assert.AreEqual("λI − A：特徵多項式 p(λ) = det(λI − A)", Zh_("matrix"));
        Assert.AreEqual("展開項 (λI − A)[1,1]·C[1,1] = (λ − 2) · (−1)^(1+1) · ((λ − 2)·(λ − 2) − (−1)·(−1)) = λ³ − 6λ² + 11λ − 6。下方為 M[1,1]：刪去第 1 列、第 1 行後的子矩陣", Zh_("term"));
        // The snapshot of a term is named; text-only steps have none.
        Assert.AreEqual("M[1,1] =", OperationText.SnapshotName(sym3.First(s => s.Reading == "term")));
        Assert.IsNull(OperationText.SnapshotName(sym3.First(s => s.Reading == "matrix")));
        foreach (var reading in new[] { "polynomial", "trace", "determinant", "quadratic", "factored", "PD" })
            Assert.IsFalse(MatrixFiles.ShowsSnapshot(sym3.First(s => s.Reading == reading)), reading);
        Assert.IsTrue(MatrixFiles.ShowsSnapshot(sym3.First(s => s.Reading == "AP")));
        Assert.AreEqual("各項相加：p(λ) = λ³ − 6λ² + 10λ − 4", Zh_("polynomial"));
        Assert.AreEqual("驗算：tr(A) = 6 = −c₁", Zh_("trace"));
        Assert.AreEqual("驗算：det(A) = 4 = (−1)³c₃", Zh_("determinant"));
        Assert.AreEqual("綜合除法，λ = 2（三列依序為係數、乘積、和，最後的和是餘數 0）：λ³ − 6λ² + 10λ − 4 = (λ − 2)(λ² − 4λ + 2)", Zh_("root"));
        Assert.AreEqual("二次公式：λ² − 4λ + 2 = 0: Δ = b² − 4ac = 8, λ = 2±√2", Zh_("quadratic"));
        Assert.AreEqual("因式分解：p(λ) = (λ − 2)(λ² − 4λ + 2)", Zh_("factored"));
        Assert.AreEqual("E1：A − λI，λ = 2+√2", Zh_("shift"));
        Assert.AreEqual("E3 是 E1 的共軛：每個元素的 √d 換成 −√d（複數時就是 i 換成 −i）", Zh_("conjugate"));
        Assert.AreEqual("PD = AP（即上一步的矩陣），因此 A = PDP⁻¹", Zh_("PD"));
        StringAssert.StartsWith(Zh_("free-variable"), "自由變數 x");
        var repeated = Exact("eigen", "0,0,0\n0,2,1\n0,0,2", true).Steps.First(s => s.Reading == "factored");
        Assert.AreEqual("Factored: p(λ) = (λ − 2)²λ", OperationText.Step(repeated, "eigen", En));
    }

    [TestMethod]
    public void MessagesAreTranslated()
    {
        string[] messages =
        [
            "Exact eigenvalues support at most 32 × 32 matrices.", "The characteristic polynomial supports at most 64 × 64 matrices.",
            "Some eigenvalues are roots of a factor of degree 3 or more; they are shown as decimal approximations, without eigenvectors.",
            "P and D are not shown: some eigenvalues have no exact form.",
            "The characteristic polynomial could not be split into square-free factors within 16,384 bits.",
            "Floating-point characteristic polynomial coefficients are unreliable for large or ill-conditioned matrices.",
            "Some approximations λ≈ are shown with fewer digits: only those digits are proven.",
            "Some approximations λ≈ could not be confirmed; treat them as rough estimates.",
            "Some factors q(λ) divide p(λ) more than once; λ≈ lists each of their roots once.",
            "Some roots of the factors q(λ) could not be approximated; λ≈ leaves them out.",
            "Whether every eigenvalue is real was decided from approximations.",
            "No prime suitable for the exact root search was found.",
            "Step limit reached (256 cells per snapshot, 150 snapshots).",
            "A matrix cell is not valid numeric data.", "Unsupported workspace data.", "Invalid workspace matrix dimensions or cell size.",
            "Invalid workspace settings."
        ];
        foreach (string message in messages)
        {
            Assert.AreEqual(message, OperationText.Message(message, En), message);
            Assert.AreNotEqual(message, OperationText.Message(message, Zh), message);
            Assert.AreNotEqual(message, OperationText.Message(message, Ja), message);
        }
        // What Core writes: the warnings of the examples, a cubic factor, a factor twice, digits fewer than asked.
        var results = Examples.Select(a => Exact("eigen", a))
            .Append(Exact("eigen", "0,0,1,0,0,0\n1,0,1,0,0,0\n0,1,0,0,0,0\n0,0,0,0,0,1\n0,0,0,1,0,1\n0,0,0,0,1,0"))
            .Append(MatrixEngine.Calculate(new CalculationRequest { Operation = "eigen", Mode = ArithmeticMode.Exact, A = Parse("0,0,1\n1,0,1\n0,1,0"), Precision = 17 }))
            .Append(MatrixEngine.Calculate(new CalculationRequest { Operation = "char-poly", Mode = ArithmeticMode.Float, A = Parse("1,2\n3,4") }));
        foreach (string warning in results.SelectMany(r => r.Warnings))
            CollectionAssert.Contains(messages, warning);
        var error = Assert.ThrowsExactly<ArgumentException>(() =>
            Exact("eigen", string.Join("\n", Enumerable.Range(0, 33).Select(i => string.Join(",", Enumerable.Repeat("1", 33))))));
        CollectionAssert.Contains(messages, error.Message);
        // The input checks before Calculate use the same texts.
        Assert.AreEqual("精確特徵值最多支援 32 × 32 的矩陣。", OperationText.SizeProblem("eigen", ArithmeticMode.Exact, 33, Zh));
        Assert.IsNull(OperationText.SizeProblem("eigen", ArithmeticMode.Float, 33, Zh));
        Assert.AreEqual("特徵多項式最多支援 64 × 64 的矩陣。", OperationText.SizeProblem("char-poly", ArithmeticMode.Float, 65, Zh));
        Assert.IsNull(OperationText.SizeProblem("char-poly", ArithmeticMode.Exact, 64, Zh));
        Assert.IsTrue(OperationText.ShowsIntegerBasis("eigen", ArithmeticMode.Exact));
        Assert.IsFalse(OperationText.ShowsIntegerBasis("eigen", ArithmeticMode.Float));
    }

    [TestMethod]
    public void RadicalCellsAndPolynomials()
    {
        // Radicals, complex values, λ and ≈ are shown as written in both settings, with no other form.
        foreach (string cell in new[] { "(1+√5)/2", "-√3/3", "(1-i√3)/2", "i/2", "λ-1/2", "≈1.3247", "2+√2", "i" })
            foreach (bool repeating in new[] { false, true })
                Assert.AreEqual(new ExactText.Shown(cell, null), ExactText.Cell(cell, repeating, Zh), cell);
        Assert.AreEqual(new ExactText.Shown("0.(3)", "= 1/3"), ExactText.Cell("1/3", true, Zh));
        // p(λ) as a polynomial; repeating decimals for its coefficients are the caller's choice.
        Assert.AreEqual("λ³ − 6λ² + 11λ − 6", ExactFormat.Polynomial(["1", "-6", "11", "-6"], true));
        Assert.AreEqual("λ^2 - (3/2)λ + 1/2", ExactFormat.Polynomial(["1", "-3/2", "1/2"], false));
        Assert.AreEqual("λ² − 1.5λ + 0.5", ExactFormat.Polynomial(["1", "-1.5", "0.5"], true));
        Assert.AreEqual("−λ + 1.5E-05", ExactFormat.Polynomial(["-1", "1.5E-05"], true));
        Assert.AreEqual("(1.5E-05)λ − 2", ExactFormat.Polynomial(["1.5E-05", "-2"], true));
        Assert.AreEqual("λ¹²", ExactFormat.Polynomial([.. Enumerable.Repeat("0", 13).Select((c, i) => i == 0 ? "1" : c)], true));
        Assert.AreEqual("0", ExactFormat.Polynomial(["0", "0"], true));
        Assert.IsTrue(MatrixFiles.IsPolynomialOutput(Exact("char-poly", "1,2\n3,4").Outputs[0]));
        Assert.IsFalse(MatrixFiles.IsPolynomialOutput(Exact("rank", "1,2\n3,4").Outputs[0]));
    }

    [TestMethod]
    public void UseAsAOrBOnlyForRationalMatrices()
    {
        var fib = Exact("eigen", "1,1\n1,0");
        foreach (string name in new[] { "λ", "E1", "E2", "P", "D" })
        {
            var item = fib.Outputs.Single(o => o.Name == name);
            Assert.IsFalse(item.CanReuse, name);
            Assert.AreEqual("含根式或複數，不能送回 A／B（A、B 只接受有理數）。", OperationText.ReuseNote("eigen", item, Zh), name);
        }
        var cubic = Exact("eigen", "0,0,1\n1,0,1\n0,1,0");
        Assert.AreEqual("近似值不能送回 A／B。", OperationText.ReuseNote("eigen", cubic.Outputs.Single(o => o.Name == "λ≈"), Zh));
        Assert.IsNull(OperationText.ReuseNote("eigen", cubic.Outputs.Single(o => o.Name == "q1(λ)"), Zh));
        // Rational eigenspaces, P and D can be used; rational λ, alg, geo and p(λ) are not offered and need no note.
        var r22 = Exact("eigen", "2,1\n1,2");
        foreach (string name in new[] { "E1", "E2", "P", "D" })
        {
            var item = r22.Outputs.Single(o => o.Name == name);
            Assert.IsTrue(item.CanReuse, name);
            Assert.IsNull(OperationText.ReuseNote("eigen", item, Zh), name);
        }
        foreach (string name in new[] { "p(λ)", "λ", "alg", "geo" })
            Assert.IsNull(OperationText.ReuseNote("eigen", r22.Outputs.Single(o => o.Name == name), Zh), name);
        Assert.IsTrue(Exact("eigen", "0,-1\n1,0").Outputs.Where(o => o.Name.StartsWith('E')).All(o => !o.CanReuse));
    }

    [TestMethod]
    public void WorkspaceVersion4()
    {
        string[][] a = [["1", "1"], ["1", "0"]];
        Assert.AreEqual(4, WorkspaceViewModel.VersionFor("eigen", a, a, "1", ArithmeticMode.Exact));
        Assert.AreEqual(4, WorkspaceViewModel.VersionFor("char-poly", a, a, "1", ArithmeticMode.Exact));
        Assert.AreEqual(4, WorkspaceViewModel.VersionFor("char-poly", a, a, "1", ArithmeticMode.Float));
        Assert.AreEqual(1, WorkspaceViewModel.VersionFor("eigen", a, a, "1", ArithmeticMode.Float));
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor("eigen", [["pi"]], a, "1", ArithmeticMode.Float));
        Assert.AreEqual(3, WorkspaceViewModel.VersionFor("minor", a, a, "1", ArithmeticMode.Exact));
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "eigen.matrixstudio");
            WorkspaceViewModel.SaveWorkspace(path, new(4, a, a, "exact", "eigen",
                new("1", "2", "3", "3", "0", "1", "", "1e-12", true, IntegerBasis: true)));
            var loaded = WorkspaceViewModel.ReadWorkspace(path);
            Assert.AreEqual((4, "eigen", "exact", true, true), (loaded.Version, loaded.Operation, loaded.Mode, loaded.Options!.ShowSteps, loaded.Options.IntegerBasis));
            // Versions 1 to 3 still open; 6 is refused (5 is v0.7.0's, see V070Tests).
            foreach (int version in new[] { 1, 2, 3 })
            {
                File.WriteAllText(path, File.ReadAllText(path).Replace("\"Version\": 4", $"\"Version\": {version}"));
                Assert.AreEqual(version, WorkspaceViewModel.ReadWorkspace(path).Version);
                File.WriteAllText(path, File.ReadAllText(path).Replace($"\"Version\": {version}", "\"Version\": 4"));
            }
            File.WriteAllText(path, File.ReadAllText(path).Replace("\"Version\": 4", "\"Version\": 7"));
            Assert.ThrowsExactly<InvalidDataException>(() => WorkspaceViewModel.ReadWorkspace(path));
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public async Task HistoryKeepsRadicalResults()
    {
        var model = new WorkspaceViewModel();
        // A radical, complex and approximate result with steps: kept, counted, exported and read back as written.
        var request = new CalculationRequest
        {
            Operation = "eigen", Mode = ArithmeticMode.Exact, ShowSteps = true,
            A = Parse("1,1,0,0,0,0,0\n1,0,0,0,0,0,0\n0,0,0,-1,0,0,0\n0,0,1,0,0,0,0\n0,0,0,0,0,0,1\n0,0,0,0,1,0,1\n0,0,0,0,0,1,0")
        };
        var result = await model.CalculateAsync(request);
        var entry = model.History[0];
        Assert.AreSame(result, entry.Result);
        long cells = result.Outputs.Sum(o => o.Cells.Sum(row => (long)row.Length)) +
                     result.Steps.Sum(s => s.Snapshot.Cells.Sum(row => (long)row.Length)) + 49;
        Assert.AreEqual(cells, WorkspaceViewModel.HistoryCells(entry));
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            // The report (TXT, JSON) and each output (CSV, JSON) keep the exact text.
            string json = Path.Combine(folder.FullName, "report.json");
            MatrixFiles.WriteText(json, MatrixFiles.FormatReport(entry.Result, "json"), true);
            using var document = JsonDocument.Parse(File.ReadAllText(json));
            var outputs = document.RootElement.GetProperty("Outputs");
            foreach (var (output, index) in entry.Result.Outputs.Select((o, i) => (o, i)))
            {
                var cellsBack = outputs[index].GetProperty("Cells").Deserialize<string[][]>()!;
                CollectionAssert.AreEqual(output.Cells.SelectMany(r => r).ToArray(), cellsBack.SelectMany(r => r).ToArray(), output.Name);
            }
            string txt = MatrixFiles.FormatReport(entry.Result, "txt");
            StringAssert.Contains(txt, "(1+√5)/2");
            StringAssert.Contains(txt, "≈1.324717957");
            StringAssert.Contains(txt, "p(λ) = λ^7 - ");
            var e1 = entry.Result.Outputs.Single(o => o.Name == "E1");
            foreach (string format in new[] { "csv", "json" })
            {
                string file = Path.Combine(folder.FullName, "e1." + format);
                MatrixFiles.WriteText(file, MatrixFiles.Format(e1.Cells, format), true);
                if (format == "json")
                    CollectionAssert.AreEqual(e1.Cells.SelectMany(r => r).ToArray(),
                        JsonSerializer.Deserialize<string[][]>(File.ReadAllText(file))!.SelectMany(r => r).ToArray());
                // Importing takes numbers and expressions: a radical file is refused with a message, never read as other values.
                var refused = Assert.ThrowsExactly<ArgumentException>(() => MatrixFiles.Load(file));
                StringAssert.StartsWith(refused.Message, "Row 1, column 1: Unexpected character");
            }
            // A rational eigenspace exports and imports as it is.
            var e = Exact("eigen", "2,1\n1,2").Outputs.Single(o => o.Name == "E1");
            string rational = Path.Combine(folder.FullName, "e.csv");
            MatrixFiles.WriteText(rational, MatrixFiles.Format(e.Cells, "csv"), true);
            CollectionAssert.AreEqual(e.Cells.SelectMany(r => r).ToArray(), MatrixFiles.Load(rational).SelectMany(r => r).ToArray());
        }
        finally { folder.Delete(true); }
        // Further large results push this one out by the 100,000-cell limit, as any other.
        static string[][] Square(int n) => Enumerable.Range(0, n).Select(r => Enumerable.Range(0, n).Select(c => r == c ? "2" : "1").ToArray()).ToArray();
        for (int i = 0; i < 3; i++) await model.CalculateAsync(new CalculationRequest { Operation = "trace", A = Square(200) });
        Assert.IsFalse(model.History.Any(h => h.Request == request));
        Assert.IsLessThanOrEqualTo(WorkspaceViewModel.HistoryCellLimit, model.History.Sum(WorkspaceViewModel.HistoryCells));
    }
}
