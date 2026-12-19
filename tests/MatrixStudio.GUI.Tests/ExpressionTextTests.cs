using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

[TestClass]
public sealed class ExpressionTextTests
{
    private static readonly LocalText English = new("en"), Chinese = new("zh"), Japanese = new("ja");
    private static string Same(string message) => message;

    /// <summary>One input for every error code, so each code is checked to have its own wording.</summary>
    private static readonly (string Text, ArithmeticMode Mode)[] Samples =
    [
        ("10^99999999", ArithmeticMode.Exact), (new string('(', 70) + "1", ArithmeticMode.Float),
        ("2$", ArithmeticMode.Float), ("（1）", ArithmeticMode.Float), ("1,5", ArithmeticMode.Float), ("2pie", ArithmeticMode.Float),
        ("sin2", ArithmeticMode.Float), ("2+", ArithmeticMode.Float), ("(1+2", ArithmeticMode.Float), ("1)", ArithmeticMode.Float),
        ("2 3", ArithmeticMode.Float), ("0.()", ArithmeticMode.Float), ("0.(3)e2", ArithmeticMode.Float), ("0.(3)(4)", ArithmeticMode.Float),
        ("1/0", ArithmeticMode.Float), ("2^(1/2)", ArithmeticMode.Exact), ("pi", ArithmeticMode.Exact), ("sqrt(-1)", ArithmeticMode.Float),
        ("exp(1000)", ArithmeticMode.Float), (string.Concat(Enumerable.Repeat("1+", 500)) + "1", ArithmeticMode.Float),
        // v0.9.0
        ("i", ArithmeticMode.Exact), ("l", ArithmeticMode.Exact), ("o", ArithmeticMode.Exact), ("k", ArithmeticMode.Float),
        ("k+t", ArithmeticMode.Exact), ("k^5", ArithmeticMode.Exact), ("1/k", ArithmeticMode.Exact), ("2^k", ArithmeticMode.Exact), ("abs(k)", ArithmeticMode.Exact)
    ];

    private static Exception Failure(string operation, string a, string scalar = "1", ArithmeticMode mode = ArithmeticMode.Exact) =>
        Assert.ThrowsExactly<ArgumentException>(() => MatrixEngine.Calculate(new CalculationRequest
        { Operation = operation, Mode = mode, A = [.. a.Split(';').Select(row => row.Split(' '))], Scalar = scalar }));

    [TestMethod]
    public void ParameterMessages()
    {
        // The two codes only a calculation gives.
        foreach (var (error, code) in new[] { (Failure("lu", "k 1"), ExpressionErrorCode.ParameterUnsupported), (Failure("substitute", "k", "t"), ExpressionErrorCode.ParameterInValue) })
        {
            var detail = ExpressionText.Find(error)!;
            Assert.AreEqual(code, detail.Error.Code);
            var texts = new[] { English, Chinese, Japanese }.Select(text => ExpressionText.Describe(detail.Error, text, Same)).ToArray();
            Assert.HasCount(3, texts.Distinct());
            Assert.DoesNotContain("Invalid number", texts[0]);
        }
        // Other messages of v0.9.0 in Chinese and Japanese.
        foreach (string message in new[]
        {
            Failure("char-poly", "λ").Message, Failure("transpose", "k 1 1 1 1 1 1 1 1").Message,
            Assert.ThrowsExactly<ArgumentException>(() => MatrixEngine.Calculate(new CalculationRequest { Operation = "quadratic-form", Mode = ArithmeticMode.Exact, A = [["k^3-k-1"]] })).Message,
            Assert.ThrowsExactly<ArgumentException>(() => MatrixEngine.Calculate(new CalculationRequest { Operation = "quadratic-form", Mode = ArithmeticMode.Exact, A = [.. Enumerable.Repeat(Enumerable.Repeat("k", 7).ToArray(), 7)] })).Message,
            Assert.ThrowsExactly<ArgumentException>(() => MatrixEngine.Calculate(new CalculationRequest { Operation = "power", Mode = ArithmeticMode.Exact, A = [["k"]], Exponent = 65 })).Message,
            MatrixEngine.Calculate(new CalculationRequest { Operation = "substitute", Mode = ArithmeticMode.Exact, A = [["1"]], Scalar = "2" }).Warnings[0]
        })
        {
            Assert.IsNotNull(OperationText.Message(message, Chinese), message);
            Assert.AreNotEqual(OperationText.Message(message, Chinese), OperationText.Message(message, Japanese), message);
        }
        // The interpretation line: the polynomial once, never a repeating decimal.
        Assert.AreEqual("k/3 → read as k/3 = (1/3)k, parameter k", ExpressionText.Interpretation("", "k/3", ArithmeticMode.Exact, 10, English, Same)!.Value.Text);
        Assert.AreEqual("k → parameter k", ExpressionText.Interpretation("", "k", ArithmeticMode.Exact, 10, English, Same)!.Value.Text);
    }

    [TestMethod]
    public void FloatingPointRefusesAParameter()
    {
        // The scalar field, while typing; other mistakes there are left to the calculation.
        Assert.AreEqual("純量：參數「k」須使用精確分數模式（第 2 個字元）。", ExpressionText.ScalarProblem("2k", ArithmeticMode.Float, Chinese, Same));
        foreach (string fine in new[] { "2pi", "", "1/", "3" }) Assert.IsNull(ExpressionText.ScalarProblem(fine, ArithmeticMode.Float, Chinese, Same), fine);
        Assert.IsNull(ExpressionText.ScalarProblem("2k", ArithmeticMode.Exact, Chinese, Same));
        // The transform pages have no exact mode to point to.
        var plot = Assert.ThrowsExactly<ArgumentException>(() => MatrixTransform.Parse2D([["1", "0"], ["k", "1"]]));
        foreach (var text in new[] { English, Chinese, Japanese }) StringAssert.Contains(ExpressionText.PlotParameter(plot, text), "k");
        Assert.DoesNotContain("exact", ExpressionText.PlotParameter(plot, English)!);
        Assert.IsNull(ExpressionText.PlotParameter(Assert.ThrowsExactly<ArgumentException>(() => MatrixTransform.Parse2D([["1", "0"], ["2+", "1"]])), English));
        // Files: the check the import makes in floating point.
        var import = Assert.ThrowsExactly<ArgumentException>(() => MatrixFiles.CheckParameters([["1", "k"]], ArithmeticMode.Float));
        Assert.AreEqual((1, 2), (ExpressionText.Find(import)!.Row, ExpressionText.Find(import)!.Column));
        MatrixFiles.CheckParameters([["1", "k"]], ArithmeticMode.Exact);
        Assert.AreEqual("代入參數值", Chinese.Operation("substitute"));
        Assert.IsTrue(OperationText.UsesScalar("substitute"));
    }

    [TestMethod]
    public void EveryErrorCodeHasThreeLanguages()
    {
        var codes = new HashSet<ExpressionErrorCode>();
        foreach (var (input, mode) in Samples)
        {
            var info = MatrixExpression.Interpret(input, mode);
            Assert.IsFalse(info.IsValid, input);
            codes.Add(info.Error.Code);
            string en = ExpressionText.Describe(info.Error, English, Same);
            string zh = ExpressionText.Describe(info.Error, Chinese, Same);
            string ja = ExpressionText.Describe(info.Error, Japanese, Same);
            Assert.DoesNotContain("Invalid number", en, input);
            Assert.AreNotEqual(en, zh, input);
            Assert.AreNotEqual(en, ja, input);
            Assert.AreNotEqual(zh, ja, input);
            Assert.EndsWith("。", zh, input);
            Assert.EndsWith(en.Contains('?') ? "?" : ".", en, input);
        }
        // Empty and NumberOutOfRange come from elsewhere (blank cells, v0.2.0 plain-number limits), ParameterUnsupported
        // and ParameterInValue from a calculation (ParameterMessages).
        Assert.HasCount(Enum.GetValues<ExpressionErrorCode>().Length - 4, codes);

        var unknown = MatrixExpression.Interpret("2pie", ArithmeticMode.Float).Error;
        Assert.AreEqual("Unknown name 'pie' at character 2.", ExpressionText.Describe(unknown, English, Same));
        Assert.AreEqual("「pie」不是已知的名稱（第 2 個字元）。", ExpressionText.Describe(unknown, Chinese, Same));
        Assert.AreEqual("「pie」は不明な名前です（2 文字目）。", ExpressionText.Describe(unknown, Japanese, Same));
        var suggestion = MatrixExpression.Interpret("sinpi", ArithmeticMode.Float).Error;
        Assert.AreEqual("「sinpi」不是已知的名稱（第 1 個字元），是否要輸入 sin(pi)？", ExpressionText.Describe(suggestion, Chinese, Same));
        // A plain number rejected by the v0.2.0 parser keeps the v0.2.0 message, translated by the window.
        var overflow = MatrixExpression.Interpret("1e400", ArithmeticMode.Float).Error;
        Assert.IsTrue(overflow.IsPlainNumberError);
        Assert.AreEqual("translated", ExpressionText.Describe(overflow, Chinese, message => "translated"));
    }

    [TestMethod]
    public void LocationsAndEngineErrors()
    {
        var request = new CalculationRequest { Operation = "add", A = [["1", "2pie"]], B = [["1", "1"]] };
        var error = Assert.ThrowsExactly<ArgumentException>(() => MatrixEngine.Calculate(request));
        var detail = ExpressionText.Find(error)!;
        Assert.AreEqual("A[1,2]: Unknown name 'pie' at character 2.", ExpressionText.Describe(detail, English, Same));
        Assert.AreEqual("A[1,2]：「pie」不是已知的名稱（第 2 個字元）。", ExpressionText.Describe(detail, Chinese, Same));
        Assert.AreEqual("A[1,2]：「pie」は不明な名前です（2 文字目）。", ExpressionText.Describe(detail, Japanese, Same));

        var scalar = Assert.ThrowsExactly<ArgumentException>(() => MatrixEngine.Calculate(new CalculationRequest
            { Operation = "scale", Mode = ArithmeticMode.Exact, A = [["1"]], Scalar = "pi" }));
        Assert.StartsWith("純量：精確分數模式不支援「pi」", ExpressionText.Describe(ExpressionText.Find(scalar)!, Chinese, Same));

        var pasted = Assert.ThrowsExactly<ArgumentException>(() => MatrixFiles.ParseCells("1\t2\n3\t(4"));
        var paste = ExpressionText.Find(pasted)!;
        Assert.AreEqual("剪貼簿第 2 列第 2 欄：這個括號沒有對應的右括號（第 1 個字元）。", ExpressionText.Describe(paste, Chinese, Same, "剪貼簿"));
        Assert.AreEqual("Clipboard, row 2, column 2: This parenthesis is not closed at character 1.", ExpressionText.Describe(paste, English, Same, "Clipboard"));
        Assert.AreEqual("填滿值：這個括號沒有對應的右括號（第 1 個字元）。", ExpressionText.Describe(paste, Chinese, Same, "填滿值", withCell: false));
        Assert.IsNull(ExpressionText.Find(new InvalidOperationException("x")));
    }

    [TestMethod]
    public void InterpretationLine()
    {
        Assert.IsNull(ExpressionText.Interpretation("A[1,1]", "1.5", ArithmeticMode.Float, 10, Chinese, Same));
        Assert.IsNull(ExpressionText.Interpretation("A[1,1]", "  ", ArithmeticMode.Float, 10, Chinese, Same));
        var half = ExpressionText.Interpretation("A[1,2]", "1/2pi", ArithmeticMode.Float, 10, Chinese, Same)!.Value;
        Assert.AreEqual(("A[1,2]  1/2pi → 解讀為 (1/2)·π ≈ 1.570796327", false), half);
        Assert.AreEqual("A[1,2]  1/2pi → read as (1/2)·π ≈ 1.570796327",
            ExpressionText.Interpretation("A[1,2]", "1/2pi", ArithmeticMode.Float, 10, English, Same)!.Value.Text);
        Assert.AreEqual("A[1,2]  1/2pi → (1/2)·π と解釈 ≈ 1.570796327",
            ExpressionText.Interpretation("A[1,2]", "1/2pi", ArithmeticMode.Float, 10, Japanese, Same)!.Value.Text);
        Assert.AreEqual("B[2,1]  2.(3) → 解讀為 2.(3) = 7/3 = 2.(3)",
            ExpressionText.Interpretation("B[2,1]", "2.(3)", ArithmeticMode.Exact, 10, Chinese, Same)!.Value.Text);
        var wrong = ExpressionText.Interpretation("A[1,1]", "2pie", ArithmeticMode.Float, 10, Chinese, Same)!.Value;
        Assert.AreEqual(("A[1,1]  2pie：「pie」不是已知的名稱（第 2 個字元）。", true), wrong);
        // A plain number is explained only when it is wrong in the current mode.
        Assert.IsTrue(ExpressionText.Interpretation("A[1,1]", "1e400", ArithmeticMode.Float, 10, Chinese, Same)!.Value.IsError);
    }

    [TestMethod]
    public void ExactCellsAndPreference()
    {
        Assert.AreEqual(new ExactText.Shown("7/3", "= 2.(3)"), ExactText.Cell("7/3", false, Chinese));
        Assert.AreEqual(new ExactText.Shown("2.(3)", "= 7/3"), ExactText.Cell("7/3", true, Chinese));
        Assert.AreEqual("-0.(3)" + Environment.NewLine + "= -1/3", ExactText.Cell("-1/3", true, English).ToolTip);
        // Integers and floating-point values are untouched and have nothing more to say.
        Assert.AreEqual(new ExactText.Shown("5", null), ExactText.Cell("5", true, Chinese));
        Assert.AreEqual(new ExactText.Shown("0.3333333333", null), ExactText.Cell("0.3333333333", true, Chinese));
        // Over the limit: the fraction stays and the ToolTip says why, in each language.
        var tooLong = ExactText.Cell("1/9967", true, Chinese);
        Assert.AreEqual("1/9967", tooLong.Text);
        Assert.AreEqual("小數超過 100 位，以分數顯示。", tooLong.Detail);
        Assert.AreEqual("More than 100 decimal digits; shown as a fraction.", ExactText.Cell("1/9967", true, English).Detail);
        Assert.AreEqual("小数が 100 桁を超えるため分数で表示します。", ExactText.Cell("1/9967", true, Japanese).Detail);

        // The setting is saved; a v0.2.0 preferences file without it reads as fractions.
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "preferences.json");
            File.WriteAllText(path, """{ "Theme": 1, "Language": "zh", "Precision": 10, "X": 0, "Y": 0, "Width": 1920, "Height": 1032 }""");
            var old = WorkspaceViewModel.ReadPreferences(path);
            Assert.AreEqual(0, old.ExactDisplay);
            Assert.AreEqual(1920, old.Width);
            WorkspaceViewModel.SavePreferences(path, old with { ExactDisplay = 1 });
            Assert.AreEqual(1, WorkspaceViewModel.ReadPreferences(path).ExactDisplay);
        }
        finally { folder.Delete(true); }
    }

    [TestMethod]
    public void WorkspaceVersionFollowsExpressions()
    {
        const ArithmeticMode Float = ArithmeticMode.Float, Exact = ArithmeticMode.Exact;
        // Version 1 only for what v0.2.0 could calculate in the saved mode; blank cells do not count.
        string[][] both = [["1", "-2.5", ""], ["0.75", " 7 ", ".5"]];
        Assert.AreEqual(1, WorkspaceViewModel.VersionFor(both, both, "1", Float));
        Assert.AreEqual(1, WorkspaceViewModel.VersionFor(both, both, "1", Exact));
        Assert.AreEqual(1, WorkspaceViewModel.VersionFor(both, both, "", Float));
        // 1/3: v0.2.0 floating point rejected fractions; 1e3: v0.2.0 exact mode rejected scientific notation.
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor([["1/3"]], both, "1", Float));
        Assert.AreEqual(1, WorkspaceViewModel.VersionFor([["1/3"]], both, "1", Exact));
        Assert.AreEqual(1, WorkspaceViewModel.VersionFor([["1e3"]], both, "1", Float));
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor([["1e3"]], both, "1", Exact));
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor(both, both, "1/3", Float));
        // Expressions, and numbers v0.2.0 could not evaluate either.
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor([["2pi"]], both, "1", Float));
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor(both, [["1/2/3"]], "1", Exact));
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor(both, both, "-1/3+1", Exact));
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor([["1e400"]], both, "1", Float));
        Assert.AreEqual(2, WorkspaceViewModel.VersionFor([["1/0"]], both, "1", Exact));

        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string path = Path.Combine(folder.FullName, "work.matrixstudio");
            var options = new WorkspaceOptions("2pi", "2", "3", "3", "0", "1", "", "1e-12", false);
            WorkspaceViewModel.SaveWorkspace(path, new(2, [["1/2pi", " sqrt(2) "]], [["0.(3)", "1"]], "float", "add", options));
            var loaded = WorkspaceViewModel.ReadWorkspace(path);
            Assert.AreEqual(2, loaded.Version);
            CollectionAssert.AreEqual(new[] { "1/2pi", " sqrt(2) " }, loaded.A[0]);   // the text exactly as typed
            Assert.AreEqual("2pi", loaded.Options!.Scalar);
            // Version 3 is v0.5.0's (OperationTextTests), 4 v0.6.0's (V060Tests), 5 v0.7.0's (V070Tests), 6 v0.8.0's (V080Tests); a later version is refused.
            WorkspaceViewModel.SaveWorkspace(path, loaded with { Version = 8 });
            Assert.ThrowsExactly<InvalidDataException>(() => WorkspaceViewModel.ReadWorkspace(path));
        }
        finally { folder.Delete(true); }
    }
}
