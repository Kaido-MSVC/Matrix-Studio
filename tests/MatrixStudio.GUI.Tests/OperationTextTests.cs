using MatrixStudio.Core;
using MatrixStudio.Gui;

namespace MatrixStudio.Gui.Tests;

/// <summary>The v0.5.0 operations in the GUI: statuses, editor titles, parameter fields, input checks, step
/// explanations, messages and version-3 workspaces.</summary>
[TestClass]
public sealed class OperationTextTests
{
    private static readonly LocalText En = new("en"), Zh = new("zh"), Ja = new("ja");

    private static string[][] Parse(string text) => text.Split('\n').Select(row => row.Split(',')).ToArray();

    private static CalculationResult Steps(string operation, string a, string? b = null, ArithmeticMode mode = ArithmeticMode.Exact) =>
        MatrixEngine.Calculate(new CalculationRequest
        {
            Operation = operation, Mode = mode, A = Parse(a), B = b is null ? [] : Parse(b), ShowSteps = true
        });

    [TestMethod]
    public void StatusesInThreeLanguages()
    {
        Assert.AreEqual("Linearly independent", OperationText.Status("independent", En));
        Assert.AreEqual("線性相依", OperationText.Status("dependent", Zh));
        Assert.AreEqual("v 在 span 內", OperationText.Status("in-span", Zh));
        Assert.AreEqual("v は張る空間に含まれない", OperationText.Status("not-in-span", Ja));
        Assert.AreEqual("最小平方解", OperationText.Status("least-squares", Zh));
        Assert.AreEqual("something-new", OperationText.Status("something-new", Zh));   // decision 5: shown as written
    }

    [TestMethod]
    public void EditorTitlesFollowTheOperation()
    {
        Assert.AreEqual(("向量組（每一行一個向量）", "向量 v"), OperationText.EditorTitles("vector", "span", Zh));
        Assert.AreEqual(("Basis B (one vector per column)", "Basis C (one vector per column)"),
            OperationText.EditorTitles("vector", "change-of-basis", En));
        Assert.AreEqual(("基底 B（1 列に 1 本）", "ベクトル v"), OperationText.EditorTitles("vector", "coordinates", Ja));
        Assert.AreEqual(("Coefficients", "Right-hand side b"), OperationText.EditorTitles("equation", "cramer", En));
        Assert.AreEqual(("Coefficients", "Right-hand side"), OperationText.EditorTitles("equation", "solve", En));
        Assert.AreEqual(("Vector input", "Vector input"), OperationText.EditorTitles("vector", "dot", En));
        Assert.AreEqual(("Matrix A", "Matrix B"), OperationText.EditorTitles("matrix", "minor", En));
    }

    [TestMethod]
    public void ParameterFieldsAndTheirConditions()
    {
        Assert.IsTrue(OperationText.UsesEntry("minor"));
        Assert.IsFalse(OperationText.UsesEntry("cofactor-expansion"));
        Assert.IsTrue(OperationText.UsesExpansion("cofactor-expansion"));
        foreach (string operation in new[] { "subspaces", "null-space", "independence" })
        {
            Assert.IsTrue(OperationText.ShowsIntegerBasis(operation, ArithmeticMode.Exact), operation);
            Assert.IsFalse(OperationText.ShowsIntegerBasis(operation, ArithmeticMode.Float), operation);
        }
        Assert.IsFalse(OperationText.ShowsIntegerBasis("span", ArithmeticMode.Exact));
        foreach (string operation in OperationText.SpaceOperations.Concat(OperationText.CofactorOperations))
            Assert.IsTrue(OperationText.UsesTolerance(operation), operation);
        Assert.IsTrue(OperationText.UsesTolerance("rref"));
        Assert.IsFalse(OperationText.UsesTolerance("add"));
        // Every new operation has three names and sits on the page the report gives it.
        foreach (string operation in OperationText.SpaceOperations.Concat(OperationText.CofactorOperations))
            Assert.AreNotEqual(operation, new LocalText("zh").Operation(operation), operation);
        CollectionAssert.AreEqual(OperationText.SpaceOperations, MatrixEngine.VectorOperations[11..]);
        var basic = MatrixEngine.BasicOperations;
        int determinant = Array.IndexOf(basic, "determinant");
        CollectionAssert.AreEqual(new[] { "minor", "cofactor-matrix", "adjugate", "cofactor-expansion" }, basic[(determinant + 1)..(determinant + 5)]);
        Assert.AreEqual("cramer", MatrixEngine.EquationOperations[^1]);
    }

    [TestMethod]
    public void InputChecks()
    {
        string? Problem(string operation, int ar, int ac, int br, int bc, string i = "1", string j = "1", string k = "1") =>
            OperationText.Problem(operation, ar, ac, br, bc, i, j, k, En);
        Assert.IsNull(Problem("add", 2, 3, 4, 5));
        Assert.AreEqual("A must be square.", Problem("minor", 2, 3, 1, 1));
        Assert.AreEqual("A must be at least 2 × 2.", Problem("cofactor-expansion", 1, 1, 1, 1));
        Assert.AreEqual("i and j must be whole numbers from 1 to 3.", Problem("minor", 3, 3, 1, 1, "4"));
        Assert.AreEqual("i and j must be whole numbers from 1 to 3.", Problem("minor", 3, 3, 1, 1, "1", "x"));
        Assert.AreEqual("The row or column number must be a whole number from 1 to 3.", Problem("cofactor-expansion", 3, 3, 1, 1, k: "0"));
        Assert.IsNull(Problem("minor", 3, 3, 1, 1, "3", "2"));
        Assert.AreEqual("b must be a single column.", Problem("cramer", 3, 3, 3, 2));
        Assert.AreEqual("A and B must have the same row count.", Problem("cramer", 3, 3, 2, 1));
        Assert.AreEqual("v must be a single column.", Problem("span", 3, 2, 3, 2));
        Assert.AreEqual("A and B must have the same row count.", Problem("coordinates", 3, 2, 2, 1));
        Assert.AreEqual("Both bases must be n × n.", Problem("change-of-basis", 2, 2, 2, 3));
        Assert.IsNull(Problem("change-of-basis", 2, 2, 2, 2));
        Assert.IsNull(Problem("subspaces", 3, 4, 1, 1));   // any m × n; B unused
        Assert.AreEqual("A 至少須為 2 × 2。", OperationText.Problem("minor", 1, 1, 1, 1, "1", "1", "1", Zh));
    }

    [TestMethod]
    public void OutputsAndEmptyBases()
    {
        Assert.AreEqual("列空間 R(A)（每一列一個向量）", OperationText.OutputName("R(A)", "subspaces", Zh));
        Assert.AreEqual("行空間 R(A)（1 行に 1 本）", OperationText.OutputName("R(A)", "subspaces", Ja));
        Assert.AreEqual("列空間 C(A)（1 列に 1 本）", OperationText.OutputName("C(A)", "subspaces", Ja));
        Assert.AreEqual("余因子を並べた行列 C", OperationText.OutputName("cofactors", "cofactor-matrix", Ja));
        Assert.AreEqual("余因子行列（随伴行列）adj(A)", OperationText.OutputName("adj(A)", "adjugate", Ja));
        Assert.AreEqual("子行列式 M[1,2]", OperationText.OutputName("M[1,2]", "minor", Zh));
        Assert.AreEqual("Solution x", OperationText.OutputName("solution", "cramer", En));
        Assert.AreEqual("Particular solution", OperationText.OutputName("solution", "solve", En));
        // E2 is invertible: no N(A), no N(Aᵀ).
        var full = Steps("subspaces", "2,1,1\n1,3,2\n1,0,0");
        CollectionAssert.AreEqual(new[] { "N(A) = {0}（基底為空集合）", "N(Aᵀ) = {0}（基底為空集合）" },
            OperationText.EmptyBases("subspaces", full, Zh).ToArray());
        Assert.HasCount(0, OperationText.EmptyBases("subspaces", Steps("subspaces", "1,2,0,1\n2,4,1,4\n3,6,1,5"), Zh));
        Assert.HasCount(0, OperationText.EmptyBases("independence", Steps("independence", "1,0\n0,1"), Zh));
    }

    [TestMethod]
    public void StepsAreExplainedFromTheirFields()
    {
        var subspaces = Steps("subspaces", "1,2,0,1\n2,4,1,4\n3,6,1,5");
        string[] Explained(CalculationResult result, string operation, LocalText text) =>
            result.Steps.Where(step => step.Kind != StepKind.SwapRows && step.Kind != StepKind.DivideRow && step.Kind != StepKind.SubtractRowMultiple)
                .Select(step => OperationText.Step(step, operation, text)).ToArray();
        CollectionAssert.AreEqual(new[]
        {
            "初始矩陣",
            "主元行 1、3 → C(A) 取 A 的第 1、3 行",
            "RREF 的非零列 1、2 → R(A)",
            "自由變數 x₂、x₄：x₂ = 1、x₄ = 0 → N(A) 的第 1 個基底向量",
            "自由變數 x₂、x₄：x₂ = 0、x₄ = 1 → N(A) 的第 2 個基底向量",
            "Aᵀ",
            "RREF(Aᵀ)",
            "自由變數 y₃：y₃ = 1 → N(Aᵀ) 的第 1 個基底向量"
        }, Explained(subspaces, "subspaces", Zh));
        // Index 4 since v1.0 (6 before): the RREF no longer lists R1 ÷ (1) and R2 ÷ (1).
        Assert.AreEqual("ピボット列 1、3 → C(A) は A の第 1、3 列", OperationText.Step(subspaces.Steps[4], "subspaces", Ja));
        var adjugate = Steps("adjugate", "2,1,1\n1,3,2\n1,0,0");
        Assert.AreEqual("Minor M[1,2] = -2; cofactor C[1,2] = (−1)^(1+2) · M[1,2] = 2", OperationText.Step(adjugate.Steps[2], "adjugate", En));
        Assert.AreEqual("adj(A) = Cᵀ", OperationText.Step(adjugate.Steps[^1], "adjugate", En));
        var expansion = Steps("cofactor-expansion", "2,1,1\n1,3,2\n1,0,0");
        Assert.AreEqual("展開項 a[1,2]·C[1,2] = 1 · (−1)^(1+2) · (1·0 − 2·1) = 2", OperationText.Step(expansion.Steps[2], "cofactor-expansion", Zh));
        var deep = Steps("cofactor-expansion", "1,2,3,4\n0,1,2,3\n1,0,1,2\n2,1,0,1");
        StringAssert.StartsWith(OperationText.Step(deep.Steps[2], "cofactor-expansion", Ja), "第 2 段、上の小行列の展開の項 m[1,1]·C[1,1]");
        var cramer = Steps("cramer", "2,1,1\n1,3,2\n1,0,0", "1\n2\n3");
        CollectionAssert.AreEqual(new[]
        {
            "det(A) = -1",
            "A₁：第 1 列を b で置き換え、det(A₁) = -3",
            "A₂：第 2 列を b で置き換え、det(A₂) = -9",
            "A₃：第 3 列を b で置き換え、det(A₃) = 14",
            "xᵢ = det(Aᵢ) / det(A)、det(A) = -1"
        }, cramer.Steps.Select(step => OperationText.Step(step, "cramer", Ja)).ToArray());
        var extended = Steps("extend-basis", "1\n1\n0");
        Assert.AreEqual("Column 1 is the vector, columns 2–4 are e₁…e₃; pivot columns 1, 2, 4 → add e₁, e₃",
            OperationText.Step(extended.Steps[^1], "extend-basis", En));
        var integer = MatrixEngine.Calculate(new CalculationRequest
        {
            Operation = "null-space", Mode = ArithmeticMode.Exact, A = Parse("2,1"), ShowSteps = true, IntegerBasis = true
        });
        Assert.AreEqual("N(A) 的第 1 個基底向量乘以 2，化為整數向量", OperationText.Step(integer.Steps[^1], "null-space", Zh));
        var coefficients = MatrixEngine.Calculate(new CalculationRequest
        {
            Operation = "independence", Mode = ArithmeticMode.Exact, A = Parse("1,2\n2,4"), ShowSteps = true, IntegerBasis = true
        });
        Assert.AreEqual("Coefficients c × 1: integer entries", OperationText.Step(coefficients.Steps[^1], "independence", En));
        // Labels of older operations.
        Assert.AreEqual("L（乘數）", OperationText.StepLabel("L", "lu", Zh));
        Assert.AreEqual("R1 ↔ R2", OperationText.Step(Steps("rref", "0,1\n1,0").Steps[1], "rref", Zh));
    }

    [TestMethod]
    public void CoreMessagesAreTranslated()
    {
        string[] messages =
        [
            "A square matrix is required.", "A matrix of at least 2 × 2 is required.", "The row and column must be within the matrix.",
            "det(A) = 0: Cramer's rule does not apply. Use Solve AX = B to classify the system.",
            "At the selected tolerance, A is treated as singular, so Cramer's rule does not apply. Use Solve AX = B to classify the system.",
            "The right-hand side must be a single column.", "The vectors must be linearly independent.",
            "The vector is not in the span of the basis.", "Both bases must be n × n and invertible.",
            "Elimination and SVD disagree on the rank at this tolerance; the matrix is nearly rank deficient.",
            "A and its transpose have different ranks at this tolerance; the matrix is nearly rank deficient. Adjust the tolerance or use exact mode.",
            "The vectors are nearly dependent at the selected tolerance.", "The coefficients are not unique (the vectors are dependent).",
            "Cofactor steps are available for matrices up to 6 × 6.", "Cofactor expansion steps are available for matrices up to 10 × 10.",
            "Cramer steps are available for matrices up to 16 × 16.", "An intermediate fraction exceeds 16,384 bits."
        ];
        foreach (string message in messages)
        {
            Assert.AreEqual(message, OperationText.Message(message, En), message);
            Assert.AreNotEqual(message, OperationText.Message(message, Zh), message);
            Assert.AreNotEqual(message, OperationText.Message(message, Ja), message);
        }
        Assert.IsNull(OperationText.Message("Something else.", Zh));
        // The Core texts are the ones Core throws.
        var error = Assert.ThrowsExactly<ArgumentException>(() => Steps("cramer", "1,2\n2,4", "1\n1"));
        CollectionAssert.Contains(messages, error.Message);
    }

    [TestMethod]
    public void WorkspaceVersion3()
    {
        var folder = Directory.CreateTempSubdirectory("matrix-gui-");
        try
        {
            string[][] a = [["1", "2"], ["3", "4"]];
            string path = Path.Combine(folder.FullName, "minor.matrixstudio");
            Assert.AreEqual(3, WorkspaceViewModel.VersionFor("minor", a, a, "1", ArithmeticMode.Exact));
            Assert.AreEqual(1, WorkspaceViewModel.VersionFor("add", a, a, "1", ArithmeticMode.Exact));
            Assert.AreEqual(2, WorkspaceViewModel.VersionFor("add", [["pi"]], a, "1", ArithmeticMode.Float));
            WorkspaceViewModel.SaveWorkspace(path, new(3, a, a, "exact", "cofactor-expansion",
                new("1", "2", "3", "3", "0", "1", "", "1e-12", true, "2", "1", true, "2", true)));
            var loaded = WorkspaceViewModel.ReadWorkspace(path);
            Assert.AreEqual(3, loaded.Version);
            Assert.AreEqual("cofactor-expansion", loaded.Operation);
            Assert.AreEqual(("2", "1", true, "2", true),
                (loaded.Options!.MinorRow, loaded.Options.MinorColumn, loaded.Options.ExpandAlongColumn, loaded.Options.ExpansionIndex, loaded.Options.IntegerBasis));
            // A file without the v0.5.0 fields (as v0.2.0–v0.4.0 wrote them) reads them as their defaults.
            string old = Path.Combine(folder.FullName, "old.matrixstudio");
            File.WriteAllText(old, """
                {"Version":2,"A":[["pi"]],"B":[["1"]],"Mode":"float","Operation":"rref",
                 "Options":{"Scalar":"1","Exponent":"2","Rows":"3","Columns":"3","Minimum":"0","Maximum":"1","Seed":"","Tolerance":"1e-9","ShowSteps":true}}
                """);
            var previous = WorkspaceViewModel.ReadWorkspace(old);
            Assert.AreEqual(("1", "1", false, "1", false),
                (previous.Options!.MinorRow, previous.Options.MinorColumn, previous.Options.ExpandAlongColumn, previous.Options.ExpansionIndex, previous.Options.IntegerBasis));
            Assert.AreEqual("1e-9", previous.Options.Tolerance);
            // Versions outside 1–5 are refused (4 is v0.6.0's, see V060Tests; 5 is v0.7.0's, see V070Tests).
            File.WriteAllText(old, File.ReadAllText(old).Replace("\"Version\":2", "\"Version\":8"));
            Assert.ThrowsExactly<InvalidDataException>(() => WorkspaceViewModel.ReadWorkspace(old));
        }
        finally { folder.Delete(true); }
    }
}
