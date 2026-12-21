using System.Globalization;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>
/// What the GUI shows for the v0.5.0 operations (subspaces, bases, minors, cofactors, Cramer's rule): editor titles,
/// parameter fields, input checks, statuses, output names, step explanations and Core messages in three languages.
/// No WinUI types, so the GUI tests can use it. Steps are explained from their structured fields, never from the
/// English description.
/// </summary>
internal static partial class OperationText
{
    /// <summary>The v0.5.0 operations on the vector page, after the eleven older ones.</summary>
    public static readonly string[] SpaceOperations =
        ["subspaces", "null-space", "independence", "span", "basis", "extend-basis", "coordinates", "change-of-basis"];

    /// <summary>The v0.5.0 operations around the determinant (matrix page) and Cramer's rule (equation page).</summary>
    public static readonly string[] CofactorOperations = ["minor", "cofactor-matrix", "adjugate", "cofactor-expansion", "cramer"];

    /// <summary>An operation v0.4.0 does not know: its workspace is saved as version 3.</summary>
    public static bool IsNew(string operation) => SpaceOperations.Contains(operation) || CofactorOperations.Contains(operation);

    /// <summary>
    /// What only v0.6.0 calculates: char-poly in either mode, exact eigen (decision D9). Its workspace is saved as
    /// version 4, which v0.5.0 refuses when opening it; floating-point eigen keeps version 1 or 2.
    /// </summary>
    public static bool NeedsV060(string operation, ArithmeticMode mode) =>
        operation == "char-poly" || operation == "eigen" && mode == ArithmeticMode.Exact;

    /// <summary>
    /// The size limits of char-poly (64 × 64, both modes), exact eigen, the v0.7.0 operations and the v0.8.0 exact modes
    /// with square roots or eigenvalues (32 × 32), or null. columns: for those that take any m × n matrix.
    /// </summary>
    public static string? SizeProblem(string operation, ArithmeticMode mode, int rows, LocalText text, int columns = 0)
    {
        if (operation == "char-poly" && rows > 64)
            return Message("The characteristic polynomial supports at most 64 × 64 matrices.", text);
        if (operation == "eigen" && mode == ArithmeticMode.Exact && rows > 32)
            return Message("Exact eigenvalues support at most 32 × 32 matrices.", text);
        return ExtensionSizeProblem(operation, mode, rows, text) ?? OrthogonalSizeProblem(operation, mode, rows, columns, text);
    }

    /// <summary>
    /// Why an output of exact eigen, jordan, a matrix function or a v0.8.0 operation cannot be used as A or B, or null:
    /// A and B take rational numbers only, so matrices with square roots or complex entries, approximations (λ≈, σ²≈, J
    /// with ≈ on its diagonal) and formulas are not offered (report 2.4, D7). parameter: that of the result (v0.9.0).
    /// </summary>
    public static string? ReuseNote(string operation, ResultMatrix item, LocalText text, string? parameter = null)
    {
        if (parameter is not null) return ParameterReuseNote(item, parameter, text);
        if (item.CanReuse || operation is not ("eigen" or "jordan" or "power-formula" or "matrix-exp") &&
            !OrthogonalOperations.Contains(operation) && !NewExactOperations.Contains(operation)) return null;
        if (MatrixFiles.IsFormulaOutput(item)) return FormulaNote(text);
        if (item.Name == "λ≈" || item.Cells.Any(row => row.Any(cell => cell.StartsWith('≈'))))
            return text.Get("Approximations cannot be used as A or B.", "近似值不能送回 A／B。", "近似値は A・B に設定できません。");
        return item.Cells.Any(row => row.Any(ExactText.IsRadical))
            ? text.Get("It has square roots or complex numbers, so it cannot be used as A or B (they take rational numbers only).",
                "含根式或複數，不能送回 A／B（A、B 只接受有理數）。",
                "平方根または複素数を含むため、A・B に設定できません（A・B は有理数のみ）。")
            : null;
    }

    /// <summary>Operations that read the tolerance field (used in floating point; shown in both modes, as before).</summary>
    public static bool UsesTolerance(string operation) =>
        operation is "solve" or "least-squares" or "rank" or "ref" or "rref" or "inverse" or "pinv" or "gaussian" or "gauss-jordan"
            or "condition" or "quadratic-form" or "projection-matrix" or "orth-diag" || IsNew(operation);

    /// <summary>Operations that read the scalar field: a factor, a divisor or the value substitute puts in.</summary>
    public static bool UsesScalar(string operation) => operation is "scale" or "divide" or "vector-scale" or "substitute";

    /// <summary>minor: the row i and the column j.</summary>
    public static bool UsesEntry(string operation) => operation == "minor";

    /// <summary>cofactor-expansion: along a row or a column, and its number.</summary>
    public static bool UsesExpansion(string operation) => operation == "cofactor-expansion";

    /// <summary>The "integer basis vectors" check box: exact mode, and the operations whose bases it scales.</summary>
    public static bool ShowsIntegerBasis(string operation, ArithmeticMode mode) =>
        mode == ArithmeticMode.Exact && operation is "subspaces" or "null-space" or "independence" or "eigen" or "jordan";

    /// <summary>The titles of the A and B editors: by operation where it names the inputs, otherwise by page.</summary>
    public static (string A, string B) EditorTitles(string page, string operation, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string Vectors() => T("Vectors (one per column)", "向量組（每一行一個向量）", "ベクトルの組（1 列に 1 本）");
        string Vector() => T("Vector v", "向量 v", "ベクトル v");
        string BasisB() => T("Basis B (one vector per column)", "基底 B（每一行一個向量）", "基底 B（1 列に 1 本）");
        var (pageA, pageB) = page switch
        {
            "vector" => (T("Vector input", "向量輸入", "ベクトル入力"), T("Vector input", "向量輸入", "ベクトル入力")),
            "equation" => (T("Coefficients", "係數矩陣", "係数行列"), T("Right-hand side", "方程式右側", "右辺")),
            "decomposition" => (T("Source matrix", "待分解矩陣", "分解対象"), T("Second workspace matrix", "工作區第二矩陣", "作業用の第 2 行列")),
            _ => (T("Matrix A", "矩陣 A", "行列 A"), T("Matrix B", "矩陣 B", "行列 B"))
        };
        return operation switch
        {
            "subspaces" or "null-space" or "independence" or "basis" or "extend-basis" => (Vectors(), pageB),
            "span" => (Vectors(), Vector()),
            "coordinates" => (BasisB(), Vector()),
            "change-of-basis" => (BasisB(), T("Basis C (one vector per column)", "基底 C（每一行一個向量）", "基底 C（1 列に 1 本）")),
            "cramer" => (pageA, T("Right-hand side b", "右側 b", "右辺 b")),
            "projection-matrix" => (T("Matrix A", "矩陣 A", "行列 A"), pageB),
            _ => (pageA, pageB)
        };
    }

    /// <summary>
    /// Why the inputs of a v0.5.0 operation cannot be calculated, or null. entryRow, entryColumn and expansion are
    /// the parameter fields as typed (minor: i and j; cofactor-expansion: the row or column number).
    /// </summary>
    public static string? Problem(string operation, int aRows, int aColumns, int bRows, int bColumns,
        string entryRow, string entryColumn, string expansion, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        if (!IsNew(operation)) return null;
        bool squareA = operation is "minor" or "cofactor-matrix" or "adjugate" or "cofactor-expansion" or "cramer";
        if (squareA && aRows != aColumns)
            return T("A must be square.", "A 必須為方陣。", "A は正方行列である必要があります。");
        if (operation == "change-of-basis" && (aRows != aColumns || bRows != bColumns))
            return T("Both bases must be n × n.", "兩個基底都必須是 n × n。", "二つの基底はどちらも n × n にしてください。");
        if (operation is "cramer" or "span" or "coordinates" or "change-of-basis" && aRows != bRows)
            return T("A and B must have the same row count.", "A 和 B 的列數必須相同。", "A と B の行数をそろえてください。");
        if (operation is "cramer" or "span" or "coordinates" && bColumns != 1)
            return operation == "cramer"
                ? T("b must be a single column.", "b 必須是單一行。", "b は 1 列にしてください。")
                : T("v must be a single column.", "v 必須是單一行。", "v は 1 列にしてください。");
        if (operation is "minor" or "cofactor-expansion")
        {
            if (aRows < 2) return T("A must be at least 2 × 2.", "A 至少須為 2 × 2。", "A は 2 × 2 以上にしてください。");
            bool InRange(string value) => int.TryParse(value, NumberStyles.None, CultureInfo.InvariantCulture, out int n) && n >= 1 && n <= aRows;
            if (operation == "minor" && (!InRange(entryRow) || !InRange(entryColumn)))
                return T($"i and j must be whole numbers from 1 to {aRows}.", $"i 與 j 必須是 1 到 {aRows} 的整數。",
                    $"i と j は 1 から {aRows} までの整数にしてください。");
            if (operation == "cofactor-expansion" && !InRange(expansion))
                return T($"The row or column number must be a whole number from 1 to {aRows}.", $"列或行的編號必須是 1 到 {aRows} 的整數。",
                    $"行または列の番号は 1 から {aRows} までの整数にしてください。");
        }
        return null;
    }

    /// <summary>A result status as shown; a status without a translation is shown as Core writes it (decision 5).</summary>
    public static string Status(string status, LocalText text) => status switch
    {
        "unique" => text.Get("Unique solution", "唯一解", "一意解"),
        "infinite" => text.Get("Infinitely many solutions", "無限多解", "無数の解"),
        "inconsistent" => text.Get("No solution", "無解", "解なし"),
        "least-squares" => text.Get("Least-squares solution", "最小平方解", "最小二乗解"),
        "independent" => text.Get("Linearly independent", "線性獨立", "一次独立"),
        "dependent" => text.Get("Linearly dependent", "線性相依", "一次従属"),
        "in-span" => text.Get("v is in the span", "v 在 span 內", "v は張る空間に含まれる"),
        "not-in-span" => text.Get("v is not in the span", "v 不在 span 內", "v は張る空間に含まれない"),
        // v0.6.0, exact eigen.
        "diagonalizable" => text.Get("Diagonalizable: A = PDP⁻¹", "可對角化：A = PDP⁻¹", "対角化可能：A = PDP⁻¹"),
        "diagonalizable-complex" => text.Get("Diagonalizable over ℂ (not over ℝ: some eigenvalues are not real)",
            "在 ℂ 上可對角化（有非實數特徵值，在 ℝ 上不可對角化）", "ℂ 上で対角化可能（実数でない固有値があり、ℝ 上では対角化できない）"),
        "not-diagonalizable" => text.Get("Not diagonalizable: a geometric multiplicity is less than the algebraic one",
            "不可對角化：有特徵值的幾何重數小於代數重數", "対角化できない：幾何的重複度が代数的重複度より小さい固有値がある"),
        _ => ExtensionStatus(status, text) ?? ParameterStatus(status, text) ?? status
    };

    /// <summary>
    /// The title of a result output; operation tells the solution of Cramer's rule from a particular solution, and
    /// the eigen outputs from those of other operations. lambda: what Eₖ, Gₖ, Nₖ, Xₖ or Yₖ belongs to (EigenvalueOf),
    /// when known. mode: the exact results that are new in v0.8.0 have titles of their own; floating point keeps its.
    /// </summary>
    public static string OutputName(string name, string? operation, LocalText text, string? lambda = null, ArithmeticMode mode = ArithmeticMode.Float)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        if (operation is not null && NeedsV080(operation, mode) && OrthogonalName(name, operation, text) is { } orthogonal) return orthogonal;
        if (ExtensionName(name, operation, lambda, text) is { } extension) return extension;
        if ((operation is "eigen" or "char-poly" or "orth-diag" || operation is not null && NeedsV070(operation))
            && EigenName(name, operation, lambda, text) is { } eigen) return eigen;
        if (name.Length > 3 && name[0] is 'M' or 'C' && name[1] == '[')
            return name[0] == 'M' ? T($"Minor {name}", $"子行列式 {name}", $"小行列式 {name}") : T($"Cofactor {name}", $"餘因子 {name}", $"余因子 {name}");
        return name switch
        {
            "result" => T("Result matrix", "結果矩陣", "結果行列"),
            "solution" when operation == "cramer" => T("Solution x", "解 x", "解 x"),
            // v1.0: floating-point least squares has the exact mode's title (OrthogonalText), not "particular solution".
            "solution" when operation == "least-squares" => T("Least-squares solution x̂", "最小平方解 x̂", "最小二乗解 x̂"),
            "solution" => T("Particular solution", "特解", "特解"),
            "null-space" => T("Null-space basis", "零空間基底", "零空間の基底"),
            "rank" => T("Rank", "秩", "階数"),
            "nullity" => T("Nullity", "零度", "退化次数"),
            "C(A)" => T("Column space C(A), one vector per column", "行空間 C(A)（每一行一個向量）", "列空間 C(A)（1 列に 1 本）"),
            "R(A)" => T("Row space R(A), one vector per row", "列空間 R(A)（每一列一個向量）", "行空間 R(A)（1 行に 1 本）"),
            "N(A)" => T("Null space N(A), one vector per column", "零空間 N(A)（每一行一個向量）", "零空間 N(A)（1 列に 1 本）"),
            "N(Aᵀ)" => T("Left null space N(Aᵀ), one vector per column", "左零空間 N(Aᵀ)（每一行一個向量）", "左零空間 N(Aᵀ)（1 列に 1 本）"),
            "coefficients" => T("Coefficients c", "係數 c", "係数 c"),
            "basis" => T("Basis, one vector per column", "基底（每一行一個向量）", "基底（1 列に 1 本）"),
            "pivot-columns" => T("Pivot columns", "主元行", "ピボット列"),
            "[v]_B" => T("Coordinate vector [v]_B", "座標向量 [v]_B", "座標ベクトル [v]_B"),
            "P(B→C)" => T("Change-of-basis matrix P(B→C)", "基底變換矩陣 P(B→C)", "基底変換行列 P(B→C)"),
            "cofactors" => T("Cofactor matrix C", "餘因子矩陣 C", "余因子を並べた行列 C"),
            "adj(A)" => T("Adjugate adj(A)", "伴隨矩陣 adj(A)", "余因子行列（随伴行列）adj(A)"),
            "det(A)" => T("Determinant det(A)", "行列式 det(A)", "行列式 det(A)"),
            "det(A_i)" => T("det(A₁), …, det(Aₙ)", "det(A₁), …, det(Aₙ)", "det(A₁), …, det(Aₙ)"),
            "terms" => T("Terms aᵢⱼCᵢⱼ", "展開項 aᵢⱼCᵢⱼ", "展開の項 aᵢⱼCᵢⱼ"),
            _ => ParameterName(name, text) ?? name
        };
    }

    private static string? EigenName(string name, string operation, string? lambda, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        if (name.Length >= 2 && name[0] == 'E' && name.Skip(1).All(char.IsAsciiDigit))
        {
            string k = name[1..];
            // Short, so the output's Copy and Export stay on its toolbar; one vector per column, as P.
            return lambda is null
                ? T($"Eigenspace E{k}", $"特徵空間 E{k}", $"固有空間 E{k}")
                : T($"Eigenspace E{k}, λ = {lambda}", $"特徵空間 E{k}，λ = {lambda}", $"固有空間 E{k}、λ = {lambda}");
        }
        if (name.Length > 4 && name[0] == 'q' && name.EndsWith("(λ)"))
            return T($"Unsplit factor {name}", $"未分解的因式 {name}", $"分解できない因数 {name}");
        return name switch
        {
            "p(λ)" => T("Characteristic polynomial p(λ) = det(λI − A)", "特徵多項式 p(λ) = det(λI − A)", "固有多項式 p(λ) = det(λI − A)"),
            "λ" => T("Eigenvalues λ", "特徵值 λ", "固有値 λ"),
            "alg" => T("Algebraic multiplicities alg", "代數重數 alg", "代数的重複度 alg"),
            "geo" => T("Geometric multiplicities geo", "幾何重數 geo", "幾何的重複度 geo"),
            "λ≈" => T("Approximate eigenvalues λ≈", "近似特徵值 λ≈", "固有値の近似値 λ≈"),
            "P" when operation == "eigen" => T("P (eigenvectors as columns)", "P（特徵向量為各行）", "P（固有ベクトルが各列）"),
            "D" when operation == "eigen" => T("D (eigenvalues on the diagonal)", "D（對角線為特徵值）", "D（対角成分が固有値）"),
            _ => null
        };
    }

    /// <summary>Notes for empty bases the result does not write: N(A) = {0}, N(Aᵀ) = {0}.</summary>
    public static IReadOnlyList<string> EmptyBases(string operation, CalculationResult result, LocalText text)
    {
        var names = result.Outputs.Select(output => output.Name).ToHashSet();
        var notes = new List<string>();
        void Empty(string space) => notes.Add(text.Get($"{space} = {{0}} (the basis is empty)", $"{space} = {{0}}（基底為空集合）", $"{space} = {{0}}（基底は空集合）"));
        if (operation is "subspaces" or "null-space" && !names.Contains("N(A)")) Empty("N(A)");
        if (operation == "subspaces" && !names.Contains("N(Aᵀ)")) Empty("N(Aᵀ)");
        return notes;
    }

    /// <summary>A labelled snapshot's title (Text steps); operation tells adj(A) = Cᵀ from Aᵀ.</summary>
    public static string StepLabel(string label, string operation, LocalText text) => label switch
    {
        "Start" => text.Get("Start", "初始矩陣", "初期行列"),
        "Result" => text.Get("Result", "結果", "結果"),
        "Transpose" when operation == "adjugate" => "adj(A) = Cᵀ",
        "Transpose" => "Aᵀ",
        "Transpose RREF" => "RREF(Aᵀ)",
        "Submatrix" => text.Get("Submatrix", "子矩陣", "小行列"),
        "L" => text.Get("L (multipliers)", "L（乘數）", "L（乗数）"),
        "P" => text.Get("P (row swaps)", "P（列交換）", "P（行の入れ替え）"),
        _ => label
    };

    /// <summary>The explanation of a step: the v0.5.0 kinds from their fields, the others as before (labels translated).</summary>
    public static string Step(CalculationStep step, string operation, LocalText text) => step.Kind switch
    {
        StepKind.ReadBasis => ReadBasis(step, text),
        StepKind.CofactorCell => CofactorCell(step, text),
        StepKind.CofactorTerm => CofactorTerm(step, text),
        StepKind.ReplaceColumn => ReplaceColumn(step, text),
        StepKind.CharPolyTerm => CharPolyTerm(step, text),
        StepKind.SyntheticDivision => SyntheticDivision(step, text),
        StepKind.QuadraticRoots => QuadraticRoots(step, text),
        StepKind.Diagonalize => Diagonalize(step, text),
        StepKind.Congruence => Congruence(step, text),
        StepKind.MinimalExponent => MinimalExponent(step, text),
        StepKind.JordanRanks => JordanRanks(step, text),
        StepKind.JordanChain => JordanChain(step, text),
        StepKind.SpectralTerm => SpectralTerm(step, text),
        StepKind.GramSchmidt => GramSchmidt(step, text),
        StepKind.LeastSquares => LeastSquares(step, text),
        StepKind.FullRank => FullRank(step, text),
        StepKind.SymmetricFactor => SymmetricFactor(step, text),
        StepKind.OrthogonalDiagonal => OrthogonalDiagonal(step, text),
        StepKind.SingularValue => SingularValue(step, text),
        StepKind.Substitution or StepKind.ParameterCase => ParameterStep(step, text),
        StepKind.Text => StepLabel(step.Description, operation, text),
        _ => step.Description
    };

    private static string Subscript(int value) =>
        string.Concat(value.ToString(CultureInfo.InvariantCulture).Select(digit => (char)('₀' + (digit - '0'))));

    private static string List(IEnumerable<string> items, LocalText text) => string.Join(text.Get(", ", "、", "、"), items);

    private static string Numbers(IEnumerable<int> values, LocalText text) =>
        List(values.Select(value => value.ToString(CultureInfo.InvariantCulture)), text);

    /// <summary>A value after an operator: negative values in parentheses.</summary>
    private static string Operand(string value) => value.StartsWith('-') ? $"({value})" : value;

    private static string ReadBasis(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string space = step.Space ?? "";
        string p = Numbers(step.Pivots, text);
        string variable = space == "N(Aᵀ)" ? "y" : "x";
        string Settings() => List(step.FreeColumns.Select(g => $"{variable}{Subscript(g)} = {(g == step.FreeIndex ? 1 : 0)}"), text);
        string Free() => List(step.FreeColumns.Select(g => variable + Subscript(g)), text);
        int vector = Array.IndexOf(step.FreeColumns, step.FreeIndex) + 1;
        switch (step.Reading)
        {
            case "pivot-columns" when space == "basis":
                return T($"Pivot columns {p} → the basis is columns {p} of A", $"主元行 {p} → 基底取 A 的第 {p} 行", $"ピボット列 {p} → 基底は A の第 {p} 列");
            case "pivot-columns":
                return T($"Pivot columns {p} → {space} takes columns {p} of A", $"主元行 {p} → {space} 取 A 的第 {p} 行", $"ピボット列 {p} → {space} は A の第 {p} 列");
            case "nonzero-rows":
                return T($"Nonzero rows {p} of the RREF → {space}", $"RREF 的非零列 {p} → {space}", $"RREF の非零行 {p} → {space}");
            case "free-variable":
                return T($"Free variable{(step.FreeColumns.Length == 1 ? "" : "s")} {Free()}: {Settings()} → {space} basis vector {vector}",
                    $"自由變數 {Free()}：{Settings()} → {space} 的第 {vector} 個基底向量",
                    $"自由変数 {Free()}：{Settings()} → {space} の基底ベクトル {vector}");
            case "zero-space" when space is "N(A)" or "N(Aᵀ)":
                return T($"No free variables: {space} = {{0}}", $"沒有自由變數：{space} = {{0}}", $"自由変数なし：{space} = {{0}}");
            case "zero-space" when space == "R(A)":
                return T($"No nonzero rows: {space} = {{0}}", $"沒有非零列：{space} = {{0}}", $"非零行なし：{space} = {{0}}");
            case "zero-space":
                return T($"No pivot columns: {space} = {{0}}", $"沒有主元行：{space} = {{0}}", $"ピボット列なし：{space} = {{0}}");
            case "integer" when space == "coefficients":
                return T($"Coefficients c × {step.Factor}: integer entries", $"係數 c 乘以 {step.Factor}，化為整數",
                    $"係数 c を {step.Factor} 倍して整数にする");
            case "integer":
                return T($"{space} basis vector {step.FreeIndex} × {step.Factor}: integer entries",
                    $"{space} 的第 {step.FreeIndex} 個基底向量乘以 {step.Factor}，化為整數向量",
                    $"{space} の基底ベクトル {step.FreeIndex} を {step.Factor} 倍して整数ベクトルにする");
            case "independent":
                return T("Every column is a pivot column → linearly independent", "每一行都是主元行 → 線性獨立", "すべての列がピボット列 → 一次独立");
            case "dependent":
                return T($"Column {step.FreeIndex} is not a pivot column: {Settings()} → coefficients c",
                    $"第 {step.FreeIndex} 行不是主元行：{Settings()} → 係數 c",
                    $"第 {step.FreeIndex} 列はピボット列ではない：{Settings()} → 係数 c");
            case "in-span":
                return T("The last column is not a pivot column → v is in the span; free variables 0 give the coefficients",
                    "最後一行不是主元行 → v 在 span 內，自由變數取 0 得到係數",
                    "最後の列はピボット列ではない → v は張る空間に含まれる。自由変数を 0 として係数を求める");
            case "not-in-span":
                return T("The last column is a pivot column → v is not in the span", "最後一行是主元行 → v 不在 span 內",
                    "最後の列がピボット列 → v は張る空間に含まれない");
            case "extend-basis":
            {
                int k = step.Count, n = step.Snapshot.Display.Length;
                var units = step.Pivots.Where(c => c > k).Select(c => "e" + Subscript(c - k)).ToArray();
                string unitRange = $"e₁…e{Subscript(n)}";
                string given = k == 1
                    ? T("Column 1 is the vector", "第 1 行是原本的向量", "第 1 列が元のベクトル")
                    : T($"Columns 1–{k} are the vectors", $"第 1～{k} 行是原本的向量", $"第 1～{k} 列が元のベクトル");
                string added = units.Length == 0
                    ? T("no unit vectors needed", "不需加入單位向量", "単位ベクトルの追加は不要")
                    : T($"add {List(units, text)}", $"加入 {List(units, text)}", $"{List(units, text)} を追加");
                return T($"{given}, columns {k + 1}–{k + n} are {unitRange}; pivot columns {p} → {added}",
                    $"{given}，第 {k + 1}～{k + n} 行是單位向量 {unitRange}；主元行 {p} → {added}",
                    $"{given}、第 {k + 1}～{k + n} 列が単位ベクトル {unitRange}；ピボット列 {p} → {added}");
            }
            case "coordinates":
                return T("Every column of B is a pivot column and the last is not → [v]_B is the last column of the RREF",
                    "B 的每一行都是主元行，最後一行不是 → [v]_B 為 RREF 的最後一行",
                    "B の列はすべてピボット列で、最後の列はそうでない → [v]_B は RREF の最後の列");
            case "change-of-basis":
                return T("RREF([C | B]) = [I | P] → P(B→C) is the right block", "RREF([C | B]) = [I | P] → P(B→C) 為右半部",
                    "RREF([C | B]) = [I | P] → P(B→C) は右側のブロック");
            // v0.6.0 eigenspaces: Space "E1" …, FreeIndex the number of λ.
            case "shift":
                return T($"{space}: A − λI with λ = {step.Value}", $"{space}：A − λI，λ = {step.Value}", $"{space}：A − λI、λ = {step.Value}");
            case "rref":
                return T($"{space}: RREF of A − λI", $"{space}：A − λI 的 RREF", $"{space}：A − λI の RREF");
            case "conjugate":
                // The conjugate in Q(√d): √d becomes −√d, which for d < 0 is the complex conjugate (i becomes −i).
                return T($"{space} is the conjugate of E{step.FreeIndex}: in every entry √d becomes −√d (for complex entries, i becomes −i)",
                    $"{space} 是 E{step.FreeIndex} 的共軛：每個元素的 √d 換成 −√d（複數時就是 i 換成 −i）",
                    $"{space} は E{step.FreeIndex} の共役：各成分の √d を −√d に置き換える（複素数では i を −i に）");
            default:
                return step.Description;
        }
    }

    private static string CofactorCell(CalculationStep step, LocalText text)
    {
        string at = $"[{step.Row},{step.Column}]";
        string formula = $"C{at} = (−1)^({step.Row}+{step.Column}) · M{at} = {step.Value}";
        return text.Get($"Minor M{at} = {step.Minor}; cofactor {formula}", $"子行列式 M{at} = {step.Minor}；餘因子 {formula}",
            $"小行列式 M{at} = {step.Minor}；余因子 {formula}");
    }

    private static string CofactorTerm(CalculationStep step, LocalText text)
    {
        string at = $"[{step.Row},{step.Column}]";
        string minor = step.Terminal is [var p, var q, var r, var s]
            ? $"({Operand(p)}·{Operand(s)} − {Operand(q)}·{Operand(r)})"
            : Operand(step.Minor ?? "");
        string formula = $"{Operand(step.Element ?? "")} · (−1)^({step.Row}+{step.Column}) · {minor} = {step.Value}";
        return step.Depth <= 1
            ? text.Get($"Term a{at}·C{at} = {formula}", $"展開項 a{at}·C{at} = {formula}", $"展開の項 a{at}·C{at} = {formula}")
            : text.Get($"Level {step.Depth}, term m{at}·C{at} of the minor above = {formula}",
                $"第 {step.Depth} 層，上一個子矩陣的展開項 m{at}·C{at} = {formula}",
                $"第 {step.Depth} 段、上の小行列の展開の項 m{at}·C{at} = {formula}");
    }

    private static string ReplaceColumn(CalculationStep step, LocalText text)
    {
        string i = Subscript(Math.Max(step.Column, 0));
        return step.Reading switch
        {
            "determinant" => $"det(A) = {step.Value}",
            "column" => text.Get($"A{i}: column {step.Column} replaced by b, det(A{i}) = {step.Value}",
                $"A{i}：以 b 取代第 {step.Column} 行，det(A{i}) = {step.Value}",
                $"A{i}：第 {step.Column} 列を b で置き換え、det(A{i}) = {step.Value}"),
            "solution" => text.Get($"xᵢ = det(Aᵢ) / det(A), det(A) = {step.Value}", $"xᵢ = det(Aᵢ) / det(A)，det(A) = {step.Value}",
                $"xᵢ = det(Aᵢ) / det(A)、det(A) = {step.Value}"),
            _ => step.Description
        };
    }

    /// <summary>A coefficient list ("1 -4 3", highest power first) as a polynomial: λ² − 4λ + 3.</summary>
    private static string Polynomial(string? coefficients) =>
        ExactFormat.Polynomial((coefficients ?? "0").Split(' ', StringSplitOptions.RemoveEmptyEntries), true);

    /// <summary>An entry of λI − A ("λ-2", "-3", "λ+1/2") as a factor: (λ − 2), (−3), (λ + 1/2), 5.</summary>
    private static string Factor(string cell)
    {
        // v0.9.0: with a parameter, "λ-k-1", "k+1", "-2k".
        if (cell.Any(c => c is >= 'a' and <= 'z'))
        {
            string styled = Styled(cell);
            return styled.Contains(' ') || styled.StartsWith('−') ? $"({styled})" : styled;
        }
        string shown = cell.Length > 1 && cell[0] == 'λ' && cell[1] is '+' or '-'
            ? $"λ {(cell[1] == '-' ? '−' : '+')} {cell[2..]}"
            : cell.StartsWith('-') ? "−" + cell[1..] : cell;
        return shown.Contains(' ') || shown.StartsWith('−') ? $"({shown})" : shown;
    }

    /// <summary>A value as its step writes it; one with a parameter as in a sentence.</summary>
    private static string Number(string? value) => value is not null && value.Any(c => c is >= 'a' and <= 'z') ? Styled(value) : value ?? "";

    private static string Power(int value) =>
        string.Concat(value.ToString(CultureInfo.InvariantCulture).Select(digit => "⁰¹²³⁴⁵⁶⁷⁸⁹"[digit - '0']));

    /// <summary>The name shown above a step's snapshot: M[1,j] for a term of the expansion of det(λI − A), the matrix of a v0.8.0 step; otherwise null.</summary>
    public static string? SnapshotName(CalculationStep step) =>
        step.Kind == StepKind.CharPolyTerm && step.Reading == "term" && step.Column >= 1 ? $"M[1,{step.Column}] =" : OrthogonalSnapshotName(step);

    private static string CharPolyTerm(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        switch (step.Reading)
        {
            case "matrix":
                return T("λI − A: the characteristic polynomial is p(λ) = det(λI − A)", "λI − A：特徵多項式 p(λ) = det(λI − A)",
                    "λI − A：固有多項式は p(λ) = det(λI − A)");
            case "term":
            {
                string at = $"[1,{step.Column}]";
                string minor = step.Terminal is [var p, var q, var r, var s]
                    ? $"({Factor(p)}·{Factor(s)} − {Factor(q)}·{Factor(r)})"
                    : $"({Polynomial(step.Minor)})";
                string formula = $"{Factor(step.Element ?? "")} · (−1)^(1+{step.Column}) · {minor} = {Polynomial(step.Value)}";
                // The entry and cofactor are those of λI − A, not of A; the snapshot is the submatrix M[1,j].
                int j = step.Column;
                return T($"Term (λI − A){at}·C{at} = {formula}. Below: M{at}, the submatrix without row 1 and column {j}",
                    $"展開項 (λI − A){at}·C{at} = {formula}。下方為 M{at}：刪去第 1 列、第 {j} 行後的子矩陣",
                    $"展開の項 (λI − A){at}·C{at} = {formula}。下は M{at}：第 1 行と第 {j} 列を除いた小行列");
            }
            case "polynomial":
                return T($"Sum of the terms: p(λ) = {Polynomial(step.Value)}", $"各項相加：p(λ) = {Polynomial(step.Value)}",
                    $"項の和：p(λ) = {Polynomial(step.Value)}");
            case "trace":
            {
                string trace = Number(step.Value);
                return T($"Check: tr(A) = {trace} = −c₁", $"驗算：tr(A) = {trace} = −c₁", $"検算：tr(A) = {trace} = −c₁");
            }
            case "determinant":
            {
                string formula = $"det(A) = {Number(step.Value)} = (−1){Power(step.Column)}c{Subscript(step.Column)}";
                return T($"Check: {formula}", $"驗算：{formula}", $"検算：{formula}");
            }
            case "factored":
            {
                var parts = new List<string>();
                for (int k = 0; k + 1 < (step.Terminal?.Length ?? 0); k += 2)
                {
                    string factor = step.Terminal![k] == "1 0" ? "λ" : $"({Polynomial(step.Terminal[k])})";
                    int m = int.Parse(step.Terminal[k + 1], CultureInfo.InvariantCulture);
                    parts.Add(m == 1 ? factor : factor + Power(m));
                }
                string product = string.Concat(parts);
                return T($"Factored: p(λ) = {product}", $"因式分解：p(λ) = {product}", $"因数分解：p(λ) = {product}");
            }
            default:
                return step.Description;
        }
    }

    private static string SyntheticDivision(CalculationStep step, LocalText text)
    {
        string r = step.Value ?? "0";
        string linear = Polynomial("1 " + (r.StartsWith('-') ? r[1..] : "-" + r));
        string formula = $"{Polynomial(step.Minor)} = ({linear})({Polynomial(step.Element)})";
        return text.Get($"Synthetic division by λ = {r} (rows: coefficients, products, sums; the last sum is the remainder 0): {formula}",
            $"綜合除法，λ = {r}（三列依序為係數、乘積、和，最後的和是餘數 0）：{formula}",
            $"組立除法、λ = {r}（各行は係数、積、和。最後の和が余り 0）：{formula}");
    }

    private static string QuadraticRoots(CalculationStep step, LocalText text)
    {
        string formula = $"{Polynomial(step.Minor)} = 0: Δ = b² − 4ac = {step.Value}, λ = {step.Element}";
        return text.Get($"Quadratic formula: {formula}", $"二次公式：{formula}", $"解の公式：{formula}");
    }

    /// <summary>The refusal of quadratic-form with a parameter: the principal minor and its factor (v0.9.0).</summary>
    [System.Text.RegularExpressions.GeneratedRegex(@"^Not supported: the principal minor (\S+) has a factor (.+) whose real roots are neither ")]
    private static partial System.Text.RegularExpressions.Regex InexactRoots();

    private static string Diagonalize(CalculationStep step, LocalText text) => step.Reading switch
    {
        "P" => text.Get("P: the eigenvectors as columns, in the order of λ", "P：特徵向量依 λ 的順序排成各行", "P：固有ベクトルを λ の順に列として並べる"),
        "D" => text.Get("D: the eigenvalues on the diagonal, in the same order", "D：對角線依相同順序放特徵值", "D：同じ順に固有値を対角に並べる"),
        "AP" => text.Get("Check: AP", "驗算：AP", "検算：AP"),
        "PD" => text.Get("PD = AP (the matrix of the step before), so A = PDP⁻¹", "PD = AP（即上一步的矩陣），因此 A = PDP⁻¹",
            "PD = AP（前のステップの行列）、したがって A = PDP⁻¹"),
        // v0.7.0, jordan.
        "chains" => text.Get("P: the Jordan chains as columns, in the order of λ", "P：Jordan 鏈依 λ 的順序排成各行", "P：ジョルダン鎖を λ の順に列として並べる"),
        "J" => text.Get("J: the Jordan blocks in the same order", "J：依相同順序排列的 Jordan 區塊", "J：同じ順に並べたジョルダン細胞"),
        "J-approximate" => text.Get("J: the Jordan blocks in the order of λ; the block sizes are exact, the eigenvalues marked ≈ are not",
            "J：Jordan 區塊依 λ 的順序排列；區塊大小是精確的，標示 ≈ 的特徵值是近似值", "J：ジョルダン細胞を λ の順に並べる。細胞の大きさは厳密、≈ の付いた固有値は近似値"),
        "PJ" => text.Get("PJ = AP (the matrix of the step before), so A = PJP⁻¹", "PJ = AP（即上一步的矩陣），因此 A = PJP⁻¹",
            "PJ = AP（前のステップの行列）、したがって A = PJP⁻¹"),
        _ => step.Description
    };

    /// <summary>The translation of a v0.5.0 Core message (report section 4.4 and the stages after it), or null.</summary>
    public static string? Message(string message, LocalText text)
    {
        if (ExtensionMessage(message, text) is { } extension) return extension;
        if (OrthogonalMessage(message, text) is { } orthogonal) return orthogonal;
        if (ParameterMessage(message, text) is { } parameter) return parameter;
        var (zh, ja) = message switch
        {
            "A square matrix is required." => ("需要方陣。", "正方行列が必要です。"),
            "A matrix of at least 2 × 2 is required." => ("矩陣至少須為 2 × 2。", "2 × 2 以上の行列が必要です。"),
            "The row and column must be within the matrix." => ("列與行必須在矩陣範圍內。", "行と列は行列の範囲内で指定してください。"),
            "det(A) = 0: Cramer's rule does not apply. Use Solve AX = B to classify the system." =>
                ("det(A) = 0：不適用 Cramer 法則。請改用「求解 AX = B」判斷方程組的解。",
                 "det(A) = 0 のため、クラメルの公式は使えません。「AX = B を解く」で解の種類を確認してください。"),
            // v1.0: floating point, where det(A) itself need not be 0.
            "At the selected tolerance, A is treated as singular, so Cramer's rule does not apply. Use Solve AX = B to classify the system." =>
                ("在指定容差下，A 視為奇異矩陣，因此不適用 Cramer 法則。請改用「求解 AX = B」判斷方程組的解。",
                 "指定された許容誤差では A を特異行列とみなすため、クラメルの公式は使えません。「AX = B を解く」で解の種類を確認してください。"),
            "The right-hand side must be a single column." => ("右側必須是單一行。", "右辺は 1 列にしてください。"),
            "The vectors must be linearly independent." => ("向量必須線性獨立。", "ベクトルは一次独立である必要があります。"),
            "The vector is not in the span of the basis." => ("向量不在基底所張的空間內。", "ベクトルが基底の張る空間に含まれていません。"),
            "Both bases must be n × n and invertible." => ("兩個基底都必須是 n × n 的可逆矩陣。", "二つの基底はどちらも n × n の正則行列にしてください。"),
            "Elimination and SVD disagree on the rank at this tolerance; the matrix is nearly rank deficient." =>
                ("在此容差下，消去法與 SVD 得到的秩不同，矩陣接近秩不足。", "この許容誤差では消去法と SVD の階数が一致しません。行列はほぼ階数不足です。"),
            "A and its transpose have different ranks at this tolerance; the matrix is nearly rank deficient. Adjust the tolerance or use exact mode." =>
                ("在此容差下，A 與 Aᵀ 的秩不同，矩陣接近秩不足。請調整容差或改用精確模式。",
                 "この許容誤差では A と Aᵀ の階数が異なり、行列はほぼ階数不足です。許容誤差を調整するか、厳密モードを使用してください。"),
            "The vectors are nearly dependent at the selected tolerance." =>
                ("在指定容差下，這些向量接近線性相依。", "選択した許容誤差では、ベクトルがほぼ一次従属です。"),
            "The coefficients are not unique (the vectors are dependent)." =>
                ("係數不唯一（向量線性相依）。", "係数は一意ではありません（ベクトルが一次従属です）。"),
            "Cofactor steps are available for matrices up to 6 × 6." =>
                ("餘因子的逐格步驟僅適用於 6 × 6 以內的矩陣。", "余因子の途中式は 6 × 6 までの行列で表示できます。"),
            "Cofactor expansion steps are available for matrices up to 10 × 10." =>
                ("餘因子展開的步驟僅適用於 10 × 10 以內的矩陣。", "余因子展開の途中式は 10 × 10 までの行列で表示できます。"),
            "Cramer steps are available for matrices up to 16 × 16." =>
                ("Cramer 法則的步驟僅適用於 16 × 16 以內的矩陣。", "クラメルの公式の途中式は 16 × 16 までの行列で表示できます。"),
            "An intermediate fraction exceeds 16,384 bits." =>
                ("計算過程中的分數超過 16,384 位元。", "計算途中の分数が 16,384 ビットを超えました。"),
            "Dimensions exceed bounds (64 per axis, 4096 cells)." =>
                ("尺寸超過上限（每軸 64、共 4,096 格）。", "サイズが上限（各軸 64、合計 4,096 要素）を超えています。"),
            "Dimensions exceed bounds (1000 per axis, 1000000 cells)." =>
                ("尺寸超過上限（每軸 1,000、共 1,000,000 格）。", "サイズが上限（各軸 1,000、合計 1,000,000 要素）を超えています。"),
            "Step limit reached (256 cells per snapshot, 150 snapshots)." =>
                ("已達步驟上限（每個快照 256 格、最多 150 個快照），部分步驟未顯示。", "途中式の上限（1 つあたり 256 要素、150 個まで）に達したため、一部を省略しました。"),
            // Workspaces: v0.9.0 opens versions 1 to 7; a later file is refused as v0.8.0 refuses version 7.
            "Unsupported workspace data." => ("不支援的工作區資料（可能是較新版本建立的檔案）。", "対応していないワークスペースのデータです（新しいバージョンで作成されたファイルの可能性があります）。"),
            "Invalid workspace matrix dimensions or cell size." => ("工作區中的矩陣尺寸或儲存格長度無效。", "ワークスペースの行列のサイズまたはセルの長さが無効です。"),
            "Invalid workspace settings." => ("工作區的設定值無效。", "ワークスペースの設定が無効です。"),
            // Importing an exported radical result (A and B take numbers only).
            "A matrix cell is not valid numeric data." =>
                ("矩陣檔案中有儲存格不是有效的數值（含根式或近似值的結果不能匯入）。", "行列ファイルに有効な数値でないセルがあります（平方根や近似値を含む結果は読み込めません）。"),
            // v0.6.0: char-poly and exact eigen (report 4.3 and the stages after it).
            "Exact eigenvalues support at most 32 × 32 matrices." =>
                ("精確特徵值最多支援 32 × 32 的矩陣。", "厳密な固有値は 32 × 32 までの行列に対応しています。"),
            "The characteristic polynomial supports at most 64 × 64 matrices." =>
                ("特徵多項式最多支援 64 × 64 的矩陣。", "固有多項式は 64 × 64 までの行列に対応しています。"),
            "Some eigenvalues are roots of a factor of degree 3 or more; they are shown as decimal approximations, without eigenvectors." =>
                ("部分特徵值是三次以上因式的根，以小數近似值表示，不提供特徵向量。", "一部の固有値は 3 次以上の因数の根のため、小数の近似値で示し、固有ベクトルは求めません。"),
            "P and D are not shown: some eigenvalues have no exact form." =>
                ("部分特徵值沒有精確表示，因此不輸出 P 與 D。", "一部の固有値に厳密な表現がないため、P と D は出力しません。"),
            "The characteristic polynomial could not be split into square-free factors within 16,384 bits." =>
                ("特徵多項式的無重根分解超過 16,384 位元。", "固有多項式の無平方分解が 16,384 ビットを超えました。"),
            "Floating-point characteristic polynomial coefficients are unreliable for large or ill-conditioned matrices." =>
                ("浮點數的特徵多項式係數對大型或病態矩陣不可靠；需要正確值請改用精確模式。", "浮動小数点の固有多項式の係数は、大きな行列や悪条件の行列では信頼できません。正確な値には厳密モードを使ってください。"),
            "Some approximations λ≈ are shown with fewer digits: only those digits are proven." =>
                ("部分近似值 λ≈ 顯示的位數較少：只顯示經過證明的位數。", "一部の近似値 λ≈ は桁数を減らして表示しています。表示した桁だけが保証されています。"),
            "Some approximations λ≈ could not be confirmed; treat them as rough estimates." =>
                ("部分近似值 λ≈ 無法確認精度，只能當作粗略的估計。", "一部の近似値 λ≈ は精度を確認できませんでした。おおよその値として扱ってください。"),
            "Some factors q(λ) divide p(λ) more than once; λ≈ lists each of their roots once." =>
                ("部分因式 q(λ) 在 p(λ) 中出現不只一次；λ≈ 對每個根只列一次。", "一部の因数 q(λ) は p(λ) に複数回現れます。λ≈ では各根を 1 回だけ示します。"),
            "Some roots of the factors q(λ) could not be approximated; λ≈ leaves them out." =>
                ("部分因式 q(λ) 的根無法求得近似值，λ≈ 未列出這些根。", "一部の因数 q(λ) の根は近似値を求められなかったため、λ≈ に含めていません。"),
            "Whether every eigenvalue is real was decided from approximations." =>
                ("特徵值是否全為實數，是由近似值判定的。", "固有値がすべて実数かどうかは、近似値から判定しました。"),
            "With a parameter, A and B can have at most 8 rows and 8 columns." =>
                ("含參數時，A 與 B 最多 8 列、8 行。", "パラメーターを含む場合、A と B は 8 行 8 列までです。"),
            "With a parameter, quadratic-form takes at most 6 rows and 6 columns: it may need all 2^n-1 principal minors." =>
                ("含參數時，二次型最多 6 列、6 行：可能需要檢查全部 2ⁿ − 1 個主子式。",
                 "パラメーターを含む場合、二次形式は 6 行 6 列までです。2ⁿ − 1 個の主小行列式すべてを調べることがあるためです。"),
            _ when InexactRoots().Match(message) is { Success: true } match =>
                ($"不支援：主子式 {MinorName(match.Groups[1].Value)} 的因式 {Styled(match.Groups[2].Value)} 有實根，但不是有理數，也不是 a+b√d 的形式，因此區間沒有精確的端點。請改為代入參數的值。",
                 $"未対応：主小行列式 {MinorName(match.Groups[1].Value)} の因数 {Styled(match.Groups[2].Value)} の実根は有理数でも a+b√d の形でもないため、区間の端点を厳密に表せません。パラメーターに値を代入してください。"),
            "The result exceeds degree 64 in the parameter." =>
                ("結果中參數的次數超過 64。", "結果に含まれるパラメーターの次数が 64 を超えています。"),
            "Where the vectors have more than one independent relation, the coefficients show only one of them; null-space gives a basis of all." =>
                ("向量之間有不只一組獨立的相依關係時，係數只列出其中一組；全部關係的基底請用「零空間」。",
                 "ベクトルの間に独立な関係が複数ある場合、係数はそのうちの 1 つだけです。すべての関係の基底は「零空間」で求められます。"),
            "With a parameter, vectors are not scaled to integers." =>
                ("含參數時，向量不會化為整數。", "パラメーターを含む場合、ベクトルは整数にしません。"),
            "A has no parameter, so there was nothing to substitute." =>
                ("A 沒有參數，沒有代入任何值。", "A にパラメーターがないため、何も代入していません。"),
            "The parameter λ is the variable of the characteristic polynomial. Use another letter, e.g. k." =>
                ("參數 λ 是特徵多項式的變數，請改用其他字母，例如 k。", "パラメーター λ は固有多項式の変数です。k など別の文字を使ってください。"),
            "No prime suitable for the exact root search was found." =>
                ("找不到適合精確求根的質數。", "厳密な根の探索に使える素数が見つかりませんでした。"),
            _ => ((string?)null, (string?)null)
        };
        return zh is null || ja is null ? null : text.Get(message, zh, ja);
    }
}
