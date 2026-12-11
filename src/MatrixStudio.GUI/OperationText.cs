using System.Globalization;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>
/// What the GUI shows for the v0.5.0 operations (subspaces, bases, minors, cofactors, Cramer's rule): editor titles,
/// parameter fields, input checks, statuses, output names, step explanations and Core messages in three languages.
/// No WinUI types, so the GUI tests can use it. Steps are explained from their structured fields, never from the
/// English description.
/// </summary>
internal static class OperationText
{
    /// <summary>The v0.5.0 operations on the vector page, after the eleven older ones.</summary>
    public static readonly string[] SpaceOperations =
        ["subspaces", "null-space", "independence", "span", "basis", "extend-basis", "coordinates", "change-of-basis"];

    /// <summary>The v0.5.0 operations around the determinant (matrix page) and Cramer's rule (equation page).</summary>
    public static readonly string[] CofactorOperations = ["minor", "cofactor-matrix", "adjugate", "cofactor-expansion", "cramer"];

    /// <summary>An operation v0.4.0 does not know: its workspace is saved as version 3.</summary>
    public static bool IsNew(string operation) => SpaceOperations.Contains(operation) || CofactorOperations.Contains(operation);

    /// <summary>Operations that read the tolerance field (used in floating point; shown in both modes, as before).</summary>
    public static bool UsesTolerance(string operation) =>
        operation is "solve" or "least-squares" or "rank" or "ref" or "rref" or "inverse" or "pinv" or "gaussian" or "gauss-jordan"
            or "condition" || IsNew(operation);

    /// <summary>minor: the row i and the column j.</summary>
    public static bool UsesEntry(string operation) => operation == "minor";

    /// <summary>cofactor-expansion: along a row or a column, and its number.</summary>
    public static bool UsesExpansion(string operation) => operation == "cofactor-expansion";

    /// <summary>The "integer basis vectors" check box: exact mode, and the operations whose bases it scales.</summary>
    public static bool ShowsIntegerBasis(string operation, ArithmeticMode mode) =>
        mode == ArithmeticMode.Exact && operation is "subspaces" or "null-space" or "independence";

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
        _ => status
    };

    /// <summary>The title of a result output; operation tells the solution of Cramer's rule from a particular solution.</summary>
    public static string OutputName(string name, string? operation, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        if (name.Length > 3 && name[0] is 'M' or 'C' && name[1] == '[')
            return name[0] == 'M' ? T($"Minor {name}", $"子行列式 {name}", $"小行列式 {name}") : T($"Cofactor {name}", $"餘因子 {name}", $"余因子 {name}");
        return name switch
        {
            "result" => T("Result matrix", "結果矩陣", "結果行列"),
            "solution" when operation == "cramer" => T("Solution x", "解 x", "解 x"),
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
            _ => name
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

    /// <summary>The translation of a v0.5.0 Core message (report section 4.4 and the stages after it), or null.</summary>
    public static string? Message(string message, LocalText text)
    {
        var (zh, ja) = message switch
        {
            "A square matrix is required." => ("需要方陣。", "正方行列が必要です。"),
            "A matrix of at least 2 × 2 is required." => ("矩陣至少須為 2 × 2。", "2 × 2 以上の行列が必要です。"),
            "The row and column must be within the matrix." => ("列與行必須在矩陣範圍內。", "行と列は行列の範囲内で指定してください。"),
            "det(A) = 0: Cramer's rule does not apply. Use Solve AX = B to classify the system." =>
                ("det(A) = 0：不適用 Cramer 法則。請改用「求解 AX = B」判斷方程組的解。",
                 "det(A) = 0 のため、クラメルの公式は使えません。「AX = B を解く」で解の種類を確認してください。"),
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
            _ => ((string?)null, (string?)null)
        };
        return zh is null || ja is null ? null : text.Get(message, zh, ja);
    }
}
