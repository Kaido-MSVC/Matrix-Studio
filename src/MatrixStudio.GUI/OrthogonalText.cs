using System.Globalization;
using System.Text;
using System.Text.RegularExpressions;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>
/// What v0.8.0 adds to the GUI: the operations orth-diag, ldlt and projection-matrix, and the exact mode of QR,
/// Gram–Schmidt, the vectors, least squares, the pseudoinverse, Cholesky and SVD. Which of them need a version-6
/// workspace, their sizes and hints, and their output names, step explanations and messages in three languages.
/// </summary>
internal static partial class OperationText
{
    /// <summary>The operations only v0.8.0 knows.</summary>
    public static readonly string[] OrthogonalOperations = ["orth-diag", "ldlt", "projection-matrix"];

    /// <summary>The older operations whose exact mode is new in v0.8.0; their floating-point mode is unchanged.</summary>
    public static readonly string[] NewExactOperations =
        ["qr", "orthogonalize", "vector-add", "vector-subtract", "vector-scale", "dot", "cross", "outer", "length", "normalize", "project",
         "least-squares", "pinv", "cholesky", "svd"];

    /// <summary>
    /// What only v0.8.0 calculates: its workspace is saved as version 6, which v0.7.0 refuses when opening it
    /// (decision D13). The floating-point mode of the older operations keeps its earlier version.
    /// </summary>
    public static bool NeedsV080(string operation, ArithmeticMode mode) =>
        OrthogonalOperations.Contains(operation) || mode == ArithmeticMode.Exact && NewExactOperations.Contains(operation);

    /// <summary>The 32 × 32 limits of the exact results with square roots or eigenvalues (D6), with Core's messages; or null.</summary>
    private static string? OrthogonalSizeProblem(string operation, ArithmeticMode mode, int rows, int columns, LocalText text)
    {
        if (mode != ArithmeticMode.Exact || rows <= 32 && columns <= 32) return null;
        string? name = operation switch
        {
            "qr" => "QR",
            "orthogonalize" => "orthogonalization",
            "cholesky" => "Cholesky",
            "orth-diag" => "orthogonal diagonalization",
            "svd" => "SVD",
            _ => null
        };
        return name is null ? null : Message($"Exact {name} supports at most 32 rows and 32 columns.", text);
    }

    /// <summary>The hint under a v0.8.0 operation or exact mode, or null.</summary>
    public static string? OrthogonalHint(string operation, ArithmeticMode mode, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        bool exact = mode == ArithmeticMode.Exact;
        return operation switch
        {
            "qr" when exact => T("A = QR in compact form: dependent columns are skipped, and the first nonzero entry of each row of R is positive. Floating point gives the full Q, and signs can differ.",
                "A = QR（精簡形）：略過相依的行，R 每列的第一個非零元素為正。浮點數模式輸出完整的 Q，正負號可能不同。",
                "A = QR（縮約形）：従属な列は省き、R の各行の最初の 0 でない成分は正です。浮動小数点モードは完全な Q を出力し、符号が異なることがあります。"),
            "orthogonalize" when exact => T("Gram–Schmidt on the columns of A; dependent columns are skipped.",
                "對 A 的各行做 Gram–Schmidt；略過相依的行。", "A の各列にグラム・シュミットの直交化を行います。従属な列は省きます。"),
            "svd" when exact => T("A = UΣVᵀ when every σ² is rational; otherwise only the σ² are given.",
                "σ² 全為有理數時 A = UΣVᵀ；否則只列出 σ²。", "σ² がすべて有理数なら A = UΣVᵀ。そうでなければ σ² のみを示します。"),
            "orth-diag" when exact => T("A must be symmetric. A = QDQᵀ; when Q has no exact form, orthogonal columns V or only the eigenvalues are given.",
                "A 須為對稱矩陣。A = QDQᵀ；Q 沒有精確表示時，改為列出正交的 V，或只列出特徵值。",
                "A には対称行列を指定してください。A = QDQᵀ。Q に厳密な表現がないときは、直交する列 V または固有値のみを示します。"),
            "orth-diag" => T("A must be symmetric. A = QDQᵀ.", "A 須為對稱矩陣。A = QDQᵀ。", "A には対称行列を指定してください。A = QDQᵀ。"),
            "ldlt" => T("A must be symmetric. PᵀAP = LDLᵀ, with symmetric row and column swaps only.",
                "A 須為對稱矩陣。PᵀAP = LDLᵀ，只使用對稱的列與行對調。", "A には対称行列を指定してください。PᵀAP = LDLᵀ。行と列の対称な入れ替えだけを使います。"),
            "projection-matrix" => T("P = Pᵀ = P²; Pb is the orthogonal projection of b onto the column space C(A).",
                "P = Pᵀ = P²；Pb 是 b 在行空間 C(A) 上的正交投影。", "P = Pᵀ = P²。Pb は b の列空間 C(A) への直交射影です。"),
            _ => null
        };
    }

    // ---- Output names ----

    /// <summary>The titles of v0.8.0 outputs, or null; short, so Copy and Export stay on the toolbar. Floating-point results of the older operations keep theirs.</summary>
    private static string? OrthogonalName(string name, string operation, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string Orthogonal() => T("V (orthogonal columns)", "V（各行正交）", "V（直交する列）");
        string Lengths() => T("Squared lengths ‖vₖ‖²", "長度平方 ‖vₖ‖²", "長さの 2 乗 ‖vₖ‖²");
        return (operation, name) switch
        {
            ("qr" or "orthogonalize", "Q") => T("Q (orthonormal columns)", "Q（各行單位正交）", "Q（正規直交する列）"),
            ("qr", "R") => T("R (upper triangular or echelon)", "R（上三角或階梯形）", "R（上三角または階段形）"),
            ("qr" or "orthogonalize" or "orth-diag", "V") => Orthogonal(),
            ("qr" or "orthogonalize" or "orth-diag", "‖v‖²") => Lengths(),
            ("orth-diag", "Q") => T("Q (orthonormal eigenvectors)", "Q（單位正交的特徵向量）", "Q（正規直交する固有ベクトル）"),
            ("orth-diag", "D") => T("D (eigenvalues on the diagonal)", "D（對角線為特徵值）", "D（対角成分が固有値）"),
            ("least-squares", "solution") => T("Least-squares solution x̂", "最小平方解 x̂", "最小二乗解 x̂"),
            ("least-squares", "p") => T("Projection p = Ax̂", "投影 p = Ax̂", "射影 p = Ax̂"),
            ("least-squares", "e") => T("Error e = b − p", "誤差 e = b − p", "誤差 e = b − p"),
            ("least-squares", "‖e‖²") => T("Squared error ‖e‖²", "誤差平方 ‖e‖²", "誤差の 2 乗 ‖e‖²"),
            ("pinv", "result") => T("Pseudoinverse A⁺", "偽逆矩陣 A⁺", "擬似逆行列 A⁺"),
            ("projection-matrix", "P") => T("Projection matrix P", "投影矩陣 P", "射影行列 P"),
            ("ldlt", "P") => T("P (row and column order)", "P（列與行的順序）", "P（行と列の順序）"),
            ("ldlt", "L") => T("L (unit lower triangular)", "L（單位下三角）", "L（単位下三角）"),
            ("ldlt", "D") => T("D (diagonal)", "D（對角矩陣）", "D（対角行列）"),
            ("cholesky", "L") => T("L (lower triangular)", "L（下三角）", "L（下三角）"),
            ("svd", "U") => T("U (left singular vectors)", "U（左奇異向量）", "U（左特異ベクトル）"),
            ("svd", "Σ") => T("Σ (singular values)", "Σ（奇異值）", "Σ（特異値）"),
            ("svd", "Vᵀ") => T("Vᵀ (right singular vectors)", "Vᵀ（右奇異向量）", "Vᵀ（右特異ベクトル）"),
            ("svd", "σ²") => T("Squared singular values σ²", "奇異值平方 σ²", "特異値の 2 乗 σ²"),
            ("svd", "σ²≈") => T("Approximate σ²≈", "近似的奇異值平方 σ²≈", "特異値の 2 乗の近似値 σ²≈"),
            _ => null
        };
    }

    // ---- Steps ----

    /// <summary>What the snapshot of a v0.8.0 step is ("v₂ =", "AᵀA ="), the same in every language; or null.</summary>
    private static string? OrthogonalSnapshotName(CalculationStep step) => (step.Kind, step.Reading) switch
    {
        (StepKind.GramSchmidt or StepKind.OrthogonalDiagonal, "vector") => $"v{Subscript(step.FreeIndex)} =",
        (StepKind.GramSchmidt or StepKind.OrthogonalDiagonal, "normalize") => "Q =",
        (StepKind.GramSchmidt, "R") => "R =",
        (StepKind.LeastSquares, "particular") => "x₀ =",
        (StepKind.LeastSquares, "null-space") => "N =",
        (StepKind.LeastSquares, "minimum-norm") => "x̂ =",
        (StepKind.LeastSquares, "projection") => "p =",
        (StepKind.LeastSquares, "error") => "e =",
        (StepKind.FullRank, "C") => "C =",
        (StepKind.FullRank, "F") => "F =",
        (StepKind.FullRank, "inverse-C") => "(CᵀC)⁻¹ =",
        (StepKind.FullRank, "inverse-F") => "(FFᵀ)⁻¹ =",
        (StepKind.FullRank, "pinv") => "A⁺ =",
        (StepKind.FullRank or StepKind.OrthogonalDiagonal, "P") => "P =",
        (StepKind.SymmetricFactor, "order") => "PᵀAP =",
        (StepKind.SymmetricFactor, "L" or "cholesky") => "L =",
        (StepKind.SymmetricFactor, "unit") => "M =",
        (StepKind.OrthogonalDiagonal or StepKind.SingularValue, "V") => "V =",
        (StepKind.OrthogonalDiagonal, "D") => "D =",
        (StepKind.SingularValue, "gram") => "AᵀA =",
        (StepKind.SingularValue, "complete") => "U =",
        (StepKind.SingularValue, "Sigma") => "Σ =",
        (StepKind.SingularValue, "sigma2") => "σ² =",
        _ => null
    };

    /// <summary>
    /// first ± c₁·name₁ ± …, without the zero terms; minus subtracts every term. "a₂ − (1/2)v₁", "b₃ + (2−√2)v₁",
    /// "√2·y₁²": a fraction or a sum takes parentheses, a root a dot (√2v would read as √(2v)). "0" when nothing is left.
    /// </summary>
    private static string Combination(string first, string[] coefficients, Func<int, string> name, bool minus)
    {
        var sum = new StringBuilder(first);
        for (int i = 0; i < coefficients.Length; i++)
        {
            string cell = coefficients[i];
            if (cell == "0") continue;
            string magnitude = cell.TrimStart('-');
            bool single = !magnitude.AsSpan().ContainsAny('+', '-');
            bool negative = single && cell.StartsWith('-');
            string factor = !single ? $"({Minus(cell)})" : magnitude == "1" ? "" : magnitude.Contains('/') ? $"({magnitude})"
                : magnitude.Contains('√') ? magnitude + "·" : magnitude;
            string sign = sum.Length == 0 ? negative != minus ? "−" : "" : negative != minus ? " − " : " + ";
            sum.Append(sign).Append(factor).Append(name(i));
        }
        return sum.Length == 0 ? "0" : sum.ToString();
    }

    /// <summary>"‖v₁‖² = 2, ‖v₂‖² = 3/2": value k named by name(k), k from 0.</summary>
    private static string Values(string[]? values, Func<int, string> name, LocalText text) =>
        List((values ?? []).Select((value, k) => $"{name(k)} = {Minus(value)}"), text);

    private static string GramSchmidt(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        static string V(int i) => "v" + Subscript(i + 1);
        string k = Subscript(step.FreeIndex), j = Subscript(step.Column);
        switch (step.Reading)
        {
            case "vector":
                return List(new[] { $"v{k} = {Combination("a" + j, step.Terminal ?? [], V, true)}", $"‖v{k}‖² = {step.Value}" }, text);
            case "dependent":
            {
                string formula = $"a{j} = {Combination("", step.Terminal ?? [], V, false)}";
                return T($"{formula}: depends on earlier columns, skipped", $"{formula}：與前面的行相依，略過", $"{formula}：前の列に従属するため省く");
            }
            case "normalize":
            {
                string norms = Values(step.Terminal, i => $"‖{V(i)}‖", text);
                return T($"Q: qₖ = vₖ/‖vₖ‖ with {norms}", $"Q：qₖ = vₖ/‖vₖ‖，其中 {norms}", $"Q：qₖ = vₖ/‖vₖ‖、ただし {norms}");
            }
            case "R" when step.Count == 1:
                return T("R = QᵀA: rₖⱼ = qₖ · aⱼ, in echelon form: the first nonzero entry of row k is ‖vₖ‖ > 0",
                    "R = QᵀA：rₖⱼ = qₖ · aⱼ，為階梯形，第 k 列的第一個非零元素為 ‖vₖ‖ > 0",
                    "R = QᵀA：rₖⱼ = qₖ · aⱼ、階段形で、第 k 行の最初の 0 でない成分は ‖vₖ‖ > 0");
            case "R":
                return T("R = QᵀA: rₖⱼ = qₖ · aⱼ, rₖₖ = ‖vₖ‖ > 0", "R = QᵀA：rₖⱼ = qₖ · aⱼ，rₖₖ = ‖vₖ‖ > 0", "R = QᵀA：rₖⱼ = qₖ · aⱼ、rₖₖ = ‖vₖ‖ > 0");
            default:
                return step.Description;
        }
    }

    private static string LeastSquares(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        switch (step.Reading)
        {
            case "normal":
                return T("Normal equations AᵀAx = Aᵀb: eliminate [AᵀA | Aᵀb]", "正規方程式 AᵀAx = Aᵀb：對 [AᵀA | Aᵀb] 做消去", "正規方程式 AᵀAx = Aᵀb：[AᵀA | Aᵀb] を消去する");
            case "particular":
            {
                string free = List(step.FreeColumns.Select(c => "x" + Subscript(c)), text);
                return T($"AᵀA is singular: x₀, the solution with {free} set to 0", $"AᵀA 為奇異矩陣：x₀ 是 {free} 取 0 的解", $"AᵀA は特異：x₀ は {free} を 0 とした解");
            }
            case "null-space":
                return T("N: a basis of N(A) = N(AᵀA), one column for each free variable", "N：N(A) = N(AᵀA) 的基底，每個自由變數一行",
                    "N：N(A) = N(AᵀA) の基底、自由変数ごとに 1 列");
            case "minimum-norm":
                return T("x̂ = x₀ − N(NᵀN)⁻¹Nᵀx₀, the solution orthogonal to N(A)", "x̂ = x₀ − N(NᵀN)⁻¹Nᵀx₀，與 N(A) 正交的解", "x̂ = x₀ − N(NᵀN)⁻¹Nᵀx₀、N(A) に直交する解");
            case "projection":
                return T("p = Ax̂, the projection of b onto C(A)", "p = Ax̂，b 在 C(A) 上的投影", "p = Ax̂、b の C(A) への射影");
            case "error":
                return List(new[] { "e = b − p", $"‖e‖² = {List(step.Terminal ?? [], text)}", "Aᵀe = 0" }, text);
            default:
                return step.Description;
        }
    }

    private static string FullRank(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string pivots = Numbers(step.Pivots, text), noun = step.Pivots.Length == 1 ? "column" : "columns";
        switch (step.Reading)
        {
            case "rref" when step.Pivots.Length == 0:
                return T("RREF of A: no pivot columns, rank 0", "A 的 RREF：沒有主元行，秩為 0", "A の RREF：ピボット列なし、階数 0");
            case "rref":
                return T($"RREF of A: pivot {noun} {pivots}, rank {step.Count}", $"A 的 RREF：主元行 {pivots}，秩為 {step.Count}", $"A の RREF：ピボット列 {pivots}、階数 {step.Count}");
            case "C":
                return T($"C: the pivot {noun} {pivots} of A", $"C：A 的主元行（第 {pivots} 行）", $"C：A のピボット列（第 {pivots} 列）");
            case "F":
                return T("F: the nonzero rows of the RREF, A = CF", "F：RREF 的非零列，A = CF", "F：RREF の非零行、A = CF");
            case "inverse-C":
                return "(CᵀC)⁻¹";
            case "inverse-F":
                return "(FFᵀ)⁻¹";
            case "pinv" when step.Count == 0:
                return T("A = 0, so A⁺ = 0", "A = 0，所以 A⁺ = 0", "A = 0 なので A⁺ = 0");
            case "pinv":
                return "A⁺ = Fᵀ(FFᵀ)⁻¹(CᵀC)⁻¹Cᵀ";
            case "P" when step.Count == 0:
                return T("A = 0, so P = 0", "A = 0，所以 P = 0", "A = 0 なので P = 0");
            case "P":
                return T("P = C(CᵀC)⁻¹Cᵀ, the projection onto C(A)", "P = C(CᵀC)⁻¹Cᵀ，到 C(A) 的投影", "P = C(CᵀC)⁻¹Cᵀ、C(A) への射影");
            default:
                return step.Description;
        }
    }

    private static string SymmetricFactor(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        switch (step.Reading)
        {
            case "order":
            {
                string order = Numbers(step.Pivots, text);
                return T($"PᵀAP: the rows and columns of A in the order {order}, so that no zero pivot has a nonzero entry below it",
                    $"PᵀAP：A 的列與行依 {order} 的順序排列，使每個為 0 的主元下方都沒有非零元素",
                    $"PᵀAP：A の行と列を {order} の順に並べ、0 のピボットの下に 0 でない成分がないようにする");
            }
            case "L":
            {
                string equation = step.Count == 1 ? "PᵀAP = LDLᵀ" : "A = LDLᵀ";
                return T($"L: unit lower triangular, lᵣₖ the multiples of the steps above; {equation}", $"L：單位下三角，lᵣₖ 為上面各步的倍數；{equation}",
                    $"L：単位下三角、lᵣₖ は上の各ステップの倍率；{equation}");
            }
            case "unit":
                return T("M: unit lower triangular, mᵣₖ the multiples of the steps above; A = MDMᵀ, all dₖ > 0",
                    "M：單位下三角，mᵣₖ 為上面各步的倍數；A = MDMᵀ，所有 dₖ > 0", "M：単位下三角、mᵣₖ は上の各ステップの倍率；A = MDMᵀ、すべての dₖ > 0");
            case "cholesky":
            {
                string roots = Values(step.Terminal, k => $"√d{Subscript(k + 1)}", text);
                return T($"L = M√D: column k of M times √dₖ; {roots}", $"L = M√D：M 的第 k 行乘以 √dₖ；{roots}", $"L = M√D：M の第 k 列に √dₖ を掛ける；{roots}");
            }
            default:
                return step.Description;
        }
    }

    private static string OrthogonalDiagonal(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string Lengths() => Values(step.Terminal, k => $"‖v{Subscript(k + 1)}‖²", text);
        switch (step.Reading)
        {
            case "P":
                return T("P: the eigenvectors bₖ as columns, in the order of λ", "P：特徵向量 bₖ 依 λ 的順序排成各行", "P：固有ベクトル bₖ を λ の順に列として並べる");
            case "vector":
            {
                string k = Subscript(step.FreeIndex);
                string equation = $"v{k} = {Combination("b" + k, step.Terminal ?? [], i => "v" + Subscript(step.Pivots[i]), true)}";
                return T($"{step.Space}: {equation}", $"{step.Space}：{equation}", $"{step.Space}：{equation}");
            }
            case "normalize":
                return T($"Q: qₖ = vₖ/‖vₖ‖; {Lengths()}", $"Q：qₖ = vₖ/‖vₖ‖；{Lengths()}", $"Q：qₖ = vₖ/‖vₖ‖；{Lengths()}");
            case "V":
                return T($"V: orthogonal columns vₖ, not normalized; {Lengths()}", $"V：各行 vₖ 正交，未正規化；{Lengths()}", $"V：直交する列 vₖ、正規化なし；{Lengths()}");
            case "D" when step.Count == 1:
                return T("D: the eigenvalues in the same order; VᵀV = diag(‖vₖ‖²) and AV = VD", "D：相同順序的特徵值；VᵀV = diag(‖vₖ‖²)，AV = VD",
                    "D：同じ順の固有値；VᵀV = diag(‖vₖ‖²)、AV = VD");
            case "D":
                return T("D: the eigenvalues in the same order; QᵀAQ = D, so A = QDQᵀ", "D：相同順序的特徵值；QᵀAQ = D，因此 A = QDQᵀ", "D：同じ順の固有値；QᵀAQ = D、したがって A = QDQᵀ");
            case "axes":
            {
                string form = Combination("", step.Terminal ?? [], k => $"y{Subscript(k + 1)}²", false);
                return T($"Principal axes, x = Qy: q = xᵀAx = {form}", $"主軸形式，x = Qy：q = xᵀAx = {form}", $"主軸形、x = Qy：q = xᵀAx = {form}");
            }
            case "unsplit":
                return Unsplit(step, text);
            default:
                return step.Description;
        }
    }

    /// <summary>Why a factor of p(λ) has no exact roots: the candidates of the rational root theorem, each with its values.</summary>
    private static string Unsplit(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string q = "q" + Subscript(step.FreeIndex);
        string head = $"{q}(λ) = {Polynomial(step.Value)}";
        var tried = (step.Terminal ?? []).Chunk(3).ToArray();
        string candidates = List(tried.Select(r => "±" + r[0]), text);
        string values = List(tried.SelectMany(r => new[] { $"{q}({r[0]}) = {Minus(r[1])}", $"{q}(−{r[0]}) = {Minus(r[2])}" }), text);
        string listed = tried.Length == 0
            ? T("too many to list, none is a root", "數量太多，不逐一列出，但都不是根", "候補が多いため列挙しないが、どれも根ではない")
            : $"{candidates}{T("; ", "；", "；")}{values}";
        int degree = (step.Value ?? "0").Split(' ').Length - 1;
        string reason = step.Count == 1
            ? T("Degree 3 without a rational root: irreducible, so its roots are neither rational nor a + b√d.",
                "三次式沒有有理根就不可約，所以它的根不是有理數，也不是 a + b√d。", "有理根をもたない 3 次式は既約なので、根は有理数でも a + b√d でもない。")
            : T($"Degree {degree}: no rational root and no quadratic factor was found, so its roots are left as decimal approximations.",
                $"{degree} 次式：找不到有理根，也找不到二次因式，所以根以小數近似值表示。", $"{degree} 次式：有理根も 2 次の因数も見つからないため、根は小数の近似値で示す。");
        return T($"{head}: no rational root; candidates ±p/q with p | {step.Element} and q | {step.Minor}: {listed}. {reason}",
            $"{head}：沒有有理根；候選值 ±p/q，p | {step.Element}、q | {step.Minor}：{listed}。{reason}",
            $"{head}：有理根なし；候補 ±p/q、p | {step.Element}、q | {step.Minor}：{listed}。{reason}");
    }

    private static string SingularValue(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string Lengths(string letter, int first) => Values(step.Terminal, k => $"‖{letter}{Subscript(first + k)}‖²", text);
        switch (step.Reading)
        {
            case "gram":
                return T("AᵀA: its eigenvalues are the σₖ²", "AᵀA：特徵值就是各 σₖ²", "AᵀA：その固有値が σₖ²");
            case "characteristic":
                return $"p(λ) = det(λI − AᵀA) = {Polynomial(step.Value)}";
            case "space":
            {
                string i = Subscript(step.FreeIndex), space = $"N(AᵀA − λ{i}I)", value = $"λ{i} = {step.Value}";
                return T($"{step.Space}: a basis of {space}, {value}", $"{step.Space}：{space} 的基底，{value}", $"{step.Space}：{space} の基底、{value}");
            }
            case "V":
                return T($"V: the columns vₖ/‖vₖ‖; {Lengths("v", 1)}", $"V：各行為 vₖ/‖vₖ‖；{Lengths("v", 1)}", $"V：各列は vₖ/‖vₖ‖；{Lengths("v", 1)}");
            case "sigma":
            {
                string values = Values(step.Terminal, k => "σ" + Subscript(k + 1), text);
                return T($"σₖ = √λₖ: {values}", $"σₖ = √λₖ：{values}", $"σₖ = √λₖ：{values}");
            }
            case "U":
            {
                string range = step.Count switch { 1 => "k = 1", 2 => "k = 1, 2", _ => $"k = 1, …, {step.Count}" };
                return T($"uₖ = Avₖ/σₖ, {range}", $"uₖ = Avₖ/σₖ，{range}", $"uₖ = Avₖ/σₖ、{range}");
            }
            case "left-null":
            {
                string columns = Columns(step.FreeIndex, step.Count, text);
                return T($"N(Aᵀ): a basis from the RREF of Aᵀ, for {columns} of U", $"N(Aᵀ)：由 Aᵀ 的 RREF 求得基底，用於 U 的{columns}", $"N(Aᵀ)：Aᵀ の RREF から求めた基底、U の{columns}に使う");
            }
            case "complete":
            {
                string columns = Columns(step.FreeIndex, step.Count, text), lengths = Lengths("w", step.FreeIndex);
                return T($"U: {columns} from N(Aᵀ) by Gram–Schmidt, normalized; {lengths}", $"U：{columns}由 N(Aᵀ) 的基底做 Gram–Schmidt 再正規化；{lengths}",
                    $"U：{columns}は N(Aᵀ) の基底をグラム・シュミットで直交化し、正規化したもの；{lengths}");
            }
            case "Sigma":
                return T("Σ: the σₖ on the diagonal; A = UΣVᵀ", "Σ：對角線為 σₖ；A = UΣVᵀ", "Σ：対角成分が σₖ；A = UΣVᵀ");
            case "sigma2":
                return T("σ²: the eigenvalues of AᵀA, from the largest", "σ²：AᵀA 的特徵值，由大到小", "σ²：AᵀA の固有値、大きい順");
            default:
                return step.Description;
        }
    }

    // ---- Messages ----

    [GeneratedRegex(@"^Columns? ([0-9]+(?:, [0-9]+)*) depends? on earlier columns and (?:was|were) skipped; Q has ([0-9]+) columns?\.$", RegexOptions.CultureInvariant)]
    private static partial Regex SkippedColumns();

    [GeneratedRegex(@"^Exact (QR|orthogonalization|Cholesky|SVD|orthogonal diagonalization) supports at most ([0-9]+) rows and \2 columns\.$", RegexOptions.CultureInvariant)]
    private static partial Regex ExactLimit();

    [GeneratedRegex(@"^Cholesky requires a symmetric positive-definite matrix: A is (positive semidefinite but singular|negative definite|negative semidefinite|indefinite) \((n₊ = [0-9]+), (n₋ = [0-9]+), (n₀ = [0-9]+)\)\.", RegexOptions.CultureInvariant)]
    private static partial Regex NotPositiveDefinite();

    [GeneratedRegex(@"^The search for an order of the pivots stopped at its limit \(([0-9]+) pivot sets\)", RegexOptions.CultureInvariant)]
    private static partial Regex SearchStopped();

    /// <summary>
    /// The translation of a v0.8.0 Core message, or null. Core names other operations by their CLI codes (ldlt,
    /// quadratic-form); the window names them as its operation list does, in English too.
    /// </summary>
    private static string? OrthogonalMessage(string message, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string Named(string operation) => T($"“{text.Operation(operation)}”", $"「{text.Operation(operation)}」", $"「{text.Operation(operation)}」");
        if (SkippedColumns().Match(message) is { Success: true } skipped)
        {
            string columns = List(skipped.Groups[1].Value.Split(", "), text), rank = skipped.Groups[2].Value;
            return T(message, $"第 {columns} 行與前面的行相依，已略過；Q 有 {rank} 行。", $"第 {columns} 列は前の列に従属するため省きました。Q は {rank} 列です。");
        }
        if (ExactLimit().Match(message) is { Success: true } limit)
        {
            string n = limit.Groups[2].Value;
            var (zhName, jaName) = limit.Groups[1].Value switch
            {
                "QR" => (" QR 分解", "QR 分解"),
                "orthogonalization" => ("正交化", "直交化"),
                "Cholesky" => (" Cholesky 分解", "コレスキー分解"),
                "SVD" => ("奇異值分解", "特異値分解"),
                _ => ("正交對角化", "直交対角化")
            };
            return T(message, $"精確的{zhName}最多支援 {n} 列、{n} 行。", $"厳密な{jaName}は {n} 行 {n} 列までの行列に対応しています。");
        }
        if (NotPositiveDefinite().Match(message) is { Success: true } inertia)
        {
            string counts = List(new[] { inertia.Groups[2].Value, inertia.Groups[3].Value, inertia.Groups[4].Value }, text);
            string ldlt = Named("ldlt"), form = Named("quadratic-form");
            bool indefinite = inertia.Groups[1].Value == "indefinite";
            var (zhKind, jaKind) = inertia.Groups[1].Value switch
            {
                "positive semidefinite but singular" => ("半正定但奇異", "半正定値で特異"),
                "negative definite" => ("負定", "負定値"),
                "negative semidefinite" => ("半負定", "半負定値"),
                _ => ("不定", "不定値")
            };
            return T($"Cholesky requires a symmetric positive-definite matrix: A is {inertia.Groups[1].Value} ({counts}). " +
                     (indefinite ? $"{ldlt} factors it when symmetric swaps are enough; " : $"{ldlt} factors it as PᵀAP = LDLᵀ; ") + $"{form} gives its inertia.",
                $"Cholesky 分解需要對稱正定矩陣，但 A 為{zhKind}（{counts}）。" +
                    (indefinite ? $"若只用對稱對調就足夠，可以改用{ldlt}；" : $"可以改用{ldlt}（PᵀAP = LDLᵀ）；") + $"{form}會列出慣性指數。",
                $"コレスキー分解には対称正定値行列が必要ですが、A は{jaKind}です（{counts}）。" +
                    (indefinite ? $"対称な入れ替えだけで足りる場合は{ldlt}を使えます。" : $"{ldlt}（PᵀAP = LDLᵀ）を使えます。") + $"{form}では慣性指数を確認できます。");
        }
        if (SearchStopped().Match(message) is { Success: true } stopped)
        {
            string sets = stopped.Groups[1].Value, form = Named("quadratic-form");
            return T($"The search for an order of the pivots stopped at its limit ({sets} pivot sets) without deciding whether A has an LDLᵀ factorization with symmetric row and column swaps; it may still have one. {form} diagonalizes A by congruence (PᵀAP = D).",
                $"主元順序的搜尋已達上限（{sets} 組），無法判定 A 能否只用對稱的列與行對調做 LDLᵀ 分解，仍有可能做得到。可以改用{form}，以合同變換對角化（PᵀAP = D）。",
                $"ピボットの順序の探索が上限（{sets} 組）に達したため、行と列の対称な入れ替えだけで A を LDLᵀ 分解できるかどうか判定できませんでした。分解できる可能性は残っています。{form}では合同変換で対角化できます（PᵀAP = D）。");
        }
        // Compared by their beginnings: the rest only says which operation to use instead.
        if (message.StartsWith("LDLᵀ requires a symmetric matrix: A is not symmetric.", StringComparison.Ordinal))
            return T($"LDLᵀ requires a symmetric matrix: A is not symmetric. {Named("quadratic-form")} uses its symmetric part (A + Aᵀ)/2.",
                $"LDLᵀ 分解需要對稱矩陣，但 A 不對稱。{Named("quadratic-form")}會改用對稱部分 (A + Aᵀ)/2。",
                $"LDLᵀ 分解には対称行列が必要ですが、A は対称ではありません。{Named("quadratic-form")}では対称部分 (A + Aᵀ)/2 を使います。");
        if (message.StartsWith("A has no LDLᵀ factorization with symmetric row and column swaps", StringComparison.Ordinal))
            return T($"A has no LDLᵀ factorization with symmetric row and column swaps: in every order, elimination reaches a zero pivot with a nonzero entry below it. {Named("quadratic-form")} diagonalizes A by congruence (PᵀAP = D), adding rows where swaps are not enough.",
                $"只用對稱的列與行對調時，A 沒有 LDLᵀ 分解：不論順序為何，消去時都會遇到主元為 0 而下方有非零元素的情況。可以改用{Named("quadratic-form")}，以合同變換對角化（PᵀAP = D），對調不夠時會加上其他列。",
                $"行と列の対称な入れ替えだけでは、A は LDLᵀ 分解できません。どの順序でも、0 のピボットの下に 0 でない成分が現れます。{Named("quadratic-form")}では、入れ替えで足りないときに行を加え、合同変換で対角化します（PᵀAP = D）。");
        if (message.StartsWith("Orthogonal diagonalization requires a symmetric matrix: A is not symmetric.", StringComparison.Ordinal))
            return T($"Orthogonal diagonalization requires a symmetric matrix: A is not symmetric. {Named("eigen")} gives A = PDP⁻¹ when A is diagonalizable.",
                $"正交對角化需要對稱矩陣，但 A 不對稱。A 可對角化時，{Named("eigen")}會給出 A = PDP⁻¹。",
                $"直交対角化には対称行列が必要ですが、A は対称ではありません。A が対角化可能なら、{Named("eigen")}で A = PDP⁻¹ が得られます。");
        var (zh, ja) = message switch
        {
            "A has rank 0: there is no nonzero column to orthogonalize." =>
                ("A 的秩為 0，沒有非零的行可以正交化。", "A の階数は 0 で、直交化できる 0 でない列がありません。"),
            "Q has no exact form: normalizing some columns would need nested radicals or two radicals in one entry. V is shown instead: orthogonal columns, not normalized." =>
                ("Q 沒有精確表示：部分行正規化後會出現巢狀根式，或一個元素含兩個根式。改為列出 V：各行正交，但未正規化。",
                 "Q には厳密な表現がありません。一部の列を正規化すると、二重根号や、一つの成分に二つの根号が必要になります。代わりに V（直交する列、正規化なし）を示します。"),
            "Q has no exact form: some eigenvalues are roots of a factor of degree 3 or more and are shown only as decimal approximations. Floating-point mode gives Q and D." =>
                ("Q 沒有精確表示：部分特徵值是三次以上因式的根，只能以小數近似值表示。浮點數模式可以求得 Q 與 D。",
                 "Q には厳密な表現がありません。一部の固有値は 3 次以上の因数の根で、小数の近似値でのみ示します。浮動小数点モードでは Q と D が得られます。"),
            "Some σ² (the eigenvalues of AᵀA) are not rational, so U, Σ and Vᵀ have no exact form here; σ² is shown instead. Floating-point mode gives U, Σ and Vᵀ." =>
                ("部分 σ²（AᵀA 的特徵值）不是有理數，因此這裡不提供 U、Σ、Vᵀ 的精確表示，改為列出 σ²。浮點數模式可以求得 U、Σ、Vᵀ。",
                 "一部の σ²（AᵀA の固有値）が有理数ではないため、ここでは U、Σ、Vᵀ の厳密な表現を示さず、代わりに σ² を示します。浮動小数点モードでは U、Σ、Vᵀ が得られます。"),
            "Cholesky requires a symmetric positive-definite matrix: A is not symmetric." =>
                ("Cholesky 分解需要對稱正定矩陣，但 A 不對稱。", "コレスキー分解には対称正定値行列が必要ですが、A は対称ではありません。"),
            // Older messages that the new exact modes meet too (floating point showed them in English until v0.8.0).
            "Cholesky requires a symmetric positive-definite matrix." or "Matrix must be positive definite." =>   // the second is Math.NET's
                ("Cholesky 分解需要對稱正定矩陣。", "コレスキー分解には対称正定値行列が必要です。"),
            "A nonzero vector is required." => ("需要非零向量。", "ゼロでないベクトルが必要です。"),
            _ => ((string?)null, (string?)null)
        };
        return zh is null || ja is null ? null : T(message, zh, ja);
    }
}
