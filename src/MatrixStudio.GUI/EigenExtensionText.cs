using System.Globalization;
using System.Text.RegularExpressions;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>
/// The v0.7.0 operations in the GUI (quadratic-form, min-poly, jordan, power-formula, matrix-exp): when they can run,
/// the formulas of Aᵏ and eᴬ with Unicode indices, the eigenvalue table of jordan, the standard form of a quadratic
/// form, and their output names, step explanations and messages in three languages.
/// </summary>
internal static partial class OperationText
{
    /// <summary>The operations only v0.7.0 knows, in either mode: their workspaces are saved as version 5 (decision D15).</summary>
    public static readonly string[] EigenExtensions = ["quadratic-form", "min-poly", "jordan", "power-formula", "matrix-exp"];

    public static bool NeedsV070(string operation) => EigenExtensions.Contains(operation);

    /// <summary>Why an operation cannot run in a mode, or null (decision D12 for the operations of exact mode only).</summary>
    public static string? ModeProblem(string operation, ArithmeticMode mode, LocalText text) => mode switch
    {
        ArithmeticMode.Exact when !MatrixEngine.SupportsExact(operation) =>
            text.Get("This operation requires floating-point mode.", "此運算須使用浮點數模式。", "この演算には浮動小数点モードが必要です。"),
        ArithmeticMode.Float when !MatrixEngine.SupportsFloat(operation) => Message("This operation requires exact mode.", text),
        _ => null
    };

    /// <summary>The 32 × 32 limits of min-poly, jordan, power-formula and exact matrix-exp, with Core's messages; or null.</summary>
    private static string? ExtensionSizeProblem(string operation, ArithmeticMode mode, int rows, LocalText text) =>
        rows <= 32 ? null : operation switch
        {
            "min-poly" => Message("The minimal polynomial supports at most 32 × 32 matrices.", text),
            "jordan" => Message("The Jordan form supports at most 32 × 32 matrices.", text),
            "power-formula" => Message("The formula of a matrix power supports at most 32 × 32 matrices.", text),
            "matrix-exp" when mode == ArithmeticMode.Exact => Message("The exact matrix exponential supports at most 32 × 32 matrices.", text),
            _ => null
        };

    /// <summary>The hint under the operation, or null.</summary>
    public static string? Hint(string operation, LocalText text) => operation switch
    {
        "jordan" => text.Get("A = PJP⁻¹, with J in upper Jordan blocks.", "A = PJP⁻¹，J 為上 Jordan 區塊。", "A = PJP⁻¹、J は上ジョルダン細胞からなります。"),
        "quadratic-form" => text.Get("q(x) = xᵀAx; (A + Aᵀ)/2 is used when A is not symmetric.", "q(x) = xᵀAx；非對稱時取 (A + Aᵀ)/2。",
            "q(x) = xᵀAx。A が対称でないときは (A + Aᵀ)/2 を使います。"),
        "power-formula" => text.Get("k is a whole number ≥ 0; with the eigenvalue 0 in a block larger than 1, k ≥ block size − 1.",
            "k 為非負整數；有 0 特徵值且區塊大於 1 時，k ≥ 區塊大小 − 1。",
            "k は 0 以上の整数。固有値 0 のジョルダン細胞が 1 より大きいときは k ≥ 細胞の大きさ − 1。"),
        _ => null
    };

    // ---- Exports ----

    /// <summary>
    /// The file types an output can be saved as. A formula (Aᵏ, eᴬ) is text: not CSV or TSV, which hold numbers.
    /// </summary>
    public static string[] ExportFormats(ResultMatrix item, Preferences preferences) =>
        MatrixFiles.IsFormulaOutput(item)
            ? [.. preferences.ExportFormats().Where(format => ExportProblem(item, format) is null)]
            : preferences.ExportFormats();

    /// <summary>Why an output cannot be saved in a format (a typed file name may ask for one that is not offered), or null.</summary>
    public static string? ExportProblem(ResultMatrix item, string format) =>
        MatrixFiles.IsFormulaOutput(item) && format is "csv" or "tsv" ? FormulaExport : null;

    private const string FormulaExport = "A formula cannot be saved as CSV or TSV. Use JSON, TXT or TEX.";

    /// <summary>The note under a formula.</summary>
    private static string FormulaNote(LocalText text) => text.Get(
        "A formula cannot be used as A or B, or exported as CSV or TSV.",
        "公式不能送回 A／B，也不能匯出為 CSV 或 TSV。",
        "式は A・B に設定できず、CSV・TSV にもエクスポートできません。");

    // ---- Formulas ----

    /// <summary>"Aᵏ" or "eᴬ".</summary>
    public static string FunctionName(string name) => name == "A^k" ? "Aᵏ" : "eᴬ";

    /// <summary>
    /// The formula of A^k or e^A from its terms, as ExactFormat.MatrixFunction describes them, with Unicode indices:
    /// "3ᵏG₁ + C(k,1)·3ᵏ⁻¹N₁ + (√2)ᵏG₂", "e²(G₁ + N₁ + N₁²/2!) + G₂". Unicode has no superscript slash or root, so
    /// other exponents of e keep the caret: "e^(1/2)·G₁". Spaces are where the text may wrap.
    /// </summary>
    public static string Formula(string name, string[] terms, bool repeating)
    {
        string Shown(string cell) => repeating ? ExactFormat.ToRepeating(cell, ExactFormat.DefaultMaxDigits) : cell;
        static string Grouped(string cell) => cell.All(char.IsAsciiDigit) ? cell : $"({cell})";
        static string Indexed(string letter, string index) => letter + Subscript(int.Parse(index, CultureInfo.InvariantCulture));
        static string Nilpotent(string index, int j) => Indexed("N", index) + (j == 1 ? "" : Power(j));
        // e^a before a factor: "" for a = 0.
        string Exponential(string a, bool parenthesis) => a switch
        {
            "0" => "",
            "1" => "e",
            _ when int.TryParse(a, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, out int whole) =>
                "e" + (whole < 0 ? "⁻" + Power(-whole) : Power(whole)),
            _ => $"e^{Grouped(Shown(a))}" + (parenthesis ? "" : "·")
        };
        string Term(string term)
        {
            switch (term.Split(' '))
            {
                case [var i, var value, var size] when name == "A^k":
                    string b = Grouped(Shown(value));
                    return string.Join(" + ", Enumerable.Range(0, int.Parse(size, CultureInfo.InvariantCulture)).Select(j =>
                        j == 0 ? $"{b}ᵏ{Indexed("G", i)}" : $"C(k,{j})·{b}ᵏ⁻{Power(j)}{Nilpotent(i, j)}"));
                case [var i, var value, var size]:
                    int count = int.Parse(size, CultureInfo.InvariantCulture);
                    string sum = string.Join(" + ", Enumerable.Range(0, count).Select(j =>
                        j == 0 ? Indexed("G", i) : j == 1 ? Nilpotent(i, 1) : $"{Nilpotent(i, j)}/{j}!"));
                    return value == "0" ? sum : count == 1 ? Exponential(value, false) + sum : $"{Exponential(value, true)}({sum})";
                case [var i, var real, var imaginary, var root]:
                    string angle = Shown(imaginary);
                    string pair = $"cos({angle}) {Indexed("X", i)} − {(root == "1" ? "" : root + " ")}sin({angle}) {Indexed("Y", i)}";
                    return real == "0" ? pair : $"{Exponential(real, true)}({pair})";
                default:
                    throw new ArgumentException("Unknown term.", nameof(terms));
            }
        }
        return string.Join(" + ", terms.Select(Term));
    }

    /// <summary>The standard form of a quadratic form from the cells of D: "2y₁² + (3/2)y₂²".</summary>
    public static string StandardForm(ResultMatrix d, bool repeating) => "q = " + ExactFormat.StandardForm(
        [.. d.Cells.Select(row => repeating ? ExactFormat.ToRepeating(row[0], ExactFormat.DefaultMaxDigits) : row[0])], true);

    /// <summary>The output D of quadratic-form, the only result with an inertia, or null (floating point has none).</summary>
    public static ResultMatrix? StandardFormSource(CalculationResult result) =>
        result.Outputs.Any(output => output.Name == "inertia") ? result.Outputs.FirstOrDefault(output => output.Name == "D") : null;

    // ---- The eigenvalue table of jordan ----

    /// <summary>The outputs of jordan that make up its eigenvalue table, in the order of the columns.</summary>
    public static ResultMatrix[] EigenvalueColumns(CalculationResult result) =>
        [.. new[] { "λ", "alg", "geo", "blocks" }.Select(name => result.Outputs.FirstOrDefault(output => output.Name == name)).OfType<ResultMatrix>()];

    /// <summary>
    /// The rows of the table in Core's order (exact values first, then λ≈): λ, the multiplicities and the block sizes
    /// "3, 1" without the zeros that fill up the output blocks. shown: the display texts rather than the full cells.
    /// </summary>
    public static string[][] EigenvalueRows(CalculationResult result, bool shown)
    {
        var columns = EigenvalueColumns(result).Select(output => (output.Name, Cells: shown ? output.Display : output.Cells)).ToArray();
        return [.. Enumerable.Range(0, columns.Length == 0 ? 0 : columns[0].Cells.Length).Select(row =>
            columns.Select(column => column.Name == "blocks"
                ? string.Join(", ", column.Cells[row].Where(size => size != "0"))
                : column.Cells[row][0]).ToArray())];
    }

    public static string EigenvalueHeader(string column, LocalText text) => column switch
    {
        "λ" => text.Get("Eigenvalue λ", "特徵值 λ", "固有値 λ"),
        "alg" => text.Get("Algebraic multiplicity", "代數重數", "代数的重複度"),
        "geo" => text.Get("Geometric multiplicity", "幾何重數", "幾何的重複度"),
        _ => text.Get("Jordan blocks", "Jordan 區塊", "ジョルダン細胞")
    };

    // ---- Output names ----

    /// <summary>
    /// What an output belongs to, for its title: the λ of Eₖ, Gₖ and Nₖ ("3"), both of a complex pair for Xₖ and Yₖ
    /// ("λ₁ = 1+2i, λ₂ = 1−2i"); null for other outputs.
    /// </summary>
    public static string? EigenvalueOf(CalculationResult result, string name, LocalText text)
    {
        if (name.Length < 2 || name[0] is not ('E' or 'G' or 'N' or 'X' or 'Y') ||
            !int.TryParse(name.AsSpan(1), NumberStyles.None, CultureInfo.InvariantCulture, out int k)) return null;
        var values = result.Outputs.FirstOrDefault(output => output.Name == "λ")?.Cells;
        if (values is null || k < 1 || k > values.Length) return null;
        string value = values[k - 1][0];
        if (name[0] == 'E') return value;   // the titles of eigen stay as in v0.6.0
        if (name[0] is 'G' or 'N') return Minus(value);
        // The conjugate of a ± bi: the first of a pair has b > 0, so its imaginary part follows the last "+" or starts the text.
        int plus = value.LastIndexOf('+');
        string conjugate = plus < 0 ? "-" + value : value[..plus] + "-" + value[(plus + 1)..];
        int other = Array.FindIndex(values, row => row[0] == conjugate) + 1;
        string first = $"λ{Subscript(k)} = {Minus(value)}";
        return other == 0 ? first : List(new[] { first, $"λ{Subscript(other)} = {Minus(conjugate)}" }, text);
    }

    /// <summary>A cell inside a title or an explanation, with minus signs instead of hyphens: "1−2i".</summary>
    private static string Minus(string? cell) => (cell ?? "").Replace('-', '−');

    /// <summary>The title of an output: the formula and the matrix of eᴬ share a name; otherwise as OutputName.</summary>
    public static string OutputTitle(ResultMatrix item, string? operation, LocalText text, string? lambda = null,
        ArithmeticMode mode = ArithmeticMode.Float) =>
        MatrixFiles.IsFormulaOutput(item)
            ? text.Get($"Formula of {FunctionName(item.Name)}", $"{FunctionName(item.Name)} 的公式", $"{FunctionName(item.Name)} の式")
            : OutputName(item.Name, operation, text, lambda, mode);

    private static string? ExtensionName(string name, string? operation, string? lambda, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        if (operation is "power-formula" or "matrix-exp" && name.Length >= 2 && name[0] is 'G' or 'N' or 'X' or 'Y' && name.Skip(1).All(char.IsAsciiDigit))
        {
            string symbol = name[0] + Subscript(int.Parse(name.AsSpan(1), NumberStyles.None, CultureInfo.InvariantCulture));
            if (lambda is null) return symbol;
            string of = lambda.StartsWith('λ') ? lambda : $"λ = {lambda}";
            return T($"{symbol} ({of})", $"{symbol}（{of}）", $"{symbol}（{of}）");
        }
        return name switch
        {
            "e^A" => T("Matrix exponential eᴬ", "矩陣指數 eᴬ", "行列指数関数 eᴬ"),   // the matrix; formulas: OutputTitle
            "m(λ)" => T("Minimal polynomial m(λ)", "最小多項式 m(λ)", "最小多項式 m(λ)"),
            "blocks" => T("Jordan block sizes", "Jordan 區塊大小", "ジョルダン細胞の大きさ"),
            "J" => T("Jordan form J", "Jordan 標準型 J", "ジョルダン標準形 J"),
            "inertia" => T("Inertia (n₊, n₋, n₀)", "慣性指數 (n₊, n₋, n₀)", "慣性指数 (n₊, n₋, n₀)"),
            "signature" => T("Signature n₊ − n₋", "符號差 n₊ − n₋", "符号数 n₊ − n₋"),
            "Δ" => T("Leading principal minors Δ₁, …, Δₙ", "順序主子式 Δ₁, …, Δₙ", "首座小行列式 Δ₁, …, Δₙ"),
            "P" when operation == "jordan" => T("P (Jordan chains as columns)", "P（Jordan 鏈為各行）", "P（ジョルダン鎖が各列）"),
            "P" when operation == "quadratic-form" => T("P (x = Py)", "P（x = Py）", "P（x = Py）"),
            "D" when operation == "quadratic-form" => T("D (coefficients of the standard form)", "D（標準型的係數）", "D（標準形の係数）"),
            _ => null
        };
    }

    private static string? ExtensionStatus(string status, LocalText text) => status switch
    {
        "positive-definite" => text.Get("Positive definite", "正定", "正定値"),
        "positive-semidefinite" => text.Get("Positive semidefinite", "半正定", "半正定値"),
        "negative-definite" => text.Get("Negative definite", "負定", "負定値"),
        "negative-semidefinite" => text.Get("Negative semidefinite", "半負定", "半負定値"),
        "indefinite" => text.Get("Indefinite", "不定", "不定値"),
        "zero" => text.Get("Zero matrix: q(x) = 0 for every x", "零矩陣：q(x) 恆為 0", "零行列：q(x) は常に 0"),
        _ => null
    };

    // ---- Steps ----

    /// <summary>What each row of a step's table is (the rank sequences of min-poly and jordan), or null for a matrix.</summary>
    public static string[]? RowLabels(CalculationStep step, LocalText text)
    {
        if (MatrixFiles.RowKinds(step) is not { } kinds) return null;
        string i = Subscript(step.FreeIndex);
        string power = step.Kind == StepKind.MinimalExponent ? $"f{i}(A)ᵏ" : step.Reading == "ranks" ? $"N{i}ᵏ" : $"q{i}(A)ᵏ";
        return [.. kinds.Select(kind => kind switch
        {
            "k" => "k",
            "rank" => text.Get($"Rank of {power}", $"{power} 的秩", $"{power} の階数"),
            "at-least" => text.Get("Blocks of size ≥ k", "大小 ≥ k 的區塊數", "大きさ ≥ k の細胞の数"),
            _ => text.Get("Blocks of size = k", "大小 = k 的區塊數", "大きさ = k の細胞の数")
        })];
    }

    /// <summary>A product of factors from their coefficients and exponents in turn: "(λ − 2)²(λ² + 1)".</summary>
    private static string Product(string[]? factors) => ExactFormat.Factored(factors ?? [], true, false);

    private static string MinimalExponent(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string f = "f" + Subscript(step.FreeIndex);
        switch (step.Reading)
        {
            case "factor":
            {
                string q = Polynomial(step.Minor);
                string value = q == "λ" ? $"{f}(A) = A" : MatrixFiles.ShowsSnapshot(step) ? T($"below: {f}(A)", $"下方為 {f}(A)", $"下は {f}(A)") : "";
                string tail = value.Length == 0 ? "" : T("; ", "；", "；") + value;
                return T($"{f}(λ) = {q} divides p(λ) {step.Count} times{tail}", $"{f}(λ) = {q} 在 p(λ) 中出現 {step.Count} 次{tail}",
                    $"{f}(λ) = {q} は p(λ) に {step.Count} 回現れる{tail}");
            }
            case "ranks" when step.Terminal is [var n, var multiplicity, var degree]:
            {
                string target = $"{n} − {multiplicity}·{degree} = {step.Value}";
                string conclusion = step.Depth == 1
                    ? T("the null space stops growing there", "零空間從這裡起不再變大", "零空間はそこで大きくならなくなる")
                    : T($"the exponent of {f} in m(λ) is {step.Count}", $"{f} 在 m(λ) 中的指數為 {step.Count}", $"m(λ) での {f} の指数は {step.Count}");
                return T($"Rows: k and the rank of {f}(A)ᵏ. The rank {target} is reached at k = {step.Count}; {conclusion}",
                    $"兩列依序為 k 與 {f}(A)ᵏ 的秩。k = {step.Count} 時秩降到 {target}；{conclusion}",
                    $"各行は k と {f}(A)ᵏ の階数。k = {step.Count} で階数が {target} になる；{conclusion}");
            }
            case "krylov":
                return T($"{f} may factor further: the vectors of that null space, of dimension {step.Count}, have minimal polynomials whose least common multiple is {Product(step.Terminal)}",
                    $"{f} 可能還能分解：該零空間（維度 {step.Count}）中各向量的最小多項式，最小公倍式為 {Product(step.Terminal)}",
                    $"{f} はさらに因数分解できる可能性がある：その零空間（次元 {step.Count}）のベクトルの最小多項式の最小公倍式は {Product(step.Terminal)}");
            case "minimal":
            {
                string product = step.Terminal is [_, "1"] ? "" : $" = {Product(step.Terminal)}";
                string formula = $"{product} = {Polynomial(step.Value)}";
                return step.Count == 1
                    ? T($"No factor of p(λ) is repeated, so m(λ) = p(λ){formula}; check: m(A) = 0",
                        $"p(λ) 沒有重複的因式，所以 m(λ) = p(λ){formula}；驗算：m(A) = 0",
                        $"p(λ) に重複する因数はないので m(λ) = p(λ){formula}；検算：m(A) = 0")
                    : T($"m(λ){formula}; check: m(A) = 0", $"m(λ){formula}；驗算：m(A) = 0", $"m(λ){formula}；検算：m(A) = 0");
            }
            default:
                return step.Description;
        }
    }

    private static string JordanRanks(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string i = Subscript(step.FreeIndex);
        string sizes = Numbers(step.Pivots, text);
        string lambda = Minus(step.Value);
        switch (step.Reading)
        {
            case "shift":
            {
                string definition = $"N{i} = A − λ{i}I" + (step.Depth == 1 ? " = A" : "");
                return T($"λ{i} = {lambda}, algebraic multiplicity {step.Count}: {definition}", $"λ{i} = {lambda}，代數重數 {step.Count}：{definition}",
                    $"λ{i} = {lambda}、代数的重複度 {step.Count}：{definition}");
            }
            case "ranks" when step.Terminal is [var n, var multiplicity]:
            {
                string target = $"{n} − {multiplicity} = {step.Value}";
                return T($"Rows: k, the rank of N{i}ᵏ, the number of blocks of size ≥ k, the number of size k. The rank {target} is reached at k = {step.Count}; block sizes {sizes}",
                    $"四列依序為 k、N{i}ᵏ 的秩、大小 ≥ k 的區塊數、大小 = k 的區塊數。k = {step.Count} 時秩降到 {target}；區塊大小為 {sizes}",
                    $"各行は k、N{i}ᵏ の階数、大きさ ≥ k の細胞の数、大きさ = k の細胞の数。k = {step.Count} で階数が {target} になる；細胞の大きさは {sizes}");
            }
            case "conjugate":
            {
                string j = Subscript(step.Count);
                string place = Columns(step.Column, step.Depth, text);
                return T($"λ{i} = {lambda} is the conjugate of λ{j}: the same block sizes {sizes} and the conjugate chains, {place} of P",
                    $"λ{i} = {lambda} 是 λ{j} 的共軛：區塊大小同為 {sizes}，鏈取共軛，放在 P 的{place}",
                    $"λ{i} = {lambda} は λ{j} の共役：細胞の大きさは同じく {sizes}、鎖は共役をとり P の{place}に置く");
            }
            case "factor":
            {
                string q = $"q{i}(λ) = {Polynomial(step.Minor)}";
                if (step.Count == 1)
                    return T($"{q} divides p(λ) once, so each of its roots has one block, of size 1",
                        $"{q} 在 p(λ) 中只出現一次，所以每個根各有一個 1 × 1 區塊", $"{q} は p(λ) に 1 回だけ現れるので、各根は 1 × 1 の細胞を 1 個もつ");
                string below = MatrixFiles.ShowsSnapshot(step) ? T($"; below: q{i}(A)", $"；下方為 q{i}(A)", $"；下は q{i}(A)") : "";
                return T($"{q} divides p(λ) {step.Count} times{below}", $"{q} 在 p(λ) 中出現 {step.Count} 次{below}", $"{q} は p(λ) に {step.Count} 回現れる{below}");
            }
            case "factor-ranks" when step.Terminal is [var n, var multiplicity, var degree]:
            {
                string target = $"{n} − {multiplicity}·{degree} = {step.Value}";
                return step.Depth == 1
                    ? T($"Rows: k and the rank of q{i}(A)ᵏ. The rank {target} is reached at k = {step.Count}; q{i} may factor further, so its roots can have different blocks",
                        $"兩列依序為 k 與 q{i}(A)ᵏ 的秩。k = {step.Count} 時秩降到 {target}；q{i} 可能還能分解，各根的區塊可能不同",
                        $"各行は k と q{i}(A)ᵏ の階数。k = {step.Count} で階数が {target} になる；q{i} はさらに因数分解できる可能性があり、根ごとに細胞が異なることがある")
                    : T($"Rows: k, the rank of q{i}(A)ᵏ, the number of blocks of size ≥ k, the number of size k (for each root). The rank {target} is reached at k = {step.Count}; block sizes {sizes} for each root",
                        $"四列依序為 k、q{i}(A)ᵏ 的秩、大小 ≥ k 的區塊數、大小 = k 的區塊數（以每個根計）。k = {step.Count} 時秩降到 {target}；每個根的區塊大小為 {sizes}",
                        $"各行は k、q{i}(A)ᵏ の階数、大きさ ≥ k の細胞の数、大きさ = k の細胞の数（根ごと）。k = {step.Count} で階数が {target} になる；各根の細胞の大きさは {sizes}");
            }
            default:
                return step.Description;
        }
    }

    /// <summary>"column 3", "columns 1 to 3"; in Chinese and Japanese without the space before it.</summary>
    private static string Columns(int first, int last, LocalText text) => first == last
        ? text.Get($"column {first}", $"第 {first} 行", $"第 {first} 列")
        : text.Get($"columns {first} to {last}", $"第 {first}～{last} 行", $"第 {first}～{last} 列");

    private static string JordanChain(CalculationStep step, LocalText text)
    {
        if (step.Reading != "chain") return step.Description;
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        int length = step.Count;
        string i = Subscript(step.FreeIndex), n = "N" + i;
        string Vector(int k) => k == 0 ? "v" : k == 1 ? n + "v" : n + Power(k) + "v";
        string conditions = length == 1 ? $"{Vector(1)} = 0" : List(new[] { $"{Vector(length)} = 0", $"{Vector(length - 1)} ≠ 0" }, text);
        // In the order of the columns of P: from N^(length − 1)·v to v.
        string vectors = List(length <= 4 ? Enumerable.Range(0, length).Reverse().Select(Vector) : new[] { Vector(length - 1), "…", Vector(1), Vector(0) }, text);
        string place = Columns(step.Column, step.Column + length - 1, text);
        string factor = step.Factor is null ? "" : T($" (the chain times {step.Factor} for integer entries)", $"（整條鏈乘以 {step.Factor}，化為整數）",
            $"（鎖全体を {step.Factor} 倍して整数にする）");
        return T($"Chain {step.Row} of λ{i}, length {length}: {conditions}; {vectors}: {place} of P{factor}",
            $"λ{i} 的第 {step.Row} 條鏈，長度 {length}：{conditions}；{vectors} 放在 P 的{place}{factor}",
            $"λ{i} の第 {step.Row} の鎖、長さ {length}：{conditions}；{vectors} を P の{place}に置く{factor}");
    }

    private static string Congruence(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        bool symmetrized = step.Count == 1;
        switch (step.Reading)
        {
            case "minors" when step.Terminal is { } minors:
            {
                string list = List(minors.Select((value, k) => $"Δ{Subscript(k + 1)} = {value}"), text);
                string verdict = step.Value switch
                {
                    "positive-definite" => T("all positive, so positive definite (Sylvester)", "全部為正，因此正定（Sylvester 判準）", "すべて正なので正定値（シルベスターの判定法）"),
                    "negative-definite" => T("alternating signs from −, so negative definite (Sylvester)", "由負開始正負交錯，因此負定（Sylvester 判準）",
                        "負から始まり符号が交互なので負定値（シルベスターの判定法）"),
                    _ => T("neither positive nor negative definite; the congruence decides", "不是正定也不是負定，由合同對角化判定", "正定値でも負定値でもないため、合同対角化で判定する")
                };
                string head = symmetrized ? T("S = (A + Aᵀ)/2, leading principal minors", "S = (A + Aᵀ)/2，順序主子式", "S = (A + Aᵀ)/2、首座小行列式")
                    : T("Leading principal minors", "順序主子式", "首座小行列式");
                return T($"{head}: {list}; {verdict}", $"{head}：{list}；{verdict}", $"{head}：{list}；{verdict}");
            }
            // "R2 ← R2 − (1/2) × R1, C2 ← C2 − (1/2) × C1": the same in every language.
            case "swap" or "add" or "eliminate":
                return step.Description;
            case "standard-form" when step.Terminal is { } rows && step.Element is { } element:
            {
                // ExactFormat writes squares y₁²; the linear forms in x and the squares z of the normal form differ only in that.
                static string Squares(string[] cells) => ExactFormat.StandardForm(cells, true);
                var d = element.Split(' ');
                string forms = List(rows.Select((row, k) => $"y{Subscript(k + 1)} = {Squares(row.Split(' ')).Replace("²", "").Replace('y', 'x')}"), text);
                string[] signs = [.. d.Where(c => c != "0" && !c.StartsWith('-')).Select(_ => "1"), .. d.Where(c => c.StartsWith('-')).Select(_ => "-1")];
                string normal = Squares(signs).Replace('y', 'z');
                string product = $"Pᵀ{(symmetrized ? "S" : "A")}P = D";
                return T($"Completing the square, x = Py with P of the result: {product}, q = {Squares(d)}; {forms}; normal form {normal}",
                    $"配方，x = Py（P 見結果）：{product}，q = {Squares(d)}；{forms}；規範型 {normal}",
                    $"平方完成、x = Py（P は結果を参照）：{product}、q = {Squares(d)}；{forms}；シルベスター標準形 {normal}");
            }
            default:
                return step.Description;
        }
    }

    private static string SpectralTerm(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string i = Subscript(step.FreeIndex), j = Subscript(step.Count), lambda = Minus(step.Value);
        // zero + one + one²/2! + …, the middle of a long sum left out.
        static string Series(string zero, string one, int size)
        {
            string Term(int k) => k == 0 ? zero : k == 1 ? one : $"{one}{Power(k)}/{k}!";
            return string.Join(" + ", size <= 4 ? Enumerable.Range(0, size).Select(Term) : new[] { Term(0), Term(1), "…", Term(size - 1) });
        }
        switch (step.Reading)
        {
            case "projection":
            {
                string shifted = step.Depth == 1 ? $"A − λ{i}I" : $"(A − λ{i}I){Power(step.Depth)}";
                string formula = $"G{i} = V(WᵀV)⁻¹Wᵀ";
                return T($"λ{i} = {lambda}, algebraic multiplicity {step.Count}, largest block {step.Depth}: {formula}, with V and W bases of the null spaces of {shifted} and its transpose",
                    $"λ{i} = {lambda}，代數重數 {step.Count}，最大區塊 {step.Depth}：{formula}，V、W 分別是 {shifted} 與其轉置的零空間基底",
                    $"λ{i} = {lambda}、代数的重複度 {step.Count}、最大の細胞 {step.Depth}：{formula}、V と W は {shifted} とその転置の零空間の基底");
            }
            case "nilpotent":
                return List(new[] { $"N{i} = (A − λ{i}I)G{i}", $"N{i}{Power(step.Count)} = 0" }, text);
            case "conjugate":
                return T($"λ{i} = {lambda} is the conjugate of λ{j}: G{i} is the conjugate of G{j}", $"λ{i} = {lambda} 是 λ{j} 的共軛：G{i} 是 G{j} 的共軛",
                    $"λ{i} = {lambda} は λ{j} の共役：G{i} は G{j} の共役");
            case "conjugate-nilpotent":
                return T($"N{i} is the conjugate of N{j}", $"N{i} 是 N{j} 的共軛", $"N{i} は N{j} の共役");
            case "real" when step.Terminal is [var term] && term.Split(' ') is [_, _, _, var root]:
            {
                string formula = $"{Series("G" + i, "N" + i, step.Depth)} = (X{i} + i{(root == "1" ? "" : root + " ")}Y{i})/2";
                return T($"λ{i} and λ{j} together in real numbers: {formula}; below: X{i}", $"λ{i} 與 λ{j} 合併成實數形式：{formula}；下方為 X{i}",
                    $"λ{i} と λ{j} を実数の形にまとめる：{formula}；下は X{i}");
            }
            case "imaginary" when step.Terminal is [_]:
            {
                string formula = Formula("e^A", step.Terminal, false);
                return T($"Y{i}; the two terms add up to {formula}", $"Y{i}；兩項相加為 {formula}", $"Y{i}；二つの項の和は {formula}");
            }
            case "check":
                return T("Check: ΣGᵢ = I, Σ(λᵢGᵢ + Nᵢ) = A", "驗算：ΣGᵢ = I，Σ(λᵢGᵢ + Nᵢ) = A", "検算：ΣGᵢ = I、Σ(λᵢGᵢ + Nᵢ) = A");
            case "formula" when step.Terminal is { } terms && step.Element is { } name:
                return $"{FunctionName(name)} = {Formula(name, terms, false)}";
            case "power":
                return "A" + Power(step.Count);
            case "series":
            {
                string zero = $"A{Power(step.Count)} = 0", sum = $"eᴬ = {Series("I", "A", step.Count)}";
                return T($"{zero}, so {sum}", $"{zero}，所以 {sum}", $"{zero} なので {sum}");
            }
            default:
                return step.Description;
        }
    }

    // ---- Messages ----

    [GeneratedRegex(@"^The formula holds for k ≥ ([0-9]+), with 0\^0 = 1\.$", RegexOptions.CultureInvariant)]
    private static partial Regex FormulaHolds();

    private static string? ExtensionMessage(string message, LocalText text)
    {
        if (FormulaHolds().Match(message) is { Success: true } holds)
        {
            string k = holds.Groups[1].Value;
            return text.Get($"The formula holds for k ≥ {k}, with 0⁰ = 1.", $"公式適用於 k ≥ {k}，並約定 0⁰ = 1。", $"この式は k ≥ {k} で成り立ちます（0⁰ = 1 とします）。");
        }
        if (message == "The formula uses 0^0 = 1.")
            return text.Get("The formula uses 0⁰ = 1.", "公式約定 0⁰ = 1。", "この式では 0⁰ = 1 とします。");
        var (zh, ja) = message switch
        {
            "This operation requires exact mode." => ("此運算須使用精確分數模式。", "この演算には厳密な分数モードが必要です。"),
            "The minimal polynomial supports at most 32 × 32 matrices." =>
                ("最小多項式最多支援 32 × 32 的矩陣。", "最小多項式は 32 × 32 までの行列に対応しています。"),
            "The Jordan form supports at most 32 × 32 matrices." =>
                ("Jordan 標準型最多支援 32 × 32 的矩陣。", "ジョルダン標準形は 32 × 32 までの行列に対応しています。"),
            "The formula of a matrix power supports at most 32 × 32 matrices." =>
                ("Aᵏ 一般式最多支援 32 × 32 的矩陣。", "Aᵏ の一般式は 32 × 32 までの行列に対応しています。"),
            "The exact matrix exponential supports at most 32 × 32 matrices." =>
                ("精確的矩陣指數最多支援 32 × 32 的矩陣。", "厳密な行列指数関数は 32 × 32 までの行列に対応しています。"),
            "P is not shown: some eigenvalues have no exact form." =>
                ("部分特徵值沒有精確表示，因此不輸出 P。", "一部の固有値に厳密な表現がないため、P は出力しません。"),
            "J and the block sizes are not shown: p(λ) has a repeated factor of degree 4 or more that may factor further." =>
                ("p(λ) 有四次以上的重複因式，可能還能分解，因此不輸出 J 與區塊大小。",
                 "p(λ) に、さらに因数分解できる可能性のある 4 次以上の重複因数があるため、J と細胞の大きさは出力しません。"),
            "A is not symmetric; the quadratic form uses (A + Aᵀ)/2." =>
                ("A 不是對稱矩陣，二次型改用 (A + Aᵀ)/2。", "A は対称行列ではないため、二次形式には (A + Aᵀ)/2 を使います。"),
            "Some eigenvalues are close to the tolerance; whether they count as zero, and so the result, depends on it." =>
                ("部分特徵值接近容差，是否視為 0 取決於容差，判定結果也會隨之改變。",
                 "一部の固有値が許容誤差に近く、0 とみなすかどうか、つまり判定結果が許容誤差に左右されます。"),
            "A formula for the matrix power needs eigenvalues with an exact form, but some are roots of a factor of degree 3 or more. Use power with a fixed exponent." =>
                ("Aᵏ 一般式需要所有特徵值都有精確表示，但部分特徵值是三次以上因式的根。請改用指定指數的「整數次方」。",
                 "Aᵏ の一般式にはすべての固有値の厳密な表現が必要ですが、一部は 3 次以上の因数の根です。指数を指定する「整数乗」を使ってください。"),
            "The exact matrix exponential needs eigenvalues with an exact form, but some are roots of a factor of degree 3 or more. Use floating-point mode." =>
                ("精確的矩陣指數需要所有特徵值都有精確表示，但部分特徵值是三次以上因式的根。請改用浮點數模式。",
                 "厳密な行列指数関数にはすべての固有値の厳密な表現が必要ですが、一部は 3 次以上の因数の根です。浮動小数点モードを使ってください。"),
            // Thrown by older operations too; e^A reaches it with entries of a few hundred.
            "Arithmetic produced an out-of-range result." => ("運算結果超出可表示的範圍。", "計算結果が表現できる範囲を超えました。"),
            FormulaExport => ("公式不能存成 CSV 或 TSV，請改用 JSON、TXT 或 TEX。", "式は CSV・TSV では保存できません。JSON、TXT、TEX を使ってください。"),
            _ => ((string?)null, (string?)null)
        };
        return zh is null || ja is null ? null : text.Get(message, zh, ja);
    }
}
