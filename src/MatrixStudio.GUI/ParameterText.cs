using System.Globalization;
using System.Text.RegularExpressions;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>
/// Results with one parameter in the GUI (v0.9.0): the parameter found in the inputs, when a case applies and what holds
/// then, the steps of the results by cases, and their messages in three languages.
/// </summary>
internal static partial class OperationText
{
    // ---- Inputs ----

    /// <summary>
    /// The parameter of one exact cell, or null. Only a cell with a letter is read, so a large numeric matrix costs next
    /// to nothing.
    /// </summary>
    private static string? ParameterOf(string? cell) =>
        cell is not null && cell.Any(char.IsLetter) && MatrixExpression.Interpret(cell, ArithmeticMode.Exact) is { IsValid: true, Parameter: { } name } ? name : null;

    /// <summary>The parameters in some cells and the scalar (null: not used), each once.</summary>
    private static string[] ParametersIn(IEnumerable<string[]> cells, string? scalar) =>
        [.. cells.SelectMany(row => row).Append(scalar).Select(ParameterOf).OfType<string>().Distinct()];

    /// <summary>The first parameter in some cells, or null: the pages that draw numbers refuse it.</summary>
    public static string? FirstParameter(string[][] cells) => cells.SelectMany(row => row).Select(ParameterOf).FirstOrDefault(name => name is not null);

    /// <summary>Whether a workspace needs v0.9.0: a parameter in A, B or the scalar (in either mode), or substitute (decision D13).</summary>
    public static bool NeedsV090(string operation, string[][] a, string[][] b, string? scalar) =>
        operation == "substitute" || ParametersIn(a.Concat(b), scalar).Length > 0;

    /// <summary>
    /// The line about the parameter under the operation, and whether it stops the calculation: an operation that takes
    /// none, two different ones, or a matrix beyond the limits of results with a parameter. Null without a parameter, and
    /// in floating point, where the cells themselves are marked.
    /// </summary>
    public static (string Text, bool Stops)? ParameterHint(string operation, ArithmeticMode mode, string[][] a, string[][] b, string scalar, LocalText text)
    {
        // Beyond the cells of exact mode the calculation is refused for its size.
        static bool Small(string[][] cells) => (long)cells.Length * cells[0].Length <= 4096;
        string[][] usedA = MatrixEngine.RequiresA(operation) ? a : [], usedB = MatrixEngine.RequiresB(operation) ? b : [];
        if (mode != ArithmeticMode.Exact || usedA.Length > 0 && !Small(usedA) || usedB.Length > 0 && !Small(usedB)) return null;
        bool substitutes = operation == "substitute";
        var names = ParametersIn(usedA.Concat(usedB), UsesScalar(operation) && !substitutes ? scalar : null);
        if (names.Length == 0) return null;
        string name = names[0];
        if (names.Length > 1)
            return (text.Get($"Only one parameter is allowed: found {name} and {names[1]}.", $"只能使用一個參數，但同時出現 {name} 與 {names[1]}。",
                $"使えるパラメーターは 1 つだけですが、{name} と {names[1]} があります。"), true);
        if (substitutes)
            return (text.Get($"Parameter: {name}. The value replaces it in A.", $"參數：{name}。A 中的參數會換成代入值。",
                $"パラメーター：{name}。A の中のパラメーターを値に置き換えます。"), false);
        if (!MatrixEngine.SupportsParameter(operation))
            return (text.Get($"This operation does not take the parameter {name}; use Substitute a value first.", $"這個運算不支援參數 {name}，請先用「代入參數值」。",
                $"この演算はパラメーター {name} に対応していません。先に「パラメーターへの代入」を使ってください。"), true);
        bool Beyond(int limit) => new[] { usedA, usedB }.Any(cells => cells.Length > limit || cells.Length > 0 && cells[0].Length > limit);
        if (Beyond(8)) return (Message("With a parameter, A and B can have at most 8 rows and 8 columns.", text)!, true);
        if (operation == "quadratic-form" && Beyond(6))
            return (Message("With a parameter, quadratic-form takes at most 6 rows and 6 columns: it may need all 2^n-1 principal minors.", text)!, true);
        return (text.Get($"Parameter: {name}", $"參數：{name}", $"パラメーター：{name}"), false);
    }

    /// <summary>The refusal of a request that is valid but has no exact answer: shown as a notice, not as an error.</summary>
    public static bool IsNotice(Exception error) => error is ArgumentException && error.Message.StartsWith("Not supported:", StringComparison.Ordinal);

    // ---- Results ----

    /// <summary>A value or polynomial as shown in a sentence: "k^2-1" as "k² − 1", "-2" as "−2".</summary>
    public static string Styled(string? value)
    {
        string shown = Exponent().Replace(value ?? "", match => Power(int.Parse(match.Groups[1].Value, CultureInfo.InvariantCulture)));
        return Sign().Replace(shown, " $0 ").Replace('-', '−');
    }

    [GeneratedRegex(@"\^([0-9]+)")]
    private static partial Regex Exponent();

    /// <summary>A sign between two terms: not at the start, nor after a parenthesis or in an exponent "1E-05".</summary>
    [GeneratedRegex(@"(?<=[^(\[,= E])[+-](?=[^ ])")]
    private static partial Regex Sign();

    /// <summary>When a case applies: "k ≠ 1, k ≠ −2", "k = 1", "k ∈ (−2, 2)", "k³ − k − 1 = 0 (k ≈ 1.324717957)".</summary>
    public static string Condition(string parameter, ParameterCase item, LocalText text) => item.Kind switch
    {
        "value" => $"{parameter} = {Styled(item.Value)}",
        "interval" when item.Interval is { Lower: "-∞", Upper: "∞" } => EveryReal(parameter, text),
        "interval" => $"{parameter} ∈ {Interval(item.Interval)}",
        "roots" => $"{Styled(item.Polynomial)} = 0 ({parameter} ≈ {string.Join(", ", item.Approximate.Select(Styled))})",
        _ => string.Join(", ", item.Excluded.Select(excluded =>
            excluded.Contains(parameter, StringComparison.Ordinal) ? $"{Styled(excluded)} ≠ 0" : $"{parameter} ≠ {Styled(excluded)}"))
    };

    private static string EveryReal(string parameter, LocalText text) =>
        text.Get($"every real {parameter}", $"所有實數 {parameter}", $"すべての実数 {parameter}");

    private static string Interval(ParameterInterval interval) =>
        $"{(interval.LowerClosed ? "[" : "(")}{Styled(interval.Lower)}, {Styled(interval.Upper)}{(interval.UpperClosed ? "]" : ")")}";

    /// <summary>What holds in a case; "" when the outputs say it all. Dependent vectors with several relations show only one of them.</summary>
    public static string CaseStatus(ParameterCase item, LocalText text)
    {
        if (item.Status == "") return "";
        string status = Status(item.Status, text);
        if (item.Status == "dependent" && item.Outputs is [{ Name: "rank" } rank, { Name: "coefficients" } coefficients]
            && coefficients.Cells.Length - int.Parse(rank.Cells[0][0], CultureInfo.InvariantCulture) is > 1 and var relations)
            status += text.Get($"; one of {relations} independent relations is shown", $"；共有 {relations} 組獨立的相依關係，只列出其中一組",
                $"（独立な関係 {relations} 個のうち 1 つを表示）");
        return status;
    }

    private static string? ParameterStatus(string status, LocalText text) => status switch
    {
        "depends-on-parameter" => text.Get("The result depends on the parameter", "結果依參數的值而定", "結果はパラメーターの値によって変わります"),
        "invertible" => text.Get("Invertible", "可逆", "正則（可逆）"),
        "singular" => text.Get("Singular (no inverse)", "奇異（不可逆）", "特異（逆行列なし）"),
        _ => null
    };

    /// <summary>
    /// The cases as a table, one row each, when nothing but a number or a class belongs to them: the rank, and the regions
    /// of quadratic-form. Null for cases with matrices.
    /// </summary>
    public static (string[] Header, string[][] Rows)? CaseTable(CalculationResult result, string operation, LocalText text)
    {
        if (result.Cases is not { } cases) return null;
        string parameter = result.Parameters[0];
        string values = text.Get($"Values of {parameter}", $"{parameter} 的範圍", $"{parameter} の範囲");
        if (operation == "quadratic-form")
            return ([values, text.Get("Quadratic form", "二次型", "二次形式")],
                [.. cases.Select(item => new[] { Condition(parameter, item, text), CaseStatus(item, text) })]);
        if (operation != "rank") return null;
        bool square = cases.Any(item => item.Status != "");
        string[] header = [values, text.Get("Rank", "秩", "階数")];
        return (square ? [.. header, text.Get("Matrix", "矩陣", "行列")] : header,
            [.. cases.Select(item => (string[])[Condition(parameter, item, text), item.Outputs[0].Cells[0][0], .. square ? [CaseStatus(item, text)] : Array.Empty<string>()])]);
    }

    /// <summary>Where a quadratic form is definite: "Positive definite: k ∈ (−2, 2)"; empty for other results.</summary>
    public static IReadOnlyList<string> DefiniteSummary(CalculationResult result, LocalText text)
    {
        if (ExactFormat.DefiniteSummary(result).Length == 0) return [];
        string parameter = result.Parameters[0];
        return new[] { "positive-definite", "negative-definite" }.Select(status =>
        {
            var found = result.Cases.Where(item => item.Status == status).ToArray();
            string where = found.Length == 0 ? text.Get($"no real {parameter}", $"沒有這樣的實數 {parameter}", $"該当する実数 {parameter} はない")
                : result.Cases.Length == 1 ? EveryReal(parameter, text)
                : $"{parameter} ∈ " + string.Join(" ∪ ", found.Select(item => Interval(item.Interval)));
            return Status(status, text) + text.Get(": ", "：", "：") + where;
        }).ToArray();
    }

    /// <summary>The determinant as a product: "det(A) = (k − 1)²(k + 2)"; null when it says nothing more than the value.</summary>
    public static string? FactoredDeterminant(ResultMatrix output) =>
        ExactFormat.FactoredDeterminant(output) is { } product ? Styled(product) : null;

    /// <summary>The titles of outputs that only results by cases name.</summary>
    private static string? ParameterName(string name, LocalText text) => name switch
    {
        "inverse" => text.Get("Inverse A⁻¹", "反矩陣 A⁻¹", "逆行列 A⁻¹"),
        "ref" => text.Get("Row echelon form", "列階梯形矩陣", "行階段形"),
        "rref" => text.Get("Reduced row echelon form", "簡化列階梯形矩陣", "簡約行階段形"),
        "power" => text.Get("Matrix power", "矩陣的次方", "行列の累乗"),
        _ => null
    };

    /// <summary>Why an output of a result with a parameter cannot be used as A or B, or null.</summary>
    private static string? ParameterReuseNote(ResultMatrix item, string parameter, LocalText text)
    {
        if (item.CanReuse || MatrixFiles.IsPolynomialOutput(item)) return null;
        bool holds = item.Cells.Any(row => row.Any(cell => cell.Contains(parameter, StringComparison.Ordinal)));
        return holds
            ? text.Get($"It has {parameter} in a denominator or a degree above the input limit, so it cannot be used as A or B.",
                $"分母含有 {parameter}，或次數超過輸入上限，不能送回 A／B。",
                $"分母に {parameter} があるか、次数が入力の上限を超えるため、A・B に設定できません。")
            : text.Get("It has square roots, so it cannot be used as A or B (they take rational numbers only).",
                "含根式，不能送回 A／B（A、B 只接受有理數）。", "平方根を含むため、A・B に設定できません（A・B は有理数のみ）。");
    }

    // ---- Steps ----

    /// <summary>Names and values in turn: "Δ₁ = k, Δ₂ = k² − 1"; M{1,3} keeps its braces.</summary>
    private static string Minors(CalculationStep step, LocalText text) =>
        List(step.Terminal.Chunk(2).Select(pair => $"{MinorName(pair[0])} = {Styled(pair[1])}"), text);

    private static string MinorName(string name) =>
        name.StartsWith('Δ') && int.TryParse(name.AsSpan(1), NumberStyles.None, CultureInfo.InvariantCulture, out int order) ? "Δ" + Subscript(order) : name;

    /// <summary>The steps of results with a parameter, and the value substitute puts in.</summary>
    private static string ParameterStep(CalculationStep step, LocalText text)
    {
        string T(string en, string zh, string ja) => text.Get(en, zh, ja);
        string k = step.Element ?? "", value = Styled(step.Value);
        int rank = step.Count;
        switch (step.Reading)
        {
            case "value":
                return $"{k} = {value}";
            case "assume":
                return T($"Assume {value} ≠ 0", $"假設 {value} ≠ 0", $"{value} ≠ 0 と仮定");
            case "determinant":
                return T($"det(A) = {value}: a polynomial, so this also holds where a pivot is 0", $"det(A) = {value}：結果是多項式，因此主元為 0 時仍成立",
                    $"det(A) = {value}：多項式なので、ピボットが 0 になる値でも成り立つ");
            case "minor":
            {
                string what = step.Depth == 1 ? $"det(A) = {value}"
                    : T($"A minor of order {rank} is {value}", $"其中一個 {rank} 階子式為 {value}", $"{rank} 次の小行列式の 1 つは {value}");
                return (step.Value ?? "").Contains(k, StringComparison.Ordinal)
                    ? T($"{what}: where it is not 0, the rank is {rank}", $"{what}：不為 0 時，秩為 {rank}", $"{what}：0 でなければ階数は {rank}")
                    : T($"{what}: never 0, so the rank is always {rank}", $"{what}：恆不為 0，因此秩恆為 {rank}", $"{what}：0 にならないので、階数は常に {rank}");
            }
            case "unchanged":
                return T($"{value} = 0: the rank is still {rank}", $"{value} = 0：秩仍為 {rank}", $"{value} = 0：階数は {rank} のまま");
            case "roots":
                return T($"{value} = 0: the rank is {rank}", $"{value} = 0：秩為 {rank}", $"{value} = 0：階数は {rank}");
            case "no-real-root":
                return T($"{value} has no real root", $"{value} 沒有實根", $"{value} は実根をもたない");
            case "candidates":
                return T($"{value} = 0: the result is recomputed separately for each of these values", $"{value} = 0：對其中每個值分別重新計算",
                    $"{value} = 0：これらの値ごとに計算し直す");
            case "same":
                return T($"{value} = 0: the general result holds", $"{value} = 0：一般情形的結果仍成立", $"{value} = 0：一般の場合の結果がそのまま成り立つ");
            case "roots-status":
            {
                string status = string.IsNullOrEmpty(step.Space) ? "" : Status(step.Space, text);
                string ranks = T($"the rank is {rank}", $"秩為 {rank}", $"階数は {rank}");
                return $"{value} = 0" + T(": ", "：", "：") + (status == "" ? ranks : rank == 0 ? status : status + T(", ", "，", "、") + ranks);
            }
            // quadratic-form.
            case "symmetric-part":
                return "S = (A + Aᵀ)/2";
            case "leading-minors":
                return T("Leading principal minors: ", "順序主子式：", "首座小行列式：") + Minors(step, text);
            case "all-minors":
                return T($"Δ{Subscript(rank)} = 0 for every {k}, so all principal minors decide (M with its rows and columns): ",
                    $"Δ{Subscript(rank)} 對所有 {k} 皆為 0，須檢查全部主子式（M 後為所取的列與行）：",
                    $"Δ{Subscript(rank)} はすべての {k} で 0 なので、すべての主小行列式で判定する（M の添字は行と列）：") + Minors(step, text);
            case "minor-roots":
            {
                string minor = $"{MinorName(step.Space ?? "")} = {value}";
                return step.Terminal.Length == 0
                    ? T($"{minor}: no real root", $"{minor}：沒有實根", $"{minor}：実根なし")
                    : minor + T(": 0 at ", "：等於 0 的位置為 ", "：0 になるのは ") + List(step.Terminal.Select(root => $"{k} = {Styled(root)}"), text);
            }
            case "sign-table":
                return T("Signs (PD, ND: positive, negative definite; PSD, NSD: semidefinite; I: indefinite; 0: zero form)", "各主子式的正負號與二次型的類別", "主小行列式の符号と二次形式の種類");
            case "endpoint":
            {
                string reason = step.Space switch
                {
                    "positive-semidefinite" => T("none is negative", "沒有負值", "負のものがない"),
                    "negative-semidefinite" => T("those of odd order are not positive, those of even order not negative", "奇數階皆不為正，偶數階皆不為負",
                        "奇数次は正でなく、偶数次は負でない"),
                    "zero" => T("all are 0", "全部為 0", "すべて 0"),
                    _ => T("their signs fit no semidefinite form", "正負號不符合任何半定的條件", "符号がどの半定値の条件にも合わない")
                };
                return $"{k} = {value}" + T(": all principal minors (M with its rows and columns): ", "：全部主子式（M 後為所取的列與行）：", "：すべての主小行列式（M の添字は行と列）：")
                    + Minors(step, text) + T("; ", "；", "。") + reason + T(": ", "：", "：") + Status(step.Space ?? "", text);
            }
            case "regions":
                return T("Result: ", "結論：", "結論：") + string.Join(T("; ", "；", "；"), step.Terminal.Chunk(4).Select(region =>
                {
                    string where = region[1] is not null ? $"{k} = {Styled(region[1])}"
                        : region is [_, _, "(-∞", "∞)"] ? EveryReal(k, text)
                        : $"{k} ∈ {Styled(region[2])}, {Styled(region[3])}";
                    return where + T(": ", "：", "：") + Status(region[0], text);
                }));
            default:
                return step.Description;
        }
    }

    /// <summary>The sign table of quadratic-form as shown: its rows with the classes in words, and what each row is. Null for other steps.</summary>
    public static (string[][] Cells, string[] Labels)? SignTable(CalculationStep step, LocalText text)
    {
        if (step.Kind != StepKind.ParameterCase || step.Reading != "sign-table") return null;
        var cells = step.Snapshot.Display;
        // English names are too long for the columns; the step explains the letters.
        string Class(string name) => name switch
        {
            "PD" => text.Get(name, "正定", "正定値"),
            "PSD" => text.Get(name, "半正定", "半正定値"),
            "ND" => text.Get(name, "負定", "負定値"),
            "NSD" => text.Get(name, "半負定", "半負定値"),
            "I" => text.Get(name, "不定", "不定値"),
            _ => text.Get(name, "零形式", "零形式")
        };
        return ([.. cells.Select((row, r) => r == cells.Length - 1 ? row.Select(Class).ToArray()
                : row.Select(cell => cell == "-" ? "−" : Styled(cell).Replace(",", ", ")).ToArray())],
            [.. step.Terminal.Select(label => label == "form" ? text.Get("Form", "二次型", "二次形式") : MinorName(label))]);
    }

    // ---- Messages ----

    [GeneratedRegex(@"^(\S+) has no real root, so it is never 0 for real (\S)\.$")]
    private static partial Regex NoRealRoot();

    /// <summary>A warning that only explains a result with a parameter: shown as information.</summary>
    public static bool IsRemark(string warning) =>
        NoRealRoot().IsMatch(warning) || warning.StartsWith("Where the vectors have more than one independent relation", StringComparison.Ordinal);

    private static string? ParameterMessage(string message, LocalText text) =>
        // The English window names the operation as its list does.
        message.StartsWith("Where the vectors have more than one independent relation", StringComparison.Ordinal) && text.Get("en", "zh", "ja") == "en"
            ? message.Replace("null-space gives", "Null space gives", StringComparison.Ordinal)
        : NoRealRoot().Match(message) is { Success: true } match
            ? text.Get($"{Styled(match.Groups[1].Value)} has no real root, so it is never 0 for real {match.Groups[2].Value}.",
                $"{Styled(match.Groups[1].Value)} 沒有實根，因此對實數 {match.Groups[2].Value} 恆不為 0。",
                $"{Styled(match.Groups[1].Value)} は実根をもたないため、実数 {match.Groups[2].Value} に対して 0 になりません。")
            : null;
}
