using System.Globalization;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

/// <summary>
/// Localized wording for expressions: error descriptions by <see cref="ExpressionErrorCode"/>, cell locations
/// and the interpretation line under a matrix editor. Pure text, so it is unit tested without a window.
/// </summary>
internal static class ExpressionText
{
    /// <summary>Error text shown when <paramref name="error"/> (or its InnerException) is an expression error, else null.</summary>
    public static ExpressionException? Find(Exception error) => error switch
    {
        ExpressionException direct => direct,
        { InnerException: ExpressionException inner } => inner,
        _ => null
    };

    /// <summary>"A[1,2]", "Scalar" or "Row 2, column 3" in the current language; empty when unknown.</summary>
    public static string Location(ExpressionException error, LocalText text) => (error.Operand, error.Row) switch
    {
        ("Scalar", _) => text.Get("Scalar", "純量", "スカラー"),
        (null, > 0) => text.Get($"Row {error.Row}, column {error.Column}", $"第 {error.Row} 列第 {error.Column} 欄", $"{error.Row} 行 {error.Column} 列"),
        (null, _) => "",
        (var operand, > 0) => $"{operand}[{error.Row},{error.Column}]",
        (var operand, _) => operand
    };

    /// <summary>Location prefix followed by the description, e.g. "A[1,2]：「pie」不是已知的名稱（第 2 個字元）。".</summary>
    /// <param name="source">Where the text came from ("Clipboard", "Fill value"), put before the cell; null for none.</param>
    /// <param name="withCell">False drops the row and column, for a single value such as the fill value.</param>
    public static string Describe(ExpressionException error, LocalText text, Func<string, string> localize,
        string? source = null, bool withCell = true)
    {
        string location = withCell ? Location(error, text) : "";
        if (source is not null)
            location = location.Length == 0 ? source
                : text.Get($"{source}, {char.ToLowerInvariant(location[0])}{location[1..]}", $"{source}{location}", $"{source}の{location}");
        string description = Describe(error.Error, text, localize);
        return location.Length == 0 ? description : location + text.Get(": ", "：", "：") + description;
    }

    /// <summary>The description of one error with its character position, as a full sentence.</summary>
    public static string Describe(ExpressionError error, LocalText text, Func<string, string> localize)
    {
        // A plain number rejected by the v0.2.0 parser keeps its own wording, which the window already translates.
        if (error.IsPlainNumberError) return localize(error.Message);
        string name = error.Name ?? "";
        string body = error.Code switch
        {
            ExpressionErrorCode.Empty => text.Get("Nothing was entered", "沒有輸入內容", "何も入力されていません"),
            ExpressionErrorCode.TooLong => text.Get("The expression exceeds 1,000 characters", "運算式超過 1,000 個字元", "式が 1,000 文字を超えています"),
            ExpressionErrorCode.TooDeep => text.Get("The expression is nested more than 64 levels deep", "運算式的巢狀層數超過 64 層", "式の入れ子が 64 段を超えています"),
            ExpressionErrorCode.UnexpectedCharacter => text.Get($"Unexpected character '{name}'", $"無法辨識的字元「{name}」", $"使用できない文字「{name}」があります"),
            ExpressionErrorCode.FullWidthCharacter => text.Get($"Full-width character '{name}'; use the half-width form", $"全形字元「{name}」，請改用半形", $"全角文字「{name}」があります。半角で入力してください"),
            ExpressionErrorCode.DecimalComma => text.Get("A comma is not allowed; use a period as the decimal point", "不可使用逗號，小數點請用半形句點", "カンマは使えません。小数点にはピリオドを使用してください"),
            ExpressionErrorCode.UnknownName => text.Get($"Unknown name '{name}'", $"「{name}」不是已知的名稱", $"「{name}」は不明な名前です"),
            ExpressionErrorCode.FunctionNeedsParentheses => text.Get($"The function '{name}' needs parentheses, as in {name}(x)", $"函式「{name}」需要括號，例如 {name}(x)", $"関数「{name}」には括弧が必要です（例：{name}(x)）"),
            ExpressionErrorCode.MissingOperand => text.Get("A number or expression is missing", "缺少數值或運算式", "数値または式がありません"),
            ExpressionErrorCode.MissingCloseParen => text.Get("This parenthesis is not closed", "這個括號沒有對應的右括號", "この括弧が閉じていません"),
            ExpressionErrorCode.UnexpectedCloseParen => text.Get("Unexpected closing parenthesis", "多出右括號", "余分な閉じ括弧があります"),
            ExpressionErrorCode.NumberNeedsOperator => text.Get("An operator is needed before this number", "這個數字前面需要運算子", "この数値の前に演算子が必要です"),
            ExpressionErrorCode.RepetendInvalid => text.Get("A repeating part must be digits in parentheses right after the decimal point", "循環節必須是緊接在小數點後、以括號包住的數字", "循環節は小数点の直後に括弧で囲んだ数字で書いてください"),
            ExpressionErrorCode.RepetendWithExponent => text.Get("A repeating decimal cannot have an exponent", "循環小數不可加上指數", "循環小数に指数は付けられません"),
            ExpressionErrorCode.RepetendNeedsOperator => text.Get("Use * after a repeating decimal", "循環小數後面請用 * 連接", "循環小数の後には * を付けてください"),
            ExpressionErrorCode.DivisionByZero => text.Get("Division by zero", "除數為零", "0 で割っています"),
            ExpressionErrorCode.ExponentNotInteger => text.Get("In exact mode an exponent must be an integer", "精確分數模式的指數必須是整數", "厳密な分数モードでは指数を整数にしてください"),
            ExpressionErrorCode.ResultTooLarge => text.Get("The result exceeds 16,384 bits", "結果超過 16,384 位元", "結果が 16,384 ビットを超えています"),
            ExpressionErrorCode.NotExact => text.Get($"'{name}' is unavailable in exact mode because its result may be irrational; use floating-point mode", $"精確分數模式不支援「{name}」（結果可能是無理數），請改用浮點數模式", $"「{name}」は結果が無理数になり得るため、厳密な分数モードでは使えません。浮動小数点モードを使用してください"),
            ExpressionErrorCode.DomainError => text.Get($"'{name}' is undefined for this argument", $"「{name}」在這個引數沒有定義", $"この引数では「{name}」は定義されていません"),
            ExpressionErrorCode.NotFinite => text.Get("The result is not a finite number", "結果不是有限數值", "結果が有限の数値ではありません"),
            ExpressionErrorCode.ParameterName => name.ToLowerInvariant() switch
            {
                "i" => text.Get("'i' cannot be a parameter because it is easily read as the imaginary unit", "「i」容易與虛數單位混淆，不能當作參數", "「i」は虚数単位と紛らわしいため、パラメーターに使えません"),
                "l" => text.Get("'l' cannot be a parameter because it is easily read as the digit 1", "「l」容易與數字 1 混淆，不能當作參數", "「l」は数字の 1 と紛らわしいため、パラメーターに使えません"),
                _ => text.Get("'o' cannot be a parameter because it is easily read as the digit 0", "「o」容易與數字 0 混淆，不能當作參數", "「o」は数字の 0 と紛らわしいため、パラメーターに使えません")
            },
            ExpressionErrorCode.ParameterNeedsExact => text.Get($"The parameter '{name}' needs exact mode", $"參數「{name}」須使用精確分數模式", $"パラメーター「{name}」には厳密な分数モードが必要です"),
            ExpressionErrorCode.SecondParameter => text.Get($"Only one parameter is allowed: found '{error.Other}' and '{name}'", $"只能使用一個參數，但同時出現「{error.Other}」與「{name}」", $"使えるパラメーターは 1 つだけですが、「{error.Other}」と「{name}」があります"),
            ExpressionErrorCode.DegreeTooHigh => text.Get($"The degree in the parameter '{name}' exceeds {error.Other}", $"參數「{name}」的次數超過 {error.Other}", $"パラメーター「{name}」の次数が {error.Other} を超えています"),
            ExpressionErrorCode.ParameterInDenominator => text.Get($"The parameter '{name}' cannot be in a denominator", $"參數「{name}」不能出現在分母", $"パラメーター「{name}」は分母に使えません"),
            ExpressionErrorCode.ParameterInExponent => text.Get($"The parameter '{name}' cannot be in an exponent", $"參數「{name}」不能出現在指數", $"パラメーター「{name}」は指数に使えません"),
            ExpressionErrorCode.ParameterInFunction => text.Get($"'{name}' cannot be used on the parameter", $"「{name}」不能用在參數上", $"「{name}」はパラメーターには使えません"),
            ExpressionErrorCode.ParameterUnsupported => text.Get($"This operation does not take the parameter '{name}'; use Substitute a value first", $"這個運算不支援參數「{name}」，請先用「代入參數值」", $"この演算はパラメーター「{name}」に対応していません。先に「パラメーターへの代入」を使ってください"),
            ExpressionErrorCode.ParameterInValue => text.Get($"The value to substitute must be a number, not the parameter '{name}'", $"代入的值必須是數值，不能是參數「{name}」", $"代入する値は数値にしてください。パラメーター「{name}」は使えません"),
            _ => text.Get("Invalid number", "數值無效", "無効な数値です")
        };
        string position = error.Code == ExpressionErrorCode.Empty ? ""
            : text.Get($" at character {error.Position + 1}", $"（第 {error.Position + 1} 個字元）", $"（{error.Position + 1} 文字目）");
        string suggestion = error.Suggestion is null ? ""
            : text.Get($"; did you mean {error.Suggestion}?", $"，是否要輸入 {error.Suggestion}？", $"。{error.Suggestion} のことですか？");
        string end = suggestion.Length > 0 ? "" : text.Get(".", "。", "。");
        return body + position + suggestion + end;
    }

    /// <summary>
    /// Why the scalar field cannot be used in floating point: it holds a parameter. Null otherwise. Shown while typing;
    /// other errors are reported by the calculation, as before.
    /// </summary>
    public static string? ScalarProblem(string scalar, ArithmeticMode mode, LocalText text, Func<string, string> localize) =>
        MatrixExpression.CheckSyntax(scalar, mode) is { Code: ExpressionErrorCode.ParameterNeedsExact } error
            ? text.Get("Scalar: ", "純量：", "スカラー：") + Describe(error, text, localize) : null;

    /// <summary>The error of a transform page: it has no exact mode, so a parameter is refused without naming one.</summary>
    public static string? PlotParameter(Exception error, LocalText text) =>
        Find(error) is { Error: { Code: ExpressionErrorCode.ParameterNeedsExact } cause } detail
            ? text.Get($"{Location(detail, text)}: this page takes numbers only, not the parameter '{cause.Name}'.",
                $"{Location(detail, text)}：這一頁只接受數值，不能使用參數「{cause.Name}」。",
                $"{Location(detail, text)}：このページで使えるのは数値だけです。パラメーター「{cause.Name}」は使えません。")
            : null;

    /// <summary>
    /// The interpretation line for one input: "A[1,2]  1/2pi → read as (1/2)·π ≈ 0.1591549431", or the error.
    /// Null when there is nothing to explain (blank cells and plain numbers that are valid).
    /// </summary>
    public static (string Text, bool IsError)? Interpretation(string location, string? input, ArithmeticMode mode, int precision,
        LocalText text, Func<string, string> localize)
    {
        if (string.IsNullOrWhiteSpace(input)) return null;
        var info = MatrixExpression.Interpret(input, mode);
        if (info.IsValid && info.IsPlainNumber) return null;
        string shown = Shorten(input.Trim(), 40);
        string head = location.Length == 0 ? shown : $"{location}  {shown}";
        if (!info.IsValid)
            return ($"{head}{text.Get(": ", "：", "：")}{Describe(info.Error, text, localize)}", true);
        // v0.9.0: "k → parameter k", "2(k+1) → read as 2 * (k + 1) = 2k+2, parameter k".
        if (info.Parameter is { } name)
        {
            string parameter = text.Get($"parameter {name}", $"參數 {name}", $"パラメーター {name}");
            if (shown == name) return ($"{head} → {parameter}", false);
            string written = Shorten(info.Normalized, 120), simplified = Shorten(info.Value, 120);
            string equals = written.Replace(" ", "") == simplified ? "" : " = " + simplified;
            return ($"{head} → {text.Get($"read as {written}{equals}, ", $"解讀為 {written}{equals}，", $"{written}{equals} と解釈、")}{parameter}", false);
        }
        // Exact: "= 7/3 = 2.(3)"; the decimal is left out when it is the same text or longer than the limit.
        string decimals = mode == ArithmeticMode.Exact ? ExactFormat.ToRepeating(info.Value, ExactFormat.DefaultMaxDigits) : "";
        string value = mode == ArithmeticMode.Exact
            ? "= " + Shorten(info.Value, 120) + (decimals == info.Value ? "" : " = " + Shorten(decimals, 120))
            : "≈ " + double.Parse(info.Value, NumberStyles.Float, CultureInfo.InvariantCulture)
                .ToString("G" + Math.Clamp(precision, 1, 17).ToString(CultureInfo.InvariantCulture), CultureInfo.InvariantCulture);
        string normalized = Shorten(info.Normalized, 120);
        return ($"{head} → {text.Get($"read as {normalized}", $"解讀為 {normalized}", $"{normalized} と解釈")} {value}", false);
    }

    private static string Shorten(string value, int limit) => value.Length <= limit ? value : value[..(limit - 1)] + "…";
}

/// <summary>An expression error in text that did not come from a matrix operand: the clipboard or the fill value.</summary>
internal sealed class SourcedExpressionException(string source, bool withCell, ExpressionException inner)
    : Exception(inner.Message, inner)
{
    public string Origin { get; } = source;
    public bool WithCell { get; } = withCell;
    public ExpressionException Detail { get; } = inner;
}
