namespace MatrixStudio.Core

open System
open System.Globalization
open System.Numerics
open System.Text

/// Display forms for exact (fraction) results. Shared by the GUI and the CLI; results themselves stay fractions.
[<AbstractClass; Sealed>]
type ExactFormat private () =
    /// A sum of cells times terms: "2y_1^2 - (3/2)y_2^2". Zero cells are left out, as are coefficients 1 and -1.
    static let combination (minus: string) (cells: string array) (term: int -> string) =
        let terms =
            [ for i in 0 .. cells.Length - 1 do
                let cell = cells[i].Trim()
                if cell <> "0" then
                    let negative = cell.StartsWith '-'
                    let magnitude = if negative then cell.Substring 1 else cell
                    let coefficient = if magnitude = "1" then "" elif magnitude.Contains '/' then $"({magnitude})" else magnitude
                    yield negative, coefficient + term (i + 1) ]
        match terms with
        | [] -> "0"
        | (negative, first) :: rest ->
            (if negative then minus else "") + first
            + (rest |> List.map (fun (n, t) -> (if n then $" {minus} " else " + ") + t) |> String.concat "")

    /// The standard form of a quadratic form from its exact coefficients d₁ … dₙ (the cells of D of quadratic-form,
    /// fractions or repeating decimals): "2y_1^2 + (3/2)y_2^2", or with unicode "2y₁² + (3/2)y₂²" (v0.7.0).
    static member StandardForm(coefficients: string array, unicode: bool) : string =
        ArgumentNullException.ThrowIfNull(coefficients)
        let subscript (n: int) = n.ToString(CultureInfo.InvariantCulture) |> String.map (fun c -> "₀₁₂₃₄₅₆₇₈₉"[int c - int '0'])
        if unicode then combination "−" coefficients (fun i -> $"y{subscript i}²")
        else combination "-" coefficients (fun i -> $"y_{i}^2")

    /// "x_1 + (1/2)x_2" from exact coefficients.
    static member internal LinearForm(coefficients: string array) : string = combination "-" coefficients (fun i -> $"x_{i}")

    /// The normal form of the same coefficients: n₊ squares with +, then n₋ with −: "z_1^2 + z_2^2 - z_3^2".
    static member internal NormalForm(coefficients: string array) : string =
        combination "-" (ExactFormat.NormalSigns coefficients) (fun i -> $"z_{i}^2")

    /// The coefficients "1", "-1" of the normal form, positive ones first; zeros are left out.
    static member internal NormalSigns(coefficients: string array) : string array =
        let negative, positive = coefficients |> Array.filter (fun c -> c <> "0") |> Array.partition (fun c -> c.StartsWith '-')
        Array.append (Array.create positive.Length "1") (Array.create negative.Length "-1")

    /// When a case applies (v0.9.0): "k ≠ 1, k ≠ -2, k^3-k-1 ≠ 0", "k = 1", "k^3-k-1 = 0 (k ≈ 1.324717957)".
    static member CaseCondition(parameter: string, item: ParameterCase) : string =
        ArgumentNullException.ThrowIfNull(parameter)
        if obj.ReferenceEquals(item, null) then nullArg (nameof item)
        match item.Kind with
        | "value" -> $"{parameter} = {item.Value}"
        | "interval" when item.Interval.Lower = "-∞" && item.Interval.Upper = "∞" -> $"every real {parameter}"
        | "interval" -> $"{parameter} ∈ {item.Interval}"
        | "roots" -> $"""{item.Polynomial} = 0 ({parameter} ≈ {String.Join(", ", item.Approximate)})"""
        // An excluded polynomial has the parameter in it, an excluded value never does.
        | _ -> item.Excluded |> Array.map (fun x -> if x.Contains parameter then $"{x} ≠ 0" else $"{parameter} ≠ {x}") |> String.concat ", "

    /// "positive-definite for k ∈ (-2, 2)", "negative-definite for no real k", "positive-definite for every real k": where
    /// the quadratic form is definite, from the cases of quadratic-form; empty for other results (v0.9.0).
    static member DefiniteSummary(result: CalculationResult) : string array =
        ArgumentNullException.ThrowIfNull(result)
        if isNull result.Cases || result.Cases |> Array.forall (fun item -> item.Kind <> "interval") then [||]
        else
            let parameter = result.Parameters[0]
            [| for status in [ "positive-definite"; "negative-definite" ] do
                 // Definite on an open set, so never at a single value alone.
                 let found = result.Cases |> Array.filter (fun item -> item.Status = status)
                 let where =
                     if found.Length = 0 then $"no real {parameter}"
                     elif result.Cases.Length = 1 then $"every real {parameter}"
                     else $"{parameter} ∈ " + (found |> Array.map (fun item -> string item.Interval) |> String.concat " ∪ ")
                 yield $"{status} for {where}" |]

    /// "det(A) = (k-1)^2(k+2)" for a determinant with a parameter whose product says more than its cell, else null
    /// (v0.9.0).
    static member FactoredDeterminant(output: ResultMatrix) : string =
        if obj.ReferenceEquals(output, null) || output.Name <> "result" || isNull output.Factors then null
        else "det(A) = " + output.Factors[0]

    /// Digits after the point (non-repeating part plus period) beyond which a fraction keeps its fraction form.
    static member DefaultMaxDigits = 100

    /// A polynomial in λ from its coefficient cells, highest power first (the cells of p(λ) and qₖ(λ), exact or
    /// floating point), as shown text: "λ^3 - 6λ^2 + 11λ - 6", or with unicode "λ³ − 6λ² + 11λ − 6". Zero terms are
    /// left out (all zero is "0"), coefficients 1 and -1 before λ too; a coefficient with "/" or an exponent before
    /// λ is put in parentheses, so "(1/2)λ" never reads as 1/(2λ). Cells are taken as they are: the caller decides
    /// whether fractions show as repeating decimals.
    static member Polynomial(coefficients: string array, unicode: bool) : string =
        ArgumentNullException.ThrowIfNull(coefficients)
        let superscript (n: int) =
            n.ToString(CultureInfo.InvariantCulture) |> String.map (fun c -> "⁰¹²³⁴⁵⁶⁷⁸⁹"[int c - int '0'])
        let zero (cell: string) =
            match Double.TryParse(cell, NumberStyles.Float, CultureInfo.InvariantCulture) with
            | true, value -> value = 0.0
            | _ -> cell.Length > 0 && cell |> Seq.forall (fun c -> c = '0' || c = '-' || c = '+')
        let minus = if unicode then "−" else "-"
        // v0.9.0: a coefficient with a parameter (e is never one, so "1e-5" is a number).
        let hasParameter (cell: string) = cell |> Seq.exists (fun c -> c >= 'a' && c <= 'z' && c <> 'e')
        /// The opposite of every term of a polynomial in the parameter written without its first minus. Its parentheses
        /// hold a fraction only.
        let opposite (text: string) = text |> String.map (fun c -> match c with '+' -> '-' | '-' -> '+' | c -> c)
        let styled (text: string) =
            if not unicode then text
            else
                Text.RegularExpressions.Regex.Replace(text, @"\^([0-9]+)", fun m -> superscript (int m.Groups[1].Value)).Replace("-", "−")
        let d = coefficients.Length - 1
        let terms =
            [ for i in 0 .. d do
                let cell = coefficients[i].Trim()
                if hasParameter cell then
                    // "- (k+1)λ", "+ 2kλ", and the last one term by term: "+ k^2 - 1".
                    let power = d - i
                    let negative = cell.StartsWith '-'
                    let magnitude = if negative then cell.Substring 1 else cell
                    let single = magnitude.IndexOfAny([| '+'; '-' |]) < 0
                    if power = 0 then
                        yield negative, styled (Text.RegularExpressions.Regex.Replace(magnitude, "[+-]", " $0 "))
                    else
                        let variable =
                            if power = 1 then "λ" elif unicode then "λ" + superscript power else $"λ^{power}"
                        let body = if single then magnitude elif negative then "(" + opposite magnitude + ")" else "(" + magnitude + ")"
                        yield negative, styled body + variable
                elif not (zero cell) then
                    let power = d - i
                    let negative = cell.StartsWith '-'
                    let magnitude = if negative || cell.StartsWith '+' then cell.Substring 1 else cell
                    let coefficient =
                        if power = 0 then magnitude
                        elif magnitude = "1" then ""
                        elif magnitude.IndexOfAny([| '/'; 'E'; 'e' |]) >= 0 then $"({magnitude})"
                        else magnitude
                    let variable =
                        if power = 0 then "" elif power = 1 then "λ"
                        elif unicode then "λ" + superscript power else $"λ^{power}"
                    yield negative, coefficient + variable ]
        match terms with
        | [] -> "0"
        | (negative, first) :: rest ->
            (if negative then minus else "") + first
            + (rest |> List.map (fun (n, t) -> (if n then $" {minus} " else " + ") + t) |> String.concat "")

    /// A product of monic factors from their coefficients and exponents in turn (ResultMatrix.Factors of m(λ)):
    /// "(λ - 2)^2(λ^2 + 1)", or with unicode "(λ − 2)²(λ² + 1)"; λ itself without parentheses (v0.7.0). With
    /// repeating, fractions show as repeating decimals.
    static member Factored(factors: string array, unicode: bool, repeating: bool) : string =
        ArgumentNullException.ThrowIfNull(factors)
        if factors.Length = 0 || factors.Length % 2 = 1 then invalidArg (nameof factors) "Each factor needs an exponent."
        factors
        |> Array.chunkBySize 2
        |> Array.map (fun pair ->
            let coefficients = pair[0].Split(' ') |> Array.map (fun c -> if repeating then ExactFormat.ToRepeating(c, ExactFormat.DefaultMaxDigits) else c)
            let body = match ExactFormat.Polynomial(coefficients, unicode) with "λ" -> "λ" | text -> $"({text})"
            if pair[1] = "1" then body
            elif unicode then body + (pair[1] |> String.map (fun c -> "⁰¹²³⁴⁵⁶⁷⁸⁹"[int c - int '0']))
            else $"{body}^{pair[1]}")
        |> String.concat ""

    /// The formula of A^k (name "A^k") or e^A (name "e^A") from its terms (ResultMatrix.Factors), one for each
    /// eigenvalue or complex pair: "3^k G1 + C(k,1) 3^(k-1) N1", "e^2 (G1 + N1 + N1^2/2!) + G2",
    /// "e^(1/2) (cos(√3/2) X1 - √3 sin(√3/2) Y1)" (v0.7.0). A term is "i λ s" (the number of the eigenvalue, its text
    /// and its largest block: N^s = 0) or "i a b r" (e^A only: the pair a ± bi, and the root r taken out of Y, "1"
    /// for none). With repeating, fractions show as repeating decimals.
    static member MatrixFunction(name: string, terms: string array, repeating: bool) : string =
        ArgumentNullException.ThrowIfNull(terms)
        let shown (cell: string) = if repeating then ExactFormat.ToRepeating(cell, ExactFormat.DefaultMaxDigits) else cell
        let grouped (cell: string) = if cell |> Seq.forall Char.IsAsciiDigit then cell else $"({cell})"
        let nilpotent (i: string) j = if j = 1 then $"N{i}" else $"N{i}^{j}"
        let exponential a = match a with "0" -> "" | "1" -> "e " | _ -> $"e^{grouped (shown a)} "
        terms
        |> Array.map (fun term ->
            match name, term.Split(' ') with
            | "A^k", [| i; value; size |] ->
                let basis = grouped (shown value)
                [ for j in 0 .. int size - 1 ->
                    if j = 0 then $"{basis}^k G{i}" else $"C(k,{j}) {basis}^(k-{j}) {nilpotent i j}" ]
                |> String.concat " + "
            | "e^A", [| i; value; size |] ->
                let sum = [ for j in 0 .. int size - 1 -> if j = 0 then $"G{i}" elif j = 1 then nilpotent i 1 else $"{nilpotent i j}/{j}!" ]
                let text = String.concat " + " sum
                if value = "0" || sum.Length = 1 then exponential value + text else $"{exponential value}({text})"
            | "e^A", [| i; real; imaginary; root |] ->
                let b = shown imaginary
                let factor = if root = "1" then "" else root + " "
                let text = $"cos({b}) X{i} - {factor}sin({b}) Y{i}"
                if real = "0" then text else $"{exponential real}({text})"
            | _ -> invalidArg (nameof terms) "Unknown term.")
        |> String.concat " + "

    /// Writes an exact result cell ("7/3", "-1/3", "1/8", "5") as a decimal with the period in parentheses
    /// ("2.(3)", "-0.(3)", "0.125", "5"). Anything that is not an integer or a fraction comes back unchanged, and
    /// so does a fraction whose non-repeating part plus period would exceed maxDigits digits: compare the result
    /// with the input to tell. Long division only, never factorization, so the cost is at most maxDigits steps
    /// however large the denominator: 1/d = 0.(…) needs the remainder to come back to the one after the
    /// non-repeating part, which it must, as the part after the factors 2 and 5 is purely periodic.
    static member ToRepeating(cell: string, maxDigits: int) : string =
        ArgumentNullException.ThrowIfNull(cell)
        ArgumentOutOfRangeException.ThrowIfLessThan(maxDigits, 1)
        let slash = cell.IndexOf '/'
        let parse (text: string) =
            match BigInteger.TryParse(text.Trim(), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture) with
            | true, value -> ValueSome value
            | _ -> ValueNone
        if slash < 0 then cell
        else
            match parse (cell.Substring(0, slash)), parse (cell.Substring(slash + 1)) with
            | ValueSome n, ValueSome d when not d.IsZero ->
                let divisor = BigInteger.GreatestCommonDivisor(n, d) * BigInteger(d.Sign)
                let n, d = n / divisor, d / divisor
                if d.IsOne then n.ToString(CultureInfo.InvariantCulture)
                else
                    // Non-repeating length p = max(exponent of 2, exponent of 5) in d; stop counting past the limit.
                    let twos = BigInteger.TrailingZeroCount d
                    let mutable fives = 0
                    let mutable rest = d
                    while fives <= maxDigits && (rest % BigInteger(5)).IsZero do
                        rest <- rest / BigInteger(5)
                        fives <- fives + 1
                    if twos > BigInteger(maxDigits) || fives > maxDigits then cell
                    else
                        let p = max (int twos) fives
                        let mutable remainder = BigInteger.Zero
                        let whole = BigInteger.DivRem(BigInteger.Abs n, d, &remainder)
                        let digits = StringBuilder()
                        let next () =
                            let scaled = remainder * BigInteger(10)
                            let mutable left = BigInteger.Zero
                            let digit = BigInteger.DivRem(scaled, d, &left)
                            remainder <- left
                            digits.Append(char (int '0' + int digit)) |> ignore
                        for _ in 1 .. p do next ()
                        let sign = if n.Sign < 0 then "-" else ""
                        let head = sign + whole.ToString(CultureInfo.InvariantCulture) + "."
                        if remainder.IsZero then head + digits.ToString()
                        else
                            let start = remainder
                            let mutable period = 0
                            let mutable closed = false
                            while not closed && p + period < maxDigits do
                                next ()
                                period <- period + 1
                                closed <- remainder = start
                            if not closed then cell
                            else head + digits.ToString(0, p) + "(" + digits.ToString(p, period) + ")"
            | _ -> cell
