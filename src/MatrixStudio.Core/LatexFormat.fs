namespace MatrixStudio.Core

open System
open System.Text
open System.Text.RegularExpressions

/// The amsmath environment a matrix is written in. vmatrix is left out on purpose: it means a determinant.
type LatexEnvironment =
    /// Square brackets, as the app shows matrices.
    | BMatrix = 0
    /// Parentheses.
    | PMatrix = 1

/// How LatexFormat writes matrices.
type LatexOptions() =
    let mutable maxRows = 20
    let mutable maxColumns = 10
    member val Environment = LatexEnvironment.BMatrix with get, set
    /// Exact fractions as repeating decimals (2.\overline{3}) where ExactFormat.ToRepeating can, otherwise \frac.
    member val RepeatingDecimals = false with get, set
    /// Rows shown before a larger matrix is shortened with \vdots: 2 to 64.
    member _.MaxRows
        with get () = maxRows
        and set (value: int) =
            ArgumentOutOfRangeException.ThrowIfLessThan(value, 2)
            ArgumentOutOfRangeException.ThrowIfGreaterThan(value, 64)
            maxRows <- value
    /// Columns shown before a wider matrix is shortened with \cdots: 2 to 10 (amsmath's default MaxMatrixCols,
    /// so the output compiles without \setcounter).
    member _.MaxColumns
        with get () = maxColumns
        and set (value: int) =
            ArgumentOutOfRangeException.ThrowIfLessThan(value, 2)
            ArgumentOutOfRangeException.ThrowIfGreaterThan(value, 10)
            maxColumns <- value

/// LaTeX for results and matrices, shared by the GUI and the CLI. Only the cell formats Core itself writes are
/// accepted (integers, fractions, repeating decimals, floating-point display values with an exponent, ∞, complex
/// eigenvalues, NaN); anything else raises ArgumentException, so no input text ever reaches the output. The output
/// is ASCII only, with English comments, and needs nothing but amsmath.
[<AbstractClass; Sealed>]
type LatexFormat private () =
    static let options = RegexOptions.NonBacktracking ||| RegexOptions.CultureInvariant
    // A decimal number as Core writes it (and as numeric input cells may be written): optional sign, digits with
    // an optional point, optional exponent.
    static let unsigned = @"(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?"
    static let number = "[+-]?" + unsigned
    static let decimal = Regex($"^{number}$", options)
    static let fraction = Regex(@"^([+-]?)([0-9]+)/([+-]?)([0-9]+)$", options)
    static let periodic = Regex(@"^([+-]?)([0-9]+)\.([0-9]*)\(([0-9]+)\)$", options)
    static let complex = Regex($"^({number})([+-])({unsigned})i$", options)
    static let operations = Collections.Generic.HashSet<string>(MatrixEngine.Operations, StringComparer.Ordinal)
    static let scalarOperations =
        set [ "trace"; "determinant"; "rank"; "condition"; "norm"; "norm-frobenius"; "norm-1"; "norm-2"; "norm-inf"
              "dot"; "length"; "angle" ]

    static let version =
        let v = typeof<LatexFormat>.Assembly.GetName().Version
        $"{v.Major}.{v.Minor}.{v.Build}"

    // The cell itself is not echoed: it could be anything, and messages end up in logs and the UI.
    static let notANumber () = ArgumentException("A cell is not a number Matrix Studio can write as LaTeX.")

    /// "+1.50E-005" → "1.50 \times 10^{-5}"; "-.5" → "-0.5"; "7." → "7".
    static let decimalLatex (text: string) =
        let sign, body =
            if text.StartsWith('-') then "-", text.Substring 1
            elif text.StartsWith('+') then "", text.Substring 1
            else "", text
        let e = body.IndexOfAny([| 'e'; 'E' |])
        let mantissa, exponent = if e < 0 then body, None else body.Substring(0, e), Some(body.Substring(e + 1))
        let mantissa = if mantissa.StartsWith('.') then "0" + mantissa else mantissa
        let mantissa = if mantissa.EndsWith('.') then mantissa.TrimEnd('.') else mantissa
        match exponent with
        | None -> sign + mantissa
        | Some power ->
            let negative = power.StartsWith('-')
            let digits = power.TrimStart('+', '-').TrimStart('0')
            let digits = if digits = "" then "0" else digits
            $"""{sign}{mantissa} \times 10^{{{(if negative then "-" else "")}{digits}}}"""

    static let fractionLatex (m: Match) =
        let numerator, denominator = m.Groups[2].Value, m.Groups[4].Value
        if denominator.TrimStart('0') = "" then raise (notANumber ())
        let negative = (m.Groups[1].Value = "-") <> (m.Groups[3].Value = "-")
        let sign = if negative && numerator.TrimStart('0') <> "" then "-" else ""
        $"{sign}\\frac{{{numerator}}}{{{denominator}}}"

    static let repeatingLatex (m: Match) =
        let sign = if m.Groups[1].Value = "-" then "-" else ""
        $"{sign}{m.Groups[2].Value}.{m.Groups[3].Value}\\overline{{{m.Groups[4].Value}}}"

    static let complexLatex (m: Match) =
        let imaginary = decimalLatex m.Groups[3].Value
        // "2 \times 10^{-3}\,i" keeps the unit apart from the power; "1i" is written "i".
        let unit = if imaginary.Contains("\\times") then "\\,i" else "i"
        let imaginary = if imaginary = "1" then "" else imaginary
        let real = decimalLatex m.Groups[1].Value
        // A zero real part (0, -0, 0.0, 0E+00) is left out: "0-1i" → "-i".
        if real.TrimStart('-') |> Seq.forall (fun c -> c = '0' || c = '.') then
            let sign = if m.Groups[2].Value = "-" then "-" else ""
            $"{sign}{imaginary}{unit}"
        else $"{real} {m.Groups[2].Value} {imaginary}{unit}"

    static let name (output: string) =
        match output with
        | "result" -> None
        | "solution" -> Some "x"
        | "null-space" -> Some "N"
        | "Σ" -> Some "\\Sigma"
        | "Vᵀ" -> Some "V^{\\mathsf{T}}"
        | "λ" -> Some "\\lambda"
        | "P" | "L" | "U" | "Q" | "R" | "V" | "A" | "B" -> Some output
        | _ -> raise (ArgumentException("The output name has no LaTeX form."))

    static let modeText (mode: ArithmeticMode) =
        match mode with
        | ArithmeticMode.Exact -> "exact"
        | ArithmeticMode.Float -> "float"
        | _ -> raise (ArgumentException("Unknown arithmetic mode."))

    static let checkOperation (operation: string) =
        if isNull operation || not (operations.Contains operation) then raise (ArgumentException("Unknown operation."))

    static let size (cells: string array array) =
        if isNull cells || cells.Length = 0 || isNull cells[0] || cells[0].Length = 0 then
            raise (ArgumentException("A non-empty matrix is required."))
        if cells |> Array.exists (fun row -> isNull row || row.Length <> cells[0].Length) then
            raise (ArgumentException("Matrix rows must have the same length."))
        cells.Length, cells[0].Length

    /// "64 x 64" or "64 x 64 (shown 20 x 10)".
    static let dimensions (cells: string array array) (o: LatexOptions) =
        let rows, columns = size cells
        let shownRows, shownColumns = min rows o.MaxRows, min columns o.MaxColumns
        if shownRows = rows && shownColumns = columns then $"{rows} x {columns}"
        else $"{rows} x {columns} (shown {shownRows} x {shownColumns})"

    static let isScalar operation (output: ResultMatrix) =
        scalarOperations.Contains operation && output.Name = "result" && output.Display.Length = 1 && output.Display[0].Length = 1

    /// The comment line naming an output, then its LaTeX ("L = \begin{bmatrix} … \end{bmatrix}").
    static let outputLines operation (output: ResultMatrix) (o: LatexOptions) =
        ArgumentNullException.ThrowIfNull output
        if isScalar operation output then
            [ "% scalar"; LatexFormat.Cell(output.Display[0][0], o.RepeatingDecimals) ]
        else
            let label = name output.Name
            let comment =
                match output.Name with
                | "null-space" -> "% N: null-space basis, " + dimensions output.Display o
                | _ -> "% " + defaultArg label "result" + ": " + dimensions output.Display o
            let body = LatexFormat.Matrix(output.Display, o)
            [ comment; (match label with Some l -> $"{l} = {body}" | None -> body) ]

    static let header operation (mode: ArithmeticMode) (detail: string) =
        "% Matrix Studio " + version + ": " + operation + detail + ", " + modeText mode

    static let snippet (lines: string seq) = String.Join("\n", lines) + "\n"

    static let statusPattern = Regex(@"^[a-z-]{1,40}$", options)
    /// " (unique)" for a result with a status (solve, least squares); Core's statuses are short ASCII words.
    static let statusText (result: CalculationResult) =
        if statusPattern.IsMatch result.Status then " (" + result.Status + ")" else ""

    static let document (head: string) (parts: (string * string) list) =
        let sb = StringBuilder()
        sb.Append(head).Append('\n')
          .Append("\\documentclass{article}\n\\usepackage{amsmath}\n\\begin{document}\n") |> ignore
        for comment, body in parts do
            sb.Append(comment).Append("\n\\[\n").Append(body).Append("\n\\]\n") |> ignore
        sb.Append("\\end{document}\n").ToString()

    /// One cell as LaTeX: "-7/3" → "-\frac{7}{3}", "2.(3)" → "2.\overline{3}", "1.5E-05" → "1.5 \times 10^{-5}",
    /// "∞" → "\infty", "1.5-2i" → "1.5 - 2i". With repeating, a fraction becomes a decimal when
    /// ExactFormat.ToRepeating can write it within its default limit. Anything else raises ArgumentException.
    static member Cell(cell: string, repeating: bool) : string =
        if isNull cell then raise (ArgumentNullException(nameof cell))
        let text = cell.Trim()
        if text.Length = 0 || text.Length > 20_000 then raise (notANumber ())
        let shown =
            if repeating && fraction.IsMatch text then ExactFormat.ToRepeating(text, ExactFormat.DefaultMaxDigits) else text
        match shown with
        | "∞" | "+∞" -> "\\infty"
        | "-∞" -> "-\\infty"
        | "NaN" -> "\\text{NaN}"
        | _ ->
            let m = fraction.Match shown
            if m.Success then fractionLatex m
            else
                let m = periodic.Match shown
                if m.Success then repeatingLatex m
                elif decimal.IsMatch shown then decimalLatex shown
                else
                    let m = complex.Match shown
                    if m.Success then complexLatex m else raise (notANumber ())

    /// A matrix as one amsmath environment, shortened beyond options.MaxRows × options.MaxColumns: the first
    /// MaxColumns − 2 columns, \cdots, the last column; the first MaxRows − 2 rows, a row of \vdots, the last row;
    /// \ddots where the two meet.
    static member Matrix(cells: string array array, options: LatexOptions) : string =
        ArgumentNullException.ThrowIfNull options
        let rows, columns = size cells
        let pick count limit =
            if count <= limit then [| for i in 0 .. count - 1 -> Some i |]
            else Array.append [| for i in 0 .. limit - 3 -> Some i |] [| None; Some(count - 1) |]
        let rowPicks, columnPicks = pick rows options.MaxRows, pick columns options.MaxColumns
        let environment = if options.Environment = LatexEnvironment.PMatrix then "pmatrix" else "bmatrix"
        let lines =
            rowPicks |> Array.map (fun row ->
                columnPicks
                |> Array.map (fun column ->
                    match row, column with
                    | Some r, Some c -> LatexFormat.Cell(cells[r][c], options.RepeatingDecimals)
                    | Some _, None -> "\\cdots"
                    | None, Some _ -> "\\vdots"
                    | None, None -> "\\ddots")
                |> String.concat " & ")
        $"\\begin{{{environment}}}\n" + String.Join(" \\\\\n", lines) + $"\n\\end{{{environment}}}"

    /// A snippet for one result output: a comment line, then the output (named, as "L = …", except a plain result).
    /// A scalar result (determinant, rank, …) is written as the number alone.
    static member Output(output: ResultMatrix, operation: string, mode: ArithmeticMode, options: LatexOptions) : string =
        ArgumentNullException.ThrowIfNull options
        checkOperation operation
        ArgumentNullException.ThrowIfNull output
        let detail = if isScalar operation output then "" else ", " + dimensions output.Display options
        let lines = outputLines operation output options
        snippet (header operation mode detail :: List.tail lines)

    /// A snippet with every output of a result, each after its own comment line, separated by blank lines.
    static member Result(result: CalculationResult, operation: string, mode: ArithmeticMode, options: LatexOptions) : string =
        ArgumentNullException.ThrowIfNull result
        ArgumentNullException.ThrowIfNull options
        checkOperation operation
        let status = statusText result
        if result.Outputs.Length = 1 then
            let output = result.Outputs[0]
            let detail = status + (if isScalar operation output then "" else ", " + dimensions output.Display options)
            snippet (header operation mode detail :: List.tail (outputLines operation output options))
        else
            let parts = result.Outputs |> Array.map (fun output -> snippet (outputLines operation output options))
            let empty = if parts.Length = 0 then "% no outputs\n" else ""
            header operation mode status + "\n" + empty + String.Join("\n", parts)

    /// A snippet for an input matrix ("A = …"). The cells must already be numbers (MatrixFiles.ToNumericCells).
    static member Input(cells: string array array, operand: string, mode: ArithmeticMode, options: LatexOptions) : string =
        ArgumentNullException.ThrowIfNull options
        if operand <> "A" && operand <> "B" then raise (ArgumentException("The operand must be A or B."))
        let body = LatexFormat.Matrix(cells, options)
        snippet [ "% Matrix Studio " + version + ": matrix " + operand + ", " + dimensions cells options + ", " + modeText mode
                  operand + " = " + body ]

    /// A complete document (article class, amsmath) with one display per output.
    static member Document(result: CalculationResult, operation: string, mode: ArithmeticMode, options: LatexOptions) : string =
        ArgumentNullException.ThrowIfNull result
        ArgumentNullException.ThrowIfNull options
        checkOperation operation
        let parts =
            [ for output in result.Outputs ->
                  match outputLines operation output options with
                  | [ comment; body ] -> comment, body
                  | _ -> failwith "unreachable" ]
        document (header operation mode (statusText result)) parts

    /// A complete document with one result output.
    static member Document(output: ResultMatrix, operation: string, mode: ArithmeticMode, options: LatexOptions) : string =
        ArgumentNullException.ThrowIfNull output
        ArgumentNullException.ThrowIfNull options
        checkOperation operation
        let detail = if isScalar operation output then "" else ", " + dimensions output.Display options
        match outputLines operation output options with
        | [ comment; body ] -> document (header operation mode detail) [ comment, body ]
        | _ -> failwith "unreachable"

    /// A complete document with an input matrix ("A = …").
    static member Document(cells: string array array, operand: string, mode: ArithmeticMode, options: LatexOptions) : string =
        let lines = LatexFormat.Input(cells, operand, mode, options).TrimEnd('\n').Split('\n')
        let head = lines[0]
        let body = String.Join("\n", lines[1..])
        document head [ "% " + operand + ": " + dimensions cells options, body ]
