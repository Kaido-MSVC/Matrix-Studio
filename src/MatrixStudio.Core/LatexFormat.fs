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
/// is ASCII only, with English comments, and needs nothing but amsmath; a document of a v0.7.0 operation also graphicx,
/// when a matrix is too wide for the smaller font sizes (see LatexFit).
/// A piece of a v0.5.0 step title: Core's fixed English words, or a formula (math mode).
type internal StepPart =
    | Words of string
    | Formula of string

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
    // v0.6.0 radicals as Radical.format writes them: "(1+√5)/2", "2-√2", "-√3/3", "±i", "(1-i√3)/2", "2i√3".
    static let root = @"([0-9]*)(?:√([0-9]+)|i(?:√([0-9]+))?)"
    static let radicalParenthesized = Regex($@"^\((-?[0-9]+)([+\-±]){root}\)/([0-9]+)$", options)
    static let radicalWithInteger = Regex($@"^(-?[0-9]+)([+\-±]){root}$", options)
    static let radicalAlone = Regex($@"^([\-±]?){root}(?:/([0-9]+))?$", options)
    // λ − c as Core writes the diagonal of λI − A: "λ", "λ-2", "λ+1/2", "λ-2.5".
    static let linear = Regex(@"^λ(?:([+-])([^+\-].*))?$", options)
    static let operations = Collections.Generic.HashSet<string>(MatrixEngine.Operations, StringComparer.Ordinal)

    /// The LaTeX of each output name Core writes (besides "result", which has none), and the start of its comment
    /// line (before the size) when that is not "<LaTeX>: ". Only these names can be written: the table is the
    /// whitelist.
    static let outputNames =
        dict [ "solution", ("x", None)
               "null-space", ("N", Some "N: null-space basis, ")
               "Σ", ("\\Sigma", None)
               "Vᵀ", ("V^{\\mathsf{T}}", None)
               "λ", ("\\lambda", None)
               "P", ("P", None); "L", ("L", None); "U", ("U", None); "Q", ("Q", None); "R", ("R", None)
               "V", ("V", None); "A", ("A", None); "B", ("B", None)
               // v0.6.0 characteristic polynomial and exact eigen (written as polynomials: see polynomialOutput).
               "p(λ)", ("p(\\lambda)", Some "p(\\lambda) = det(\\lambda I - A), ")
               "alg", ("\\operatorname{alg}", Some "\\operatorname{alg}: algebraic multiplicities, ")
               "geo", ("\\operatorname{geo}", Some "\\operatorname{geo}: geometric multiplicities, ")
               "λ≈", ("\\tilde{\\lambda}", Some "\\tilde{\\lambda}: approximate roots of the factors q_k, ")
               "D", ("D", None)
               // v0.5.0 subspaces and bases (report section 3).
               "rank", ("\\operatorname{rank}(A)", None)
               "nullity", ("\\operatorname{nullity}(A)", None)
               "C(A)", ("C(A)", Some "C(A): column-space basis (pivot columns of A), ")
               "R(A)", ("R(A)", Some "R(A): row-space basis (nonzero rows of RREF), ")
               "N(A)", ("N(A)", Some "N(A): null-space basis, ")
               "N(Aᵀ)", ("N(A^{\\mathsf{T}})", Some "N(A^T): left null-space basis, ")
               "coefficients", ("c", None)
               "basis", ("\\mathcal{B}", None)
               "pivot-columns", ("p", Some "p: pivot columns (1-based), ")
               "[v]_B", ("[\\mathbf{v}]_{\\mathcal{B}}", None)
               "P(B→C)", ("P_{\\mathcal{B} \\to \\mathcal{C}}", None)
               // v0.5.0 minors, cofactors and Cramer's rule; M[i,j] and C[i,j] are matched by entryName below.
               "cofactors", ("C", Some "C: cofactor matrix, ")
               "adj(A)", ("\\operatorname{adj}(A)", None)
               "det(A)", ("\\det(A)", None)
               "det(A_i)", ("D", Some "D: det(A_1), ..., det(A_n), ")
               "terms", ("t", Some "t: terms a_{ij} C_{ij} of the expansion, ")
               // v0.7.0 quadratic forms; inertia is written as a tuple (see outputLinesWith).
               "inertia", ("(n_+, n_-, n_0)", Some "inertia, ")
               "signature", ("n_+ - n_-", None)
               "Δ", ("\\Delta", Some "\\Delta: leading principal minors, ")
               "m(λ)", ("m(\\lambda)", Some "m(\\lambda): minimal polynomial, ")
               // v0.7.0 Jordan form; J is written with its blocks ruled off (see jordanLatex).
               "J", ("J", None)
               "blocks", ("\\operatorname{blocks}", Some "\\operatorname{blocks}: Jordan block sizes, one row for each eigenvalue, ")
               // v0.7.0 matrix functions, written as formulas (see functionLatex); G1, N1, X1 and Y1 … are matched by
               // spectralName below.
               "A^k", ("A^{k}", None)
               "e^A", ("e^{A}", None)
               // v0.8.0 exact Gram–Schmidt and QR: the squared lengths of the columns of V.
               "‖v‖²", ("\\lVert \\mathbf{v} \\rVert^{2}", Some "\\lVert v \\rVert^2: squared lengths of the columns of V, ")
               // v0.8.0 exact least squares: the projection of b, the error and its squared length.
               "p", ("p", Some "p = A x: projection of b onto C(A), ")
               "e", ("e", Some "e = b - p: error, ")
               "‖e‖²", ("\\lVert e \\rVert^{2}", Some "\\lVert e \\rVert^2: squared length of each column of e, ")
               // v0.8.0 exact SVD when σ² are not all rational.
               "σ²", ("\\sigma^{2}", Some "\\sigma^2: squared singular values (eigenvalues of A^T A), ")
               "σ²≈", ("\\tilde{\\sigma}^{2}", Some "\\tilde{\\sigma}^2: approximate squared singular values, ")
               // v0.9.0: the outputs of a case.
               "ref", ("\\operatorname{ref}(A)", Some "ref(A): a row echelon form, ")
               "rref", ("\\operatorname{rref}(A)", Some "rref(A): reduced row echelon form, ")
               "inverse", ("A^{-1}", Some "A^{-1}: inverse, ") ]

    /// M[i,j] and C[i,j] (minor), 1-based, up to two digits each: "M_{1,2}".
    static let entryName = Regex(@"^([MC])\[([0-9]{1,2}),([0-9]{1,2})\]$", RegexOptions.CultureInvariant)
    /// v0.6.0: the eigenspace E1 … E32 ("E_{\lambda_{1}}") and the unsplit factor q1(λ) … ("q_{1}(\lambda)").
    static let eigenspaceName = Regex(@"^E([1-9][0-9]?)$", RegexOptions.CultureInvariant)
    static let factorName = Regex(@"^q([1-9][0-9]?)\(λ\)$", RegexOptions.CultureInvariant)
    /// v0.7.0: the matrices of the formulas of A^k and e^A.
    static let spectralName = Regex(@"^([GNXY])([1-9][0-9]?)$", RegexOptions.CultureInvariant)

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

    /// "√5" → "\sqrt{5}", "2i" → "2i", "i√3" → "i\sqrt{3}" (groups: coefficient, d, m of i√m).
    static let rootLatex (m: Match) (first: int) =
        let coefficient = m.Groups[first].Value
        let d, im = m.Groups[first + 1], m.Groups[first + 2]
        if d.Success then $"{coefficient}\\sqrt{{{d.Value}}}"
        elif im.Success then $"{coefficient}i\\sqrt{{{im.Value}}}"
        else coefficient + "i"

    static let signLatex (sign: string) = match sign with "±" -> "\\pm" | s -> s

    /// A radical cell: "(1+√5)/2" → "\frac{1 + \sqrt{5}}{2}", "-√3/3" → "-\frac{\sqrt{3}}{3}", "±i" → "\pm i".
    static let radicalLatex (text: string) =
        let denominator (g: Group) = if g.Success && g.Value.TrimStart('0') = "" then raise (notANumber ())
        let m = radicalParenthesized.Match text
        if m.Success then
            denominator m.Groups[6]
            Some $"\\frac{{{m.Groups[1].Value} {signLatex m.Groups[2].Value} {rootLatex m 3}}}{{{m.Groups[6].Value}}}"
        else
            let m = radicalWithInteger.Match text
            if m.Success then Some $"{m.Groups[1].Value} {signLatex m.Groups[2].Value} {rootLatex m 3}"
            else
                let m = radicalAlone.Match text
                if not m.Success then None
                else
                    denominator m.Groups[5]
                    let sign = match m.Groups[1].Value with "" -> "" | "-" -> "-" | _ -> "\\pm "
                    let r = rootLatex m 2
                    Some (if m.Groups[5].Success then $"{sign}\\frac{{{r}}}{{{m.Groups[5].Value}}}" else sign + r)

    /// The LaTeX name of an eigenspace or an unsplit factor, if the output is one.
    static let eigenName (output: string) =
        if isNull output then None
        else
            let e = eigenspaceName.Match output
            if e.Success then Some ($"E_{{\\lambda_{{{e.Groups[1].Value}}}}}", $"E_{{\\lambda_{{{e.Groups[1].Value}}}}}: eigenspace basis, ")
            else
                let q = factorName.Match output
                if q.Success then Some ($"q_{{{q.Groups[1].Value}}}(\\lambda)", $"q_{{{q.Groups[1].Value}}}(\\lambda): a factor of p(\\lambda) left unsplit, ")
                else
                    let m = spectralName.Match output
                    if not m.Success then None
                    else
                        let i = m.Groups[2].Value
                        let latex = $"{m.Groups[1].Value}_{{{i}}}"
                        let meaning =
                            match m.Groups[1].Value with
                            | "G" -> $"projection onto the generalized eigenspace of \\lambda_{{{i}}}"
                            | "N" -> $"nilpotent part (A - \\lambda_{{{i}}} I) G_{{{i}}}"
                            | _ -> $"for the complex pair of \\lambda_{{{i}}}"
                        Some (latex, $"{latex}: {meaning}, ")

    /// The LaTeX name of an output and the start of its comment line ("result": no name, "result: ").
    static let name (output: string) =
        if output = "result" then None, "result: "
        elif output = "power" then None, "power: "   // the exponent is not part of a result
        else
            let found, entry = if isNull output then false, (null, None) else outputNames.TryGetValue output
            let entryMatch = if found || isNull output then null else entryName.Match output
            if found then
                let latex, comment = entry
                Some latex, defaultArg comment (latex + ": ")
            elif not (isNull entryMatch) && entryMatch.Success then
                let latex = $"{entryMatch.Groups[1].Value}_{{{entryMatch.Groups[2].Value},{entryMatch.Groups[3].Value}}}"
                Some latex, latex + ": "
            else
                match eigenName output with
                | Some (latex, comment) -> Some latex, comment
                | None -> raise (ArgumentException("The output name has no LaTeX form."))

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

    static let isScalar operation (output: ResultMatrix) = MatrixEngine.IsScalarOutput(operation, output)

    /// Rows and columns shown: all of them when full, otherwise the options' limits.
    static let shownSize (cells: string array array) (o: LatexOptions) full =
        let rows, columns = size cells
        if full then rows, columns else min rows o.MaxRows, min columns o.MaxColumns

    /// The rows and columns shown (None: the dots in place of those left out) and the lines "a & b & c" of a matrix,
    /// each cell as entry row column writes it.
    static let matrixLinesOf (entry: int -> int -> string) (cells: string array array) (o: LatexOptions) full =
        let rows, columns = size cells
        let pick count limit =
            if full || count <= limit then [| for i in 0 .. count - 1 -> Some i |]
            else Array.append [| for i in 0 .. limit - 3 -> Some i |] [| None; Some(count - 1) |]
        let rowPicks, columnPicks = pick rows o.MaxRows, pick columns o.MaxColumns
        let lines =
            rowPicks |> Array.map (fun row ->
                columnPicks
                |> Array.map (fun column ->
                    match row, column with
                    | Some r, Some c -> entry r c
                    | Some _, None -> "\\cdots"
                    | None, Some _ -> "\\vdots"
                    | None, None -> "\\ddots")
                |> String.concat " & ")
        rowPicks, columnPicks, lines

    static let matrixLines (cells: string array array) (o: LatexOptions) full =
        matrixLinesOf (fun r c -> LatexFormat.Cell(cells[r][c], o.RepeatingDecimals)) cells o full

    static let isApproximate (cell: string) = not (isNull cell) && cell.TrimStart().StartsWith '≈'

    /// "\tilde{\lambda}_{3}": the approximation in row 3 of the output λ.
    static let approximateName (index: int) = $"\\tilde{{\\lambda}}_{{{index}}}"

    /// For each diagonal entry of J the row of its eigenvalue in the output λ (from 1). The algebraic multiplicities
    /// tell; for J alone (null) a new eigenvalue starts where the entry changes.
    static let eigenvalueRows (cells: string array array) (multiplicities: int array) =
        if not (isNull multiplicities) && Array.sum multiplicities = cells.Length then
            multiplicities |> Array.mapi (fun i count -> Array.replicate count (i + 1)) |> Array.concat
        else
            let mutable row = 1
            Array.init cells.Length (fun k ->
                if k > 0 && cells[k][k] <> cells[k - 1][k - 1] then row <- row + 1
                row)

    /// J of the Jordan form with rules between its blocks: a block ends where the entry right of the diagonal is 0. A
    /// diagonal J is a plain matrix, and no rule is drawn next to the dots of a shortened one. With rows (see
    /// eigenvalueRows) the approximate eigenvalues are written by name.
    static let jordanLatexOf (rows: int array) (cells: string array array) (o: LatexOptions) full =
        let n, columns = size cells
        if n <> columns then raise (ArgumentException("A square matrix is required."))
        let entry r c =
            if not (isNull rows) && r = c && isApproximate (cells[r][c]) then approximateName rows[r]
            else LatexFormat.Cell(cells[r][c], o.RepeatingDecimals)
        let rowPicks, columnPicks, lines = matrixLinesOf entry cells o full
        let ends i = cells[i][i + 1] = "0"
        let parentheses = o.Environment = LatexEnvironment.PMatrix
        if Seq.forall ends (seq { 0 .. n - 2 }) then
            let environment = if parentheses then "pmatrix" else "bmatrix"
            $"\\begin{{{environment}}}\n" + String.Join(" \\\\\n", lines) + $"\n\\end{{{environment}}}"
        else
            /// Whether a rule follows the k-th row or column shown.
            let rule (picks: int option array) k =
                k + 1 < picks.Length && (match picks[k], picks[k + 1] with Some i, Some _ -> ends i | _ -> false)
            let spec = columnPicks |> Array.mapi (fun k _ -> if rule columnPicks k then "c|" else "c") |> String.concat ""
            let body =
                lines |> Array.mapi (fun k line ->
                    line + (if k = lines.Length - 1 then "" elif rule rowPicks k then " \\\\ \\hline\n" else " \\\\\n"))
                |> String.concat ""
            let left, right = if parentheses then "\\left(", "\\right)" else "\\left[", "\\right]"
            $"{left}\\begin{{array}}{{{spec}}}\n{body}\n\\end{{array}}{right}"

    static let jordanLatex cells o full = jordanLatexOf null cells o full

    /// J with its approximate eigenvalues by name, and the text below it that says where their values are, for a J
    /// too wide for the page; None without an approximate eigenvalue. where: "above", "in the result", or null for a
    /// document of J alone, which then lists the values itself.
    static let namedJordan (cells: string array array) (multiplicities: int array) (o: LatexOptions) full (where: string) =
        if not (Seq.exists (fun i -> isApproximate (cells[i][i])) (seq { 0 .. cells.Length - 1 })) then None
        else
            let rows = eigenvalueRows cells multiplicities
            let name = "\\tilde{\\lambda}_{i}"
            let note =
                if isNull where then
                    let values =
                        Array.mapi (fun i row -> row, cells[i][i]) rows
                        |> Array.filter (snd >> isApproximate)
                        |> Array.distinctBy fst
                        |> Array.map (fun (row, cell) -> $"{approximateName row} & {LatexFormat.Cell(cell, false)}")
                    $"The entries \\({name}\\) are approximate eigenvalues:\n\\[\n\\begin{{aligned}}\n" + String.Join(" \\\\\n", values) + "\n\\end{aligned}\n\\]"
                else $"The entries \\({name}\\) are the eigenvalues marked \\(\\approx\\): row \\(i\\) of \\(\\lambda\\) {where}."
            Some (jordanLatexOf rows cells o full, note)

    /// A matrix as LaTeX. Full writes every cell; otherwise a matrix beyond MaxRows × MaxColumns is shortened (see
    /// LatexFormat.Matrix). A full matrix with 0 < split < columns is written as an array with a bar after column
    /// split, inside \left[ \right] (or parentheses for pmatrix): an augmented matrix [A | B].
    static let matrixLatex (cells: string array array) (o: LatexOptions) full split =
        let _, columns = size cells
        let _, _, lines = matrixLines cells o full
        let body = String.Join(" \\\\\n", lines)
        let parentheses = o.Environment = LatexEnvironment.PMatrix
        if full && split > 0 && split < columns then
            let left, right = if parentheses then "\\left(", "\\right)" else "\\left[", "\\right]"
            let spec = String('c', split) + "|" + String('c', columns - split)
            $"{left}\\begin{{array}}{{{spec}}}\n{body}\n\\end{{array}}{right}"
        else
            let environment = if parentheses then "pmatrix" else "bmatrix"
            $"\\begin{{{environment}}}\n{body}\n\\end{{{environment}}}"

    /// Whether a coefficient cell is zero ("0", "-0", "0/5", "0.0E+00").
    static let isZeroCell (cell: string) =
        let m = fraction.Match cell
        if m.Success then m.Groups[2].Value.TrimStart('0') = ""
        else decimal.IsMatch cell && (Double.Parse(cell, Globalization.CultureInfo.InvariantCulture) = 0.0)

    /// A polynomial from its coefficient cells, highest power first: "\lambda^{3} - 6\lambda^{2} + 11\lambda - 6"; a
    /// coefficient 1 is left out, a fraction is \frac, one with a space (an exponent) in \left( \right).
    static let polynomialIn (letter: string) (cells: string array) repeating =
        if isNull cells || cells.Length = 0 then raise (ArgumentException("The step has no value."))
        let d = cells.Length - 1
        let terms =
            [ for i in 0 .. d do
                let cell = if isNull cells[i] then raise (notANumber ()) else cells[i].Trim()
                let variable = match d - i with 0 -> "" | 1 -> letter | k -> $"{letter}^{{{k}}}"
                match Expression.tryResult cell with
                // v0.9.0: a coefficient with a parameter, "- (k + 1)\lambda"; the last one term by term.
                | Some (name, value) when Parametric.isPolynomial value ->
                    let negative = value.Numerator[0].Numerator.Sign < 0
                    let single = (value.Numerator |> Array.filter (fun c -> not c.IsZero)).Length = 1
                    if i = d then
                        let text = LatexFormat.Cell(cell, false)
                        yield negative, (if negative then text.Substring 1 else text)
                    else
                        let body = LatexFormat.Cell(Parametric.polynomialText name (if negative then (Parametric.negate value).Numerator else value.Numerator), false)
                        yield negative, (if single then body elif body.Contains "\\frac" then $"\\left({body}\\right)" else $"({body})") + variable
                | _ when isZeroCell cell -> ()
                | _ ->
                    let power = d - i
                    let negative = cell.StartsWith('-')
                    let magnitude = LatexFormat.Cell((if negative || cell.StartsWith('+') then cell.Substring 1 else cell), repeating)
                    if magnitude.StartsWith('-') then raise (notANumber ())
                    let coefficient =
                        if power = 0 then magnitude
                        elif magnitude = "1" then ""
                        elif magnitude.Contains(' ') then $"\\left({magnitude}\\right)"
                        else magnitude
                    yield negative, coefficient + variable ]
        match terms with
        | [] -> "0"
        | (negative, first) :: rest ->
            (if negative then "-" else "") + first
            + (rest |> List.map (fun (n, t) -> (if n then " - " else " + ") + t) |> String.concat "")

    /// A polynomial in λ: p(λ) and its factors.
    static let polynomialLatex cells repeating = polynomialIn "\\lambda" cells repeating

    /// The parameter: "k", "\lambda".
    static let parameterName (name: string) =
        if not (Expression.isParameterName name) then raise (ArgumentException("Unknown parameter."))
        if name = "λ" then "\\lambda" else name

    static let noRealRootPattern = Regex(@"^([0-9a-zλ^+-]+) has no real root, so it is never 0 for real ([a-zλ])\.$", RegexOptions.CultureInvariant ||| RegexOptions.NonBacktracking)

    /// Polynomials in the parameter, expanded, and factors one after the other.
    static let expandedLatex (name: string) (p: Rational[]) = polynomialIn (parameterName name) (p |> Array.map string) false
    static let integerLatex (name: string) (p: Numerics.BigInteger[]) = polynomialIn (parameterName name) (p |> Array.map string) false
    static let factorsLatex (name: string) (items: (Numerics.BigInteger[] * int)[]) =
        items |> Array.map (fun (p, e) ->
            (if Parametric.isVariable p then parameterName name else "(" + integerLatex name p + ")") + (if e = 1 then "" else $"^{{{e}}}"))
        |> String.concat ""

    /// A value with a parameter (v0.9.0): a polynomial, or \frac with factored numerator and denominator. Its
    /// coefficients stay fractions, as in text output.
    static let parametricLatex (name: string) (f: RationalFunction) =
        if Parametric.isPolynomial f then expandedLatex name f.Numerator
        else
            let parts = Parametric.factored Threading.CancellationToken.None f
            let product (c: Numerics.BigInteger) (items: (Numerics.BigInteger[] * int)[]) =
                match items with
                | [| p, 1 |] when c.IsOne -> integerLatex name p
                | _ ->
                    let body = factorsLatex name items
                    if body = "" then string c elif c.IsOne then body else string c + body
            let top, bottom = product parts.TopConstant parts.TopFactors, product parts.BottomConstant parts.BottomFactors
            (if parts.Negative then "-" else "") + $"\\frac{{{top}}}{{{bottom}}}"

    /// A polynomial written as a product (Parametric.factoredText): "-\frac{1}{2}k(k - 1)^{2}". Text that is neither that
    /// nor a cell raises ArgumentException.
    static let productLatex (text: string) =
        match Expression.tryProduct text with
        | None -> LatexFormat.Cell(text, false)
        | Some (name, value) ->
            let parts = Parametric.factored Threading.CancellationToken.None value
            if not (Parametric.isFactorable parts) then expandedLatex name value.Numerator
            else
                let constant =
                    if not parts.BottomConstant.IsOne then $"\\frac{{{parts.TopConstant}}}{{{parts.BottomConstant}}}"
                    elif parts.TopConstant.IsOne then ""
                    else string parts.TopConstant
                (if parts.Negative then "-" else "") + constant + factorsLatex name parts.TopFactors

    /// "(-\infty, 2]" (v0.9.0); with \left and \right around fractions.
    static let bracketed lowerClosed (low: string) (high: string) upperClosed =
        let left, right = (if lowerClosed then "[" else "("), (if upperClosed then "]" else ")")
        if low.Contains "\\frac" || high.Contains "\\frac" then $"\\left{left}{low}, {high}\\right{right}" else $"{left}{low}, {high}{right}"
    static let intervalLatex (interval: ParameterInterval) repeating =
        let cell text = LatexFormat.Cell(text, repeating)
        bracketed interval.LowerClosed (cell interval.Lower) (cell interval.Upper) interval.UpperClosed

    /// When a case applies: "k \neq 1,\ k \neq -2", "k = 1", "k^{3} - k - 1 = 0 \ (k \approx 1.324717957)" (v0.9.0).
    static let caseCondition (parameter: string) repeating (item: ParameterCase) =
        let letter = parameterName parameter
        let cell text = LatexFormat.Cell(text, repeating)
        match item.Kind with
        | "value" -> $"{letter} = {cell item.Value}"
        | "roots" ->
            let roots = item.Approximate |> Array.map cell |> String.concat ",\\ "
            $"{cell item.Polynomial} = 0 \\ ({letter} \\approx {roots})"
        | "general" ->
            item.Excluded |> Array.map (fun x -> if x.Contains parameter then $"{cell x} \\neq 0" else $"{letter} \\neq {cell x}") |> String.concat ",\\ "
        | "interval" -> $"{letter} \\in {intervalLatex item.Interval repeating}"
        | _ -> raise (ArgumentException("Unknown kind of case."))

    /// The statuses of a case, as they are written in running text.
    static let caseStatuses = set [ "invertible"; "singular"; "unique"; "infinite"; "inconsistent"; "independent"; "dependent" ]
    static let caseStatus (item: ParameterCase) =
        if item.Status = "dependent" && item.Outputs.Length = 2 && item.Outputs[1].Name = "coefficients" then
            // One relation is shown; with a nullity above 1 there are others.
            let nullity = item.Outputs[1].Cells.Length - int (item.Outputs[0].Cells[0].[0])
            if nullity > 1 then $"dependent, one of {nullity} independent relations" else item.Status
        elif item.Status = "" || caseStatuses.Contains item.Status then item.Status
        else raise (ArgumentException("Unknown status."))

    /// Whether every case is one number (the rank), so that they fit one formula (casesLatex).
    static let isRankByCases operation = operation = "rank"

    /// "\operatorname{rank}(A) = \begin{cases} 3, & k \neq 1,\ k \neq -2 \quad \text{(invertible)} \\ … \end{cases}": the
    /// cases of a result that is one number in each (v0.9.0).
    static let casesLatex (parameter: string) (cases: ParameterCase array) repeating =
        let cell text = LatexFormat.Cell(text, repeating)
        let condition = caseCondition parameter repeating
        let lines =
            cases |> Array.map (fun item ->
                match item.Outputs with
                | [| output |] when output.Name = "rank" ->
                    let status = match caseStatus item with "" -> "" | status -> $" \\quad \\text{{({status})}}"
                    let rank = output.Display[0][0]
                    $"{cell rank}, & {condition item}{status}"
                | _ -> raise (ArgumentException("Unknown outputs of a case.")))
        "\\operatorname{rank}(A) = \\begin{cases}\n" + String.Join(" \\\\\n", lines) + "\n\\end{cases}"

    /// Whether the cases are those of quadratic-form: intervals and values that cover the real line (v0.9.0).
    static let isLine (result: CalculationResult) =
        not (isNull result.Cases) && result.Cases |> Array.exists (fun item -> item.Kind = "interval")

    /// "positive definite" from a class of quadratic-form.
    static let className status =
        match status with
        | "positive-definite" | "negative-definite" | "positive-semidefinite" | "negative-semidefinite" | "indefinite" | "zero" -> status.Replace('-', ' ')
        | _ -> raise (ArgumentException("Unknown status."))

    /// "x^{\mathsf{T}} A x \text{ is } \begin{cases} \text{positive definite}, & k \in (-2, 2) \\ … \end{cases}".
    static let lineLatex (result: CalculationResult) repeating =
        let condition = caseCondition result.Parameters[0] repeating
        match result.Cases with
        | [| item |] -> $"x^{{\\mathsf{{T}}}} A x \\text{{ is {className item.Status} for every real }} {parameterName result.Parameters[0]}"
        | cases ->
            let lines = cases |> Array.map (fun item -> $"\\text{{{className item.Status}}}, & {condition item}")
            "x^{\\mathsf{T}} A x \\text{ is } \\begin{cases}\n" + String.Join(" \\\\\n", lines) + "\n\\end{cases}"

    /// ExactFormat.DefiniteSummary as running text: "Positive definite for $k \in (-2, 2)$.", one line each.
    static let summaryLines (result: CalculationResult) repeating =
        if not (isLine result) then [||]
        else
            let letter = parameterName result.Parameters[0]
            [| for status in [ "positive-definite"; "negative-definite" ] do
                 let found = result.Cases |> Array.filter (fun item -> item.Status = status)
                 let where =
                     if found.Length = 0 then $"no real ${letter}$"
                     elif result.Cases.Length = 1 then $"every real ${letter}$"
                     else $"${letter} \\in " + (found |> Array.map (fun item -> intervalLatex item.Interval repeating) |> String.concat " \\cup ") + "$"
                 let name = className status
                 yield $"{Char.ToUpperInvariant name[0]}{name.Substring 1} for {where}." |]

    /// "\Delta_2", "M_{\{1,3\}}": the name of a principal minor in the steps of quadratic-form.
    static let minorPattern = Regex(@"^(?:Δ([1-9])|M\{([1-9](?:,[1-9])*)\})$", options)
    static let minorName (name: string) =
        let m = minorPattern.Match(if isNull name then "" else name)
        if not m.Success then raise (ArgumentException("Unknown minor."))
        elif m.Groups[1].Success then "\\Delta_" + m.Groups[1].Value
        else "M_{\\{" + m.Groups[2].Value + "\\}}"

    /// The sign table of quadratic-form: the intervals and values in a row, the signs of each minor, the classes.
    static let signTable (step: CalculationStep) =
        let cells, labels = step.Snapshot.Display, step.Terminal
        if isNull labels || labels.Length <> cells.Length || cells.Length < 3 then raise (ArgumentException("The step has no table."))
        let header = cells[0]
        let cell text = LatexFormat.Cell(text, false)
        // Intervals and values alternate.
        let places =
            header |> Array.mapi (fun c text ->
                if c % 2 = 1 then cell text
                else
                    let low = if c = 0 then "-\\infty" else cell header[c - 1]
                    let high = if c = header.Length - 1 then "\\infty" else cell header[c + 1]
                    bracketed false low high false)
        let row label (items: string[]) = label + " & " + String.Join(" & ", items)
        let sign text = match text with "+" | "-" | "0" -> text | _ -> raise (ArgumentException("Unknown sign."))
        let form text = match text with "PD" | "ND" | "PSD" | "NSD" | "I" | "0" -> $"\\text{{{text}}}" | _ -> raise (ArgumentException("Unknown status."))
        let last = cells.Length - 1
        let signs = [| for r in 1 .. last - 1 -> row (minorName labels[r]) (cells[r] |> Array.map sign) |]
        $"\\begin{{array}}{{c|{String('c', header.Length)}}}\n{row (parameterName labels[0]) places} \\\\ \\hline\n"
        + String.Join(" \\\\\n", signs) + " \\\\ \\hline\n" + row "\\text{form}" (cells[last] |> Array.map form) + "\n\\end{array}"

    /// "$k^{2} + 1$ has no real root, so it is never 0 for real $k$." from Core's warning of v0.9.0; None for others.
    static let noRealRoot (warning: string) =
        let m = noRealRootPattern.Match(if isNull warning then "" else warning)
        if not m.Success then None
        else Some $"${LatexFormat.Cell(m.Groups[1].Value, false)}$ has no real root, so it is never 0 for real ${parameterName m.Groups[2].Value}$."

    /// A sum of cells times terms (1-based), in pieces a line can break between: "2y_1^{2}", "{} - \frac{3}{2}y_2^{2}".
    /// Zero cells are left out, as are coefficients 1 and -1; no term at all is "0".
    static let combinationLatex (cells: string array) (term: int -> string) repeating =
        let terms =
            [ for i in 0 .. cells.Length - 1 do
                let cell = if isNull cells[i] then raise (notANumber ()) else cells[i].Trim()
                if not (isZeroCell cell) then
                    let negative = cell.StartsWith('-')
                    let magnitude = LatexFormat.Cell((if negative then cell.Substring 1 else cell), repeating)
                    if magnitude.StartsWith('-') then raise (notANumber ())
                    yield negative, (if magnitude = "1" then "" else magnitude) + term (i + 1) ]
        match terms with
        | [] -> [ "0" ]
        | (negative, first) :: rest ->
            ((if negative then "-" else "") + first) :: (rest |> List.map (fun (n, t) -> (if n then "{} - " else "{} + ") + t))

    /// "y_1", "y_{12}".
    static let indexed (letter: string) (i: int) = if i < 10 then $"{letter}_{i}" else $"{letter}_{{{i}}}"

    /// Factors and exponents in turn ("1 -2", "2") as pieces: "\left(\lambda - 2\right)^{2}"; λ itself stays bare.
    static let factorsLatex (terminal: string array) repeating =
        if isNull terminal || terminal.Length = 0 || terminal.Length % 2 = 1 then raise (ArgumentException("The step has no factors."))
        [ for k in 0 .. 2 .. terminal.Length - 2 ->
            let body = polynomialLatex (terminal[k].Split(' ')) repeating
            let body = if body = "\\lambda" then body else $"\\left({body}\\right)"
            match Int32.TryParse(terminal[k + 1]) with
            | true, 1 -> body
            | true, m when m > 1 -> $"{body}^{{{m}}}"
            | _ -> raise (ArgumentException("A step row must be at least 1.")) ]

    /// The formula of A^k or e^A from its terms (see ExactFormat.MatrixFunction), in pieces a line can break between,
    /// each with its number of matrices: "3^{k} G_{1}", "{} + \binom{k}{1} 3^{k-1} N_{1}"; "e^{2} \left(G_{1} {} + N_{1}\right)",
    /// "{} + e^{…} \left(\cos(…) X_{2} {} - \sin(…) Y_{2}\right)". \left and \right must be in one piece, so a group
    /// of more than three matrices is closed by \right. at the end of a piece and opened again by \left. in the next;
    /// every such piece has a \frac, so the two parentheses have the same size.
    static let functionLatex (name: string) (terms: string array) repeating =
        if isNull terms || terms.Length = 0 then raise (ArgumentException("The step has no value."))
        let count (text: string) =
            match Int32.TryParse(text, Globalization.NumberStyles.None, Globalization.CultureInfo.InvariantCulture) with
            | true, v when v >= 1 && v <= 64 -> v
            | _ -> raise (ArgumentException("A step row must be at least 1."))
        let cell text = LatexFormat.Cell(text, repeating)
        let nilpotent i j = if j = 1 then $"N_{{{i}}}" else $"N_{{{i}}}^{{{j}}}"
        let exponential (a: string) = match a with "0" -> "" | "1" -> "e" | _ -> $"e^{{{cell a}}}"
        let pieces (term: string) =
            match name, term.Split(' ') with
            | "A^k", [| i; value; size |] ->
                let i, size = count i, count size
                let basis = if value |> Seq.forall Char.IsAsciiDigit then cell value else $"\\left({cell value}\\right)"
                [ for j in 0 .. size - 1 ->
                    (if j = 0 then $"{basis}^{{k}} G_{{{i}}}" else $"\\binom{{k}}{{{j}}} {basis}^{{k-{j}}} {nilpotent i j}"), 1 ]
            | "e^A", [| i; value; size |] ->
                let i, size = count i, count size
                let matrices =
                    [ for j in 0 .. size - 1 ->
                        if j = 0 then $"G_{{{i}}}" elif j = 1 then nilpotent i 1 else $"\\frac{{1}}{{{j}!}} {nilpotent i j}" ]
                if value = "0" then matrices |> List.map (fun matrix -> matrix, 1)
                elif size = 1 then [ exponential value + " " + matrices.Head, 1 ]
                else
                    let parts = matrices |> List.chunkBySize 3
                    parts |> List.mapi (fun k part ->
                        let inner = part |> String.concat " {} + "
                        (if k = 0 then exponential value + " \\left(" else "\\left. ") + inner
                        + (if k = parts.Length - 1 then "\\right)" else "\\right."), part.Length)
            | "e^A", [| i; real; imaginary; root |] ->
                let i, b = count i, $"\\left({cell imaginary}\\right)"
                let factor = if root = "1" then "" else cell root + " "
                let cosine, sine = $"\\cos{b} X_{{{i}}}", $"{{}} - {factor}\\sin{b} Y_{{{i}}}"
                if real = "0" then [ cosine, 1; sine, 1 ] else [ $"{exponential real} \\left({cosine} {sine}\\right)", 2 ]
            | _ -> raise (ArgumentException("Unknown step reading."))
        terms |> List.ofArray |> List.collect pieces
        |> List.mapi (fun k (piece, count) -> (if k = 0 || piece.StartsWith "{} -" then piece else "{} + " + piece), count)

    /// The pieces of a formula in lines of at most three matrices.
    static let formulaLines (pieces: (string * int) list) =
        (([], 0), pieces)
        ||> List.fold (fun (lines, used) (piece, count) ->
            match lines with
            | line :: rest when used + count <= 3 -> (line + " " + piece) :: rest, used + count
            | _ -> piece :: lines, count)
        |> fst |> List.rev

    /// p(λ), q1(λ) … and m(λ) are written as polynomials, not as a row of coefficients.
    static let isPolynomialOutput (name: string) = name = "p(λ)" || name = "m(λ)" || (not (isNull name) && factorName.IsMatch name)

    /// The comment line naming an output, then its LaTeX ("L = \begin{bmatrix} … \end{bmatrix}"). Full: no shortening.
    static let outputLinesWith full operation (output: ResultMatrix) (o: LatexOptions) =
        ArgumentNullException.ThrowIfNull output
        if isPolynomialOutput output.Name && not (isNull output.Display) && output.Display.Length = 1 && not (isNull output.Display[0]) then
            let label, commentLabel = name output.Name
            let degree = output.Display[0].Length - 1
            let expanded = polynomialLatex output.Display[0] o.RepeatingDecimals
            let body =
                // v0.9.0: p(λ) with a parameter also as a product, the only p(λ) with factors.
                if output.Name = "p(λ)" && not (isNull output.Factors) then
                    let product = factorsLatex output.Factors o.RepeatingDecimals |> String.concat ""
                    $"\\begin{{aligned}}\n{label.Value} & = {expanded} \\\\\n & = {product}\n\\end{{aligned}}"
                else $"{label.Value} = {expanded}"
            [ "% " + commentLabel + $"degree {degree}"; body ]
        elif output.Name = "inertia" && not (isNull output.Display) && output.Display.Length = 1 && not (isNull output.Display[0]) then
            let label, _ = name output.Name
            let counts = output.Display[0] |> Array.map (fun cell -> LatexFormat.Cell(cell, false)) |> String.concat ", "
            [ "% inertia: positive, negative and zero coefficients"; $"{label.Value} = ({counts})" ]
        elif MatrixFiles.IsFormulaOutput output then
            let label, _ = name output.Name
            // Three terms a line, aligned at the left.
            let lines = functionLatex output.Name output.Factors o.RepeatingDecimals |> formulaLines
            let body =
                match lines with
                | [ line ] -> $"{label.Value} = {line}"
                | _ -> $"\\begin{{aligned}}\n{label.Value} = {{}} & " + String.Join(" \\\\\n & ", lines) + "\n\\end{aligned}"
            [ "% " + label.Value + ": formula"; body ]
        // v0.9.0: a determinant with a parameter, expanded and as a product.
        elif operation = "determinant" && not (isNull (ExactFormat.FactoredDeterminant output)) then
            [ "% scalar"; $"{LatexFormat.Cell(output.Display[0][0], false)} = {productLatex output.Factors[0]}" ]
        elif isScalar operation output then
            let value = LatexFormat.Cell(output.Display[0][0], o.RepeatingDecimals)
            // A named scalar (rank, nullity) among other outputs: "\operatorname{rank}(A) = 2". A scalar result alone
            // stays the bare number.
            match name output.Name with
            | Some label, _ -> [ "% scalar"; $"{label} = {value}" ]
            | None, _ -> [ "% scalar"; value ]
        else
            let label, commentLabel = name output.Name
            // D of quadratic-form is the column d_1 ... d_n, not a diagonal matrix.
            let commentLabel =
                if operation = "quadratic-form" && output.Name = "D" then "D: coefficients d_i of q = d_1 y_1^2 + ... + d_n y_n^2 (x = Py), "
                else commentLabel
            let shape = if full then (let r, c = size output.Display in $"{r} x {c}") else dimensions output.Display o
            let comment = "% " + commentLabel + shape
            let body = if output.Name = "J" then jordanLatex output.Display o full else matrixLatex output.Display o full 0
            // v0.9.0: fractions with the parameter in display size, unless the matrix must shrink then. They are about 24 pt
            // high, so their rows need more room.
            let isFunction cell = match Expression.tryResult cell with Some (_, f) -> not (Parametric.isPolynomial f) | None -> false
            let body =
                if not (output.Display |> Array.exists (Array.exists isFunction)) then body
                else
                    let larger = body.Replace("\\frac", "\\dfrac").Replace(" \\\\\n", " \\\\[8pt]\n")
                    if LatexFit.fits ((match label with Some l -> l + " = " | None -> "") + larger) then larger else body
            [ comment; (match label with Some l -> $"{l} = {body}" | None -> body) ]

    static let outputLines operation output o = outputLinesWith false operation output o

    /// The cases of a result with matrices, for a document (v0.9.0): the comment lines of each display with the heading of
    /// a case before its first one, and the display's body (null for a case without outputs).
    static let caseParts full operation (result: CalculationResult) (o: LatexOptions) : (string * string) list =
        [ for i, item in Array.indexed result.Cases do
              let condition = caseCondition result.Parameters[0] o.RepeatingDecimals item
              let status = match caseStatus item with "" -> "" | status -> ": " + status
              let heading = $"\n\\paragraph{{Case {i + 1}}} {{\\raggedright \\({condition}\\){status}\\par}}"
              if item.Outputs.Length = 0 then yield heading, null
              for j, output in Array.indexed item.Outputs do
                  match outputLinesWith (full output) operation output o with
                  | [ comment; body ] -> yield (if j = 0 then heading + "\n" + comment else comment), body
                  | _ -> failwith "unreachable" ]

    /// The lines of one output, or of the complex conjugates of one eigenvalue: "G_{2} = \overline{G_{1}}, \quad …"
    /// (v0.7.0, see MatrixFiles.ReportedOutputs).
    static let groupLines full operation (group: ResultMatrix array) (o: LatexOptions) =
        if isNull group[0].ConjugateOf then outputLinesWith (full group[0]) operation group[0] o
        else
            let label item = (fst (name item)).Value
            [ "% " + (group |> Array.map (fun item -> label item.Name) |> String.concat ", ") + ": entry by entry the complex conjugate"
              group |> Array.map (fun item -> $"{label item.Name} = \\overline{{{label item.ConjugateOf}}}") |> String.concat ", \\quad " ]

    /// The operations whose documents shrink wide matrices (LatexFit). Older ones stay as they were.
    static let fitted = Collections.Generic.HashSet<string>([| "quadratic-form"; "min-poly"; "jordan"; "power-formula"; "matrix-exp"; "projection-matrix"; "ldlt"; "orth-diag" |], StringComparer.Ordinal)
    /// The v0.8.0 exact modes of older operations: fitted and stretched in exact mode only, so their floating-point
    /// documents stay as they were.
    static let fittedExact = Collections.Generic.HashSet<string>(Array.concat [ Orthogonal.operations; LeastSquares.operations; [| "cholesky"; "svd" |] ], StringComparer.Ordinal)
    static let isFitted operation mode = fitted.Contains operation || (mode = ArithmeticMode.Exact && fittedExact.Contains operation)

    /// Whether a matrix has an entry with a parameter (v0.9.0). Cells of other results never read as one.
    static let holdsParameter (cells: string array array) =
        not (isNull cells) && cells |> Array.exists (Array.exists (fun cell -> (Expression.tryResult cell).IsSome))

    /// A display, and whether it needs graphicx. fit: whether a wide matrix shrinks. named: what to write instead when the body is too wide even for the
    /// smallest font size, and the text below it (see namedJordan). parameter: the result has one, so a matrix that is
    /// too wide is written in blocks of columns and a long formula in lines (v0.9.0).
    static let displayed fit parameter (body: string) (named: (string * string) option) =
        if parameter then LatexFit.displayParameter body
        elif fit then
            match LatexFit.display body, named with
            | (_, true), Some (body, note) ->
                let text, scaled = LatexFit.display body
                text + "\n" + note, scaled
            | shown, _ -> shown
        else "\\[\n" + body + "\n\\]", false

    /// The same J with names for its approximate eigenvalues, when the output is one.
    static let namedOutput (output: ResultMatrix) multiplicities (o: LatexOptions) full where =
        if output.Name <> "J" then None
        else namedJordan output.Display multiplicities o full where |> Option.map (fun (body, note) -> "J = " + body, note)

    /// The algebraic multiplicities among the outputs of jordan (null without them).
    static let multiplicities (result: CalculationResult) =
        match result.Outputs |> Array.tryFind (fun output -> output.Name = "alg") with
        | Some output when output.Display |> Array.forall (fun row -> row.Length = 1) -> output.Display |> Array.map (fun row -> int row[0])
        | _ -> null

    static let graphicx = "\\usepackage{graphicx}\n"

    /// Text Matrix Studio writes itself (step labels, warnings) inside \text{}: letters, digits, space and . , : ; ( ) -
    static let plainText = Regex(@"^[A-Za-z0-9 .,:;()\-]*$", options)
    static let checkedText (text: string) limit =
        if isNull text || text.Length = 0 || text.Length > limit || not (plainText.IsMatch text) then
            raise (ArgumentException("The text has characters LaTeX output does not allow."))
        text

    /// "R_1", "C_{12}".
    static let lineName (letter: string) (index: int) =
        if index < 1 then raise (ArgumentException("A step row must be at least 1."))
        indexed letter index
    static let rowName (row: int) = lineName "R" row

    /// −v for LaTeX v that starts with a minus: every term of a sum changes its sign, "-k^{2} + 1" to "k^{2} - 1". Signs
    /// inside braces or parentheses belong to one term.
    static let opposite (latex: string) =
        let text = Text.StringBuilder()
        let mutable depth = 0
        for i in 1 .. latex.Length - 1 do
            match latex[i] with
            | '{' | '(' -> depth <- depth + 1
            | '}' | ')' -> depth <- depth - 1
            | _ -> ()
            let isOperator = depth = 0 && latex[i - 1] = ' ' && i + 1 < latex.Length && latex[i + 1] = ' '
            text.Append(match latex[i] with
                        | '+' when isOperator -> '-'
                        | '-' when isOperator -> '+'
                        | c -> c) |> ignore
        text.ToString()

    /// "R_3 \leftarrow R_3 - 2R_1", from the multiple as LaTeX. A multiple with a minus in front turns the minus into a
    /// plus, and changes all its signs.
    static let subtraction (target: string) (source: string) (value: string) =
        let sign, magnitude = if value.StartsWith('-') then "+", opposite value else "-", value
        let multiple =
            if magnitude = "1" then ""
            elif magnitude.Contains(' ') then $"\\left({magnitude}\\right) "
            else magnitude
        $"{target} \\leftarrow {target} {sign} {multiple}{source}"

    /// A number after an operator: in \left( \right) when it is negative or has a space (an exponent, a complex value).
    static let operand (latex: string) =
        if latex.StartsWith('-') || latex.Contains(' ') then $"\\left({latex}\\right)" else latex

    /// A report matrix is written in full when it fits a step snapshot; larger inputs and results are shortened.
    static let fullCells = 256
    static let fits (cells: string array array) = let r, c = size cells in r * c <= fullCells

    /// The formulas in Core's warnings; λ≈ is written as the output of that name is.
    static let warningFormulas =
        dict [ "×", "\\times"
               "(A + Aᵀ)/2", "(A + A^{\\mathsf{T}})/2"
               "p(λ)", "p(\\lambda)"
               "q(λ)", "q(\\lambda)"
               "λ≈", "\\tilde{\\lambda}"
               "λ", "\\lambda"
               "k ≥", "k \\geq"
               "0^0 = 1", "0^{0} = 1"
               "Aᵀ(b − Ax) = 0", "A^{\\mathsf{T}}(b - Ax) = 0"
               // v0.8.0 exact SVD.
               "σ²", "\\sigma^{2}"
               "AᵀA", "A^{\\mathsf{T}} A"
               "Σ", "\\Sigma"
               "Vᵀ", "V^{\\mathsf{T}}" ]
    /// One of the formulas above, the longer ones first.
    static let warningFormula =
        let alternatives = warningFormulas.Keys |> Seq.sortByDescending _.Length |> Seq.map Regex.Escape |> String.concat "|"
        Regex($"({alternatives})", options)

    /// A warning from Core in text mode, with its formulas in $ $; anything else must be plain text.
    static let warningLatex (warning: string) =
        match noRealRoot warning with
        | Some text -> text
        | None ->
            if isNull warning || warning.Length = 0 || warning.Length > 200 then
                raise (ArgumentException("The text has characters LaTeX output does not allow."))
            // Split keeps the captured formulas, at the odd places.
            warningFormula.Split warning
            |> Array.mapi (fun i part ->
                if i % 2 = 1 then "$" + warningFormulas[part] + "$"
                elif part = "" then part
                else checkedText part 200)
            |> String.concat ""

    static let header operation (mode: ArithmeticMode) (detail: string) =
        "% Matrix Studio " + version + ": " + operation + detail + ", " + modeText mode

    /// The table of a rank sequence (v0.7.0) with what each row is: k, the rank, the numbers of blocks.
    static let rankTable (step: CalculationStep) (kinds: string array) =
        let i = if step.FreeIndex < 1 then raise (ArgumentException("A step row must be at least 1.")) else step.FreeIndex
        let power =
            match step.Kind, step.Reading with
            | StepKind.MinimalExponent, _ -> $"f_{{{i}}}(A)^{{k}}"
            | _, "ranks" -> $"N_{{{i}}}^{{k}}"
            | _ -> $"q_{{{i}}}(A)^{{k}}"
        let label kind =
            match kind with
            | "k" -> "k"
            | "rank" -> $"\\operatorname{{rank}} {power}"
            | "at-least" -> "\\text{blocks of size } \\geq k"
            | _ -> "\\text{blocks of size } = k"
        let cells = step.Snapshot.Display
        let rows = cells |> Array.mapi (fun r row -> label kinds[r] + " & " + (row |> Array.map (fun cell -> LatexFormat.Cell(cell, false)) |> String.concat " & "))
        let spec = "l|" + String('c', cells[0].Length)
        $"\\begin{{array}}{{{spec}}}\n{rows[0]} \\\\ \\hline\n" + String.Join(" \\\\\n", rows[1..]) + "\n\\end{array}"

    static let snippet (lines: string seq) = String.Join("\n", lines) + "\n"

    static let statusPattern = Regex(@"^[a-z-]{1,40}$", options)
    /// " (unique)" for a result with a status (solve, least squares); Core's statuses are short ASCII words.
    static let statusText (result: CalculationResult) =
        if statusPattern.IsMatch result.Status then " (" + result.Status + ")" else ""

    /// The LaTeX names of a result's parameters; [||] without one (v0.9.0).
    static let parametersOf (result: CalculationResult) = if isNull result.Parameters then [||] else result.Parameters |> Array.map parameterName
    /// statusText, then ", parameter k" for the comment line.
    static let headText (result: CalculationResult) =
        statusText result + (parametersOf result |> Array.map (fun name -> ", parameter " + name) |> String.concat "")

    /// Whether a document stretches its rows: a v0.6.0 operation (char-poly, eigen) with a matrix holding \frac or
    /// \sqrt (exact eigenvalues and eigenvectors). Floating-point eigen writes decimals and never does.
    static let stretches (operation: string) mode parameter (parts: (string * string) list) =
        (parameter || operation = "eigen" || operation = "char-poly" || operation = "quadratic-form" || operation = "jordan"
         || operation = "power-formula" || operation = "matrix-exp" || (mode = ArithmeticMode.Exact && fittedExact.Contains operation))
        && parts |> List.exists (fun (_, body) -> not (isNull body) && (body.Contains("matrix}") || body.Contains("{array}")) && (body.Contains("\\frac") || body.Contains("\\dfrac") || body.Contains("\\sqrt")))

    /// A complete document. stretch adds \renewcommand{\arraystretch}{1.4} (as in reports), so \frac and \sqrt in
    /// adjacent matrix rows do not touch; only the v0.6.0 outputs ask for it, older documents stay as they were.
    static let document fit parameter (head: string) (stretch: bool) (parts: (string * string) list) (named: (string * string) option) =
        let shown =
            parts |> List.map (fun (comment, body) ->
                if isNull body then comment, ("", false) else
                comment, displayed fit parameter body (if body.StartsWith("J = ", StringComparison.Ordinal) then named else None))
        let sb = StringBuilder()
        sb.Append(head).Append('\n').Append("\\documentclass{article}\n\\usepackage{amsmath}\n") |> ignore
        if shown |> List.exists (fun (_, (_, scaled)) -> scaled) then sb.Append graphicx |> ignore
        if stretch then sb.Append("\\renewcommand{\\arraystretch}{1.4}\n") |> ignore
        sb.Append("\\begin{document}\n") |> ignore
        for comment, (display, _) in shown do
            sb.Append(comment).Append('\n') |> ignore
            if display <> "" then sb.Append(display).Append('\n') |> ignore
        sb.Append("\\end{document}\n").ToString()

    /// One cell as LaTeX: "-7/3" → "-\frac{7}{3}", "2.(3)" → "2.\overline{3}", "1.5E-05" → "1.5 \times 10^{-5}",
    /// "∞" → "\infty", "1.5-2i" → "1.5 - 2i", "(1/2)k^2-1" → "\frac{1}{2}k^{2} - 1" (v0.9.0).
    /// With repeating, a fraction becomes a decimal when ExactFormat.ToRepeating can write it within its default limit.
    /// Anything else raises ArgumentException.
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
                    if m.Success then complexLatex m
                    else
                        match radicalLatex shown with
                        | Some latex -> latex
                        | None ->
                            // v0.6.0: "≈1.3247" (λ≈) and λ − c (the diagonal of λI − A).
                            if shown.StartsWith('≈') && shown.Length > 1 && shown[1] <> '≈' then
                                // A parameter is exact: no approximate value has one.
                                if (Expression.tryResult (shown.Substring 1)).IsSome then raise (notANumber ())
                                "\\approx " + LatexFormat.Cell(shown.Substring 1, false)
                            else
                                let m = linear.Match shown
                                // v0.9.0: λ − aᵢᵢ with the parameter, "λ-k-1": every term keeps its own sign.
                                let rest =
                                    if shown.Length > 2 && shown[0] = 'λ' && (shown[1] = '-' || shown[1] = '+') then Expression.tryResult (shown.Substring(1).TrimStart '+')
                                    else None
                                if rest.IsSome then
                                    let name, value = rest.Value
                                    let text = parametricLatex name value
                                    if name = "λ" || not (Parametric.isPolynomial value) then raise (notANumber ())
                                    if text.StartsWith '-' then "\\lambda - " + text.Substring 1 else "\\lambda + " + text
                                elif not m.Success then
                                    match Expression.tryResult shown with
                                    | Some (name, value) -> parametricLatex name value
                                    | None -> raise (notANumber ())
                                elif not m.Groups[1].Success then "\\lambda"
                                else
                                    let constant = LatexFormat.Cell(m.Groups[2].Value, repeating)
                                    let constant = if constant.Contains(' ') then $"\\left({constant}\\right)" else constant
                                    $"\\lambda {m.Groups[1].Value} {constant}"

    /// A matrix as one amsmath environment, shortened beyond options.MaxRows × options.MaxColumns: the first
    /// MaxColumns − 2 columns, \cdots, the last column; the first MaxRows − 2 rows, a row of \vdots, the last row;
    /// \ddots where the two meet.
    static member Matrix(cells: string array array, options: LatexOptions) : string =
        ArgumentNullException.ThrowIfNull options
        matrixLatex cells options false 0

    /// Text inside \text{}: only letters, digits, spaces and . , : ; ( ) - (1 to 80 characters), so nothing LaTeX
    /// would read as a command can pass. Anything else raises ArgumentException; the text is never echoed.
    static member StepText(text: string) : string = "\\text{" + checkedText text 80 + "}"

    /// What a step did, in math mode: "R_1 \leftrightarrow R_2", "R_2 \div 3", "R_3 \leftarrow R_3 - 2R_1",
    /// "c_{1,2} \leftarrow \sum_{k} a_{1,k} b_{k,2}", or a label as \text{Start}. A negative multiple turns the
    /// minus into a plus ("R_3 \leftarrow R_3 + 5R_2"), as the row operation reads.
    static member Step(step: CalculationStep, repeating: bool) : string =
        ArgumentNullException.ThrowIfNull step
        let factor () =
            if isNull step.Factor then raise (ArgumentException("The step has no factor."))
            LatexFormat.Cell(step.Factor, repeating)
        match step.Kind with
        | StepKind.Text -> LatexFormat.StepText step.Description
        | StepKind.SwapRows -> rowName step.Row + " \\leftrightarrow " + rowName step.SourceRow
        | StepKind.DivideRow -> rowName step.Row + " \\div " + operand (factor ())
        | StepKind.SubtractRowMultiple -> subtraction (rowName step.Row) (rowName step.SourceRow) (factor ())
        | StepKind.ProductCell ->
            if step.Row < 1 || step.Column < 1 then raise (ArgumentException("A step row must be at least 1."))
            $"c_{{{step.Row},{step.Column}}} \\leftarrow \\sum_{{k}} a_{{{step.Row},k}} b_{{k,{step.Column}}}"
        | StepKind.ReadBasis
        | StepKind.CofactorCell
        | StepKind.CofactorTerm
        | StepKind.ReplaceColumn
        | StepKind.CharPolyTerm
        | StepKind.SyntheticDivision
        | StepKind.QuadraticRoots
        | StepKind.Diagonalize
        | StepKind.Congruence
        | StepKind.MinimalExponent
        | StepKind.JordanRanks
        | StepKind.JordanChain
        | StepKind.SpectralTerm
        | StepKind.GramSchmidt
        | StepKind.LeastSquares
        | StepKind.FullRank
        | StepKind.SymmetricFactor
        | StepKind.OrthogonalDiagonal
        | StepKind.SingularValue
        | StepKind.ParameterCase
        | StepKind.Substitution -> LatexFormat.MathParts(LatexFormat.ReadingParts(step, repeating))
        | _ -> raise (ArgumentException("Unknown step kind."))

    /// A step's title in a report, in text mode: \(Step\) for the row operations and labels (unchanged since
    /// v0.4.0); the v0.5.0 steps as words with their formulas in separate \( \), so long titles can break.
    static member StepHeading(step: CalculationStep, repeating: bool) : string =
        ArgumentNullException.ThrowIfNull step
        match step.Kind with
        | StepKind.ReadBasis
        | StepKind.CofactorCell
        | StepKind.CofactorTerm
        | StepKind.ReplaceColumn
        | StepKind.CharPolyTerm
        | StepKind.SyntheticDivision
        | StepKind.QuadraticRoots
        | StepKind.Diagonalize
        | StepKind.Congruence
        | StepKind.MinimalExponent
        | StepKind.JordanRanks
        | StepKind.JordanChain
        | StepKind.SpectralTerm
        | StepKind.GramSchmidt
        | StepKind.LeastSquares
        | StepKind.FullRank
        | StepKind.SymmetricFactor
        | StepKind.OrthogonalDiagonal
        | StepKind.SingularValue
        | StepKind.ParameterCase
        | StepKind.Substitution -> LatexFormat.TextParts(LatexFormat.ReadingParts(step, repeating))
        | _ -> "\\(" + LatexFormat.Step(step, repeating) + "\\)"

    /// The v0.5.0 steps as parts, from their structured fields only (never from Description): every number goes
    /// through Cell, every name through the output-name table, every reading is one of a fixed list, and the words
    /// are Core's own fixed English. Anything else raises ArgumentException. A long chain of equalities is split
    /// before each "=", so the report can break the line there.
    static member private ReadingParts(step: CalculationStep, repeating: bool) : StepPart list =
        let cell (text: string) =
            if isNull text then raise (ArgumentException("The step has no value."))
            LatexFormat.Cell(text, repeating)
        let index (i: int) = if i < 1 then raise (ArgumentException("A step row must be at least 1.")) else string i
        let at row column = $"{{{index row},{index column}}}"
        let numbers (values: int array) =
            if values.Length = 0 then raise (ArgumentException("The step has no columns."))
            values |> Array.map index |> String.concat ", "
        let space () =
            let found, entry = if isNull step.Space then false, (null, None) else outputNames.TryGetValue step.Space
            if found then fst entry
            else
                match eigenName step.Space with
                | Some (latex, _) when eigenspaceName.IsMatch step.Space -> latex
                | _ -> raise (ArgumentException("Unknown step space."))
        /// A coefficient list "1 -4 3" (a v0.6.0 structured value) as a polynomial in λ.
        let polynomial (text: string) =
            if isNull text then raise (ArgumentException("The step has no value."))
            polynomialLatex (text.Split(' ')) repeating
        let parenthesized (latex: string) = if latex.Contains(' ') || latex.StartsWith('-') then $"\\left({latex}\\right)" else latex
        /// x_{2} = 1, x_{4} = 0: the free variables, the one numbered FreeIndex set to 1, one formula each.
        let settings variable =
            let free = step.FreeColumns
            if not (Array.contains step.FreeIndex free) then raise (ArgumentException("The step has no free variable."))
            [ for i, g in Array.indexed free do
                  if i > 0 then Words ","
                  Formula $"{variable}_{{{index g}}} = {(if g = step.FreeIndex then 1 else 0)}" ]
        let unknown () = raise (ArgumentException("Unknown step reading."))
        match step.Kind with
        | StepKind.ReadBasis ->
            match step.Reading with
            | "pivot-columns" ->
                let p = numbers step.Pivots
                [ Words "Pivot columns"; Formula p; Formula "\\Rightarrow"; Formula (space () + " ="); Words "columns"; Formula p
                  Words "of"; Formula "A" ]
            | "nonzero-rows" ->
                [ Words "Nonzero rows"; Formula (numbers step.Pivots); Words "of the RREF"; Formula "\\Rightarrow"; Formula (space ()) ]
            | "free-variable" ->
                let name = space ()
                let variable = if step.Space = "N(Aᵀ)" then "y" else "x"
                let free = step.FreeColumns |> Array.map (fun g -> $"{variable}_{{{index g}}}") |> String.concat ", "
                let plural = if step.FreeColumns.Length = 1 then "Free variable" else "Free variables"
                [ Words plural; Formula free; Words ":" ] @ settings variable @ [ Formula ("\\Rightarrow \\mathbf{v} \\in " + name) ]
            | "zero-space" ->
                let name = space ()
                let what =
                    match step.Space with
                    | "N(A)" | "N(Aᵀ)" -> "No free variables"
                    | "R(A)" -> "No nonzero rows"
                    | _ -> "No pivot columns"
                [ Words what; Words ":"; Formula (name + " = \\{\\mathbf{0}\\}") ]
            | "integer" ->
                if isNull step.Factor then raise (ArgumentException("The step has no factor."))
                [ Formula (space ()); Words ", vector"; Formula (index step.FreeIndex); Words "scaled by"; Formula (cell step.Factor)
                  Words "to integer entries" ]
            | "independent" -> [ Words "Every column is a pivot column: linearly independent" ]
            | "dependent" ->
                [ Words "Column"; Formula (index step.FreeIndex); Words "is not a pivot column:" ] @ settings "x" @ [ Formula "\\Rightarrow c" ]
            | "in-span" ->
                [ Words "The last column is not a pivot column:"; Formula "\\mathbf{v} \\in \\operatorname{span}"; Formula "\\Rightarrow c" ]
            | "not-in-span" -> [ Words "The last column is a pivot column:"; Formula "\\mathbf{v} \\notin \\operatorname{span}" ]
            | "extend-basis" ->
                let k = step.Count
                let n = step.Snapshot.Display.Length
                let given =
                    if k = 1 then [ Words "Column 1 is the vector and columns" ]
                    else [ Words "Columns 1 to"; Formula (index k); Words "are the vectors and columns" ]
                let units =
                    step.Pivots |> Array.filter (fun c -> c > k) |> Array.map (fun c -> $"\\mathbf{{e}}_{{{c - k}}}")
                let added = if units.Length = 0 then Words "no unit vectors" else Formula (String.concat ", " units)
                given @ [ Formula (string (k + 1)); Words "to"; Formula (string (k + n)); Words "are"
                          Formula $"\\mathbf{{e}}_{{1}}, \\ldots, \\mathbf{{e}}_{{{n}}}"; Words "; pivot columns"
                          Formula (numbers step.Pivots); Formula "\\Rightarrow"; added ]
            | "shift" ->
                let k = index step.FreeIndex
                [ Formula (space ()); Words ":"; Formula $"A - \\lambda_{{{k}}} I"; Words ","
                  Formula $"\\lambda_{{{k}}} = {cell step.Value}" ]
            | "rref" ->
                [ Formula (space ()); Words ":"; Formula $"\\operatorname{{RREF}}(A - \\lambda_{{{index step.FreeIndex}}} I)" ]
            | "conjugate" ->
                let other = $"E_{{\\lambda_{{{index step.FreeIndex}}}}}"
                [ Formula (space ()); Formula $"= \\overline{{{other}}}"; Words "(conjugate entries:"; Formula "\\sqrt{d} \\to -\\sqrt{d})" ]
            | "coordinates" -> [ Words "Last column of the RREF"; Formula ("\\Rightarrow " + space ()) ]
            | "change-of-basis" ->
                [ Formula "\\operatorname{RREF}([C \\mid B])"; Formula "= [I \\mid P]"; Formula ("\\Rightarrow " + space ()) ]
            | _ -> unknown ()
        | StepKind.CofactorCell ->
            let ij = at step.Row step.Column
            let power = $"(-1)^{{{step.Row}+{step.Column}}}"
            [ Formula $"C_{ij}"; Formula $"= {power} M_{ij}"; Formula $"= {power} \\cdot {operand (cell step.Minor)}"
              Formula $"= {cell step.Value}" ]
        | StepKind.CofactorTerm ->
            let ij = at step.Row step.Column
            let head =
                if step.Depth = 1 then [ Formula $"a_{ij} C_{ij}" ]
                elif step.Depth > 1 then [ Words "Level"; Formula (string step.Depth); Words ":"; Formula $"m_{ij} C_{ij}" ]
                else raise (ArgumentException("The step has no depth."))
            let minor =
                match step.Terminal with
                | null -> operand (cell step.Minor)
                | [| p; q; r; s |] ->
                    let v text = operand (cell text)
                    $"\\left({v p} \\cdot {v s} - {v q} \\cdot {v r}\\right)"
                | _ -> raise (ArgumentException("The step has no 2 x 2 minor."))
            head @ [ Formula $"= {operand (cell step.Element)} \\cdot (-1)^{{{step.Row}+{step.Column}}} \\cdot {minor}"
                     Formula $"= {cell step.Value}" ]
        | StepKind.ReplaceColumn ->
            match step.Reading with
            | "determinant" -> [ Formula "\\det(A)"; Formula $"= {cell step.Value}" ]
            | "column" ->
                let i = index step.Column
                [ Formula $"A_{{{i}}}"; Words ": column"; Formula i; Words "replaced by"; Formula "\\mathbf{b}"; Words ","
                  Formula $"\\det(A_{{{i}}})"; Formula $"= {cell step.Value}" ]
            | "solution" ->
                [ Formula "x_i = \\frac{\\det(A_i)}{\\det(A)}"; Words ","; Formula "\\det(A)"; Formula $"= {cell step.Value}" ]
            | _ -> unknown ()
        | StepKind.CharPolyTerm ->
            match step.Reading with
            | "matrix" -> [ Formula "\\lambda I - A"; Words ": the characteristic polynomial is"; Formula "p(\\lambda) = \\det(\\lambda I - A)" ]
            | "term" ->
                let j = index step.Column
                let minor =
                    match step.Terminal with
                    | null -> $"\\left({polynomial step.Minor}\\right)"
                    | [| p; q; r; s |] ->
                        let v text = parenthesized (cell text)
                        $"\\left({v p} \\cdot {v s} - {v q} \\cdot {v r}\\right)"
                    | _ -> raise (ArgumentException("The step has no 2 x 2 minor."))
                // The entry of λI − A, not of A (its cofactor C is that of λI − A too).
                [ Formula $"(\\lambda I - A)_{{1,{j}}} C_{{1,{j}}}"
                  Formula $"= {parenthesized (cell step.Element)} \\cdot (-1)^{{1+{j}}} \\cdot {minor}"
                  Formula $"= {polynomial step.Value}"; Words ";"; Formula $"M_{{1,{j}}}"; Words $"(row 1 and column {j} removed):" ]
            | "polynomial" -> [ Formula "p(\\lambda)"; Formula ("= " + polynomial step.Value) ]
            | "trace" -> [ Formula "\\operatorname{tr}(A)"; Formula $"= {cell step.Value}"; Formula "= -c_{1}" ]
            | "determinant" ->
                let n = index step.Column
                [ Formula "\\det(A)"; Formula $"= {cell step.Value}"; Formula $"= (-1)^{{{n}}} c_{{{n}}}" ]
            | "factored" -> [ Formula "p(\\lambda)"; Formula ("= " + String.concat " " (factorsLatex step.Terminal repeating)) ]
            | _ -> unknown ()
        | StepKind.SyntheticDivision ->
            let r = if isNull step.Value then raise (ArgumentException("The step has no value.")) else step.Value.Trim()
            let negated = if r.StartsWith('-') then r.Substring 1 else "-" + r
            let divisor = polynomialLatex [| "1"; negated |] repeating
            [ Formula $"\\lambda = {cell r}"; Words ":"; Formula (polynomial step.Minor)
              Formula $"= \\left({divisor}\\right)\\left({polynomial step.Element}\\right)" ]
        | StepKind.QuadraticRoots ->
            [ Formula (polynomial step.Minor + " = 0"); Words ":"; Formula $"\\Delta = {cell step.Value}"; Formula "\\Rightarrow"
              Formula $"\\lambda = {cell step.Element}" ]
        | StepKind.Diagonalize ->
            match step.Reading with
            | "P" -> [ Formula "P"; Words ": the eigenvectors as columns" ]
            | "D" -> [ Formula "D"; Words ": the eigenvalues in the same order" ]
            | "AP" -> [ Words "Check:"; Formula "AP" ]
            | "PD" -> [ Formula "PD"; Formula "= AP"; Words "(the matrix of the step before), so"; Formula "A = PDP^{-1}" ]
            | "chains" -> [ Formula "P"; Words ": the chains as columns, in the order of"; Formula "\\lambda" ]
            | "J" -> [ Formula "J"; Words ": the Jordan blocks in the same order" ]
            | "J-approximate" ->
                [ Formula "J"; Words ": the Jordan blocks in the order of"; Formula "\\lambda"
                  Words "; the block sizes are exact, the eigenvalues marked"; Formula "\\approx"; Words "are not" ]
            | "PJ" -> [ Formula "PJ"; Formula "= AP"; Words "(the matrix of the step before), so"; Formula "A = PJP^{-1}" ]
            | _ -> unknown ()
        | StepKind.Congruence ->
            let symmetrized = step.Count = 1
            match step.Reading with
            | "minors" ->
                let minors = step.Terminal
                if isNull minors || minors.Length = 0 then raise (ArgumentException("The step has no value."))
                let head = if symmetrized then [ Formula "S = (A + A^{\\mathsf{T}})/2"; Words ", leading principal minors" ] else [ Words "Leading principal minors" ]
                let verdict =
                    match step.Value with
                    | "positive-definite" -> "; all positive, so positive definite (Sylvester)"
                    | "negative-definite" -> "; alternating signs from minus, so negative definite (Sylvester)"
                    | "undecided" -> "; neither positive nor negative definite, the congruence decides"
                    | _ -> raise (ArgumentException("The step has no value."))
                let last = minors.Length - 1
                let list = [ for i, v in Array.indexed minors -> Formula (indexed "\\Delta" (i + 1) + " = " + cell v + (if i < last then "," else "")) ]
                head @ list @ [ Words verdict ]
            | "swap" ->
                let pair letter = Formula $"{lineName letter step.Row} \\leftrightarrow {lineName letter step.Column}"
                [ pair "R"; Words ","; pair "C" ]
            | "add" ->
                let pair letter =
                    let target = lineName letter step.Row
                    Formula $"{target} \\leftarrow {target} + {lineName letter step.Column}"
                [ pair "R"; Words ","; pair "C" ]
            | "eliminate" ->
                let pair letter = Formula (subtraction (lineName letter step.Row) (lineName letter step.Column) (cell step.Factor))
                [ pair "R"; Words ","; pair "C" ]
            | "standard-form" ->
                if isNull step.Element || isNull step.Terminal then raise (ArgumentException("The step has no value."))
                let coefficients = step.Element.Split(' ')
                let equation left pieces = Formula (left + " = " + List.head pieces) :: (List.tail pieces |> List.map Formula)
                let squares (letter: string) (cells: string array) = combinationLatex cells (fun i -> indexed letter i + "^{2}") repeating
                let forms =
                    [ for i, row in Array.indexed step.Terminal do
                        yield! Words (if i = 0 then "with" else ",") :: equation (indexed "y" (i + 1)) (combinationLatex (row.Split(' ')) (indexed "x") repeating) ]
                let middle = if symmetrized then "S" else "A"
                [ Words "With"; Formula "P"; Words "of the result,"; Formula "x = Py"; Words ":"; Formula $"P^{{\\mathsf{{T}}}} {middle} P = D"; Words "," ]
                @ equation "q" (squares "y" coefficients) @ forms
                @ (Words "; normal form" :: (squares "z" (ExactFormat.NormalSigns coefficients) |> List.map Formula))
            | _ -> unknown ()
        | StepKind.MinimalExponent ->
            let f = if step.Reading = "minimal" then "" else $"f_{{{index step.FreeIndex}}}"
            match step.Reading with
            | "factor" ->
                let q = polynomial step.Minor
                let value =
                    if q = "\\lambda" then [ Words ";"; Formula $"{f}(A) = A" ]
                    elif step.Snapshot.Display.Length > 0 then [ Words ";"; Formula $"{f}(A)"; Words ":" ]
                    else []
                [ Formula $"{f}(\\lambda) = {q}"; Words "divides"; Formula "p(\\lambda)"; Formula (index step.Count); Words "times" ] @ value
            | "ranks" ->
                let n, multiplicity, degree =
                    match step.Terminal with
                    | [| n; m; d |] -> cell n, cell m, cell d
                    | _ -> raise (ArgumentException("The step has no value."))
                [ Formula "k"; Words "and"; Formula $"\\operatorname{{rank}} {f}(A)^{{k}}"; Words ":"
                  Formula $"{n} - {multiplicity} \\cdot {degree} = {cell step.Value}"; Words "is reached at"; Formula $"k = {index step.Count}" ]
                @ (if step.Depth = 1 then [ Words "; the null space stops growing there" ]
                   else [ Words "; the exponent of"; Formula f; Words "in"; Formula "m(\\lambda)"; Words "is"; Formula (index step.Count) ])
            | "krylov" ->
                [ Formula f; Words "may factor further: the vectors of that null space, of dimension"; Formula (index step.Count)
                  Words ", have the minimal polynomials whose least common multiple is"
                  Formula (String.concat " " (factorsLatex step.Terminal repeating)) ]
            | "minimal" ->
                let factors = factorsLatex step.Terminal repeating
                let product = match step.Terminal with [| _; "1" |] -> [] | _ -> [ Formula ("= " + String.concat " " factors) ]
                let reason = if step.Count = 1 then [ Words "No factor of"; Formula "p(\\lambda)"; Words "is repeated, so"; Formula "m(\\lambda) = p(\\lambda)" ] else [ Formula "m(\\lambda)" ]
                reason @ product @ [ Formula ("= " + polynomial step.Value); Words "; check:"; Formula "m(A) = 0" ]
            | _ -> unknown ()
        | StepKind.JordanRanks ->
            let i = index step.FreeIndex
            let lambda, shifted, factor = $"\\lambda_{{{i}}}", $"N_{{{i}}}", $"q_{{{i}}}"
            let reached () = [ Words "is reached at"; Formula $"k = {index step.Count}" ]
            match step.Reading with
            | "shift" ->
                let definition = Formula $"{shifted} = A - {lambda} I" :: (if step.Depth = 1 then [ Formula "= A" ] else [])
                [ Formula $"{lambda} = {cell step.Value}"; Words "with"; Formula $"\\operatorname{{alg}} = {index step.Count}"; Words ":" ] @ definition
            | "ranks" ->
                let n, multiplicity =
                    match step.Terminal with
                    | [| n; m |] -> cell n, cell m
                    | _ -> raise (ArgumentException("The step has no value."))
                [ Formula "k"; Words ","; Formula $"\\operatorname{{rank}} {shifted}^{{k}}"; Words ", blocks of size"; Formula "\\geq k"
                  Words ", blocks of size"; Formula "k"; Words ":"; Formula $"{n} - {multiplicity} = {cell step.Value}" ]
                @ reached () @ [ Words "; block sizes"; Formula (numbers step.Pivots) ]
            | "conjugate" ->
                [ Formula $"{lambda} = {cell step.Value}"; Words "is the conjugate of"; Formula $"\\lambda_{{{index step.Count}}}"
                  Words ": the same blocks"; Formula (numbers step.Pivots); Words "and the conjugate chains, columns"; Formula (index step.Column)
                  Words "to"; Formula (index step.Depth); Words "of"; Formula "P" ]
            | "factor" ->
                let q = [ Formula $"{factor}(\\lambda) = {polynomial step.Minor}"; Words "divides"; Formula "p(\\lambda)" ]
                if step.Count = 1 then q @ [ Words "once, so each of its roots has one block, of size 1" ]
                else
                    q @ [ Formula (index step.Count); Words "times" ]
                    @ (if step.Snapshot.Display.Length > 0 then [ Words ";"; Formula $"{factor}(A)"; Words ":" ] else [])
            | "factor-ranks" ->
                let n, multiplicity, degree =
                    match step.Terminal with
                    | [| n; m; d |] -> cell n, cell m, cell d
                    | _ -> raise (ArgumentException("The step has no value."))
                let known = step.Depth = 0
                [ Formula "k"; Words ","; Formula $"\\operatorname{{rank}} {factor}(A)^{{k}}" ]
                @ (if known then [ Words ", blocks of size"; Formula "\\geq k"; Words ", blocks of size"; Formula "k"; Words "(for each root)" ] else [])
                @ [ Words ":"; Formula $"{n} - {multiplicity} \\cdot {degree} = {cell step.Value}" ] @ reached ()
                @ (if known then [ Words "; block sizes"; Formula (numbers step.Pivots); Words "for each root" ]
                   else [ Words ";"; Formula factor; Words "may factor further, so its roots can have different blocks" ])
            | _ -> unknown ()
        | StepKind.JordanChain ->
            if step.Reading <> "chain" then unknown ()
            let i, k = index step.FreeIndex, step.Count
            let shifted = $"N_{{{i}}}"
            let vector j = match j with 0 -> "v" | 1 -> $"{shifted} v" | _ -> $"{shifted}^{{{j}}} v"
            let conditions =
                if k = 1 then [ Formula (vector 1 + " = 0") ] else [ Formula (vector k + " = 0"); Words ","; Formula (vector (k - 1) + " \\neq 0") ]
            // The order of the columns of P.
            let vectors = if k <= 4 then List.init k vector |> List.rev else [ vector (k - 1); "\\ldots"; vector 1; vector 0 ]
            let first = index step.Column
            let place =
                if k = 1 then [ Words ": column"; Formula first; Words "of"; Formula "P" ]
                else [ Words ": columns"; Formula first; Words "to"; Formula (string (step.Column + k - 1)); Words "of"; Formula "P" ]
            let factor =
                if isNull step.Factor then [] else [ Words "(the chain times"; Formula (cell step.Factor); Words "for integer entries)" ]
            [ Words "Chain"; Formula (index step.Row); Words "of"; Formula $"\\lambda_{{{i}}}"; Words ", length"; Formula (index k); Words ":" ]
            @ conditions @ [ Words ";"; Formula (String.concat ", " vectors) ] @ place @ factor
        | StepKind.SpectralTerm ->
            let indexed (letter: string) i = $"{letter}_{{{index i}}}"
            let lambda i = indexed "\\lambda" i
            let value () = Formula $"{lambda step.FreeIndex} = {cell step.Value}"
            let formula name =
                match functionLatex name step.Terminal repeating |> List.map fst with
                | first :: rest -> Formula first :: List.map Formula rest
                | [] -> unknown ()
            /// "G_{1}", "{} + N_{1}", "{} + \frac{1}{2!} N_{1}^{2}", …; the middle of a long sum is left out.
            let series zero one size =
                let term j = match j with 0 -> zero | 1 -> "{} + " + one | _ -> $"{{}} + \\frac{{1}}{{{j}!}} {one}^{{{j}}}"
                (if size <= 4 then List.init size term else [ term 0; term 1; "{} + \\cdots"; term (size - 1) ]) |> List.map Formula
            match step.Reading with
            | "projection" ->
                let i = step.FreeIndex
                let g = indexed "G" i
                let shifted matrix =
                    let difference = $"{matrix} - {lambda i} I"
                    Formula (if step.Depth = 1 then difference else $"({difference})^{{{index step.Depth}}}")
                [ value (); Words "with"; Formula $"\\operatorname{{alg}} = {index step.Count}"; Words "and largest block"; Formula (index step.Depth); Words ":"
                  Formula $"{g} = V (W^{{\\mathsf{{T}}}} V)^{{-1}} W^{{\\mathsf{{T}}}}"; Words ", with bases"; Formula "V"; Words "and"; Formula "W"
                  Words "of the null spaces of"; shifted "A"; Words "and"; shifted "A^{\\mathsf{T}}" ]
            | "nilpotent" ->
                let i = step.FreeIndex
                let g, n = indexed "G" i, indexed "N" i
                [ Formula $"{n} = (A - {lambda i} I) {g}"; Words ","; Formula $"{n}^{{{index step.Count}}} = 0" ]
            | "conjugate" | "conjugate-nilpotent" ->
                let letter = if step.Reading = "conjugate" then "G" else "N"
                (if letter = "G" then [ value (); Words "is the conjugate of"; Formula (lambda step.Count); Words ":" ] else [])
                @ [ Formula (indexed letter step.FreeIndex); Formula $"= \\overline{{{indexed letter step.Count}}}" ]
            | "real" | "imaginary" ->
                let i = step.FreeIndex
                let xName, yName = indexed "X" i, indexed "Y" i
                if step.Reading = "imaginary" then [ Formula yName; Words "; the two terms add up to" ] @ formula "e^A"
                else
                    let root =
                        match step.Terminal with
                        | [| term |] when term.Split(' ').Length = 4 -> (match (term.Split ' ')[3] with "1" -> "" | r -> cell r + " ")
                        | _ -> raise (ArgumentException("The step has no value."))
                    [ Formula (lambda i); Words "and"; Formula (lambda step.Count); Words "together in real numbers:" ]
                    @ series (indexed "G" i) (indexed "N" i) step.Depth
                    @ [ Formula $"= \\frac{{1}}{{2}} ({xName} + i {root}{yName})"; Words ";"; Formula xName; Words ":" ]
            | "check" ->
                [ Words "Check:"; Formula "\\sum_{i} G_{i} = I"; Words ","; Formula "\\sum_{i} (\\lambda_{i} G_{i} + N_{i}) = A" ]
            | "formula" ->
                match step.Element with
                | "A^k" | "e^A" -> Formula (fst outputNames[step.Element] + " =") :: formula step.Element
                | _ -> unknown ()
            | "power" -> [ Formula $"A^{{{index step.Count}}}" ]
            | "series" ->
                [ Formula $"A^{{{index step.Count}}} = 0"; Words ", so"; Formula "e^{A} =" ] @ series "I" "A" step.Count
            | _ -> unknown ()
        | StepKind.GramSchmidt ->
            let bold letter i = $"\\mathbf{{{letter}}}_{{{index i}}}"
            let norm i = "\\lVert " + bold "v" i + " \\rVert"
            let coefficients () = if isNull step.Terminal then raise (ArgumentException("The step has no value.")) else step.Terminal
            // One formula for the whole sum: separate \( \) per term would add a space before each "−" (TeX still
            // breaks inline math after a binary operator).
            let equation left (pieces: string list) =
                let rest = List.tail pieces |> List.map (fun piece -> if piece.StartsWith "{} " then piece.Substring 3 else piece)
                [ Formula (String.Join(" ", left + " = " + List.head pieces :: rest)) ]
            match step.Reading with
            | "vector" ->
                let c = coefficients ()
                if c.Length <> step.FreeIndex - 1 then raise (ArgumentException("The step has no value."))
                let negated = c |> Array.map (fun v -> if isNull v then raise (notANumber ()) elif v.StartsWith '-' then v.Substring 1 else "-" + v)
                let term i = if i = 1 then bold "a" step.Column else bold "v" (i - 1)
                equation (bold "v" step.FreeIndex) (combinationLatex (Array.append [| "1" |] negated) term repeating)
                @ [ Words ","; Formula $"{norm step.FreeIndex}^{{2}} = {cell step.Value}" ]
            | "dependent" ->
                equation (bold "a" step.Column) (combinationLatex (coefficients ()) (bold "v") repeating)
                @ [ Words ": depends on earlier columns, skipped" ]
            | "normalize" ->
                let lengths = coefficients ()
                if lengths.Length = 0 then raise (ArgumentException("The step has no value."))
                let last = lengths.Length - 1
                [ Formula "Q"; Words ":"; Formula "\\mathbf{q}_{k} = \\mathbf{v}_{k} / \\lVert \\mathbf{v}_{k} \\rVert"; Words "with" ]
                @ [ for i, v in Array.indexed lengths -> Formula ($"{norm (i + 1)} = {cell v}" + (if i < last then "," else "")) ]
            | "R" when step.Count = 1 ->
                [ Formula "R = Q^{\\mathsf{T}} A"; Words ":"; Formula "r_{kj} = \\mathbf{q}_{k} \\cdot \\mathbf{a}_{j}"
                  Words ", in echelon form: the first nonzero entry of row"; Formula "k"; Words "is"
                  Formula "\\lVert \\mathbf{v}_{k} \\rVert > 0" ]
            | "R" ->
                [ Formula "R = Q^{\\mathsf{T}} A"; Words ":"; Formula "r_{kj} = \\mathbf{q}_{k} \\cdot \\mathbf{a}_{j}"; Words ","
                  Formula "r_{kk} = \\lVert \\mathbf{v}_{k} \\rVert > 0" ]
            | _ -> unknown ()
        | StepKind.LeastSquares ->
            match step.Reading with
            | "normal" ->
                [ Words "Normal equations"; Formula "A^{\\mathsf{T}} A x = A^{\\mathsf{T}} b"; Words ":"
                  Formula "\\left[ A^{\\mathsf{T}} A \\mid A^{\\mathsf{T}} b \\right]" ]
            | "particular" ->
                [ Formula "A^{\\mathsf{T}} A"; Words "is singular:"; Formula "x_0"
                  Words (if step.FreeColumns.Length = 1 then ", the solution with the free variable" else ", the solution with the free variables")
                  Formula (step.FreeColumns |> Array.map (indexed "x") |> String.concat ", "); Words "set to 0" ]
            | "null-space" ->
                [ Formula "N"; Words ": a basis of"; Formula "N(A) = N(A^{\\mathsf{T}} A)"; Words ", one column for each free variable" ]
            | "minimum-norm" ->
                [ Formula "\\hat{x} = x_0 - N (N^{\\mathsf{T}} N)^{-1} N^{\\mathsf{T}} x_0"; Words ", the solution orthogonal to"; Formula "N(A)" ]
            | "projection" -> [ Formula "p = A \\hat{x}"; Words ", the projection of"; Formula "b"; Words "onto"; Formula "C(A)" ]
            | "error" ->
                let lengths = if isNull step.Terminal || step.Terminal.Length = 0 then raise (ArgumentException("The step has no value.")) else step.Terminal
                let values = lengths |> Array.map cell |> String.concat ", "
                [ Formula "e = b - p"; Words ","; Formula $"\\lVert e \\rVert^{{2}} = {values}"; Words ";"; Formula "A^{\\mathsf{T}} e = 0" ]
            | _ -> unknown ()
        | StepKind.FullRank ->
            match step.Reading with
            | "rref" ->
                let pivots = if step.Pivots.Length = 0 then [ Words ": no pivot columns" ] else [ Words ": pivot columns"; Formula (numbers step.Pivots) ]
                [ Words "RREF of"; Formula "A" ] @ pivots @ [ Words ", rank"; Formula (string step.Count) ]
            | "C" -> [ Formula "C"; Words ": the pivot columns"; Formula (numbers step.Pivots); Words "of"; Formula "A" ]
            | "F" -> [ Formula "F"; Words ": the nonzero rows of the RREF,"; Formula "A = CF" ]
            | "inverse-C" -> [ Formula "(C^{\\mathsf{T}} C)^{-1}" ]
            | "inverse-F" -> [ Formula "(F F^{\\mathsf{T}})^{-1}" ]
            | "pinv" when step.Count = 0 -> [ Formula "A = 0"; Words ", so"; Formula "A^{+} = 0" ]
            | "pinv" -> [ Formula "A^{+} = F^{\\mathsf{T}} (F F^{\\mathsf{T}})^{-1} (C^{\\mathsf{T}} C)^{-1} C^{\\mathsf{T}}" ]
            | "P" when step.Count = 0 -> [ Formula "A = 0"; Words ", so"; Formula "P = 0" ]
            | "P" -> [ Formula "P = C (C^{\\mathsf{T}} C)^{-1} C^{\\mathsf{T}}"; Words ", the projection onto"; Formula "C(A)" ]
            | _ -> unknown ()
        | StepKind.SymmetricFactor ->
            match step.Reading with
            | "order" ->
                [ Formula "P^{\\mathsf{T}} A P"; Words ": the rows and columns of"; Formula "A"; Words "in the order"; Formula (numbers step.Pivots)
                  Words ", so that no zero pivot has a nonzero entry below it" ]
            | "L" ->
                let equation = if step.Count = 1 then "P^{\\mathsf{T}} A P = L D L^{\\mathsf{T}}" else "A = L D L^{\\mathsf{T}}"
                [ Formula "L"; Words ": unit lower triangular,"; Formula "l_{rk}"; Words "the multiples of the steps above;"; Formula equation ]
            | "unit" ->
                [ Formula "M"; Words ": unit lower triangular,"; Formula "m_{rk}"; Words "the multiples of the steps above;"
                  Formula "A = M D M^{\\mathsf{T}}"; Words ", all"; Formula "d_k > 0" ]
            | "cholesky" ->
                let roots = if isNull step.Terminal || step.Terminal.Length = 0 then raise (ArgumentException("The step has no value.")) else step.Terminal
                let last = roots.Length - 1
                let list = [ for k, v in Array.indexed roots -> Formula ("\\sqrt{" + indexed "d" (k + 1) + "} = " + cell v + (if k < last then "," else "")) ]
                [ Formula "L = M \\sqrt{D}"; Words ": column"; Formula "k"; Words "of"; Formula "M"; Words "times"; Formula "\\sqrt{d_k}"; Words ";" ] @ list
            | _ -> unknown ()
        | StepKind.SingularValue ->
            let texts () = if isNull step.Terminal || step.Terminal.Length = 0 then raise (ArgumentException("The step has no value.")) else step.Terminal
            let gram = "A^{\\mathsf{T}} A"
            let squares letter first =
                let ls = texts ()
                [ for k, l in Array.indexed ls ->
                      Formula ($"\\lVert \\mathbf{{{letter}}}_{{{index (first + k)}}} \\rVert^{{2}} = " + cell l + (if k < ls.Length - 1 then "," else "")) ]
            match step.Reading with
            | "gram" -> [ Formula gram; Words ": its eigenvalues are the"; Formula "\\sigma_{k}^{2}" ]
            | "characteristic" -> [ Formula ($"p(\\lambda) = \\det(\\lambda I - {gram}) = " + polynomial step.Value) ]
            | "space" ->
                let i = index step.FreeIndex
                [ Formula (space ()); Words ": a basis of"; Formula $"N({gram} - \\lambda_{{{i}}} I)"; Words ","; Formula $"\\lambda_{{{i}}} = {cell step.Value}" ]
            | "V" -> [ Formula "V"; Words ": the columns"; Formula "\\mathbf{v}_{k} / \\lVert \\mathbf{v}_{k} \\rVert"; Words ";" ] @ squares "v" 1
            | "sigma" ->
                let ss = texts ()
                [ Formula "\\sigma_{k} = \\sqrt{\\lambda_{k}}"; Words ":" ]
                @ [ for k, t in Array.indexed ss -> Formula ($"\\sigma_{{{index (k + 1)}}} = {cell t}" + (if k < ss.Length - 1 then "," else "")) ]
            | "U" ->
                let range = if step.Count = 1 then "k = 1" else $"k = 1, \\ldots, {index step.Count}"
                [ Formula "\\mathbf{u}_{k} = A \\mathbf{v}_{k} / \\sigma_{k}"; Words ","; Formula range ]
            | "left-null" ->
                [ Formula "N(A^{\\mathsf{T}})"; Words ": a basis from the RREF of"; Formula "A^{\\mathsf{T}}"; Words ", for columns"
                  Formula (index step.FreeIndex); Words "to"; Formula (index step.Count); Words "of"; Formula "U" ]
            | "complete" ->
                [ Formula "U"; Words ": columns"; Formula (index step.FreeIndex); Words "to"; Formula (index step.Count); Words "from"
                  Formula "N(A^{\\mathsf{T}})"; Words ", Gram-Schmidt, normalized;" ] @ squares "w" step.FreeIndex
            | "Sigma" -> [ Formula "\\Sigma"; Words ": the"; Formula "\\sigma_{k}"; Words "on the diagonal;"; Formula "A = U \\Sigma V^{\\mathsf{T}}" ]
            | "sigma2" -> [ Formula "\\sigma_{k}^{2}"; Words ": the eigenvalues of"; Formula gram; Words ", from the largest" ]
            | _ -> unknown ()
        | StepKind.OrthogonalDiagonal ->
            let values () = if isNull step.Terminal || step.Terminal.Length = 0 then raise (ArgumentException("The step has no value.")) else step.Terminal
            let vector k = $"\\mathbf{{v}}_{{{index k}}}"
            /// One term c·name: a single term (a fraction, c√m) keeps its sign; a sum a + b√d is one coefficient in
            /// parentheses ((a + b√d)/q, a fraction of them, needs none). minus: the term is subtracted.
            let term minus (c: string) name =
                if isNull c then raise (ArgumentException("The step has no value."))
                let negative = c.StartsWith '-'
                let magnitude = if negative then c.Substring 1 else c
                if not (magnitude.Contains '+' || magnitude.Contains '-') then
                    let latex = if magnitude = "1" then "" else cell magnitude
                    (if negative <> minus then " - " else " + "), latex + name
                elif c.StartsWith '(' then (if minus then " - " else " + "), cell c + " " + name
                else (if minus then " - " else " + "), $"\\left({cell c}\\right) " + name
            let lengths () =
                let ls = values ()
                [ for k, l in Array.indexed ls -> Formula ($"\\lVert {vector (k + 1)} \\rVert^{{2}} = " + cell l + (if k < ls.Length - 1 then "," else "")) ]
            match step.Reading with
            | "P" -> [ Formula "P"; Words ": the eigenvectors"; Formula "\\mathbf{b}_{k}"; Words "as columns, in the order of"; Formula "\\lambda" ]
            | "vector" ->
                let cs = values ()
                if step.Pivots.Length <> cs.Length then raise (ArgumentException("The step has no columns."))
                let rest =
                    Array.zip cs step.Pivots |> Array.filter (fun (c, _) -> c <> "0")
                    |> Array.map (fun (c, i) -> let sign, body = term true c (vector i) in sign + body) |> String.concat ""
                [ Formula (space ()); Words ":"; Formula ($"{vector step.FreeIndex} = \\mathbf{{b}}_{{{index step.FreeIndex}}}" + rest) ]
            | "normalize" ->
                [ Formula "Q"; Words ":"; Formula $"\\mathbf{{q}}_{{k}} = \\mathbf{{v}}_{{k}} / \\lVert \\mathbf{{v}}_{{k}} \\rVert"; Words ";" ] @ lengths ()
            | "V" -> [ Formula "V"; Words ": orthogonal columns"; Formula "\\mathbf{v}_{k}"; Words ", not normalized;" ] @ lengths ()
            | "D" when step.Count = 1 ->
                [ Formula "D"; Words ": the eigenvalues in the same order;"
                  Formula "V^{\\mathsf{T}} V = \\operatorname{diag}(\\lVert \\mathbf{v}_{k} \\rVert^{2})"; Words "and"; Formula "AV = VD" ]
            | "D" -> [ Formula "D"; Words ": the eigenvalues in the same order;"; Formula "Q^{\\mathsf{T}} A Q = D"; Words ", so"; Formula "A = Q D Q^{\\mathsf{T}}" ]
            | "unsplit" ->
                let name = $"q_{{{index step.FreeIndex}}}"
                let head =
                    [ Formula $"{name}(\\lambda) = {polynomial step.Value}"; Words ": no rational root; candidates"; Formula "\\pm p/q"
                      Words "with"; Formula $"p \\mid {cell step.Element}"; Words "and"; Formula $"q \\mid {cell step.Minor}" ]
                let rs = if isNull step.Terminal then [||] else step.Terminal |> Array.chunkBySize 3
                let listed =
                    if rs.Length = 0 then [ Words ": too many to list, none is a root." ]
                    else
                        [ Words ":"; Formula (rs |> Array.map (fun r -> "\\pm " + cell r[0]) |> String.concat ", "); Words ";" ]
                        @ [ for i, r in Array.indexed rs ->
                                Formula ($"{name}({cell r[0]}) = {cell r[1]}, \\ {name}(-{cell r[0]}) = {cell r[2]}" + (if i < rs.Length - 1 then "," else ".")) ]
                let degree = step.Value.Split(' ').Length - 1
                let reason =
                    if step.Count = 1 then
                        [ Words "Degree 3 without a rational root: irreducible,"; Words "so its roots are neither rational nor of the form"; Formula "a + b\\sqrt{d}" ]
                    else
                        [ Words $"Degree {degree}: no rational root and no quadratic factor was found,"
                          Words "so its roots are left as decimal approximations." ]
                head @ listed @ reason
            | "axes" ->
                let pieces = [ for k, c in Array.indexed (values ()) do if c <> "0" then yield term false c (indexed "y" (k + 1) + "^{2}") ]
                let sum =
                    match pieces with
                    | [] -> "0"
                    | (sign, first) :: rest -> (if sign = " - " then "-" else "") + first + (rest |> List.map (fun (s, t) -> s + t) |> String.concat "")
                [ Words "With"; Formula "x = Qy"; Words ":"; Formula ("q = x^{\\mathsf{T}} A x = " + sum) ]
            | _ -> unknown ()
        | StepKind.Substitution when step.Reading = "value" -> [ Formula $"{parameterName step.Element} = {cell step.Value}" ]
        | StepKind.ParameterCase ->
            match step.Reading with
            | "value" -> [ Formula $"{parameterName step.Element} = {cell step.Value}" ]
            | "assume" -> [ Words "Assume"; Formula (productLatex step.Value + " \\neq 0") ]
            | "determinant" -> [ Formula ("\\det(A) = " + productLatex step.Value); Words ": a polynomial, so this also holds where a pivot is 0" ]
            | "minor" ->
                (if step.Depth = 1 then [ Formula ("\\det(A) = " + productLatex step.Value) ]
                 else [ Words $"A minor of order {step.Count} is"; Formula (productLatex step.Value) ])
                @ [ Words (if step.Value.Contains step.Element then $": where it is not 0, the rank is {step.Count}"
                           else $": never 0, so the rank is always {step.Count}") ]
            | "unchanged" -> [ Formula (productLatex step.Value + " = 0"); Words $": the rank is still {step.Count}" ]
            | "roots" -> [ Formula (productLatex step.Value + " = 0"); Words $": the rank is {step.Count}" ]
            | "no-real-root" -> [ Formula (productLatex step.Value); Words "has no real root" ]
            | "candidates" -> [ Formula (productLatex step.Value + " = 0"); Words ": the result is recomputed separately for each of these values" ]
            | "same" -> [ Formula (productLatex step.Value + " = 0"); Words ": the general result holds" ]
            | "roots-status" ->
                let what =
                    match step.Space with
                    | "" -> $": the rank is {step.Count}"
                    | "unique" | "infinite" | "independent" | "dependent" -> $": {step.Space}, the rank of A is {step.Count}"
                    | "inconsistent" | "singular" -> ": " + step.Space
                    | _ -> unknown ()
                [ Formula (productLatex step.Value + " = 0"); Words what ]
            // quadratic-form.
            | "symmetric-part" -> [ Formula "S = (A + A^{\\mathsf{T}})/2" ]
            | "leading-minors" -> Words "Leading principal minors:" :: LatexFormat.minorValues step cell
            | "all-minors" ->
                [ Formula ("\\Delta_" + index step.Count + " = 0"); Words "for every"; Formula (parameterName step.Element)
                  Words ", so all principal minors decide (M with its rows and columns):" ] @ LatexFormat.minorValues step cell
            | "minor-roots" ->
                Formula (minorName step.Space) :: Formula ("= " + productLatex step.Value)
                :: (if step.Terminal.Length = 0 then [ Words ": no real root" ]
                    else Words ": 0 at" :: LatexFormat.commaList [ for root in step.Terminal -> $"{parameterName step.Element} = {cell root}" ])
            | "sign-table" ->
                [ Words "Signs (PD, ND: positive, negative definite; PSD, NSD: semidefinite;"; Words "I: indefinite; 0: zero form)" ]
            | "endpoint" ->
                let reason =
                    match step.Space with
                    | "positive-semidefinite" -> "none is negative"
                    | "negative-semidefinite" -> "those of odd order are not positive, those of even order not negative"
                    | "zero" -> "all are 0"
                    | "indefinite" -> "their signs fit no semidefinite form"
                    | _ -> unknown ()
                [ Formula $"{parameterName step.Element} = {cell step.Value}"; Words ": all principal minors (M with its rows and columns):" ]
                @ LatexFormat.minorValues step cell @ [ Words ("; " + reason); Words (": " + className step.Space) ]
            | "regions" ->
                if isNull step.Terminal || step.Terminal.Length % 4 <> 0 then unknown ()
                let letter = parameterName step.Element
                let part (item: string[]) =
                    let where =
                        if not (isNull item[1]) then $"{letter} = {cell item[1]}"
                        else
                            let low, high = item[2], item[3]
                            if not ("([".Contains low[0] && ")]".Contains high[high.Length - 1]) then unknown ()
                            let interval = bracketed (low[0] = '[') (cell (low.Substring 1)) (cell (high.Substring(0, high.Length - 1))) (high[high.Length - 1] = ']')
                            $"{letter} \\in {interval}"
                    where, className item[0]
                let items = step.Terminal |> Array.chunkBySize 4 |> Array.map part
                if items.Length = 1 then [ Words $"Result: {snd items[0]} for every real"; Formula letter ]
                else
                Words "Result:" :: [ for i, (where, status) in Array.indexed items do
                                         yield Formula where
                                         yield Words (": " + status + (if i < items.Length - 1 then ";" else "")) ]
            | _ -> unknown ()
        | _ -> raise (ArgumentException("Unknown step kind."))

    /// Formulas with commas between them.
    static member private commaList(formulas: string list) : StepPart list =
        formulas |> List.mapi (fun i text -> Formula (if i < formulas.Length - 1 then text + "," else text))

    /// "\Delta_1 = k,", "\Delta_2 = k^{2} - 1" from names and values in turn.
    static member private minorValues (step: CalculationStep) (cell: string -> string) : StepPart list =
        if isNull step.Terminal || step.Terminal.Length = 0 || step.Terminal.Length % 2 = 1 then raise (ArgumentException("The step has no value."))
        LatexFormat.commaList [ for pair in Array.chunkBySize 2 step.Terminal -> $"{minorName pair[0]} = {cell pair[1]}" ]

    /// Whether words attach to what precedes them without a space (punctuation).
    static member private Glued(words: string) = words.Length > 0 && ":;,.".Contains(words[0])

    /// Parts joined in math mode (LatexFormat.Step): words as \text{}, with the spaces they need inside.
    static member private MathParts(parts: StepPart list) : string =
        let last = List.length parts - 1
        parts
        |> List.mapi (fun i part ->
            match part with
            | Words w ->
                let before = if i = 0 || LatexFormat.Glued w then "" else " "
                let lead = if i = 0 || LatexFormat.Glued w then "" else " "
                let trail = if i = last then "" else " "
                $"{before}\\text{{{lead}{checkedText w 80}{trail}}}"
            | Formula f -> (if i = 0 then "" else " ") + f)
        |> String.concat ""

    /// Parts as running text (the report's step titles): words as plain text, each formula in its own \( \), so
    /// TeX can break the line between words and before each "=" of a chain.
    static member private TextParts(parts: StepPart list) : string =
        parts
        |> List.mapi (fun i part ->
            match part with
            | Words w -> (if i = 0 || LatexFormat.Glued w then "" else " ") + checkedText w 80
            | Formula f -> (if i = 0 then "" else " ") + "\\(" + f + "\\)")
        |> String.concat ""

    /// A complete document reporting a calculation, in the order of the TXT report's parts: a heading (operation,
    /// mode, sizes), the input matrices, each step as its own \paragraph with a display (so pages can break between
    /// steps), the result and the warnings. Step matrices are always written in full, augmented ones with a bar;
    /// inputs and outputs are too when they have at most 256 cells (the size of a step), otherwise they are
    /// shortened as in the other exports. MaxMatrixCols is raised to the widest matrix written. The inputs are
    /// written as numbers (MatrixFiles.ToNumericCells), so the request must be the one that produced the result.
    static member Report(request: CalculationRequest, result: CalculationResult, options: LatexOptions,
                         token: Threading.CancellationToken) : string =
        ArgumentNullException.ThrowIfNull request
        ArgumentNullException.ThrowIfNull result
        ArgumentNullException.ThrowIfNull options
        let operation = request.Operation
        checkOperation operation
        let mode = modeText request.Mode
        let repeating = options.RepeatingDecimals
        let present (cells: string array array) = not (isNull cells) && cells.Length > 0
        let inputs =
            [ for operand, cells, needed in [ "A", request.A, MatrixEngine.RequiresA operation
                                              "B", request.B, MatrixEngine.RequiresB operation ] do
                  if needed && present cells then
                      yield operand, MatrixFiles.ToNumericCells(cells, request.Mode, operand, token) ]
        let widest = ref 0
        let wide (cells: string array array) full = widest.Value <- max widest.Value (snd (shownSize cells options full))
        let sb = StringBuilder()
        let line (text: string) = sb.Append(text).Append('\n') |> ignore
        let mutable scaled = false
        let parameters = parametersOf result
        let fit = isFitted operation request.Mode
        let displayNamed named (body: string) =
            let text, needsGraphicx = displayed fit (parameters.Length > 0) body named
            if needsGraphicx then scaled <- true
            line text
        let display body = displayNamed None body
        let sizeText (cells: string array array) = let r, c = size cells in $"${r} \\times {c}$"
        line "\\section*{Matrix Studio report}"
        line ("\\noindent Operation: " + operation + "\\\\")
        line ("Mode: " + mode + "\\\\")
        if parameters.Length > 0 then line ("Parameter: $" + String.Join(", ", parameters) + "$\\\\")
        let sizes =
            if inputs.IsEmpty then
                if MatrixEngine.RequiresA operation then "none"
                else $"generated ${request.Rows} \\times {request.Columns}$"
            else inputs |> List.map (fun (operand, cells) -> $"${operand}$: " + sizeText cells) |> String.concat ", "
        line ("Size: " + sizes)
        if not inputs.IsEmpty then
            line ""
            line "\\subsection*{Input}"
            for operand, cells in inputs do
                let full = fits cells
                wide cells full
                let r, c = size cells
                line ("% " + operand + ": " + (if full then $"{r} x {c}" else dimensions cells options))
                display (operand + " = " + matrixLatex cells options full 0)
        if result.Steps.Length > 0 then
            line ""
            line "\\subsection*{Steps}"
            result.Steps |> Array.iteri (fun index step ->
                token.ThrowIfCancellationRequested()
                let cells = step.Snapshot.Display
                let kinds = MatrixFiles.RowKinds step
                let isSignTable (step: CalculationStep) = step.Kind = StepKind.ParameterCase && step.Reading = "sign-table"
                if MatrixFiles.ReportsSnapshot step && isNull kinds && not (isSignTable step) then wide cells true
                line ""
                let heading =
                    let text = LatexFormat.StepHeading(step, repeating)
                    // The sum of a product runs over k, or over the first of m, n, p, q that is not a parameter (v0.9.0).
                    if step.Kind = StepKind.ProductCell && Array.contains "k" parameters then
                        let index = [ "m"; "n"; "p"; "q" ] |> List.find (fun letter -> not (Array.contains letter parameters))
                        text.Replace("{k}", $"{{{index}}}").Replace(",k}", $",{index}}}").Replace("{k,", $"{{{index},")
                    else text
                // The v0.5.0 titles are running text with few break points: ragged right, so a long one breaks
                // instead of running into the margin. The v0.4.0 titles stay exactly as they were.
                match step.Kind with
                | StepKind.ReadBasis | StepKind.CofactorCell | StepKind.CofactorTerm | StepKind.ReplaceColumn
                | StepKind.CharPolyTerm | StepKind.SyntheticDivision | StepKind.QuadraticRoots | StepKind.Diagonalize
                | StepKind.Congruence | StepKind.MinimalExponent | StepKind.JordanRanks | StepKind.JordanChain
                | StepKind.SpectralTerm | StepKind.GramSchmidt | StepKind.LeastSquares | StepKind.FullRank | StepKind.SymmetricFactor | StepKind.OrthogonalDiagonal | StepKind.SingularValue
                | StepKind.ParameterCase ->
                    line $"\\paragraph{{Step {index + 1}}} {{\\raggedright {heading}\\par}}"
                | _ -> line $"\\paragraph{{Step {index + 1}}} {heading}"
                if not (isNull kinds) then display (rankTable step kinds)
                elif isSignTable step then display (signTable step)
                elif MatrixFiles.ReportsSnapshot step then
                    // A term of the expansion of det(λI − A) shows its submatrix by name: M_{1,j} = [ … ].
                    let label =
                        if step.Kind = StepKind.CharPolyTerm && step.Reading = "term" && step.Column >= 1 then $"M_{{1,{step.Column}}} = "
                        // v0.8.0 Gram–Schmidt: the vector or factor the snapshot is.
                        elif step.Kind = StepKind.GramSchmidt && step.Reading = "vector" && step.FreeIndex >= 1 then $"\\mathbf{{v}}_{{{step.FreeIndex}}} = "
                        elif step.Kind = StepKind.GramSchmidt && step.Reading = "normalize" then "Q = "
                        elif step.Kind = StepKind.GramSchmidt && step.Reading = "R" then "R = "
                        elif step.Kind = StepKind.LeastSquares && step.Reading = "particular" then "x_0 = "
                        elif step.Kind = StepKind.LeastSquares && step.Reading = "null-space" then "N = "
                        elif step.Kind = StepKind.LeastSquares && step.Reading = "minimum-norm" then "\\hat{x} = "
                        elif step.Kind = StepKind.LeastSquares && step.Reading = "projection" then "p = "
                        elif step.Kind = StepKind.LeastSquares && step.Reading = "error" then "e = "
                        elif step.Kind = StepKind.FullRank then
                            match step.Reading with
                            | "C" -> "C = "
                            | "F" -> "F = "
                            | "inverse-C" -> "(C^{\\mathsf{T}} C)^{-1} = "
                            | "inverse-F" -> "(F F^{\\mathsf{T}})^{-1} = "
                            | "pinv" -> "A^{+} = "
                            | "P" -> "P = "
                            | _ -> ""
                        elif step.Kind = StepKind.SingularValue then
                            match step.Reading with
                            | "gram" -> "A^{\\mathsf{T}} A = "
                            | "V" -> "V = "
                            | "complete" -> "U = "
                            | "Sigma" -> "\\Sigma = "
                            | "sigma2" -> "\\sigma^{2} = "
                            | _ -> ""
                        elif step.Kind = StepKind.OrthogonalDiagonal then
                            match step.Reading with
                            | "P" -> "P = "
                            | "vector" when step.FreeIndex >= 1 -> $"\\mathbf{{v}}_{{{step.FreeIndex}}} = "
                            | "normalize" -> "Q = "
                            | "V" -> "V = "
                            | "D" -> "D = "
                            | _ -> ""
                        elif step.Kind = StepKind.SymmetricFactor then
                            match step.Reading with
                            | "order" -> "P^{\\mathsf{T}} A P = "
                            | "L" | "cholesky" -> "L = "
                            | "unit" -> "M = "
                            | _ -> ""
                        else ""
                    let isJordan = step.Kind = StepKind.Diagonalize && (step.Reading = "J" || step.Reading = "J-approximate")
                    if isJordan then
                        displayNamed (namedJordan cells (multiplicities result) options true "in the result") (jordanLatex cells options true)
                    else display (label + matrixLatex cells options true step.SplitColumn))
        line ""
        line "\\subsection*{Result}"
        let status = statusText result
        if isLine result && result.Cases.Length = 1 then line $"The result is the same for every real ${parameters[0]}$."
        elif not (isNull result.Cases) then line $"The result depends on the parameter ${parameters[0]}$."
        elif status <> "" then line ("Status: " + status.Trim().Trim('(', ')') + ".")
        if result.RelativeResidual.HasValue then
            line ("Relative residual: $" + LatexFormat.Cell(Limits.roundTrip result.RelativeResidual.Value, false) + "$.")
        if not (isNull result.Cases) then
            if isRankByCases operation then
                line "% by cases"
                display (casesLatex result.Parameters[0] result.Cases repeating)
            elif isLine result then
                line "% by cases"
                display (lineLatex result repeating)
                for text in summaryLines result repeating do line ("\\par\\noindent " + text)
            else
                for item in result.Cases do
                    for output in item.Outputs do wide output.Display (fits output.Display)
                for comment, body in caseParts (fun output -> fits output.Display) operation result options do
                    line comment
                    if not (isNull body) then display body
        elif result.Outputs.Length = 0 then line "No outputs."
        for group in MatrixFiles.ReportedOutputs result.Outputs do
            let output = group[0]
            if isNull output.ConjugateOf && not (isScalar operation output) then wide output.Display (fits output.Display)
            match groupLines (fun item -> fits item.Display) operation group options with
            | [ comment; body ] ->
                line comment
                displayNamed (namedOutput output (multiplicities result) options (fits output.Display) "above") body
            | _ -> failwith "unreachable"
        if result.Warnings.Length > 0 then
            line ""
            line "\\subsection*{Warnings}"
            line "\\begin{itemize}"
            for warning in result.Warnings do line ("\\item " + warningLatex warning)
            line "\\end{itemize}"
        let head = StringBuilder()
        head.Append(header operation request.Mode (headText result)).Append(", report\n")
            .Append("\\documentclass{article}\n\\usepackage{amsmath}\n").Append(if scaled then graphicx else "")
            // More room between rows, so fractions in adjacent rows do not touch (reports only).
            .Append("\\renewcommand{\\arraystretch}{1.4}\n") |> ignore
        // amsmath's matrix environments take 10 columns unless MaxMatrixCols is raised (array has no such limit).
        if widest.Value > 10 then head.Append($"\\setcounter{{MaxMatrixCols}}{{{widest.Value}}}\n") |> ignore
        head.Append("\\begin{document}\n").Append(sb.ToString()).Append("\\end{document}\n").ToString()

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
        let status = headText result
        // A snippet is only mathematics: what is never 0 for real values is a comment.
        let notes = result.Warnings |> Array.choose noRealRoot |> Array.map (fun text -> "% " + text.Replace("$", "")) |> List.ofArray
        if isLine result then
            let summary = summaryLines result options.RepeatingDecimals |> Array.map (fun text -> "% " + text.Replace("$", "")) |> List.ofArray
            let cases = snippet ("% by cases" :: lineLatex result options.RepeatingDecimals :: summary)
            let outputs = [ for output in result.Outputs -> snippet (outputLines operation output options) ]
            snippet [ header operation mode status ] + "\n" + String.Join("\n", outputs @ [ cases ])
        elif not (isNull result.Cases) && not (isRankByCases operation) then
            // Each condition is a formula of its own, followed by the outputs of the case.
            let parts =
                [ for i, item in Array.indexed result.Cases do
                      let status = match caseStatus item with "" -> "" | status -> $" \\quad \\text{{({status})}}"
                      yield snippet [ "% case " + string (i + 1); caseCondition result.Parameters[0] options.RepeatingDecimals item + status ]
                      for output in item.Outputs do yield snippet (outputLines operation output options) ]
            snippet (header operation mode status :: notes) + "\n" + String.Join("\n", parts)
        elif not (isNull result.Cases) then
            snippet (header operation mode status :: notes @ [ casesLatex result.Parameters[0] result.Cases options.RepeatingDecimals ])
        elif result.Outputs.Length = 1 then
            let output = result.Outputs[0]
            let detail = status + (if isScalar operation output then "" else ", " + dimensions output.Display options)
            snippet (header operation mode detail :: notes @ List.tail (outputLines operation output options))
        else
            let parts = MatrixFiles.ReportedOutputs result.Outputs |> List.map (fun group -> snippet (groupLines (fun _ -> false) operation group options))
            let empty = if parts.IsEmpty then "% no outputs\n" else ""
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
            [ for group in MatrixFiles.ReportedOutputs result.Outputs do
                  match groupLines (fun _ -> false) operation group options with
                  | [ comment; body ] -> yield comment, body
                  | _ -> failwith "unreachable"
              if not (isNull result.Cases) then
                  if isRankByCases operation then yield "% by cases", casesLatex result.Parameters[0] result.Cases options.RepeatingDecimals
                  elif isLine result then yield "% by cases", lineLatex result options.RepeatingDecimals
                  else yield! caseParts (fun _ -> false) operation result options ]
        let named =
            result.Outputs |> Array.tryFind (fun output -> output.Name = "J")
            |> Option.bind (fun output -> namedOutput output (multiplicities result) options false "above")
        let parameter = result.Parameters |> isNull |> not
        let text = document (isFitted operation mode) parameter (header operation mode (headText result)) (stretches operation mode parameter parts) parts named
        let notes =
            let summary = summaryLines result options.RepeatingDecimals
            Array.append (result.Warnings |> Array.choose noRealRoot) (if summary.Length = 0 then [||] else [| String.Join("\\\\\n", summary) |])
            |> Array.map (fun note -> note + "\n")
        if notes.Length = 0 then text
        else text.Insert(text.LastIndexOf("\\end{document}", StringComparison.Ordinal), "\n\\noindent " + String.Join("\n", notes))

    /// A complete document with one result output.
    static member Document(output: ResultMatrix, operation: string, mode: ArithmeticMode, options: LatexOptions) : string =
        ArgumentNullException.ThrowIfNull output
        ArgumentNullException.ThrowIfNull options
        checkOperation operation
        let detail = if isScalar operation output then "" else ", " + dimensions output.Display options
        match outputLines operation output options with
        | [ comment; body ] ->
            let parameter = holdsParameter output.Display
            document (isFitted operation mode) parameter (header operation mode detail) (stretches operation mode parameter [ comment, body ]) [ comment, body ]
                (namedOutput output null options false null)
        | _ -> failwith "unreachable"

    /// A complete document with an input matrix ("A = …").
    static member Document(cells: string array array, operand: string, mode: ArithmeticMode, options: LatexOptions) : string =
        let lines = LatexFormat.Input(cells, operand, mode, options).TrimEnd('\n').Split('\n')
        let head = lines[0]
        let body = String.Join("\n", lines[1..])
        let parameter = holdsParameter cells
        document false parameter head false [ "% " + operand + ": " + dimensions cells options, body ] None
