namespace MatrixStudio.Core

open System
open System.IO
open System.Text
open System.Text.Json
open System.Text.RegularExpressions

[<AbstractClass; Sealed>]
type MatrixFiles private () =
    static let maxBytes = 32 * 1024 * 1024
    static let utf8 = UTF8Encoding(false, true)
    static let jsonOptions = JsonSerializerOptions(WriteIndented = true)
    static let numeric = Regex(@"^[+-]?(?:[0-9]+/[+-]?[0-9]+|(?:[0-9]+\.?[0-9]*|\.[0-9]+)(?:[eE][+-]?[0-9]+)?)$", RegexOptions.NonBacktracking ||| RegexOptions.CultureInvariant)

    static let validate cells =
        Limits.rectangular false cells |> ignore
        for row in cells do
            for value in row do
                if not (numeric.IsMatch(Limits.token value)) then Limits.fail "A matrix cell is not valid numeric data."
        cells

    static let splitCells separator (line: string) =
        let fields =
            match separator with
            | ',' | '\t' -> line.Split(separator, 2001)
            | _ -> line.Split([|' '; '\t'|], 2001, StringSplitOptions.RemoveEmptyEntries)
        if fields.Length > 2000 then Limits.fail "Too many columns."
        fields |> Array.map (fun field ->
            let text = field.Trim()
            let unquoted =
                if text.Length >= 2 && text[0] = '"' && text[text.Length-1] = '"' then text.Substring(1, text.Length-2)
                else text
            if unquoted.StartsWith("'") && unquoted.Contains('/') && numeric.IsMatch(unquoted.Substring(1)) then unquoted.Substring(1)
            else unquoted)

    /// Splits delimited text into rows with the v0.2.0 rules: the first non-blank line picks Tab, comma or
    /// white space, blank lines are skipped, and the limits on rows, columns and cells apply.
    static let readRows (text: string) (format: string) (split: char -> string -> string array) =
        use reader = new StringReader(text)
        let mutable line = reader.ReadLine()
        let rows = ResizeArray<string array>()
        let mutable total = 0
        let mutable delimiter =
            match format with
            | "csv" -> ','
            | "tsv" -> '\t'
            | "auto" -> '\000'
            | _ -> ' '
        while not (isNull line) do
            if not (String.IsNullOrWhiteSpace line) then
                if rows.Count >= 2000 then Limits.fail "Too many rows."
                if delimiter = '\000' then
                    delimiter <- if line.Contains('\t') then '\t' elif line.Contains(',') then ',' else ' '
                let row = split delimiter line
                total <- total + row.Length
                if total > 1_000_000 then Limits.fail "Too many matrix cells."
                rows.Add(row)
            line <- reader.ReadLine()
        rows.ToArray()

    /// A pasted field: surrounding quotes and the leading ' that Format adds against formula injection removed.
    static let clipboardField (field: string) =
        let text = field.Trim()
        let unquoted =
            if text.Length >= 2 && text[0] = '"' && text[text.Length-1] = '"' then text.Substring(1, text.Length-2).Replace("\"\"", "\"")
            else text
        if unquoted.StartsWith("'") then unquoted.Substring(1) else unquoted

    /// White-space separated fields, keeping a double-quoted field (as Format writes "'1 + 2") in one piece.
    static let splitSpaces (line: string) =
        let fields = ResizeArray<string>()
        let mutable i = 0
        while i < line.Length do
            while i < line.Length && (line[i] = ' ' || line[i] = '\t') do i <- i + 1
            if i < line.Length then
                let start = i
                if line[i] = '"' then
                    i <- i + 1
                    while i < line.Length && not (line[i] = '"' && (i + 1 = line.Length || line[i+1] = ' ' || line[i+1] = '\t')) do
                        i <- i + 1
                    i <- min line.Length (i + 1)
                else
                    while i < line.Length && line[i] <> ' ' && line[i] <> '\t' do i <- i + 1
                fields.Add(line.Substring(start, i - start))
                if fields.Count > 2000 then Limits.fail "Too many columns."
        fields.ToArray()

    static member ReadText(path: string) =
        use stream = new FileStream(path, FileMode.Open, FileAccess.Read, FileShare.Read)
        if stream.Length > int64 maxBytes then Limits.fail "The file exceeds 32 MiB."
        let bytes = Array.zeroCreate<byte> (int stream.Length)
        stream.ReadExactly(bytes)
        if stream.ReadByte() <> -1 then Limits.fail "The source file changed while being read."
        let offset = if bytes.Length >= 3 && bytes[0] = 239uy && bytes[1] = 187uy && bytes[2] = 191uy then 3 else 0
        utf8.GetString(bytes, offset, bytes.Length - offset)

    static member Parse(text: string, format: string) =
        if isNull text || text.Length > maxBytes then Limits.fail "Input exceeds the text size limit."
        match format.ToLowerInvariant() with
        | "json" ->
            use doc = JsonDocument.Parse(text, JsonDocumentOptions(MaxDepth = 4))
            let root = doc.RootElement
            if root.ValueKind <> JsonValueKind.Array || root.GetArrayLength() > 2000 then Limits.fail "Expected a JSON array of matrix rows."
            let mutable total = 0
            [| for row in root.EnumerateArray() do
                   if row.ValueKind <> JsonValueKind.Array || row.GetArrayLength() > 2000 then Limits.fail "Expected a JSON array of numeric cells."
                   total <- total + row.GetArrayLength()
                   if total > 1_000_000 then Limits.fail "Too many matrix cells."
                   yield [| for cell in row.EnumerateArray() do
                                match cell.ValueKind with
                                | JsonValueKind.Number -> yield cell.GetRawText()
                                | JsonValueKind.String -> yield cell.GetString()
                                | _ -> Limits.fail "Expected a JSON number or numeric string." |] |]
            |> validate
        | "csv" | "tsv" | "txt" | "auto" as kind -> readRows text kind splitCells |> validate
        | _ -> Limits.fail "Expected CSV, TSV, JSON or plain text."

    /// Clipboard text or a fill value for the GUI editor. Same layout rules as Parse(text, "auto"), but each cell
    /// may be an expression: it is checked with MatrixExpression.CheckSyntax (mode independent), a leading '
    /// is removed and blank cells are kept as blank. With white-space separation a line whose fields are not all
    /// valid is read as one cell when that is valid ("1 + 2" in a single-column paste). A bad cell raises an
    /// ArgumentException whose InnerException is an ExpressionException with the 1-based row and column.
    static member ParseCells(text: string) =
        if isNull text || text.Length > maxBytes then Limits.fail "Input exceeds the text size limit."
        let valid (field: string) = field.Trim() = "" || isNull (MatrixExpression.CheckSyntax field)
        let split delimiter (line: string) =
            match delimiter with
            | ',' | '\t' ->
                let fields = line.Split(delimiter, 2001)
                if fields.Length > 2000 then Limits.fail "Too many columns."
                fields |> Array.map clipboardField
            | _ ->
                let fields = splitSpaces line |> Array.map clipboardField
                if fields |> Array.forall valid then fields
                else
                    let whole = clipboardField line
                    if valid whole then [| whole |] else fields
        let rows = readRows text "auto" split
        Limits.rectangular false rows |> ignore
        rows |> Array.iteri (fun r row ->
            row |> Array.iteri (fun c cell -> if cell.Trim() <> "" then Expression.checkCell (r + 1) (c + 1) cell))
        rows

    /// The cells as numbers for export in the given mode, so the file can be imported again. A cell that is
    /// already importable numeric data keeps its (trimmed) text; an expression is replaced by its value: the
    /// round-trip double or the exact fraction. All cells are evaluated first: if any fails, nothing is returned
    /// and the ArgumentException (InnerException: ExpressionException with operand, row and column) describes it.
    static member ToNumericCells(cells: string array array, mode: ArithmeticMode, operand: string, token: Threading.CancellationToken) =
        Limits.rectangular false cells |> ignore
        let exact = mode = ArithmeticMode.Exact
        cells |> Array.mapi (fun r row ->
            token.ThrowIfCancellationRequested()
            row |> Array.mapi (fun c cell ->
                let value =
                    if exact then string (Expression.locate operand (r + 1) (c + 1) Expression.parseExact cell)
                    else Limits.roundTrip (Expression.locate operand (r + 1) (c + 1) Expression.parseFloat cell)
                let trimmed = cell.Trim()
                if numeric.IsMatch(trimmed) then trimmed else value))

    static member Load(path: string) =
        let ext = Path.GetExtension(path).TrimStart('.').ToLowerInvariant()
        let format = if ext = "" || ext = "txt" then "auto" else ext
        MatrixFiles.Parse(MatrixFiles.ReadText(path), format)

    static member WriteText(path: string, text: string, overwrite: bool) =
        if utf8.GetByteCount(text) > maxBytes then Limits.fail "Output exceeds 32 MiB."
        let destination = Path.GetFullPath(path)
        let directory = Path.GetDirectoryName(destination)
        let temporary = Path.Combine(directory, $".matrixstudio-{Guid.NewGuid():N}.tmp")
        let mutable created = false
        try
            do
                use stream = new FileStream(temporary, FileMode.CreateNew, FileAccess.Write, FileShare.None)
                created <- true
                let bytes = utf8.GetBytes(text)
                stream.Write(bytes)
                stream.Flush(true)
            File.Move(temporary, destination, overwrite)
            created <- false
        finally
            if created then File.Delete(temporary)

    static member Format(cells: string array array, format: string) =
        match format.ToLowerInvariant() with
        | "json" -> JsonSerializer.Serialize(cells, jsonOptions)
        | "csv" | "tsv" ->
            let separator = if format.Equals("csv", StringComparison.OrdinalIgnoreCase) then "," else "\t"
            // Anything but a plain decimal is quoted with a leading ' (also against formula injection). A cell
            // with white space ("2 pi", " 7") never matches numeric, so it is always quoted and ParseCells keeps
            // it in one piece even in a single column, where no Tab separates the cells.
            let safe (value: string) =
                if not (value.Contains('/')) && numeric.IsMatch(value) then value   // cheap test first: long fractions skip the regex
                else
                    let clean = value.Replace("\r", " ").Replace("\n", " ").Replace("\"", "\"\"")
                    "\"'" + clean + "\""
            cells |> Array.map (Array.map safe >> String.concat separator) |> String.concat Environment.NewLine
        | "txt" -> cells |> Array.map (String.concat " ") |> String.concat Environment.NewLine
        // TEX never gets here: the GUI and the CLI hand it to LatexFormat first, so the message names it too.
        | _ -> Limits.fail "A matrix can be exported as CSV, TSV, JSON, TXT or TEX."

    static member FormatReport(result: CalculationResult, format: string) = MatrixFiles.FormatReport(result, format, false)

    /// Whether a step's snapshot is shown: not for a v0.6.0 step recorded without one (p(λ), the checks, the
    /// quadratic formula, the factored p(λ), PD = AP), whose text says everything. Older steps always show theirs.
    static member ShowsSnapshot(step: CalculationStep) =
        ArgumentNullException.ThrowIfNull step
        not (step.Snapshot.Display.Length = 0
             && (step.Kind = StepKind.CharPolyTerm || step.Kind = StepKind.QuadraticRoots || step.Kind = StepKind.Diagonalize))

    /// p(λ) and q1(λ), q2(λ), …: one row of polynomial coefficients, highest power first (v0.6.0).
    static member IsPolynomialOutput(output: ResultMatrix) =
        not (obj.ReferenceEquals(output, null)) && not (isNull output.Name) && not (isNull output.Display) && output.Display.Length = 1
        && (output.Name = "p(λ)" || Text.RegularExpressions.Regex.IsMatch(output.Name, "^q[1-9][0-9]*\\(λ\\)$"))

    /// As FormatReport; with repeating, a text report shows fractions as repeating decimals (ExactFormat.ToRepeating
    /// with the default limit). JSON is never changed, so its Cells and Display stay machine-readable fractions.
    static member FormatReport(result: CalculationResult, format: string, repeating: bool) =
        let shown (cells: string array array) =
            if not repeating then cells
            else cells |> Array.map (Array.map (fun cell -> ExactFormat.ToRepeating(cell, ExactFormat.DefaultMaxDigits)))
        if format.Equals("json", StringComparison.OrdinalIgnoreCase) then JsonSerializer.Serialize(result, jsonOptions)
        elif format.Equals("txt", StringComparison.OrdinalIgnoreCase) then
            let sb = StringBuilder()
            if result.Status <> "" then sb.AppendLine(result.Status) |> ignore
            if result.RelativeResidual.HasValue then sb.AppendLine($"Relative residual = {Limits.roundTrip result.RelativeResidual.Value}") |> ignore
            for warning in result.Warnings do sb.AppendLine(warning) |> ignore
            for matrix in result.Outputs do
                sb.AppendLine(matrix.Name).AppendLine(MatrixFiles.Format(shown matrix.Display, "txt")) |> ignore
                // v0.6.0: p(λ) and qₖ(λ) also as a polynomial (report 4.2); no older output has these names.
                if MatrixFiles.IsPolynomialOutput matrix then
                    sb.AppendLine($"{matrix.Name} = {ExactFormat.Polynomial((shown matrix.Display)[0], false)}") |> ignore
            for idx in 0 .. result.Steps.Length - 1 do
                let step = result.Steps[idx]
                sb.AppendLine($"{idx+1}. {step.Description}") |> ignore
                if MatrixFiles.ShowsSnapshot step then sb.AppendLine(MatrixFiles.Format(shown step.Snapshot.Display, "txt")) |> ignore
            sb.ToString()
        // As above, a TEX report is written by LatexFormat.Report.
        else Limits.fail "A report can be exported as TXT, JSON or TEX."
