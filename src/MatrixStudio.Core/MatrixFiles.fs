namespace MatrixStudio.Core

open System
open System.IO
open System.Text
open System.Text.Json
open System.Text.RegularExpressions

[<AbstractClass; Sealed>]
type MatrixFiles private () =
    static let standard = SizeLimits.Default
    static let maxBytes = int standard.FileBytes
    static let utf8 = UTF8Encoding(false, true)
    static let jsonOptions = JsonSerializerOptions(WriteIndented = true)
    static let numeric = Regex(@"^[+-]?(?:[0-9]+/[+-]?[0-9]+|(?:[0-9]+\.?[0-9]*|\.[0-9]+)(?:[eE][+-]?[0-9]+)?)$", RegexOptions.NonBacktracking ||| RegexOptions.CultureInvariant)

    /// Numbers as v0.8.0 read them, else expressions as in the editor, checked for syntax only (v0.9.0, decision D4): they
    /// are evaluated by the calculation. The message names the row and column.
    static let validate limits (token: Threading.CancellationToken) (cells: string array array) =
        Limits.rectangular limits false cells |> ignore
        cells |> Array.iteri (fun r row ->
            token.ThrowIfCancellationRequested()
            row |> Array.iteri (fun c value ->
                let text = Limits.token value
                if not (numeric.IsMatch text) then
                    if text = "" then Limits.fail "A matrix cell is not valid numeric data."
                    try Expression.checkCell (r + 1) (c + 1) value
                    with :? ArgumentException as error when (error.InnerException :? ExpressionException) ->
                        raise (ArgumentException(error.InnerException.Message, error.InnerException))))
        cells

    static let splitCells (limits: SizeLimits) separator (line: string) =
        let axis = limits.FloatAxis
        let fields =
            match separator with
            | ',' | '\t' -> line.Split(separator, axis + 1)
            | _ -> line.Split([|' '; '\t'|], axis + 1, StringSplitOptions.RemoveEmptyEntries)
        if fields.Length > axis then Limits.fail "Too many columns."
        fields |> Array.map (fun field ->
            let text = field.Trim()
            let unquoted =
                if text.Length >= 2 && text[0] = '"' && text[text.Length-1] = '"' then text.Substring(1, text.Length-2)
                else text
            // The leading ' that Format adds, before fractions and (v0.9.0) any other cell, as in clipboardField.
            if unquoted.StartsWith("'") then unquoted.Substring(1) else unquoted)

    /// Splits delimited text into rows with the v0.2.0 rules: the first non-blank line picks Tab, comma or
    /// white space, blank lines are skipped, and the limits on rows, columns and cells apply. Prescan.text counts
    /// with the same rules: change both together.
    static let readRows (limits: SizeLimits) (reader: TextReader) (format: string) (token: Threading.CancellationToken) (split: char -> string -> string array) =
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
            token.ThrowIfCancellationRequested()
            if not (String.IsNullOrWhiteSpace line) then
                if rows.Count >= limits.FloatAxis then Limits.fail "Too many rows."
                if delimiter = '\000' then
                    delimiter <- if line.Contains('\t') then '\t' elif line.Contains(',') then ',' else ' '
                let row = split delimiter line
                total <- total + row.Length
                if total > limits.FloatCells then Limits.fail "Too many matrix cells."
                rows.Add(row)
            line <- reader.ReadLine()
        rows.ToArray()

    /// A JSON array of arrays of numbers or strings.
    static let readJson (limits: SizeLimits) (root: JsonElement) =
        let axis = limits.FloatAxis
        if root.ValueKind <> JsonValueKind.Array || root.GetArrayLength() > axis then Limits.fail "Expected a JSON array of matrix rows."
        let mutable total = 0
        [| for row in root.EnumerateArray() do
               if row.ValueKind <> JsonValueKind.Array || row.GetArrayLength() > axis then Limits.fail "Expected a JSON array of numeric cells."
               total <- total + row.GetArrayLength()
               if total > limits.FloatCells then Limits.fail "Too many matrix cells."
               yield [| for cell in row.EnumerateArray() do
                            match cell.ValueKind with
                            | JsonValueKind.Number -> yield cell.GetRawText()
                            | JsonValueKind.String -> yield cell.GetString()
                            | _ -> Limits.fail "Expected a JSON number or numeric string." |] |]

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
            readJson standard doc.RootElement |> validate standard Threading.CancellationToken.None
        | "csv" | "tsv" | "txt" | "auto" as kind ->
            readRows standard (new StringReader(text)) kind Threading.CancellationToken.None (splitCells standard)
            |> validate standard Threading.CancellationToken.None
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
        let rows = readRows standard (new StringReader(text)) "auto" Threading.CancellationToken.None split
        Limits.rectangular standard false rows |> ignore
        rows |> Array.iteri (fun r row ->
            row |> Array.iteri (fun c cell -> if cell.Trim() <> "" then Expression.checkCell (r + 1) (c + 1) cell))
        rows

    /// As ParseCells(text) for an editor in the given mode: in floating point a parameter is refused too, as any other bad
    /// cell (v0.9.0).
    static member ParseCells(text: string, mode: ArithmeticMode) =
        let rows = MatrixFiles.ParseCells text
        MatrixFiles.CheckParameters(rows, mode)
        rows

    /// In floating point, raises an ArgumentException (InnerException: ExpressionException with row and column) for the
    /// first cell with a parameter, which needs exact mode (v0.9.0).
    static member CheckParameters(cells: string array array, mode: ArithmeticMode) =
        if mode = ArithmeticMode.Float then
            cells |> Array.iteri (fun r row ->
                row |> Array.iteri (fun c cell ->
                    match Expression.needsExact cell with
                    | null -> ()
                    | error -> Expression.raiseAt null (r + 1) (c + 1) cell error))

    /// The cells as numbers for export in the given mode, so the file can be imported again. A cell that is
    /// already importable numeric data keeps its (trimmed) text; an expression is replaced by its value: the
    /// round-trip double or the exact fraction (with a parameter, its polynomial: "k^2-1"). All cells are evaluated first: if any fails, nothing is returned
    /// and the ArgumentException (InnerException: ExpressionException with operand, row and column) describes it.
    static member ToNumericCells(cells: string array array, mode: ArithmeticMode, operand: string, token: Threading.CancellationToken) =
        Limits.rectangular standard false cells |> ignore
        let exact = mode = ArithmeticMode.Exact
        cells |> Array.mapi (fun r row ->
            token.ThrowIfCancellationRequested()
            row |> Array.mapi (fun c cell ->
                let value =
                    if exact then Expression.locate operand (r + 1) (c + 1) Expression.exactText cell
                    else Limits.roundTripInput (Expression.locate operand (r + 1) (c + 1) Expression.parseFloat cell)
                let trimmed = cell.Trim()
                if numeric.IsMatch(trimmed) then trimmed else value))

    static member Load(path: string) =
        let ext = Path.GetExtension(path).TrimStart('.').ToLowerInvariant()
        let format = if ext = "" || ext = "txt" then "auto" else ext
        MatrixFiles.Parse(MatrixFiles.ReadText(path), format)

    /// Opens a matrix file and counts its rows and columns before any cell becomes a string. A size over the limits
    /// fails with "A.csv: 5000 × 5000 exceeds the limit (2000 per axis)", then hint (which may be empty), then ".".
    /// The numbers are parsed by Read on the result, line by line and with the same rules as Load(path).
    static member Open(path: string, limits: SizeLimits, hint: string, token: Threading.CancellationToken) =
        ArgumentNullException.ThrowIfNull limits
        let name = Path.GetFileName path
        let extension = Path.GetExtension(path).TrimStart('.').ToLowerInvariant()
        let format = if extension = "" || extension = "txt" then "auto" else extension
        let stream = new FileStream(path, FileMode.Open, FileAccess.Read, FileShare.Read, 65536, FileOptions.SequentialScan)
        try
            if not (Array.contains format [| "auto"; "csv"; "tsv"; "json" |]) then Limits.fail "Expected CSV, TSV, JSON or plain text."
            let start =
                let mark = Array.zeroCreate<byte> 3
                if stream.ReadAtLeast(mark.AsSpan(), 3, false) = 3 && mark[0] = 239uy && mark[1] = 187uy && mark[2] = 191uy then 3L else 0L
            let reader () =
                stream.Position <- start
                new StreamReader(stream, utf8, false, 65536, true)
            let size =
                if format = "json" then
                    stream.Position <- start
                    Prescan.json stream token
                else
                    use text = reader ()
                    Prescan.text text format token
            let axis = int64 limits.FloatAxis
            let refuse bound = Limits.fail $"{name}: {size.Rows} × {size.Columns} exceeds the limit ({bound}){hint}."
            if size.Rows > axis || size.Columns > axis then refuse $"{axis} per axis"
            if size.Cells > int64 limits.FloatCells then refuse $"{axis} per axis, {limits.FloatCells} cells"
            // JsonDocument holds the whole file in one array.
            let bytes = if format = "json" then min limits.FileBytes (int64 Array.MaxLength) else limits.FileBytes
            if stream.Length > bytes then Limits.fail $"{name}: the file exceeds {bytes / 1048576L} MiB."
            let parse (token: Threading.CancellationToken) =
                let rows =
                    if format = "json" then
                        stream.Position <- start
                        use doc = JsonDocument.Parse(stream, JsonDocumentOptions(MaxDepth = 4))
                        readJson limits doc.RootElement
                    else
                        use text = reader ()
                        readRows limits text format token (splitCells limits)
                // A cell that does not read is named with the file: a calculation can have two.
                try validate limits token rows
                with :? ArgumentException as error when (error.InnerException :? ExpressionException) ->
                    raise (ArgumentException($"{name}: {error.Message}", error.InnerException))
            new MatrixSource(stream, int size.Rows, int size.Columns, parse)
        with _ ->
            stream.Dispose()
            reraise ()

    /// As Load(path) with other limits: the size is checked before parsing (see Open).
    static member Load(path: string, limits: SizeLimits) =
        use source = MatrixFiles.Open(path, limits, "", Threading.CancellationToken.None)
        source.Read(Threading.CancellationToken.None)

    static member WriteText(path: string, text: string, overwrite: bool) = MatrixFiles.WriteText(path, text, overwrite, standard)

    /// Writes the text as UTF-8; more than the limits' FileBytes is refused.
    static member WriteText(path: string, text: string, overwrite: bool, limits: SizeLimits) =
        ArgumentNullException.ThrowIfNull limits
        if int64 (utf8.GetByteCount(text)) > limits.FileBytes then Limits.fail $"Output exceeds {limits.FileBytes / 1048576L} MiB."
        MatrixFiles.WriteTo(path, overwrite, limits.FileBytes, fun writer -> writer.Write text)

    /// Writes a file from a callback, without holding its text in memory. The file appears under its name only when
    /// it is complete; a failure, or more than maxBytes bytes of UTF-8, leaves nothing behind.
    static member WriteTo(path: string, overwrite: bool, maxBytes: int64, write: Action<TextWriter>) =
        ArgumentNullException.ThrowIfNull write
        let destination = Path.GetFullPath(path)
        let directory = Path.GetDirectoryName(destination)
        let temporary = Path.Combine(directory, $".matrixstudio-{Guid.NewGuid():N}.tmp")
        let mutable created = false
        try
            do
                use stream = new FileStream(temporary, FileMode.CreateNew, FileAccess.Write, FileShare.None)
                created <- true
                // Not disposed: after a failure there is nothing to flush, and the stream is closed either way.
                let writer = new StreamWriter(new LimitedStream(stream, maxBytes), utf8, 65536)
                write.Invoke writer
                writer.Flush()
                stream.Flush(true)
            File.Move(temporary, destination, overwrite)
            created <- false
        finally
            if created then File.Delete(temporary)

    static member Format(cells: string array array, format: string) =
        use writer = new StringWriter()
        MatrixFiles.FormatTo(writer, cells, format)
        writer.ToString()

    /// Writes the text of Format to a writer, cell by cell.
    static member FormatTo(writer: TextWriter, cells: string array array, format: string) =
        let writeRows (separator: string) (text: string -> string) =
            cells |> Array.iteri (fun r row ->
                if r > 0 then writer.Write Environment.NewLine
                row |> Array.iteri (fun c cell ->
                    if c > 0 then writer.Write separator
                    writer.Write(text cell)))
        match format.ToLowerInvariant() with
        | "json" ->
            use stream = new TextWriterStream(writer)
            JsonSerializer.Serialize(stream, cells, jsonOptions)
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
            writeRows separator safe
        | "txt" -> writeRows " " id
        // TEX never gets here: the GUI and the CLI hand it to LatexFormat first, so the message names it too.
        | _ -> Limits.fail "A matrix can be exported as CSV, TSV, JSON, TXT or TEX."

    static member FormatReport(result: CalculationResult, format: string) = MatrixFiles.FormatReport(result, format, false)

    /// Whether a step's snapshot is shown: not for a v0.6.0 step recorded without one (p(λ), the checks, the
    /// quadratic formula, the factored p(λ), PD = AP), whose text says everything. Older steps always show theirs.
    static member ShowsSnapshot(step: CalculationStep) =
        ArgumentNullException.ThrowIfNull step
        not (step.Snapshot.Display.Length = 0
             && (step.Kind = StepKind.CharPolyTerm || step.Kind = StepKind.QuadraticRoots || step.Kind = StepKind.Diagonalize
                 || step.Kind = StepKind.MinimalExponent || step.Kind = StepKind.JordanRanks || step.Kind = StepKind.JordanChain
                 || step.Kind = StepKind.SpectralTerm || step.Kind = StepKind.Congruence || step.Kind = StepKind.GramSchmidt || step.Kind = StepKind.LeastSquares
                 || step.Kind = StepKind.OrthogonalDiagonal || step.Kind = StepKind.SingularValue || step.Kind = StepKind.ParameterCase))

    /// As ShowsSnapshot, for TXT and LaTeX reports: they leave out the matrices of a complex conjugate (v0.7.0).
    static member internal ReportsSnapshot(step: CalculationStep) =
        MatrixFiles.ShowsSnapshot step
        && not (step.Kind = StepKind.SpectralTerm && not (isNull step.Reading) && step.Reading.StartsWith "conjugate"
                && not (isNull step.Value) && step.Value.Contains 'i')

    /// What the rows of a step's snapshot are, for the tables of min-poly and jordan (v0.7.0): "k", "rank" (of the k-th
    /// power of f(A), N or q(A)), "at-least" (the number of blocks of size ≥ k) and "exactly" (of size k).
    /// Null for a snapshot that is a matrix.
    static member RowKinds(step: CalculationStep) : string array =
        ArgumentNullException.ThrowIfNull step
        match step.Kind, step.Reading with
        | StepKind.MinimalExponent, "ranks" | StepKind.JordanRanks, ("ranks" | "factor-ranks") ->
            Array.truncate step.Snapshot.Display.Length [| "k"; "rank"; "at-least"; "exactly" |]
        | _ -> null

    /// The labels of those rows in a TXT report, one width, or null.
    static member private RowLabels(step: CalculationStep) =
        match MatrixFiles.RowKinds step with
        | null -> null
        | kinds ->
            let i = step.FreeIndex
            let power = match step.Kind, step.Reading with StepKind.MinimalExponent, _ -> $"f{i}(A)^k" | _, "ranks" -> $"N{i}^k" | _ -> $"q{i}(A)^k"
            let labels = kinds |> Array.map (function "k" -> "k" | "rank" -> $"rank {power}" | "at-least" -> "blocks of size ≥ k" | _ -> "blocks of size = k")
            let widest = labels |> Array.map String.length |> Array.max
            labels |> Array.map (fun label -> label.PadRight widest)

    /// The outputs as TXT and LaTeX write them: one by one, but the complex conjugates of one eigenvalue (G2 and N2) together.
    static member internal ReportedOutputs(outputs: ResultMatrix array) : ResultMatrix array list =
        let folder (output: ResultMatrix) (groups: ResultMatrix array list) =
            match groups with
            | next :: rest when not (isNull output.ConjugateOf) && not (isNull next[0].ConjugateOf)
                                && output.Name.Substring 1 = next[0].Name.Substring 1 -> Array.append [| output |] next :: rest
            | _ -> [| output |] :: groups
        Array.foldBack folder outputs []

    /// p(λ), q1(λ), q2(λ), … and m(λ) (v0.7.0): one row of polynomial coefficients, highest power first (v0.6.0).
    static member IsPolynomialOutput(output: ResultMatrix) =
        not (obj.ReferenceEquals(output, null)) && not (isNull output.Name) && not (isNull output.Display) && output.Display.Length = 1
        && (output.Name = "p(λ)" || output.Name = "m(λ)" || Text.RegularExpressions.Regex.IsMatch(output.Name, "^q[1-9][0-9]*\\(λ\\)$"))

    /// The formula of A^k or e^A (v0.7.0): one cell of text, its terms in Factors (see ExactFormat.MatrixFunction).
    static member IsFormulaOutput(output: ResultMatrix) =
        not (obj.ReferenceEquals(output, null)) && (output.Name = "A^k" || output.Name = "e^A") && not (isNull output.Factors)

    /// As FormatReport; with repeating, a text report shows fractions as repeating decimals (ExactFormat.ToRepeating
    /// with the default limit). JSON is never changed, so its Cells and Display stay machine-readable fractions.
    static member FormatReport(result: CalculationResult, format: string, repeating: bool) =
        use writer = new StringWriter()
        MatrixFiles.FormatReportTo(writer, result, format, repeating)
        writer.ToString()

    /// Writes the text of FormatReport to a writer, matrix by matrix.
    static member FormatReportTo(writer: TextWriter, result: CalculationResult, format: string, repeating: bool) =
        let line (text: string) =
            writer.Write text
            writer.Write Environment.NewLine
        let matrix (cells: string array array) =
            MatrixFiles.FormatTo(writer, cells, "txt")
            writer.Write Environment.NewLine
        let shown (cells: string array array) =
            if not repeating then cells
            else cells |> Array.map (Array.map (fun cell -> ExactFormat.ToRepeating(cell, ExactFormat.DefaultMaxDigits)))
        if format.Equals("json", StringComparison.OrdinalIgnoreCase) then
            use stream = new TextWriterStream(writer)
            JsonSerializer.Serialize(stream, result, jsonOptions)
        elif format.Equals("txt", StringComparison.OrdinalIgnoreCase) then
            if result.Status <> "" then line result.Status
            if not (isNull result.Parameters) then line $"parameter {result.Parameters[0]}"
            if result.RelativeResidual.HasValue then line $"Relative residual = {Limits.roundTrip result.RelativeResidual.Value}"
            for warning in result.Warnings do line warning
            for group in MatrixFiles.ReportedOutputs result.Outputs do
              let output = group[0]
              // v0.7.0: "G2 = conj(G1), N2 = conj(N1)" instead of matrices that repeat G1 and N1.
              if not (isNull output.ConjugateOf) then
                line (group |> Array.map (fun item -> $"{item.Name} = conj({item.ConjugateOf})") |> String.concat ", ")
              else
                // v0.7.0: the formula of power-formula or exact matrix-exp is one line, "A^k = …".
                if MatrixFiles.IsFormulaOutput output then
                    line $"{output.Name} = {ExactFormat.MatrixFunction(output.Name, output.Factors, repeating)}"
                else
                    line (if output.Name = "e^A" then "e^A =" else output.Name)
                    matrix (shown output.Display)
                // v0.6.0: p(λ) and qₖ(λ) also as a polynomial (report 4.2); no older output has these names.
                if MatrixFiles.IsPolynomialOutput output then
                    // v0.7.0: m(λ) also as a product of its factors.
                    let factored = if isNull output.Factors then "" else " = " + ExactFormat.Factored(output.Factors, false, repeating)
                    line $"{output.Name} = {ExactFormat.Polynomial((shown output.Display)[0], false)}{factored}"
                // v0.7.0: the standard form after D of quadratic-form, the only result with an inertia.
                if output.Name = "D" && result.Outputs |> Array.exists (fun other -> other.Name = "inertia") then
                    line $"q = {ExactFormat.StandardForm(shown output.Display |> Array.map Array.head, false)}, x = Py"
                // v0.9.0: a determinant with a parameter also as a product.
                match ExactFormat.FactoredDeterminant output with
                | null -> ()
                | product -> line product
            // v0.9.0: each case after a blank line, "k = 1: singular", then its outputs.
            let summary = ExactFormat.DefiniteSummary result
            if summary.Length > 0 then
                // quadratic-form: one line each, then where the form is definite.
                line ""
                for item in result.Cases do line $"{ExactFormat.CaseCondition(result.Parameters[0], item)}: {item.Status}"
                line ""
                for text in summary do line text
                if result.Steps.Length > 0 then line ""
            elif not (isNull result.Cases) then
                for item in result.Cases do
                    line ""
                    let condition = ExactFormat.CaseCondition(result.Parameters[0], item)
                    line (if item.Status = "" then condition else $"{condition}: {item.Status}")
                    for output in item.Outputs do
                        line output.Name
                        matrix (shown output.Display)
            for idx in 0 .. result.Steps.Length - 1 do
                let step = result.Steps[idx]
                line $"{idx+1}. {step.Description}"
                if step.Kind = StepKind.ParameterCase && step.Reading = "sign-table" then
                    // The sign table of quadratic-form, in columns.
                    let rows = Array.map2 (fun label cells -> Array.append [| label |] cells) step.Terminal step.Snapshot.Display
                    let widths = Array.init rows[0].Length (fun c -> rows |> Array.map (fun row -> row[c].Length) |> Array.max)
                    for row in rows do
                        line (String.Join("  ", row |> Array.mapi (fun c cell -> cell.PadRight widths[c])).TrimEnd())
                elif MatrixFiles.ReportsSnapshot step then
                    match MatrixFiles.RowLabels step with
                    | null -> matrix (shown step.Snapshot.Display)
                    | labels -> step.Snapshot.Display |> Array.iteri (fun row cells -> line $"""{labels[row]} : {String.Join(" ", cells)}""")
        // As above, a TEX report is written by LatexFormat.Report.
        else Limits.fail "A report can be exported as TXT, JSON or TEX."
