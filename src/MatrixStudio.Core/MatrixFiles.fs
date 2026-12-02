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
        | "csv" | "tsv" | "txt" | "auto" ->
            use reader = new StringReader(text)
            let mutable line = reader.ReadLine()
            let rows = ResizeArray<string array>()
            let mutable total = 0
            let mutable delimiter =
                match format.ToLowerInvariant() with
                | "csv" -> ','
                | "tsv" -> '\t'
                | "auto" -> '\000'
                | _ -> ' '
            while not (isNull line) do
                if not (String.IsNullOrWhiteSpace line) then
                    if rows.Count >= 2000 then Limits.fail "Too many rows."
                    if delimiter = '\000' then
                        delimiter <- if line.Contains('\t') then '\t' elif line.Contains(',') then ',' else ' '
                    let row = splitCells delimiter line
                    total <- total + row.Length
                    if total > 1_000_000 then Limits.fail "Too many matrix cells."
                    rows.Add(row)
                line <- reader.ReadLine()
            rows.ToArray() |> validate
        | _ -> Limits.fail "Expected CSV, TSV, JSON or plain text."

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
            let safe (value: string) =
                if numeric.IsMatch(value) && not (value.Contains('/')) then value
                else
                    let clean = value.Replace("\r", " ").Replace("\n", " ").Replace("\"", "\"\"")
                    "\"'" + clean + "\""
            cells |> Array.map (Array.map safe >> String.concat separator) |> String.concat Environment.NewLine
        | "txt" -> cells |> Array.map (String.concat " ") |> String.concat Environment.NewLine
        | _ -> Limits.fail "Expected an output format of CSV, TSV, JSON or text."

    static member FormatReport(result: CalculationResult, format: string) =
        if format.Equals("json", StringComparison.OrdinalIgnoreCase) then JsonSerializer.Serialize(result, jsonOptions)
        elif format.Equals("txt", StringComparison.OrdinalIgnoreCase) then
            let sb = StringBuilder()
            if result.Status <> "" then sb.AppendLine(result.Status) |> ignore
            if result.RelativeResidual.HasValue then sb.AppendLine($"Relative residual = {Limits.roundTrip result.RelativeResidual.Value}") |> ignore
            for warning in result.Warnings do sb.AppendLine(warning) |> ignore
            for matrix in result.Outputs do
                sb.AppendLine(matrix.Name).AppendLine(MatrixFiles.Format(matrix.Display, "txt")) |> ignore
            for idx in 0 .. result.Steps.Length - 1 do
                let step = result.Steps[idx]
                sb.AppendLine($"{idx+1}. {step.Description}").AppendLine(MatrixFiles.Format(step.Snapshot.Display, "txt")) |> ignore
            sb.ToString()
        else Limits.fail "Reports support JSON or text."
