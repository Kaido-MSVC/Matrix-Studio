namespace MatrixStudio.Core

open System

/// Makes wide matrices fit the text width of a LaTeX document (v0.7.0). Only LatexFormat's own output is measured: its
/// matrices have one row a line, " & " between the cells and \\ at the end of a row.
///
/// The rule: the natural width is the widest cell of each column, the space between the columns and the brackets, from
/// the metrics of Computer Modern at 10 pt. Beyond 340 pt (the article class has 345) the first of \small, \footnotesize
/// and \scriptsize that fits is used, each with less space between the columns; when even \scriptsize is too wide, the
/// matrix is scaled to the line with \resizebox (package graphicx). Digits are never dropped. LatexFormat writes a J
/// with approximate eigenvalues by name instead of scaling it (see displayed and namedJordan), and a result with a
/// parameter in blocks of columns (v0.9.0, see displayParameter).
module internal LatexFit =
    let private textWidth = 340.0

    /// Width in points at 10 pt. Anything unknown counts as a wide letter, so the estimate errs on the wide side.
    let width (latex: string) =
        /// The braced argument starting at i ("{…}", else the one character) and the place after it.
        let argument i =
            if i >= latex.Length || latex[i] <> '{' then min latex.Length i, min latex.Length (i + 1), min latex.Length (i + 1)
            else
                let mutable depth, k = 1, i + 1
                while k < latex.Length && depth > 0 do
                    if latex[k] = '{' then depth <- depth + 1 elif latex[k] = '}' then depth <- depth - 1
                    k <- k + 1
                i + 1, k - 1, k
        let script = 0.85
        let rec measure start finish =
            let mutable i, total = start, 0.0
            while i < finish do
                let c = latex[i]
                if c = '\\' then
                    let mutable k = i + 1
                    while k < finish && Char.IsAsciiLetter latex[k] do k <- k + 1
                    let command = latex.Substring(i + 1, k - i - 1)
                    match command with
                    | "frac" ->
                        let a, b, next = argument k
                        let d, e, after = argument next
                        total <- total + 2.4 + script * max (measure a b) (measure d e)
                        i <- after
                    | "dfrac" ->
                        let a, b, next = argument k
                        let d, e, after = argument next
                        total <- total + 2.4 + max (measure a b) (measure d e)
                        i <- after
                    | "sqrt" ->
                        let a, b, next = argument k
                        total <- total + 8.4 + measure a b
                        i <- next
                    | "text" | "operatorname" | "overline" | "tilde" | "mathsf" | "mathbf" | "mathcal" ->
                        let a, b, next = argument k
                        total <- total + measure a b
                        i <- next
                    | "left" | "right" -> i <- k
                    | "approx" | "geq" | "times" | "pm" | "cdot" | "cdots" | "ddots" -> total <- total + 13.4; i <- k
                    | "" -> total <- total + 2.0; i <- k + 1   // "\,"
                    | _ -> total <- total + 8.4; i <- k
                elif c = '^' || c = '_' then
                    let a, b, next = argument (i + 1)
                    total <- total + 0.5 + script * measure a b
                    i <- next
                else
                    // A sign between spaces is an operator with space around it.
                    let isOperator = i > 0 && latex[i - 1] = ' '
                    total <-
                        total + (match c with
                                 | ' ' | '{' | '}' -> 0.0
                                 | '.' | ',' -> 2.8
                                 | '(' | ')' -> 3.9
                                 | '+' | '-' -> if isOperator then 12.3 else 7.8
                                 | '=' -> 13.4
                                 | _ when Char.IsAsciiDigit c || c = 'i' -> 5.0
                                 | _ -> 7.0)
                    i <- i + 1
            total
        measure 0 latex.Length

    /// The part before the matrix ("J = "), and the rows of its cells; None when the body has no matrix.
    let private parts (body: string) =
        let start = body.IndexOf "\\begin{"
        if start < 0 || body.IndexOf("\\begin{aligned}", StringComparison.Ordinal) >= 0 then None
        else
            let first = body.IndexOf('\n', start)
            let last = body.IndexOf("\n\\end{", StringComparison.Ordinal)
            if first < 0 || last <= first then None
            else
                let rows =
                    body.Substring(first + 1, last - first - 1).Split '\n'
                    |> Array.map (fun line ->
                        let finish = line.IndexOf(" \\\\", StringComparison.Ordinal)
                        (if finish < 0 then line else line.Substring(0, finish)).Split " & ")
                Some (body.Substring(0, start), rows)

    /// A display "\[ … \]" of the body, smaller when its matrix is too wide, and whether it needs graphicx.
    let display (body: string) =
        let plain = "\\[\n" + body + "\n\\]"
        match parts body with
        | None -> plain, false
        | Some (label, rows) ->
            let columns = rows |> Array.map Array.length |> Array.max
            let cells = Seq.sum (seq { for c in 0 .. columns - 1 -> rows |> Array.map (fun row -> if c < row.Length then width row[c] else 0.0) |> Array.max })
            let content = width label + cells
            let fits (scale, separation) = scale * (content + 14.0) + 2.0 * separation * float columns <= textWidth
            if fits (1.0, 5.0) then plain, false
            else
                let sized command separation inner = $"{{\\{command}\\setlength{{\\arraycolsep}}{{{separation}pt}}\n{inner}\n}}"
                // The scales are those of the digits: smaller Computer Modern sizes are wider than in proportion.
                match [ "small", 0.93, 4; "footnotesize", 0.85, 3; "scriptsize", 0.8, 2 ] |> List.tryFind (fun (_, scale, separation) -> fits (scale, float separation)) with
                | Some (command, _, separation) -> sized command separation plain, false
                | None -> sized "scriptsize" 2 ("\\[\n\\resizebox{\\linewidth}{!}{$\\displaystyle\n" + body + "\n$}\n\\]"), true

    // ---- Results with a parameter (v0.9.0): never scaled below \scriptsize while a break helps ----

    /// Where a formula may break: before " + " and " - " at a depth of braces and parentheses, and at depth 0 before a
    /// factor in parentheses. Joined, the pieces are the formula.
    let private pieces level (formula: string) =
        let starts = ResizeArray [ 0 ]
        let mutable depth = 0
        for i in 0 .. formula.Length - 1 do
            match formula[i] with
            | '{' | '(' ->
                if formula[i] = '(' && depth = 0 && level = 0 then
                    let start = if i >= 5 && String.CompareOrdinal(formula, i - 5, "\\left", 0, 5) = 0 then i - 5 else i
                    if start > 0 && formula[start - 1] <> ' ' && formula[start - 1] <> '-' then starts.Add start
                depth <- depth + 1
            | '}' | ')' -> depth <- depth - 1
            | '+' | '-' when depth = level && i > 0 && formula[i - 1] = ' ' && i + 1 < formula.Length && formula[i + 1] = ' ' -> starts.Add i
            | _ -> ()
        starts |> Seq.distinct |> Seq.pairwise |> Seq.map (fun (a, b) -> formula.Substring(a, b - a)) |> List.ofSeq
        |> fun items -> items @ [ formula.Substring starts[starts.Count - 1] ]

    /// The formula in lines of at most limit points, as far as it has places to break. A factor wider than a line
    /// breaks between its terms, unless \left and \right hold it together.
    let wrap limit (formula: string) : string list =
        if width formula <= limit then [ formula ]
        else
            let items =
                pieces 0 formula |> List.collect (fun item -> if width item > limit && not (item.Contains "\\left") then pieces 1 item else [ item ])
            // A line that starts with a sign needs something before it, or the sign belongs to the number.
            let text (line: string) = if line.StartsWith "+ " || line.StartsWith "- " then "{} " + line.TrimEnd() else line.TrimEnd()
            (([], ""), items)
            ||> List.fold (fun (lines, line) item ->
                if line <> "" && width (line + item) > limit then text line :: lines, item else lines, line + item)
            |> fun (lines, line) -> List.rev (text line :: lines)

    /// The sides of " = " outside braces and parentheses.
    let private sides (formula: string) =
        let found = ResizeArray<string>()
        let mutable depth, start = 0, 0
        for i in 0 .. formula.Length - 1 do
            match formula[i] with
            | '{' | '(' -> depth <- depth + 1
            | '}' | ')' -> depth <- depth - 1
            | '=' when depth = 0 && i > 0 && formula[i - 1] = ' ' && i + 1 < formula.Length && formula[i + 1] = ' ' ->
                found.Add(formula.Substring(start, i - 1 - start))
                start <- i + 2
            | _ -> ()
        found.Add(formula.Substring start)
        List.ofSeq found

    /// A formula, or the lines of an aligned environment, broken to the text width.
    let private broken (body: string) =
        let opening, closing = "\\begin{aligned}\n", "\n\\end{aligned}"
        let isAligned = body.StartsWith opening && body.EndsWith closing
        let rows =
            if isAligned then
                body.Substring(opening.Length, body.Length - opening.Length - closing.Length).Split " \\\\\n"
                |> Array.map (fun line ->
                    match line.IndexOf("& ", StringComparison.Ordinal) with
                    | -1 -> "", line
                    | at -> line.Substring(0, at).Trim(), line.Substring(at + 2))
                |> List.ofArray
            else
                match sides body with
                // A name on the left stays there; a long left side has lines of its own.
                | left :: right :: rest when width left <= 100.0 -> (left, "= " + right) :: [ for side in rest -> "", "= " + side ]
                | left :: rest -> ("", left) :: [ for side in rest -> "", "= " + side ]
                | [] -> [ "", body ]
        let name = rows |> List.map (fst >> width) |> List.max
        if (if isAligned then rows |> List.forall (fun (_, right) -> name + width right <= textWidth) else width body <= textWidth) then None
        else
            let lines =
                rows |> List.collect (fun (left, right) ->
                    // 10 pt for the \quad of the lines that go on.
                    wrap (textWidth - name - 10.0) right |> List.mapi (fun i line -> if i = 0 then $"{left} & {line}" else $" & \\quad {line}"))
            Some (opening + String.Join(" \\\\\n", lines) + closing)

    /// A cell in lines of at most limit points: a polynomial between its terms, a fraction in its numerator and denominator.
    let private brokenCell limit (cell: string) =
        let stacked position limit (formula: string) =
            match wrap limit formula with
            | [ _ ] -> formula
            | lines -> $"\\begin{{array}}{{@{{}}{position}@{{}}}}" + String.Join(" \\\\ ", lines) + "\\end{array}"
        let close start =
            let mutable depth, i = 1, start + 1
            while i < cell.Length && depth > 0 do
                if cell[i] = '{' then depth <- depth + 1 elif cell[i] = '}' then depth <- depth - 1
                i <- i + 1
            i
        let at = cell.IndexOf("frac{", StringComparison.Ordinal)
        if width cell <= limit then cell
        elif at >= 0 && at <= 3 then
            let top = at + 4
            let bottom = close top
            let finish = if bottom < cell.Length && cell[bottom] = '{' then close bottom else 0
            if finish <> cell.Length then stacked "l" limit cell
            else
                let part a b = stacked "c" (limit - 12.0) (cell.Substring(a + 1, b - a - 2))
                $"{cell.Substring(0, top)}{{{part top bottom}}}{{{part bottom finish}}}"
        else stacked "l" limit cell

    /// A matrix in blocks of columns, each below a line that says which columns it has, in the size that needs the fewest
    /// blocks. A table keeps its first column in every block. Whether graphicx is needed: only for a single column that
    /// is too wide even with its cells broken.
    let private blocks (body: string) =
        let start = body.IndexOf("\\begin{", StringComparison.Ordinal)
        let firstLine = body.IndexOf('\n', start)
        let last = body.IndexOf("\n\\end{", StringComparison.Ordinal)
        let prefix, opening, closing = body.Substring(0, start), body.Substring(start, firstLine - start), body.Substring(last + 1)
        let bracket = if prefix.EndsWith "\\left[" || prefix.EndsWith "\\left(" then prefix.Substring(prefix.Length - 6) else ""
        let label = let text = prefix.Substring(0, prefix.Length - bracket.Length).Trim() in if text.EndsWith " =" then text.Substring(0, text.Length - 2) else text
        let rows =
            body.Substring(firstLine + 1, last - firstLine - 1).Split '\n'
            |> Array.map (fun line ->
                let finish = line.IndexOf(" \\\\", StringComparison.Ordinal)
                let cells = if finish < 0 then line else line.Substring(0, finish)
                cells.Split " & ", (if finish < 0 then "" else line.Substring finish))
        let count = rows |> Array.map (fst >> Array.length) |> Array.max
        let isArray = opening.StartsWith "\\begin{array}"
        /// Whether a bar follows each column.
        let bars = Array.create count false
        if isArray then
            let mutable column = -1
            for c in opening.Substring("\\begin{array}".Length) do
                if c = 'c' || c = 'l' then column <- column + 1 elif c = '|' && column >= 0 then bars[column] <- true
        let fixedColumns = if isArray && bracket = "" && bars[0] then 1 else 0
        let columnWidth c = rows |> Array.map (fun (cells, _) -> if c < cells.Length then width cells[c] else 0.0) |> Array.max
        let widths = Array.init count columnWidth
        /// The room for cells in a block of some columns at a size.
        let room (scale, separation) columns = (textWidth - 2.0 * separation * float columns) / scale - 14.0
        let pack size =
            let found = ResizeArray<int * int>()
            let mutable first, used = fixedColumns, 0.0
            let heading = Array.sum widths[0 .. fixedColumns - 1]
            for c in fixedColumns .. count - 1 do
                if c > first && heading + used + widths[c] > room size (fixedColumns + c + 1 - first) then
                    found.Add(first, c - 1)
                    first <- c
                    used <- 0.0
                used <- used + widths[c]
            found.Add(first, count - 1)
            found.ToArray()
        let command, size, ranges =
            [ "", (1.0, 5.0); "small", (0.93, 4.0); "footnotesize", (0.85, 3.0); "scriptsize", (0.8, 2.0) ]
            |> List.map (fun (command, size) -> command, size, pack size)
            |> List.minBy (fun (_, _, ranges) -> ranges.Length)   // the first, so the largest, of equals
        let mutable scaled = false
        let block (a, b) =
            let columns = Array.append [| 0 .. fixedColumns - 1 |] [| a .. b |]
            let limit = room size columns.Length
            let isWide = Array.sum (columns |> Array.map (fun c -> widths[c])) > limit
            let cell (text: string) = if isWide && fixedColumns = 0 then brokenCell limit text else text
            let lines = rows |> Array.map (fun (cells, finish) -> String.Join(" & ", columns |> Array.map (fun c -> cell cells[c])) + finish)
            let tooWide = isWide && (fixedColumns > 0 || rows |> Array.exists (fun (cells, _) -> wrap limit cells[a] |> List.exists (fun line -> width line > limit)
                                                                                                && width (cell cells[a]) > limit && not ((cell cells[a]).Contains "{array}")))
            let opening =
                if not isArray then opening
                else
                    // A bar before the first column of the block stays, a bar after its last one goes with the next block.
                    let spec = columns |> Array.map (fun c -> if bars[c] && c < b then "c|" else "c") |> String.concat ""
                    "\\begin{array}{" + (if fixedColumns = 0 && a > 0 && bars[a - 1] then "|" else "") + spec + "}"
            let matrix = bracket + opening + "\n" + String.Join("\n", lines) + "\n" + closing
            let inner =
                if tooWide then
                    scaled <- true
                    "\\[\n\\resizebox{\\linewidth}{!}{$\\displaystyle\n" + matrix + "\n$}\n\\]"
                else "\\[\n" + matrix + "\n\\]"
            let sized = if command = "" then inner else $"{{\\{command}\\setlength{{\\arraycolsep}}{{{int (snd size)}pt}}\n{inner}\n}}"
            let what = let a, b = a + 1 - fixedColumns, b + 1 - fixedColumns in if a = b then $"Column {a}" else $"Columns {a}--{b}"
            let owner = if label = "" then "" else $" of ${label}$"
            $"\n\\noindent {what}{owner}:\n{sized}"
        let text = ranges |> Array.map block |> String.concat "\n"
        text, scaled

    /// As display, for a result with a parameter: what is too wide even for \scriptsize is written in blocks of columns, and
    /// a formula without a matrix in several lines.
    let displayParameter (body: string) =
        if body.Contains "\\begin{cases}" then display body
        elif body.Contains "\\begin{aligned}" || not (body.Contains "\\begin{") then
            "\\[\n" + defaultArg (broken body) body + "\n\\]", false
        else
            match display body with
            | _, true -> blocks body
            | shown -> shown

    /// Whether display leaves the body at its size.
    let fits (body: string) = (fst (display body)).StartsWith "\\["
