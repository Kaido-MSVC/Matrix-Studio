namespace MatrixStudio.Core

open System

/// Makes wide matrices fit the text width of a LaTeX document (v0.7.0). Only LatexFormat's own output is measured: its
/// matrices have one row a line, " & " between the cells and \\ at the end of a row.
///
/// The rule: the natural width is the widest cell of each column, the space between the columns and the brackets, from
/// the metrics of Computer Modern at 10 pt. Beyond 340 pt (the article class has 345) the first of \small, \footnotesize
/// and \scriptsize that fits is used, each with less space between the columns; when even \scriptsize is too wide, the
/// matrix is scaled to the line with \resizebox (package graphicx). Digits are never dropped. LatexFormat writes a J
/// with approximate eigenvalues by name instead of scaling it (see displayed and namedJordan).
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

    /// Whether display leaves the body at its size.
    let fits (body: string) = (fst (display body)).StartsWith "\\["
