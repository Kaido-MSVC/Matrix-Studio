namespace MatrixStudio.Core.Tests

open System
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

[<TestClass>]
type LatexFormatTests() =
    let calculate operation mode (a: string array array) =
        MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = mode, A = a))
    let ascii (text: string) = text |> Seq.forall (fun c -> int c < 128)
    /// The rows and cells of the single environment in a Matrix result.
    let grid (latex: string) =
        let lines = latex.Split('\n')
        Assert.StartsWith("\\begin{", lines[0])
        Assert.StartsWith("\\end{", lines[lines.Length - 1])
        String.Join("\n", lines[1 .. lines.Length - 2]).Split(" \\\\\n") |> Array.map (fun row -> row.Split(" & "))
    let numbers rows columns = Array.init rows (fun r -> Array.init columns (fun c -> string (r * columns + c)))

    [<TestMethod>]
    member _.EveryCellFormatCoreWrites() =
        let cases =
            [ "5", false, "5"
              "-5", false, "-5"
              "7/3", false, "\\frac{7}{3}"
              "-1/3", false, "-\\frac{1}{3}"
              "7/3", true, "2.\\overline{3}"                      // ExactFormat.ToRepeating decides
              "-1/3", true, "-0.\\overline{3}"
              "1/8", true, "0.125"
              "1/9967", true, "\\frac{1}{9967}"                   // period too long: stays a fraction
              "2.(3)", false, "2.\\overline{3}"
              "0.1(6)", false, "0.1\\overline{6}"
              "1.5", false, "1.5"
              "-0.25", false, "-0.25"
              "1.2345E-05", false, "1.2345 \\times 10^{-5}"
              "1E+20", false, "1 \\times 10^{20}"
              "∞", false, "\\infty"
              "1.5+2i", false, "1.5 + 2i"
              "1.5-2E-03i", false, "1.5 - 2 \\times 10^{-3}\\,i"
              "-0.5-1i", false, "-0.5 - i"
              "0+1i", false, "i"                                  // a zero real part is left out
              "0-1i", false, "-i"
              "-0+2i", false, "2i"
              "0-2E-03i", false, "-2 \\times 10^{-3}\\,i"
              "0.000+1.5i", false, "1.5i"
              "NaN", false, "\\text{NaN}" ]
        for cell, repeating, expected in cases do
            Assert.AreEqual(expected, LatexFormat.Cell(cell, repeating), cell)

    [<TestMethod>]
    member _.AnythingElseIsRejected() =
        for cell in [ "\\input{x}"; "\\write18"; "$"; "{"; ""; "   "; "abc"; "1/0"; "1+2"; "2pi"; "1/2/3"; "0x10"; "1,5" ] do
            Assert.ThrowsExactly<ArgumentException>((fun () -> LatexFormat.Cell(cell, false) |> ignore), cell) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> LatexFormat.Matrix([| [| "1"; "\\input{x}" |] |], LatexOptions()) |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentOutOfRangeException>(fun () -> LatexOptions(MaxColumns = 11) |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentOutOfRangeException>(fun () -> LatexOptions(MaxRows = 65) |> ignore) |> ignore

    [<TestMethod>]
    member _.LargeMatricesAreShortened() =
        let options = LatexOptions()
        for rows, columns, shownRows, shownColumns in [ 21, 11, 20, 10; 64, 64, 20, 10; 1, 64, 1, 10; 64, 1, 20, 1; 20, 10, 20, 10 ] do
            let latex = LatexFormat.Matrix(numbers rows columns, options)
            let cells = grid latex
            let label = $"{rows} x {columns}"
            Assert.HasCount(shownRows, cells, label)
            for row in cells do Assert.HasCount(shownColumns, row, label)
            let elidedRows, elidedColumns = rows > 20, columns > 10
            // \ddots only where the elided row meets the elided column.
            for r in 0 .. cells.Length - 1 do
                for c in 0 .. cells[r].Length - 1 do
                    let rowGap, columnGap = elidedRows && r = shownRows - 2, elidedColumns && c = shownColumns - 2
                    let expected =
                        match rowGap, columnGap with
                        | true, true -> Some "\\ddots"
                        | true, false -> Some "\\vdots"
                        | false, true -> Some "\\cdots"
                        | false, false -> None
                    match expected with
                    | Some dots -> Assert.AreEqual(dots, cells[r][c], $"{label} [{r},{c}]")
                    | None -> Assert.DoesNotContain("dots", cells[r][c], $"{label} [{r},{c}]")
            // The last row and column are the matrix's own.
            Assert.AreEqual(string (rows * columns - 1), cells[shownRows - 1][shownColumns - 1], label)
        Assert.StartsWith("\\begin{pmatrix}", LatexFormat.Matrix(numbers 2 2, LatexOptions(Environment = LatexEnvironment.PMatrix)))

    [<TestMethod>]
    member _.OutputsAreNamedAndAscii() =
        let a = [| [| "4"; "1" |]; [| "2"; "3" |] |]
        let options = LatexOptions()
        let lu = LatexFormat.Result(calculate "lu" ArithmeticMode.Float a, "lu", ArithmeticMode.Float, options)
        for name in [ "P = "; "L = "; "U = " ] do Assert.Contains(name + "\\begin{bmatrix}", lu)
        let svd = LatexFormat.Result(calculate "svd" ArithmeticMode.Float a, "svd", ArithmeticMode.Float, options)
        for name in [ "U = "; "\\Sigma = "; "V^{\\mathsf{T}} = " ] do Assert.Contains(name, svd)
        // A rotation has the complex eigenvalues ±i.
        let rotation = [| [| "0"; "-1" |]; [| "1"; "0" |] |]
        let eigen = LatexFormat.Result(calculate "eigen" ArithmeticMode.Float rotation, "eigen", ArithmeticMode.Float, options)
        Assert.Contains("\\lambda = ", eigen)
        Assert.Contains("i \\\\\n-i", eigen)
        let solve =
            MatrixEngine.Calculate(CalculationRequest(Operation = "solve", Mode = ArithmeticMode.Exact,
                                                      A = [| [| "1"; "1" |]; [| "2"; "2" |] |], B = [| [| "1" |]; [| "2" |] |]))
        let solved = LatexFormat.Result(solve, "solve", ArithmeticMode.Exact, options)
        Assert.Contains("x = ", solved)
        Assert.Contains("% N: null-space basis", solved)
        Assert.Contains("N = ", solved)
        Assert.Contains(": solve (infinite), exact", solved)
        // A scalar result is the number alone; the header carries the version from the assembly.
        let det = LatexFormat.Result(calculate "determinant" ArithmeticMode.Exact a, "determinant", ArithmeticMode.Exact, options)
        let version = typeof<LatexFormat>.Assembly.GetName().Version
        Assert.AreEqual($"%% Matrix Studio {version.Major}.{version.Minor}.{version.Build}: determinant, exact\n10\n", det)
        let inverse = calculate "inverse" ArithmeticMode.Exact a
        let snippet = LatexFormat.Output(inverse.Outputs[0], "inverse", ArithmeticMode.Exact, options)
        Assert.EndsWith(": inverse, 2 x 2, exact", snippet.Split('\n')[0])
        for text in [ lu; svd; eigen; solved; det; snippet ] do Assert.IsTrue(ascii text, text)
        Assert.ThrowsExactly<ArgumentException>(fun () -> LatexFormat.Output(inverse.Outputs[0], "\\input{x}", ArithmeticMode.Exact, options) |> ignore) |> ignore

    [<TestMethod>]
    member _.DocumentsAndInputs() =
        let options = LatexOptions(RepeatingDecimals = true)
        let a = [| [| "3"; "0" |]; [| "0"; "8" |] |]
        let svd = calculate "svd" ArithmeticMode.Float a
        let document = LatexFormat.Document(svd, "svd", ArithmeticMode.Float, options)
        let lines = document.Split('\n')
        Assert.StartsWith("% Matrix Studio ", lines[0])
        CollectionAssert.AreEqual([| "\\documentclass{article}"; "\\usepackage{amsmath}"; "\\begin{document}" |], lines[1..3])
        Assert.AreEqual(3, document.Split("\\[").Length - 1)
        Assert.AreEqual(3, document.Split("\\]").Length - 1)
        Assert.EndsWith("\\end{document}\n", document)
        let inverse = calculate "inverse" ArithmeticMode.Exact a
        let single = LatexFormat.Document(inverse.Outputs[0], "inverse", ArithmeticMode.Exact, options)
        Assert.Contains("0.\\overline{3} & 0", single)
        let input = LatexFormat.Input([| [| "1/2"; "-3" |] |], "A", ArithmeticMode.Exact, LatexOptions())
        Assert.Contains("A = \\begin{bmatrix}\n\\frac{1}{2} & -3\n\\end{bmatrix}", input)
        Assert.Contains("matrix A, 1 x 2, exact", input)
        Assert.Contains("% B: 1 x 1\n\\[\nB = \\begin{bmatrix}", LatexFormat.Document([| [| "1" |] |], "B", ArithmeticMode.Float, LatexOptions()))
        for text in [ document; single; input ] do Assert.IsTrue(ascii text)
