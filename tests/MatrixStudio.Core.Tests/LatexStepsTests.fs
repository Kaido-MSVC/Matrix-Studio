namespace MatrixStudio.Core.Tests

open System
open System.Text.RegularExpressions
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

[<TestClass>]
type LatexStepsTests() =
    let request operation mode (a: string array array) (b: string array array) =
        CalculationRequest(Operation = operation, Mode = mode, A = a, B = b, ShowSteps = true)
    let calculate operation mode a b = MatrixEngine.Calculate(request operation mode a b)
    let latex (step: CalculationStep) = LatexFormat.Step(step, false)
    let ascii (text: string) = text |> Seq.forall (fun c -> int c < 128)
    let swapCase = [| [|"0";"1";"2"|]; [|"1";"2";"3"|]; [|"3";"1";"1"|] |]
    let rrefCase = [| [|"2";"1";"-1"|]; [|"-3";"-1";"2"|]; [|"-2";"1";"2"|] |]
    let inverseCase = [| [|"2";"1";"1"|]; [|"1";"3";"2"|]; [|"1";"0";"0"|] |]
    /// A dense 11 × 11 matrix with a non-zero determinant (diagonally dominant).
    let eleven = Array.init 11 (fun r -> Array.init 11 (fun c -> if r = c then "30" else string ((r * 7 + c * 3) % 5 + 1)))
    /// The step paragraphs of a report: their LaTeX descriptions, in order.
    let paragraphs (report: string) =
        Regex.Matches(report, @"^\\paragraph\{Step ([0-9]+)\} \\\((.*)\\\)$", RegexOptions.Multiline)
        |> Seq.map (fun m -> int m.Groups[1].Value, m.Groups[2].Value)
        |> Array.ofSeq

    [<TestMethod>]
    member _.EveryStepKindHasItsLatex() =
        let steps = (calculate "rref" ArithmeticMode.Exact swapCase [||]).Steps
        let pairs = steps |> Array.map (fun step -> step.Kind, latex step)
        CollectionAssert.AreEqual(
            [| StepKind.Text, "\\text{Start}"
               StepKind.SwapRows, "R_1 \\leftrightarrow R_2"
               StepKind.DivideRow, "R_1 \\div 1"
               StepKind.SubtractRowMultiple, "R_3 \\leftarrow R_3 - 3R_1"
               StepKind.DivideRow, "R_2 \\div 1"
               StepKind.SubtractRowMultiple, "R_1 \\leftarrow R_1 - 2R_2"
               StepKind.SubtractRowMultiple, "R_3 \\leftarrow R_3 + 5R_2"      // − (−5) reads as + 5
               StepKind.DivideRow, "R_3 \\div 2"
               StepKind.SubtractRowMultiple, "R_1 \\leftarrow R_1 + R_3"     // a multiple of 1 is not written
               StepKind.SubtractRowMultiple, "R_2 \\leftarrow R_2 - 2R_3" |],
            pairs)
        // Fractions; a negative divisor goes in parentheses.
        let fractions = (calculate "rref" ArithmeticMode.Exact [| [|"3";"1"|]; [|"1";"1"|] |] [||]).Steps |> Array.map latex
        CollectionAssert.Contains(fractions, "R_2 \\div \\frac{2}{3}")
        CollectionAssert.Contains(fractions, "R_1 \\leftarrow R_1 - \\frac{1}{3}R_2")
        Assert.AreEqual("R_1 \\div \\left(-2\\right)", latex (calculate "rref" ArithmeticMode.Exact [| [|"-2"|] |] [||]).Steps[1])
        Assert.AreEqual("R_1 \\div 0.\\overline{3}", LatexFormat.Step((calculate "rref" ArithmeticMode.Exact [| [|"1/3"|] |] [||]).Steps[1], true))
        // Multiplication: one cell of C at a time; the labels of a sum are text.
        let product = (calculate "multiply" ArithmeticMode.Float [| [|"1";"2"|]; [|"3";"4"|] |] [| [|"5";"6"|]; [|"7";"8"|] |]).Steps
        Assert.AreEqual(StepKind.ProductCell, product[1].Kind)
        Assert.AreEqual("c_{1,2} \\leftarrow \\sum_{k} a_{1,k} b_{k,2}", latex product[1])
        let sum = (calculate "add" ArithmeticMode.Exact [| [|"1"|] |] [| [|"2"|] |]).Steps |> Array.map latex
        CollectionAssert.AreEqual([| "\\text{A}"; "\\text{B}"; "\\text{Result}" |], sum)
        // Rows from 10 on are braced.
        let big = (calculate "inverse" ArithmeticMode.Exact eleven [||]).Steps |> Array.map latex
        Assert.IsTrue(big |> Array.exists (fun text -> text.StartsWith("R_{11} \\leftarrow R_{11} ")))

    [<TestMethod>]
    member _.StructuredFieldsMatchTheDescription() =
        let results =
            [ calculate "rref" ArithmeticMode.Exact swapCase [||]
              calculate "gaussian" ArithmeticMode.Float swapCase [||]
              calculate "inverse" ArithmeticMode.Float inverseCase [||]
              calculate "inverse" ArithmeticMode.Exact inverseCase [||]
              calculate "solve" ArithmeticMode.Exact rrefCase [| [|"8"|]; [|"-11"|]; [|"-3"|] |]
              calculate "multiply" ArithmeticMode.Exact [| [|"1";"2"|]; [|"3";"4"|] |] [| [|"5";"6"|]; [|"7";"8"|] |] ]
        for result in results do
            for step in result.Steps do
                let expected =
                    match step.Kind with
                    | StepKind.Text -> step.Description
                    | StepKind.SwapRows -> $"R{step.Row} ↔ R{step.SourceRow}"
                    | StepKind.DivideRow -> $"R{step.Row} ÷ ({step.Factor})"
                    | StepKind.SubtractRowMultiple -> $"R{step.Row} ← R{step.Row} − ({step.Factor}) × R{step.SourceRow}"
                    | StepKind.ProductCell -> $"C[{step.Row},{step.Column}] ← A row {step.Row} · B column {step.Column}"
                    | _ -> "unknown"
                Assert.AreEqual(expected, step.Description)
        // [A | I] and [A | b] carry the bar position; plain eliminations do not.
        Assert.IsTrue(results[3].Steps |> Array.forall (fun step -> step.SplitColumn = 3))
        Assert.IsTrue(results[4].Steps |> Array.forall (fun step -> step.SplitColumn = 3))
        Assert.IsTrue(results[0].Steps |> Array.forall (fun step -> step.SplitColumn = 0))
        // The JSON report gains no fields.
        let json = MatrixFiles.FormatReport(results[0], "json")
        for name in [ "Kind"; "Row"; "SourceRow"; "Column"; "Factor"; "SplitColumn" ] do
            Assert.DoesNotContain($"\"{name}\"", json)

    [<TestMethod>]
    member _.TextStepsAreWhitelisted() =
        Assert.AreEqual("\\text{Start}", LatexFormat.StepText "Start")
        Assert.AreEqual("\\text{Step 2: (a, b); c-d.}", LatexFormat.StepText "Step 2: (a, b); c-d.")
        for bad in [ ""; "a\\b"; "{x}"; "$x$"; "50%"; "a_b"; "x^2"; "a&b"; "#1"; "~"; "é"; "R1 ↔ R2"; "2 × 3"; "a\nb"; String('a', 81) ] do
            Assert.ThrowsExactly<ArgumentException>(fun () -> LatexFormat.StepText bad |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> LatexFormat.StepText null |> ignore) |> ignore

    [<TestMethod>]
    member _.ReportStepsFollowTheTextReport() =
        for operation, a in [ "rref", rrefCase; "inverse", inverseCase ] do
            let req = request operation ArithmeticMode.Exact a [||]
            let result = MatrixEngine.Calculate req
            let report = LatexFormat.Report(req, result, LatexOptions(), CancellationToken.None)
            let text = MatrixFiles.FormatReport(result, "txt")
            let textSteps = Regex.Matches(text, @"^([0-9]+)\. (.*?)\r?$", RegexOptions.Multiline) |> Seq.map (fun m -> m.Groups[2].Value) |> Array.ofSeq
            let steps = paragraphs report
            Assert.AreEqual(textSteps.Length, steps.Length, operation)
            Assert.IsGreaterThan(3, steps.Length)
            steps |> Array.iteri (fun i (number, description) ->
                Assert.AreEqual(i + 1, number)
                Assert.AreEqual(textSteps[i], result.Steps[i].Description)
                Assert.AreEqual(latex result.Steps[i], description))
            Assert.IsTrue(ascii report)
            Assert.StartsWith("% Matrix Studio ", report)
            Assert.Contains("\\documentclass{article}\n\\usepackage{amsmath}\n\\renewcommand{\\arraystretch}{1.4}\n\\begin{document}\n", report)
            // Only reports stretch the rows: the snippet and the single-output document are unchanged.
            Assert.DoesNotContain("arraystretch", LatexFormat.Document(result, operation, ArithmeticMode.Exact, LatexOptions()))
            Assert.DoesNotContain("arraystretch", LatexFormat.Result(result, operation, ArithmeticMode.Exact, LatexOptions()))
            Assert.EndsWith("\\end{document}\n", report)
            Assert.DoesNotContain("align", report)
            Assert.DoesNotContain("MaxMatrixCols", report)
            Assert.Contains("\\subsection*{Input}\n% A: 3 x 3\n\\[\nA = \\begin{bmatrix}", report)
            Assert.Contains("Operation: " + operation, report)
        // The inverse steps show [A | I] with a bar; pmatrix brackets it with parentheses.
        let req = request "inverse" ArithmeticMode.Exact inverseCase [||]
        let result = MatrixEngine.Calculate req
        Assert.Contains("\\[\n\\left[\\begin{array}{ccc|ccc}\n2 & 1 & 1 & 1 & 0 & 0 \\\\", LatexFormat.Report(req, result, LatexOptions(), CancellationToken.None))
        let parenthesized = LatexFormat.Report(req, result, LatexOptions(Environment = LatexEnvironment.PMatrix), CancellationToken.None)
        Assert.Contains("\\left(\\begin{array}{ccc|ccc}", parenthesized)
        Assert.Contains("\\end{array}\\right)", parenthesized)

    [<TestMethod>]
    member _.WideStepsAreWrittenInFull() =
        let req = request "inverse" ArithmeticMode.Exact eleven [||]
        let result = MatrixEngine.Calculate req
        let report = LatexFormat.Report(req, result, LatexOptions(), CancellationToken.None)
        Assert.Contains("\\usepackage{amsmath}\n\\renewcommand{\\arraystretch}{1.4}\n\\setcounter{MaxMatrixCols}{22}\n\\begin{document}", report)
        Assert.AreEqual(result.Steps.Length, (paragraphs report).Length)
        Assert.DoesNotContain("\\cdots", report)
        Assert.DoesNotContain("\\vdots", report)
        let spec = "{" + String('c', 11) + "|" + String('c', 11) + "}"
        Assert.AreEqual(result.Steps.Length, report.Split("\\left[\\begin{array}" + spec).Length - 1)
        // Every row of every step has 22 entries.
        let rows =
            Regex.Matches(report, @"\\begin\{array\}\{[c|]+\}\n(.*?)\n\\end\{array\}", RegexOptions.Singleline)
            |> Seq.collect (fun m -> m.Groups[1].Value.Split(" \\\\\n"))
            |> Array.ofSeq
        Assert.AreEqual(result.Steps.Length * 11, rows.Length)
        Assert.IsTrue(rows |> Array.forall (fun row -> row.Split(" & ").Length = 22))
        Assert.IsTrue(ascii report)

    [<TestMethod>]
    member _.ReportResultAndWarnings() =
        // No solution: the status and "No outputs."; float residual as a number.
        let a = [| [|"1";"2";"3"|]; [|"2";"4";"6"|]; [|"1";"1";"1"|] |]
        let none = request "solve" ArithmeticMode.Exact a [| [|"6"|]; [|"13"|]; [|"3"|] |]
        let report = LatexFormat.Report(none, MatrixEngine.Calculate none, LatexOptions(), CancellationToken.None)
        Assert.Contains("Status: inconsistent.\nNo outputs.", report)
        Assert.Contains("Size: $A$: $3 \\times 3$, $B$: $3 \\times 1$", report)
        Assert.Contains("\\left[\\begin{array}{ccc|c}", report)
        // A Core warning with × becomes $\times$; steps over 11 x 11 are not shown.
        let twelve = Array.init 12 (fun r -> Array.init 12 (fun c -> if r = c then "2" else "0"))
        let warned = request "inverse" ArithmeticMode.Float twelve [||]
        let text = LatexFormat.Report(warned, MatrixEngine.Calculate warned, LatexOptions(), CancellationToken.None)
        Assert.Contains("\\subsection*{Warnings}\n\\begin{itemize}\n\\item Inverse steps are available for matrices up to 11 $\\times$ 11.\n\\end{itemize}", text)
        Assert.DoesNotContain("\\subsection*{Steps}", text)
        // A determinant is a scalar; a generator has no inputs.
        let det = CalculationRequest(Operation = "determinant", Mode = ArithmeticMode.Exact, A = [| [|"1";"2"|]; [|"3";"4"|] |])
        Assert.Contains("% scalar\n\\[\n-2\n\\]", LatexFormat.Report(det, MatrixEngine.Calculate det, LatexOptions(), CancellationToken.None))
        let generated = CalculationRequest(Operation = "identity", Rows = 2, Columns = 2)
        let identity = LatexFormat.Report(generated, MatrixEngine.Calculate generated, LatexOptions(), CancellationToken.None)
        Assert.Contains("Size: generated $2 \\times 2$", identity)
        Assert.DoesNotContain("\\subsection*{Input}", identity)

    [<TestMethod>]
    member _.FormatErrorsNameTex() =
        // The GUI translates these exact texts (MainWindow.LocalizeMessage).
        let report = calculate "rref" ArithmeticMode.Exact rrefCase [||]
        let reportError = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.FormatReport(report, "csv") |> ignore)
        Assert.AreEqual("A report can be exported as TXT, JSON or TEX.", reportError.Message)
        let matrixError = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.Format(rrefCase, "xml") |> ignore)
        Assert.AreEqual("A matrix can be exported as CSV, TSV, JSON, TXT or TEX.", matrixError.Message)
