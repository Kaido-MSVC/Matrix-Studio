namespace MatrixStudio.Core.Tests

open System
open System.Text.RegularExpressions
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// The v0.5.0 steps (stage 4): ReadBasis, CofactorCell, CofactorTerm and ReplaceColumn on the report's examples,
/// their TXT, JSON and LaTeX forms, the size limits, and results that do not depend on the steps.
[<TestClass>]
type StepsV050Tests() =
    let parse (text: string) =
        text.Split('\n') |> Array.map (fun row -> row.Split(',', StringSplitOptions.TrimEntries))

    let request (configure: CalculationRequest -> unit) operation mode a b steps =
        let r = CalculationRequest(Operation = operation, Mode = mode, A = a, B = b, ShowSteps = steps)
        configure r
        r

    let run configure operation mode a b = MatrixEngine.Calculate(request configure operation mode a b true)

    let exact operation a b = run ignore operation ArithmeticMode.Exact a b

    /// The report's title of a step: words in text mode, each formula in its own \( \).
    let latex (step: CalculationStep) = LatexFormat.StepHeading(step, false)

    let ascii (text: string) = text |> Seq.forall (fun c -> int c < 128)

    let column (values: string list) = values |> List.map (fun v -> [| v |]) |> Array.ofList

    let descriptions (result: CalculationResult) = result.Steps |> Array.map (fun step -> step.Description)

    let ofKind kind (result: CalculationResult) = result.Steps |> Array.filter (fun step -> step.Kind = kind)

    let assertCells (expected: string array array) (actual: string array array) (message: string) =
        Assert.AreEqual(expected.Length, actual.Length, message)
        Array.iter2 (fun (e: string array) (a: string array) -> CollectionAssert.AreEqual(e, a, message)) expected actual

    /// A dense n × n matrix with a non-zero determinant (diagonally dominant).
    let dominant n = Array.init n (fun r -> Array.init n (fun c -> if r = c then string (3 * n) else string ((r * 7 + c * 3) % 5 + 1)))

    let e1 = parse "1,2,0,1\n2,4,1,4\n3,6,1,5"
    let e2 = parse "2,1,1\n1,3,2\n1,0,0"
    let e3 = parse "1,2,3\n4,5,6\n7,8,9"
    let b2 = column [ "1"; "2"; "3" ]
    let four = parse "1,2,3,4\n0,1,2,3\n1,0,1,2\n2,1,0,1"

    [<TestMethod>]
    member _.SubspacesReadTheirBasesE1() =
        let result = exact "subspaces" e1 [||]
        let read = ofKind StepKind.ReadBasis result
        CollectionAssert.AreEqual(
            [| "Pivot columns 1, 3: C(A) is columns 1, 3 of A"
               "Nonzero rows 1, 2 of the RREF: R(A)"
               "Free variables x2, x4: x2 = 1, x4 = 0 gives N(A) basis vector 1"
               "Free variables x2, x4: x2 = 0, x4 = 1 gives N(A) basis vector 2"
               "Free variable y3: y3 = 1 gives N(Aᵀ) basis vector 1" |],
            read |> Array.map (fun step -> step.Description))
        // RREF(A), the readings of A, the two snapshots of Aᵀ, then N(Aᵀ) (decision 2).
        let all = descriptions result
        Assert.AreEqual("Start", all[0])
        CollectionAssert.AreEqual([| "Transpose"; "Transpose RREF" |], all[all.Length - 3 .. all.Length - 2])
        CollectionAssert.AreEqual([| 1; 3 |], read[0].Pivots)
        assertCells (parse "1,0\n2,1\n3,1") read[0].Snapshot.Cells "C(A)"
        assertCells (parse "1,2,0,1\n0,0,1,2") read[1].Snapshot.Cells "R(A)"
        CollectionAssert.AreEqual([| 2; 4 |], read[2].FreeColumns)
        Assert.AreEqual(4, read[3].FreeIndex)
        assertCells (column [ "-2"; "1"; "0"; "0" ]) read[2].Snapshot.Cells "x2 = 1"
        assertCells (column [ "-1"; "0"; "-2"; "1" ]) read[3].Snapshot.Cells "x4 = 1"
        assertCells (column [ "-1"; "-1"; "1" ]) read[4].Snapshot.Cells "N(Aᵀ)"
        CollectionAssert.AreEqual(
            [| "Pivot columns \\(1, 3\\) \\(\\Rightarrow\\) \\(C(A) =\\) columns \\(1, 3\\) of \\(A\\)"
               "Nonzero rows \\(1, 2\\) of the RREF \\(\\Rightarrow\\) \\(R(A)\\)"
               "Free variables \\(x_{2}, x_{4}\\): \\(x_{2} = 1\\), \\(x_{4} = 0\\) \\(\\Rightarrow \\mathbf{v} \\in N(A)\\)"
               "Free variables \\(x_{2}, x_{4}\\): \\(x_{2} = 0\\), \\(x_{4} = 1\\) \\(\\Rightarrow \\mathbf{v} \\in N(A)\\)"
               "Free variable \\(y_{3}\\): \\(y_{3} = 1\\) \\(\\Rightarrow \\mathbf{v} \\in N(A^{\\mathsf{T}})\\)" |],
            read |> Array.map latex)
        // In math mode (LatexFormat.Step) the words are \text{}.
        Assert.AreEqual("\\text{Pivot columns } 1, 3 \\Rightarrow C(A) = \\text{ columns } 1, 3 \\text{ of } A", LatexFormat.Step(read[0], false))
        // The TXT report lists each description; the JSON report gains no fields.
        let text = MatrixFiles.FormatReport(result, "txt")
        // 11 since v1.0 (13 before): the two "R ÷ (1)" steps of the RREF are left out.
        Assert.Contains("11. Free variable y3: y3 = 1 gives N(Aᵀ) basis vector 1", text)
        let json = MatrixFiles.FormatReport(result, "json")
        Assert.Contains("Pivot columns 1, 3: C(A) is columns 1, 3 of A", json)
        for name in [ "Kind"; "Reading"; "Space"; "Pivots"; "FreeColumns"; "FreeIndex"; "Count"; "Element"; "Minor"; "Value"; "Depth"; "Terminal" ] do
            Assert.DoesNotContain($"\"{name}\"", json)

    [<TestMethod>]
    member _.IntegerBasisShowsTheFactor() =
        // N([2 1]) = (−1/2, 1), times 2 = (−1, 2).
        let result = run (fun r -> r.IntegerBasis <- true) "null-space" ArithmeticMode.Exact (parse "2,1") [||]
        let read = ofKind StepKind.ReadBasis result
        CollectionAssert.AreEqual([| "free-variable"; "integer" |], read |> Array.map (fun step -> step.Reading))
        assertCells (column [ "-1/2"; "1" ]) read[0].Snapshot.Cells "read"
        Assert.AreEqual("N(A) vector 1 scaled by 2 to integer entries", read[1].Description)
        Assert.AreEqual("2", read[1].Factor)
        assertCells (column [ "-1"; "2" ]) read[1].Snapshot.Cells "scaled"
        Assert.AreEqual("\\(N(A)\\), vector \\(1\\) scaled by \\(2\\) to integer entries", latex read[1])
        // Off: no integer step.
        Assert.AreEqual(1, (ofKind StepKind.ReadBasis (exact "null-space" (parse "2,1") [||])).Length)

    [<TestMethod>]
    member _.EveryBasisOperationReadsItsResult() =
        let reading operation a b = ofKind StepKind.ReadBasis (exact operation a b) |> Array.map (fun step -> step.Reading, latex step)
        CollectionAssert.AreEqual(
            [| "dependent", "Column \\(3\\) is not a pivot column: \\(x_{3} = 1\\) \\(\\Rightarrow c\\)" |], reading "independence" e3 [||])
        CollectionAssert.AreEqual(
            [| "independent", "Every column is a pivot column: linearly independent" |], reading "independence" e2 [||])
        CollectionAssert.AreEqual(
            [| "in-span", "The last column is not a pivot column: \\(\\mathbf{v} \\in \\operatorname{span}\\) \\(\\Rightarrow c\\)" |],
            reading "span" (parse "1,0\n0,1\n0,0") (column [ "2"; "3"; "0" ]))
        let outside = exact "span" (parse "1,0\n0,1\n0,0") (column [ "2"; "3"; "1" ])
        let last = (ofKind StepKind.ReadBasis outside)[0]
        Assert.AreEqual("not-in-span", last.Reading)
        Assert.AreEqual(2, last.SplitColumn)
        CollectionAssert.AreEqual(
            [| "pivot-columns", "Pivot columns \\(1, 2\\) \\(\\Rightarrow\\) \\(\\mathcal{B} =\\) columns \\(1, 2\\) of \\(A\\)" |],
            reading "basis" e3 [||])
        // Report examples: {(1,1,0)} gains e1 and e3; B = {(1,1), (1,−1)}, v = (3,1); P from [C | B].
        let extended = exact "extend-basis" (column [ "1"; "1"; "0" ]) [||]
        let step = (ofKind StepKind.ReadBasis extended)[0]
        Assert.AreEqual("Column 1 is the vector and columns 2 to 4 are e1 to e3; pivot columns 1, 2, 4 add e1, e3", step.Description)
        Assert.AreEqual(
            "Column 1 is the vector and columns \\(2\\) to \\(4\\) are \\(\\mathbf{e}_{1}, \\ldots, \\mathbf{e}_{3}\\); pivot columns "
            + "\\(1, 2, 4\\) \\(\\Rightarrow\\) \\(\\mathbf{e}_{1}, \\mathbf{e}_{3}\\)", latex step)
        // Two vectors: plural.
        let two = (ofKind StepKind.ReadBasis (exact "extend-basis" (parse "1,0\n1,0\n0,1") [||]))[0]
        Assert.StartsWith("Columns 1 to 2 are the vectors and columns 3 to 5", two.Description)
        Assert.StartsWith("Columns 1 to \\(2\\) are the vectors and columns \\(3\\) to \\(5\\)", latex two)
        CollectionAssert.AreEqual(
            [| "coordinates", "Last column of the RREF \\(\\Rightarrow [\\mathbf{v}]_{\\mathcal{B}}\\)" |],
            reading "coordinates" (parse "1,1\n1,-1") (column [ "3"; "1" ]))
        CollectionAssert.AreEqual(
            [| "change-of-basis", "\\(\\operatorname{RREF}([C \\mid B])\\) \\(= [I \\mid P]\\) \\(\\Rightarrow P_{\\mathcal{B} \\to \\mathcal{C}}\\)" |],
            reading "change-of-basis" (parse "1,1\n0,1") (parse "1,1\n1,-1"))

    [<TestMethod>]
    member _.CofactorCellsE2() =
        let result = exact "adjugate" e2 [||]
        let cells = ofKind StepKind.CofactorCell result
        Assert.AreEqual(9, cells.Length)
        Assert.AreEqual("A", result.Steps[0].Description)
        Assert.AreEqual("Transpose", result.Steps[10].Description)
        Assert.AreEqual(11, result.Steps.Length)
        Assert.AreEqual("C[1,2] = (−1)^(1+2) · M[1,2], M[1,2] = -2: C[1,2] = 2", cells[1].Description)
        Assert.AreEqual("\\(C_{1,2}\\) \\(= (-1)^{1+2} M_{1,2}\\) \\(= (-1)^{1+2} \\cdot \\left(-2\\right)\\) \\(= 2\\)", latex cells[1])
        CollectionAssert.AreEqual([| "0"; "2"; "-3"; "0"; "-1"; "1"; "-1"; "-3"; "5" |], cells |> Array.map (fun step -> step.Value))
        // The snapshot fills C one entry at a time; the last one is the cofactor matrix.
        assertCells (parse "0,2,0\n0,0,0\n0,0,0") cells[1].Snapshot.Cells "C so far"
        assertCells (parse "0,2,-3\n0,-1,1\n-1,-3,5") cells[8].Snapshot.Cells "C"
        assertCells (parse "0,0,-1\n2,-1,-3\n-3,1,5") result.Steps[10].Snapshot.Cells "adj(A)"
        // cofactor-matrix: the same cells, no transpose; floating point too.
        Assert.AreEqual(10, (exact "cofactor-matrix" e2 [||]).Steps.Length)
        let float = ofKind StepKind.CofactorCell (run ignore "cofactor-matrix" ArithmeticMode.Float e2 [||])
        Assert.AreEqual(9, float.Length)
        Assert.AreEqual("2", float[1].Value)

    [<TestMethod>]
    member _.CofactorTermsE2AndFourByFour() =
        let result = exact "cofactor-expansion" e2 [||]
        let terms = ofKind StepKind.CofactorTerm result
        Assert.AreEqual(3, terms.Length)
        Assert.AreEqual("a[1,2]·C[1,2] = 1 · (−1)^(1+2) · (1·0 − 2·1) = 2", terms[1].Description)
        Assert.AreEqual("\\(a_{1,2} C_{1,2}\\) \\(= 1 \\cdot (-1)^{1+2} \\cdot \\left(1 \\cdot 0 - 2 \\cdot 1\\right)\\) \\(= 2\\)", latex terms[1])
        // The report's form in math mode.
        Assert.AreEqual("a_{1,2} C_{1,2} = 1 \\cdot (-1)^{1+2} \\cdot \\left(1 \\cdot 0 - 2 \\cdot 1\\right) = 2", LatexFormat.Step(terms[1], false))
        CollectionAssert.AreEqual([| "1"; "2"; "1"; "0" |], terms[1].Terminal)
        // Along row 2 the report's form, a 2 × 2 minor written out.
        let row2 = ofKind StepKind.CofactorTerm (run (fun r -> r.ExpansionIndex <- 2) "cofactor-expansion" ArithmeticMode.Exact e2 [||])
        Assert.AreEqual("\\(a_{2,1} C_{2,1}\\) \\(= 1 \\cdot (-1)^{2+1} \\cdot \\left(1 \\cdot 0 - 1 \\cdot 0\\right)\\) \\(= 0\\)", latex row2[0])
        // 4 × 4: the full recursion, 4 minors of order 3 and 12 of order 2 (with their 2 × 2 determinants).
        let full = exact "cofactor-expansion" four [||]
        let steps = ofKind StepKind.CofactorTerm full
        Assert.AreEqual(16, steps.Length)
        Assert.AreEqual(17, full.Steps.Length)
        CollectionAssert.AreEqual([| 1; 2; 2; 2 |], steps[0 .. 3] |> Array.map (fun step -> step.Depth))
        Assert.AreEqual("\\(a_{1,1} C_{1,1}\\) \\(= 1 \\cdot (-1)^{1+1} \\cdot 2\\) \\(= 2\\)", latex steps[0])
        Assert.AreEqual("Level \\(2\\): \\(m_{1,2} C_{1,2}\\) \\(= 2 \\cdot (-1)^{1+2} \\cdot \\left(0 \\cdot 1 - 2 \\cdot 1\\right)\\) \\(= 4\\)", latex steps[2])
        Assert.IsNull(steps[0].Terminal)
        // The depth-1 terms are the output's.
        let output = (full.Outputs |> Array.find (fun o -> o.Name = "terms")).Cells |> Array.map (fun row -> row[0])
        CollectionAssert.AreEqual(output, steps |> Array.filter (fun step -> step.Depth = 1) |> Array.map (fun step -> step.Value))

    [<TestMethod>]
    member _.ReplaceColumnE2() =
        let result = exact "cramer" e2 b2
        let steps = ofKind StepKind.ReplaceColumn result
        Assert.AreEqual(5, steps.Length)
        Assert.AreEqual(5, result.Steps.Length)
        CollectionAssert.AreEqual(
            [| "det(A) = -1"
               "A1: column 1 replaced by b, det(A1) = -3"
               "A2: column 2 replaced by b, det(A2) = -9"
               "A3: column 3 replaced by b, det(A3) = 14"
               "x_i = det(A_i) / det(A)" |], descriptions result)
        CollectionAssert.AreEqual(
            [| "\\(\\det(A)\\) \\(= -1\\)"
               "\\(A_{1}\\): column \\(1\\) replaced by \\(\\mathbf{b}\\), \\(\\det(A_{1})\\) \\(= -3\\)"
               "\\(A_{2}\\): column \\(2\\) replaced by \\(\\mathbf{b}\\), \\(\\det(A_{2})\\) \\(= -9\\)"
               "\\(A_{3}\\): column \\(3\\) replaced by \\(\\mathbf{b}\\), \\(\\det(A_{3})\\) \\(= 14\\)"
               "\\(x_i = \\frac{\\det(A_i)}{\\det(A)}\\), \\(\\det(A)\\) \\(= -1\\)" |], steps |> Array.map latex)
        assertCells (parse "1,1,1\n2,3,2\n3,0,0") steps[1].Snapshot.Cells "A1"
        assertCells (column [ "3"; "9"; "-14" ]) steps[4].Snapshot.Cells "x"
        let float = run ignore "cramer" ArithmeticMode.Float e2 b2
        CollectionAssert.AreEqual(Array.map (fun (step: CalculationStep) -> step.Reading) steps,
                                  ofKind StepKind.ReplaceColumn float |> Array.map (fun step -> step.Reading))

    [<TestMethod>]
    member _.SizeLimits() =
        let warnings (result: CalculationResult) = result.Warnings
        let cells = "Cofactor steps are available for matrices up to 6 × 6."
        let six = exact "adjugate" (dominant 6) [||]
        Assert.AreEqual(38, six.Steps.Length)
        CollectionAssert.DoesNotContain(warnings six, cells)
        let seven = exact "adjugate" (dominant 7) [||]
        Assert.AreEqual(0, seven.Steps.Length)
        CollectionAssert.Contains(warnings seven, cells)
        CollectionAssert.Contains(warnings (run ignore "cofactor-matrix" ArithmeticMode.Float (dominant 7) [||]), cells)
        let expansion = "Cofactor expansion steps are available for matrices up to 10 × 10."
        for n, expected in [ 4, 17; 5, 6; 10, 11; 11, 0 ] do
            let result = exact "cofactor-expansion" (dominant n) [||]
            Assert.AreEqual(expected, result.Steps.Length, $"n = {n}")
            Assert.AreEqual((n = 11), Array.contains expansion result.Warnings, $"n = {n}")
            if n = 5 then
                Assert.IsTrue(ofKind StepKind.CofactorTerm result |> Array.forall (fun step -> step.Depth = 1 && isNull step.Terminal))
        let cramer = "Cramer steps are available for matrices up to 16 × 16."
        let b n = Array.init n (fun r -> [| string (r + 1) |])
        let sixteen = exact "cramer" (dominant 16) (b 16)
        Assert.AreEqual(18, sixteen.Steps.Length)
        CollectionAssert.DoesNotContain(warnings sixteen, cramer)
        let seventeen = exact "cramer" (dominant 17) (b 17)
        Assert.AreEqual(0, seventeen.Steps.Length)
        CollectionAssert.Contains(warnings seventeen, cramer)

    [<TestMethod>]
    member _.ResultsDoNotDependOnTheSteps() =
        let cases =
            [ "subspaces", e1, [||], ArithmeticMode.Exact
              "subspaces", e1, [||], ArithmeticMode.Float
              "null-space", e1, [||], ArithmeticMode.Exact
              "independence", e3, [||], ArithmeticMode.Exact
              "span", e3, column [ "1"; "1"; "1" ], ArithmeticMode.Exact
              "basis", e1, [||], ArithmeticMode.Exact
              "extend-basis", column [ "1"; "1"; "0" ], [||], ArithmeticMode.Exact
              "coordinates", parse "1,1\n1,-1", column [ "3"; "1" ], ArithmeticMode.Exact
              "change-of-basis", parse "1,1\n0,1", parse "1,1\n1,-1", ArithmeticMode.Exact
              "cofactor-matrix", e2, [||], ArithmeticMode.Exact
              "adjugate", e3, [||], ArithmeticMode.Exact
              "adjugate", e2, [||], ArithmeticMode.Float
              "cofactor-expansion", four, [||], ArithmeticMode.Exact
              "cofactor-expansion", dominant 6, [||], ArithmeticMode.Float
              "cramer", e2, b2, ArithmeticMode.Exact
              "cramer", e2, b2, ArithmeticMode.Float ]
        for operation, a, b, mode in cases do
            let integer = (mode = ArithmeticMode.Exact)
            let off = MatrixEngine.Calculate(request (fun r -> r.IntegerBasis <- integer) operation mode a b false)
            let on = MatrixEngine.Calculate(request (fun r -> r.IntegerBasis <- integer) operation mode a b true)
            Assert.AreEqual(0, off.Steps.Length, operation)
            Assert.IsGreaterThan(0, on.Steps.Length, operation)
            Assert.AreEqual(off.Status, on.Status, operation)
            Assert.AreEqual(off.Outputs.Length, on.Outputs.Length, operation)
            Array.iter2 (fun (x: ResultMatrix) (y: ResultMatrix) ->
                Assert.AreEqual(x.Name, y.Name, operation)
                assertCells x.Cells y.Cells $"{operation} {mode}") off.Outputs on.Outputs

    [<TestMethod>]
    member _.LatexReportsAreAsciiAndFollowTheSteps() =
        let reports =
            [ request ignore "subspaces" ArithmeticMode.Exact e1 [||] true
              request (fun r -> r.IntegerBasis <- true) "subspaces" ArithmeticMode.Exact e1 [||] true
              request ignore "adjugate" ArithmeticMode.Exact e2 [||] true
              request ignore "cofactor-expansion" ArithmeticMode.Exact four [||] true
              request ignore "cramer" ArithmeticMode.Exact e2 b2 true
              request ignore "adjugate" ArithmeticMode.Float e3 [||] true ]
        for req in reports do
            let result = MatrixEngine.Calculate req
            let report = LatexFormat.Report(req, result, LatexOptions(), CancellationToken.None)
            Assert.IsTrue(ascii report, req.Operation)
            let paragraphs = Regex.Matches(report, @"^\\paragraph\{Step ([0-9]+)\} (.*)$", RegexOptions.Multiline)
            Assert.AreEqual(result.Steps.Length, paragraphs.Count, req.Operation)
            for i in 0 .. result.Steps.Length - 1 do
                let step = result.Steps[i]
                // The v0.5.0 titles are ragged right; row operations and labels keep the v0.4.0 form.
                let added = [ StepKind.ReadBasis; StepKind.CofactorCell; StepKind.CofactorTerm; StepKind.ReplaceColumn ]
                let expected =
                    if List.contains step.Kind added then "{\\raggedright " + latex step + "\\par}"
                    else latex step
                Assert.AreEqual(expected, paragraphs[i].Groups[2].Value)

    [<TestMethod>]
    member _.UnknownStepContentIsRejected() =
        let snapshot = (exact "cramer" e2 b2).Steps[0].Snapshot
        let step kind (detail: StepDetail) row column factor = CalculationStep("x", snapshot, kind, row, 0, column, factor, 0, detail)
        let empty = StepDetail.Empty
        let reject (s: CalculationStep) = Assert.ThrowsExactly<ArgumentException>(fun () -> latex s |> ignore) |> ignore
        reject (step StepKind.ReadBasis { empty with Reading = "pivot-columns"; Space = "\\input{x}"; Pivots = [| 1 |] } 0 0 null)
        reject (step StepKind.ReadBasis { empty with Reading = "\\input{x}"; Space = "C(A)"; Pivots = [| 1 |] } 0 0 null)
        reject (step StepKind.ReadBasis { empty with Reading = "pivot-columns"; Space = "C(A)"; Pivots = [||] } 0 0 null)
        reject (step StepKind.ReadBasis { empty with Reading = "free-variable"; Space = "N(A)"; Free = [| 2 |]; FreeIndex = 3 } 0 0 null)
        reject (step StepKind.ReadBasis { empty with Reading = "integer"; Space = "N(A)"; FreeIndex = 1 } 0 0 "x}")
        reject (step StepKind.CofactorCell { empty with Minor = "1"; Value = "\\def" } 1 1 null)
        reject (step StepKind.CofactorCell { empty with Minor = "1"; Value = "1" } 0 1 null)
        reject (step StepKind.CofactorTerm { empty with Element = "1"; Minor = "1"; Value = "1"; Depth = 0 } 1 1 null)
        reject (step StepKind.CofactorTerm { empty with Element = "1"; Value = "1"; Depth = 1; Terminal = [| "1"; "2"; "3" |] } 1 1 null)
        reject (step StepKind.ReplaceColumn { empty with Reading = "other"; Value = "1" } 0 1 null)
        reject (step StepKind.ReplaceColumn { empty with Reading = "column"; Value = null } 0 1 null)
        reject (step (enum<StepKind> 99) empty 1 1 null)
        // A well-formed one passes.
        Assert.AreEqual("\\(\\det(A)\\) \\(= 2\\)", latex (step StepKind.ReplaceColumn { empty with Reading = "determinant"; Value = "2" } 0 0 null))
        // The row operations keep their v0.4.0 title, one formula.
        let swap = MatrixEngine.Calculate(request ignore "rref" ArithmeticMode.Exact (parse "0,1\n1,0") [||] true).Steps[1]
        Assert.AreEqual("\\(R_1 \\leftrightarrow R_2\\)", latex swap)
