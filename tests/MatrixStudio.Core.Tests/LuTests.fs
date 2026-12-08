namespace MatrixStudio.Core.Tests

open System
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Exact LU (PLU, v0.5.0): PA = LU with the first non-zero pivot, for square, singular and non-square matrices.
[<TestClass>]
type LuTests() =
    let parse (text: string) =
        text.Split('\n') |> Array.map (fun row -> row.Split(',', StringSplitOptions.TrimEntries))

    let lu (a: string array array) steps =
        MatrixEngine.Calculate(CalculationRequest(Operation = "lu", Mode = ArithmeticMode.Exact, A = a, ShowSteps = steps))

    let rational (cells: string array array) = array2D cells |> Array2D.map Rational.Parse

    let multiply (x: Rational[,]) (y: Rational[,]) =
        Array2D.init (x.GetLength 0) (y.GetLength 1) (fun r c ->
            let mutable sum = Rational.Zero
            for k in 0 .. x.GetLength 1 - 1 do
                if not x[r,k].IsZero && not y[k,c].IsZero then sum <- Rational.Add(sum, Rational.Multiply(x[r,k], y[k,c]))
            sum)

    let text (x: Rational[,]) = Array.init (x.GetLength 0) (fun r -> Array.init (x.GetLength 1) (fun c -> string x[r,c]))

    let assertSame (expected: string array array) (actual: string array array) (message: string) =
        Assert.AreEqual(expected.Length, actual.Length, message)
        Array.iter2 (fun (e: string array) (a: string array) -> CollectionAssert.AreEqual(e, a, message)) expected actual

    /// P a permutation, L unit lower triangular, U in row echelon form, and PA = LU exactly.
    let assertFactors (a: string array array) (p: string array array) (l: string array array) (u: string array array) =
        let m, n = a.Length, a[0].Length
        Assert.HasCount(m, p); Assert.HasCount(m, l); Assert.HasCount(m, u)
        for r in 0 .. m - 1 do
            Assert.AreEqual(1, p[r] |> Array.filter ((=) "1") |> Array.length, "one 1 per row of P")
            Assert.IsTrue(p[r] |> Array.forall (fun v -> v = "0" || v = "1"), "P holds 0 and 1")
            Assert.AreEqual(1, p |> Array.filter (fun row -> row[r] = "1") |> Array.length, "one 1 per column of P")
            Assert.AreEqual("1", l[r][r], "unit diagonal")
            for c in r + 1 .. m - 1 do Assert.AreEqual("0", l[r][c], "L is lower triangular")
            Assert.HasCount(n, u[r])
        // Row echelon form: each leading entry right of the one above; zero rows at the bottom.
        let lead (row: string array) = row |> Array.tryFindIndex ((<>) "0")
        let leads = u |> Array.map lead
        let mutable previous = -1
        let mutable zeroSeen = false
        for value in leads do
            match value with
            | Some c ->
                Assert.IsFalse(zeroSeen, "a nonzero row below a zero row")
                Assert.IsGreaterThan(previous, c, "leading entries move right")
                previous <- c
            | None -> zeroSeen <- true
        let left = multiply (rational p) (rational a)
        let right = multiply (rational l) (rational u)
        assertSame (text left) (text right) "PA = LU"

    let factors (result: CalculationResult) =
        CollectionAssert.AreEqual([| "P"; "L"; "U" |], result.Outputs |> Array.map (fun output -> output.Name))
        result.Outputs[0].Cells, result.Outputs[1].Cells, result.Outputs[2].Cells

    let random (rng: Random) rows columns (cell: unit -> string) =
        Array.init rows (fun _ -> Array.init columns (fun _ -> cell ()))

    [<TestMethod>]
    member _.TextbookExamples() =
        // Row swap: the first pivot is in row 2.
        let swap = parse "0,2,1\n1,1,1\n2,1,3"
        let p, l, u = factors (lu swap false)
        assertSame (parse "0,1,0\n1,0,0\n0,0,1") p "P"
        assertSame (parse "1,0,0\n0,1,0\n2,-1/2,1") l "L"
        assertSame (parse "1,1,1\n0,2,1\n0,0,3/2") u "U"
        assertFactors swap p l u
        // A rank-deficient 3 × 4 matrix: U is its row echelon form with a zero row.
        let e1 = parse "1,2,0,1\n2,4,1,4\n3,6,1,5"
        let p, l, u = factors (lu e1 false)
        assertSame (parse "1,0,0\n0,1,0\n0,0,1") p "P"
        assertSame (parse "1,0,0\n2,1,0\n3,1,1") l "L"
        assertSame (parse "1,2,0,1\n0,0,1,2\n0,0,0,0") u "U"
        assertFactors e1 p l u
        // No residual and no status, as for the other exact results.
        let result = lu e1 false
        Assert.AreEqual("", result.Status)
        Assert.IsFalse(result.RelativeResidual.HasValue)

    [<TestMethod>]
    member _.SingularAndNonSquareMatrices() =
        let singular = parse "1,2,3\n4,5,6\n7,8,9"
        let p, l, u = factors (lu singular false)
        assertFactors singular p l u
        CollectionAssert.AreEqual([| "0"; "0"; "0" |], u[2])
        // 48 × 64 of rank 40 (a product of 48 × 40 and 40 × 64 integer matrices), and a tall matrix.
        let rng = Random(20261208)
        let left = random rng 48 40 (fun () -> string (rng.Next(-9, 10)))
        let right = random rng 40 64 (fun () -> string (rng.Next(-9, 10)))
        let wide = text (multiply (rational left) (rational right))
        let p, l, u = factors (lu wide false)
        assertFactors wide p l u
        Assert.AreEqual(40, u |> Array.filter (Array.exists ((<>) "0")) |> Array.length, "rank 40")
        let tall = parse "0,0\n0,3\n1/2,1\n2,4"
        let p, l, u = factors (lu tall false)
        assertFactors tall p l u
        let zero = parse "0,0\n0,0"
        let p, l, u = factors (lu zero false)
        assertFactors zero p l u

    [<TestMethod>]
    member _.FractionFreeAndTextbookPathsAgree() =
        // The same factors from Bareiss (with the recorded multiples) and from rational elimination, 64 × 64.
        let rng = Random(64)
        let inputs =
            [ "integers", random rng 64 64 (fun () -> string (rng.Next(-99, 100)))
              "fractions", random rng 64 64 (fun () -> $"{rng.Next(-99, 100)}/{rng.Next(1, 13)}")
              "Hilbert", Array.init 64 (fun r -> Array.init 64 (fun c -> $"1/{r + c + 1}")) ]
        for label, cells in inputs do
            let x = rational cells
            let run useFractionFree =
                let trace = Trace(Elimination.rationalField, false, CancellationToken.None)
                let p, l, u = Elimination.luFactors Elimination.rationalField trace false CancellationToken.None useFractionFree x
                text p, text l, text u
            let (p1, l1, u1), (p2, l2, u2) = run true, run false
            assertSame p2 p1 $"{label} P"
            assertSame l2 l1 $"{label} L"
            assertSame u2 u1 $"{label} U"
            assertFactors cells p1 l1 u1

    [<TestMethod>]
    member _.StepsGiveTheSameFactors() =
        let rng = Random(11)
        let cases =
            [ parse "0,2,1\n1,1,1\n2,1,3"
              parse "1,2,0,1\n2,4,1,4\n3,6,1,5"
              parse "1,2,3\n4,5,6\n7,8,9"
              parse "0,0\n0,3\n1/2,1\n2,4"
              random rng 5 5 (fun () -> $"{rng.Next(-9, 10)}/{rng.Next(1, 5)}")
              random rng 8 8 (fun () -> string (rng.Next(-3, 4))) ]
        for a in cases do
            let shown, plain = lu a true, lu a false
            let p1, l1, u1 = factors shown
            let p2, l2, u2 = factors plain
            assertSame p2 p1 "P"; assertSame l2 l1 "L"; assertSame u2 u1 "U"
            Assert.IsEmpty(plain.Steps)
            // REF steps (as gaussian), then the snapshots L and P; the last working matrix is U.
            let steps = shown.Steps
            Assert.AreEqual("Start", steps[0].Description)
            Assert.AreEqual("L", steps[steps.Length - 2].Description)
            Assert.AreEqual("P", steps[steps.Length - 1].Description)
            assertSame l1 steps[steps.Length - 2].Snapshot.Cells "L snapshot"
            assertSame p1 steps[steps.Length - 1].Snapshot.Cells "P snapshot"
            assertSame u1 steps[steps.Length - 3].Snapshot.Cells "U is the last working matrix"
            let gaussian = MatrixEngine.Calculate(CalculationRequest(Operation = "gaussian", Mode = ArithmeticMode.Exact, A = a, ShowSteps = true))
            Assert.AreEqual(gaussian.Steps.Length + 2, steps.Length, "the gaussian steps, then L and P")
            for g, s in Array.zip gaussian.Steps steps[.. steps.Length - 3] do
                Assert.AreEqual(g.Description, s.Description)
                assertSame g.Snapshot.Cells s.Snapshot.Cells g.Description
        // Over 256 cells no steps are recorded, with the usual warning.
        let large = random rng 20 20 (fun () -> string (rng.Next(-9, 10)))
        let result = lu large true
        Assert.IsEmpty(result.Steps)
        Assert.HasCount(1, result.Warnings)

    [<TestMethod>]
    member _.FloatingPointLuIsUnchanged() =
        // Floating point keeps Math.NET's LU: square only, with a residual.
        let request = CalculationRequest(Operation = "lu", A = parse "1,2,3\n4,5,6")
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate request |> ignore) |> ignore
        Assert.IsTrue(MatrixEngine.SupportsExact "lu")
        let floating = MatrixEngine.Calculate(CalculationRequest(Operation = "lu", A = parse "4,3,2\n6,3,1\n8,5,7"))
        Assert.IsTrue(floating.RelativeResidual.HasValue)
