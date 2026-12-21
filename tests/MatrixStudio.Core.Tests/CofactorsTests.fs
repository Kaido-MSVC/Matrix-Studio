namespace MatrixStudio.Core.Tests

open System
open System.Globalization
open System.Numerics
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Minors, cofactors, the adjugate, cofactor expansion and Cramer's rule (v0.5.0 stage 3): the report's examples
/// E2–E4, the fast adjugate against the n² definition, 64 × 64 identities, the errors and floating point.
[<TestClass>]
type CofactorsTests() =
    let parse (text: string) =
        text.Split('\n') |> Array.map (fun row -> row.Split(',', StringSplitOptions.TrimEntries))

    let calculate (configure: CalculationRequest -> unit) operation mode a b =
        let request = CalculationRequest(Operation = operation, Mode = mode, A = a, B = b)
        configure request
        MatrixEngine.Calculate(request)

    let exact operation a b = calculate ignore operation ArithmeticMode.Exact a b

    let names (result: CalculationResult) = result.Outputs |> Array.map (fun output -> output.Name)

    let cells (result: CalculationResult) name = (result.Outputs |> Array.find (fun output -> output.Name = name)).Cells

    let first (result: CalculationResult) name =
        let values = cells result name
        values[0][0]

    let assertSame (expected: string array array) (actual: string array array) (message: string) =
        Assert.AreEqual(expected.Length, actual.Length, message)
        Array.iter2 (fun (e: string array) (a: string array) -> CollectionAssert.AreEqual(e, a, message)) expected actual

    let column (values: string list) = values |> List.map (fun v -> [| v |]) |> Array.ofList

    let rational (x: string array array) = array2D x |> Array2D.map Rational.Parse

    let text (x: Rational[,]) = Array.init (x.GetLength 0) (fun r -> Array.init (x.GetLength 1) (fun c -> string x[r,c]))

    /// X·Y exactly. Each row of X and column of Y is first scaled to integers by the LCM of its denominators, so
    /// an entry is one integer dot product and one reduction (the 64 × 64 adjugates have entries of thousands of bits).
    let multiply (x: Rational[,]) (y: Rational[,]) =
        let lcm (values: Rational seq) =
            values |> Seq.fold (fun l (v: Rational) -> l / BigInteger.GreatestCommonDivisor(l, v.Denominator) * v.Denominator) BigInteger.One
        let inner = x.GetLength 1
        let rowScale = Array.init (x.GetLength 0) (fun r -> lcm (seq { for k in 0 .. inner - 1 -> x[r,k] }))
        let columnScale = Array.init (y.GetLength 1) (fun c -> lcm (seq { for k in 0 .. inner - 1 -> y[k,c] }))
        let xs = Array2D.init (x.GetLength 0) inner (fun r k -> x[r,k].Numerator * (rowScale[r] / x[r,k].Denominator))
        let ys = Array2D.init inner (y.GetLength 1) (fun k c -> y[k,c].Numerator * (columnScale[c] / y[k,c].Denominator))
        Array2D.init (x.GetLength 0) (y.GetLength 1) (fun r c ->
            let mutable sum = BigInteger.Zero
            for k in 0 .. inner - 1 do sum <- sum + xs[r,k] * ys[k,c]
            Rational.Create(sum, rowScale[r] * columnScale[c]))

    let random (rng: Random) rows columns (cell: unit -> string) =
        Array.init rows (fun _ -> Array.init columns (fun _ -> cell ()))

    let product (x: string array array) (y: string array array) = text (multiply (rational x) (rational y))

    let e2 = parse "2,1,1\n1,3,2\n1,0,0"
    let e3 = parse "1,2,3\n4,5,6\n7,8,9"
    let e4 = parse "1,2,3\n2,4,6\n3,6,9"

    [<TestMethod>]
    member _.TextbookExampleE2() =
        let minor = calculate (fun r -> r.MinorRow <- 1; r.MinorColumn <- 2) "minor" ArithmeticMode.Exact e2 [||]
        CollectionAssert.AreEqual([| "M[1,2]"; "C[1,2]" |], names minor)
        Assert.AreEqual("-2", first minor "M[1,2]")
        Assert.AreEqual("2", first minor "C[1,2]")
        assertSame (parse "0,0,-1\n2,-1,-3\n-3,1,5") (cells (exact "adjugate" e2 [||]) "adj(A)") "adj(A)"
        assertSame (parse "0,2,-3\n0,-1,1\n-1,-3,5") (cells (exact "cofactor-matrix" e2 [||]) "cofactors") "C = adj(A)ᵀ"
        let expansion = calculate (fun r -> r.ExpansionIndex <- 2) "cofactor-expansion" ArithmeticMode.Exact e2 [||]
        CollectionAssert.AreEqual([| "det(A)"; "terms" |], names expansion)
        Assert.AreEqual("-1", first expansion "det(A)")
        assertSame (column [ "0"; "-3"; "2" ]) (cells expansion "terms") "terms along row 2"
        let cramer = exact "cramer" e2 (column [ "4"; "5"; "6" ])
        CollectionAssert.AreEqual([| "det(A)"; "det(A_i)"; "solution" |], names cramer)
        Assert.AreEqual("-1", first cramer "det(A)")
        assertSame (column [ "-6"; "-15"; "23" ]) (cells cramer "det(A_i)") "det(A_i)"
        assertSame (column [ "6"; "15"; "-23" ]) (cells cramer "solution") "x"
        // det(A), M[i,j] and C[i,j] are scalars among matrices.
        Assert.IsTrue(MatrixEngine.IsScalarOutput("cramer", cramer.Outputs[0]))
        Assert.IsFalse(MatrixEngine.IsScalarOutput("cramer", cramer.Outputs[1]))
        Assert.IsTrue(MatrixEngine.IsScalarOutput("minor", minor.Outputs[0]))
        Assert.IsTrue(MatrixEngine.IsScalarOutput("minor", minor.Outputs[1]))

    [<TestMethod>]
    member _.ExpansionAlongEveryRowAndColumn() =
        for alongColumn in [ false; true ] do
            for index in 1 .. 3 do
                let result = calculate (fun r -> r.ExpandAlongColumn <- alongColumn; r.ExpansionIndex <- index) "cofactor-expansion" ArithmeticMode.Exact e2 [||]
                Assert.AreEqual("-1", first result "det(A)", $"column {alongColumn}, index {index}")

    [<TestMethod>]
    member _.ExpansionTermsFromMinorsAndFromTheAdjugate() =
        // The operation takes the terms from the adjugate; the minor-by-minor terms (kept for the steps) agree,
        // term by term, for an invertible matrix (E2) and one of rank n − 1 (E3), along every row and column.
        for label, a in [ "E2", e2; "E3", e3 ] do
            let x = rational a
            for alongColumn in [ false; true ] do
                for index in 0 .. 2 do
                    let byMinors = Cofactors.expansionTermsByMinors CancellationToken.None x alongColumn index
                    let byAdjugate = Cofactors.expansionTermsByAdjugate CancellationToken.None x alongColumn index
                    CollectionAssert.AreEqual(Array.map string byMinors, Array.map string byAdjugate, $"{label}, column {alongColumn}, index {index}")
        let singular = calculate (fun r -> r.ExpansionIndex <- 2) "cofactor-expansion" ArithmeticMode.Exact e3 [||]
        Assert.AreEqual("0", first singular "det(A)")
        assertSame (column [ "24"; "-60"; "36" ]) (cells singular "terms") "E3 along row 2: 4·6, 5·(−12), 6·6"

    [<TestMethod>]
    member _.SingularAdjugates() =
        // E3, rank n − 1: α·x·yᵀ. E4, rank n − 2: zero.
        assertSame (parse "-3,6,-3\n6,-12,6\n-3,6,-3") (cells (exact "adjugate" e3 [||]) "adj(A)") "E3"
        assertSame (parse "0,0,0\n0,0,0\n0,0,0") (cells (exact "adjugate" e4 [||]) "adj(A)") "E4"
        assertSame [| [| "1" |] |] (cells (exact "adjugate" (parse "5") [||]) "adj(A)") "adj([a]) = [1]"
        assertSame [| [| "1" |] |] (cells (exact "cofactor-matrix" (parse "5") [||]) "cofactors") "C of 1 × 1"

    [<TestMethod>]
    member _.FastPathMatchesTheDefinition() =
        let rng = Random(20261211)
        let small () = string (rng.Next(-5, 6))
        let cases =
            [ "invertible 6 × 6", random rng 6 6 small
              "rank n − 1, 7 × 7", product (random rng 7 6 small) (random rng 6 7 small)
              "rank n − 2, 8 × 8", product (random rng 8 6 small) (random rng 6 8 small)
              "fractions 5 × 5", random rng 5 5 (fun () -> $"{rng.Next(-9, 10)}/{rng.Next(1, 7)}") ]
        for label, a in cases do
            let x = rational a
            let fast = Cofactors.adjugate CancellationToken.None x
            let definition = Cofactors.cofactorsByDefinition CancellationToken.None x
            let transposed = Array2D.init (x.GetLength 0) (x.GetLength 0) (fun r c -> definition[c,r])
            assertSame (text transposed) (text fast) label
        // The rank n − 1 case is not zero, so the formula was exercised.
        let _, rankDeficient = cases[1]
        Assert.IsTrue(Cofactors.adjugate CancellationToken.None (rational rankDeficient) |> Seq.cast<Rational> |> Seq.exists (fun v -> not v.IsZero))

    [<TestMethod>]
    member _.ExactIdentitiesAt64() =
        let rng = Random(64)
        let inputs =
            [ "integers", random rng 64 64 (fun () -> string (rng.Next(-99, 100)))
              "fractions", random rng 64 64 (fun () -> $"{rng.Next(-99, 100)}/{rng.Next(1, 13)}")
              "Hilbert", Array.init 64 (fun r -> Array.init 64 (fun c -> $"1/{r + c + 1}")) ]
        for label, a in inputs do
            let adj = rational (cells (exact "adjugate" a [||]) "adj(A)")
            let det = Rational.Parse(first (exact "determinant" a [||]) "result")
            let expected = Array2D.init 64 64 (fun r c -> if r = c then det else Rational.Zero)
            assertSame (text expected) (text (multiply (rational a) adj)) $"{label}: A·adj(A) = det(A)·I"
        // Rank 63: A·adj(A) = adj(A)·A = 0 and adj(A) ≠ 0.
        let rank63 = product (random rng 64 63 (fun () -> string (rng.Next(-9, 10)))) (random rng 63 64 (fun () -> string (rng.Next(-9, 10))))
        let adj = rational (cells (exact "adjugate" rank63 [||]) "adj(A)")
        let zero = Array.init 64 (fun _ -> Array.create 64 "0")
        assertSame zero (text (multiply (rational rank63) adj)) "A·adj(A) = 0"
        assertSame zero (text (multiply adj (rational rank63))) "adj(A)·A = 0"
        Assert.IsTrue(adj |> Seq.cast<Rational> |> Seq.exists (fun v -> not v.IsZero), "adj(A) ≠ 0")
        // Cramer gives Solve's solution.
        let _, a = inputs[0]
        let b = random rng 64 1 (fun () -> string (rng.Next(-99, 100)))
        assertSame (cells (exact "solve" a b) "solution") (cells (exact "cramer" a b) "solution") "Cramer = Solve"

    [<TestMethod>]
    member _.Errors() =
        let fails message (action: unit -> CalculationResult) =
            let error = Assert.ThrowsExactly<ArgumentException>(fun () -> action () |> ignore)
            Assert.AreEqual(message, error.Message)
        let wide = parse "1,2,3\n4,5,6"
        for operation in [ "minor"; "cofactor-matrix"; "adjugate"; "cofactor-expansion"; "cramer" ] do
            for mode in [ ArithmeticMode.Exact; ArithmeticMode.Float ] do
                fails "A square matrix is required." (fun () -> calculate ignore operation mode wide (column [ "1"; "2" ]))
        fails "The row and column must be within the matrix." (fun () -> calculate (fun r -> r.MinorRow <- 4) "minor" ArithmeticMode.Exact e2 [||])
        fails "The row and column must be within the matrix." (fun () -> calculate (fun r -> r.MinorColumn <- 0) "minor" ArithmeticMode.Float e2 [||])
        fails "The row and column must be within the matrix." (fun () -> calculate (fun r -> r.ExpansionIndex <- 4) "cofactor-expansion" ArithmeticMode.Exact e2 [||])
        fails "A matrix of at least 2 × 2 is required." (fun () -> exact "minor" (parse "5") [||])
        fails "A matrix of at least 2 × 2 is required." (fun () -> exact "cofactor-expansion" (parse "5") [||])
        fails "The right-hand side must be a single column." (fun () -> exact "cramer" e2 (parse "1,2\n3,4\n5,6"))
        let singular = "det(A) = 0: Cramer's rule does not apply. Use Solve AX = B to classify the system."
        fails singular (fun () -> exact "cramer" e3 (column [ "1"; "2"; "3" ]))
        // Floating point (v1.0): singular at the tolerance, not "det(A) = 0" (det(A) need not be 0 there).
        let tolerance = "At the selected tolerance, A is treated as singular, so Cramer's rule does not apply. Use Solve AX = B to classify the system."
        fails tolerance (fun () -> calculate ignore "cramer" ArithmeticMode.Float e3 (column [ "1"; "2"; "3" ]))
        // diag(1E200, 1E200, 1E-300): det(A) = 1E100, yet rank 2 at the tolerance.
        fails tolerance (fun () -> calculate ignore "cramer" ArithmeticMode.Float (parse "1E200,0,0\n0,1E200,0\n0,0,1E-300") (column [ "1"; "1"; "1" ]))

    [<TestMethod>]
    member _.FloatingPoint() =
        let value (text: string) = Double.Parse(text, CultureInfo.InvariantCulture)
        let floating operation a b = calculate ignore operation ArithmeticMode.Float a b
        let adjugate = floating "adjugate" e2 [||]
        let expected = parse "0,0,-1\n2,-1,-3\n-3,1,5"
        let actual = cells adjugate "adj(A)"
        for r in 0 .. 2 do
            for c in 0 .. 2 do Assert.AreEqual(value (expected[r][c]), value (actual[r][c]), 1e-12)
        Assert.HasCount(0, adjugate.Warnings)
        let cramer = floating "cramer" e2 (column [ "4"; "5"; "6" ])
        Assert.AreEqual(-1.0, value (first cramer "det(A)"), 1e-12)
        CollectionAssert.AreEqual([| 6.0; 15.0; -23.0 |], cells cramer "solution" |> Array.map (fun row -> Math.Round(value row[0], 9)))
        Assert.IsTrue(cramer.RelativeResidual.HasValue)
        Assert.IsLessThan(1e-12, cramer.RelativeResidual.Value)
        // Hilbert 8 × 8: σ_min/σ_max ≈ 1e-10 < √1e-12, so both warn.
        let hilbert = Array.init 8 (fun r -> Array.init 8 (fun c -> $"1/{r + c + 1}"))
        let ill = "The matrix is ill-conditioned at the selected tolerance."
        CollectionAssert.Contains((floating "adjugate" hilbert [||]).Warnings, ill)
        CollectionAssert.Contains((floating "cramer" hilbert (Array.init 8 (fun _ -> [| "1" |]))).Warnings, ill)
        // Floating point stops at 64 × 64.
        let large = Array.init 65 (fun r -> Array.init 65 (fun c -> if r = c then "1" else "0"))
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> floating "adjugate" large [||] |> ignore)
        Assert.AreEqual("Dimensions exceed bounds (64 per axis, 4096 cells).", error.Message)

    [<TestMethod>]
    member _.Latex() =
        let options = LatexOptions()
        let latex operation (result: CalculationResult) = LatexFormat.Result(result, operation, ArithmeticMode.Exact, options)
        let minor = calculate (fun r -> r.MinorRow <- 1; r.MinorColumn <- 2) "minor" ArithmeticMode.Exact e2 [||]
        StringAssert.Contains(latex "minor" minor, "M_{1,2} = -2")
        StringAssert.Contains(latex "minor" minor, "C_{1,2} = 2")
        StringAssert.Contains(latex "adjugate" (exact "adjugate" e2 [||]), "\\operatorname{adj}(A) = \\begin{bmatrix}")
        StringAssert.Contains(latex "cofactor-matrix" (exact "cofactor-matrix" e2 [||]), "C = \\begin{bmatrix}")
        let cramer = latex "cramer" (exact "cramer" e2 (column [ "4"; "5"; "6" ]))
        StringAssert.Contains(cramer, "\\det(A) = -1")
        StringAssert.Contains(cramer, "% D: det(A_1), ..., det(A_n), 3 x 1")
        let expansion = latex "cofactor-expansion" (calculate (fun r -> r.ExpansionIndex <- 2) "cofactor-expansion" ArithmeticMode.Exact e2 [||])
        StringAssert.Contains(expansion, "t = \\begin{bmatrix}")
        Assert.IsTrue(cramer + expansion |> Seq.forall (fun c -> int c < 128), "ASCII only")
