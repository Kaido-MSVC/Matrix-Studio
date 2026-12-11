namespace MatrixStudio.Core.Tests

open System
open System.Globalization
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Subspaces, linear independence and bases (v0.5.0 stage 2): the textbook examples of the report (section 5),
/// the errors, the integer bases, 64 × 64 exact identities and the floating-point warnings.
[<TestClass>]
type SpacesTests() =
    let parse (text: string) =
        text.Split('\n') |> Array.map (fun row -> row.Split(',', StringSplitOptions.TrimEntries))

    let request operation mode (a: string array array) (b: string array array) =
        CalculationRequest(Operation = operation, Mode = mode, A = a, B = b)

    let exact operation a b = MatrixEngine.Calculate(request operation ArithmeticMode.Exact a b)

    let names (result: CalculationResult) = result.Outputs |> Array.map (fun output -> output.Name)

    let cells (result: CalculationResult) name = (result.Outputs |> Array.find (fun output -> output.Name = name)).Cells

    /// The one cell of a 1 × 1 output (rank, nullity) or the first cell of another.
    let first (result: CalculationResult) name =
        let values = cells result name
        values[0][0]

    let assertSame (expected: string array array) (actual: string array array) (message: string) =
        Assert.AreEqual(expected.Length, actual.Length, message)
        Array.iter2 (fun (e: string array) (a: string array) -> CollectionAssert.AreEqual(e, a, message)) expected actual

    let column (values: string list) = values |> List.map (fun v -> [| v |]) |> Array.ofList

    let rational (x: string array array) = array2D x |> Array2D.map Rational.Parse

    let transpose (x: string array array) =
        if x.Length = 0 then [||] else Array.init x[0].Length (fun c -> Array.init x.Length (fun r -> x[r][c]))

    /// X·Y = 0 exactly.
    let assertAnnihilates (x: string array array) (y: string array array) (message: string) =
        let a, b = rational x, rational y
        for r in 0 .. a.GetLength 0 - 1 do
            for c in 0 .. b.GetLength 1 - 1 do
                let mutable sum = Rational.Zero
                for k in 0 .. a.GetLength 1 - 1 do
                    if not a[r,k].IsZero && not b[k,c].IsZero then sum <- Rational.Add(sum, Rational.Multiply(a[r,k], b[k,c]))
                Assert.IsTrue(sum.IsZero, message)

    let random (rng: Random) rows columns (cell: unit -> string) =
        Array.init rows (fun _ -> Array.init columns (fun _ -> cell ()))

    let product (x: string array array) (y: string array array) =
        let a, b = rational x, rational y
        Array.init (a.GetLength 0) (fun r -> Array.init (b.GetLength 1) (fun c ->
            let mutable sum = Rational.Zero
            for k in 0 .. a.GetLength 1 - 1 do sum <- Rational.Add(sum, Rational.Multiply(a[r,k], b[k,c]))
            string sum))

    let e1 = parse "1,2,0,1\n2,4,1,4\n3,6,1,5"
    let e3 = parse "1,2,3\n4,5,6\n7,8,9"

    [<TestMethod>]
    member _.FourSubspacesOfE1() =
        let result = exact "subspaces" e1 [||]
        CollectionAssert.AreEqual([| "rank"; "nullity"; "C(A)"; "R(A)"; "N(A)"; "N(Aᵀ)" |], names result)
        assertSame [| [| "2" |] |] (cells result "rank") "rank"
        assertSame [| [| "2" |] |] (cells result "nullity") "nullity"
        assertSame (parse "1,0\n2,1\n3,1") (cells result "C(A)") "C(A): pivot columns 1 and 3 of A"
        assertSame (parse "1,2,0,1\n0,0,1,2") (cells result "R(A)") "R(A): nonzero rows of RREF"
        assertSame (parse "-2,-1\n1,0\n0,-2\n0,1") (cells result "N(A)") "N(A): free variables set to 1 in turn"
        assertSame (column [ "-1"; "-1"; "1" ]) (cells result "N(Aᵀ)") "N(Aᵀ)"
        Assert.AreEqual("", result.Status)
        // rank and nullity are scalars among matrices; the bases are not.
        Assert.IsTrue(MatrixEngine.IsScalarOutput("subspaces", result.Outputs[0]))
        Assert.IsTrue(MatrixEngine.IsScalarOutput("subspaces", result.Outputs[1]))
        Assert.IsFalse(MatrixEngine.IsScalarOutput("subspaces", result.Outputs[2]))
        let nullSpace = exact "null-space" e1 [||]
        CollectionAssert.AreEqual([| "N(A)" |], names nullSpace)
        assertSame (cells result "N(A)") (cells nullSpace "N(A)") "null-space = N(A) of subspaces"
        // Full rank: N(A) = {0} is not written, the nullity is.
        let invertible = parse "2,1\n1,3"
        CollectionAssert.AreEqual([| "rank"; "nullity"; "C(A)"; "R(A)" |], names (exact "subspaces" invertible [||]))
        let empty = exact "null-space" invertible [||]
        CollectionAssert.AreEqual([| "nullity" |], names empty)
        assertSame [| [| "0" |] |] (cells empty "nullity") "nullity 0"

    [<TestMethod>]
    member _.IndependenceAndBasis() =
        let dependent = exact "independence" e3 [||]
        Assert.AreEqual("dependent", dependent.Status)
        CollectionAssert.AreEqual([| "rank"; "coefficients" |], names dependent)
        Assert.AreEqual("2", first dependent "rank")
        assertSame (column [ "1"; "-2"; "1" ]) (cells dependent "coefficients") "c = (1, −2, 1)"
        let independent = exact "independence" (parse "1,0\n1,1\n0,1") [||]
        Assert.AreEqual("independent", independent.Status)
        // Independent: the rank (the number of vectors) is the one output, a scalar with its LaTeX name.
        CollectionAssert.AreEqual([| "rank" |], names independent)
        Assert.AreEqual("2", first independent "rank")
        Assert.IsTrue(MatrixEngine.IsScalarOutput("independence", independent.Outputs[0]))
        StringAssert.Contains(LatexFormat.Result(independent, "independence", ArithmeticMode.Exact, LatexOptions()),
                              "\\operatorname{rank}(A) = 2")
        let basis = exact "basis" e1 [||]
        CollectionAssert.AreEqual([| "basis"; "pivot-columns" |], names basis)
        assertSame (parse "1,0\n2,1\n3,1") (cells basis "basis") "basis = C(A)"
        assertSame [| [| "1"; "3" |] |] (cells basis "pivot-columns") "pivot columns, 1-based"

    [<TestMethod>]
    member _.IntegerBasisOnAndOff() =
        let a = parse "2,3,1"
        let plain = exact "subspaces" a [||]
        assertSame (parse "-3/2,-1/2\n1,0\n0,1") (cells plain "N(A)") "free variables = 1"
        assertSame (parse "1,3/2,1/2") (cells plain "R(A)") "RREF row"
        let integer = MatrixEngine.Calculate(CalculationRequest(Operation = "subspaces", Mode = ArithmeticMode.Exact, A = a, IntegerBasis = true))
        assertSame (parse "-3,-1\n2,0\n0,2") (cells integer "N(A)") "coprime integer vectors"
        assertSame (parse "2,3,1") (cells integer "R(A)") "integer row"
        assertSame (parse "2") (cells integer "C(A)") "C(A) is A's own columns either way"
        // Floating point ignores it.
        let floating = MatrixEngine.Calculate(CalculationRequest(Operation = "null-space", A = a, IntegerBasis = true))
        assertSame (parse "-1.5,-0.5\n1,0\n0,1") (cells floating "N(A)") "floating point unchanged"

    [<TestMethod>]
    member _.SpanExtendCoordinatesChangeOfBasis() =
        let vectors = parse "1,4\n2,5\n3,6"
        let inside = exact "span" vectors (column [ "2"; "3"; "4" ])
        Assert.AreEqual("in-span", inside.Status)
        assertSame (column [ "2/3"; "1/3" ]) (cells inside "coefficients") "(2/3, 1/3)"
        Assert.HasCount(0, inside.Warnings)
        let outside = exact "span" vectors (column [ "1"; "0"; "0" ])
        Assert.AreEqual("not-in-span", outside.Status)
        Assert.HasCount(0, outside.Outputs)
        let notUnique = exact "span" e3 (column [ "1"; "4"; "7" ])
        Assert.AreEqual("in-span", notUnique.Status)
        CollectionAssert.Contains(notUnique.Warnings, "The coefficients are not unique (the vectors are dependent).")
        let extended = exact "extend-basis" (column [ "1"; "1"; "0" ]) [||]
        assertSame (parse "1,1,0\n1,0,0\n0,0,1") (cells extended "basis") "{(1,1,0), e1, e3}"
        let coordinates = exact "coordinates" (parse "1,1\n1,-1") (column [ "3"; "1" ])
        assertSame (column [ "2"; "1" ]) (cells coordinates "[v]_B") "[v]_B = (2, 1)"
        let change = exact "change-of-basis" (parse "1,1\n0,1") (parse "1,1\n1,-1")
        assertSame (parse "1/2,1\n1/2,0") (cells change "P(B→C)") "P = C⁻¹B"

    [<TestMethod>]
    member _.Errors() =
        let fails message (action: unit -> CalculationResult) =
            let error = Assert.ThrowsExactly<ArgumentException>(fun () -> action () |> ignore)
            Assert.AreEqual(message, error.Message)
        let dependent = parse "1,2\n2,4"
        fails "The vectors must be linearly independent." (fun () -> exact "extend-basis" dependent [||])
        fails "The vectors must be linearly independent." (fun () -> exact "coordinates" dependent (column [ "1"; "2" ]))
        fails "The vector is not in the span of the basis." (fun () -> exact "coordinates" (parse "1,0\n0,1\n0,0") (column [ "0"; "0"; "1" ]))
        fails "Both bases must be n × n and invertible." (fun () -> exact "change-of-basis" (parse "1,0\n0,1") dependent)
        fails "Both bases must be n × n and invertible." (fun () -> exact "change-of-basis" dependent (parse "1,0\n0,1"))
        fails "Both bases must be n × n and invertible." (fun () -> exact "change-of-basis" (parse "1,0\n0,1\n0,0") (parse "1,0\n0,1"))
        fails "The right-hand side must be a single column." (fun () -> exact "span" dependent dependent)

    [<TestMethod>]
    member _.ExactIdentitiesAt64() =
        let rng = Random(20261211)
        let rankDeficient = product (random rng 64 48 (fun () -> string (rng.Next(-9, 10)))) (random rng 48 64 (fun () -> string (rng.Next(-9, 10))))
        let cases =
            [ "integers", random rng 64 64 (fun () -> string (rng.Next(-99, 100))), 64
              "rank 48", rankDeficient, 48
              "Hilbert", Array.init 64 (fun r -> Array.init 64 (fun c -> $"1/{r + c + 1}")), 64 ]
        for label, a, expectedRank in cases do
            let result = exact "subspaces" a [||]
            let rank = int (first result "rank")
            let nullity = int (first result "nullity")
            Assert.AreEqual(expectedRank, rank, label)
            Assert.AreEqual(64, rank + nullity, $"{label}: rank + nullity = n")
            if nullity > 0 then
                Assert.HasCount(nullity, (cells result "N(A)").[0], label)
                assertAnnihilates a (cells result "N(A)") $"{label}: A·N(A) = 0"
                let left = cells result "N(Aᵀ)"
                Assert.HasCount(64 - rank, left.[0], label)
                assertAnnihilates (transpose a) left $"{label}: Aᵀ·N(Aᵀ) = 0"
            else
                CollectionAssert.DoesNotContain(names result, "N(A)")

    [<TestMethod>]
    member _.FloatingPoint() =
        let floating operation tolerance a =
            MatrixEngine.Calculate(CalculationRequest(Operation = operation, A = a, Tolerance = tolerance))
        let general = floating "subspaces" 1e-12 e1
        CollectionAssert.AreEqual([| "rank"; "nullity"; "C(A)"; "R(A)"; "N(A)"; "N(Aᵀ)" |], names general)
        Assert.AreEqual("2", first general "rank")
        Assert.HasCount(0, general.Warnings)
        let basis = cells general "N(A)" |> Array.map (Array.map (fun v -> Double.Parse(v, CultureInfo.InvariantCulture)))
        for c in 0 .. 1 do
            for r in 0 .. 2 do
                let value = Seq.sum (seq { for k in 0 .. 3 -> Double.Parse(e1[r][k], CultureInfo.InvariantCulture) * basis[k][c] })
                Assert.IsLessThan(1e-12, abs value, "A·N(A) ≈ 0")
        // [[1, 1], [1, 1 + δ]] with δ = 2·tolerance: elimination keeps the pivot δ > tolerance·max|A|, while
        // σ₂ ≈ δ/2 < σ₁·tolerance ≈ 2·tolerance, so the two ranks differ; the vectors are nearly dependent.
        let nearly = parse "1,1\n1,1.00000002"
        let checkedRank = floating "subspaces" 1e-8 nearly
        Assert.AreEqual("2", first checkedRank "rank")
        CollectionAssert.Contains(checkedRank.Warnings, "Elimination and SVD disagree on the rank at this tolerance; the matrix is nearly rank deficient.")
        let near = floating "independence" 1e-12 nearly
        Assert.AreEqual("independent", near.Status)
        CollectionAssert.Contains(near.Warnings, "The vectors are nearly dependent at the selected tolerance.")
        // Subspaces stop at 1,000 per axis in floating point.
        let tall = Array.init 1001 (fun r -> [| string r |])
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> floating "subspaces" 1e-12 tall |> ignore)
        Assert.AreEqual("Dimensions exceed bounds (1000 per axis, 1000000 cells).", error.Message)
        Assert.AreEqual("1", first (floating "basis" 1e-12 tall) "pivot-columns")

    [<TestMethod>]
    member _.StepsAndLatex() =
        // RREF(A) with its full steps (as rref), the readings of C(A), R(A) and N(A) (stage 4), Aᵀ and RREF(Aᵀ) as two
        // snapshots, then the reading of N(Aᵀ).
        let withSteps operation = MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = e1, ShowSteps = true))
        let rref = withSteps "rref"
        let subspaces = withSteps "subspaces"
        let described (result: CalculationResult) = result.Steps |> Array.map (fun step -> step.Description)
        let shown = described subspaces
        let r = (described rref).Length
        CollectionAssert.AreEqual(described rref, shown[.. r - 1])
        CollectionAssert.AreEqual([| "Transpose"; "Transpose RREF" |], shown[r + 4 .. r + 5])
        Assert.AreEqual(r + 7, shown.Length)
        assertSame (parse "1,2,3\n2,4,6\n0,1,1\n1,4,5") subspaces.Steps[r + 4].Snapshot.Cells "Aᵀ"
        assertSame (parse "1,0,1\n0,1,1\n0,0,0\n0,0,0") subspaces.Steps[r + 5].Snapshot.Cells "RREF(Aᵀ)"
        let snippet = LatexFormat.Result(subspaces, "subspaces", ArithmeticMode.Exact, LatexOptions())
        StringAssert.Contains(snippet, "\\operatorname{rank}(A) = 2")
        StringAssert.Contains(snippet, "N(A^{\\mathsf{T}}) = \\begin{bmatrix}")
        let request = CalculationRequest(Operation = "subspaces", Mode = ArithmeticMode.Exact, A = e1, ShowSteps = true)
        let report = LatexFormat.Report(request, subspaces, LatexOptions(), CancellationToken.None)
        Assert.IsTrue(report |> Seq.forall (fun c -> int c < 128), "ASCII only")
        StringAssert.Contains(report, "\\text{Transpose RREF}")
        let change = exact "change-of-basis" (parse "1,1\n0,1") (parse "1,1\n1,-1")
        StringAssert.Contains(LatexFormat.Result(change, "change-of-basis", ArithmeticMode.Exact, LatexOptions()), "P_{\\mathcal{B} \\to \\mathcal{C}} = ")

    [<TestMethod>]
    member _.FloatOutputsHaveNoNegativeZero() =
        // RREF(Aᵀ) of this A leaves -0 above the last pivot: R(A) showed "-0 -0 1" before outputs were cleaned.
        let e2 = parse "2,1,1\n1,3,2\n1,0,0"
        let float operation a b = MatrixEngine.Calculate(request operation ArithmeticMode.Float a b)
        let negativeZero (result: CalculationResult) =
            result.Outputs |> Array.exists (fun output ->
                Seq.append (Seq.concat output.Cells) (Seq.concat output.Display) |> Seq.exists (fun v -> v.StartsWith("-0") && Double.Parse(v, CultureInfo.InvariantCulture) = 0.0))
        let subspaces = float "subspaces" e2 [||]
        assertSame (parse "1,0,0\n0,1,0\n0,0,1") (cells subspaces "R(A)") "R(A) without -0"
        Assert.IsFalse(negativeZero subspaces, "subspaces")
        for operation, a, b in
            [ "null-space", parse "1,2\n2,4", [||]; "independence", parse "1,2\n2,4", [||]
              "span", parse "1,0\n0,1\n0,0", parse "0\n2\n0"; "basis", e2, [||]; "extend-basis", parse "1\n1\n0", [||]
              "coordinates", parse "1,1\n0,1", parse "0\n1"; "change-of-basis", parse "1,0\n0,1", parse "1,1\n0,1"
              "cofactor-matrix", e2, [||]; "adjugate", e2, [||]; "cofactor-expansion", e2, [||]; "cramer", e2, parse "0\n0\n1" ] do
            Assert.IsFalse(negativeZero (float operation a b), operation)
