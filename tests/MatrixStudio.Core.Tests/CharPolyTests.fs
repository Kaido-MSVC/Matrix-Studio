namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// The characteristic polynomial (v0.6.0 stage 1): textbook examples in both modes, Berkowitz against
/// Faddeev–LeVerrier and the cofactor expansion of det(λI − A), the fallback and its limit, Cayley–Hamilton at
/// 64 × 64 (skipped at run time above 32), Hilbert 64, and the errors.
[<TestClass>]
type CharPolyTests() =
    let parse (text: string) =
        text.Split('\n') |> Array.map (fun row -> row.Split(',', StringSplitOptions.TrimEntries))

    let calculate mode (a: string array array) =
        MatrixEngine.Calculate(CalculationRequest(Operation = "char-poly", Mode = mode, A = a))

    let coefficients mode a =
        let result = calculate mode a
        Assert.AreEqual(1, result.Outputs.Length)
        let output = result.Outputs[0]
        Assert.AreEqual("p(λ)", output.Name)
        Assert.IsFalse(output.CanReuse)
        Assert.AreEqual(1, output.Cells.Length)
        output.Cells[0]

    let rational (x: string array array) = array2D x |> Array2D.map Rational.Parse

    let texts (values: Rational array) = values |> Array.map string

    let hilbert n = Array.init n (fun r -> Array.init n (fun c -> $"1/{r + c + 1}"))

    let randomMatrix (random: Random) n fractions =
        Array.init n (fun _ -> Array.init n (fun _ ->
            let numerator = random.Next(-9, 10)
            if fractions then $"{numerator}/{random.Next(1, 7)}" else string numerator))

    [<TestMethod>]
    member _.TextbookExamplesInBothModes() =
        // [[2,1],[1,2]]: λ² − 4λ + 3 = (λ − 3)(λ − 1).
        let m22 = parse "2,1\n1,2"
        CollectionAssert.AreEqual([| "1"; "-4"; "3" |], coefficients ArithmeticMode.Exact m22)
        CollectionAssert.AreEqual([| "1"; "-4"; "3" |], coefficients ArithmeticMode.Float m22)
        // Symmetric tridiagonal: (λ − 2)(λ² − 4λ + 2) = λ³ − 6λ² + 10λ − 4.
        let m33 = parse "2,1,0\n1,2,1\n0,1,2"
        CollectionAssert.AreEqual([| "1"; "-6"; "10"; "-4" |], coefficients ArithmeticMode.Exact m33)
        CollectionAssert.AreEqual([| "1"; "-6"; "10"; "-4" |], coefficients ArithmeticMode.Float m33)
        // Upper triangular: (λ − 1)(λ − 4)(λ − 6).
        let upper = parse "1,2,3\n0,4,5\n0,0,6"
        CollectionAssert.AreEqual([| "1"; "-11"; "34"; "-24" |], coefficients ArithmeticMode.Exact upper)
        // Not diagonalizable [[2,1],[0,2]] and the rotation [[0,-1],[1,0]].
        CollectionAssert.AreEqual([| "1"; "-4"; "4" |], coefficients ArithmeticMode.Exact (parse "2,1\n0,2"))
        CollectionAssert.AreEqual([| "1"; "0"; "1" |], coefficients ArithmeticMode.Exact (parse "0,-1\n1,0"))
        // Fractions: λ² − (7/10)λ + (1/10 − 1/12).
        CollectionAssert.AreEqual([| "1"; "-7/10"; "1/60" |], coefficients ArithmeticMode.Exact (parse "1/2,1/3\n1/4,1/5"))
        // 1 × 1 and the zero matrix.
        CollectionAssert.AreEqual([| "1"; "-5" |], coefficients ArithmeticMode.Exact [| [| "5" |] |])
        CollectionAssert.AreEqual([| "1"; "0"; "0"; "0" |], coefficients ArithmeticMode.Exact (parse "0,0,0\n0,0,0\n0,0,0"))

    [<TestMethod>]
    member _.FloatingPointResidualAndWarning() =
        let small = calculate ArithmeticMode.Float (parse "2,1\n1,2")
        Assert.IsTrue(small.RelativeResidual.HasValue && small.RelativeResidual.Value < 1e-12)
        Assert.AreEqual(0, small.Warnings.Length)
        // Hilbert 64: the coefficients are meaningless in double precision, and the warning says so.
        let large = calculate ArithmeticMode.Float (hilbert 64)
        CollectionAssert.Contains(large.Warnings,
            "Floating-point characteristic polynomial coefficients are unreliable for large or ill-conditioned matrices.")

    [<TestMethod>]
    member _.ThreeAlgorithmsAgree() =
        let random = Random(20261213)
        for n in 1 .. 7 do
            for fractions in [ false; true ] do
                let a = rational (randomMatrix random n fractions)
                let berkowitz, _, _ = Poly.characteristicWith Poly.bitLimit true CancellationToken.None a
                let faddeev, _, _ = Poly.characteristicWith Poly.bitLimit false CancellationToken.None a
                let expansion = Poly.expansion a
                let message = $"order {n}, fractions {fractions}"
                CollectionAssert.AreEqual(texts expansion, texts berkowitz, message)
                CollectionAssert.AreEqual(texts expansion, texts faddeev, message)
        // Larger orders: Berkowitz against Faddeev–LeVerrier (the expansion is O(n!)).
        for n in [ 16; 32 ] do
            for a in [ rational (randomMatrix random n false); rational (randomMatrix random n true); rational (hilbert n) ] do
                let berkowitz, _, _ = Poly.characteristicWith Poly.bitLimit true CancellationToken.None a
                let faddeev, _, _ = Poly.characteristicWith Poly.bitLimit false CancellationToken.None a
                CollectionAssert.AreEqual(texts faddeev, texts berkowitz, $"order {n}")

    [<TestMethod>]
    member _.FallbackAndBitLimit() =
        // Hilbert 16 (scaled by the LCM of its denominators): Berkowitz needs 744 bits, Faddeev–LeVerrier 328.
        let a = rational (hilbert 16)
        let expected, _, _ = Poly.characteristicWith Poly.bitLimit true CancellationToken.None a
        // At 400 bits Berkowitz gives up and Faddeev–LeVerrier gives the same polynomial.
        let fallback, _, _ = Poly.characteristicWith 400L true CancellationToken.None a
        CollectionAssert.AreEqual(texts expected, texts fallback)
        Assert.ThrowsExactly<Poly.TooLarge>(fun () -> Poly.berkowitz 400L CancellationToken.None (fst (Poly.toInteger a)) |> ignore) |> ignore
        // At 200 bits both exceed: the usual message.
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> Poly.characteristicWith 200L true CancellationToken.None a |> ignore)
        Assert.AreEqual("An intermediate fraction exceeds 16,384 bits.", error.Message)

    [<TestMethod>]
    member _.Hilbert64AndCayleyHamilton() =
        // The 5-second target is measured with the CLI alone (stage report): parallel tests share the CPU.
        let a = hilbert 64
        let result = coefficients ArithmeticMode.Exact a
        Assert.AreEqual(65, result.Length)
        Assert.AreEqual("1", result[0])
        // tr(H₆₄) = Σ 1/(2i − 1): −c₁.
        let mutable trace = Rational.Zero
        for i in 0 .. 63 do trace <- Rational.Add(trace, Rational.Parse($"1/{2 * i + 1}"))
        Assert.AreEqual(string (Rational.Subtract(Rational.Zero, trace)), result[1])
        // Cayley–Hamilton at 64 (skipped at run time): Hilbert and an integer matrix.
        for x in [ rational a; rational (randomMatrix (Random(64)) 64 false) ] do
            let _, la, integers = Poly.characteristic CancellationToken.None x
            Assert.IsTrue(Poly.vanishesAt CancellationToken.None la integers)

    [<TestMethod>]
    member _.CayleyHamiltonDetectsAWrongPolynomial() =
        let la, _ = Poly.toInteger (rational (parse "2,1\n1,2"))
        Assert.IsTrue(Poly.vanishesAt CancellationToken.None la [| 1I; -4I; 3I |])
        Assert.IsFalse(Poly.vanishesAt CancellationToken.None la [| 1I; -4I; 4I |])

    [<TestMethod>]
    member _.Errors() =
        let message mode a = (Assert.ThrowsExactly<ArgumentException>(fun () -> calculate mode a |> ignore)).Message
        Assert.AreEqual("A square matrix is required.", message ArithmeticMode.Exact (parse "1,2,3\n4,5,6"))
        Assert.AreEqual("A square matrix is required.", message ArithmeticMode.Float (parse "1,2,3\n4,5,6"))
        let big = Array.init 65 (fun _ -> Array.create 65 "1")
        Assert.AreEqual("The characteristic polynomial supports at most 64 × 64 matrices.", message ArithmeticMode.Float big)
        Assert.AreEqual("Dimensions exceed bounds (64 per axis, 4096 cells).", message ArithmeticMode.Exact big)

    [<TestMethod>]
    member _.Cancellation() =
        use source = new CancellationTokenSource()
        source.Cancel()
        let request = CalculationRequest(Operation = "char-poly", Mode = ArithmeticMode.Exact, A = hilbert 8)
        Assert.ThrowsExactly<OperationCanceledException>(fun () -> MatrixEngine.Calculate(request, source.Token) |> ignore) |> ignore
        let _, la, _ = Poly.characteristic CancellationToken.None (rational (hilbert 8))
        Assert.Throws<OperationCanceledException>(fun () -> Poly.berkowitz Poly.bitLimit source.Token la |> ignore) |> ignore
        Assert.Throws<OperationCanceledException>(fun () -> Poly.faddeev Poly.bitLimit source.Token la |> ignore) |> ignore

    [<TestMethod>]
    member _.RegisteredAsAnExactDecomposition() =
        CollectionAssert.Contains(MatrixEngine.DecompositionOperations, "char-poly")
        Assert.IsTrue(MatrixEngine.SupportsExact "char-poly")
        Assert.IsFalse(MatrixEngine.RequiresB "char-poly")
