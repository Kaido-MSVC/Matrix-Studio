namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Exact eigen (v0.6.0 stage 3): the examples of report §5, the outputs of D7 in the order of D11, the status and
/// warnings, unsplit factors (multiplicity, exact real-root count), the integer basis option over ℚ(√d), one d per
/// field, and an independent check of every result: Σ alg = n, 1 ≤ geo ≤ alg, (A − λI)v = 0 in the field of λ,
/// AP = PD column by column, p(A) = 0.
[<TestClass>]
type EigenTests() =
    let parse (text: string) =
        text.Split('\n') |> Array.map (fun row -> row.Split(',', StringSplitOptions.TrimEntries))

    let rational (x: string array array) = array2D x |> Array2D.map Rational.Parse

    let calculateWith integerBasis (a: string array array) =
        MatrixEngine.Calculate(CalculationRequest(Operation = "eigen", Mode = ArithmeticMode.Exact, A = a, IntegerBasis = integerBasis))

    let calculate text = calculateWith false (parse text)

    let names (result: CalculationResult) = result.Outputs |> Array.map (fun o -> o.Name)

    let output (result: CalculationResult) name = (result.Outputs |> Array.find (fun o -> o.Name = name))

    let cells (result: CalculationResult) name = (output result name).Cells |> Array.map (String.concat " ")

    let column (result: CalculationResult) name = (output result name).Cells |> Array.map (fun row -> row[0])

    let blockDiagonal (blocks: Rational[,] list) =
        let n = blocks |> List.sumBy (fun b -> b.GetLength 0)
        let result = Array2D.create n n Rational.Zero
        let mutable offset = 0
        for b in blocks do
            let k = b.GetLength 0
            for i in 0 .. k - 1 do
                for j in 0 .. k - 1 do result[offset + i, offset + j] <- b[i,j]
            offset <- offset + k
        result

    let block text = rational (parse text)

    let toText (x: Rational[,]) = Array.init (x.GetLength 0) (fun i -> Array.init (x.GetLength 1) (fun j -> string x[i,j]))

    /// S·B·S⁻¹ with S = L·U, L and U unit triangular with entries −1..1, so S⁻¹ is an integer matrix too.
    let similar (random: Random) (b: Rational[,]) =
        let n = b.GetLength 0
        let lower = Array2D.init n n (fun i j -> if i = j then 1I elif i > j then BigInteger(random.Next(-1, 2)) else 0I)
        let upper = Array2D.init n n (fun i j -> if i = j then 1I elif i < j then BigInteger(random.Next(-1, 2)) else 0I)
        let product (a: BigInteger[,]) (c: BigInteger[,]) =
            Array2D.init n n (fun i j -> Seq.sum (seq { for k in 0 .. n - 1 -> a[i,k] * c[k,j] }))
        let inverse (m: BigInteger[,]) isLower =
            let x = Array2D.zeroCreate<BigInteger> n n
            for c in 0 .. n - 1 do
                let order = if isLower then [ 0 .. n - 1 ] else [ n - 1 .. -1 .. 0 ]
                for i in order do
                    let others = if isLower then [ 0 .. i - 1 ] else [ i + 1 .. n - 1 ]
                    x[i,c] <- (if i = c then 1I else 0I) - (others |> List.sumBy (fun k -> m[i,k] * x[k,c]))
            x
        let s = product lower upper |> Array2D.map (fun v -> Rational.Create(v, 1I))
        let si = product (inverse upper false) (inverse lower true) |> Array2D.map (fun v -> Rational.Create(v, 1I))
        let multiply (a: Rational[,]) (c: Rational[,]) =
            Array2D.init n n (fun i j ->
                let mutable sum = Rational.Zero
                for k in 0 .. n - 1 do sum <- Rational.Add(sum, Rational.Multiply(a[i,k], c[k,j]))
                sum)
        multiply (multiply s b) si

    /// The independent check of a decomposition, with the test's own loops.
    let verify (x: Rational[,]) (d: Eigen.Decomposition) =
        let n = x.GetLength 0
        let algebraic = (d.Spaces |> Array.sumBy (fun (_, a, _) -> a))
                        + (d.Spectrum.Unresolved |> Array.sumBy (fun u -> u.Multiplicity * (u.Factor.Length - 1)))
        Assert.AreEqual(n, algebraic, "Σ alg = n")
        let mutable allFull = true
        for value, a, basis in d.Spaces do
            match value, basis with
            | Eigen.RationalValue lambda, Eigen.RationalBasis b ->
                let g = b.GetLength 1
                Assert.IsTrue(g >= 1 && g <= a, "1 <= geo <= alg")
                if g < a then allFull <- false
                for j in 0 .. g - 1 do
                    Assert.IsTrue(seq { for i in 0 .. n - 1 -> not b[i,j].IsZero } |> Seq.exists id, "v ≠ 0")
                    for i in 0 .. n - 1 do
                        let mutable sum = Rational.Multiply(Rational.Subtract(Rational.Zero, lambda), b[i,j])
                        for k in 0 .. n - 1 do sum <- Rational.Add(sum, Rational.Multiply(x[i,k], b[k,j]))
                        Assert.IsTrue(sum.IsZero, $"(A − λI)v = 0 for λ = {lambda}")
            | Eigen.RadicalValue lambda, Eigen.RadicalBasis b ->
                let g = b.GetLength 1
                Assert.IsTrue(g >= 1 && g <= a, "1 <= geo <= alg")
                if g < a then allFull <- false
                for j in 0 .. g - 1 do
                    Assert.IsTrue(seq { for i in 0 .. n - 1 -> not (Radical.isZero b[i,j]) } |> Seq.exists id, "v ≠ 0")
                    for i in 0 .. n - 1 do
                        // One field per λ: every entry in ℚ(√d) with the d of λ.
                        Assert.AreEqual(lambda.D, b[i,j].D, "one d per field")
                        let mutable sum = Radical.multiply (Radical.ofRational lambda.D (Rational.Parse "-1")) (Radical.multiply lambda b[i,j])
                        for k in 0 .. n - 1 do sum <- Radical.add sum (Radical.multiply (Radical.ofRational lambda.D x[i,k]) b[k,j])
                        Assert.IsTrue(Radical.isZero sum, $"(A − λI)v = 0 for λ = {Radical.format lambda}")
            | _ -> Assert.Fail "a basis in the wrong field"
        if not allFull then Assert.IsFalse(d.Diagonalizable, "geo < alg: not diagonalizable")
        // p(A) = 0 with the test's own Horner (small orders).
        if n <= 8 then
            let mutable b = Array2D.create n n Rational.Zero
            for c in d.Spectrum.Polynomial do
                let current = b
                b <- Array2D.init n n (fun i j ->
                        let mutable sum = if i = j then c else Rational.Zero
                        for t in 0 .. n - 1 do sum <- Rational.Add(sum, Rational.Multiply(current[i,t], x[t,j]))
                        sum)
            Assert.IsTrue(b |> Seq.cast<Rational> |> Seq.forall (fun v -> v.IsZero), "p(A) = 0")

    let decompose x = Eigen.decompose false CancellationToken.None x

    [<TestMethod>]
    member _.ReportExamples() =
        let fullNames k = [| "p(λ)"; "λ"; "alg"; "geo" |] |> Array.append <| Array.init k (fun i -> $"E{i + 1}")
        let diagonalNames k = Array.append (fullNames k) [| "P"; "D" |]
        // [[2,1],[1,2]]
        let r = calculate "2,1\n1,2"
        Assert.AreEqual("diagonalizable", r.Status)
        CollectionAssert.AreEqual(diagonalNames 2, names r)
        CollectionAssert.AreEqual([| "1 -4 3" |], cells r "p(λ)")
        CollectionAssert.AreEqual([| "3"; "1" |], column r "λ")
        CollectionAssert.AreEqual([| "1"; "1" |], column r "alg")
        CollectionAssert.AreEqual([| "1"; "1" |], column r "geo")
        CollectionAssert.AreEqual([| "1"; "1" |], column r "E1")
        CollectionAssert.AreEqual([| "-1"; "1" |], column r "E2")
        CollectionAssert.AreEqual([| "1 -1"; "1 1" |], cells r "P")
        CollectionAssert.AreEqual([| "3 0"; "0 1" |], cells r "D")
        Assert.AreEqual(0, r.Warnings.Length)
        Assert.IsTrue((output r "P").CanReuse && (output r "D").CanReuse && (output r "E1").CanReuse)
        Assert.IsFalse((output r "λ").CanReuse || (output r "alg").CanReuse || (output r "p(λ)").CanReuse)
        // Upper triangular.
        let r = calculate "1,2,3\n0,4,5\n0,0,6"
        Assert.AreEqual("diagonalizable", r.Status)
        CollectionAssert.AreEqual([| "6"; "4"; "1" |], column r "λ")
        CollectionAssert.AreEqual([| "8/5"; "5/2"; "1" |], column r "E1")
        CollectionAssert.AreEqual([| "6 0 0"; "0 4 0"; "0 0 1" |], cells r "D")
        // 2I + rank 1: a repeated eigenvalue with a full eigenspace.
        let r = calculate "3,1,1\n1,3,1\n1,1,3"
        Assert.AreEqual("diagonalizable", r.Status)
        CollectionAssert.AreEqual([| "5"; "2" |], column r "λ")
        CollectionAssert.AreEqual([| "1"; "2" |], column r "alg")
        CollectionAssert.AreEqual([| "1"; "2" |], column r "geo")
        CollectionAssert.AreEqual([| "-1 -1"; "1 0"; "0 1" |], cells r "E2")
        CollectionAssert.AreEqual([| "1 -1 -1"; "1 1 0"; "1 0 1" |], cells r "P")
        CollectionAssert.AreEqual([| "5 0 0"; "0 2 0"; "0 0 2" |], cells r "D")
        // A Jordan block: no P, D, no warning.
        let r = calculate "2,1\n0,2"
        Assert.AreEqual("not-diagonalizable", r.Status)
        CollectionAssert.AreEqual(fullNames 1, names r)
        CollectionAssert.AreEqual([| "2" |], column r "alg")
        CollectionAssert.AreEqual([| "1" |], column r "geo")
        CollectionAssert.AreEqual([| "1"; "0" |], column r "E1")
        Assert.AreEqual(0, r.Warnings.Length)
        // Fibonacci: real radicals, P with radicals (not reusable).
        let r = calculate "1,1\n1,0"
        Assert.AreEqual("diagonalizable", r.Status)
        CollectionAssert.AreEqual([| "1 -1 -1" |], cells r "p(λ)")
        CollectionAssert.AreEqual([| "(1+√5)/2"; "(1-√5)/2" |], column r "λ")
        CollectionAssert.AreEqual([| "(1+√5)/2"; "1" |], column r "E1")
        CollectionAssert.AreEqual([| "(1-√5)/2"; "1" |], column r "E2")
        CollectionAssert.AreEqual([| "(1+√5)/2 (1-√5)/2"; "1 1" |], cells r "P")
        CollectionAssert.AreEqual([| "(1+√5)/2 0"; "0 (1-√5)/2" |], cells r "D")
        Assert.IsFalse((output r "P").CanReuse || (output r "D").CanReuse || (output r "E1").CanReuse)
        // Rotation: diagonalizable over ℂ only.
        let r = calculate "0,-1\n1,0"
        Assert.AreEqual("diagonalizable-complex", r.Status)
        CollectionAssert.AreEqual([| "i"; "-i" |], column r "λ")
        CollectionAssert.AreEqual([| "i"; "1" |], column r "E1")
        CollectionAssert.AreEqual([| "-i"; "1" |], column r "E2")
        CollectionAssert.AreEqual([| "i 0"; "0 -i" |], cells r "D")
        // Symmetric 3 × 3: p = (λ − 2)(λ² − 4λ + 2).
        let r = calculate "2,1,0\n1,2,1\n0,1,2"
        Assert.AreEqual("diagonalizable", r.Status)
        CollectionAssert.AreEqual([| "2+√2"; "2"; "2-√2" |], column r "λ")
        CollectionAssert.AreEqual([| "1"; "√2"; "1" |], column r "E1")
        CollectionAssert.AreEqual([| "-1"; "0"; "1" |], column r "E2")
        CollectionAssert.AreEqual([| "1"; "-√2"; "1" |], column r "E3")
        // The companion matrix of λ³ − λ − 1: an unsplit cubic, still decided (over ℂ).
        let r = calculate "0,0,1\n1,0,1\n0,1,0"
        Assert.AreEqual("diagonalizable-complex", r.Status)
        CollectionAssert.AreEqual([| "p(λ)"; "q1(λ)"; "λ≈" |], names r)
        CollectionAssert.AreEqual([| "1 0 -1 -1" |], cells r "q1(λ)")
        let approximations = column r "λ≈"
        Assert.AreEqual(3, approximations.Length)
        StringAssert.StartsWith(approximations[0], "≈1.3247179572")
        StringAssert.Contains(approximations[1], "+0.5622795")
        StringAssert.Contains(approximations[2], "-0.5622795")
        CollectionAssert.AreEqual(
            [| "Some eigenvalues are roots of a factor of degree 3 or more; they are shown as decimal approximations, without eigenvectors."
               "P and D are not shown: some eigenvalues have no exact form." |], r.Warnings)

    [<TestMethod>]
    member _.UnsplitFactorsAreDecidedExactly() =
        let c = block "0,0,1\n1,0,1\n0,1,0"
        let identity = Array2D.init 3 3 (fun i j -> if i = j then Rational.Parse "1" else Rational.Zero)
        // (λ³ − λ − 1)² with two companion blocks: nullity q(A) = 6 = 2·3, diagonalizable over ℂ.
        let twice = calculateWith false (toText (blockDiagonal [ c; c ]))
        Assert.AreEqual("diagonalizable-complex", twice.Status)
        CollectionAssert.AreEqual([| "1 0 -1 -1" |], cells twice "q1(λ)")
        Assert.AreEqual(3, (column twice "λ≈").Length)
        CollectionAssert.Contains(twice.Warnings, "Some factors q(λ) divide p(λ) more than once; λ≈ lists each of their roots once.")
        CollectionAssert.Contains(twice.Warnings, "P and D are not shown: some eigenvalues have no exact form.")
        // [[C, I], [0, C]]: nullity q(A) = 3 < 6, not diagonalizable, so no P and D warning.
        let jordan = Array2D.init 6 6 (fun i j ->
            if i < 3 && j < 3 then c[i,j] elif i >= 3 && j >= 3 then c[i-3,j-3] elif i < 3 && j >= 3 then identity[i,j-3] else Rational.Zero)
        let r = calculateWith false (toText jordan)
        Assert.AreEqual("not-diagonalizable", r.Status)
        CollectionAssert.DoesNotContain(r.Warnings, "P and D are not shown: some eigenvalues have no exact form.")
        // λ³ − 3λ + 1 (three real roots) from a non-symmetric companion matrix: diagonalizable over ℝ, decided by
        // the exact count of real roots, not by approximations.
        let r = calculate "0,0,-1\n1,0,3\n0,1,0"
        Assert.AreEqual("diagonalizable", r.Status)
        Assert.AreEqual(2, r.Warnings.Length)
        // Mixed: an exact pair, a rational value and an unsplit cubic.
        let mixed = blockDiagonal [ c; block "1,1\n1,0"; block "-4" ]
        let r = calculateWith false (toText mixed)
        CollectionAssert.AreEqual([| "p(λ)"; "λ"; "alg"; "geo"; "E1"; "E2"; "E3"; "q1(λ)"; "λ≈" |], names r)
        CollectionAssert.AreEqual([| "(1+√5)/2"; "(1-√5)/2"; "-4" |], column r "λ")
        Assert.AreEqual("diagonalizable-complex", r.Status)
        verify mixed (decompose mixed)

    [<TestMethod>]
    member _.RealRootCount() =
        let count (p: int list) = Poly.realRootCount Poly.bitLimit CancellationToken.None (p |> List.map BigInteger |> Array.ofList)
        Assert.AreEqual(1, count [ 1; 0; -1; -1 ])                 // λ³ − λ − 1
        Assert.AreEqual(3, count [ 1; 0; -3; 1 ])                  // λ³ − 3λ + 1
        Assert.AreEqual(4, count [ 1; 0; -5; 0; 6 ])               // (λ² − 2)(λ² − 3)
        Assert.AreEqual(4, count [ 1; 0; -10; 0; 1 ])              // λ⁴ − 10λ² + 1 (√2 ± √3)
        Assert.AreEqual(0, count [ 1; 0; 0; 0; 1 ])                // λ⁴ + 1
        Assert.AreEqual(3, count [ 1; 0; 0; 0; -4; 2 ])            // λ⁵ − 4λ + 2
        Assert.AreEqual(3, count [ 1; 0; -1000001; 0; 0; 2 ])      // ±1000.0005 and one root near 0.0126
        // Against the approximations of a well-separated random case.
        let random = Random(3)
        for _ in 1 .. 40 do
            let a = Array2D.init 8 8 (fun _ _ -> Rational.Create(BigInteger(random.Next(-5, 6)), 1I))
            let s = Eigen.spectrum CancellationToken.None a
            for u in s.Unresolved do
                let lcm = u.Factor |> Array.fold (fun l c -> l / BigInteger.GreatestCommonDivisor(l, c.Denominator) * c.Denominator) 1I
                let integers = u.Factor |> Array.map (fun c -> c.Numerator * (lcm / c.Denominator))
                let real = u.Roots |> Array.filter (fun z -> abs z.Imaginary < 1e-7) |> Array.length
                Assert.AreEqual(real, Poly.realRootCount Poly.bitLimit CancellationToken.None integers)

    [<TestMethod>]
    member _.IntegerBasisOverRadicals() =
        // ((1+√5)/2, 1) × 2 = (1+√5, 2).
        let r = calculateWith true (parse "1,1\n1,0")
        CollectionAssert.AreEqual([| "1+√5"; "2" |], column r "E1")
        CollectionAssert.AreEqual([| "1-√5"; "2" |], column r "E2")
        CollectionAssert.AreEqual([| "1+√5 1-√5"; "2 2" |], cells r "P")
        // Rational eigenvalues as in v0.5.0: (8/5, 5/2, 1) → (16, 25, 10).
        let r = calculateWith true (parse "1,2,3\n0,4,5\n0,0,6")
        CollectionAssert.AreEqual([| "16"; "25"; "10" |], column r "E1")
        // The definition: times the LCM of every denominator of a and b, divided by the GCD of every a and b.
        let q (text: string) = Rational.Parse text
        let v (a: string) (b: string) = Radical.create 5I (q a) (q b)
        let scaled = Radical.integerColumns (array2D [ [ v "1/2" "1/3" ]; [ v "1/6" "0" ] ])
        CollectionAssert.AreEqual([| "3+2√5"; "1" |], [| Radical.format scaled[0,0]; Radical.format scaled[1,0] |])
        let scaled = Radical.integerColumns (array2D [ [ v "2" "4" ]; [ v "6" "0" ] ])
        CollectionAssert.AreEqual([| "1+2√5"; "3" |], [| Radical.format scaled[0,0]; Radical.format scaled[1,0] |])
        // Signs are kept, and every option still gives eigenvectors.
        for text in [ "0,-1\n1,1"; "2,1,0\n1,2,1\n0,1,2"; "1/2,1/3\n1/4,1/5" ] do
            let x = block text
            verify x (Eigen.decompose true CancellationToken.None x)

    [<TestMethod>]
    member _.OneFieldPerD() =
        // λ = ±√2, ±2√2, ±√2/2 (Δ = 8, 32 and the scaled 2): every value and vector in ℚ(√2), d = 2.
        let x = blockDiagonal [ block "0,2\n1,0"; block "0,8\n1,0"; block "0,1/2\n1,0" ]
        let d = decompose x
        CollectionAssert.AreEqual([| "2√2"; "√2"; "√2/2"; "-√2/2"; "-√2"; "-2√2" |],
                                  d.Spaces |> Array.map (fun (v, _, _) -> Eigen.valueText v))
        for value, _, _ in d.Spaces do
            match value with
            | Eigen.RadicalValue q -> Assert.AreEqual(2I, q.D)
            | Eigen.RationalValue _ -> Assert.Fail "a radical value"
        Assert.IsTrue(d.Diagonalizable && d.AllReal)
        verify x d
        // Mixing two fields is refused, never computed with the wrong d.
        let root2 = Radical.create 2I Rational.Zero Rational.One
        let root3 = Radical.create 3I Rational.Zero Rational.One
        Assert.ThrowsExactly<InvalidOperationException>(fun () -> Radical.add root2 root3 |> ignore) |> ignore
        // A rational value belongs to every field.
        Assert.AreEqual("1+√3", Radical.format (Radical.add (Radical.ofRational 2I Rational.One) root3))

    [<TestMethod>]
    member _.RandomCrossCheck() =
        let random = Random(613)
        let q (text: string) = Rational.Parse text
        // Diagonalizable with repeated rational values.
        for n in [ 4; 7; 10 ] do
            let values = [| "3"; "3"; "-1"; "1/2"; "3"; "-1"; "0"; "2/3"; "1/2"; "-1" |]
            let b = Array2D.init n n (fun i j -> if i = j then q values[i] else Rational.Zero)
            let x = similar random b
            let d = decompose x
            Assert.IsTrue(d.Diagonalizable && d.AllReal)
            verify x d
        // Radical and complex blocks, a Jordan block, rational values.
        for _ in 1 .. 6 do
            let blocks = [ block "1,1\n1,0"; block "0,-3\n1,1"; block "2,1\n0,2"; block "5"; block "0,7\n1,0" ]
            let x = similar random (blockDiagonal blocks)
            let d = decompose x
            Assert.IsFalse(d.Diagonalizable)
            CollectionAssert.AreEqual([| "5"; "√7"; "2"; "(1+√5)/2"; "(1-√5)/2"; "-√7"; "(1+i√11)/2"; "(1-i√11)/2" |],
                                      d.Spaces |> Array.map (fun (v, _, _) -> Eigen.valueText v))
            verify x d
        // Random small integer matrices: whatever comes out is checked.
        for _ in 1 .. 60 do
            let n = random.Next(1, 7)
            let x = Array2D.init n n (fun _ _ -> Rational.Create(BigInteger(random.Next(-3, 4)), 1I))
            verify x (decompose x)

    [<TestMethod>]
    member _.WorstCase32WithRadicals() =
        // 16 blocks with values a ± √k and a ± i√k, made dense by S·B·S⁻¹: 32 radical eigenvalues.
        let ks = [| 2; 3; 5; 6; 7; 10; 11; 13 |]
        let blocks =
            [ for b in 0 .. 15 ->
                let k = ks[b % 8] * (if b < 8 then 1 else -1)
                block $"{b % 3},{k}\n1,{b % 3}" ]
        let x = similar (Random(32)) (blockDiagonal blocks)
        let d = decompose x
        Assert.AreEqual(32, d.Spaces.Length)
        Assert.AreEqual(0, d.Spectrum.Unresolved.Length)
        Assert.IsTrue(d.Diagonalizable && not d.AllReal)
        verify x d
        // Cancellation between eigenspaces comes out as OperationCanceledException, not AggregateException.
        use source = new CancellationTokenSource(300)
        Assert.Throws<OperationCanceledException>(fun () -> Eigen.decompose false source.Token x |> ignore) |> ignore

    [<TestMethod>]
    member _.ErrorsAndRouting() =
        let big = Array.init 33 (fun i -> Array.init 33 (fun j -> if i = j then "1" else "0"))
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> calculateWith false big |> ignore)
        Assert.AreEqual("Exact eigenvalues support at most 32 × 32 matrices.", error.Message)
        Assert.ThrowsExactly<ArgumentException>(fun () -> calculateWith false (parse "1,2,3\n4,5,6") |> ignore) |> ignore
        use source = new CancellationTokenSource()
        source.Cancel()
        Assert.Throws<OperationCanceledException>(fun () ->
            MatrixEngine.Calculate(CalculationRequest(Operation = "eigen", Mode = ArithmeticMode.Exact, A = parse "1,1\n1,0"), source.Token) |> ignore) |> ignore
        // Floating-point eigen is unchanged (D8): λ and V.
        let float = MatrixEngine.Calculate(CalculationRequest(Operation = "eigen", Mode = ArithmeticMode.Float, A = parse "2,1\n1,2"))
        CollectionAssert.AreEqual([| "λ"; "V" |], names float)
        // 1 × 1 and the zero matrix.
        let r = calculate "-7/2"
        CollectionAssert.AreEqual([| "-7/2" |], column r "λ")
        Assert.AreEqual("diagonalizable", r.Status)
        let r = calculate "0,0\n0,0"
        CollectionAssert.AreEqual([| "0" |], column r "λ")
        CollectionAssert.AreEqual([| "2" |], column r "geo")
        CollectionAssert.AreEqual([| "1 0"; "0 1" |], cells r "P")
