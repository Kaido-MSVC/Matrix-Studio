namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Eigenvalues (v0.6.0 stage 2): the textbook examples of the report, random S·D·S⁻¹, completeness of the integer
/// roots against trying every integer in [−N, N], quadratic factors only after exact division (R3), the text of
/// ℚ(√d), the order D11, the R2 message and cancellation.
[<TestClass>]
type SpectrumTests() =
    let parse (text: string) =
        text.Split('\n') |> Array.map (fun row -> row.Split(',', StringSplitOptions.TrimEntries))

    let rational (x: string array array) = array2D x |> Array2D.map Rational.Parse

    let q (text: string) = Rational.Parse text

    let spectrumOf text = Eigen.spectrum CancellationToken.None (rational (parse text))

    /// "value×multiplicity" for each exact eigenvalue, in order.
    let values (s: Eigen.Spectrum) = s.Values |> Array.map (fun (v, m) -> $"{Eigen.valueText v}×{m}")

    let factorText (u: Eigen.Unresolved) = u.Factor |> Array.map string |> String.concat " "

    let blockDiagonal (blocks: string list) =
        let parts = blocks |> List.map (fun b -> rational (parse b))
        let n = parts |> List.sumBy (fun b -> b.GetLength 0)
        let result = Array2D.create n n Rational.Zero
        let mutable offset = 0
        for b in parts do
            let k = b.GetLength 0
            for i in 0 .. k - 1 do
                for j in 0 .. k - 1 do result[offset + i, offset + j] <- b[i,j]
            offset <- offset + k
        result

    let check (expected: string list) (s: Eigen.Spectrum) =
        CollectionAssert.AreEqual(Array.ofList expected, values s, String.Join(", ", values s))

    [<TestMethod>]
    member _.TextbookExamples() =
        check [ "3×1"; "1×1" ] (spectrumOf "2,1\n1,2")
        check [ "6×1"; "4×1"; "1×1" ] (spectrumOf "1,2,3\n0,4,5\n0,0,6")
        check [ "5×1"; "2×2" ] (spectrumOf "3,1,1\n1,3,1\n1,1,3")
        check [ "2×2" ] (spectrumOf "2,1\n0,2")
        check [ "(1+√5)/2×1"; "(1-√5)/2×1" ] (spectrumOf "1,1\n1,0")
        check [ "i×1"; "-i×1" ] (spectrumOf "0,-1\n1,0")
        check [ "2+√2×1"; "2×1"; "2-√2×1" ] (spectrumOf "2,1,0\n1,2,1\n0,1,2")
        check [ "(1+i√3)/2×1"; "(1-i√3)/2×1" ] (spectrumOf "0,-1\n1,1")
        check [ "1+2i×1"; "1-2i×1" ] (spectrumOf "1,-2\n2,1")
        // Rational matrices: the roots of p_LA are divided by L.
        check [ "(1+√5)/4×1"; "(1-√5)/4×1" ] (spectrumOf "1/2,1/2\n1/2,0")
        check [ "1/2×1"; "1/3×1" ] (spectrumOf "1/2,0\n0,1/3")
        check [ "0×2" ] (spectrumOf "0,1\n0,0")
        check [ "0×3" ] (spectrumOf "0,0,0\n0,0,0\n0,0,0")
        for s in [ spectrumOf "2,1\n1,2"; spectrumOf "1,1\n1,0" ] do Assert.AreEqual(0, s.Unresolved.Length)

    [<TestMethod>]
    member _.IrreducibleCubicIsLeftWithApproximations() =
        // The companion matrix of λ³ − λ − 1: no rational roots, so the cubic is irreducible.
        let s = spectrumOf "0,0,1\n1,0,1\n0,1,0"
        Assert.AreEqual(0, s.Values.Length)
        Assert.AreEqual(1, s.Unresolved.Length)
        let u = s.Unresolved[0]
        Assert.AreEqual("1 0 -1 -1", factorText u)
        Assert.IsTrue(u.Irreducible)
        Assert.AreEqual(1, u.Multiplicity)
        Assert.AreEqual(3, u.Roots.Length)
        // The real root (plastic number) first, then the complex pair, positive imaginary part first.
        Assert.AreEqual(1.324717957244746, u.Roots[0].Real, 1e-12)
        Assert.AreEqual(0.0, u.Roots[0].Imaginary)
        Assert.IsTrue(u.Roots[1].Imaginary > 0.0 && u.Roots[2].Imaginary < 0.0)
        Assert.AreEqual(u.Roots[1].Real, u.Roots[2].Real, 1e-12)

    [<TestMethod>]
    member _.QuadraticFactorsAndRepeatedFactors() =
        // (λ² − 2)(λ² − 3): degree 4 split by the quadratic search.
        let quartic = Eigen.spectrum CancellationToken.None (blockDiagonal [ "0,2\n1,0"; "0,3\n1,0" ])
        check [ "√3×1"; "√2×1"; "-√2×1"; "-√3×1" ] quartic
        // (λ² + 1)²: not square-free, Yun's decomposition gives multiplicity 2.
        check [ "i×2"; "-i×2" ] (Eigen.spectrum CancellationToken.None (blockDiagonal [ "0,-1\n1,0"; "0,-1\n1,0" ]))
        // Real before complex, each from large to small.
        check [ "3×1"; "(1+√5)/2×1"; "(1-√5)/2×1"; "i×1"; "-i×1" ]
            (Eigen.spectrum CancellationToken.None (blockDiagonal [ "1,1\n1,0"; "0,-1\n1,0"; "3" ]))
        // A repeated irrational quartic (Hilbert 4 twice) stays unsplit with multiplicity 2.
        let h4 = "1,1/2,1/3,1/4\n1/2,1/3,1/4,1/5\n1/3,1/4,1/5,1/6\n1/4,1/5,1/6,1/7"
        let twice = Eigen.spectrum CancellationToken.None (blockDiagonal [ h4; h4 ])
        Assert.AreEqual(0, twice.Values.Length)
        Assert.AreEqual(1, twice.Unresolved.Length)
        Assert.AreEqual(2, twice.Unresolved[0].Multiplicity)
        Assert.AreEqual(5, twice.Unresolved[0].Factor.Length)
        Assert.IsFalse(twice.Unresolved[0].Irreducible)
        Assert.AreEqual(4, twice.Unresolved[0].Roots.Length)

    [<TestMethod>]
    member _.RandomSimilarMatricesGiveBackEveryEigenvalue() =
        let random = Random(20261213)
        let diagonal = [| "5"; "2"; "2"; "-3"; "1/2"; "-7/3"; "0"; "2" |]
        for n in [ 8; 16; 32 ] do
            // S = L·U with unit triangular integer L, U (entries −1..1): S⁻¹ = U⁻¹·L⁻¹ is an integer matrix too.
            let lower = Array2D.init n n (fun i j -> if i = j then 1I elif i > j then BigInteger(random.Next(-1, 2)) else 0I)
            let upper = Array2D.init n n (fun i j -> if i = j then 1I elif i < j then BigInteger(random.Next(-1, 2)) else 0I)
            let product (a: BigInteger[,]) (b: BigInteger[,]) =
                Array2D.init n n (fun i j -> Seq.sum (seq { for k in 0 .. n - 1 -> a[i,k] * b[k,j] }))
            let inverse (m: BigInteger[,]) isLower =
                let x = Array2D.zeroCreate<BigInteger> n n
                for c in 0 .. n - 1 do
                    let order = if isLower then [ 0 .. n - 1 ] else [ n - 1 .. -1 .. 0 ]
                    for i in order do
                        let others = if isLower then [ 0 .. i - 1 ] else [ i + 1 .. n - 1 ]
                        x[i,c] <- (if i = c then 1I else 0I) - (others |> List.sumBy (fun k -> m[i,k] * x[k,c]))
                x
            let s = product lower upper
            let si = product (inverse upper false) (inverse lower true)
            let d = Array.init n (fun i -> q diagonal[i % diagonal.Length])
            let a = Array2D.init n n (fun i j ->
                let mutable sum = Rational.Zero
                for k in 0 .. n - 1 do sum <- Rational.Add(sum, Rational.Multiply(Rational.Create(s[i,k] * si[k,j], 1I), d[k]))
                sum)
            let result = Eigen.spectrum CancellationToken.None a
            let expected =
                d |> Array.countBy string |> Array.map (fun (v, m) -> q v, m)
                |> Array.sortWith (fun (x, _) (y, _) -> Eigen.compareValues (Eigen.RationalValue x) (Eigen.RationalValue y))
                |> Array.map (fun (v, m) -> $"{v}×{m}")
            CollectionAssert.AreEqual(expected, values result, $"order {n}")
            Assert.AreEqual(0, result.Unresolved.Length)

    [<TestMethod>]
    member _.IntegerRootsAreCompleteAgainstTryingEveryInteger() =
        let random = Random(7)
        let multiply (p: BigInteger[]) (r: BigInteger[]) =
            let result = Array.zeroCreate<BigInteger> (p.Length + r.Length - 1)
            for i in 0 .. p.Length - 1 do
                for j in 0 .. r.Length - 1 do result[i + j] <- result[i + j] + p[i] * r[j]
            result
        for trial in 1 .. 300 do
            // Random linear factors (repeats allowed) times a random monic polynomial of degree 0 to 4.
            let mutable f = [| 1I |]
            for _ in 1 .. random.Next(0, 5) do f <- multiply f [| 1I; BigInteger(-random.Next(-6, 7)) |]
            let other = Array.init (random.Next(1, 6)) (fun k -> if k = 0 then 1I else BigInteger(random.Next(-5, 6)))
            f <- multiply f other
            if f.Length > 1 then
                let bound = Poly.cauchyBound f
                let found =
                    Poly.squareFreeParts Poly.bitLimit CancellationToken.None f
                    |> Array.collect (fun (s, m) -> Poly.integerRoots CancellationToken.None s bound |> Array.map (fun r -> r, m))
                    |> Array.sortBy fst
                // Every integer in [−N, N], with its multiplicity by repeated synthetic division.
                let brute =
                    [| for r in -bound .. bound do
                        let mutable p = f
                        let mutable m = 0
                        while p.Length > 1 && (snd (Poly.syntheticDivision p r)).IsZero do
                            p <- fst (Poly.syntheticDivision p r)
                            m <- m + 1
                        if m > 0 then yield r, m |]
                CollectionAssert.AreEqual(brute, found, $"trial {trial}: {String.Join(' ', f)}")

    [<TestMethod>]
    member _.QuadraticFactorsNeedExactDivision() =
        // g = (μ² − 2)(μ² − 3) = μ⁴ − 5μ² + 6.
        let g = [| 1I; 0I; -5I; 0I; 6I |]
        let good = [| Complex(sqrt 2.0, 0.0); Complex(-sqrt 2.0, 0.0); Complex(sqrt 3.0, 0.0); Complex(-sqrt 3.0, 0.0) |]
        let found, rest = Poly.quadraticFactors CancellationToken.None g good
        Assert.AreEqual(2, found.Length)
        CollectionAssert.AreEqual([| 1I |], rest)
        // Poor approximations: pairs round to μ² − 3μ + 2, μ² − 5μ + 6, … none of which divides g. Nothing is used.
        let poor = [| Complex(1.0, 0.0); Complex(2.0, 0.0); Complex(3.0, 0.0); Complex(-0.9, 0.0) |]
        let none, unchanged = Poly.quadraticFactors CancellationToken.None g poor
        Assert.AreEqual(0, none.Length)
        CollectionAssert.AreEqual(g, unchanged)
        // A wrong pair can round to a true factor: (λ²−λ−11)'s −2.854 with (λ²−λ−8)'s 3.372 gives λ² − λ − 10, and
        // (λ²−λ−8)'s −2.372 with (λ²−λ−11)'s 3.854 gives λ² − λ − 9. The roots of those factors, not the wrong pair,
        // are marked as used, so all four factors are found (before the fix (λ²−λ−8)(λ²−λ−11) stayed unsplit).
        let factors = [ [| 1I; -1I; -8I |]; [| 1I; -1I; -9I |]; [| 1I; -1I; -10I |]; [| 1I; -1I; -11I |] ]
        let product = factors |> List.reduce (fun p q ->
            Array.init (p.Length + q.Length - 1) (fun k ->
                Seq.sum (seq { for i in 0 .. p.Length - 1 do
                                 let j = k - i
                                 if j >= 0 && j < q.Length then yield p[i] * q[j] })))
        let roots m = (1.0 - sqrt (1.0 + 4.0 * m)) / 2.0, (1.0 + sqrt (1.0 + 4.0 * m)) / 2.0
        let (a8, b8), (a9, b9), (a10, b10), (a11, b11) = roots 8.0, roots 9.0, roots 10.0, roots 11.0
        let order = [| a11; a8; b8; b11; a10; b10; a9; b9 |] |> Array.map (fun x -> Complex(x, 0.0))
        let all, left = Poly.quadraticFactors CancellationToken.None product order
        Assert.AreEqual(4, all.Length)
        CollectionAssert.AreEqual([| 1I |], left)
        // Through the whole pipeline: approximations scaled by 1.5 round to no factor of g (μ² − 4, μ² − 7,
        // μ² − 5μ + 6, μ² − 6, …), so the quartic stays one unsplit factor, and no value is given for it.
        let scaled (a: Rational[,]) = Eigen.floatEigenvalues a |> Array.map (fun z -> z * 1.5)
        let quartic = blockDiagonal [ "0,2\n1,0"; "0,3\n1,0" ]
        let s = Eigen.spectrumWith Poly.bitLimit scaled CancellationToken.None quartic
        Assert.AreEqual(0, s.Values.Length)
        Assert.AreEqual(1, s.Unresolved.Length)
        Assert.AreEqual("1 0 -5 0 6", factorText s.Unresolved[0])
        Assert.IsFalse(s.Unresolved[0].Irreducible)
        // Shifted by 0.37 one pair (√2 + 0.37, −√3 + 0.37) happens to round to μ² − 2, which divides g: it is used,
        // and the values it gives are right; whatever is found, only true eigenvalues come out.
        let shifted (a: Rational[,]) = Eigen.floatEigenvalues a |> Array.map (fun z -> z + Complex(0.37, 0.0))
        let lucky = Eigen.spectrumWith Poly.bitLimit shifted CancellationToken.None quartic
        check [ "√3×1"; "√2×1"; "-√2×1"; "-√3×1" ] lucky
        Assert.AreEqual(0, lucky.Unresolved.Length)

    [<TestMethod>]
    member _.RadicalText() =
        let r d a b = Radical.create (BigInteger(d: int)) (q a) (q b)
        let cases =
            [ r 5 "1/2" "1/2", "(1+√5)/2"; r 5 "1/2" "-1/2", "(1-√5)/2"; r 2 "2" "-1", "2-√2"; r 3 "0" "-1/3", "-√3/3"
              r 5 "0" "3", "3√5"; r 2 "0" "1", "√2"; r -1 "1" "2", "1+2i"; r -1 "1" "-2", "1-2i"; r -1 "0" "1", "i"
              r -1 "0" "-1", "-i"; r -3 "1/2" "-1/2", "(1-i√3)/2"; r -3 "0" "2", "2i√3"; r -3 "0" "1/3", "i√3/3"
              r -1 "0" "1/2", "i/2"; r 5 "1" "1/2", "(2+√5)/2"; r 7 "5" "0", "5" ]
        for value, text in cases do Assert.AreEqual(text, Radical.format value)
        Assert.AreEqual("(1±√5)/2", Radical.formatPair (r 5 "1/2" "1/2"))
        Assert.AreEqual("1±2i", Radical.formatPair (r -1 "1" "-2"))
        Assert.AreEqual("±i", Radical.formatPair (r -1 "0" "1"))
        Assert.AreEqual("±√3/3", Radical.formatPair (r 3 "0" "1/3"))

    [<TestMethod>]
    member _.SquareFreeIntegers() =
        let cases = [ 12I, (2I, 3I); -8I, (2I, -2I); 72I, (6I, 2I); 1I, (1I, 1I); -1I, (1I, -1I); 5I, (1I, 5I)
                      1000003I * 1000003I * 7I, (1000003I, 7I); 999983I * 1000003I, (1I, 999983I * 1000003I)
                      -4I * 1000033I, (2I, -1000033I) ]
        for n, expected in cases do Assert.AreEqual(expected, Poly.squareFreeInteger n, string n)

    [<TestMethod>]
    member _.FieldArithmetic() =
        let five = Radical.field 5I
        let phi = Radical.create 5I (q "1/2") (q "1/2")
        // φ² = φ + 1 = (3 + √5)/2.
        Assert.AreEqual("(3+√5)/2", five.Format (five.Multiply phi phi))
        Assert.AreEqual("(3+√5)/2", five.Format (five.Add phi five.One))
        // 1/φ = φ − 1.
        Assert.AreEqual("(-1+√5)/2", five.Format (five.Divide five.One phi))
        let complex = Radical.field -1I
        let i = Radical.create -1I Rational.Zero Rational.One
        Assert.AreEqual("-1", complex.Format (complex.Multiply i i))
        Assert.AreEqual("-i", complex.Format (complex.Divide complex.One i))
        // (1 + 2i)/(1 − 2i) = (−3 + 4i)/5.
        let z = Radical.create -1I Rational.One (q "2")
        Assert.AreEqual("(-3+4i)/5", complex.Format (complex.Divide z (Radical.conjugate z)))
        Assert.AreEqual(0.0, complex.Score complex.Zero)
        Assert.AreEqual(1.0, complex.Score z)

    [<TestMethod>]
    member _.OrderD11() =
        let real d a b = Eigen.RadicalValue (Radical.create (BigInteger(d: int)) (q a) (q b))
        let rational a = Eigen.RationalValue (q a)
        let expected =
            [ real 5 "7/2" "1/2"; real 3 "2" "1"; real 6 "0" "1"; real 2 "1" "1"; rational "12/5"; rational "99/70"
              real 2 "0" "1"; rational "0"; real 2 "0" "-1"
              real -1 "2" "1"; real -1 "2" "-1"; real -1 "1" "2"; real -1 "1" "-2"; real -1 "1" "1"; real -1 "1" "-1"
              real -3 "1/2" "1/2"; real -3 "1/2" "-1/2"; real -1 "0" "1"; real -1 "0" "-1" ]
        let shuffled = expected |> List.sortBy (fun v -> (Eigen.valueText v).GetHashCode() ^^^ 0x5bd1e995)
        let sorted = shuffled |> List.sortWith Eigen.compareValues
        CollectionAssert.AreEqual(expected |> List.map Eigen.valueText |> Array.ofList, sorted |> List.map Eigen.valueText |> Array.ofList)
        // Approximations: real from large to small, then complex by real part, |imaginary part|, positive first.
        let approximate = [ Complex(1.0, 0.0); Complex(-2.0, 0.0); Complex(0.5, 1.0); Complex(0.5, -1.0); Complex(0.5, 2.0); Complex(3.0, -1.0) ]
        let order = approximate |> List.sortWith Eigen.compareApproximations
        CollectionAssert.AreEqual(
            [| Complex(1.0, 0.0); Complex(-2.0, 0.0); Complex(3.0, -1.0); Complex(0.5, 2.0); Complex(0.5, 1.0); Complex(0.5, -1.0) |],
            Array.ofList order)

    [<TestMethod>]
    member _.SquareFreeDecompositionPastTheLimit() =
        // Hilbert 4 twice: not square-free, so Yun's GCD runs; at 64 bits it cannot (risk R2).
        let h4 = "1,1/2,1/3,1/4\n1/2,1/3,1/4,1/5\n1/3,1/4,1/5,1/6\n1/4,1/5,1/6,1/7"
        let error = Assert.ThrowsExactly<ArgumentException>(fun () ->
            Eigen.spectrumWith 64L Eigen.floatEigenvalues CancellationToken.None (blockDiagonal [ h4; h4 ]) |> ignore)
        Assert.AreEqual("The characteristic polynomial could not be split into square-free factors within 16,384 bits.", error.Message)

    [<TestMethod>]
    member _.LargerMatricesAndCancellation() =
        for text in [ "hilbert"; "integer" ] do
            let n = 32
            let random = Random(32)
            let a =
                if text = "hilbert" then Array2D.init n n (fun i j -> Rational.Create(1I, BigInteger(i + j + 1)))
                else Array2D.init n n (fun _ _ -> Rational.Create(BigInteger(random.Next(-9, 10)), 1I))
            let s = Eigen.spectrum CancellationToken.None a
            let degree = (s.Values |> Array.sumBy snd) + (s.Unresolved |> Array.sumBy (fun u -> u.Multiplicity * (u.Factor.Length - 1)))
            Assert.AreEqual(n, degree, text)
        use source = new CancellationTokenSource()
        source.Cancel()
        Assert.Throws<OperationCanceledException>(fun () ->
            Eigen.spectrum source.Token (rational (parse "1,1\n1,0")) |> ignore) |> ignore
