namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// quadratic-form (v0.7.0 stage 2) and the operations that only have an exact mode.
[<TestClass>]
type QuadraticTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let calculate mode steps (text: string) =
        MatrixEngine.Calculate(CalculationRequest(Operation = "quadratic-form", Mode = mode, A = parse text, ShowSteps = steps))
    let exact = calculate ArithmeticMode.Exact false
    let floating = calculate ArithmeticMode.Float false
    let cells name (result: CalculationResult) = (result.Outputs |> Array.find (fun o -> o.Name = name)).Cells
    let column name result = cells name result |> Array.map Array.head |> String.concat " "
    let row name result = (cells name result)[0] |> String.concat " "

    /// PᵀSP = diag(D) from the outputs, with S = (A + Aᵀ)/2.
    let verify (text: string) (result: CalculationResult) =
        let rational = Array2D.map Rational.Parse
        let a = array2D (parse text) |> rational
        let p = array2D (cells "P" result) |> rational
        let d = cells "D" result |> Array.map (fun r -> Rational.Parse r[0])
        let n = a.GetLength 0
        let half = Rational.Create(BigInteger.One, 2I)
        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do
                let mutable sum = Rational.Zero
                for k in 0 .. n - 1 do
                    for l in 0 .. n - 1 do
                        let s = Rational.Multiply(half, Rational.Add(a[k,l], a[l,k]))
                        sum <- Rational.Add(sum, Rational.Multiply(p[k,i], Rational.Multiply(s, p[l,j])))
                Assert.AreEqual((if i = j then string d[i] else "0"), string sum, $"{text} [{i},{j}]")

    [<TestMethod>]
    member _.EveryStatus() =
        for text, status, inertia, signature, minors in
            [ "2 1 0;1 2 1;0 1 2", "positive-definite", "3 0 0", "3", "2 3 4"
              "1 1;1 1", "positive-semidefinite", "1 0 1", "1", "1 0"
              "-2 1;1 -2", "negative-definite", "0 2 0", "-2", "-2 3"
              "-1 1;1 -1", "negative-semidefinite", "0 1 1", "-1", "-1 0"
              "1 2;2 1", "indefinite", "1 1 0", "0", "1 -3"
              "0 0;0 0", "zero", "0 0 2", "0", "0 0"
              "5", "positive-definite", "1 0 0", "1", "5"
              "-3", "negative-definite", "0 1 0", "-1", "-3"
              "0", "zero", "0 0 1", "0", "0"
              // Every leading minor is ≥ 0, but the form is not semidefinite: q(0, 1) = −1.
              "0 0;0 -1", "negative-semidefinite", "0 1 1", "-1", "0 0" ] do
            let result = exact text
            Assert.AreEqual(status, result.Status, text)
            Assert.AreEqual(inertia, row "inertia" result, text)
            Assert.AreEqual(signature, row "signature" result, text)
            Assert.AreEqual(minors, column "Δ" result, text)
            Assert.IsEmpty(result.Warnings, text)
            verify text result
            let approximate = floating text
            Assert.AreEqual(status, approximate.Status, text)
            Assert.AreEqual(inertia, row "inertia" approximate, text)
            Assert.AreEqual(signature, row "signature" approximate, text)
            Assert.AreEqual("inertia signature λ", approximate.Outputs |> Array.map _.Name |> String.concat " ")
            Assert.IsEmpty(approximate.Warnings, text)

    [<TestMethod>]
    member _.SwapAndAdd() =
        // A zero pivot with a later diagonal entry: swapped. Δ after the swap is not a product of D.
        let swap = "0 1 0;1 2 1;0 1 1"
        let result = calculate ArithmeticMode.Exact true swap
        verify swap result
        Assert.AreEqual("0 -1 -1", column "Δ" result)
        Assert.AreEqual("2 1 0", row "inertia" result)
        Assert.AreEqual("minors swap eliminate eliminate eliminate standard-form", result.Steps |> Array.map _.Reading |> String.concat " ")
        // A zero diagonal: column 2 added to column 1 (q = 2x₁x₂ + 2x₁x₃ + 2x₂x₃).
        let add = "0 1 1;1 0 1;1 1 0"
        let result = calculate ArithmeticMode.Exact true add
        verify add result
        Assert.AreEqual("2 -1/2 -2", column "D" result)
        Assert.AreEqual("0 -1 2", column "Δ" result)
        Assert.AreEqual("indefinite", result.Status)
        Assert.AreEqual("minors add eliminate eliminate standard-form", result.Steps |> Array.map _.Reading |> String.concat " ")
        Assert.AreEqual("R1 ← R1 + R2, C1 ← C1 + C2", result.Steps[1].Description)

    /// The cases of the feasibility prototype (artifacts/v0.7.0-feasibility/bench/proto.fsx inertia), rebuilt from its
    /// seed, with the inertias all three of its methods gave when it was run again for this stage.
    [<TestMethod>]
    member _.PrototypeInertias() =
        let rng = Random 7
        let symmetric n f =
            let m = Array2D.zeroCreate<BigInteger> n n
            for i in 0 .. n - 1 do
                for j in i .. n - 1 do
                    let v = f i j
                    m[i,j] <- v
                    m[j,i] <- v
            m
        let gram rows n =
            let b = Array2D.init rows n (fun _ _ -> BigInteger(rng.Next(-9, 10)))
            Array2D.init n n (fun i j -> Seq.sum (seq { for k in 0 .. rows - 1 -> b[k,i] * b[k,j] }))
        let expected =
            [ 16, [ "7 9 0"; "16 0 0"; "16 0 0"; "8 0 8"; "8 8 0" ]
              32, [ "14 18 0"; "32 0 0"; "32 0 0"; "16 0 16"; "16 16 0" ]
              64, [ "32 32 0"; "64 0 0"; "64 0 0"; "32 0 32"; "33 31 0" ] ]
        for n, inertias in expected do
            let random = symmetric n (fun _ _ -> BigInteger(rng.Next(-9, 10)))
            let definite = gram n n
            let lcm = [ 1 .. 2 * n - 1 ] |> List.fold (fun l k -> l * BigInteger k / BigInteger.GreatestCommonDivisor(l, BigInteger k)) BigInteger.One
            let hilbert = symmetric n (fun i j -> lcm / BigInteger(i + j + 1))
            let semidefinite = gram (n / 2) n
            let zeroDiagonal = symmetric n (fun i j -> if i = j then BigInteger.Zero else BigInteger(rng.Next(-3, 4)))
            for m, inertia in List.zip [ random; definite; hilbert; semidefinite; zeroDiagonal ] inertias do
                // The calculation itself checks PᵀAP = D, and for n ≤ 32 the inertia against p(λ).
                let a = Array.init n (fun i -> Array.init n (fun j -> string m[i,j]))
                let result = MatrixEngine.Calculate(CalculationRequest(Operation = "quadratic-form", Mode = ArithmeticMode.Exact, A = a))
                Assert.AreEqual(inertia, row "inertia" result, $"{n}")
                // The last leading minor is det(A), however it was found.
                let det = MatrixEngine.Calculate(CalculationRequest(Operation = "determinant", Mode = ArithmeticMode.Exact, A = a))
                let minors = cells "Δ" result
                Assert.AreEqual(det.Outputs[0].Cells[0][0], minors[n - 1][0], $"{n}")

    [<TestMethod>]
    member _.NonSymmetricInputs() =
        let warning = "A is not symmetric; the quadratic form uses (A + Aᵀ)/2."
        // q = x₁² + 2x₁x₂ + x₂², as for [[1, 1], [1, 1]].
        for result in [ exact "1 2;0 1"; floating "1 2;0 1" ] do
            Assert.AreEqual("positive-semidefinite", result.Status)
            Assert.AreSequenceEqual([| warning |], result.Warnings)
        verify "1 2;0 1" (exact "1 2;0 1")
        // Rounding alone is no warning in floating point (0.1 + 0.2 against 0.3).
        Assert.IsEmpty((floating "1 0.30000000000000004;0.3 1").Warnings)
        for mode in [ ArithmeticMode.Exact; ArithmeticMode.Float ] do
            let error = Assert.ThrowsExactly<ArgumentException>(fun () -> calculate mode false "1 2 3;4 5 6" |> ignore)
            Assert.AreEqual("A square matrix is required.", error.Message)

    [<TestMethod>]
    member _.FloatingPointTolerance() =
        let near = "Some eigenvalues are close to the tolerance; whether they count as zero, and so the result, depends on it."
        // Within a factor of 100 of 1e-12 · max|λ|, on either side; not beyond.
        for value, status, warned in [ "1e-11", "positive-definite", true; "1e-13", "positive-semidefinite", true
                                       "1e-9", "positive-definite", false; "1e-15", "positive-semidefinite", false ] do
            let result = floating $"1 0;0 {value}"
            Assert.AreEqual(status, result.Status, value)
            Assert.AreEqual(warned, Array.contains near result.Warnings, value)
        // The threshold is relative: a tiny matrix is not zero, and a huge one does not overflow.
        Assert.AreEqual("positive-definite", (floating "1e-200 0;0 2e-200").Status)
        let huge = floating "1e308 0;0 -1e308"
        Assert.AreEqual("indefinite", huge.Status)
        Assert.AreEqual("1E+308 -1E+308", column "λ" huge)
        // No steps, as floating-point eigen.
        Assert.IsEmpty((calculate ArithmeticMode.Float true "2 1;1 2").Steps)

    [<TestMethod>]
    member _.StepsAndText() =
        let result = calculate ArithmeticMode.Exact true "2 1 0;1 2 1;0 1 2"
        Assert.AreSequenceEqual(
            [| "Leading principal minors: Δ1 = 2, Δ2 = 3, Δ3 = 4; all positive, so positive definite (Sylvester)"
               "R2 ← R2 − (1/2) × R1, C2 ← C2 − (1/2) × C1"
               "R3 ← R3 − (2/3) × R2, C3 ← C3 − (2/3) × C2"
               "With P of the result, x = Py: PᵀAP = D, q = 2y_1^2 + (3/2)y_2^2 + (4/3)y_3^2; y_1 = x_1 + (1/2)x_2, y_2 = x_2 + (2/3)x_3, y_3 = x_3; normal form z_1^2 + z_2^2 + z_3^2" |],
            result.Steps |> Array.map _.Description)
        Assert.AreEqual("2 0 0;0 3/2 0;0 0 4/3", result.Steps[2].Snapshot.Cells |> Array.map (String.concat " ") |> String.concat ";")
        // Neither A, the input, nor P, an output, is repeated; S = (A + Aᵀ)/2 is shown.
        Assert.AreSequenceEqual([| false; true; true; false |], result.Steps |> Array.map MatrixFiles.ShowsSnapshot)
        Assert.IsTrue(MatrixFiles.ShowsSnapshot((calculate ArithmeticMode.Exact true "1 2;0 1").Steps[0]))
        let text = MatrixFiles.FormatReport(result, "txt")
        StringAssert.Contains(text, "q = 2y_1^2 + (3/2)y_2^2 + (4/3)y_3^2, x = Py")
        StringAssert.Contains(MatrixFiles.FormatReport(exact "1/3 0;0 -1", "txt", true), "q = 0.(3)y_1^2 - y_2^2, x = Py")
        StringAssert.Contains(MatrixFiles.FormatReport(exact "0", "txt"), "q = 0, x = Py")
        Assert.AreEqual("2y₁² − (3/2)y₁₀²", ExactFormat.StandardForm([| "2"; "0"; "0"; "0"; "0"; "0"; "0"; "0"; "0"; "-3/2" |], true))
        // 16 × 16 is the largest with steps, all of them within the limit; 17 × 17 says so.
        let full n = Array.init n (fun i -> Array.init n (fun j -> string (if i = j then 0 else 1 + (i * j) % 5))) |> Array.map (String.concat " ") |> String.concat ";"
        let largest = calculate ArithmeticMode.Exact true (full 16)
        Assert.IsEmpty largest.Warnings
        Assert.AreEqual("standard-form", (Array.last largest.Steps).Reading)
        let beyond = calculate ArithmeticMode.Exact true (full 17)
        Assert.IsEmpty beyond.Steps
        Assert.AreSequenceEqual([| "Step limit reached (256 cells per snapshot, 150 snapshots)." |], beyond.Warnings)

    [<TestMethod>]
    member _.Latex() =
        let a = "0 2 2;0 0 2;0 0 0"   // S has a zero diagonal and ones elsewhere
        let request = CalculationRequest(Operation = "quadratic-form", Mode = ArithmeticMode.Exact, A = parse a, ShowSteps = true)
        let result = MatrixEngine.Calculate request
        let report = LatexFormat.Report(request, result, LatexOptions(), CancellationToken.None)
        for expected in
            [ @"\(S = (A + A^{\mathsf{T}})/2\), leading principal minors \(\Delta_1 = 0,\) \(\Delta_2 = -1,\) \(\Delta_3 = 2\); neither positive nor negative definite, the congruence decides"
              @"\(R_1 \leftarrow R_1 + R_2\), \(C_1 \leftarrow C_1 + C_2\)"
              @"\(R_2 \leftarrow R_2 - \frac{1}{2}R_1\), \(C_2 \leftarrow C_2 - \frac{1}{2}C_1\)"
              @"With \(P\) of the result, \(x = Py\): \(P^{\mathsf{T}} S P = D\), \(q = 2y_1^{2}\) \({} - \frac{1}{2}y_2^{2}\) \({} - 2y_3^{2}\) with \(y_1 = \frac{1}{2}x_1\) \({} + \frac{1}{2}x_2\) \({} + x_3\), \(y_2 = -x_1\) \({} + x_2\), \(y_3 = x_3\); normal form \(z_1^{2}\) \({} - z_2^{2}\) \({} - z_3^{2}\)"
              "P = \\begin{bmatrix}"
              "(n_+, n_-, n_0) = (1, 2, 0)"
              "n_+ - n_- = -1"
              "\\Delta = \\begin{bmatrix}"
              @"\item A is not symmetric; the quadratic form uses $(A + A^{\mathsf{T}})/2$." ] do
            StringAssert.Contains(report, expected)
        Assert.IsTrue(report |> Seq.forall Char.IsAscii)
        // A swap, the other form of Step (math mode), and floating point with its λ.
        let swap = calculate ArithmeticMode.Exact true "0 0;0 1"
        Assert.AreEqual(@"R_1 \leftrightarrow R_2\text{, } C_1 \leftrightarrow C_2",LatexFormat.Step(swap.Steps[1], false))
        for step in result.Steps do Assert.IsTrue(LatexFormat.Step(step, false) |> Seq.forall Char.IsAscii)
        let document = LatexFormat.Document(floating "2 1;1 2", "quadratic-form", ArithmeticMode.Float, LatexOptions())
        StringAssert.Contains(document, "\\lambda = \\begin{bmatrix}")
        // The whitelist holds: a damaged step never reaches the output.
        let damaged = CalculationStep("", result.Steps[0].Snapshot, StepKind.Congruence, 1, 0, 2, "\\input{x}", 0, { StepDetail.Empty with Reading = "eliminate" })
        Assert.ThrowsExactly<ArgumentException>(fun () -> LatexFormat.Step(damaged, false) |> ignore) |> ignore

    [<TestMethod>]
    member _.ModesOfTheOperations() =
        // Only min-poly, jordan, power-formula, ldlt (v0.8.0) and substitute (v0.9.0) need exact mode; unknown names
        // support nothing.
        let exactOnly = [ "min-poly"; "jordan"; "power-formula"; "ldlt"; "substitute" ]
        for operation in MatrixEngine.Operations do
            Assert.AreEqual(not (List.contains operation exactOnly), MatrixEngine.SupportsFloat operation, operation)
        Assert.IsFalse(MatrixEngine.SupportsFloat "no-such-operation")
        for operation in "quadratic-form" :: "matrix-exp" :: exactOnly do
            Assert.IsTrue(MatrixEngine.SupportsExact operation, operation)
            Assert.IsFalse(MatrixEngine.RequiresB operation, operation)
        // Their places on the app's pages (decision D11; v0.8.0 D14: ldlt after cholesky, orth-diag after eigen).
        CollectionAssert.AreEqual([| "lu"; "qr"; "cholesky"; "ldlt"; "quadratic-form"; "svd"; "eigen"; "orth-diag"; "char-poly"; "min-poly"; "jordan"; "power-formula" |],
                                  MatrixEngine.DecompositionOperations)
        let basic = MatrixEngine.BasicOperations
        Assert.AreEqual("matrix-exp", basic[Array.findIndex ((=) "power") basic + 1])
