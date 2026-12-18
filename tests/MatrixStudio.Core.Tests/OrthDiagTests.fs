namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// Orthogonal diagonalization (v0.8.0 stage 4).
[<TestClass>]
type OrthDiagTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let exact a steps =
        MatrixEngine.Calculate(CalculationRequest(Operation = "orth-diag", Mode = ArithmeticMode.Exact, A = parse a, ShowSteps = steps))
    let floating a = MatrixEngine.Calculate(CalculationRequest(Operation = "orth-diag", A = parse a))
    let output name (result: CalculationResult) = result.Outputs |> Array.find (fun o -> o.Name = name)
    let rows name result = (output name result).Cells |> Array.map (String.concat " ") |> String.concat ";"
    let names (result: CalculationResult) = result.Outputs |> Array.map (fun o -> o.Name) |> String.concat " "
    let fails a = (Assert.Throws<ArgumentException>(fun () -> exact a false |> ignore)).Message

    /// A cell as Core writes it, as a double: a fraction, "c√m/q" or a + b√d ("2+√2", "(1-√5)/2", "3√2/10").
    let rec value (cell: string) : float =
        let cell = cell.Trim()
        let mutable plain = 0.0
        if Double.TryParse(cell, Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture, &plain) then plain
        elif cell.StartsWith '(' then
            let close = cell.LastIndexOf ')'
            let inner = value (cell.Substring(1, close - 1))
            if close = cell.Length - 1 then inner else inner / float (cell.Substring(close + 2))
        else
            // Split a + b√d at the sign between the two terms.
            let split = [ 1 .. cell.Length - 1 ] |> List.tryFind (fun i -> cell[i] = '+' || cell[i] = '-')
            match split with
            | Some i -> value (cell.Substring(0, i)) + (if cell[i] = '-' then -1.0 else 1.0) * value (cell.Substring(i + 1))
            | None ->
                match cell.IndexOf '√' with
                | -1 -> Radical.toDouble (Rational.Parse cell)
                | at ->
                    let sign = if cell.StartsWith '-' then -1.0 else 1.0
                    let start = if sign < 0.0 then 1 else 0
                    let coefficient = cell.Substring(start, at - start)
                    let rest = cell.Substring(at + 1).Split('/')
                    let c = if coefficient = "" then 1.0 else float coefficient
                    let q = if rest.Length = 2 then float rest[1] else 1.0
                    sign * c * sqrt (float rest[0]) / q
    let numbers (cells: string array array) = cells |> Array.map (Array.map value)

    /// QᵀQ = I and QDQᵀ = A numerically (the exact checks run inside every calculation).
    let orthonormal (a: string) (result: CalculationResult) =
        let q, d, x = numbers (output "Q" result).Cells, numbers (output "D" result).Cells, numbers (parse a)
        let n = q.Length
        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do
                Assert.AreEqual((if i = j then 1.0 else 0.0), Seq.sum (seq { for t in 0 .. n - 1 -> q[t][i] * q[t][j] }), 1e-9)
                Assert.AreEqual(x[i][j], Seq.sum (seq { for t in 0 .. n - 1 -> q[i][t] * d[t][t] * q[j][t] }), 1e-9)

    [<TestMethod>]
    member _.TextbookAndRepeated() =
        // Rational eigenvalues 8, 6, 3: each column √m times a rational vector.
        let a = "6 -2 -1;-2 6 -1;-1 -1 5"
        let result = exact a false
        Assert.AreEqual("Q D", names result)
        Assert.AreEqual("-√2/2 -√6/6 √3/3;√2/2 -√6/6 √3/3;0 √6/3 √3/3", rows "Q" result)
        Assert.AreEqual("8 0 0;0 6 0;0 0 3", rows "D" result)
        Assert.IsFalse((output "Q" result).CanReuse)
        Assert.IsTrue((output "D" result).CanReuse)
        Assert.IsEmpty(result.Warnings)
        orthonormal a result
        // λ = 1 twice: Gram–Schmidt inside E2.
        let repeated = exact "2 1 1;1 2 1;1 1 2" true
        Assert.AreEqual("√3/3 -√2/2 -√6/6;√3/3 √2/2 -√6/6;√3/3 0 √6/3", rows "Q" repeated)
        let vector = repeated.Steps |> Array.find (fun s -> s.Kind = StepKind.OrthogonalDiagonal && s.Reading = "vector")
        Assert.AreEqual("E2: v3 = b3 − (1/2)v2", vector.Description)
        Assert.AreEqual(@"E_{\lambda_{2}}\text{: } \mathbf{v}_{3} = \mathbf{b}_{3} - \frac{1}{2}\mathbf{v}_{2}", LatexFormat.Step(vector, false))
        orthonormal "2 1 1;1 2 1;1 1 2" repeated
        // 4 × 4: λ = 5 once and 1 three times.
        let four = "2 1 1 1;1 2 1 1;1 1 2 1;1 1 1 2"
        let result = exact four false
        Assert.AreEqual("5 0 0 0;0 1 0 0;0 0 1 0;0 0 0 1", rows "D" result)
        orthonormal four result
        // A rational Q is reusable.
        let rational = exact "7 0;0 7" false
        Assert.AreEqual("1 0;0 1", rows "Q" rational)
        Assert.IsTrue((output "Q" rational).CanReuse)

    [<TestMethod>]
    member _.QuadraticEigenvalues() =
        // The acceptance case: the full Q, eigenvector (1, √2, 1)/2.
        let a = "2 1 0;1 2 1;0 1 2"
        let result = exact a true
        Assert.AreEqual("1/2 -√2/2 1/2;√2/2 0 -√2/2;1/2 √2/2 1/2", rows "Q" result)
        Assert.AreEqual("2+√2 0 0;0 2 0;0 0 2-√2", rows "D" result)
        orthonormal a result
        let axes = result.Steps |> Array.find (fun s -> s.Reading = "axes")
        Assert.AreEqual("With x = Qy: q = xᵀAx = (2+√2)y1² + 2y2² + (2-√2)y3²", axes.Description)
        Assert.AreEqual(@"\text{With } x = Qy\text{: } q = x^{\mathsf{T}} A x = \left(2 + \sqrt{2}\right) y_1^{2} + 2y_2^{2} + \left(2 - \sqrt{2}\right) y_3^{2}",
                        LatexFormat.Step(axes, false))
        // A repeated eigenvalue 2 ± √2 (6 × 6, two mixed copies): Gram–Schmidt in ℚ(√2).
        let mixed = "2 3/5 0 0 -4/5 0;3/5 2 1 4/5 0 0;0 1 2 0 0 0;0 4/5 0 2 3/5 0;-4/5 0 0 3/5 2 1;0 0 0 0 1 2"
        let result = exact mixed true
        Assert.AreEqual("Q D", names result)
        orthonormal mixed result
        let vectors = result.Steps |> Array.filter (fun s -> s.Reading = "vector")
        Assert.AreEqual("E1: v2 = b2 + (3/5)v1", vectors[0].Description)
        Assert.IsTrue(vectors[0].Snapshot.Cells |> Array.exists (fun row -> row[0].Contains '√'))

    [<TestMethod>]
    member _.Levels() =
        // Level 2: λ = (1 ± √5)/2, ‖v‖² = (5 ± √5)/2 has no square root in ℚ(√5): V, ‖v‖², D and a warning.
        let fibonacci = exact "1 1;1 0" true
        Assert.AreEqual("V ‖v‖² D", names fibonacci)
        Assert.AreEqual("(1+√5)/2 (1-√5)/2;1 1", rows "V" fibonacci)
        Assert.AreEqual("(5+√5)/2;(5-√5)/2", rows "‖v‖²" fibonacci)
        Assert.AreEqual("(1+√5)/2 0;0 (1-√5)/2", rows "D" fibonacci)
        Assert.AreEqual(OrthDiag.notNormalized, String.concat "|" fibonacci.Warnings)
        Assert.AreEqual("V", (fibonacci.Steps |> Array.find (fun s -> s.Kind = StepKind.OrthogonalDiagonal && s.Reading = "V")).Reading)
        Assert.IsFalse(fibonacci.Steps |> Array.exists (fun s -> s.Reading = "axes"))
        // Level 3: an irreducible cubic, no exact eigenvalue: λ≈ only.
        let cubic = exact "0 1 0;1 0 1;0 1 1" false
        Assert.AreEqual("λ≈", names cubic)
        // One warning: eigen's own on the approximations is merged into it.
        Assert.AreEqual(OrthDiag.noExactQ, String.concat "|" cubic.Warnings)
        Assert.IsLessThanOrEqualTo(200, OrthDiag.noExactQ.Length)
        // Steps: why the cubic has no exact roots (the rational root candidates), no eigenvector steps.
        let steps = (exact "0 1 0;1 0 1;0 1 1" true).Steps
        let unsplit = steps |> Array.find (fun s -> s.Reading = "unsplit")
        Assert.AreEqual("q1(λ) = λ^3-λ^2-2λ+1: no rational root; candidates ±p/q with p | 1 and q | 1: ±1; q1(1) = -1, q1(-1) = 1. "
                        + "Degree 3 without a rational root: irreducible, so its roots are neither rational nor a + b√d.", unsplit.Description)
        Assert.AreEqual(@"q_{1}(\lambda) = \lambda^{3} - \lambda^{2} - 2\lambda + 1\text{: no rational root; candidates } \pm p/q \text{ with } p \mid 1 \text{ and } q \mid 1\text{: } \pm 1\text{; } q_{1}(1) = -1, \ q_{1}(-1) = 1. \text{ Degree 3 without a rational root: irreducible, } \text{ so its roots are neither rational nor of the form } a + b\sqrt{d}",
                        LatexFormat.Step(unsplit, false))
        // Level 3 with an exact eigenvalue too: λ and alg for it.
        let mixed = exact "0 1 0 0;1 0 1 0;0 1 1 0;0 0 0 5" false
        Assert.AreEqual("λ alg λ≈", names mixed)
        Assert.AreEqual("5", rows "λ" mixed)
        // The eigenvalue 5 has an eigenspace, but level 3 gives eigenvalues only: no eigenspace steps either.
        let steps = (exact "0 1 0 0;1 0 1 0;0 1 1 0;0 0 0 5" true).Steps
        Assert.IsFalse(steps |> Array.exists (fun s -> s.Kind = StepKind.ReadBasis || s.Description.StartsWith "E1"))
        Assert.AreEqual("unsplit", steps[steps.Length - 1].Reading)
        // 8λ³ − 12λ² − 4λ + 3: p | 3 and q | 8.
        let fractional = (exact "0 1/2 0;1/2 0 1/2;0 1/2 3/2" true).Steps |> Array.find (fun s -> s.Reading = "unsplit")
        StringAssert.Contains(fractional.Description, "p | 3 and q | 8: ±1/8, ±1/4, ±3/8, ±1/2, ±3/4, ±1, ±3/2, ±3;")
        // Both warnings fit LaTeX as plain text.
        for warning in [ OrthDiag.notNormalized; OrthDiag.noExactQ ] do
            let request = CalculationRequest(Operation = "orth-diag", Mode = ArithmeticMode.Exact, A = parse "1 1;1 0")
            let report = LatexFormat.Report(request, CalculationResult([||], [||], "", Nullable(), [| warning |]), LatexOptions(), CancellationToken.None)
            StringAssert.Contains(report, @"\item " + warning)

    [<TestMethod>]
    member _.SquareRootsInTheField() =
        let root d a b =
            match OrthDiag.sqrtIn (Radical.create d (Rational.Parse a) (Rational.Parse b)) with
            | Some q -> Radical.format q
            | None -> "none"
        Assert.AreEqual("2", root 2I "4" "0")
        Assert.AreEqual("√2", root 2I "2" "0")
        Assert.AreEqual("none", root 2I "3" "0")
        Assert.AreEqual("1+√2", root 2I "3" "2")
        // The positive root: √(3 − 2√2) = √2 − 1.
        Assert.AreEqual("-1+√2", root 2I "3" "-2")
        Assert.AreEqual("1+√5", root 5I "6" "2")
        // (5 + √5)/2: s² − dt² = 5 is not a square, a nested radical.
        Assert.AreEqual("none", root 5I "5/2" "1/2")
        Assert.AreEqual("(1+√3)/2", root 3I "1" "1/2")

    [<TestMethod>]
    member _.Refusals() =
        Assert.AreEqual(OrthDiag.notSymmetric, fails "1 2;3 4")
        StringAssert.Contains(OrthDiag.notSymmetric, "eigen")
        Assert.AreEqual(OrthDiag.notSymmetric, (Assert.Throws<ArgumentException>(fun () -> floating "1 2;3 4" |> ignore)).Message)
        Assert.AreEqual("A square matrix is required.", fails "1 2")
        let big = Array.init 33 (fun i -> Array.init 33 (fun j -> if i = j then "1" else "0")) |> Array.map (String.concat " ") |> String.concat ";"
        Assert.AreEqual("Exact orthogonal diagonalization supports at most 32 rows and 32 columns.", fails big)
        Assert.IsTrue(MatrixEngine.SupportsExact "orth-diag" && MatrixEngine.SupportsFloat "orth-diag")
        let decompositions = MatrixEngine.DecompositionOperations
        Assert.AreEqual(Array.IndexOf(decompositions, "eigen") + 1, Array.IndexOf(decompositions, "orth-diag"))

    [<TestMethod>]
    member _.AgainstFloatingPoint() =
        // Distinct eigenvalues: each exact column equals the floating-point one up to its sign.
        for a in [ "6 -2 -1;-2 6 -1;-1 -1 5"; "2 1 0;1 2 1;0 1 2"; "4 1;1 4"; "1 2 0;2 1 0;0 0 3" ] do
            let e, f = exact a false, floating a
            Assert.IsNotNull(f.RelativeResidual)
            Assert.IsEmpty(f.Warnings)
            let eq, fq = numbers (output "Q" e).Cells, numbers (output "Q" f).Cells
            let ed, fd = numbers (output "D" e).Cells, numbers (output "D" f).Cells
            for j in 0 .. eq.Length - 1 do
                Assert.AreEqual(fd[j][j], ed[j][j], 1e-9, a)
                let sign = if Seq.sum (seq { for i in 0 .. eq.Length - 1 -> eq[i][j] * fq[i][j] }) < 0.0 then -1.0 else 1.0
                for i in 0 .. eq.Length - 1 do Assert.AreEqual(fq[i][j], sign * eq[i][j], 1e-9, $"{a} [{i},{j}]")
        // Floating point: largest first, each column's first clearly nonzero entry positive; entries below the sign
        // rule's threshold shown as 0 (−1.4E-17 before).
        let f = floating "2 1 0;1 2 1;0 1 2"
        Assert.StartsWith("3.41421356", (output "D" f).Cells[0][0])
        Assert.AreEqual("0", (output "Q" f).Cells[1][1])
        Assert.AreEqual("0", (output "Q" f).Display[1][1])
        for j in 0 .. 2 do
            Assert.IsGreaterThan(0.0, (numbers (output "Q" f).Cells |> Array.map (fun row -> row[j]) |> Array.find (fun x -> abs x > 1e-8)))

    [<TestMethod>]
    member _.SeededRandomMatrices() =
        // Small symmetric integer matrices: every level appears; level 1 results are orthonormal (also checked inside).
        let random = Random(20261218)
        let counts = Array.zeroCreate 3
        for _ in 1 .. 60 do
            let n = random.Next(2, 5)
            let a = Array2D.create n n "0"
            for i in 0 .. n - 1 do
                for j in i .. n - 1 do
                    let v = string (random.Next(-2, 3))
                    a[i,j] <- v
                    a[j,i] <- v
            let text = Limits.jagged a |> Array.map (String.concat " ") |> String.concat ";"
            let result = exact text false
            match names result with
            | "Q D" ->
                counts[0] <- counts[0] + 1
                orthonormal text result
            | "V ‖v‖² D" -> counts[1] <- counts[1] + 1
            | _ -> counts[2] <- counts[2] + 1
        Console.WriteLine($"levels: {counts[0]}, {counts[1]}, {counts[2]}")
        Assert.IsTrue(counts |> Array.forall (fun c -> c > 0), String.Join(", ", counts))

    [<TestMethod>]
    member _.StepsAndLatex() =
        let result = exact "2 1 1;1 2 1;1 1 2" true
        let tail = result.Steps |> Array.filter (fun s -> s.Kind = StepKind.OrthogonalDiagonal) |> Array.map (fun s -> s.Reading) |> String.concat " "
        Assert.AreEqual("P vector normalize D axes", tail)
        let request = CalculationRequest(Operation = "orth-diag", Mode = ArithmeticMode.Exact, A = parse "2 1 1;1 2 1;1 1 2", ShowSteps = true)
        let report = LatexFormat.Report(request, result, LatexOptions(), CancellationToken.None)
        StringAssert.Contains(report, @"\mathbf{v}_{3} = \begin{bmatrix}")
        StringAssert.Contains(report, @"Q = \begin{bmatrix}")
        StringAssert.Contains(report, @"\arraystretch")
        let level2 = exact "1 1;1 0" true
        let d = level2.Steps |> Array.find (fun s -> s.Kind = StepKind.OrthogonalDiagonal && s.Reading = "D")
        StringAssert.EndsWith(LatexFormat.Step(d, false), "AV = VD")
        // Past 256 cells: the eigen steps are cut as in exact eigen, and the orth-diag steps left out.
        let big = Array.init 17 (fun i -> Array.init 17 (fun j -> if i = j then "2" elif abs (i - j) = 1 then "1" else "0")) |> Array.map (String.concat " ") |> String.concat ";"
        let large = exact big true
        Assert.IsFalse(large.Steps |> Array.exists (fun s -> s.Kind = StepKind.OrthogonalDiagonal))
        Assert.IsTrue(Array.contains "Step limit reached (256 cells per snapshot, 150 snapshots)." large.Warnings)

    [<TestMethod>]
    member _.LargestSize() =
        // 32 × 32 within 10 s (measured alone; the bound under the parallel test processes only catches a hang):
        // A = H diag(…) H with H = I − 2wwᵀ/wᵀw rational orthogonal, eigenvalues repeated, so Gram–Schmidt runs.
        let n = 32
        let w = Array.init n (fun i -> Rational.Create(BigInteger(i % 5 + 1), BigInteger.One))
        let ww = w |> Array.fold (fun s x -> Rational.Add(s, Rational.Multiply(x, x))) Rational.Zero
        let h = Array2D.init n n (fun i j ->
            let p = Rational.Divide(Rational.Multiply(Rational.Create(2I, BigInteger.One), Rational.Multiply(w[i], w[j])), ww)
            if i = j then Rational.Subtract(Rational.One, p) else Rational.Subtract(Rational.Zero, p))
        let values = Array.init n (fun i -> Rational.Create(BigInteger(i % 4 - 1), BigInteger.One))
        let a = Array2D.init n n (fun i j ->
            let mutable s = Rational.Zero
            for k in 0 .. n - 1 do s <- Rational.Add(s, Rational.Multiply(Rational.Multiply(h[i,k], values[k]), h[j,k]))
            string s)
        let watch = Diagnostics.Stopwatch.StartNew()
        let result = MatrixEngine.Calculate(CalculationRequest(Operation = "orth-diag", Mode = ArithmeticMode.Exact, A = Limits.jagged a))
        watch.Stop()
        Console.WriteLine($"orth-diag 32: {watch.Elapsed.TotalSeconds:F2} s")
        Assert.AreEqual("Q D", names result)
        Assert.IsLessThan(40.0, watch.Elapsed.TotalSeconds)
