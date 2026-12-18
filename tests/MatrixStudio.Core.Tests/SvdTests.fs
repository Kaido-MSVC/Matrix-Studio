namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// Exact SVD (v0.8.0 stage 5).
[<TestClass>]
type SvdTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let exact a steps =
        MatrixEngine.Calculate(CalculationRequest(Operation = "svd", Mode = ArithmeticMode.Exact, A = parse a, ShowSteps = steps))
    let floating a = MatrixEngine.Calculate(CalculationRequest(Operation = "svd", A = parse a))
    let output name (result: CalculationResult) = result.Outputs |> Array.find (fun o -> o.Name = name)
    let rows name result = (output name result).Cells |> Array.map (String.concat " ") |> String.concat ";"
    let names (result: CalculationResult) = result.Outputs |> Array.map (fun o -> o.Name) |> String.concat " "
    let fails a = (Assert.Throws<ArgumentException>(fun () -> exact a false |> ignore)).Message

    /// A cell as Core writes it, as a double: a fraction, "c√m/q" or a + b√d.
    let rec value (cell: string) : float =
        let cell = cell.Trim()
        let mutable plain = 0.0
        if Double.TryParse(cell, Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture, &plain) then plain
        elif cell.StartsWith '(' then
            let close = cell.LastIndexOf ')'
            let inner = value (cell.Substring(1, close - 1))
            if close = cell.Length - 1 then inner else inner / float (cell.Substring(close + 2))
        else
            match [ 1 .. cell.Length - 1 ] |> List.tryFind (fun i -> cell[i] = '+' || cell[i] = '-') with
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

    /// UᵀU = I, VVᵀ = I and UΣVᵀ = A numerically (the exact checks run inside every calculation); the σ.
    let decomposes (a: string) (result: CalculationResult) =
        let u, s, vt, x = numbers (output "U" result).Cells, numbers (output "Σ" result).Cells, numbers (output "Vᵀ" result).Cells, numbers (parse a)
        let m, n = x.Length, x[0].Length
        Assert.AreEqual(m, u.Length)
        Assert.AreEqual(n, vt.Length)
        Assert.AreEqual(n, s[0].Length)
        let identity (q: float[][]) transposeFirst =
            for i in 0 .. q.Length - 1 do
                for j in 0 .. q.Length - 1 do
                    let dot = Seq.sum (seq { for t in 0 .. q.Length - 1 -> if transposeFirst then q[t][i] * q[t][j] else q[i][t] * q[j][t] })
                    Assert.AreEqual((if i = j then 1.0 else 0.0), dot, 1e-9)
        identity u true
        identity vt false
        for i in 0 .. m - 1 do
            for j in 0 .. n - 1 do
                let product = Seq.sum (seq { for p in 0 .. m - 1 do for q in 0 .. n - 1 -> u[i][p] * s[p][q] * vt[q][j] })
                Assert.AreEqual(x[i][j], product, 1e-9, $"{a} [{i},{j}]")
        Array.init (min m n) (fun i -> s[i][i])

    [<TestMethod>]
    member _.Textbook() =
        // 3 × 2: σ² = 3, 1.
        let tall = "1 1;0 1;1 0"
        let result = exact tall false
        Assert.AreEqual("U Σ Vᵀ", names result)
        Assert.AreEqual("√6/3 0 -√3/3;√6/6 √2/2 √3/3;√6/6 -√2/2 √3/3", rows "U" result)
        Assert.AreEqual("√3 0;0 1;0 0", rows "Σ" result)
        Assert.AreEqual("√2/2 √2/2;-√2/2 √2/2", rows "Vᵀ" result)
        Assert.IsEmpty(result.Warnings)
        Assert.IsFalse((output "U" result).CanReuse)
        decomposes tall result |> ignore
        // σ with a root: σ² = 45, 5.
        let square = exact "3 0;4 5" false
        Assert.AreEqual("3√5 0;0 √5", rows "Σ" square)
        decomposes "3 0;4 5" square |> ignore
        // Rational throughout: reusable.
        let diagonal = exact "0 2;3 0" false
        Assert.AreEqual("3 0;0 2", rows "Σ" diagonal)
        Assert.IsTrue((output "U" diagonal).CanReuse && (output "Σ" diagonal).CanReuse && (output "Vᵀ" diagonal).CanReuse)
        decomposes "0 2;3 0" diagonal |> ignore

    [<TestMethod>]
    member _.RankDeficientAndWide() =
        // Rank 1, m = 3: u₁ = Av₁/σ₁, then two columns of U from N(Aᵀ).
        let rank1 = "1 2;2 4;3 6"
        let result = exact rank1 true
        Assert.AreEqual("√70 0;0 0;0 0", rows "Σ" result)
        decomposes rank1 result |> ignore
        let readings = result.Steps |> Array.filter (fun s -> s.Kind = StepKind.SingularValue) |> Array.map (fun s -> s.Reading) |> String.concat " "
        Assert.AreEqual("gram characteristic space space V sigma U left-null complete Sigma", readings)
        let u = result.Steps |> Array.find (fun s -> s.Reading = "U")
        Assert.AreEqual("uₖ = Avₖ/σₖ, k = 1", u.Description)
        // m < n: Σ is 2 × 3, V from all of AᵀA (λ = 0 too).
        let wide = "1 0 1;0 1 1"
        let result = exact wide false
        Assert.AreEqual("√3 0 0;0 1 0", rows "Σ" result)
        decomposes wide result |> ignore
        // σ² = 4, 1, 1 (AᵀA = [[2,1,1],[1,2,1],[1,1,2]]): Gram–Schmidt inside the eigenspace of AᵀA.
        let repeated = "1 1 0;0 1 1;1 0 1"
        let result = exact repeated true
        Assert.IsTrue(result.Steps |> Array.exists (fun s -> s.Kind = StepKind.OrthogonalDiagonal && s.Reading = "vector"))
        decomposes repeated result |> ignore
        // The zero matrix: Σ = 0, U and V the identity.
        let zero = exact "0 0 0;0 0 0" false
        Assert.AreEqual("1 0;0 1", rows "U" zero)
        Assert.AreEqual("0 0 0;0 0 0", rows "Σ" zero)
        Assert.AreEqual("1 0 0;0 1 0;0 0 1", rows "Vᵀ" zero)
        // A single row and a single column.
        decomposes "3 4" (exact "3 4" false) |> ignore
        decomposes "1;2;2" (exact "1;2;2" false) |> ignore

    [<TestMethod>]
    member _.SquaresOnly() =
        // σ² = (3 ± √5)/2: σ² and the warning, no U, Σ, Vᵀ.
        let quadratic = exact "1 1;0 1" true
        Assert.AreEqual("σ²", names quadratic)
        Assert.AreEqual("(3+√5)/2;(3-√5)/2", rows "σ²" quadratic)
        Assert.AreEqual(ExactSvd.notRational, String.concat "|" quadratic.Warnings)
        Assert.IsLessThanOrEqualTo(200, ExactSvd.notRational.Length)
        Assert.AreEqual("sigma2", quadratic.Steps[quadratic.Steps.Length - 1].Reading)
        // Rational and quadratic, from the largest.
        let mixed = exact "1 1 0;0 1 0;0 0 2" false
        Assert.AreEqual("4;(3+√5)/2;(3-√5)/2", rows "σ²" mixed)
        // m < n: the n − m extra zeros of AᵀA are not singular values.
        Assert.AreEqual("(3+√5)/2;(3-√5)/2", rows "σ²" (exact "1 1 0;0 1 0" false))
        Assert.AreEqual("(3+√5)/2;(3-√5)/2;0", rows "σ²" (exact "1 1 0;0 1 0;0 0 0" false))
        // An irreducible cubic: approximations only, one warning, the step on its rational roots.
        let cubic = exact "1 1 0;0 1 1;1 0 0" true
        Assert.AreEqual("σ²≈", names cubic)
        Assert.AreEqual(3, (output "σ²≈" cubic).Cells.Length)
        Assert.AreEqual(ExactSvd.notRational, String.concat "|" cubic.Warnings)
        Assert.IsTrue(cubic.Steps |> Array.exists (fun s -> s.Reading = "unsplit"))
        // The warning in LaTeX: its formulas registered.
        let request = CalculationRequest(Operation = "svd", Mode = ArithmeticMode.Exact, A = parse "1 1;0 1")
        let report = LatexFormat.Report(request, quadratic, LatexOptions(), CancellationToken.None)
        StringAssert.Contains(report, @"Some $\sigma^{2}$ (the eigenvalues of $A^{\mathsf{T}} A$) are not rational, so U, $\Sigma$ and $V^{\mathsf{T}}$")

    [<TestMethod>]
    member _.Refusals() =
        let big rows columns = Array.init rows (fun i -> Array.init columns (fun j -> if i = j then "1" else "0")) |> Array.map (String.concat " ") |> String.concat ";"
        Assert.AreEqual("Exact SVD supports at most 32 rows and 32 columns.", fails (big 33 2))
        Assert.AreEqual("Exact SVD supports at most 32 rows and 32 columns.", fails (big 2 33))
        Assert.IsTrue(MatrixEngine.SupportsExact "svd" && MatrixEngine.SupportsFloat "svd")

    [<TestMethod>]
    member _.AgainstFloatingPoint() =
        for a in [ "1 1;0 1;1 0"; "3 0;4 5"; "1 2;2 4;3 6"; "1 0 1;0 1 1"; "2 0;0 -3" ] do
            let sigma = decomposes a (exact a false)
            let f = floating a
            let fs = numbers (output "Σ" f).Cells
            sigma |> Array.iteri (fun i s -> Assert.AreEqual(fs[i][i], s, 1e-9, a))

    [<TestMethod>]
    member _.SeededRandomMatrices() =
        let random = Random(20261218)
        let mutable full, squares = 0, 0
        for _ in 1 .. 80 do
            let m, n = random.Next(1, 5), random.Next(1, 5)
            let text = Array.init m (fun _ -> Array.init n (fun _ -> string (random.Next(-2, 3))) |> String.concat " ") |> String.concat ";"
            let result = exact text false
            if names result = "U Σ Vᵀ" then
                full <- full + 1
                decomposes text result |> ignore
            else
                squares <- squares + 1
                Assert.AreEqual(ExactSvd.notRational, result.Warnings[0])
        Console.WriteLine($"full: {full}, σ² only: {squares}")
        Assert.IsTrue(full > 0 && squares > 0)

    [<TestMethod>]
    member _.StepsAndLatex() =
        let request = CalculationRequest(Operation = "svd", Mode = ArithmeticMode.Exact, A = parse "1 2;2 4;3 6", ShowSteps = true)
        let result = MatrixEngine.Calculate request
        let report = LatexFormat.Report(request, result, LatexOptions(), CancellationToken.None)
        for label in [ @"A^{\mathsf{T}} A = \begin{bmatrix}"; @"V = \begin{bmatrix}"; @"U = \begin{bmatrix}"; @"\Sigma = \begin{bmatrix}"; @"\arraystretch" ] do
            StringAssert.Contains(report, label)
        let step reading = result.Steps |> Array.find (fun s -> s.Reading = reading)
        Assert.AreEqual(@"\sigma_{k} = \sqrt{\lambda_{k}}\text{: } \sigma_{1} = \sqrt{70}, \sigma_{2} = 0", LatexFormat.Step(step "sigma", false))
        Assert.AreEqual("U: columns 2 to 3 from N(Aᵀ), Gram–Schmidt, normalized; ‖w2‖² = 5, ‖w3‖² = 14/5", (step "complete").Description)
        // Past 16 × 16: no steps, the limit warning.
        let big = Array.init 17 (fun i -> Array.init 2 (fun j -> if i = j then "1" else "0")) |> Array.map (String.concat " ") |> String.concat ";"
        let large = exact big true
        Assert.IsEmpty(large.Steps)
        Assert.IsTrue(Array.contains "Step limit reached (256 cells per snapshot, 150 snapshots)." large.Warnings)

    [<TestMethod>]
    member _.LargestSize() =
        // 32 × 32 within 10 s (measured alone): A = H₁ diag(σ) H₂, H rational Householder matrices, σ repeated, so
        // AᵀA = H₂ diag(σ²) H₂ has repeated eigenvalues and Gram–Schmidt runs.
        let n = 32
        let householder (offset: int) =
            let w = Array.init n (fun i -> Rational.Create(BigInteger((i + offset) % 5 + 1), BigInteger.One))
            let ww = w |> Array.fold (fun s x -> Rational.Add(s, Rational.Multiply(x, x))) Rational.Zero
            Array2D.init n n (fun i j ->
                let p = Rational.Divide(Rational.Multiply(Rational.Create(2I, BigInteger.One), Rational.Multiply(w[i], w[j])), ww)
                if i = j then Rational.Subtract(Rational.One, p) else Rational.Subtract(Rational.Zero, p))
        let h1, h2 = householder 0, householder 2
        let sigma = Array.init n (fun i -> Rational.Create(BigInteger(i % 3), BigInteger.One))
        let a = Array2D.init n n (fun i j ->
            let mutable s = Rational.Zero
            for k in 0 .. n - 1 do s <- Rational.Add(s, Rational.Multiply(Rational.Multiply(h1[i,k], sigma[k]), h2[k,j]))
            string s)
        let watch = Diagnostics.Stopwatch.StartNew()
        let result = MatrixEngine.Calculate(CalculationRequest(Operation = "svd", Mode = ArithmeticMode.Exact, A = Limits.jagged a))
        watch.Stop()
        Console.WriteLine($"svd 32: {watch.Elapsed.TotalSeconds:F2} s")
        Assert.AreEqual("U Σ Vᵀ", names result)
        Assert.AreEqual("2", (output "Σ" result).Cells[0][0])
        Assert.IsLessThan(40.0, watch.Elapsed.TotalSeconds)
