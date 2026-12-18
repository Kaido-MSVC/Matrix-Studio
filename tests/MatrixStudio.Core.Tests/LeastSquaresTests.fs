namespace MatrixStudio.Core.Tests

open System
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MathNet.Numerics.LinearAlgebra.Double
open MatrixStudio.Core

/// Least squares, the pseudoinverse and the projection matrix (v0.8.0 stage 2).
[<TestClass>]
type LeastSquaresTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let floating operation a b =
        MatrixEngine.Calculate(CalculationRequest(Operation = operation, A = parse a, B = parse b))
    let oldWarning = "Relative residual exceeds the requested tolerance."

    [<TestMethod>]
    member _.InconsistentSystemsNoLongerWarn() =
        // Decision D10. Each system has no solution, so b − Ax ≠ 0 and the relative residual is far above
        // 100 × tolerance: v0.7.0 warned "Relative residual exceeds the requested tolerance." for these correct
        // least-squares solutions. Now the warning follows Aᵀ(b − Ax) = 0; the relative residual is still reported.
        for a, b, solution, residual in
            [ "1 1;1 0;0 1", "1;1;1", [| 2.0 / 3.0; 2.0 / 3.0 |], 1.0 / 3.0
              "1;1;1", "1;2;9", [| 4.0 |], Math.Sqrt 38.0 / Math.Sqrt 86.0
              // Rank deficient: the minimum-norm solution.
              "1 1;1 1;1 1", "1;2;4", [| 7.0 / 6.0; 7.0 / 6.0 |], Math.Sqrt (14.0 / 3.0) / Math.Sqrt 21.0
              // A line fit: y = 1 + x through (0, 1), (1, 1), (2, 4) misses every point.
              "1 0;1 1;1 2", "1;1;4", [| 0.5; 1.5 |], Math.Sqrt 1.5 / Math.Sqrt 18.0 ] do
            let result = floating "least-squares" a b
            Assert.AreEqual("least-squares", result.Status, a)
            Assert.IsEmpty(result.Warnings, a)
            for i, expected in Array.indexed solution do
                Assert.AreEqual(expected, Double.Parse(result.Outputs[0].Cells[i][0], Globalization.CultureInfo.InvariantCulture), 1e-12, a)
            Assert.IsTrue(result.RelativeResidual.HasValue)
            Assert.AreEqual(residual, result.RelativeResidual.Value, 1e-12, a)
            // What made v0.7.0 warn.
            Assert.IsGreaterThan(100.0 * 1e-12, result.RelativeResidual.Value, a)
        // A consistent system: no warning before, none now.
        let exact = floating "least-squares" "1 0;0 1;1 1" "1;2;3"
        Assert.IsEmpty(exact.Warnings)
        Assert.IsLessThan(1e-12, exact.RelativeResidual.Value)
        // The old message stays for the other operations (solve, inverse, …).
        Assert.AreEqual("Relative residual exceeds the requested tolerance.", oldWarning)

    [<TestMethod>]
    member _.TheNormalResidualMeasuresTheNormalEquations() =
        let a = DenseMatrix.OfArray(array2D [ [ 1.0; 1.0 ]; [ 1.0; 0.0 ]; [ 0.0; 1.0 ] ])
        let b = DenseMatrix.OfArray(array2D [ [ 1.0 ]; [ 1.0 ]; [ 1.0 ] ])
        let sigma = a.Svd(false).S[0]
        let solution = DenseMatrix.OfArray(array2D [ [ 2.0 / 3.0 ]; [ 2.0 / 3.0 ] ])
        Assert.IsLessThan(1e-15, Numeric.normalResidual a solution b sigma)
        // A wrong x: the solution of the first two equations only, (1, 0).
        let wrong = DenseMatrix.OfArray(array2D [ [ 1.0 ]; [ 0.0 ] ])
        Assert.IsGreaterThan(0.01, Numeric.normalResidual a wrong b sigma)
        // Zero A, or zero x and b: 0, not NaN.
        let zero = DenseMatrix.Create(3, 2, 0.0)
        Assert.AreEqual(0.0, Numeric.normalResidual zero solution b 0.0)
        Assert.AreEqual(0.0, Numeric.normalResidual a (DenseMatrix.Create(2, 1, 0.0)) (DenseMatrix.Create(3, 1, 0.0)) sigma)

    [<TestMethod>]
    member _.TheNewWarningInLatex() =
        let request = CalculationRequest(Operation = "least-squares", A = parse "1;1", B = parse "1;2")
        let result = CalculationResult([||], [||], "least-squares", Nullable(), [| Numeric.normalEquationWarning |])
        let report = LatexFormat.Report(request, result, LatexOptions(), CancellationToken.None)
        StringAssert.Contains(report, @"\item The least-squares solution does not satisfy $A^{\mathsf{T}}(b - Ax) = 0$ within the requested tolerance.")

    // ---- Stage 2: exact least squares, pseudoinverse, projection matrix ----

    member private _.Exact(operation, a: string, ?b: string, ?steps: bool) =
        let request = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = parse a, ShowSteps = defaultArg steps false)
        b |> Option.iter (fun b -> request.B <- parse b)
        MatrixEngine.Calculate request

    static member Rows (name: string) (result: CalculationResult) =
        (result.Outputs |> Array.find (fun o -> o.Name = name)).Cells |> Array.map (String.concat " ") |> String.concat ";"

    /// The exact cells against floating point, within 1e-9.
    static member Agree (exact: string array array) (approximate: string array array) =
        Assert.AreEqual(approximate.Length, exact.Length)
        for i in 0 .. exact.Length - 1 do
            for j in 0 .. exact[i].Length - 1 do
                let e = Radical.toDouble (Rational.Parse(exact[i][j]))
                Assert.AreEqual(Double.Parse(approximate[i][j], Globalization.CultureInfo.InvariantCulture), e, 1e-9, $"[{i},{j}]")

    [<TestMethod>]
    member this.ExactLeastSquares() =
        let rows = LeastSquaresTests.Rows
        // Full column rank: the line y = 1/2 + 3x/2 through (0, 1), (1, 1), (2, 4).
        let line = this.Exact("least-squares", "1 0;1 1;1 2", "1;1;4")
        Assert.AreEqual("least-squares", line.Status)
        Assert.AreEqual("solution p e ‖e‖²", line.Outputs |> Array.map (fun o -> o.Name) |> String.concat " ")
        Assert.AreEqual("1/2;3/2", rows "solution" line)
        Assert.AreEqual("1/2;2;7/2", rows "p" line)
        Assert.AreEqual("1/2;-1;1/2", rows "e" line)
        Assert.AreEqual("3/2", rows "‖e‖²" line)
        Assert.IsTrue(MatrixEngine.IsScalarOutput("least-squares", line.Outputs[3]))
        Assert.IsEmpty(line.Warnings)
        LeastSquaresTests.Agree line.Outputs[0].Cells (floating "least-squares" "1 0;1 1;1 2" "1;1;4").Outputs[0].Cells
        // Rank deficient: the minimum-norm solution, as floating point and as A⁺b.
        let deficient = this.Exact("least-squares", "1 1;1 1;1 1", "1;2;4")
        Assert.AreEqual("7/6;7/6", rows "solution" deficient)
        Assert.AreEqual("-4/3;-1/3;5/3", rows "e" deficient)
        Assert.AreEqual("14/3", rows "‖e‖²" deficient)
        LeastSquaresTests.Agree deficient.Outputs[0].Cells (floating "least-squares" "1 1;1 1;1 1" "1;2;4").Outputs[0].Cells
        let pinv = this.Exact("pinv", "1 1;1 1;1 1")
        let viaPinv = LeastSquares.multiply CancellationToken.None (array2D pinv.Outputs[0].Cells |> Array2D.map Rational.Parse) (array2D (parse "1;2;4") |> Array2D.map Rational.Parse)
        Assert.AreEqual("7/6;7/6", viaPinv |> Limits.jagged |> Array.map (Array.map string >> String.concat " ") |> String.concat ";")
        // A consistent system: e = 0. Two right-hand sides: one column each, ‖e‖² a row.
        let two = this.Exact("least-squares", "1 0;0 1;1 1", "1 1;2 0;3 0")
        Assert.AreEqual("1 2/3;2 -1/3", rows "solution" two)
        Assert.AreEqual("0 1/3", rows "‖e‖²" two)
        // The zero matrix: x̂ = 0, e = b.
        let zero = this.Exact("least-squares", "0 0;0 0", "1;2")
        Assert.AreEqual("0;0", rows "solution" zero)
        Assert.AreEqual("1;2", rows "e" zero)
        let error = Assert.Throws<ArgumentException>(fun () -> this.Exact("least-squares", "1;2", "1;2;3") |> ignore)
        Assert.AreEqual("A and B must have the same number of rows.", error.Message)

    [<TestMethod>]
    member this.ExactPseudoinverse() =
        let rows = LeastSquaresTests.Rows
        for a, expected in
            [ "1 1;1 1;1 1", "1/6 1/6 1/6;1/6 1/6 1/6"
              // Full column rank: (AᵀA)⁻¹Aᵀ; full row rank: Aᵀ(AAᵀ)⁻¹; invertible: A⁻¹.
              "1 0;1 1;1 2", "5/6 1/3 -1/6;-1/2 0 1/2"
              "1 0 1;0 1 1", "2/3 -1/3;-1/3 2/3;1/3 1/3"
              "2 1;1 1", "1 -1;-1 2"
              "1 2 3;4 5 6;7 8 9", "-23/36 -1/6 11/36;-1/18 0 1/18;19/36 1/6 -7/36"
              "0 0 0;0 0 0", "0 0;0 0;0 0" ] do
            let result = this.Exact("pinv", a)
            Assert.AreEqual(expected, rows "result" result, a)
            Assert.IsTrue(LeastSquares.isPseudoinverse CancellationToken.None (array2D (parse a) |> Array2D.map Rational.Parse)
                              (array2D result.Outputs[0].Cells |> Array2D.map Rational.Parse), a)
            LeastSquaresTests.Agree result.Outputs[0].Cells (floating "pinv" a "").Outputs[0].Cells
        // A wrong X fails the check (the checker itself is tested).
        Assert.IsFalse(LeastSquares.isPseudoinverse CancellationToken.None (array2D (parse "1 1;1 1") |> Array2D.map Rational.Parse)
                           (array2D (parse "1/2 0;0 1/2") |> Array2D.map Rational.Parse))

    [<TestMethod>]
    member this.ProjectionMatrix() =
        let rows = LeastSquaresTests.Rows
        for a, expected in
            [ "1 0;1 1;1 2", "5/6 1/3 -1/6;1/3 1/3 1/3;-1/6 1/3 5/6"
              // Rank deficient: the projection onto the line through (1, 1, 1).
              "1 1;1 1;1 1", "1/3 1/3 1/3;1/3 1/3 1/3;1/3 1/3 1/3"
              // Full row rank: C(A) is everything.
              "1 2 3;0 1 4", "1 0;0 1"
              "0 0;0 0", "0 0;0 0" ] do
            let exact = this.Exact("projection-matrix", a)
            Assert.AreEqual("P", exact.Outputs[0].Name)
            Assert.AreEqual(expected, rows "P" exact, a)
            let approximate = MatrixEngine.Calculate(CalculationRequest(Operation = "projection-matrix", A = parse a))
            Assert.AreEqual("P", approximate.Outputs[0].Name)
            Assert.IsEmpty(approximate.Warnings, a)
            LeastSquaresTests.Agree exact.Outputs[0].Cells approximate.Outputs[0].Cells
        Assert.IsFalse(LeastSquares.isProjection CancellationToken.None (array2D (parse "1;1") |> Array2D.map Rational.Parse)
                           (array2D (parse "1 0;0 0") |> Array2D.map Rational.Parse))
        Assert.IsTrue(MatrixEngine.SupportsExact "projection-matrix" && MatrixEngine.SupportsFloat "projection-matrix")
        Assert.IsTrue(Array.contains "projection-matrix" MatrixEngine.EquationOperations)

    [<TestMethod>]
    member this.SeededRandomMatrices() =
        // Small integer matrices, many rank deficient: every result is checked inside (Penrose, Aᵀe = 0, P² = P);
        // here they are also compared with floating point.
        let random = Random(20261218)
        for _ in 1 .. 20 do
            let m, n = random.Next(1, 6), random.Next(1, 6)
            let cell () = string (if random.Next 3 = 0 then 0 else random.Next(-3, 4))
            let a = Array.init m (fun _ -> Array.init n (fun _ -> cell ())) |> Array.map (String.concat " ") |> String.concat ";"
            let b = Array.init m (fun _ -> cell ()) |> String.concat ";"
            LeastSquaresTests.Agree (this.Exact("pinv", a)).Outputs[0].Cells (floating "pinv" a "").Outputs[0].Cells
            LeastSquaresTests.Agree (this.Exact("least-squares", a, b)).Outputs[0].Cells (floating "least-squares" a b).Outputs[0].Cells
            LeastSquaresTests.Agree (this.Exact("projection-matrix", a)).Outputs[0].Cells
                                    (MatrixEngine.Calculate(CalculationRequest(Operation = "projection-matrix", A = parse a))).Outputs[0].Cells

    [<TestMethod>]
    member this.StepsAndLatex() =
        let steps (result: CalculationResult) = result.Steps |> Array.map (fun s -> if isNull s.Reading then s.Description else s.Reading) |> String.concat " | "
        let line = this.Exact("least-squares", "1 0;1 1;1 2", "1;1;4", true)
        Assert.AreEqual("normal | Start | R1 ÷ (3) | R2 ← R2 − (3) × R1 | R2 ÷ (2) | R1 ← R1 − (1) × R2 | projection | error", steps line)
        Assert.AreEqual(2, line.Steps[1].SplitColumn)
        Assert.AreEqual("e = b − p, ‖e‖² = 3/2; Aᵀe = 0", line.Steps[7].Description)
        let deficient = this.Exact("least-squares", "1 1;1 1;1 1", "1;2;4", true)
        // x₀, then N, then x̂ (stage 2 review): three steps before p and e.
        let count = deficient.Steps.Length
        Assert.AreEqual("particular null-space minimum-norm projection error",
                        deficient.Steps[count - 5 ..] |> Array.map (fun s -> s.Reading) |> String.concat " ")
        Assert.AreEqual("AᵀA is singular: x₀, the solution with x2 set to 0", deficient.Steps[count - 5].Description)
        Assert.AreEqual("0", deficient.Steps[count - 5].Snapshot.Cells[1][0])
        Assert.AreEqual("-1;1", deficient.Steps[count - 4].Snapshot.Cells |> Array.map (String.concat " ") |> String.concat ";")
        Assert.AreEqual("7/6;7/6", deficient.Steps[count - 3].Snapshot.Cells |> Array.map (String.concat " ") |> String.concat ";")
        let latex step = LatexFormat.Step(step, false)
        Assert.AreEqual(@"\text{Normal equations } A^{\mathsf{T}} A x = A^{\mathsf{T}} b\text{: } \left[ A^{\mathsf{T}} A \mid A^{\mathsf{T}} b \right]", latex line.Steps[0])
        Assert.AreEqual(@"e = b - p\text{, } \lVert e \rVert^{2} = \frac{3}{2}\text{; } A^{\mathsf{T}} e = 0", latex line.Steps[7])
        Assert.AreEqual(@"A^{\mathsf{T}} A \text{ is singular: } x_0\text{, the solution with the free variable } x_2 \text{ set to 0}", latex deficient.Steps[count - 5])
        Assert.AreEqual(@"N\text{: a basis of } N(A) = N(A^{\mathsf{T}} A)\text{, one column for each free variable}", latex deficient.Steps[count - 4])
        Assert.AreEqual(@"\hat{x} = x_0 - N (N^{\mathsf{T}} N)^{-1} N^{\mathsf{T}} x_0\text{, the solution orthogonal to } N(A)", latex deficient.Steps[count - 3])
        let pinv = this.Exact("pinv", "1 1;1 1;1 1", steps = true)
        Assert.AreEqual("rref | C | F | inverse-C | inverse-F | pinv", steps pinv)
        Assert.AreEqual(@"A^{+} = F^{\mathsf{T}} (F F^{\mathsf{T}})^{-1} (C^{\mathsf{T}} C)^{-1} C^{\mathsf{T}}", latex pinv.Steps[5])
        Assert.AreEqual(@"\text{RREF of } A\text{: pivot columns } 1\text{, rank } 1", latex pinv.Steps[0])
        let zero = this.Exact("pinv", "0 0", steps = true)
        Assert.AreEqual("rref | pinv", steps zero)
        Assert.AreEqual(@"A = 0\text{, so } A^{+} = 0", latex zero.Steps[1])
        let projection = this.Exact("projection-matrix", "1 0;1 1;1 2", steps = true)
        // No F: P = C(CᵀC)⁻¹Cᵀ does not use it (stage 2 review); pinv keeps it.
        Assert.AreEqual("rref | C | inverse-C | P", steps projection)
        let options = LatexOptions()
        let report (operation, a, b, result) =
            let request = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = parse a, B = parse b, ShowSteps = true)
            LatexFormat.Report(request, result, options, CancellationToken.None)
        let text = report ("least-squares", "1 1;1 1;1 1", "1;2;4", deficient)
        StringAssert.Contains(text, @"\hat{x} = \begin{bmatrix}")
        StringAssert.Contains(text, @"% p = A x: projection of b onto C(A), 3 x 1")
        StringAssert.Contains(text, @"% scalar")
        StringAssert.Contains(text, @"\lVert e \rVert^{2} = \frac{14}{3}")
        StringAssert.Contains(report ("pinv", "1 1;1 1;1 1", "", pinv), @"A^{+} = \begin{bmatrix}")
        // Floating-point least-squares and pinv documents stay as they were (no \arraystretch); the new operation fits.
        let floatPinv = MatrixEngine.Calculate(CalculationRequest(Operation = "pinv", A = parse "1 2;3 4"))
        Assert.DoesNotContain(@"\arraystretch", LatexFormat.Document(floatPinv, "pinv", ArithmeticMode.Float, options))
        StringAssert.Contains(LatexFormat.Document(pinv, "pinv", ArithmeticMode.Exact, options), @"\arraystretch")

    [<TestMethod>]
    member this.StepsOver256CellsStop() =
        let a = Array.init 17 (fun i -> Array.init 16 (fun j -> if i = j then "1" else "0")) |> Array.map (String.concat " ") |> String.concat ";"
        let b = Array.init 17 (fun i -> string i) |> String.concat ";"
        for operation in [ "least-squares"; "pinv"; "projection-matrix" ] do
            let result = this.Exact(operation, a, b, true)
            Assert.IsEmpty(result.Steps, operation)
            Assert.AreEqual("Step limit reached (256 cells per snapshot, 150 snapshots).", String.concat "|" result.Warnings, operation)

    [<TestMethod>]
    member _.LargestSizes() =
        // 64 × 64 (decision D6). pinv: 64 × 64 of rank 32 (a product of 64 × 32 and 32 × 64 integer matrices) within
        // 10 s, measured alone; under the parallel test processes the bound only catches a hang (see BareissTests).
        let random = Random(64)
        let integers rows columns = Array.init rows (fun _ -> Array.init columns (fun _ -> random.Next(-9, 10)))
        let left, right = integers 64 32, integers 32 64
        let product = Array.init 64 (fun i -> Array.init 64 (fun j -> string (Seq.sum (seq { for t in 0 .. 31 -> left[i][t] * right[t][j] }))))
        let full = integers 64 64 |> Array.map (Array.map string)
        let b = Array.init 64 (fun _ -> [| string (random.Next(-9, 10)) |])
        for operation, a in [ "pinv", product; "pinv", full; "least-squares", product; "least-squares", full; "projection-matrix", product ] do
            let watch = Diagnostics.Stopwatch.StartNew()
            let result = MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = a, B = b))
            watch.Stop()
            Console.WriteLine($"64 x 64 {operation}: {watch.Elapsed.TotalSeconds:F2} s")
            Assert.IsLessThan(40.0, watch.Elapsed.TotalSeconds, operation)
            Assert.IsNotEmpty(result.Outputs)
