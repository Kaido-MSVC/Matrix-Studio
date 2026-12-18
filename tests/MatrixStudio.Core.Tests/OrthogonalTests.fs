namespace MatrixStudio.Core.Tests

open System
open System.Diagnostics
open System.Numerics
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// Exact Gram–Schmidt, QR and the vector operations (v0.8.0 stage 1).
[<TestClass>]
type OrthogonalTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let request operation steps (a: string array array) =
        CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = a, ShowSteps = steps)
    let calculate operation steps (text: string) = MatrixEngine.Calculate(request operation steps (parse text))
    let output name (result: CalculationResult) = result.Outputs |> Array.find (fun o -> o.Name = name)
    let rows name result = (output name result).Cells |> Array.map (String.concat " ") |> String.concat ";"
    let names (result: CalculationResult) = result.Outputs |> Array.map (fun o -> o.Name) |> String.concat " "

    /// The value of a cell as Core writes it: a fraction or "c√m/q" (Radical.format with a = 0).
    /// Through logarithms, so the hundreds of digits under the root of a 32 × 32 Hilbert matrix still fit a double.
    let value (cell: string) =
        match cell.IndexOf '√' with
        | -1 -> Radical.toDouble (Rational.Parse cell)
        | at ->
            let negative = cell.StartsWith '-'
            let start = if negative then 1 else 0
            let coefficient = cell.Substring(start, at - start)
            let rest = cell.Substring(at + 1).Split('/')
            let log (text: string) = BigInteger.Log(BigInteger.Parse text)
            let c = if coefficient = "" then 0.0 else log coefficient
            let q = if rest.Length = 2 then log rest[1] else 0.0
            (if negative then -1.0 else 1.0) * Math.Exp(c + 0.5 * log rest[0] - q)
    let numbers name result = (output name result).Cells |> Array.map (Array.map value)

    /// QᵀQ = I and QR = A, in doubles from the cells.
    let checkQr (a: string array array) (result: CalculationResult) =
        let q, r = numbers "Q" result, numbers "R" result
        let m, k, n = q.Length, q[0].Length, r[0].Length
        Assert.AreEqual(k, r.Length)
        for i in 0 .. k - 1 do
            for j in 0 .. k - 1 do
                let s = Seq.sum (seq { for t in 0 .. m - 1 -> q[t][i] * q[t][j] })
                Assert.AreEqual((if i = j then 1.0 else 0.0), s, 1e-9, $"QᵀQ [{i},{j}]")
            Assert.IsGreaterThan(0.0, r[i][Array.findIndex (fun x -> x <> 0.0) r[i]], "the first entry of each row of R is positive")
        for i in 0 .. m - 1 do
            for j in 0 .. n - 1 do
                let s = Seq.sum (seq { for t in 0 .. k - 1 -> q[i][t] * r[t][j] })
                let expected = Radical.toDouble (Rational.Parse(a[i][j]))
                Assert.AreEqual(expected, s, 1e-9, $"QR [{i},{j}]")

    let rational (text: string array array) = array2D text |> Array2D.map Rational.Parse

    [<TestMethod>]
    member _.TextbookQr() =
        let text = "1 1 0;1 0 1;0 1 1"
        let result = calculate "qr" false text
        Assert.AreEqual("Q R V ‖v‖²", names result)
        Assert.AreEqual("√2/2 √6/6 -√3/3;√2/2 -√6/6 √3/3;0 √6/3 √3/3", rows "Q" result)
        Assert.AreEqual("√2 √2/2 √2/2;0 √6/2 √6/6;0 0 2√3/3", rows "R" result)
        Assert.AreEqual("1 1/2 -2/3;1 -1/2 2/3;0 1 2/3", rows "V" result)
        Assert.AreEqual("2;3/2;4/3", rows "‖v‖²" result)
        Assert.IsEmpty(result.Warnings)
        Assert.AreEqual("", result.Status)
        // Radicals cannot go back into A or B; the rational V and ‖v‖² can.
        Assert.IsFalse((output "Q" result).CanReuse)
        Assert.IsFalse((output "R" result).CanReuse)
        Assert.IsTrue((output "V" result).CanReuse)
        Assert.IsTrue((output "‖v‖²" result).CanReuse)
        checkQr (parse text) result
        // orthogonalize: the same Q, V and ‖v‖², without R.
        let orthogonal = calculate "orthogonalize" false text
        Assert.AreEqual("Q V ‖v‖²", names orthogonal)
        Assert.AreEqual(rows "Q" result, rows "Q" orthogonal)

    [<TestMethod>]
    member _.DependentColumnsAreSkipped() =
        // Column 2 is twice column 1 (decision D8): Q is 3 × 2, R is 2 × 3.
        let text = "1 2 3;2 4 1;3 6 2"
        let result = calculate "qr" false text
        Assert.AreEqual("√14/14 31√42/210;√14/7 -4√42/105;3√14/14 -√42/42", rows "Q" result)
        Assert.AreEqual("√14 2√14 11√14/14;0 0 5√42/14", rows "R" result)
        Assert.AreEqual("Column 2 depends on earlier columns and was skipped; Q has 2 columns.", String.concat "|" result.Warnings)
        checkQr (parse text) result

    [<TestMethod>]
    member _.WideTallAndZero() =
        // m < n: only m columns can be independent.
        let wide = "1 2 0 1;0 1 1 2"
        let result = calculate "qr" false wide
        Assert.AreEqual("1 0;0 1", rows "Q" result)
        Assert.AreEqual("1 2 0 1;0 1 1 2", rows "R" result)
        Assert.AreEqual("Columns 3, 4 depend on earlier columns and were skipped; Q has 2 columns.", String.concat "|" result.Warnings)
        checkQr (parse wide) result
        // m > n: Q is m × n.
        let tall = "1 0;1 1;0 1;1 2"
        let result = calculate "qr" false tall
        Assert.AreEqual(4, (output "Q" result).Cells.Length)
        Assert.AreEqual(2, (output "Q" result).Cells[0].Length)
        checkQr (parse tall) result
        for operation in [ "qr"; "orthogonalize" ] do
            let error = Assert.Throws<ArgumentException>(fun () -> calculate operation false "0 0;0 0" |> ignore)
            Assert.AreEqual("A has rank 0: there is no nonzero column to orthogonalize.", error.Message)
            // Floating point is unchanged (compared with the v0.7.0 CLI): Householder of the zero matrix, no error.
            let floating = MatrixEngine.Calculate(CalculationRequest(Operation = operation, A = parse "0 0;0 0"))
            Assert.AreEqual(2, (output (if operation = "qr" then "Q" else "result") floating).Cells.Length)
            Assert.IsEmpty(floating.Warnings)

    [<TestMethod>]
    member _.RadicalsAreSimplified() =
        // Decision D3: v0.6.0's Poly.squareFreeInteger, as the measured values in the report (section 5).
        let sqrt (text: string) = Surd.format (Surd.sqrt (Rational.Parse text))
        Assert.AreEqual("6√2", sqrt "72")
        Assert.AreEqual("2√6/9", sqrt "8/27")
        Assert.AreEqual("1000003√2", sqrt (string (1000003I * 1000003I * 2I)))
        Assert.AreEqual("1048583√2", sqrt (string (1048583I * 1048583I * 2I)))
        Assert.AreEqual("3/2", sqrt "9/4")
        Assert.AreEqual("√6/3", Surd.format (Surd.inverseSqrt (Rational.Parse "3/2")))
        // Through the operations: column (6, 6) has length 6√2.
        let result = calculate "qr" false "6;6"
        Assert.AreEqual("√2/2;√2/2", rows "Q" result)
        Assert.AreEqual("6√2", rows "R" result)
        let length = calculate "length" false "6 6"
        Assert.AreEqual("6√2", rows "result" length)

    [<TestMethod>]
    member _.SeededRandomMatricesFactor() =
        // VᵀV is diagonal and VU = A on the rational factors, QᵀQ = I and QR = A from the cells.
        let random = Random(20261218)
        for _ in 1 .. 25 do
            let m, n = random.Next(1, 6), random.Next(1, 6)
            let a = Array.init m (fun _ -> Array.init n (fun _ -> string (random.Next(-3, 4))))
            let f = Orthogonal.gramSchmidt CancellationToken.None (rational a)
            Assert.IsTrue(Orthogonal.isFactorization CancellationToken.None (rational a) f)
            if f.V.Length > 0 then checkQr a (MatrixEngine.Calculate(request "qr" false a))

    [<TestMethod>]
    member _.LargestSizeIsFast() =
        // 32 × 32: integers −9 … 9, and the Hilbert matrix. Alone they take 0.9 s and 2.8 s (the 5 s acceptance of stage
        // 1, measured with this test run by itself); the test assemblies run in parallel processes, so, as for the exact
        // inverse (BareissTests), the bound here only catches a hang or a gross regression.
        let random = Random(32)
        let integers = Array.init 32 (fun _ -> Array.init 32 (fun _ -> string (random.Next(-9, 10))))
        let hilbert = Array.init 32 (fun i -> Array.init 32 (fun j -> $"1/{i + j + 1}"))
        for a in [ integers; hilbert ] do
            let watch = Stopwatch.StartNew()
            let result = MatrixEngine.Calculate(request "qr" false a)
            watch.Stop()
            Console.WriteLine($"32 x 32 qr: {watch.Elapsed.TotalSeconds:F2} s")
            Assert.IsLessThan(20.0, watch.Elapsed.TotalSeconds, $"{watch.Elapsed.TotalSeconds} s")
            Assert.AreEqual(32, (output "Q" result).Cells[0].Length)
            checkQr a result
        // Cancellable: the loops check the token; one factorization of a √m is the longest stretch between checks.
        use cancel = new CancellationTokenSource()
        let work = Tasks.Task.Run(fun () -> MatrixEngine.Calculate(request "qr" false hilbert, cancel.Token) |> ignore)
        Thread.Sleep 30
        let stopped = Stopwatch.StartNew()
        cancel.Cancel()
        try work.Wait() with :? AggregateException as error -> Assert.IsInstanceOfType<OperationCanceledException>(error.InnerException) |> ignore
        Assert.IsLessThan(1000L, stopped.ElapsedMilliseconds, "cancellation")
        let error = Assert.Throws<ArgumentException>(fun () -> MatrixEngine.Calculate(request "qr" false (Array.init 33 (fun _ -> [| "1" |]))) |> ignore)
        Assert.AreEqual("Exact QR supports at most 32 rows and 32 columns.", error.Message)
        let error = Assert.Throws<ArgumentException>(fun () -> MatrixEngine.Calculate(request "orthogonalize" false (Array.init 33 (fun _ -> [| "1" |]))) |> ignore)
        Assert.AreEqual("Exact orthogonalization supports at most 32 rows and 32 columns.", error.Message)

    [<TestMethod>]
    member _.StepsAndLatex() =
        let result = calculate "qr" true "1 2 3;2 4 1;3 6 2"
        let steps = result.Steps
        Assert.AreEqual("vector dependent vector normalize R", steps |> Array.map (fun s -> s.Reading) |> String.concat " ")
        Assert.IsTrue(steps |> Array.forall (fun s -> s.Kind = StepKind.GramSchmidt))
        Assert.AreEqual("v1 = a1, ‖v1‖² = 14", steps[0].Description)
        Assert.AreEqual("a2 = 2v1: depends on earlier columns, skipped", steps[1].Description)
        Assert.AreEqual("v2 = a3 − (11/14)v1, ‖v2‖² = 75/14", steps[2].Description)
        Assert.AreEqual("Q: qₖ = vₖ/‖vₖ‖ with ‖v1‖ = √14, ‖v2‖ = 5√42/14", steps[3].Description)
        Assert.AreEqual(0, steps[1].Snapshot.Display.Length)
        Assert.IsFalse(MatrixFiles.ShowsSnapshot steps[1])
        let latex step = LatexFormat.Step(step, false)
        Assert.AreEqual(@"\mathbf{v}_{1} = \mathbf{a}_{1}\text{, } \lVert \mathbf{v}_{1} \rVert^{2} = 14", latex steps[0])
        Assert.AreEqual(@"\mathbf{a}_{2} = 2\mathbf{v}_{1}\text{: depends on earlier columns, skipped}", latex steps[1])
        // The sum is one formula: no extra space before "−" (Overleaf check of stage 1).
        Assert.AreEqual(@"\mathbf{v}_{2} = \mathbf{a}_{3} - \frac{11}{14}\mathbf{v}_{1}\text{, } \lVert \mathbf{v}_{2} \rVert^{2} = \frac{75}{14}", latex steps[2])
        Assert.AreEqual(@"\(\mathbf{v}_{2} = \mathbf{a}_{3} - \frac{11}{14}\mathbf{v}_{1}\), \(\lVert \mathbf{v}_{2} \rVert^{2} = \frac{75}{14}\)",
                        LatexFormat.StepHeading(steps[2], false))
        StringAssert.Contains(latex steps[3], @"\lVert \mathbf{v}_{2} \rVert = \frac{5\sqrt{42}}{14}")
        // A skipped column leaves R in echelon form: r22 = 0 here, the pivot of each row is the length.
        Assert.AreEqual("R = QᵀA: rₖⱼ = qₖ · aⱼ, in echelon form: the first nonzero entry of row k is ‖vₖ‖ > 0", steps[4].Description)
        Assert.AreEqual(@"R = Q^{\mathsf{T}} A\text{: } r_{kj} = \mathbf{q}_{k} \cdot \mathbf{a}_{j}\text{, in echelon form: the first nonzero entry of row } k \text{ is } \lVert \mathbf{v}_{k} \rVert > 0",
                        latex steps[4])
        let square = (calculate "qr" true "1 1 0;1 0 1;0 1 1").Steps |> Array.last
        Assert.AreEqual("R = QᵀA: rₖⱼ = qₖ · aⱼ, rₖₖ = ‖vₖ‖ > 0", square.Description)
        Assert.AreEqual(@"R = Q^{\mathsf{T}} A\text{: } r_{kj} = \mathbf{q}_{k} \cdot \mathbf{a}_{j}\text{, } r_{kk} = \lVert \mathbf{v}_{k} \rVert > 0", latex square)
        let options = LatexOptions()
        let report = LatexFormat.Report(request "qr" true (parse "1 2 3;2 4 1;3 6 2"), result, options, CancellationToken.None)
        StringAssert.Contains(report, @"\mathbf{v}_{2} = \begin{bmatrix}")
        StringAssert.Contains(report, @"% \lVert v \rVert^2: squared lengths of the columns of V, 2 x 1")
        StringAssert.Contains(report, @"\item Column 2 depends on earlier columns and was skipped; Q has 2 columns.")
        // The documents of exact results stretch their rows; the floating-point ones stay as they were.
        let document = LatexFormat.Document(result, "qr", ArithmeticMode.Exact, options)
        StringAssert.Contains(document, @"\renewcommand{\arraystretch}{1.4}")
        let floating = MatrixEngine.Calculate(CalculationRequest(Operation = "qr", A = parse "1 1;1 0"))
        Assert.DoesNotContain(@"\arraystretch", LatexFormat.Document(floating, "qr", ArithmeticMode.Float, options))

    [<TestMethod>]
    member _.StepsOver256CellsStop() =
        let a = Array.init 17 (fun i -> Array.init 16 (fun j -> string (if i = j then 1 else 0)))
        let result = MatrixEngine.Calculate(request "qr" true a)
        Assert.IsEmpty(result.Steps)
        Assert.AreEqual("Step limit reached (256 cells per snapshot, 150 snapshots).", String.concat "|" result.Warnings)

    [<TestMethod>]
    member _.ExactVectors() =
        let binary operation a b =
            MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = parse a, B = parse b))
        let column (result: CalculationResult) = rows "result" result
        // A row and a column vector, as floating point takes them.
        Assert.AreEqual("5;-3;9", column (binary "vector-add" "1 2 3" "4;-5;6"))
        Assert.AreEqual("-3;7;-3", column (binary "vector-subtract" "1 2 3" "4;-5;6"))
        Assert.AreEqual("10", column (binary "dot" "1/2 2 3" "4;-5;6"))
        Assert.AreEqual("27;6;-13", column (binary "cross" "1 2 3" "4 -5 6"))
        Assert.AreEqual("4 -5;8 -10", column (binary "outer" "1 2" "4 -5"))
        Assert.AreEqual("48/77;-60/77;72/77", column (binary "project" "1 2 3" "4 -5 6"))
        Assert.AreEqual("√14", column (calculate "length" false "1 2 3"))
        Assert.AreEqual("0", column (calculate "length" false "0 0"))
        Assert.AreEqual("√14/14;√14/7;3√14/14", column (calculate "normalize" false "1 2 3"))
        Assert.AreEqual("3/5;4/5", column (calculate "normalize" false "3 4"))
        let scale = MatrixEngine.Calculate(CalculationRequest(Operation = "vector-scale", Mode = ArithmeticMode.Exact, A = parse "1 2 3", Scalar = "2/3"))
        Assert.AreEqual("2/3;4/3;2", column scale)
        Assert.IsTrue(MatrixEngine.IsScalarOutput("length", output "result" (calculate "length" false "1 2 3")))
        // The messages are those of floating point.
        for operation, a, b, message in
            [ "dot", "1 2", "1 2 3", "Vector lengths must match."
              "cross", "1 2", "1 2", "Cross product requires two three-dimensional vectors."
              "project", "1 2", "0 0", "A nonzero vector is required."
              "dot", "1 2;3 4", "1 2", "Expected a row or column vector." ] do
            let error = Assert.Throws<ArgumentException>(fun () -> binary operation a b |> ignore)
            Assert.AreEqual(message, error.Message, operation)
        let error = Assert.Throws<ArgumentException>(fun () -> calculate "normalize" false "0 0" |> ignore)
        Assert.AreEqual("A nonzero vector is required.", error.Message)
        Assert.IsFalse(MatrixEngine.SupportsExact "angle")
