namespace MatrixStudio.Core.Tests

open System
open System.Diagnostics
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Exact mode uses fraction-free (Bareiss) elimination unless steps are shown; both must give the same results.
[<TestClass>]
type BareissTests() =
    let run operation (a: string array array) (b: string array array) steps =
        let request = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = a, B = b, ShowSteps = steps, Exponent = -2)
        MatrixEngine.Calculate request

    /// Same outcome with steps on (textbook elimination) and off (Bareiss): outputs and status, or the same error.
    let agree operation a b =
        let attempt steps =
            try Choice1Of2(run operation a b steps)
            with :? ArgumentException as error -> Choice2Of2 error.Message
        match attempt true, attempt false with
        | Choice1Of2 textbook, Choice1Of2 bareiss ->
            Assert.AreEqual(textbook.Status, bareiss.Status, operation)
            Assert.HasCount(textbook.Outputs.Length, bareiss.Outputs)
            for t, f in Array.zip textbook.Outputs bareiss.Outputs do
                Assert.AreEqual(t.Name, f.Name)
                Assert.AreEqual(t.Cells.Length, f.Cells.Length, $"{operation} rows")
                Array.iter2 (fun (x: string array) y -> CollectionAssert.AreEqual(x, y, operation)) t.Cells f.Cells
        | Choice2Of2 x, Choice2Of2 y -> Assert.AreEqual(x, y, operation)
        | x, y -> Assert.Fail($"{operation}: steps on gave {x}, steps off gave {y}")

    let random (rng: Random) rows columns fractions =
        Array.init rows (fun _ -> Array.init columns (fun _ ->
            let n = rng.Next(-9, 10)
            if fractions then $"{n}/{rng.Next(1, 13)}" else string n))

    /// Matrices for every operation: random integers and fractions in several shapes, plus singular, rank
    /// deficient, zero rows and columns, pivots that need a row swap, a single entry and all zeros.
    let cases () =
        let rng = Random(20261204)
        [ for rows, columns in [ 1, 1; 2, 2; 3, 3; 4, 4; 5, 5; 3, 5; 5, 3; 8, 8; 16, 16 ] do
              for fractions in [ false; true ] do
                  yield random rng rows columns fractions
          yield [| [| "0"; "1"; "2" |]; [| "1"; "2"; "3" |]; [| "2"; "3"; "5" |] |]          // swap needed
          yield [| [| "1"; "2"; "3" |]; [| "2"; "4"; "6" |]; [| "1"; "1"; "1" |] |]          // rank 2
          yield [| [| "1/2"; "1/3"; "1/4" |]; [| "1/3"; "1/4"; "1/5" |]; [| "1/4"; "1/5"; "1/6" |] |]
          yield [| [| "0"; "0"; "0" |]; [| "0"; "2"; "1" |]; [| "0"; "4"; "2" |] |]          // zero column and row
          yield [| [| "0"; "0" |]; [| "0"; "0" |] |]
          yield [| [| "0"; "3/7"; "1"; "-2" |]; [| "0"; "6/7"; "2"; "1" |] |]               // wide, zero column
          yield [| [| "0" |]; [| "0" |]; [| "5/3" |]; [| "1" |] |]                             // tall, swap
          yield [| [| "1"; "1"; "1"; "1" |]; [| "1"; "1"; "1"; "1" |]; [| "0"; "0"; "1"; "2" |]; [| "0"; "0"; "2"; "4" |] |] ]

    [<TestMethod>]
    member _.SameResultsWithAndWithoutSteps() =
        let rng = Random(7)
        for a in cases () do
            for operation in [ "determinant"; "rank"; "rref"; "gauss-jordan"; "ref"; "gaussian"; "inverse"; "power" ] do
                agree operation a [||]
            // Solve with one and with two right-hand sides; singular systems give infinite or no solutions.
            agree "solve" a (random rng a.Length 1 true)
            agree "solve" a (random rng a.Length 2 false)
            agree "solve" a (Array.init a.Length (fun _ -> [| "0" |]))

    [<TestMethod>]
    member _.LargeMatricesSatisfyTheAlgebra() =
        // Beyond 256 cells steps are never recorded, so check the results by their defining properties instead.
        let rng = Random(64)
        let n = 24
        let a = random rng n n true
        let b = random rng n n false
        let one operation (x: string array array) (y: string array array) = (run operation x y false).Outputs[0].Cells
        let inverse = one "inverse" a [||]
        let identity = one "multiply" a inverse
        for r in 0 .. n - 1 do
            for c in 0 .. n - 1 do Assert.AreEqual((if r = c then "1" else "0"), identity[r][c])
        let fraction (text: string) =
            match text.Split '/' with
            | [| n; d |] -> Numerics.BigInteger.Parse n, Numerics.BigInteger.Parse d
            | _ -> Numerics.BigInteger.Parse text, Numerics.BigInteger.One
        let det (x: string array array) =
            let cells = one "determinant" x [||]
            fraction (cells[0][0])
        let (n1, d1), (n2, d2), (n3, d3) = det a, det b, det (one "multiply" a b)
        Assert.AreEqual(n1 * n2 * d3, n3 * d1 * d2, "det(AB) = det(A) det(B)")
        let right = random rng n 2 true
        let solution = one "solve" a right
        // The random right side holds unreduced fractions (-3/6, 0/5), so compare values, not text.
        let product = one "multiply" a solution
        for r in 0 .. n - 1 do
            for c in 0 .. 1 do
                let (pn, pd), (en, ed) = fraction (product[r][c]), fraction (right[r][c])
                Assert.AreEqual(pn * ed, en * pd, $"AX = B at [{r},{c}]")
        // A rank-deficient 30 × 20 matrix: rank equals the pivots of its RREF.
        let tall = Array.init 30 (fun r -> if r % 3 = 2 then Array.create 20 "0" else (random rng 1 20 true)[0])
        let rankCells = one "rank" tall [||]
        let rank = int (rankCells[0][0])
        let rref = one "rref" tall [||]
        Assert.AreEqual(20, rank)
        Assert.AreEqual(rank, rref |> Array.filter (Array.exists (fun v -> v <> "0")) |> Array.length)
        // The "Step limit reached" warning of v0.2.0 still appears when steps are on for a large matrix.
        let warned = (run "determinant" a [||] true).Warnings
        Assert.HasCount(1, warned)

    [<TestMethod>]
    member _.FallsBackWhenIntegersGrowTooLarge() =
        // Scaling the first row to integers needs 2^9000 · 3^5700 (over 16,384 bits), so Bareiss gives up; the
        // textbook path does not need that, so every result still comes out, equal to the one with steps shown.
        let a = [| [| "1/2^9000"; "1/3^5700" |]; [| "0"; "1" |] |]
        Assert.AreEqual("2", (run "rank" a [||] false).Outputs[0].Cells[0][0])
        Assert.StartsWith("1/", (run "determinant" a [||] false).Outputs[0].Cells[0][0])
        Assert.StartsWith("-", (run "inverse" a [||] false).Outputs[0].Cells[0][1])
        for operation in [ "rank"; "determinant"; "ref"; "rref"; "inverse"; "power" ] do
            agree operation a [||]
        agree "solve" a [| [| "1" |]; [| "2" |] |]
        // A result that is itself too large keeps the v0.2.0 error (det = (3^5700 − 2^9000) / (2^9000 · 3^5700)).
        let b = [| [| "1/2^9000"; "1/3^5700" |]; [| "1"; "1" |] |]
        Assert.ThrowsExactly<ArgumentException>(fun () -> run "determinant" b [||] false |> ignore) |> ignore
        agree "determinant" b [||]
        agree "inverse" b [||]

    [<TestMethod>]
    member _.FallsBackWhenTheParallelStepOverflows() =
        // Ten rows of 9,000-bit integers k·2^9000 + 1 with unrelated k: the first step updates nine rows in
        // parallel and the leading terms do not cancel, so each new entry needs about 18,000 bits. The parallel
        // loop gives up (without an AggregateException) and the textbook path decides, as with steps shown.
        let a = Array.init 10 (fun r -> Array.init 10 (fun c -> $"{r * r + r * c + 3 * c + 1}*2^9000+1"))
        for operation in [ "rank"; "determinant"; "ref"; "rref"; "inverse" ] do
            agree operation a [||]
        agree "solve" a (Array.init 10 (fun r -> [| string r |]))

    [<TestMethod; DoNotParallelize>]
    member _.LargestExactInverseIsFastAndCancellable() =
        let a = random (Random(99)) 64 64 true
        let watch = Stopwatch.StartNew()
        run "inverse" a [||] false |> ignore
        // Wall-clock time depends on what else runs: alone this takes about 0.5 s, but the test assemblies run in
        // parallel processes (which [DoNotParallelize] does not cover) and once took 5 s. The bound only catches a
        // hang or a gross regression; the 1 s acceptance target is measured with tests/Measure-Inverse.ps1.
        Assert.IsLessThan(20_000L, watch.ElapsedMilliseconds, "64 × 64 exact inverse")
        // Cancellation keeps its strict bound: it is one token check away, not a share of the CPU.
        use cancel = new CancellationTokenSource()
        let request = CalculationRequest(Operation = "inverse", Mode = ArithmeticMode.Exact, A = a)
        // On a thread of its own, and only once it runs: in a busy thread pool the wait for a free thread was measured too
        // (579 ms once).
        use started = new ManualResetEventSlim()
        let work =
            Tasks.Task.Factory.StartNew((fun () -> started.Set(); MatrixEngine.Calculate(request, cancel.Token) |> ignore),
                                        CancellationToken.None, Tasks.TaskCreationOptions.LongRunning, Tasks.TaskScheduler.Default)
        started.Wait()
        Thread.Sleep 30
        let stopped = Stopwatch.StartNew()
        cancel.Cancel()
        try work.Wait() with :? AggregateException as error -> Assert.IsInstanceOfType<OperationCanceledException>(error.InnerException) |> ignore
        Assert.IsLessThan(100L, stopped.ElapsedMilliseconds, "cancellation")
