namespace MatrixStudio.Core.Tests

open System
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// LDLᵀ and exact Cholesky (v0.8.0 stage 3).
[<TestClass>]
type LdltTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let exact operation a steps =
        MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = parse a, ShowSteps = steps))
    let rows name (result: CalculationResult) =
        (result.Outputs |> Array.find (fun o -> o.Name = name)).Cells |> Array.map (String.concat " ") |> String.concat ";"
    let rational (cells: string array array) = array2D cells |> Array2D.map Rational.Parse
    /// A cell as Core writes it, a fraction or "c√m/q", as a double.
    let value (cell: string) =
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
    let fails operation a =
        (Assert.Throws<ArgumentException>(fun () -> exact operation a false |> ignore)).Message

    /// PᵀAP = LDLᵀ from the outputs alone, P a permutation, L unit lower triangular, D diagonal.
    let factors a (result: CalculationResult) =
        let a = rational (parse a)
        let p, l, d = rational result.Outputs[0].Cells, rational result.Outputs[1].Cells, rational result.Outputs[2].Cells
        let n = a.GetLength 0
        let multiply x y = LeastSquares.multiply CancellationToken.None x y
        let left = multiply (multiply (LeastSquares.transpose p) a) p
        let right = multiply (multiply l d) (LeastSquares.transpose l)
        for i in 0 .. n - 1 do
            Assert.AreEqual(1, Seq.sum (seq { for j in 0 .. n - 1 -> if p[i,j].IsZero then 0 else 1 }))
            Assert.AreEqual("1", string l[i,i])
            for j in 0 .. n - 1 do
                Assert.AreEqual(string left[i,j], string right[i,j], $"[{i},{j}]")
                if j > i then Assert.IsTrue(l[i,j].IsZero)
                if j <> i then Assert.IsTrue(d[i,j].IsZero)

    /// Whether some symmetric order of A has LDLᵀ without swaps (every order tried): the reference for the search.
    let anyOrder (a: Rational[,]) =
        let n = a.GetLength 0
        let works (order: int array) =
            let s = Array2D.init n n (fun i j -> a[order[i], order[j]])
            let mutable ok = true
            for k in 0 .. n - 1 do
                if ok then
                    if s[k,k].IsZero then
                        if seq { k + 1 .. n - 1 } |> Seq.exists (fun r -> not s[r,k].IsZero) then ok <- false
                    else
                        for r in k + 1 .. n - 1 do
                            let f = Rational.Divide(s[r,k], s[k,k])
                            for c in k .. n - 1 do s[r,c] <- Rational.Subtract(s[r,c], Rational.Multiply(f, s[k,c]))
            ok
        let rec permutations (items: int list) =
            match items with
            | [] -> [ [] ]
            | _ -> [ for x in items do for rest in permutations (List.filter ((<>) x) items) -> x :: rest ]
        permutations [ 0 .. n - 1 ] |> List.exists (fun order -> works (Array.ofList order))

    [<TestMethod>]
    member _.PositiveDefinite() =
        let a = "4 2 2;2 5 3;2 3 6"
        let ldlt = exact "ldlt" a false
        Assert.AreEqual("P L D", ldlt.Outputs |> Array.map (fun o -> o.Name) |> String.concat " ")
        Assert.AreEqual("1 0 0;0 1 0;0 0 1", rows "P" ldlt)
        Assert.AreEqual("1 0 0;1/2 1 0;1/2 1/2 1", rows "L" ldlt)
        Assert.AreEqual("4 0 0;0 4 0;0 0 4", rows "D" ldlt)
        factors a ldlt
        // d = 4: L = M√D is rational, and can be reused as an input.
        let cholesky = exact "cholesky" a false
        Assert.AreEqual("L", cholesky.Outputs[0].Name)
        Assert.AreEqual("2 0 0;1 2 0;1 1 2", rows "L" cholesky)
        Assert.IsTrue(cholesky.Outputs[0].CanReuse)
        // Radicals: one √ per column, simplified; not reusable.
        let two = exact "cholesky" "2 1;1 2" false
        Assert.AreEqual("√2 0;√2/2 √6/2", rows "L" two)
        Assert.IsFalse(two.Outputs[0].CanReuse)
        Assert.AreEqual("√3 0 0;√3/3 2√6/3 0;0 √6/4 √26/4", rows "L" (exact "cholesky" "3 1 0;1 3 1;0 1 2" false))
        // Against floating point, which stays as it was.
        for a in [ "2 1;1 2"; "3 1 0;1 3 1;0 1 2"; "4 2 2;2 5 3;2 3 6"; "1 1/2 1/3;1/2 1/3 1/4;1/3 1/4 1/5" ] do
            let approximate = MatrixEngine.Calculate(CalculationRequest(Operation = "cholesky", A = parse a))
            let exactCells = (exact "cholesky" a false).Outputs[0].Cells
            Assert.IsNotNull(approximate.RelativeResidual)
            for i in 0 .. exactCells.Length - 1 do
                for j in 0 .. exactCells.Length - 1 do
                    let parsed = Double.Parse(approximate.Outputs[0].Cells[i][j], Globalization.CultureInfo.InvariantCulture)
                    Assert.AreEqual(parsed, value (exactCells[i][j]), 1e-9, $"{a} [{i},{j}]")

    [<TestMethod>]
    member _.SymmetricSwaps() =
        // A zero pivot with a nonzero row below: rows and columns 3, 1, 2.
        let a = "0 1 2;1 0 3;2 3 1"
        let result = exact "ldlt" a false
        Assert.AreEqual("0 1 0;0 0 1;1 0 0", rows "P" result)
        Assert.AreEqual("1 0 0;2 1 0;3 5/4 1", rows "L" result)
        Assert.AreEqual("1 0 0;0 -4 0;0 0 -11/4", rows "D" result)
        factors a result
        // The first nonzero pivot is not always right: pivot 1 leaves [[0,−1],[−1,0]].
        let tricky = "1 1 -1;1 1 -2;-1 -2 1"
        let result = exact "ldlt" tricky false
        Assert.AreEqual("0 0 1;1 0 0;0 1 0", rows "P" result)
        factors tricky result
        // A zero row stays where it is (d = 0, P = I); so does a positive-semidefinite matrix, and the zero matrix.
        for a, d in [ "1 0 1;0 0 0;1 0 2", "1 0 0;0 0 0;0 0 1"; "1 1;1 1", "1 0;0 0"; "0 0;0 0", "0 0;0 0" ] do
            let result = exact "ldlt" a false
            Assert.AreEqual(rows "P" result, String.concat ";" [ for i in 0 .. d.Split(';').Length - 1 -> String.concat " " [ for j in 0 .. d.Split(';').Length - 1 -> if i = j then "1" else "0" ] ], a)
            Assert.AreEqual(d, rows "D" result, a)
            factors a result

    [<TestMethod>]
    member _.NoFactorization() =
        let impossible = Ldlt.impossible
        StringAssert.Contains(impossible, "quadratic-form")
        Assert.AreEqual(impossible, fails "ldlt" "0 1;1 0")
        Assert.AreEqual(impossible, fails "ldlt" "0 1 0;1 0 0;0 0 1")
        // quadratic-form still diagonalizes it (adding rows), unchanged.
        let quadratic = exact "quadratic-form" "0 1;1 0" false
        Assert.AreEqual("indefinite", quadratic.Status)
        Assert.AreEqual(Ldlt.notSymmetric, fails "ldlt" "1 2;3 4")
        Assert.AreEqual("This operation requires exact mode.",
                        (Assert.Throws<ArgumentException>(fun () -> MatrixEngine.Calculate(CalculationRequest(Operation = "ldlt", A = parse "1 0;0 1")) |> ignore)).Message)
        Assert.IsFalse(MatrixEngine.SupportsFloat "ldlt")
        Assert.IsTrue(MatrixEngine.SupportsExact "ldlt" && MatrixEngine.SupportsExact "cholesky" && MatrixEngine.SupportsFloat "cholesky")
        let decompositions = MatrixEngine.DecompositionOperations
        Assert.AreEqual(Array.IndexOf(decompositions, "cholesky") + 1, Array.IndexOf(decompositions, "ldlt"))
        // Many independent blocks and one that cannot be factored: decided at once, not by trying every combination.
        let blocks = 20
        let n = 3 * blocks + 2
        let a = Array2D.zeroCreate<string> n n |> Array2D.map (fun _ -> "0")
        for b in 0 .. blocks - 1 do
            for i, j, v in [ 0, 0, "1"; 0, 1, "1"; 0, 2, "-1"; 1, 1, "1"; 1, 2, "-2"; 2, 2, "1" ] do
                a[3 * b + i, 3 * b + j] <- v
                a[3 * b + j, 3 * b + i] <- v
        a[n - 2, n - 1] <- "1"
        a[n - 1, n - 2] <- "1"
        let watch = Diagnostics.Stopwatch.StartNew()
        let error = Assert.Throws<ArgumentException>(fun () ->
            MatrixEngine.Calculate(CalculationRequest(Operation = "ldlt", Mode = ArithmeticMode.Exact, A = Limits.jagged a)) |> ignore)
        Assert.AreEqual(impossible, error.Message)
        Assert.IsLessThan(10.0, watch.Elapsed.TotalSeconds)

    [<TestMethod>]
    member _.SearchLimitAndFixedOrder() =
        // Stopping at the limit decides nothing: its message does not say that no factorization exists.
        let tricky = rational (parse "1 1 -1;1 1 -2;-1 -2 1")
        let stopped = Ldlt.pivotOrderWithin 0 CancellationToken.None tricky
        Assert.AreEqual(Error Ldlt.undecided, stopped)
        StringAssert.Contains(Ldlt.undecided, "it may still have one")
        Assert.DoesNotContain("has no LDLᵀ", Ldlt.undecided)
        Assert.AreEqual(Ok [| 1; 2; 0 |], Ldlt.pivotOrderWithin 4096 CancellationToken.None tricky)
        // One pivot set is enough here (2, then 3 and 1 follow without a choice); the impossible case still says so.
        Assert.AreEqual(Error Ldlt.impossible, Ldlt.pivotOrderWithin 4096 CancellationToken.None (rational (parse "0 1 1;1 0 1;1 1 0")))
        // The same input gives the same P every time, and the first order of the rules: candidates in index order.
        let a = "0 1 2 0;1 0 3 1;2 3 1 1;0 1 1 2"
        let first = rows "P" (exact "ldlt" a false)
        for _ in 1 .. 5 do Assert.AreEqual(first, rows "P" (exact "ldlt" a false))
        factors a (exact "ldlt" a false)

    [<TestMethod>]
    member _.SearchAgreesWithEveryOrder() =
        // Small symmetric matrices with many zeros: the search succeeds exactly when some order works (all n! tried).
        let random = Random(20261218)
        let mutable refused = 0
        for _ in 1 .. 400 do
            let n = random.Next(2, 6)
            let a = Array2D.create n n "0"
            for i in 0 .. n - 1 do
                for j in i .. n - 1 do
                    let v = [| "0"; "0"; "0"; "1"; "-1"; "2"; "-2"; "1" |][random.Next 8]
                    a[i,j] <- v
                    a[j,i] <- v
            let text = Limits.jagged a |> Array.map (String.concat " ") |> String.concat ";"
            if anyOrder (rational (Limits.jagged a)) then factors text (exact "ldlt" text false)
            else
                refused <- refused + 1
                Assert.AreEqual(Ldlt.impossible, fails "ldlt" text, text)
        Assert.IsGreaterThan(10, refused)

    [<TestMethod>]
    member _.CholeskyRefuses() =
        let head = "Cholesky requires a symmetric positive-definite matrix: "
        Assert.AreEqual(head + "A is not symmetric.", fails "cholesky" "2 1;0 2")
        Assert.AreEqual(head + "A is indefinite (n₊ = 1, n₋ = 1, n₀ = 0). ldlt factors it as PᵀAP = LDLᵀ when symmetric swaps are enough; quadratic-form gives its inertia and standard form.", fails "cholesky" "1 2;2 1")
        Assert.AreEqual(head + "A is positive semidefinite but singular (n₊ = 1, n₋ = 0, n₀ = 1). ldlt factors it as PᵀAP = LDLᵀ; quadratic-form gives its inertia.",
                        fails "cholesky" "1 1;1 1")
        Assert.AreEqual(head + "A is negative definite (n₊ = 0, n₋ = 2, n₀ = 0). ldlt factors it as PᵀAP = LDLᵀ; quadratic-form gives its inertia and standard form.", fails "cholesky" "-2 1;1 -2")
        Assert.AreEqual(head + "A is negative semidefinite (n₊ = 0, n₋ = 1, n₀ = 1). ldlt factors it as PᵀAP = LDLᵀ; quadratic-form gives its inertia and standard form.", fails "cholesky" "-1 0;0 0")
        Assert.AreEqual(head + "A is positive semidefinite but singular (n₊ = 0, n₋ = 0, n₀ = 2). ldlt factors it as PᵀAP = LDLᵀ; quadratic-form gives its inertia.", fails "cholesky" "0 0;0 0")
        // What the messages promise: ldlt factors these (stage 3 review: [[1,2,0],[2,1,0],[0,0,3]]).
        for a in [ "1 2 0;2 1 0;0 0 3"; "1 2;2 1"; "-2 1;1 -2"; "-1 0;0 0"; "1 1;1 1"; "0 0;0 0"; "0 1;1 1" ] do
            StringAssert.Contains(fails "cholesky" a, "ldlt factors it", a)
            factors a (exact "ldlt" a false)
        // A zero first pivot: indefinite, though swaps would help LDLᵀ.
        StringAssert.StartsWith(fails "cholesky" "0 1;1 1", head + "A is indefinite")
        Assert.AreEqual("A square matrix is required.", fails "cholesky" "1 2")
        let big = Array.init 33 (fun i -> Array.init 33 (fun j -> if i = j then "1" else "0")) |> Array.map (String.concat " ") |> String.concat ";"
        Assert.AreEqual("Exact Cholesky supports at most 32 rows and 32 columns.", fails "cholesky" big)
        // Floating point keeps its message.
        Assert.AreEqual("Cholesky requires a symmetric positive-definite matrix.",
                        (Assert.Throws<ArgumentException>(fun () -> MatrixEngine.Calculate(CalculationRequest(Operation = "cholesky", A = parse "1 2;3 4")) |> ignore)).Message)

    [<TestMethod>]
    member _.StepsAndLatex() =
        let names (result: CalculationResult) = result.Steps |> Array.map (fun s -> s.Reading) |> String.concat " "
        let swapped = exact "ldlt" "0 1 2;1 0 3;2 3 1" true
        Assert.AreEqual("order eliminate eliminate eliminate L", names swapped)
        Assert.AreEqual("1 2 3;2 0 1;3 1 0", swapped.Steps[0].Snapshot.Cells |> Array.map (String.concat " ") |> String.concat ";")
        let latex step = LatexFormat.Step(step, false)
        Assert.AreEqual(@"P^{\mathsf{T}} A P\text{: the rows and columns of } A \text{ in the order } 3, 1, 2\text{, so that no zero pivot has a nonzero entry below it}", latex swapped.Steps[0])
        Assert.AreEqual(@"L\text{: unit lower triangular, } l_{rk} \text{ the multiples of the steps above; } P^{\mathsf{T}} A P = L D L^{\mathsf{T}}", latex swapped.Steps[4])
        let plain = exact "ldlt" "4 2 2;2 5 3;2 3 6" true
        Assert.AreEqual("eliminate eliminate eliminate L", names plain)
        StringAssert.EndsWith(latex plain.Steps[3], @"A = L D L^{\mathsf{T}}")
        let cholesky = exact "cholesky" "2 1;1 2" true
        Assert.AreEqual("eliminate unit cholesky", names cholesky)
        Assert.AreEqual("L = M√D: column k of M times √dₖ; √d1 = √2, √d2 = √6/2", cholesky.Steps[2].Description)
        Assert.AreEqual(@"L = M \sqrt{D}\text{: column } k \text{ of } M \text{ times } \sqrt{d_k}\text{; } \sqrt{d_1} = \sqrt{2}, \sqrt{d_2} = \frac{\sqrt{6}}{2}", latex cholesky.Steps[2])
        let options = LatexOptions()
        let report operation a result =
            LatexFormat.Report(CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = parse a, ShowSteps = true), result, options, CancellationToken.None)
        let text = report "ldlt" "0 1 2;1 0 3;2 3 1" swapped
        StringAssert.Contains(text, @"P^{\mathsf{T}} A P = \begin{bmatrix}")
        StringAssert.Contains(text, @"\arraystretch")
        StringAssert.Contains(report "cholesky" "2 1;1 2" cholesky, @"M = \begin{bmatrix}")
        // Floating-point Cholesky documents stay as they were.
        let floating = MatrixEngine.Calculate(CalculationRequest(Operation = "cholesky", A = parse "2 1;1 2"))
        Assert.DoesNotContain(@"\arraystretch", LatexFormat.Document(floating, "cholesky", ArithmeticMode.Float, options))
        // Past 256 cells: the step limit warning only.
        let big = Array.init 17 (fun i -> Array.init 17 (fun j -> if i = j then "2" elif abs (i - j) = 1 then "1" else "0")) |> Array.map (String.concat " ") |> String.concat ";"
        for operation in [ "ldlt"; "cholesky" ] do
            let result = exact operation big true
            Assert.IsEmpty(result.Steps, operation)
            Assert.AreEqual("Step limit reached (256 cells per snapshot, 150 snapshots).", String.concat "|" result.Warnings, operation)

    [<TestMethod>]
    member _.LargestSizes() =
        // ldlt 64 × 64 and Cholesky 32 × 32 (decision D6), random integer matrices, measured alone; under the parallel
        // test processes the bound only catches a hang (see BareissTests).
        let random = Random(64)
        let symmetric n diagonal =
            let a = Array2D.zeroCreate<int> n n
            for i in 0 .. n - 1 do
                for j in i .. n - 1 do
                    let v = if i = j then diagonal () else random.Next(-9, 10)
                    a[i,j] <- v
                    a[j,i] <- v
            Limits.jagged (Array2D.map string a)
        // Indefinite with zero diagonal entries (swaps needed), and positive definite (diagonally dominant).
        let indefinite = symmetric 64 (fun () -> if random.Next 4 = 0 then 0 else random.Next(-9, 10))
        let definite = symmetric 32 (fun () -> 400 + random.Next 10)
        for operation, a in [ "ldlt", indefinite; "ldlt", symmetric 64 (fun () -> 700 + random.Next 10); "cholesky", definite ] do
            let watch = Diagnostics.Stopwatch.StartNew()
            let result = MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = a))
            watch.Stop()
            Console.WriteLine($"{operation} {a.Length}: {watch.Elapsed.TotalSeconds:F2} s")
            Assert.IsLessThan(40.0, watch.Elapsed.TotalSeconds, operation)
            Assert.IsNotEmpty(result.Outputs)
