namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Text.Json
open System.Text.RegularExpressions
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// quadratic-form with a parameter: where the form is definite, semidefinite or indefinite (v0.9.0 stage 5).
[<TestClass>]
type ParametricQuadraticTests() =
    let token = CancellationToken.None
    let options = LatexOptions()
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let request (a: string[][]) = CalculationRequest(Operation = "quadratic-form", Mode = ArithmeticMode.Exact, A = a, ShowSteps = true)
    let run text = MatrixEngine.Calculate(request (parse text))
    /// "(-∞, -2) indefinite | -2 positive-semidefinite | …"
    let describe (result: CalculationResult) =
        result.Cases |> Array.map (fun item -> (if item.Kind = "value" then item.Value else string item.Interval) + " " + item.Status) |> String.concat " | "
    let number (n: int) = Rational.Create(BigInteger n, BigInteger.One)
    let polynomial (c: int list) = c |> List.map number |> List.toArray |> Poly.add [| Rational.Zero |]
    let text = Parametric.polynomialText "k"
    let refusal a = (Assert.ThrowsExactly<ArgumentException>(fun () -> run a |> ignore)).Message

    /// "(1-3√5)/2" in ℚ(√d), d from the text (2 without a radical).
    let radical (cell: string) =
        let m = Regex.Match(cell, @"^\(?(-?\d+(?![\d√]))?(?:([+-]?)(\d*)√(\d+))?\)?(?:/(\d+))?$")
        Assert.IsTrue(m.Success, cell)
        let number (g: Group) missing = if g.Success && g.Value <> "" then BigInteger.Parse g.Value else missing
        let q = number m.Groups[5] 1I
        let b = if m.Groups[4].Success then number m.Groups[3] 1I * (if m.Groups[2].Value = "-" then -1I else 1I) else 0I
        Radical.create (number m.Groups[4] 2I) (Rational.Create(number m.Groups[1] 0I, q)) (Rational.Create(b, q))
    let approximate (v: Quadratic) =
        let double (r: Rational) = float r.Numerator / float r.Denominator
        double v.A + double v.B * sqrt (float v.D)

    /// The class of a symmetric matrix by elimination in ℚ(√d), without any minor: a non-zero diagonal entry gives its
    /// sign; when all are 0, a non-zero entry beside the diagonal gives one + and one −.
    let classify (m: Quadratic[,]) =
        let d = m[0,0].D
        let sign (v: Quadratic) = Radical.sign v.A v.B v.D
        let mutable a = m
        let mutable plus, minus, zero = 0, 0, 0
        let without (indices: int list) (b: Quadratic[,]) =
            let keep = [| for i in 0 .. b.GetLength 0 - 1 do if not (List.contains i indices) then yield i |]
            Array2D.init keep.Length keep.Length (fun r c -> b[keep[r],keep[c]])
        while a.GetLength 0 > 0 do
            let n = a.GetLength 0
            match Seq.tryFind (fun i -> sign a[i,i] <> 0) (seq { 0 .. n - 1 }) with
            | Some p ->
                if sign a[p,p] > 0 then plus <- plus + 1 else minus <- minus + 1
                let b = a
                a <- Array2D.init n n (fun i j -> Radical.subtract b[i,j] (Radical.divide (Radical.multiply b[i,p] b[p,j]) b[p,p])) |> without [ p ]
            | None ->
                match Seq.tryFind (fun (i, j) -> sign a[i,j] <> 0) (seq { for i in 0 .. n - 1 do for j in 0 .. i - 1 -> i, j }) with
                | None ->
                    zero <- zero + n
                    a <- Array2D.zeroCreate 0 0
                | Some (p, q) ->
                    plus <- plus + 1
                    minus <- minus + 1
                    let b = a
                    // The block [0 h; h 0]: its inverse is [0 1/h; 1/h 0].
                    a <- Array2D.init n n (fun i j ->
                            let cross = Radical.add (Radical.multiply b[i,p] b[q,j]) (Radical.multiply b[i,q] b[p,j])
                            Radical.subtract b[i,j] (Radical.divide cross b[p,q])) |> without [ p; q ]
        ignore d
        match plus, minus, zero with
        | 0, 0, _ -> "zero"
        | _, 0, 0 -> "positive-definite"
        | _, 0, _ -> "positive-semidefinite"
        | 0, _, 0 -> "negative-definite"
        | 0, _, _ -> "negative-semidefinite"
        | _ -> "indefinite"

    [<TestMethod>]
    member _.TextbookCases() =
        Assert.AreEqual("(-∞, -2) indefinite | -2 positive-semidefinite | (-2, 2) positive-definite | 2 positive-semidefinite | (2, ∞) indefinite", describe (run "1 k;k 4"))
        Assert.AreEqual("(-∞, -4/5) indefinite | -4/5 positive-semidefinite | (-4/5, 0) positive-definite | 0 positive-semidefinite | (0, ∞) indefinite",
                        describe (run "1 k -1;k 1 2;-1 2 5"))
        Assert.AreEqual("(-∞, (1-√5)/2) negative-definite | (1-√5)/2 negative-semidefinite | ((1-√5)/2, (1+√5)/2) indefinite | (1+√5)/2 positive-semidefinite | ((1+√5)/2, ∞) positive-definite",
                        describe (run "k 1;1 k-1"))
        // One class for every value.
        for a, status in [ "k 1;1 -k", "indefinite"; "k^2+1 k;k 2", "positive-definite"; "-k^2-1 k;k -2", "negative-definite"; "k^2 k;k 1", "positive-semidefinite" ] do
            let result = run a
            Assert.AreEqual(status, result.Status)
            Assert.AreEqual("(-∞, ∞) " + status, describe result)
        // The leading minors 1, 0, 0 never decide; a closed end.
        Assert.AreEqual("(-∞, 1) indefinite | [1, ∞) positive-semidefinite", describe (run "1 1 1;1 1 1;1 1 k"))
        // Leading minors 0, 0 at k = 0 say nothing: the form is −y² there.
        Assert.AreEqual("(-∞, 0) negative-definite | 0 negative-semidefinite | (0, ∞) indefinite", describe (run "k 0;0 -1"))
        // A point where the form is 0, and a double root that leaves the class as it is on both sides.
        Assert.AreEqual("(-∞, 0) negative-definite | 0 zero | (0, ∞) positive-definite", describe (run "k"))
        Assert.AreEqual("(-∞, 0) positive-definite | 0 positive-semidefinite | (0, ∞) positive-definite", describe (run "k^2 0;0 1"))
        // Δ₁ is 0 for every value but det(A) is not.
        Assert.AreEqual("(-∞, 0) indefinite | 0 zero | (0, ∞) indefinite", describe (run "0 k;k 0"))
        // A = Aᵀ is not needed: the symmetric part, with the warning of v0.7.0.
        let result = run "k 3;1 k"
        Assert.AreEqual("A is not symmetric; the quadratic form uses (A + Aᵀ)/2.", result.Warnings[0])
        Assert.AreEqual(describe (run "k 2;2 k"), describe result)
        // Roots of higher degree: refused, without approximate ends. No real root is no obstacle.
        Assert.AreEqual("Not supported: the principal minor Δ3 has a factor k^3+k^2-2k-1 whose real roots are neither rational nor of the form a+b√d, so the intervals have no exact ends. Give the parameter a value instead.",
                        refusal "k 1 0;1 k 1;0 1 k+1")
        Assert.AreEqual("positive-definite", (run "k^4+1 0;0 1").Status)
        Assert.AreEqual("With a parameter, quadratic-form takes at most 6 rows and 6 columns: it may need all 2^n-1 principal minors.",
                        refusal (String.Join(";", Array.create 7 "k 0 0 0 0 0 0")))
        Assert.Contains("square", refusal "k 1")

    [<TestMethod>]
    member _.Formats() =
        let result = run "k 1;1 k-1"
        let report = MatrixFiles.FormatReport(result, "txt")
        Assert.Contains("k ∈ ((1-√5)/2, (1+√5)/2): indefinite", report)
        Assert.Contains("k = (1+√5)/2: positive-semidefinite", report)
        Assert.Contains("positive-definite for k ∈ ((1+√5)/2, ∞)", report)
        for a, positive in [ "k 1;1 -k", "positive-definite for no real k"; "k^2+1 k;k 2", "positive-definite for every real k"
                             "k^2-1 0;0 1", "positive-definite for k ∈ (-∞, -1) ∪ (1, ∞)" ] do
            Assert.AreEqual(positive, (ExactFormat.DefiniteSummary(run a))[0])
        use json = JsonDocument.Parse(MatrixFiles.FormatReport(result, "json"))
        let cases = json.RootElement.GetProperty "Cases"
        let first, second = cases[0], cases[1]
        let names (e: JsonElement) = e.EnumerateObject() |> Seq.map _.Name |> String.concat " "
        Assert.AreEqual("Kind Interval Status Outputs", names first)
        Assert.AreEqual("Kind Value Status Outputs", names second)
        Assert.AreEqual("""{"Lower":"-∞","Upper":"(1-√5)/2","LowerClosed":false,"UpperClosed":false}""",
                        Regex.Unescape(Regex.Replace((first.GetProperty "Interval").GetRawText(), @"\s", "")))
        // Other results by cases have no Interval.
        let solved = MatrixEngine.Calculate(CalculationRequest(Operation = "rank", Mode = ArithmeticMode.Exact, A = parse "1 k;k 1"))
        Assert.DoesNotContain("Interval", MatrixFiles.FormatReport(solved, "json"))
        let latex = LatexFormat.Document(result, "quadratic-form", ArithmeticMode.Exact, options)
        Assert.Contains("\\text{positive definite}, & k \\in \\left(\\frac{1 + \\sqrt{5}}{2}, \\infty\\right)", latex)
        Assert.Contains("Positive definite for $k \\in \\left(", latex)
        // One class on the whole line is said in words, in every format.
        let request = CalculationRequest(Operation = "quadratic-form", Mode = ArithmeticMode.Exact, ShowSteps = true, A = parse "k 1;1 -k")
        let always = MatrixEngine.Calculate request
        Assert.Contains("every real k: indefinite", MatrixFiles.FormatReport(always, "txt"))
        let document = LatexFormat.Report(request, always, options, Threading.CancellationToken.None)
        Assert.Contains("The result is the same for every real $k$.", document)
        Assert.Contains("\\text{ is indefinite for every real } k", document)
        Assert.DoesNotContain("Status:", document)
        Assert.DoesNotContain("(-\\infty, \\infty)", document)
        Assert.Contains("k \\in [1, \\infty)", LatexFormat.Result(run "1 1 1;1 1 1;1 1 k", "quadratic-form", ArithmeticMode.Exact, options))
        // The steps: every principal minor at an end, and the table.
        let steps = result.Steps |> Array.map _.Reading
        Assert.AreSequenceEqual([| "leading-minors"; "minor-roots"; "minor-roots"; "sign-table"; "endpoint"; "endpoint"; "regions" |], steps)
        Assert.HasCount(6, result.Steps[4].Terminal)

    /// Every interval and end against an elimination without minors, the operation without a parameter and eigenvalues.
    [<TestMethod>]
    member _.AgreesWithEliminationAndEigenvalues() =
        let rnd = Random 20261221
        let small limit = rnd.Next(-limit, limit + 1)
        let linear () = polynomial [ small 2; small 4 ]
        let symmetric n entry =
            let a = Array2D.create n n [| Rational.Zero |]
            for i in 0 .. n - 1 do
                for j in 0 .. i do
                    a[i,j] <- entry i j
                    a[j,i] <- a[i,j]
            a
        /// UᵀDU with U upper triangular and 1 on its diagonal: Δₖ = d₁…dₖ, so the roots are known kinds.
        let planted n =
            let factor () =
                match rnd.Next 6 with
                | 0 -> polynomial [ small 4 ]
                | 1 -> polynomial [ 1; 0; -rnd.Next(1, 8) ]
                | 2 -> polynomial [ 1; small 3; small 3 ]
                | _ -> linear ()
            let d = Array.init n (fun _ -> factor ())
            let u = Array2D.init n n (fun i j -> if i = j then 1 elif i < j then small 2 else 0)
            symmetric n (fun i j ->
                Seq.init n (fun t -> Poly.scale (number (u[t,i] * u[t,j])) d[t]) |> Seq.fold Poly.add [| Rational.Zero |])
        /// BᵀB or the like with rank below n: f·vvᵀ + g·wwᵀ.
        let singular n =
            let v, w = Array.init n (fun _ -> small 2), Array.init n (fun _ -> small 1)
            let f, g = linear (), (if rnd.Next 2 = 0 then linear () else [| Rational.Zero |])
            symmetric n (fun i j -> Poly.add (Poly.scale (number (v[i] * v[j])) f) (Poly.scale (number (w[i] * w[j])) g))
        let at (x: Quadratic) (p: Rational[]) =
            p |> Array.fold (fun sum c -> Radical.add (Radical.multiply sum x) (Radical.ofRational x.D c)) (Radical.ofRational x.D Rational.Zero)
        let mutable solved, refused, inside, ends, irrational, eigen = 0, 0, 0, 0, 0, 0
        let classes = Collections.Generic.HashSet<string>()
        for round in 1 .. 600 do
            let n = rnd.Next(1, 5)
            let a =
                match round % 4 with
                | 0 -> symmetric (min n 3) (fun _ _ -> linear ())
                | 1 -> singular (max n 2)
                | _ -> planted n
            let cells = Array.init (a.GetLength 0) (fun i -> Array.init (a.GetLength 0) (fun j -> text a[i,j]))
            if cells |> Array.exists (Array.exists _.Contains('k')) then
                let name = cells |> Array.map (String.concat " ") |> String.concat "; "
                let input = request cells
                match (try Some (MatrixEngine.Calculate input) with :? ArgumentException as e when e.Message.StartsWith "Not supported: " -> None) with
                | None ->
                    // The leading minors of planted forms have known roots, so only a determinant 0, where all minors count, excuses one.
                    if round % 4 >= 2 then Assert.AreEqual("0", text (CaseAnalysis.determinantOf token a), name)
                    refused <- refused + 1
                | Some result ->
                    solved <- solved + 1
                    // The cases cover the line once, from −∞ to ∞, and neighbours differ.
                    let bounds =
                        result.Cases |> Array.map (fun item ->
                            if item.Kind = "value" then item.Value, true, item.Value, true
                            else item.Interval.Lower, item.Interval.LowerClosed, item.Interval.Upper, item.Interval.UpperClosed)
                    let low, lowClosed, _, _ = bounds[0]
                    let _, _, high, highClosed = Array.last bounds
                    Assert.IsTrue((low = "-∞" && not lowClosed && high = "∞" && not highClosed), name)
                    for (_, _, upper, closed), (lower, next, _, _) in Array.pairwise bounds do
                        Assert.IsTrue((upper = lower && closed <> next), name)
                    for x, y in Array.pairwise result.Cases do Assert.AreNotEqual(x.Status, y.Status, name)
                    let check (item: ParameterCase) (x: Quadratic) =
                        Assert.AreEqual(item.Status, classify (Array2D.map (at x) a), $"{name} at {Radical.format x}")
                    for item, (lower, lowerClosed, upper, upperClosed) in Array.zip result.Cases bounds do
                        classes.Add item.Status |> ignore
                        for cell, closed in [ lower, lowerClosed; upper, upperClosed ] do
                            if closed then
                                let x = radical cell
                                check item x
                                ends <- ends + 1
                                if not x.B.IsZero then irrational <- irrational + 1
                        if item.Kind = "interval" then
                            let low = if lower = "-∞" then (if upper = "∞" then -9.0 else approximate (radical upper) - 9.0) else approximate (radical lower)
                            let high = if upper = "∞" then low + 9.0 else approximate (radical upper)
                            for _ in 1 .. 4 do
                                let x = low + (high - low) * (0.05 + 0.9 * rnd.NextDouble())
                                let k = Rational.Create(BigInteger(Math.Round(x * 10000.0)), 10000I)
                                let value = float k.Numerator / float k.Denominator
                                if value > low && value < high then
                                    check item (Radical.ofRational 2I k)
                                    inside <- inside + 1
                                    // The operation without a parameter, exactly and from the eigenvalues.
                                    let numbers = cells |> Array.map (Array.map (fun _ -> ""))
                                    for i in 0 .. numbers.Length - 1 do
                                        for j in 0 .. numbers.Length - 1 do numbers[i][j] <- string (at (Radical.ofRational 2I k) a[i,j]).A
                                    let exact = MatrixEngine.Calculate(CalculationRequest(Operation = "quadratic-form", Mode = ArithmeticMode.Exact, A = numbers))
                                    Assert.AreEqual(item.Status, exact.Status, name)
                                    let floating = MatrixEngine.Calculate(CalculationRequest(Operation = "quadratic-form", Mode = ArithmeticMode.Float, A = numbers))
                                    // Close to the tolerance the eigenvalues say so themselves.
                                    if floating.Warnings.Length = 0 then
                                        Assert.AreEqual(item.Status, floating.Status, name)
                                        eigen <- eigen + 1
                    let report = LatexFormat.Report(input, result, options, token)
                    Assert.Contains("\\end{document}", report)
                    for c in report do Assert.IsTrue(c < '\128', name)
                    // Every minor that counts has its row, in one table or several.
                    let order = cells.Length
                    let rows = result.Steps |> Array.filter (fun s -> s.Reading = "sign-table") |> Array.sumBy (fun s -> s.Terminal.Length - 2)
                    Assert.AreEqual((if result.Outputs[0].Cells[order - 1][0] = "0" then (1 <<< order) - 1 else order), rows, name)
        Console.WriteLine $"{solved} forms, {refused} refused; {inside} values inside intervals ({eigen} also by eigenvalues), {ends} ends ({irrational} irrational)"
        Assert.IsTrue(solved > 400 && irrational > 50 && classes.Count = 6, String.Join(" ", classes))

    /// The largest size stays quick.
    [<TestMethod>]
    member _.LargestOrder() =
        let rnd = Random 7
        let d = [| "k"; "k-1"; "k+2"; "k^2+1"; "k^2-2"; "k-3" |] |> Array.map (fun cell -> (Expression.parseParametric cell).Numerator)
        let u = Array2D.init 6 6 (fun i j -> if i = j then 1 elif i < j then rnd.Next(-2, 3) else 0)
        let a = Array.init 6 (fun i -> Array.init 6 (fun j ->
                    Seq.init 6 (fun t -> Poly.scale (number (u[t,i] * u[t,j])) d[t]) |> Seq.fold Poly.add [| Rational.Zero |] |> text))
        let clock = Diagnostics.Stopwatch.StartNew()
        let result = MatrixEngine.Calculate(request a)
        Console.WriteLine $"6 x 6: {clock.Elapsed.TotalSeconds:F2} s, {result.Cases.Length} cases"
        Assert.AreEqual("(3, ∞) positive-definite", (describe result).Split(" | ") |> Array.last)
        Assert.HasCount(126, (result.Steps |> Array.find (fun s -> s.Reading = "endpoint")).Terminal)
