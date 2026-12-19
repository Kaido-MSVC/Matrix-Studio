namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Text.Json
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// Determinant and rank with a parameter, by cases (v0.9.0 stage 2).
[<TestClass>]
type CasesTests() =
    let token = CancellationToken.None
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let request operation (a: string[][]) steps = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = a, ShowSteps = steps)
    let run operation a = MatrixEngine.Calculate(request operation (parse a) true)
    let single (result: CalculationResult) = result.Outputs[0].Cells[0][0]
    /// "general [1, -2] 3 invertible | value 1 1 singular".
    let describe (result: CalculationResult) =
        result.Cases |> Array.map (fun item ->
            let where =
                match item.Kind with
                | "general" -> "[" + String.Join(", ", item.Excluded) + "]"
                | "value" -> item.Value
                | _ -> item.Polynomial + " (" + String.Join(", ", item.Approximate) + ")"
            $"{item.Kind} {where} {item.Outputs[0].Cells[0][0]} {item.Status}".TrimEnd())
        |> String.concat " | "
    let number (n: int) = Rational.Create(BigInteger n, BigInteger.One)
    let polynomial (c: int list) = c |> List.map number |> List.toArray |> Poly.add [| Rational.Zero |]
    let isZero (p: Rational[]) = p.Length = 1 && p[0].IsZero
    let subtract p q = Poly.add p (Poly.scale (number -1) q)
    let at (x: Rational) (p: Rational[]) = p |> Array.fold (fun acc c -> Rational.Add(Rational.Multiply(acc, x), c)) Rational.Zero

    // ---- The independent definition: every minor by cofactor expansion, no elimination ----

    let rec determinant (m: Rational[][][]) =
        if m.Length = 1 then m[0][0]
        else
            m[0] |> Array.mapi (fun j e ->
                if isZero e then e
                else
                    let minor = determinant (m[1..] |> Array.map (Array.removeAt j))
                    let term = Parametric.multiplyPolynomials e minor
                    if j % 2 = 0 then term else Poly.scale (number -1) term)
            |> Array.fold Poly.add [| Rational.Zero |]
    let rec choose k (items: int list) =
        if k = 0 then [ [] ]
        else
            match items with
            | [] -> []
            | first :: rest -> (choose (k - 1) rest |> List.map (fun tail -> first :: tail)) @ choose k rest
    let gcd p q =
        if isZero p then q elif isZero q then p
        else Poly.gcdInteger Poly.bitLimit token (Parametric.primitivePart p) (Parametric.primitivePart q) |> Array.map (fun c -> Rational.Create(c, BigInteger.One))
    /// The gcd of all minors of each order s = 1, 2, …, as long as it is not 0.
    let divisors (m: Rational[][][]) =
        let rows, columns = m.Length, m[0].Length
        [| for s in 1 .. min rows columns ->
               seq { for r in choose s [ 0 .. rows - 1 ] do
                         for c in choose s [ 0 .. columns - 1 ] do
                             determinant [| for i in r -> [| for j in c -> m[i][j] |] |] }
               |> Seq.fold gcd [| Rational.Zero |] |]
        |> Array.takeWhile (isZero >> not)
    let coprime p q = (gcd p q).Length = 1
    let divides (f: Rational[]) p = isZero p || (gcd p f).Length = f.Length

    let numericRank (m: Rational[][]) =
        let a = array2D m
        Elimination.reduce Elimination.rationalField (Trace(Elimination.rationalField, false, token)) false 0.0 (a.GetLength 1) a |> fun (_, pivots, _) -> pivots.Length

    // ---- Generators (as in the prototype) ----

    let textbook (rnd: Random) rows columns =
        let places = [| for i in 0 .. rows * columns - 1 -> i |]
        rnd.Shuffle places
        let count = rnd.Next(1, 5)
        [| for r in 0 .. rows - 1 ->
               [| for c in 0 .. columns - 1 ->
                      let constant = rnd.Next(-3, 4)
                      if Array.IndexOf(places, r * columns + c) < count then polynomial [ [| -2; -1; 1; 1; 2 |][rnd.Next 5]; constant ]
                      else polynomial [ constant ] |] |]
    let pool = [| [ 1; -1 ]; [ 1; 2 ]; [ 1; 0; -2 ]; [ 1; 0; 1 ]; [ 1; -1; -1 ]; [ 1; 0 ]; [ 1; 0; 0; -2 ]; [ 1 ]; [ 2; 1 ] |] |> Array.map polynomial
    /// L·D·R with chosen factors on the diagonal: every kind of drop in rank, with irrational and repeated roots.
    let planted (rnd: Random) rows columns =
        let r = min rows columns
        let d = Array.create r [| Rational.One |]
        for i in 0 .. r - 1 do
            d[i] <-
                if rnd.NextDouble() < 0.8 then
                    Parametric.multiplyPolynomials (if i > 0 && rnd.NextDouble() < 0.5 then d[i - 1] else [| Rational.One |]) pool[rnd.Next pool.Length]
                else [| Rational.Zero |]
        let lower n =
            [| for i in 0 .. n - 1 ->
                   [| for j in 0 .. n - 1 ->
                          if i = j then [| Rational.One |] elif j > i then [| Rational.Zero |]
                          else polynomial [ (if rnd.Next 3 = 0 then 1 else 0); rnd.Next(-1, 2) ] |] |]
        let left, right = lower rows, lower columns |> Array.transpose
        [| for i in 0 .. rows - 1 ->
               [| for j in 0 .. columns - 1 ->
                      [ 0 .. r - 1 ]
                      |> List.map (fun k ->
                          let a, b, c = left[i][k], d[k], right[k][j]
                          Parametric.multiplyPolynomials (Parametric.multiplyPolynomials a b) c)
                      |> List.fold Poly.add [| Rational.Zero |] |] |]

    let points = [| yield! [ for i in -6 .. 6 -> number i ]; yield Rational.Create(1I, 2I); yield Rational.Create(-1I, 2I); yield Rational.Create(3I, 2I) |]

    /// The rank against the gcd of all minors at the roots of every factor, and against numbers put in. Returns the
    /// numbers of special factors and of points checked.
    let check (m: Rational[][][]) =
        let text = m |> Array.map (Array.map (Parametric.polynomialText "k"))
        let shown = text |> Array.map (String.concat " ") |> String.concat ";"
        let d = divisors m
        let general = d.Length
        let a = array2D m
        // What the minors say about every factor of the last divisor.
        let factors = if general = 0 || d[general - 1].Length = 1 then [||] else Parametric.factors token (Parametric.primitivePart d[general - 1]) |> Array.map fst
        let expected =
            [| for f in factors ->
                   let p = f |> Array.map (fun c -> Rational.Create(c, BigInteger.One))
                   let rank = d |> Array.takeWhile (coprime p) |> Array.length
                   for s in rank + 1 .. general do Assert.IsTrue(divides p d[s - 1], shown)
                   Assert.AreEqual([ rank ], CaseAnalysis.rankAtRoots token a f |> List.map snd, shown)
                   f, rank |]
        if text |> Array.exists (Array.exists (fun cell -> cell.Contains 'k')) |> not then 0, 0
        else
            // Polynomials above the input limit (degree 4) only reach the analysis directly.
            let result = CaseAnalysis.rank token true 10 "k" a
            let cases = if isNull result.Cases then [||] else result.Cases
            let generalRank = if isNull result.Cases then single result else cases[0].Outputs[0].Cells[0][0]
            Assert.AreEqual(string general, generalRank, shown)
            // Every factor with a real root, and nothing else: one case for each root, or one for the polynomial.
            let mutable listed = 0
            for f, rank in expected do
                let name = Parametric.integerText "k" f
                let find (value: string) =
                    listed <- listed + 1
                    let item = cases |> Array.find (fun item -> item.Value = value || item.Polynomial = value)
                    Assert.AreEqual(string rank, item.Outputs[0].Cells[0][0], shown)
                    item
                match f with
                | [| p; q |] -> find (string (Rational.Create(-q, p))) |> ignore
                | [| p; q; r |] when (q * q - 4I * p * r).Sign > 0 ->
                    let s, root = Poly.squareFreeInteger (q * q - 4I * p * r)
                    for s in [ s; -s ] do find (Radical.format (Radical.create root (Rational.Create(-q, 2I * p)) (Rational.Create(s, 2I * p)))) |> ignore
                | [| _; _; _ |] -> Assert.IsTrue(Array.contains $"{name} has no real root, so it is never 0 for real k." result.Warnings, shown)
                | _ -> Assert.AreNotEqual(0, (find name).Approximate.Length, shown)
            Assert.AreEqual((if cases.Length = 0 then 0 else cases.Length - 1), listed, shown)
            // Numbers put in.
            for x in points do
                let want = numericRank (m |> Array.map (Array.map (at x)))
                let item = cases |> Array.tryFind (fun item -> item.Value = string x)
                Assert.AreEqual(string want, (match item with Some item -> item.Outputs[0].Cells[0][0] | None -> generalRank), $"{shown} at {x}")
            if m.Length = m[0].Length then
                let value = determinant m
                let result = CaseAnalysis.determinant token true "k" a
                Assert.AreEqual(Parametric.polynomialText "k" value, single result, shown)
                // The product reads back to the same polynomial.
                if not (isNull result.Outputs[0].Factors) then
                    match Expression.tryProduct result.Outputs[0].Factors[0] with
                    | Some ("k", back) -> Assert.AreEqual(Parametric.polynomialText "k" value, Parametric.polynomialText "k" back.Numerator, shown)
                    | _ -> Assert.Fail shown
            expected.Length, points.Length

    [<TestMethod>]
    member _.AgreesWithAllMinorsAndSubstitution() =
        let rnd = Random 20261219
        let mutable problems, special, values = 0, 0, 0
        for make, count in [ textbook, 1500; planted, 1000 ] do
            for _ in 1 .. count do
                let found, checkedPoints = check (make rnd (rnd.Next(2, 5)) (rnd.Next(2, 5)))
                problems <- problems + 1
                special <- special + found
                values <- values + checkedPoints
        Console.WriteLine $"{problems} matrices, {special} special factors, {values} values put in"
        Assert.IsGreaterThan(1000, special)

    [<TestMethod>]
    member _.Cases() =
        for a, expected in
            [ "k 1 1;1 k 1;1 1 k", "general [1, -2] 3 invertible | value 1 1 singular | value -2 2 singular"
              "k 1;1 k-1", "general [(1+√5)/2, (1-√5)/2] 2 invertible | value (1+√5)/2 1 singular | value (1-√5)/2 1 singular"
              "k 1 1;1 k 0;0 1 k", "general [k^3-k+1] 3 invertible | roots k^3-k+1 (-1.324717957) 2 singular"
              "k 1 0;-1 k 0;0 0 k-3", "general [3] 3 invertible | value 3 2 singular"
              "1 k k^2;k 1 k", "general [1, -1] 2 | value 1 1 | value -1 1"
              // Singular for every value; a rational, an irrational and a cubic value in their order.
              "k k;k k", "general [0] 1 singular | value 0 0 singular"
              "k^2-2 0 0;0 2k-1 0;0 0 k^3-2", "general [√2, 1/2, -√2, k^3-2] 3 invertible | value √2 2 singular | value 1/2 2 singular | value -√2 2 singular | roots k^3-2 (1.25992105) 2 singular" ] do
            let result = run "rank" a
            Assert.AreEqual(expected, describe result, a)
            Assert.AreEqual(("depends-on-parameter", 0), (result.Status, result.Outputs.Length), a)
        Assert.AreSequenceEqual([| "k^2+1 has no real root, so it is never 0 for real k." |], (run "rank" "k 1 0;-1 k 0;0 0 k-3").Warnings)
        // The pivot k+2 is 0 at −2, where the rank is 2 all the same: no case, an ordinary result.
        for a in [ "k+2 k+1;k+1 k"; "k -1;1 k" ] do
            let result = run "rank" a
            Assert.AreEqual(("2", "", true), (single result, result.Status, isNull result.Cases), a)

    [<TestMethod>]
    member _.RealRoots() =
        let roots digits (c: int list) = CaseAnalysis.realRoots token digits (c |> List.map BigInteger |> List.toArray) |> String.concat " "
        for digits, c, expected in
            [ 10, [ 1; 0; -1; -1 ], "1.324717957"
              17, [ 1; 0; 0; -2 ], "1.2599210498948732"
              1, [ 1; 0; 0; -2 ], "1"
              10, [ 1; 0; -3; 1 ], "1.532088886 0.3472963553 -1.879385242"
              10, [ 1; 0; 0; 0; 1 ], ""
              5, [ 1; 0; 0; -2000000 ], "125.99"
              3, [ 1; 0; 0; -999999 ], "100"                      // 99.99996…: the carry
              10, [ 1000000; 0; 0; -2 ], "0.0125992105"
              10, [ 1; 0; -10; 0; 1 ], "3.14626437 0.3178372452 -0.3178372452 -3.14626437" ] do   // ±√3 ± √2
            Assert.AreEqual(expected, roots digits c, $"{c}")

    [<TestMethod>]
    member _.DeterminantAndFormats() =
        for a, expanded, product in
            [ "k 1 1;1 k 1;1 1 k", "k^3-3k+2", "det(A) = (k-1)^2(k+2)"
              "k+2 k+1;k+1 0", "-k^2-2k-1", "det(A) = -(k+1)^2"
              "1/2k 1;k 2k", "k^2-k", "det(A) = k(k-1)"
              "1/2 0;0 k^2-1", "(1/2)k^2-1/2", "det(A) = (1/2)(k-1)(k+1)"
              "k 1;1 k-1", "k^2-k-1", null; "k k;k k", "0", null; "2 0;0 k", "2k", null; "k+2 k+1;k+1 k", "-1", null ] do
            let result = run "determinant" a
            Assert.AreEqual((expanded, product, true), (single result, ExactFormat.FactoredDeterminant result.Outputs[0], isNull result.Cases), a)
        let result = run "rank" "k 1 1;1 k 1;1 1 k"
        let text = MatrixFiles.FormatReport(result, "txt").ReplaceLineEndings("\n")
        Assert.Contains("\nk ≠ 1, k ≠ -2: invertible\nrank\n3\n\nk = 1: singular\nrank\n1\n", text)
        // JSON: members a case does not use are left out; older results have no Cases at all.
        use json = JsonDocument.Parse(JsonSerializer.Serialize result)
        let names (e: JsonElement) = e.EnumerateObject() |> Seq.map _.Name |> String.concat " "
        let cases = json.RootElement.GetProperty "Cases"
        Assert.AreEqual("Kind Excluded Status Outputs", names cases[0])
        Assert.AreEqual("Kind Value Status Outputs", names cases[1])
        Assert.DoesNotContain("Cases", JsonSerializer.Serialize(run "rank" "1 2;3 4"))

    [<TestMethod>]
    member _.Latex() =
        let options = LatexOptions()
        let snippet operation a = LatexFormat.Result(run operation a, operation, ArithmeticMode.Exact, options)
        Assert.Contains("k^{3} - 3k + 2 = (k - 1)^{2}(k + 2)", snippet "determinant" "k 1 1;1 k 1;1 1 k")
        Assert.Contains("= \\frac{1}{2}(k - 1)(k + 1)", snippet "determinant" "1/2 0;0 k^2-1")
        Assert.Contains("1, & k = \\frac{1 + \\sqrt{5}}{2} \\quad \\text{(singular)} \\\\", snippet "rank" "k 1;1 k-1")
        Assert.Contains("\\lambda^{3} - \\lambda + 1 = 0 \\ (\\lambda \\approx -1.324717957)", snippet "rank" "λ 1 1;1 λ 0;0 1 λ")
        Assert.Contains("% k^{2} + 1 has no real root, so it is never 0 for real k.", snippet "rank" "k 1 0;-1 k 0;0 0 k-3")
        // Every step of every kind of case has a heading.
        for operation in [ "rank"; "determinant" ] do
            for a in [ "k 1 0;-1 k 0;0 0 k-3"; "k 1 1;1 k 0;0 1 k"; "k+2 k+1;k+1 0"; "k+2 k+1;k+1 k"; "k+1 k;k 2k+3"; "k k;k k"; "k 0 0;0 1 0;0 0 k" ] do
                let request = request operation (parse a) true
                let report = LatexFormat.Report(request, MatrixEngine.Calculate request, options, token)
                Assert.Contains("\\end{document}", report)
                Assert.DoesNotContain("≠", report)
                Assert.Contains("\\end{document}", LatexFormat.Document(MatrixEngine.Calculate request, operation, ArithmeticMode.Exact, options))
        Assert.Contains("-\\frac{(k + 1)^{2}}{k + 2}", (let r = request "determinant" (parse "k+2 k+1;k+1 0") true in LatexFormat.Report(r, MatrixEngine.Calculate r, options, token)))

    /// The size limit, degree 4 everywhere: in time, or the clear refusal; and it can be cancelled.
    [<TestMethod>]
    member _.LimitsAndCancellation() =
        let rnd = Random 5
        let dense = Array.init 8 (fun _ -> Array.init 8 (fun _ -> Parametric.polynomialText "k" (polynomial [ for _ in 0 .. 4 -> rnd.Next(1, 10) ])))
        let clock = Diagnostics.Stopwatch.StartNew()
        let result = MatrixEngine.Calculate(request "determinant" dense false)
        let first = clock.Elapsed
        Assert.StartsWith("k^32", (single result).Substring((single result).IndexOf 'k'))
        let result = MatrixEngine.Calculate(request "rank" dense false)
        Console.WriteLine $"determinant {first.TotalSeconds:F1} s, both {clock.Elapsed.TotalSeconds:F1} s, {result.Warnings.Length} warnings"
        Assert.IsLessThan(60.0, clock.Elapsed.TotalSeconds)
        use source = new CancellationTokenSource(1)
        Assert.Throws<OperationCanceledException>(fun () -> MatrixEngine.Calculate(request "rank" dense true, source.Token) |> ignore) |> ignore
