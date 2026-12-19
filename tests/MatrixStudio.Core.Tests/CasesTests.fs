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

    let numericRankOf (field: Field<'T>) (m: 'T[][]) =
        let a = array2D m
        let _, pivots, _ = Elimination.reduce field (Trace(field, false, token)) false 0.0 (a.GetLength 1) a
        pivots.Length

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

    /// What does not fit at \scriptsize: a matrix in blocks of columns, a formula in lines, nothing scaled or lost.
    [<TestMethod>]
    member _.WideResultsAreBrokenInLatex() =
        let options = LatexOptions()
        let document operation (a: string) =
            let result = run operation a
            result, LatexFormat.Document(result, operation, ArithmeticMode.Exact, options)
        let count (part: string) (text: string) = text.Split(part).Length - 1
        let unscaled (text: string) =
            Assert.DoesNotContain("\\resizebox", text)
            Assert.DoesNotContain("{graphicx}", text)
        let result, text = document "inverse" "k 1 0 2 0;1 k 1 0 1;0 1 k 1 0;2 0 1 k 1;0 1 0 1 k+1"
        unscaled text
        // The blocks of A⁻¹ follow one another from column 1 to 5.
        let inverse = result.Cases |> Array.tryHead |> Option.map (fun item -> item.Outputs[0]) |> Option.defaultWith (fun () -> result.Outputs[0])
        Assert.AreEqual(5, inverse.Cells[0].Length)
        let ranges =
            Text.RegularExpressions.Regex.Matches(text, @"\\noindent Columns? (\d)(?:--(\d))?")
            |> Seq.map (fun m -> int m.Groups[1].Value, int (if m.Groups[2].Success then m.Groups[2].Value else m.Groups[1].Value)) |> Array.ofSeq
        Assert.IsGreaterThan(1, ranges.Length)
        let first = ranges |> Array.takeWhile (fun (a, _) -> a = 1) |> Array.length
        Assert.AreEqual(1, first)
        let blocks = ranges |> Array.takeWhile (fun (_, b) -> b < 5) |> Array.length |> fun n -> ranges[.. n]
        for (_, b), (a, _) in Array.pairwise blocks do Assert.AreEqual(b + 1, a)
        Assert.AreEqual(5, snd blocks[blocks.Length - 1])
        // A long determinant in lines that start with a sign, and the same terms as in the snippet.
        let result, text = document "determinant" "k 1 0 0 0 0 0 1;1 k 1 0 0 0 0 0;0 1 k 1 0 0 0 0;0 0 1 k 1 0 0 0;0 0 0 1 k 1 0 0;0 0 0 0 1 k 1 0;0 0 0 0 0 1 k 1;1 0 0 0 0 0 1 k+1"
        unscaled text
        Assert.Contains("\\begin{aligned}", text)
        let terms (text: string) = count "k^{" text
        Assert.IsGreaterThan(3, terms (LatexFormat.Result(result, "determinant", ArithmeticMode.Exact, options)))
        let squeeze (text: string) = text.Replace("{} ", "").Replace("\\quad ", "").Replace(" \\\\\n", " ").Replace("&", "").Replace(" ", "")
        for length in [ 12; 40; 90 ] do
            let formula = String.Join(" - ", [ for i in length .. -1 .. 2 -> $"{i}k^{{{i}}}" ])
            let lines = LatexFit.wrap 340.0 formula
            Assert.IsTrue(lines |> List.forall (fun line -> LatexFit.width line <= 345.0), $"{length}")
            Assert.AreEqual(squeeze formula, squeeze (String.Join(" ", lines)))
        // The bar of an augmented matrix stays between its blocks, and a table repeats its first column.
        let wide = String('9', 30)
        let body spec = $"\\left[\\begin{{array}}{{{spec}}}\n" + String.Join(" & ", Array.create 6 wide) + "\n\\end{array}\\right]"
        let bar, scaled = LatexFit.displayParameter (body "ccccc|c")
        Assert.IsFalse scaled
        Assert.AreEqual(1, count "|" (bar.Replace("{@{}", "")), bar)
        let table, _ = LatexFit.displayParameter ("\\begin{array}{c|ccccc}\n" + String.Join(" & ", Array.append [| "k" |] (Array.create 5 wide)) + "\n\\end{array}")
        let pieces = count "\\noindent" table
        Assert.IsGreaterThan(1, pieces)
        Assert.AreEqual(pieces, count "\nk & " table)
        // What fits is the same as before v0.9.0.
        let small = "\\begin{bmatrix}\n1 & 2\n\\end{bmatrix}"
        Assert.AreEqual(LatexFit.display small, LatexFit.displayParameter small)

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

    // ---- Stage 3: systems, echelon forms, inverses ----

    /// Every linear and quadratic factor is split off, also where double approximations could not tell the roots apart.
    [<TestMethod>]
    member _.QuadraticFactorsAreComplete() =
        let rnd = Random 31
        let irreducibleQuadratic size =
            let rec next () =
                let a, b, c = BigInteger(rnd.Next(1, 4)), BigInteger(rnd.NextInt64(-size, size)), BigInteger(rnd.NextInt64(-size, size))
                let d = b * b - 4I * a * c
                let root = if d.Sign > 0 then Poly.isqrt d else 0I
                if (d.Sign > 0 && root * root = d) || c.IsZero || d.IsZero then next ()
                else Parametric.primitivePart ([| a; b; c |] |> Array.map (fun v -> Rational.Create(v, 1I)))
            next ()
        // x³ + 2 and x⁵ − 6x + 3 (Eisenstein) with the variable shifted have no factors of their own.
        let irreducible (shift: int) (c: int list) =
            (([| Rational.Zero |], c) ||> List.fold (fun acc v -> Poly.add (Parametric.multiplyPolynomials acc (polynomial [ 1; shift ])) (polynomial [ v ])))
            |> Parametric.primitivePart
        let mutable count = 0
        for round in 1 .. 200 do
            let size = [| 5L; 1000L; 1_000_000_000_000L |][round % 3]
            let quadratics = [ for _ in 1 .. rnd.Next(1, 5) -> irreducibleQuadratic size ] |> List.distinct
            // Two nearly equal pairs of roots.
            let close = Parametric.primitivePart (polynomial [ 1_000_000; 0; -2_000_001 ]), Parametric.primitivePart (polynomial [ 1_000_000; 0; -2_000_003 ])
            let quadratics = (if round % 5 = 0 then [ fst close; snd close ] else []) @ quadratics |> List.distinct
            let others = [ irreducible (rnd.Next(-3, 4)) [ 1; 0; 0; 2 ]; irreducible (rnd.Next(-3, 4)) [ 1; 0; 0; 0; -6; 3 ] ] |> List.take (rnd.Next 3)
            let powers = quadratics |> List.map (fun q -> q, 1 + rnd.Next 2)
            let product =
                (powers |> List.collect (fun (q, e) -> List.replicate e q)) @ others @ [ [| 1I; -3I |] ]
                |> List.fold Poly.multiplyInteger [| 1I |]
            let found = Parametric.factors token product
            for q, e in powers do
                Assert.IsTrue(found |> Array.exists (fun (f, m) -> m = e && f.AsSpan().SequenceEqual(ReadOnlySpan q)), Parametric.integerText "k" q)
                count <- count + 1
            let back = found |> Array.collect (fun (f, m) -> Array.replicate m f) |> Array.fold Poly.multiplyInteger [| 1I |]
            Assert.AreSequenceEqual(product, back)
        Console.WriteLine $"{count} quadratic factors"

    /// rref, ref, solve and inverse against their definitions: at 125 rational values, and exactly in ℚ(√d) at the
    /// irrational ones; the list of special values against the gcd of all minors.
    [<TestMethod>]
    member _.FormulasAgreeWithTheirDefinitions() =
        let rnd = Random 20261220
        let values = [| for d in 1 .. 5 do for n in -12 .. 12 -> Rational.Create(BigInteger n, BigInteger d) |] |> Array.distinct
        let rational = Elimination.rationalField
        let one, zero = Rational.One, Rational.Zero
        let read (cell: string) =
            match Expression.tryResult cell with
            | Some (_, f) -> f
            | None -> Parametric.constant (Rational.Parse cell)
        /// "(1-3√5)/2" in ℚ(√d).
        let radical (d: BigInteger) (cell: string) =
            let m = Text.RegularExpressions.Regex.Match(cell, @"^\(?(-?\d+(?![\d√]))?(?:([+-]?)(\d*)√(\d+))?\)?(?:/(\d+))?$")
            Assert.IsTrue(m.Success && (not m.Groups[4].Success || BigInteger.Parse m.Groups[4].Value = d), cell)
            let number (g: Text.RegularExpressions.Group) missing = if g.Success && g.Value <> "" then BigInteger.Parse g.Value else missing
            let q = number m.Groups[5] 1I
            let b = if m.Groups[4].Success then number m.Groups[3] 1I * (if m.Groups[2].Value = "-" then -1I else 1I) else 0I
            Radical.create d (Rational.Create(number m.Groups[1] 0I, q)) (Rational.Create(b, q))
        /// p(x) and f(x) in any field.
        let valueOf (field: Field<'T>) (lift: Rational -> 'T) x (p: Rational[]) = p |> Array.fold (fun acc c -> field.Add (field.Multiply acc x) (lift c)) field.Zero
        let isNull' (field: Field<'T>) v = field.Score v = 0.0
        let equal (field: Field<'T>) u v = isNull' field (field.Subtract u v)
        let times (field: Field<'T>) (x: 'T[][]) (y: 'T[][]) =
            x |> Array.map (fun row -> [| for c in 0 .. y[0].Length - 1 -> Seq.fold2 (fun sum u (v: 'T[]) -> field.Add sum (field.Multiply u v[c])) field.Zero row y |])
        let same (field: Field<'T>) (x: 'T[][]) (y: 'T[][]) = x.Length = y.Length && Array.forall2 (Array.forall2 (equal field)) x y
        /// m is the RREF of a (an echelon form when not reduced), by definition: its shape, as many rows as the rank, and every row of a a
        /// combination of them with the coefficients its pivot columns give.
        let isEchelon (field: Field<'T>) reduced (a: 'T[][]) (m: 'T[][]) rank =
            let pivots = m |> Array.map (Array.tryFindIndex (isNull' field >> not)) |> Array.takeWhile Option.isSome |> Array.map Option.get
            let shape =
                pivots.Length = rank && m[rank..] |> Array.forall (Array.forall (isNull' field))
                && pivots |> Seq.pairwise |> Seq.forall (fun (i, j) -> i < j)
                && (not reduced || pivots |> Array.indexed |> Array.forall (fun (r, c) -> m |> Array.indexed |> Array.forall (fun (i, row) -> equal field row[c] (if i = r then field.One else field.Zero))))
            let combination (row: 'T[]) =
                let rest = Array.copy row
                for r in 0 .. rank - 1 do
                    let row, pivot = m[r], pivots[r]
                    let multiple = field.Divide (rest[pivot]) (row[pivot])
                    for c in 0 .. rest.Length - 1 do rest[c] <- field.Subtract (rest[c]) (field.Multiply multiple (row[c]))
                rest |> Array.forall (isNull' field)
            shape && Array.forall combination a
        let mutable problems, special, irrational, points, rootCases, sameRank, silent, missed = 0, 0, 0, 0, 0, 0, 0, 0
        let counts = Collections.Generic.Dictionary<string, int>()
        for round in 1 .. 3600 do
            let operation = [| "solve"; "rref"; "inverse"; "ref"; "solve"; "rref"; "null-space"; "independence"; "null-space" |][round % 9]
            counts[operation] <- 1 + (match counts.TryGetValue operation with | true, n -> n | _ -> 0)
            let rows = rnd.Next(1, 4)
            let columns = if operation = "inverse" then rows else rnd.Next(1, 5)
            let a = if round % 3 = 0 then planted rnd rows columns else textbook rnd rows columns
            let b =
                match operation with
                | "solve" ->
                    // A third of them with a right side in the column space.
                    if rnd.Next 3 = 0 then
                        a |> Array.map (fun row -> [| Seq.fold Poly.add [| zero |] row |])
                    else Array.init rows (fun _ -> [| polynomial [ (if rnd.Next 3 = 0 then rnd.Next(-2, 3) else 0); rnd.Next(-3, 4) ] |])
                | "inverse" -> Array.init rows (fun i -> Array.init rows (fun j -> [| (if i = j then one else zero) |]))
                | _ -> null
            let whole = if isNull b then a else Array.map2 Array.append a b
            let dA, dW = divisors a, divisors whole
            let shown = operation + " " + (whole |> Array.map (Array.map (Parametric.polynomialText "k") >> String.concat " ") |> String.concat ";")
            if operation = "inverse" && dA.Length < rows then
                let error = Assert.ThrowsExactly<ArgumentException>(fun () ->
                    CaseAnalysis.formulas token false 10 "k" operation (fun _ m -> m) (array2D a) (array2D b) |> ignore)
                Assert.AreEqual("The matrix is singular.", error.Message)
            else
                problems <- problems + 1
                let result = CaseAnalysis.formulas token (round % 2 = 0) 10 "k" operation (fun _ m -> m) (array2D a) (if isNull b then null else array2D b)
                let cases = if isNull result.Cases then [||] else result.Cases
                let outputs (item: ParameterCase option) = match item with Some item -> item.Outputs | None -> (if cases.Length = 0 then result.Outputs else cases[0].Outputs)
                let statusOf (item: ParameterCase option) = match item with Some item -> item.Status | None -> (if cases.Length = 0 then result.Status else cases[0].Status)
                let rankAt (d: Rational[][]) p = d |> Array.takeWhile (coprime p) |> Array.length
                let expectedStatus rank rankWhole =
                    match operation with
                    | "solve" -> if rankWhole > rank then "inconsistent" elif rank = columns then "unique" else "infinite"
                    | "independence" -> if rank = columns then "independent" else "dependent"
                    | "inverse" -> if rank < columns then "singular" else (if cases.Length = 0 then "" else "invertible")
                    | _ -> ""
                Assert.AreEqual(expectedStatus dA.Length dW.Length, statusOf None, shown)
                /// Whether the outputs are right for the matrices with a value put in.
                let right (field: Field<'T>) rank rankWhole (a: 'T[][]) (b: 'T[][]) (found: (string * 'T[][]) list) =
                    match operation, found with
                    | ("rref" | "ref"), [ _, m ] -> isEchelon field (operation = "rref") a m rank
                    | "null-space", [ "nullity", m ] -> rank = columns && isNull' field (m[0].[0])
                    | "null-space", [ "N(A)", n ] ->
                        // The convention: the columns that are no combination of those before them are the pivot columns; each
                        // vector has 1 at its free variable and 0 at the others.
                        let rankOfFirst c = if c = 0 then 0 else numericRankOf field (a |> Array.map (Array.truncate c))
                        let free = [| for c in 0 .. columns - 1 do if rankOfFirst (c + 1) = rankOfFirst c then c |]
                        n[0].Length = columns - rank && free.Length = columns - rank
                        && times field a n |> Array.forall (Array.forall (isNull' field))
                        && same field (free |> Array.map (fun c -> n[c])) (Array.init free.Length (fun i -> Array.init free.Length (fun j -> if i = j then field.One else field.Zero)))
                    | "independence", (("rank", r) :: rest) ->
                        equal field (r[0].[0]) (Seq.replicate rank field.One |> Seq.fold field.Add field.Zero)
                        && (match rest with
                            | [] -> rank = columns
                            | [ "coefficients", c ] ->
                                rank < columns && c |> Array.exists (fun row -> not (isNull' field row[0])) && times field a c |> Array.forall (Array.forall (isNull' field))
                            | _ -> false)
                    | "inverse", [] -> rank < columns
                    | "inverse", [ _, m ] -> same field (times field a m) b
                    | "solve", [] -> rankWhole > rank
                    | "solve", ((_, x) :: rest) ->
                        rankWhole = rank && same field (times field a x) b
                        && (match rest with
                            | [] -> rank = columns
                            | [ _, n ] ->
                                n[0].Length = columns - rank && times field a n |> Array.forall (Array.forall (isNull' field))
                                && numericRankOf field n = n[0].Length
                            | _ -> false)
                    | _ -> false
                /// The outputs in general at x; None where a denominator is 0.
                let general (field: Field<'T>) lift x =
                    let value (f: RationalFunction) = valueOf field lift x f.Numerator, valueOf field lift x f.Denominator
                    let all = outputs None |> Array.map (fun o -> o.Name, o.Cells |> Array.map (Array.map (read >> value))) |> List.ofArray
                    if all |> List.exists (snd >> Array.exists (Array.exists (snd >> isNull' field))) then None
                    else Some (all |> List.map (fun (name, m) -> name, m |> Array.map (Array.map (fun (n, d) -> field.Divide n d))))
                // Rational values.
                for x in values do
                    points <- points + 1
                    let av = a |> Array.map (Array.map (at x))
                    let bv = if isNull b then null else b |> Array.map (Array.map (at x))
                    let rank = numericRank av
                    let rankWhole = if isNull b then rank else numericRank (Array.map2 Array.append av bv)
                    let generally = general rational id x
                    match cases |> Array.tryFind (fun item -> item.Value = string x) with
                    | None ->
                        Assert.IsTrue(generally.IsSome && right rational rank rankWhole av bv generally.Value, $"{shown} at {x}")
                    | Some item ->
                        special <- special + 1
                        Assert.AreEqual(expectedStatus rank rankWhole, item.Status, shown)
                        let found = item.Outputs |> Array.map (fun o -> o.Name, o.Cells |> Array.map (Array.map Rational.Parse)) |> List.ofArray
                        Assert.IsTrue(right rational rank rankWhole av bv found, $"{shown} at {x}")
                        // Listed only when the formulas in general do not hold there.
                        Assert.IsFalse(generally.IsSome && right rational rank rankWhole av bv generally.Value, $"{shown} is not special at {x}")
                        if rank = dA.Length then sameRank <- sameRank + 1
                        if generally.IsSome then silent <- silent + 1
                        if operation = "solve" && dA.Length > 0 && not (isZero dA[dA.Length - 1]) && not (at x dA[dA.Length - 1]).IsZero then missed <- missed + 1
                // Irrational values, exactly: the special ones, and √2, (1+√5)/2, 1−√3 where they are not special.
                let check (x: Quadratic) (item: ParameterCase option) =
                    let field, lift = Radical.field x.D, Radical.ofRational x.D
                    let put = Array.map (Array.map (valueOf field lift x))
                    let av, bv = put a, (if isNull b then null else put b)
                    // Its minimal polynomial: (k − a)² − b²d.
                    let norm = Rational.Subtract(Rational.Multiply(x.A, x.A), Rational.Multiply(Rational.Multiply(x.B, x.B), Rational.Create(x.D, 1I)))
                    let minimal = [| one; Rational.Multiply(number -2, x.A); norm |]
                    let rank = rankAt dA minimal
                    let rankWhole = if isNull b then rank else rankAt dW minimal
                    let generally = general field lift x
                    match item with
                    | None -> Assert.IsTrue(generally.IsSome && right field rank rankWhole av bv generally.Value, $"{shown} at {Radical.format x}")
                    | Some item ->
                        irrational <- irrational + 1
                        Assert.AreEqual(expectedStatus rank rankWhole, item.Status, shown)
                        let found = item.Outputs |> Array.map (fun o -> o.Name, o.Cells |> Array.map (Array.map (radical x.D))) |> List.ofArray
                        Assert.IsTrue(right field rank rankWhole av bv found, $"{shown} at {Radical.format x}")
                        Assert.IsFalse(generally.IsSome && right field rank rankWhole av bv generally.Value, $"{shown} is not special at {Radical.format x}")
                let fixedValues = [ Radical.create 2I zero one; Radical.create 5I (Rational.Create(1I, 2I)) (Rational.Create(1I, 2I)); Radical.create 3I one (number -1) ]
                for x in fixedValues do
                    if cases |> Array.exists (fun item -> item.Value = Radical.format x) |> not then check x None
                for item in cases do
                    if item.Kind = "value" && item.Value.Contains '√' then
                        let d = BigInteger.Parse (Text.RegularExpressions.Regex.Match(item.Value, @"√(\d+)")).Groups[1].Value
                        check (radical d item.Value) (Some item)
                    elif item.Kind = "roots" then
                        rootCases <- rootCases + 1
                        let p = (read item.Polynomial).Numerator
                        let rank = rankAt dA p
                        let rankWhole = if isNull b then rank else rankAt dW p
                        for s in rank + 1 .. dA.Length do Assert.IsTrue(divides p dA[s - 1], shown)
                        for s in rankWhole + 1 .. dW.Length do Assert.IsTrue(divides p dW[s - 1], shown)
                        Assert.AreEqual(expectedStatus rank rankWhole, item.Status, shown)
                        if item.Outputs.Length > 0 then Assert.AreEqual(string rank, item.Outputs[0].Cells[0][0], shown)
                        Assert.AreNotEqual(0, item.Approximate.Length)
        Console.WriteLine("problems of each operation: " + (counts |> Seq.map (fun p -> $"{p.Key} {p.Value}") |> String.concat ", "))
        Console.WriteLine $"{problems} problems, {points} rational values put in, {special} special rational values ({sameRank} with the same rank, {silent} where the formulas in general are defined but wrong, {missed} that A alone does not show), {irrational} special irrational values, {rootCases} polynomials of degree 3 or more"
        for count in [ sameRank; silent; missed; irrational; rootCases ] do Assert.IsGreaterThan(20, count)

    /// p(λ) against det(λ₀I − A) by the elimination for numbers, and its factors against matrices built from known ones.
    [<TestMethod>]
    member _.CharacteristicPolynomials() =
        let rnd = Random 20261221
        let number (n: int) = Rational.Create(BigInteger n, 1I)
        let value x (p: Rational[]) = at x p
        let mutable points = 0
        for round in 1 .. 600 do
            let n = rnd.Next(1, 6)
            let a = if round % 2 = 0 then planted rnd n n else textbook rnd n n
            let p = ParametricCharacteristic.coefficients token (array2D a)
            Assert.AreEqual(n + 1, p.Length)
            for x in [ number 0; number 1; number -3; number 7; Rational.Create(5I, 3I); Rational.Create(-7I, 2I) ] do
                let coefficients = p |> Array.map (value x)
                for lambda in [ number 0; number 2; number -5; Rational.Create(4I, 3I) ] do
                    let m = Array2D.init n n (fun i j -> Rational.Subtract((if i = j then lambda else Rational.Zero), value x (a[i].[j])))
                    let cells = Array.init n (fun i -> Array.init n (fun j -> string m[i,j]))
                    let determinant = MatrixEngine.Calculate(CalculationRequest(Operation = "determinant", Mode = ArithmeticMode.Exact, A = cells)).Outputs[0].Cells[0][0]
                    Assert.AreEqual(determinant, string (value lambda coefficients))
                    points <- points + 1
        // Block diagonal companion matrices of known factors, mixed by row and column operations that keep p(λ).
        let coefficient degree = Array.init (degree + 1) (fun _ -> Rational.Create(BigInteger(rnd.Next(-4, 5)), BigInteger(if rnd.Next 4 = 0 then 2 else 1))) |> fun p -> Poly.add p [| Rational.Zero |]
        let one = [| Rational.One |]
        let isSquare (d: Rational[]) =
            // A polynomial that is a square is one at every integer.
            [ 1000003 .. 1000012 ] |> List.forall (fun x ->
                let v = at (number x) d
                let root (n: BigInteger) = n.Sign >= 0 && (let r = Poly.isqrt n in r * r = n)
                root v.Numerator && root v.Denominator)
        let mutable linear, quadratic, cubic = 0, 0, 0
        for round in 1 .. 300 do
            let factors =
                [ for _ in 1 .. rnd.Next(1, 4) do
                    match rnd.Next 5 with
                    | 0 | 1 -> yield [| one; coefficient (rnd.Next 3) |]
                    | 4 -> yield [| one; [| Rational.Zero |]; [| Rational.Zero |]; polynomial [ 1; rnd.Next(-3, 4) ] |]   // λ³ + k + c
                    | _ ->
                        let b, c = coefficient (rnd.Next 2), coefficient (rnd.Next 3)
                        let d = Poly.add (Parametric.multiplyPolynomials b b) (Poly.scale (number -4) c)
                        if not (isSquare d) then yield [| one; b; c |] ]
            let factors = if round % 10 = 0 then [| one; [| Rational.Zero |]; polynomial [ -1; 0 ] |] :: factors else factors   // λ² − k
            let factors = if rnd.Next 4 = 0 && not factors.IsEmpty then factors.Head :: factors else factors
            let n = factors |> List.sumBy (fun f -> f.Length - 1)
            if n >= 1 && n <= 8 then
                let a = Array2D.create n n [| Rational.Zero |]
                let mutable start = 0
                for f in factors do
                    let d = f.Length - 1
                    for i in 0 .. d - 1 do
                        a[start + i, start + d - 1] <- Poly.scale (number -1) f[d - i]
                        if i > 0 then a[start + i, start + i - 1] <- one
                    start <- start + d
                for _ in 1 .. n do
                    let i, j, c = rnd.Next n, rnd.Next n, number (rnd.Next(-2, 3))
                    if i <> j then
                        for t in 0 .. n - 1 do a[i,t] <- Poly.add a[i,t] (Poly.scale c a[j,t])
                        for t in 0 .. n - 1 do a[t,j] <- Poly.add a[t,j] (Poly.scale (Rational.Subtract(Rational.Zero, c)) a[t,i])
                let text (f: Rational[][]) = f |> Array.map (Parametric.polynomialText "k") |> String.concat " "
                let p = ParametricCharacteristic.coefficients token a
                Assert.AreEqual(text (factors |> List.reduce ParametricCharacteristic.multiply), text p)
                let found = ParametricCharacteristic.factors token a p |> List.map (fun (f, m) -> text f, m)
                for f, group in factors |> List.groupBy text do
                    match group.Head.Length with
                    | 2 | 3 ->
                        Assert.IsTrue(List.contains (f, group.Length) found, $"{f} in {found}")
                        if group.Head.Length = 2 then linear <- linear + 1 else quadratic <- quadratic + 1
                    | _ ->   // cubic factors of the same multiplicity may stay together
                        Assert.IsTrue(found |> List.exists (fun (g, m) -> m = group.Length && g.Split(' ').Length >= 4), f)
                        cubic <- cubic + 1
        Console.WriteLine $"{points} values of p, {linear} linear, {quadratic} quadratic and {cubic} cubic factors found"
        for expected, a in
            [ "λ^2 - (k+1)λ + k = (λ - 1)(λ - k)", "0 k;-1 k+1"
              "λ^2 - kλ - 1", "k 1;1 0"
              "λ^3 - 3kλ^2 + (3k^2-3)λ - k^3 + 3k - 2 = (λ - k - 2)(λ - k + 1)^2", "k 1 1;1 k 1;1 1 k"
              "λ^2 - k", "0 k;1 0"
              "λ - k", "k" ] do
            let output = (run "char-poly" a).Outputs[0]
            let shown = ExactFormat.Polynomial(output.Cells[0], false) + (if isNull output.Factors then "" else " = " + ExactFormat.Factored(output.Factors, false, false))
            Assert.AreEqual(expected, shown)
        let mutable written = 0
        // The coefficients are told apart by spaces in text: none holds one, and each reads back to itself.
        for round in 1 .. 300 do
            let n = rnd.Next(1, 5)
            let a = if round % 2 = 0 then planted rnd n n else textbook rnd n n
            let cells = a |> Array.map (Array.map (Parametric.polynomialText "k"))
            let readable = a |> Array.forall (Array.forall (fun p -> Parametric.degree p <= Parametric.maxInputDegree))
            if readable && cells |> Array.exists (Array.exists _.Contains('k')) then
                written <- written + 1
                let request = CalculationRequest(Operation = "char-poly", Mode = ArithmeticMode.Exact, A = cells, ShowSteps = true)
                let result = MatrixEngine.Calculate request
                let output = result.Outputs[0]
                let row = output.Cells[0]
                let factors = if isNull output.Factors then [||] else output.Factors |> Array.chunkBySize 2 |> Array.collect (fun pair -> pair[0].Split ' ')
                for cell in Array.append row factors do
                    Assert.IsFalse(cell = "" || cell |> Seq.exists Char.IsWhiteSpace, cell)
                    Assert.AreEqual(cell, (match Expression.tryResult cell with Some (_, f) -> Parametric.polynomialText "k" f.Numerator | None -> string (Rational.Parse cell)))
                let line = MatrixFiles.Format([| row |], "txt").Trim()
                Assert.AreSequenceEqual(row, line.Split ' ')
                // The steps have every term of the expansion (checked while they are written) and a LaTeX heading each.
                Assert.AreEqual((if n = 1 then 0 else n), result.Steps |> Array.filter (fun s -> s.Reading = "term") |> Array.length)
                Assert.Contains("\\end{document}", LatexFormat.Report(request, result, LatexOptions(), token))
        Console.WriteLine $"{written} coefficient lines read back, with steps"
        Assert.IsGreaterThan(150, written)
        Assert.AreEqual("\\lambda - k - 1", LatexFormat.Cell("λ-k-1", false))
        Assert.AreEqual("\\lambda + \\frac{1}{2}k - 1", LatexFormat.Cell("λ+(1/2)k-1", false))
        Assert.AreEqual("\\lambda - 2", LatexFormat.Cell("λ-2", false))
        Assert.AreEqual("λ² − (k+1)λ + k² − 1", ExactFormat.Polynomial([| "1"; "-k-1"; "k^2-1" |], true))
        Assert.AreEqual("-(1/2)kλ^2 + ((1/2)k-1)λ - (1/3)k^2 + 1/2", ExactFormat.Polynomial([| "-(1/2)k"; "(1/2)k-1"; "-(1/3)k^2+1/2" |], false))

    [<TestMethod>]
    member _.FormulaCases() =
        let solve a b = MatrixEngine.Calculate(CalculationRequest(Operation = "solve", Mode = ArithmeticMode.Exact, A = parse a, B = parse b, ShowSteps = true))
        let text (result: CalculationResult) =
            let outputs (items: ResultMatrix[]) = items |> Array.map (fun o -> $"""{o.Name}={o.Cells |> Array.map (String.concat " ") |> String.concat ";"}""") |> String.concat " "
            if isNull result.Cases then $"{result.Status} {outputs result.Outputs}".Trim()
            else result.Cases |> Array.map (fun item -> $"{ExactFormat.CaseCondition(result.Parameters[0], item)}: {item.Status} {outputs item.Outputs}".TrimEnd()) |> String.concat " | "
        for expected, result in
            [ "k ≠ 1, k ≠ -2: unique solution=-(k+1)/(k+2);1/(k+2);(k+1)^2/(k+2) | k = 1: infinite solution=1;0;0 null-space=-1 -1;1 0;0 1 | k = -2: inconsistent",
              solve "k 1 1;1 k 1;1 1 k" "1;k;k^2"
              // The value only [A | b] shows.
              "k ≠ 1: inconsistent | k = 1: infinite solution=1;0 null-space=-1;1", solve "1 1;1 1" "1;k"
              // The pivot k+2 is 0 at −2, but nothing changes there.
              "result=1 0;0 1", run "rref" "k+2 k+1;k+1 k"
              // The rank stays 1, the formula does not hold.
              "k ≠ 0:  rref=1 1/k | k = 0:  rref=0 1", run "rref" "k 1"
              // A row echelon form stays one at 0; the next one does not.
              "result=k 1", run "gaussian" "k 1"
              "k ≠ 0:  ref=k 1;0 1 | k = 0:  ref=0 1;0 0", run "ref" "k 1;k 2"
              "k ≠ 0: invertible inverse=1/k 0;0 1 | k = 0: singular", run "inverse" "k 0;0 1"
              "result=1 -k;0 1", run "inverse" "1 k;0 1"
              // Columns that are the vectors of a textbook problem: for which k are they independent?
              "k ≠ 1, k ≠ -2: independent rank=3 | k = 1: dependent rank=1 coefficients=-1;1;0 | k = -2: dependent rank=2 coefficients=1;1;1",
              run "independence" "k 1 1;1 k 1;1 1 k"
              "independent rank=2", run "independence" "1 k;0 1"
              // Other pivot columns at 0, but the dependence −v₂ + v₃ = 0 still holds.
              "dependent rank=2 coefficients=0;-1;1;0", run "independence" "k 0 0 1;0 1 1 0"
              "k ≠ 1, k ≠ -1:  N(A)=-1/(k+1);-1/(k+1);1 | k = 1:  N(A)=-1 -1;1 0;0 1 | k = -1:  N(A)=1;1;0", run "null-space" "1 k 1;k 1 1"
              "k ≠ 0:  nullity=0 | k = 0:  N(A)=1;0", run "null-space" "k 0;0 1"
              "N(A)=-k;1", run "null-space" "1 k"
              "nullity=0", run "null-space" "1 k;0 1"
              "k ≠ √2, k ≠ -√2: unique solution=0;0 | k = √2: infinite solution=0;0 null-space=-√2/2;1 | k = -√2: infinite solution=0;0 null-space=√2/2;1",
              solve "k 1;2 k" "0;0" ] do
            Assert.AreEqual(expected, text result)
        let cubic = run "inverse" "k 1 0;0 k 1;1 3 k"
        Assert.AreEqual("k^3-3k+1 = 0 (k ≈ 1.532088886, 0.3472963553, -1.879385242)", ExactFormat.CaseCondition("k", cubic.Cases[1]))
        Assert.AreEqual(("singular", 0), (cubic.Cases[1].Status, cubic.Cases[1].Outputs.Length))
        // A⁻² · A² = I; a zero determinant is refused as for numbers.
        let power exponent a = MatrixEngine.Calculate(CalculationRequest(Operation = "power", Mode = ArithmeticMode.Exact, A = parse a, Exponent = exponent, ShowSteps = true))
        let inverse = power -2 "k 1;1 k"
        Assert.AreEqual("k ≠ 1, k ≠ -1: invertible power=(k^2+1)/((k-1)^2(k+1)^2) -2k/((k-1)^2(k+1)^2);-2k/((k-1)^2(k+1)^2) (k^2+1)/((k-1)^2(k+1)^2) | k = 1: singular | k = -1: singular", text inverse)
        Assert.AreEqual("result=1 -2k;0 1", text (power -2 "1 k;0 1"))
        Assert.AreEqual("The matrix is singular.", Assert.ThrowsExactly<ArgumentException>(fun () -> run "inverse" "k k;k k" |> ignore).Message)
        // Reports of all of them.
        let options = LatexOptions()
        for operation, a, b in [ "solve", "k 1 1;1 k 1;1 1 k", "1;k;k^2"; "solve", "k 1 0;0 k 1;1 3 k", "1;0;0"; "solve", "k 1 0;0 k 1;1 3 k", "0;0;0"; "rref", "k 1 0 1;0 k 1 0;1 3 k 2", "0"
                                 "null-space", "k 1 0;0 k 1;1 3 k", "0"; "null-space", "1 k 1;k 1 1", "0"; "independence", "k 1 0;0 k 1;1 3 k", "0"
                                 "independence", "k 1 1;1 k 1;1 1 k", "0"; "char-poly", "k 1 1;1 k 1;1 1 k", "0"; "ref", "k 1;1 k", "0"; "inverse", "k 1;-1 k", "0"; "power", "k 1 0;0 k 1;1 3 k", "0"; "solve", "1 1;1 1", "1;k" ] do
            let request = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = parse a, B = parse b, Exponent = -1, ShowSteps = true)
            let result = MatrixEngine.Calculate request
            for latex in [ LatexFormat.Report(request, result, options, token); LatexFormat.Document(result, operation, ArithmeticMode.Exact, options) ] do
                Assert.Contains("\\end{document}", latex)
                if not (isNull result.Cases) then Assert.Contains("\\paragraph{Case 1}", latex)
            Assert.DoesNotContain("≠", LatexFormat.Result(result, operation, ArithmeticMode.Exact, options))
            // The cases of a document have the order of Cases: the one in general first.
            if not (isNull result.Cases) then
                Assert.AreEqual("general", result.Cases[0].Kind)
                let latex = LatexFormat.Document(result, operation, ArithmeticMode.Exact, options)
                let found = [ for m in Text.RegularExpressions.Regex.Matches(latex, @"\\paragraph\{Case (\d+)\} \{\\raggedright \\\((.*?)\\\)") -> int m.Groups[1].Value, m.Groups[2].Value ]
                Assert.AreEqual(result.Cases.Length, found.Length)
                for (number, condition), (i, item) in List.zip found (List.ofArray (Array.indexed result.Cases)) do
                    Assert.AreEqual(i + 1, number)
                    let expected =
                        match item.Kind with
                        | "general" -> "\\neq"
                        | "value" -> "= " + LatexFormat.Cell(item.Value, false)
                        | _ -> LatexFormat.Cell(item.Polynomial, false) + " = 0"
                    Assert.Contains(expected, condition)
        // Only a denominator is 0 at −1 (and at 0 for the row echelon form): the rank is 2 there as in general, and the
        // value is listed all the same.
        let wide = "1 k 1;k 1 1"
        Assert.AreEqual("k ≠ 1:  rank=2 | k = 1:  rank=1", text (run "rank" wide))
        for operation in [ "null-space"; "independence"; "rref"; "solve" ] do
            let result = if operation = "solve" then solve wide "1;0" else run operation wide
            Assert.IsTrue(result.Cases |> Array.exists (fun item -> item.Value = "-1"), operation)
        Assert.IsTrue((run "ref" "k 1;k 2").Cases |> Array.exists (fun item -> item.Value = "0"))
        // Fractions with the parameter in display size in results, unless the matrix must shrink.
        let nullSpace = run "null-space" wide
        let latex = LatexFormat.Document(nullSpace, "null-space", ArithmeticMode.Exact, options)
        Assert.Contains("-\\dfrac{1}{k + 1} \\\\[8pt]\n", latex)
        Assert.Contains("\\arraystretch", latex)
        // One relation of several is said to be one.
        let dependent = CalculationRequest(Operation = "independence", Mode = ArithmeticMode.Exact, A = parse "k 1 1;1 k 1;1 1 k", ShowSteps = true)
        let result = MatrixEngine.Calculate dependent
        Assert.AreEqual(1, result.Warnings.Length)
        let report = LatexFormat.Report(dependent, result, options, token)
        Assert.Contains("\\(k = 1\\): dependent, one of 2 independent relations\\par", report)
        Assert.Contains("\\(k = -2\\): dependent\\par", report)
        Assert.Contains("The result depends on the parameter $k$.", report)
        Assert.DoesNotContain("Status: ", report)
        let scaled = MatrixEngine.Calculate(CalculationRequest(Operation = "null-space", Mode = ArithmeticMode.Exact, A = parse "2 k", IntegerBasis = true))
        Assert.AreEqual("With a parameter, vectors are not scaled to integers.", scaled.Warnings[0])
        Assert.AreEqual("-(1/2)k", scaled.Outputs[0].Cells[0][0])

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
        for operation in [ "rref"; "solve"; "inverse" ] do
            clock.Restart()
            let request = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = dense, B = (dense |> Array.map Array.rev), ShowSteps = true)
            let cases = (MatrixEngine.Calculate request).Cases
            Console.WriteLine $"{operation} {clock.Elapsed.TotalSeconds:F1} s, {(if isNull cases then 0 else cases.Length)} cases"
            Assert.IsLessThan(60.0, clock.Elapsed.TotalSeconds)
        use source = new CancellationTokenSource(1)
        // Several seconds of work, so the timer comes first on a busy machine too; and the cancellation is prompt.
        clock.Restart()
        Assert.Throws<OperationCanceledException>(fun () -> MatrixEngine.Calculate(request "inverse" dense true, source.Token) |> ignore) |> ignore
        Assert.IsLessThan(3.0, clock.Elapsed.TotalSeconds)
