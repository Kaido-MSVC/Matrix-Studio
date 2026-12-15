namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Text.Json
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// min-poly (v0.7.0 stage 3): the exponents, the Krylov way for a factor that may factor further, steps and LaTeX.
[<TestClass>]
type MinPolyTests() =
    let none = CancellationToken.None
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let rational text = array2D (parse text) |> Array2D.map Rational.Parse
    let request operation steps (x: Rational[,]) =
        let cells = Array.init (x.GetLength 0) (fun i -> Array.init (x.GetLength 1) (fun j -> string x[i,j]))
        CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = cells, ShowSteps = steps)
    let calculate steps x = MatrixEngine.Calculate(request "min-poly" steps x)

    let multiply (a: Rational[,]) (b: Rational[,]) =
        Array2D.init (a.GetLength 0) (b.GetLength 1) (fun i j ->
            let mutable sum = Rational.Zero
            for k in 0 .. b.GetLength 0 - 1 do sum <- Rational.Add(sum, Rational.Multiply(a[i,k], b[k,j]))
            sum)
    let isZero (x: Rational[,]) = x |> Seq.cast<Rational> |> Seq.forall _.IsZero
    let valueAt (x: Rational[,]) (q: Rational[]) =
        let n = x.GetLength 0
        q |> Array.fold (fun b c -> multiply b x |> Array2D.mapi (fun i j v -> if i = j then Rational.Add(v, c) else v)) (Array2D.create n n Rational.Zero)

    let blocks (parts: Rational[,] list) =
        let n = parts |> List.sumBy (fun b -> b.GetLength 0)
        let result = Array2D.create n n Rational.Zero
        let mutable offset = 0
        for b in parts do
            Array2D.blit b 0 0 result offset offset (b.GetLength 0) (b.GetLength 0)
            offset <- offset + b.GetLength 0
        result
    /// The companion matrix of a monic polynomial, given as "1 0 0 -2": its minimal polynomial is the polynomial.
    let companion (q: Rational[]) =
        let d = q.Length - 1
        Array2D.init d d (fun i j ->
            if j = d - 1 then Rational.Subtract(Rational.Zero, q[d - i]) elif i = j + 1 then Rational.One else Rational.Zero)
    let polynomial (text: string) = text.Split(' ') |> Array.map Rational.Parse
    /// A similar matrix without visible blocks: row i + c·row j, then column j − c·column i, many times.
    let mix seed (x: Rational[,]) =
        let random = Random(seed: int)
        let n = x.GetLength 0
        let x = Array2D.copy x
        for _ in 1 .. 2 * n do
            let i = random.Next n
            let j = (i + 1 + random.Next(n - 1)) % n
            let c = Rational.Create((if random.Next 2 = 0 then 1I else -1I), 1I)
            for k in 0 .. n - 1 do x[i,k] <- Rational.Add(x[i,k], Rational.Multiply(c, x[j,k]))
            for k in 0 .. n - 1 do x[k,j] <- Rational.Subtract(x[k,j], Rational.Multiply(c, x[k,i]))
        x
    let power q e = List.replicate e q |> List.fold Poly.multiply [| Rational.One |]
    let half = Array2D.map (fun v -> Rational.Multiply(v, Rational.Create(1I, 2I)))

    /// m(A) = 0, (m/f)(A) ≠ 0 for every given factor f of m, and the status of eigen.
    let verify (name: string) (x: Rational[,]) (factors: (Rational[] * int) list) (result: CalculationResult) =
        let m = result.Outputs[0].Cells[0] |> Array.map Rational.Parse
        Assert.IsTrue(isZero (valueAt x m), $"{name}: m(A) = 0")
        let product = factors |> List.fold (fun p (q, e) -> Poly.multiply p (power q e)) [| Rational.One |]
        Assert.AreSequenceEqual(Array.map string m, Array.map string product, name)
        factors |> List.iteri (fun i _ ->
            let without = factors |> List.mapi (fun k (q, e) -> q, (if k = i then e - 1 else e))
            let quotient = without |> List.fold (fun p (q, e) -> Poly.multiply p (power q e)) [| Rational.One |]
            Assert.IsFalse(isZero (valueAt x quotient), $"{name}: m is minimal at factor {i}"))
        Assert.AreEqual(MatrixEngine.Calculate(request "eigen" false x).Status, result.Status, name)
        Assert.AreEqual(factors |> List.exists (fun (_, e) -> e > 1), (result.Status = "not-diagonalizable"), name)

    let examples =
        [ // The five matrices of section 5 of the baseline.
          "3 1 1;1 3 1;1 1 3", "m(λ) = λ^2 - 7λ + 10 = (λ - 5)(λ - 2)", "diagonalizable"
          "1 1;1 0", "m(λ) = λ^2 - λ - 1", "diagonalizable"
          "0 -1;1 0", "m(λ) = λ^2 + 1", "diagonalizable-complex"
          "2 1;0 2", "m(λ) = λ^2 - 4λ + 4 = (λ - 2)^2", "not-diagonalizable"
          "0 0 1;1 0 1;0 1 0", "m(λ) = λ^3 - λ - 1", "diagonalizable-complex"
          // No repeated root: m = p.
          "2 1 0;1 2 1;0 1 2", "m(λ) = λ^3 - 6λ^2 + 10λ - 4 = (λ - 2)(λ^2 - 4λ + 2)", "diagonalizable"
          "1/2 1;0 1/2", "m(λ) = λ^2 - λ + 1/4 = (λ - 1/2)^2", "not-diagonalizable"
          "0 0;0 0", "m(λ) = λ", "diagonalizable"
          "1 0 0;0 1 0;0 0 1", "m(λ) = λ - 1", "diagonalizable"
          "5", "m(λ) = λ - 5", "diagonalizable"
          // Blocks 2, 1 for λ = 2 and 1 for λ = 0: the largest block counts.
          "2 1 0 0;0 2 0 0;0 0 2 0;0 0 0 0", "m(λ) = λ^3 - 4λ^2 + 4λ = (λ - 2)^2λ", "not-diagonalizable"
          // λ² + 1 twice: side by side, then in one block.
          "0 -1 0 0;1 0 0 0;0 0 0 -1;0 0 1 0", "m(λ) = λ^2 + 1", "diagonalizable-complex"
          "0 -1 1 0;1 0 0 1;0 0 0 -1;0 0 1 0", "m(λ) = λ^4 + 2λ^2 + 1 = (λ^2 + 1)^2", "not-diagonalizable"
          // λ³ − 2 (unsplit, irreducible) twice: side by side, then in one block.
          "0 0 2 0 0 0;1 0 0 0 0 0;0 1 0 0 0 0;0 0 0 0 0 2;0 0 0 1 0 0;0 0 0 0 1 0", "m(λ) = λ^3 - 2", "diagonalizable-complex"
          "0 0 2 1 0 0;1 0 0 0 1 0;0 1 0 0 0 1;0 0 0 0 0 2;0 0 0 1 0 0;0 0 0 0 1 0", "m(λ) = λ^6 - 4λ^3 + 4 = (λ^3 - 2)^2", "not-diagonalizable" ]

    let factorsOf (output: ResultMatrix) =
        if isNull output.Factors then [ Array.map Rational.Parse output.Cells[0], 1 ]
        else [ for pair in Array.chunkBySize 2 output.Factors -> polynomial pair[0], int pair[1] ]

    [<TestMethod>]
    member _.TextbookExamples() =
        for text, line, status in examples do
            let x = rational text
            let result = calculate false x
            Assert.AreSequenceEqual([| "m(λ)"; "p(λ)" |], result.Outputs |> Array.map _.Name)
            Assert.AreEqual(status, result.Status, text)
            StringAssert.Contains(MatrixFiles.FormatReport(result, "txt"), line + Environment.NewLine)
            Assert.IsEmpty(result.Warnings, text)
            verify text x (factorsOf result.Outputs[0]) result

    /// Both ways must agree on every repeated irreducible factor, also after hiding the blocks and with fractions.
    [<TestMethod>]
    member _.KrylovAgreesWithTheExponents() =
        let built =
            [ [ "1 -2", 3; "1 -2", 1; "1 1", 2 ]; [ "1 0 1", 2; "1 0 1", 1; "1 0", 2 ]; [ "1 -1 -1", 1; "1 -1 -1", 1; "1 -3", 2 ]
              [ "1 0 0 -2", 2; "1 0 0 -2", 1 ]; [ "1 0", 4; "1 0", 4 ] ]
            |> List.map (List.map (fun (q, e) -> companion (power (polynomial q) e)) >> blocks)
        for i, x in List.indexed ([ for text, _, _ in examples -> rational text ] @ built @ List.map (mix 5) built @ List.map (mix 9 >> half) built) do
            let usual = Eigen.minimal none x
            let krylov = Eigen.minimalWith true Poly.bitLimit none x
            let product factors = factors |> List.fold (fun p (q, e) -> Poly.multiply p (power q e)) [| Rational.One |] |> Array.map string
            Assert.AreSequenceEqual(Array.map string usual.Polynomial, Array.map string krylov.Polynomial, $"matrix {i}")
            Assert.AreSequenceEqual(product usual.Factors, product krylov.Factors, $"matrix {i}")
            verify $"matrix {i}" x usual.Factors (calculate false x)

    /// q = (λ³ − 2)(λ³ − 3) divides p twice and v0.6.0 leaves it unsplit (no rational root, no quadratic factor),
    /// but λ³ − 2 has the exponent 1 and λ³ − 3 the exponent 2: q² would be a multiple of m only.
    [<TestMethod>]
    member _.FactorThatFactorsFurther() =
        let a, b = polynomial "1 0 0 -2", polynomial "1 0 0 -3"
        let plain = blocks [ companion a; companion a; companion (power b 2) ]
        for name, x in [ "blocks", plain; "mixed", mix 3 plain; "with λ − 1 twice", mix 4 (blocks [ plain; companion (polynomial "1 -2 1") ]) ] do
            let result = Eigen.minimal none x
            let q = result.Spectrum.Unresolved |> Array.exactlyOne
            Assert.AreEqual(7, q.Factor.Length, name)
            Assert.AreEqual(2, q.Multiplicity, name)
            Assert.IsFalse(q.Irreducible, name)
            let others = if x.GetLength 0 > 12 then [ polynomial "1 -1", 2 ] else []
            verify name x (others @ [ a, 1; b, 2 ]) (calculate false x)
            Assert.AreSequenceEqual((others @ [ a, 1; b, 2 ]) |> EigenSteps.factorsText, EigenSteps.factorsText result.Factors, name)
        // In fractions too (λ³ − 1/4 and λ³ − 3/8), and with both exponents 1.
        verify "halves" (half plain) [ polynomial "1 0 0 -1/4", 1; polynomial "1 0 0 -3/8", 2 ] (calculate false (half plain))
        let simple = blocks [ companion a; companion a; companion b; companion b ]
        verify "both once" simple [ a, 1; b, 1 ] (calculate false simple)
        // The bit limit and cancellation inside this way.
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> Eigen.minimalWith false 1L none plain |> ignore)
        Assert.AreEqual("An intermediate fraction exceeds 16,384 bits.", error.Message)
        use cancelled = new CancellationTokenSource()
        cancelled.Cancel()
        Assert.ThrowsExactly<OperationCanceledException>(fun () -> Eigen.minimal cancelled.Token plain |> ignore) |> ignore

    [<TestMethod>]
    member _.ModeAndSizes() =
        Assert.IsFalse(MatrixEngine.SupportsFloat "min-poly")
        Assert.IsTrue(MatrixEngine.SupportsExact "min-poly")
        let fails (r: CalculationRequest) = (Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate r |> ignore)).Message
        let identity n = Array2D.init n n (fun i j -> if i = j then Rational.One else Rational.Zero)
        let floating = request "min-poly" false (identity 2)
        floating.Mode <- ArithmeticMode.Float
        Assert.AreEqual("This operation requires exact mode.", fails floating)
        Assert.AreEqual("A square matrix is required.", fails (request "min-poly" false (Array2D.create 2 3 Rational.One)))
        Assert.AreEqual("The minimal polynomial supports at most 32 × 32 matrices.", fails (request "min-poly" false (identity 33)))
        Assert.AreSequenceEqual([| "1"; "-1" |], (calculate false (identity 32)).Outputs[0].Cells[0])

    [<TestMethod>]
    member _.Steps() =
        let own (result: CalculationResult) = result.Steps |> Array.filter (fun s -> s.Kind = StepKind.MinimalExponent)
        let jordan = calculate true (rational "2 1 0;0 2 1;0 0 2")
        Assert.AreEqual(StepKind.CharPolyTerm, jordan.Steps[0].Kind)
        Assert.AreSequenceEqual(
            [| "f1(λ) = λ-2 divides p(λ) 3 times; f1(A):"
               "k and rank f1(A)^k: 3 − 3·1 = 0 is reached at k = 3; the exponent of f1 in m(λ) is 3"
               "m(λ) = (λ-2)^3 = λ^3-6λ^2+12λ-8; check: m(A) = 0" |], own jordan |> Array.map _.Description)
        let snapshots = own jordan |> Array.map (fun s -> s.Snapshot.Cells |> Array.map (String.concat " ") |> String.concat ";")
        Assert.AreSequenceEqual([| "0 1 0;0 0 1;0 0 0"; "1 2 3;2 1 0"; "" |], snapshots)
        // No repeated factor: the conclusion alone. f = λ: f(A) = A is not shown again.
        Assert.AreSequenceEqual([| "No factor of p(λ) is repeated, so m(λ) = p(λ) = λ^2-λ-1; check: m(A) = 0" |],
                                own (calculate true (rational "1 1;1 0")) |> Array.map _.Description)
        let zero = own (calculate true (rational "0 1;0 0")) |> Array.head
        Assert.AreEqual("f1(λ) = λ divides p(λ) 2 times; f1(A) = A", zero.Description)
        Assert.IsFalse(MatrixFiles.ShowsSnapshot zero)
        // Past 16 × 16 the ranks and the conclusion still show.
        let large = calculate true (Array2D.init 17 17 (fun i j -> if i = j then Rational.Parse "3" else Rational.Zero))
        Assert.AreSequenceEqual([| "factor"; "ranks"; "minimal" |], own large |> Array.map _.Reading)
        Assert.AreSequenceEqual([| "Step limit reached (256 cells per snapshot, 150 snapshots)." |], large.Warnings)
        // JSON: no new fields.
        use json = JsonDocument.Parse(MatrixFiles.FormatReport(jordan, "json"))
        let names (e: JsonElement) = e.EnumerateObject() |> Seq.map _.Name |> Array.ofSeq
        Assert.AreSequenceEqual([| "Name"; "Cells"; "Display"; "CanReuse" |], names (json.RootElement.GetProperty("Outputs")[0]))
        Assert.AreSequenceEqual([| "Description"; "Snapshot" |], names (json.RootElement.GetProperty("Steps")[0]))
        // Other ways to write the product.
        Assert.AreEqual("(λ − 1/3)¹²λ", ExactFormat.Factored([| "1 -1/3"; "12"; "1 0"; "1" |], true, false))
        StringAssert.Contains(MatrixFiles.FormatReport(calculate false (rational "1/3 1;0 1/3"), "txt", true), "= (λ - 0.(3))^2")

    [<TestMethod>]
    member _.Latex() =
        let report x =
            let r = request "min-poly" true x
            LatexFormat.Report(r, MatrixEngine.Calculate r, LatexOptions(), none)
        let a, b = polynomial "1 0 0 -2", polynomial "1 0 0 -3"
        for x, expected in
            [ rational "2 1 0;0 2 1;0 0 2",
              [ @"\(f_{1}(\lambda) = \lambda - 2\) divides \(p(\lambda)\) \(3\) times; \(f_{1}(A)\):"
                @"\(k\) and \(\operatorname{rank} f_{1}(A)^{k}\): \(3 - 3 \cdot 1 = 0\) is reached at \(k = 3\); the exponent of \(f_{1}\) in \(m(\lambda)\) is \(3\)"
                @"\(m(\lambda)\) \(= \left(\lambda - 2\right)^{3}\) \(= \lambda^{3} - 6\lambda^{2} + 12\lambda - 8\); check: \(m(A) = 0\)"
                "% m(\\lambda): minimal polynomial, degree 3\n\\[\nm(\\lambda) = \\lambda^{3} - 6\\lambda^{2} + 12\\lambda - 8\n\\]" ]
              rational "1 1;1 0", [ @"No factor of \(p(\lambda)\) is repeated, so \(m(\lambda) = p(\lambda)\) \(= \lambda^{2} - \lambda - 1\); check: \(m(A) = 0\)" ]
              blocks [ companion a; companion a; companion (power b 2) ],
              [ @"\(f_{1}\) may factor further: the vectors of that null space, of dimension \(12\), have the minimal polynomials whose least common multiple is \(\left(\lambda^{3} - 2\right) \left(\lambda^{3} - 3\right)^{2}\)" ] ] do
            let text = report x
            for part in expected do StringAssert.Contains(text, part)
            Assert.IsTrue(text |> Seq.forall Char.IsAscii)
        for step in (calculate true (rational "2 1;0 2")).Steps do Assert.IsTrue(LatexFormat.Step(step, false) |> Seq.forall Char.IsAscii)
        // The whitelist holds.
        let damaged = CalculationStep("", ResultMatrix("step", [||], [||], true), StepKind.MinimalExponent, 0, 0, 0, null, 0,
                                      { StepDetail.Empty with Reading = "minimal"; Value = "1 \\input{x}"; Terminal = [| "1 -2"; "1" |] })
        Assert.ThrowsExactly<ArgumentException>(fun () -> LatexFormat.Step(damaged, false) |> ignore) |> ignore
