namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Text.Json
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// jordan (v0.7.0 stage 4): block sizes, chains, eigenvalues without an exact form, steps and LaTeX.
[<TestClass>]
type JordanTests() =
    let none = CancellationToken.None
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let rational text = array2D (parse text) |> Array2D.map Rational.Parse
    let integer (v: int) = Rational.Create(BigInteger v, 1I)
    let cellsOf (x: Rational[,]) = Array.init (x.GetLength 0) (fun i -> Array.init (x.GetLength 1) (fun j -> string x[i,j]))
    let request operation steps (x: Rational[,]) =
        CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = cellsOf x, ShowSteps = steps)
    let calculate steps x = MatrixEngine.Calculate(request "jordan" steps x)
    let output name (result: CalculationResult) = result.Outputs |> Array.find (fun o -> o.Name = name)
    let names (result: CalculationResult) = result.Outputs |> Array.map _.Name
    let show (o: ResultMatrix) = o.Cells |> Array.map (String.concat " ") |> String.concat ";"

    let multiply (a: Rational[,]) (b: Rational[,]) =
        Array2D.init (a.GetLength 0) (b.GetLength 1) (fun i j ->
            let mutable sum = Rational.Zero
            for k in 0 .. b.GetLength 0 - 1 do sum <- Rational.Add(sum, Rational.Multiply(a[i,k], b[k,j]))
            sum)
    let blocks (parts: Rational[,] list) =
        let n = parts |> List.sumBy (fun b -> b.GetLength 0)
        let result = Array2D.create n n Rational.Zero
        let mutable offset = 0
        for b in parts do
            Array2D.blit b 0 0 result offset offset (b.GetLength 0) (b.GetLength 0)
            offset <- offset + b.GetLength 0
        result
    let block (lambda: string) size =
        Array2D.init size size (fun i j -> if i = j then Rational.Parse lambda elif j = i + 1 then Rational.One else Rational.Zero)
    /// k copies of the companion matrix of a monic polynomial ("1 0 0 -2") with I above: one block of size k for each root.
    let chained (polynomial: string) k =
        let q = polynomial.Split(' ') |> Array.map Rational.Parse
        let d = q.Length - 1
        Array2D.init (d * k) (d * k) (fun i j ->
            if i / d = j / d then
                if j % d = d - 1 then Rational.Subtract(Rational.Zero, q[d - i % d]) elif i = j + 1 then Rational.One else Rational.Zero
            elif j = i + d then Rational.One
            else Rational.Zero)
    /// S·X·S⁻¹ for a random S with small integers.
    let similar seed (x: Rational[,]) =
        let random = Random(seed: int)
        let n = x.GetLength 0
        let rec invertible () =
            let s = Array2D.init n n (fun _ _ -> integer (random.Next(-2, 3)))
            if (Eigen.determinant none s).IsZero then invertible () else s
        let s = invertible ()
        let field = Elimination.rationalField
        multiply (multiply s x) (Elimination.invert field (Trace(field, false, none)) false none s)

    /// The checks every result must pass, in arithmetic of this test: AP = PJ column by column in the field of λ, the
    /// largest block = the exponent in m(λ), and λ, alg, geo and the status of eigen and min-poly.
    let verify (name: string) isInteger (x: Rational[,]) =
        let r = request "jordan" false x
        r.IntegerBasis <- isInteger
        let result = MatrixEngine.Calculate r
        let structure = Eigen.jordan isInteger none x
        let minimal = Eigen.minimal none x
        let n = x.GetLength 0
        for space in structure.Spaces do
            let lambda = match space.Value with Eigen.RationalValue v -> Radical.ofRational 2I v | Eigen.RadicalValue q -> q
            let lift = Radical.ofRational lambda.D
            let p = match space.Columns with Eigen.RationalBasis b -> Array2D.map lift b | Eigen.RadicalBasis b -> b
            let starts = space.Sizes |> List.scan (+) 0
            Assert.AreEqual(space.Algebraic, p.GetLength 1, name)
            for j in 0 .. p.GetLength 1 - 1 do
                for i in 0 .. n - 1 do
                    let mutable sum = lift Rational.Zero
                    for k in 0 .. n - 1 do sum <- Radical.add sum (Radical.multiply (lift x[i,k]) p[k,j])
                    let eigen = Radical.multiply lambda p[i,j]
                    let expected = if List.contains j starts then eigen else Radical.add eigen p[i,j - 1]
                    Assert.IsTrue(Radical.isZero (Radical.subtract sum expected), $"{name}: AP = PJ at {i}, {j}")
            let _, exponent =
                minimal.Factors |> List.find (fun (q, _) ->
                    q |> Array.fold (fun v c -> Radical.add (Radical.multiply v lambda) (lift c)) (lift Rational.Zero) |> Radical.isZero)
            Assert.AreEqual(List.head space.Sizes, exponent, $"{name}: exponent")
        let eigen = MatrixEngine.Calculate(request "eigen" false x)
        Assert.AreEqual(eigen.Status, result.Status, name)
        Assert.AreEqual(MatrixEngine.Calculate(request "min-poly" false x).Status, result.Status, name)
        for same in [ "λ"; "alg"; "geo" ] do
            match eigen.Outputs |> Array.tryFind (fun o -> o.Name = same), result.Outputs |> Array.tryFind (fun o -> o.Name = same) with
            | Some a, Some b -> Assert.AreEqual(show a, b.Cells |> Array.take a.Cells.Length |> Array.map (String.concat " ") |> String.concat ";", $"{name}: {same}")
            | _ -> ()
        result

    let textbook =
        [ // The five matrices of section 5 of the baseline; the last has no exact eigenvalue.
          "3 1 1;1 3 1;1 1 3", "5;2", "1 0;1 1", "5 0 0;0 2 0;0 0 2", "diagonalizable"
          "1 1;1 0", "(1+√5)/2;(1-√5)/2", "1;1", "(1+√5)/2 0;0 (1-√5)/2", "diagonalizable"
          "0 -1;1 0", "i;-i", "1;1", "i 0;0 -i", "diagonalizable-complex"
          "2 1;0 2", "2", "2", "2 1;0 2", "not-diagonalizable"
          // One eigenvalue, blocks 3 and 1.
          "2 1 0 0;0 2 0 1;0 0 2 0;0 0 0 2", "2", "3 1", "2 1 0 0;0 2 1 0;0 0 2 0;0 0 0 2", "not-diagonalizable"
          // Two eigenvalues, each with a block of 2.
          "3 1 0 0;-1 1 0 0;0 0 -1 1;0 0 0 -1", "2;-1", "2;2", "2 1 0 0;0 2 0 0;0 0 -1 1;0 0 0 -1", "not-diagonalizable"
          // √2 and −√2, then i and −i, with blocks of 2 from conjugate chains.
          "0 2 1 0;1 0 0 1;0 0 0 2;0 0 1 0", "√2;-√2", "2;2", "√2 1 0 0;0 √2 0 0;0 0 -√2 1;0 0 0 -√2", "not-diagonalizable"
          "0 -1 1 0;1 0 0 1;0 0 0 -1;0 0 1 0", "i;-i", "2;2", "i 1 0 0;0 i 0 0;0 0 -i 1;0 0 0 -i", "not-diagonalizable"
          "0 0;0 0", "0", "1 1", "0 0;0 0", "diagonalizable"
          "0 1 2;0 0 3;0 0 0", "0", "3", "0 1 0;0 0 1;0 0 0", "not-diagonalizable"
          "0 0 1;0 0 0;0 0 0", "0", "2 1", "0 1 0;0 0 0;0 0 0", "not-diagonalizable"
          "5", "5", "1", "5", "diagonalizable" ]

    let limitText = "An intermediate fraction exceeds 16,384 bits."
    let unresolved = "Some eigenvalues are roots of a factor of degree 3 or more; they are shown as decimal approximations, without eigenvectors."
    let withoutP = "P is not shown: some eigenvalues have no exact form."
    let withoutJ = "J and the block sizes are not shown: p(λ) has a repeated factor of degree 4 or more that may factor further."

    [<TestMethod>]
    member _.TextbookExamples() =
        for text, values, sizes, j, status in textbook do
            let result = verify text false (rational text)
            Assert.AreSequenceEqual([| "λ"; "alg"; "geo"; "blocks"; "J"; "P" |], names result, text)
            Assert.AreEqual(values, show (output "λ" result), text)
            Assert.AreEqual(sizes, show (output "blocks" result), text)
            Assert.AreEqual(j, show (output "J" result), text)
            Assert.AreEqual(status, result.Status, text)
            Assert.IsEmpty(result.Warnings, text)
            // With roots, J and P are text only.
            let exact = not (values.Contains '√' || values.Contains 'i')
            for name in [ "J"; "P" ] do Assert.AreEqual(exact, (output name result).CanReuse, text)
            for name in [ "λ"; "alg"; "geo"; "blocks" ] do Assert.IsFalse((output name result).CanReuse, text)
        // Filled up with 0.
        Assert.AreEqual("3 0;2 1", show (output "blocks" (calculate false (blocks [ block "1" 2; block "4" 3; block "1" 1 ]))))
        // A diagonalizable matrix: P is that of eigen.
        let symmetric = rational "3 1 1;1 3 1;1 1 3"
        Assert.AreEqual(show (output "P" (MatrixEngine.Calculate(request "eigen" false symmetric))), show (output "P" (calculate false symmetric)))

    /// S·J·S⁻¹ gives J back.
    [<TestMethod>]
    member _.RandomSimilarMatrices() =
        for seed in 1 .. 6 do
            for x, sizes in
                [ blocks [ block "3" 3; block "3" 1; block "-1" 2; block "-1" 2; block "0" 1 ], "3 1;1 0;2 2"
                  blocks [ block "1/2" 2; block "1/2" 1; block "-2" 4 ], "2 1;4 0"
                  blocks [ chained "1 0 -2" 2; chained "1 0 -2" 1; block "1" 2 ], "2 1;2 0;2 1"
                  blocks [ chained "1 1 1" 2; chained "1 0 1" 1; block "5" 2 ], "2;1;1;2;2" ] do
                let a = similar seed x
                for isInteger in [ false; true ] do
                    Assert.AreEqual(sizes, show (output "blocks" (verify $"seed {seed}, {sizes}" isInteger a)), $"seed {seed}")

    /// The ranks converted from the rational f(A)^k are those of (A − λI)^k in ℚ(√d).
    [<TestMethod>]
    member _.RanksFromTheRationalFactor() =
        for seed in 1 .. 3 do
            for x in [ blocks [ chained "1 0 -2" 3; chained "1 0 -2" 1; block "1" 2 ]; blocks [ chained "1 1 1" 2; chained "1 1 1" 2 ]
                       blocks [ chained "1 -1 -1" 2; chained "1 0 1" 3 ]; rational "1/2 1 0;0 1/2 0;0 0 3" ] do
                let a = similar seed x
                let n = a.GetLength 0
                let la, l = Poly.toInteger a
                for value, multiplicity in (Eigen.spectrum none a).Values do
                    let lambda = match value with Eigen.RationalValue v -> Radical.ofRational 2I v | Eigen.RadicalValue q -> q
                    let field = Radical.field lambda.D
                    let shift = a |> Array2D.mapi (fun i j v -> let v = Radical.ofRational lambda.D v in if i = j then Radical.subtract v lambda else v)
                    let product (p: Quadratic[,]) =
                        Array2D.init n n (fun i j -> Seq.fold (fun sum k -> Radical.add sum (Radical.multiply p[i,k] shift[k,j])) field.Zero (seq { 0 .. n - 1 }))
                    let ranks = Eigen.shiftRanks none la l value multiplicity
                    let direct =
                        shift |> Seq.unfold (fun p ->
                            let _, pivots, _ = Elimination.reduce field (Trace(field, false, none)) false 0.0 n p
                            Some (pivots.Length, product p))
                        |> Seq.take ranks.Length |> Array.ofSeq
                    Assert.AreSequenceEqual(direct, ranks, $"seed {seed}, λ = {Eigen.valueText value}")
                    Assert.AreEqual(n - multiplicity, Array.last ranks)

    [<TestMethod>]
    member _.EigenvaluesWithoutAnExactForm() =
        // λ³ − λ − 1 once: structure and approximations, no P.
        let cubic = verify "cubic" false (rational "0 0 1;1 0 1;0 1 0")
        Assert.AreSequenceEqual([| "λ"; "alg"; "geo"; "blocks"; "J" |], names cubic)
        Assert.AreEqual("1;1;1", show (output "blocks" cubic))
        Assert.AreEqual("≈1.324717957", (output "λ" cubic).Display[0][0])
        Assert.AreEqual((output "λ" cubic).Display[0][0], (output "J" cubic).Display[0][0])
        Assert.AreEqual((output "λ" cubic).Cells[2][0], (output "J" cubic).Cells[2][2])
        Assert.IsFalse((output "J" cubic).CanReuse)
        Assert.AreSequenceEqual([| unresolved; withoutP |], Array.truncate 2 cubic.Warnings)
        // λ³ − 2 in blocks of 2 and 1 for each root, beside an exact eigenvalue with a block of 2.
        let mixed = verify "cubic twice" false (similar 2 (blocks [ chained "1 0 0 -2" 2; chained "1 0 0 -2" 1; block "4" 2 ]))
        Assert.AreEqual("2 0;2 1;2 1;2 1", show (output "blocks" mixed))
        Assert.AreEqual("2;3;3;3", show (output "alg" mixed))
        Assert.AreEqual("1;2;2;2", show (output "geo" mixed))
        let j = (output "J" mixed).Cells
        Assert.AreEqual("4 1 0", j[0] |> Array.take 3 |> String.concat " ")
        Assert.AreEqual("1010010010", [ for i in 0 .. 9 -> j[i][i + 1] ] |> String.concat "", "ones above the diagonal")

    /// Risk R1: q = (λ³ − 2)(λ³ − 3) twice, left unsplit.
    [<TestMethod>]
    member _.FactorsThatMayFactorFurther() =
        let different = blocks [ chained "1 0 0 -2" 1; chained "1 0 0 -2" 1; chained "1 0 0 -3" 2 ]
        let unknown = verify "different blocks" false different
        Assert.AreSequenceEqual([| "λ"; "alg" |], names unknown)
        Assert.AreEqual("2;2;2;2;2;2", show (output "alg" unknown))
        Assert.AreEqual("not-diagonalizable", unknown.Status)
        Assert.AreSequenceEqual([| unresolved; withoutJ |], Array.truncate 2 unknown.Warnings)
        // q(A) has its full null space at once: every block has the size 1, so J is known.
        let known = verify "diagonalizable" false (blocks [ for q in [ "1 0 0 -2"; "1 0 0 -3" ] do yield chained q 1; yield chained q 1 ])
        Assert.AreSequenceEqual([| "λ"; "alg"; "geo"; "blocks"; "J" |], names known)
        Assert.AreEqual("diagonalizable-complex", known.Status)
        Assert.AreEqual(String.Join(";", Array.create 6 "1 1"), show (output "blocks" known))
        let j, values = (output "J" known).Cells, (output "λ" known).Cells
        for a in 0 .. 11 do
            for b in 0 .. 11 do Assert.AreEqual((if a = b then values[a / 2][0] else "0"), j[a][b])
        Assert.AreSequenceEqual([| unresolved; withoutP |], Array.truncate 2 known.Warnings)

    [<TestMethod>]
    member _.IntegerChains() =
        let x = rational "1/2 1/3 1/5;0 1/2 1/7;0 0 1/2"
        let fractions = verify "fractions" false x
        let integers = verify "integers" true x
        Assert.AreEqual(show (output "J" fractions), show (output "J" integers))
        Assert.Contains("/", show (output "P" fractions))
        // One number for the whole chain, and no common factor is left.
        let p = (output "P" integers).Cells |> Array.map (Array.map BigInteger.Parse)
        Assert.AreEqual(1I, p |> Seq.collect id |> Seq.fold (fun g v -> BigInteger.GreatestCommonDivisor(g, v)) 0I)
        let before = (output "P" fractions).Cells |> Array.map (Array.map Rational.Parse)
        let factor = Rational.Divide(Rational.Create(p[2][2], 1I), before[2][2])
        for i in 0 .. 2 do
            for j in 0 .. 2 do Assert.AreEqual(string (p[i][j]), string (Rational.Multiply(factor, before[i][j])))
        let r = request "jordan" true x
        r.IntegerBasis <- true
        let chain = (MatrixEngine.Calculate r).Steps |> Array.find (fun s -> s.Kind = StepKind.JordanChain)
        Assert.AreEqual(string factor, chain.Factor)
        Assert.EndsWith($"(the chain times {factor} for integer entries)", chain.Description)

    [<TestMethod>]
    member _.ModeSizesAndCancellation() =
        Assert.IsFalse(MatrixEngine.SupportsFloat "jordan")
        Assert.IsTrue(MatrixEngine.SupportsExact "jordan")
        let fails (r: CalculationRequest) = (Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate r |> ignore)).Message
        let identity n = Array2D.init n n (fun i j -> if i = j then Rational.One else Rational.Zero)
        let floating = request "jordan" false (identity 2)
        floating.Mode <- ArithmeticMode.Float
        Assert.AreEqual("This operation requires exact mode.", fails floating)
        Assert.AreEqual("A square matrix is required.", fails (request "jordan" false (Array2D.create 2 3 Rational.One)))
        Assert.AreEqual("The Jordan form supports at most 32 × 32 matrices.", fails (request "jordan" false (identity 33)))
        // Too many bits inside one eigenvalue comes out as the plain message, not as an AggregateException.
        let large = Rational.Create(BigInteger.Pow(3I, 10000), 1I)
        let x = rational "1 0 0;0 1 0;0 0 1" |> Array2D.mapi (fun i j v -> if j = i + 1 then large else v)
        Assert.AreEqual(limitText, fails (request "jordan" false x))
        use cancelled = new CancellationTokenSource()
        let slow = similar 1 (chained "1 -2 -1" 8)
        cancelled.CancelAfter 30
        Assert.Throws<OperationCanceledException>(fun () ->
            while true do MatrixEngine.Calculate(request "jordan" false slow, cancelled.Token) |> ignore) |> ignore

    [<TestMethod>]
    member _.Steps() =
        let own (result: CalculationResult) =
            result.Steps |> Array.filter (fun s -> s.Kind = StepKind.JordanRanks || s.Kind = StepKind.JordanChain || s.Kind = StepKind.Diagonalize)
        let descriptions result = own result |> Array.map _.Description
        let result = calculate true (rational "2 1 0 0;0 2 0 1;0 0 2 0;0 0 0 2")
        Assert.AreEqual(StepKind.CharPolyTerm, result.Steps[0].Kind)
        Assert.AreSequenceEqual(
            [| "λ1 = 2 with alg = 4: N1 = A − λ1I"
               "k, rank N1^k, blocks of size ≥ k, blocks of size k: 4 − 4 = 0 is reached at k = 3; block sizes 3, 1"
               "Chain 1 of λ1, length 3: N1^3v = 0, N1^2v ≠ 0; N1^2v, N1v, v: columns 1 to 3 of P"
               "Chain 2 of λ1, length 1: N1v = 0; v: column 4 of P"
               "P: the chains as columns, in the order of λ"
               "J: the Jordan blocks in the same order"
               "AP"
               "PJ = AP (the matrix of the step before), so A = PJP^-1" |], descriptions result)
        let snapshots = own result |> Array.map (fun s -> show s.Snapshot)
        Assert.AreEqual("1 2 3;2 1 0;2 1 1;1 0 1", snapshots[1])
        // The chain is written as in P: its snapshot is the first three columns.
        Assert.AreEqual("1 0 0;0 1 0;0 0 0;0 0 1", snapshots[2])
        Assert.AreEqual(show (output "P" result), snapshots[4])
        Assert.AreEqual((output "P" result).Cells |> Array.map (Array.truncate 3 >> String.concat " ") |> String.concat ";", snapshots[2])
        // The rows of the rank table are labelled in TXT; the snapshot (JSON) stays numbers.
        Assert.AreSequenceEqual([| "k"; "rank"; "at-least"; "exactly" |], MatrixFiles.RowKinds((own result)[1]))
        Assert.IsNull(MatrixFiles.RowKinds((own result)[2]))
        let newLine = Environment.NewLine
        Assert.Contains(String.Join(newLine, "k                  : 1 2 3", "rank N1^k          : 2 1 0", "blocks of size ≥ k : 2 1 1", "blocks of size = k : 1 0 1"),
                        MatrixFiles.FormatReport(result, "txt"))
        // λ = 0: N = A is not shown again; a conjugate eigenvalue takes one step.
        let zero = (own (calculate true (rational "0 1;0 0")))[0]
        Assert.AreEqual("λ1 = 0 with alg = 2: N1 = A − λ1I = A", zero.Description)
        Assert.IsFalse(MatrixFiles.ShowsSnapshot zero)
        let conjugate = own (calculate true (rational "0 2 1 0;1 0 0 1;0 0 0 2;0 0 1 0")) |> Array.filter (fun s -> s.Reading = "conjugate") |> Array.exactlyOne
        Assert.AreEqual("λ2 = -√2 is the conjugate of λ1: the same blocks 2 and the conjugate chains, columns 3 to 4 of P", conjugate.Description)
        // Unsplit factors: the ranks of q(A); J at the end, without P.
        let cubic = descriptions (calculate true (blocks [ chained "1 0 0 -2" 2 ]))
        Assert.AreEqual("q1(λ) = λ^3-2 divides p(λ) 2 times; q1(A):", cubic[0])
        Assert.AreEqual("k, rank q1(A)^k, blocks of size ≥ k, blocks of size k (for each root): 6 − 2·3 = 0 is reached at k = 2; block sizes 2 for each root", cubic[1])
        Assert.AreEqual(3, cubic.Length)
        let unknown = descriptions (calculate true (blocks [ chained "1 0 0 -2" 1; chained "1 0 0 -2" 1; chained "1 0 0 -3" 2 ]))
        Assert.AreSequenceEqual([| "k, rank q1(A)^k: 12 − 2·6 = 0 is reached at k = 2; q1 may factor further, so its roots can have different blocks" |], unknown[1..])
        // Past 16 × 16: text and tables, no large snapshot; many eigenvalues share the 150 steps.
        let large = calculate true (blocks [ yield block "1" 16; for i in 2 .. 17 -> block (string i) 1 ])
        Assert.IsTrue(own large |> Array.forall (fun s -> s.Snapshot.Cells.Length < 5 && s.Kind <> StepKind.Diagonalize))
        Assert.IsTrue(large.Steps.Length <= 150)
        Assert.AreEqual(17, own large |> Array.filter (fun s -> s.Reading = "ranks") |> Array.length)
        CollectionAssert.Contains(large.Warnings, "Step limit reached (256 cells per snapshot, 150 snapshots).")
        // JSON: no new fields.
        use json = JsonDocument.Parse(MatrixFiles.FormatReport(result, "json"))
        let step = json.RootElement.GetProperty("Steps")[0]
        Assert.AreSequenceEqual([| "Description"; "Snapshot" |], [| for property in step.EnumerateObject() -> property.Name |])

    [<TestMethod>]
    member _.Latex() =
        let report isInteger x =
            let r = request "jordan" true x
            r.IntegerBasis <- isInteger
            LatexFormat.Report(r, MatrixEngine.Calculate r, LatexOptions(), none)
        for isInteger, x, expected in
            [ false, rational "2 1 0 0;0 2 0 1;0 0 2 0;0 0 0 2",
              [ @"\(\lambda_{1} = 2\) with \(\operatorname{alg} = 4\): \(N_{1} = A - \lambda_{1} I\)"
                @"\(k\), \(\operatorname{rank} N_{1}^{k}\), blocks of size \(\geq k\), blocks of size \(k\): \(4 - 4 = 0\) is reached at \(k = 3\); block sizes \(3, 1\)"
                @"Chain \(1\) of \(\lambda_{1}\), length \(3\): \(N_{1}^{3} v = 0\), \(N_{1}^{2} v \neq 0\); \(N_{1}^{2} v, N_{1} v, v\): columns \(1\) to \(3\) of \(P\)"
                "\\begin{array}{l|ccc}\nk & 1 & 2 & 3 \\\\ \\hline\n\\operatorname{rank} N_{1}^{k} & 2 & 1 & 0 \\\\\n\\text{blocks of size } \\geq k & 2 & 1 & 1 \\\\\n\\text{blocks of size } = k & 1 & 0 & 1\n\\end{array}"
                "J = \\left[\\begin{array}{ccc|c}\n2 & 1 & 0 & 0 \\\\\n0 & 2 & 1 & 0 \\\\\n0 & 0 & 2 & 0 \\\\ \\hline\n0 & 0 & 0 & 2\n\\end{array}\\right]"
                "% \\operatorname{blocks}: Jordan block sizes, one row for each eigenvalue, 1 x 2\n\\[\n\\operatorname{blocks} = "
                @"\(PJ\) \(= AP\) (the matrix of the step before), so \(A = PJP^{-1}\)" ]
              true, rational "1/2 1/3;0 1/2", [ @"(the chain times \(3\) for integer entries)" ]
              false, rational "0 2 1 0;1 0 0 1;0 0 0 2;0 0 1 0",
              [ @"\(\lambda_{2} = -\sqrt{2}\) is the conjugate of \(\lambda_{1}\): the same blocks \(2\) and the conjugate chains, columns \(3\) to \(4\) of \(P\)" ]
              // A diagonal J has no rules.
              false, rational "1 1;1 0", [ "J = \\begin{bmatrix}\n\\frac{1 + \\sqrt{5}}{2} & 0 \\\\\n0 & \\frac{1 - \\sqrt{5}}{2}\n\\end{bmatrix}" ]
              false, chained "1 0 0 -2" 2,
              [ @"\(q_{1}(\lambda) = \lambda^{3} - 2\) divides \(p(\lambda)\) \(2\) times; \(q_{1}(A)\):"; @"\approx 1.25992105"; "{array}{cc|cc|cc}"
                @"the eigenvalues marked \(\approx\) are not"; "\\item P is not shown: some eigenvalues have no exact form." ]
              false, blocks [ chained "1 0 0 -2" 1; chained "1 0 0 -2" 1; chained "1 0 0 -3" 2 ],
              [ @"\(q_{1}\) may factor further, so its roots can have different blocks"
                "\\item J and the block sizes are not shown: $p(\\lambda)$ has a repeated factor of degree 4 or more that may factor further." ] ] do
            let text = report isInteger x
            for part in expected do Assert.Contains(part, text)
            Assert.IsTrue(text |> Seq.forall Char.IsAscii)
            for step in (calculate true x).Steps do Assert.IsTrue(LatexFormat.Step(step, false) |> Seq.forall Char.IsAscii)
        // Wide matrices: smaller type, and scaled to the line only when that is not enough (then graphicx). Narrow
        // ones, and the matrices of older operations, stay as they are.
        let sized (text: string) = [ "{\\small"; "{\\footnotesize"; "{\\scriptsize"; "\\resizebox"; "{graphicx}" ] |> List.filter text.Contains
        Assert.AreSequenceEqual([], sized (report false (rational "2 1;0 2")))
        // An approximate J too wide for \scriptsize names its eigenvalues by their row of λ, at the normal size and
        // without graphicx: here twice (the step and the result), exact eigenvalues kept.
        let named = report false (blocks [ block "7" 2; chained "1 0 0 -2" 1; chained "1 0 0 -3" 1 ])
        Assert.AreSequenceEqual([], sized named)
        Assert.Contains("J = \\left[\\begin{array}{cc|c|c|c|c|c|c}\n7 & 1 & 0 & 0 & 0 & 0 & 0 & 0 \\\\\n0 & 7 & 0 & 0 & 0 & 0 & 0 & 0 \\\\ \\hline\n0 & 0 & \\tilde{\\lambda}_{2} & 0", named)
        Assert.Contains("\\tilde{\\lambda}_{7}\n\\end{array}\\right]\n\\]\nThe entries \\(\\tilde{\\lambda}_{i}\\) are the eigenvalues marked \\(\\approx\\): row \\(i\\) of \\(\\lambda\\) above.", named)
        Assert.Contains("row \\(i\\) of \\(\\lambda\\) in the result.", named)
        // A document of J alone has no λ, so the values are listed below it.
        let result = calculate false (blocks [ block "7" 2; chained "1 0 0 -2" 1; chained "1 0 0 -3" 1 ])
        let alone = LatexFormat.Document(output "J" result, "jordan", ArithmeticMode.Exact, LatexOptions())
        Assert.AreSequenceEqual([], sized alone)
        Assert.Contains("\\begin{aligned}\n\\tilde{\\lambda}_{2} & \\approx 1.44224957 \\\\\n\\tilde{\\lambda}_{3} & \\approx 1.25992105 \\\\", alone)
        let whole = LatexFormat.Document(result, "jordan", ArithmeticMode.Exact, LatexOptions())
        Assert.Contains("of \\(\\lambda\\) above.", whole)
        Assert.AreSequenceEqual([], sized whole)
        // Two blocks of one root share a name, and a narrower J keeps its values.
        let repeated = report false (blocks [ chained "1 0 0 -2" 2; chained "1 0 0 -3" 1 ])
        Assert.Contains("\\tilde{\\lambda}_{", repeated)
        let narrow = report false (chained "1 0 0 -2" 1)
        Assert.DoesNotContain("\\tilde{\\lambda}_{", narrow)
        let display (cell: string) count =
            let row = String.Join(" & ", Array.create count cell)
            fst (LatexFit.display $"J = \\begin{{bmatrix}}\n{row} \\\\\n{row}\n\\end{{bmatrix}}")
        for cell, count, expected in [ "1234567890", 5, []; "123456789", 6, [ "{\\small" ]; "1234567890", 6, [ "{\\footnotesize" ]; "1234567890", 7, [ "{\\scriptsize" ]; "1234567890", 9, [ "{\\scriptsize"; "\\resizebox" ] ] do
            Assert.AreSequenceEqual(expected, sized (display cell count), $"{count} columns")
        // A fraction is as wide as its longer part, not as both.
        Assert.IsLessThan(LatexFit.width "1234", LatexFit.width @"\frac{123}{456}")
        let wideInput = Array2D.init 2 12 (fun _ _ -> Rational.Create(123456789I, 1I))
        Assert.AreSequenceEqual([], sized (LatexFormat.Document(calculate false (rational "2 1;0 2") |> output "J", "transpose", ArithmeticMode.Exact, LatexOptions())))
        let r = CalculationRequest(Operation = "transpose", Mode = ArithmeticMode.Exact, A = cellsOf wideInput)
        Assert.AreSequenceEqual([], sized (LatexFormat.Report(r, MatrixEngine.Calculate r, LatexOptions(), none)))
        // A shortened J: the dots have no rules beside them, whatever is left out.
        let wide = output "J" (calculate false (blocks [ for i in 1 .. 12 -> block (string i) 2 ]))
        let long = LatexFormat.Output(wide, "jordan", ArithmeticMode.Exact, LatexOptions())
        Assert.Contains(@"{array}{cc|cc|cc|cccc}", long)
        Assert.Contains(@"\ddots", long)
        // The whitelist holds.
        let damaged = CalculationStep("", ResultMatrix("step", [||], [||], true), StepKind.JordanChain, 1, 0, 1, "\\input{x}", 0,
                                      { StepDetail.Empty with Reading = "chain"; FreeIndex = 1; Count = 1 })
        Assert.ThrowsExactly<ArgumentException>(fun () -> LatexFormat.Step(damaged, false) |> ignore) |> ignore
