namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Text.Json
open System.Text.RegularExpressions
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// v0.6.0 stage 4 and the three checks before it: a failing eigenspace in the parallel loop (lowered limit), the
/// same output on every run, λ≈ with proven digits only; then the steps of char-poly and exact eigen (four new
/// kinds, the snapshot budget), their LaTeX (radicals, λ, polynomials, names) and the reports.
[<TestClass>]
type EigenStepsTests() =
    let parse (text: string) =
        text.Split('\n') |> Array.map (fun row -> row.Split(',', StringSplitOptions.TrimEntries))

    let rational (x: string array array) = array2D x |> Array2D.map Rational.Parse

    let request operation mode steps (a: string array array) =
        CalculationRequest(Operation = operation, Mode = mode, A = a, ShowSteps = steps)

    let exact operation steps text = MatrixEngine.Calculate(request operation ArithmeticMode.Exact steps (parse text))

    let toText (x: Rational[,]) = Array.init (x.GetLength 0) (fun i -> Array.init (x.GetLength 1) (fun j -> string x[i,j]))

    let blockDiagonal (blocks: string list) =
        let parts = blocks |> List.map (fun b -> rational (parse b))
        let n = parts |> List.sumBy (fun b -> b.GetLength 0)
        let result = Array2D.create n n Rational.Zero
        let mutable offset = 0
        for b in parts do
            let k = b.GetLength 0
            for i in 0 .. k - 1 do
                for j in 0 .. k - 1 do result[offset + i, offset + j] <- b[i,j]
            offset <- offset + k
        result

    /// S·B·S⁻¹ with unit triangular integer factors, so the result stays an integer matrix.
    let similar (seed: int) (b: Rational[,]) =
        let random = Random(seed)
        let n = b.GetLength 0
        let lower = Array2D.init n n (fun i j -> if i = j then 1I elif i > j then BigInteger(random.Next(-1, 2)) else 0I)
        let upper = Array2D.init n n (fun i j -> if i = j then 1I elif i < j then BigInteger(random.Next(-1, 2)) else 0I)
        let product (a: BigInteger[,]) (c: BigInteger[,]) = Array2D.init n n (fun i j -> Seq.sum (seq { for k in 0 .. n - 1 -> a[i,k] * c[k,j] }))
        let inverse (m: BigInteger[,]) isLower =
            let x = Array2D.zeroCreate<BigInteger> n n
            for c in 0 .. n - 1 do
                for i in (if isLower then [ 0 .. n - 1 ] else [ n - 1 .. -1 .. 0 ]) do
                    let others = if isLower then [ 0 .. i - 1 ] else [ i + 1 .. n - 1 ]
                    x[i,c] <- (if i = c then 1I else 0I) - (others |> List.sumBy (fun k -> m[i,k] * x[k,c]))
            x
        let s = product lower upper |> Array2D.map (fun v -> Rational.Create(v, 1I))
        let si = product (inverse upper false) (inverse lower true) |> Array2D.map (fun v -> Rational.Create(v, 1I))
        let multiply (a: Rational[,]) (c: Rational[,]) =
            Array2D.init n n (fun i j ->
                let mutable sum = Rational.Zero
                for k in 0 .. n - 1 do sum <- Rational.Add(sum, Rational.Multiply(a[i,k], c[k,j]))
                sum)
        multiply (multiply s b) si

    /// What a TeX run would reject first, checked without TeX (none is installed): ASCII only, balanced braces,
    /// \left/\right, \begin/\end, \[ \] and \( \).
    let wellFormed (latex: string) =
        let body = Regex.Replace(latex, "(?m)^%.*$", "")
        Assert.IsTrue(latex |> Seq.forall (fun c -> int c < 128), "ASCII only")
        let mutable depth = 0
        for c in body.Replace("\\{", "").Replace("\\}", "") do
            if c = '{' then depth <- depth + 1
            elif c = '}' then depth <- depth - 1
            Assert.IsTrue(depth >= 0, "braces")
        Assert.AreEqual(0, depth, "braces")
        let count (pattern: string) = Regex.Matches(body, pattern).Count
        Assert.AreEqual(count @"\\left(?![a-zA-Z])", count @"\\right(?![a-zA-Z])", "\\left and \\right")
        let environments (word: string) =
            Regex.Matches(body, $@"\\{word}\{{(\w+)\}}") |> Seq.map (fun m -> m.Groups[1].Value) |> Seq.sort |> Array.ofSeq
        CollectionAssert.AreEqual(environments "begin", environments "end", "\\begin and \\end")
        Assert.AreEqual(count @"\\\[", count @"\\\]", "\\[ \\]")
        Assert.AreEqual(count @"\\\(", count @"\\\)", "\\( \\)")

    let examples =
        [ "2,1\n1,2"; "1,2,3\n0,4,5\n0,0,6"; "3,1,1\n1,3,1\n1,1,3"; "2,1\n0,2"; "1,1\n1,0"; "0,-1\n1,0"; "2,1,0\n1,2,1\n0,1,2"
          "0,0,1\n1,0,1\n0,1,0" ]

    // ---- The three checks before stage 4 ----

    [<TestMethod>]
    member _.AFailingEigenspaceInTheParallelLoopIsNotWrapped() =
        let message = "An intermediate fraction exceeds 16,384 bits."
        // λ = 3 has the eigenvector (300, 1, 0, 0): 9 bits, past a lowered limit of 8; the others fit.
        let one = blockDiagonal [ "2,300\n0,3"; "1,1\n1,0" ]
        // Two eigenspaces past it (λ = 3 and λ = 7) at the same time.
        let two = blockDiagonal [ "2,300\n0,3"; "5,700\n0,7"; "0,-1\n1,0" ]
        for x in [ one; two ] do
            for steps in [ false; true ] do
                let error = Assert.ThrowsExactly<ArgumentException>(fun () ->
                    Eigen.decomposeWith 8L Eigen.floatEigenvalues steps false CancellationToken.None x |> ignore)
                Assert.AreEqual(message, error.Message)
            let error = Assert.ThrowsExactly<ArgumentException>(fun () ->
                Eigen.exactEigenWith 8L Eigen.floatEigenvalues (request "eigen" ArithmeticMode.Exact false (toText x)) CancellationToken.None |> ignore)
            Assert.AreEqual(message, error.Message)
            // At the real limit every eigenspace fits.
            Assert.IsTrue((Eigen.decompose false CancellationToken.None x).Spaces.Length >= 4)

    [<TestMethod>]
    member _.EveryRunGivesTheSameOutput() =
        // Radicals (real and complex), rational values with a Jordan block, an unsplit cubic: dense 11 × 11.
        let x = similar 11 (blockDiagonal [ "1,1\n1,0"; "0,-1\n1,0"; "0,0,1\n1,0,1\n0,1,0"; "2,1\n0,2"; "0,2\n1,0" ])
        let a = toText x
        for steps in [ false; true ] do
            let reports =
                [ for _ in 1 .. 5 ->
                    let result = MatrixEngine.Calculate(request "eigen" ArithmeticMode.Exact steps a)
                    MatrixFiles.FormatReport(result, "txt"), MatrixFiles.FormatReport(result, "json"),
                    LatexFormat.Report(request "eigen" ArithmeticMode.Exact steps a, result, LatexOptions(), CancellationToken.None) ]
            for r in reports do Assert.AreEqual(reports.Head, r)
        // E1, E2, … follow λ, which follows D11.
        let result = MatrixEngine.Calculate(request "eigen" ArithmeticMode.Exact false a)
        let lambda = (result.Outputs |> Array.find (fun o -> o.Name = "λ")).Cells |> Array.map Array.head
        CollectionAssert.AreEqual([| "2"; "(1+√5)/2"; "√2"; "(1-√5)/2"; "-√2"; "i"; "-i" |], lambda)
        let d = Eigen.decompose false CancellationToken.None x
        CollectionAssert.AreEqual(lambda, d.Spaces |> Array.map (fun (v, _, _) -> Eigen.valueText v))

    [<TestMethod>]
    member _.ApproximationsShowOnlyProvenDigits() =
        // λ³ − λ − 1: the bound proves the plastic number to about 15 digits.
        let plastic = 1.3247179572447460259609088544780973407344
        let q = [| Rational.One; Rational.Zero; Rational.Parse "-1"; Rational.Parse "-1" |]
        let roots, errors = Eigen.certify q (Poly.approximateRoots q)
        let real = roots |> Array.findIndex (fun z -> z.Imaginary = 0.0)
        Assert.IsTrue(abs (roots[real].Real - plastic) <= errors[real], "the bound holds")
        Assert.IsTrue(errors |> Array.forall (fun e -> e < 1e-13), "and is small")
        // Poor approximations are polished by Newton's method before the bound.
        let poor = roots |> Array.map (fun z -> z + Complex(1e-4, 1e-4 * z.Imaginary))
        let polished, bounds = Eigen.certify q poor
        Assert.IsTrue(bounds |> Array.forall (fun e -> e < 1e-13))
        Assert.IsTrue(abs ((polished |> Array.find (fun z -> abs z.Imaginary < 1e-12)).Real - plastic) < 1e-13)
        // Coinciding approximations prove nothing.
        let _, none = Eigen.certify q [| Complex(7.0, 0.0); Complex(7.0, 0.0); Complex(7.0, 0.0) |]
        Assert.IsTrue(none |> Array.forall Double.IsPositiveInfinity)
        // In eigen: 10 digits are proven, so no warning; 17 cannot all be, so fewer digits and a warning.
        let companion = parse "0,0,1\n1,0,1\n0,1,0"
        let at precision =
            MatrixEngine.Calculate(CalculationRequest(Operation = "eigen", Mode = ArithmeticMode.Exact, A = companion, Precision = precision))
        let ten = at 10
        Assert.AreEqual("≈1.324717957", (ten.Outputs |> Array.find (fun o -> o.Name = "λ≈")).Display[0][0])
        Assert.IsFalse(ten.Warnings |> Array.exists (fun w -> w.Contains "λ≈"))
        let seventeen = at 17
        let shown = (seventeen.Outputs |> Array.find (fun o -> o.Name = "λ≈")).Display[0][0]
        StringAssert.StartsWith(shown, "≈1.3247179572447")
        Assert.IsTrue(shown.Length < "≈1.3247179572447460".Length, shown)
        CollectionAssert.Contains(seventeen.Warnings, "Some approximations λ≈ are shown with fewer digits: only those digits are proven.")
        // Approximations that prove nothing: one digit and a warning, never a precise-looking wrong value.
        let seven (_: Rational[,]) = [| Complex(7.0, 0.0); Complex(7.0, 0.0); Complex(7.0, 0.0) |]
        let r = Eigen.exactEigenWith Poly.bitLimit seven (request "eigen" ArithmeticMode.Exact false companion) CancellationToken.None
        CollectionAssert.AreEqual([| "≈7"; "≈7"; "≈7" |], (r.Outputs |> Array.find (fun o -> o.Name = "λ≈")).Display |> Array.map Array.head)
        CollectionAssert.Contains(r.Warnings, "Some approximations λ≈ could not be confirmed; treat them as rough estimates.")

    // ---- Steps ----

    [<TestMethod>]
    member _.CharacteristicPolynomialSteps() =
        let readings (result: CalculationResult) = result.Steps |> Array.map (fun s -> s.Reading)
        // n = 1: λI − A, p(λ) and the two checks.
        CollectionAssert.AreEqual([| "matrix"; "polynomial"; "trace"; "determinant" |], readings (exact "char-poly" true "5"))
        // n = 2 to 4: one term per entry of the first row; for n = 3 each 2 × 2 minor written out.
        for text, n in [ "2,1\n1,2", 2; "2,1,0\n1,2,1\n0,1,2", 3; "1,2,0,0\n3,4,1,0\n0,1,2,1\n0,0,1,1/2", 4 ] do
            let result = exact "char-poly" true text
            let terms = result.Steps |> Array.filter (fun s -> s.Reading = "term")
            Assert.AreEqual(n, terms.Length)
            Assert.IsTrue(terms |> Array.forall (fun s -> s.Kind = StepKind.CharPolyTerm && s.Row = 1 && s.Depth = 1))
            Assert.IsTrue(terms |> Array.forall (fun s -> (n = 3) = not (isNull s.Terminal)))
            // The terms add up to p(λ).
            let polynomial (list: string) = list.Split(' ') |> Array.map Rational.Parse
            let sum =
                terms |> Array.map (fun s -> polynomial s.Value)
                |> Array.fold (fun (acc: Rational[]) p ->
                    let width = max acc.Length p.Length
                    let pad (v: Rational[]) = Array.append (Array.create (width - v.Length) Rational.Zero) v
                    Array.map2 (fun a b -> Rational.Add(a, b)) (pad acc) (pad p)) [| Rational.Zero |]
            let p = (result.Steps |> Array.find (fun s -> s.Reading = "polynomial")).Value
            CollectionAssert.AreEqual(p.Split(' '), sum |> Array.map string |> Array.skipWhile (fun c -> c = "0" && false))
            Assert.AreEqual(String.Join(" ", result.Outputs[0].Cells[0]), p)
        // n = 5: no expansion (D4).
        let five = exact "char-poly" true "1,2,0,0,0\n3,4,1,0,0\n0,1,2,1,0\n0,0,1,1,1\n0,0,0,1,1"
        CollectionAssert.AreEqual([| "matrix"; "polynomial"; "trace"; "determinant" |], readings five)
        // The snapshot λI − A.
        CollectionAssert.AreEqual([| "λ-2"; "-1" |], (exact "char-poly" true "2,1\n1,2").Steps[0].Snapshot.Cells[0])
        CollectionAssert.AreEqual([| "λ+1/2"; "-3" |], (exact "char-poly" true "-1/2,3\n0,1").Steps[0].Snapshot.Cells[0])
        // Floating point: never empty either; without steps nothing changes.
        let float = MatrixEngine.Calculate(request "char-poly" ArithmeticMode.Float true (parse "2,1\n1,2.5"))
        CollectionAssert.AreEqual([| "matrix"; "polynomial"; "trace"; "determinant" |], readings float)
        CollectionAssert.AreEqual([| "λ-2"; "-1" |], float.Steps[0].Snapshot.Cells[0])
        Assert.AreEqual(0, (exact "char-poly" false "2,1\n1,2").Steps.Length)
        Assert.AreEqual(0, (exact "eigen" false "2,1\n1,2").Steps.Length)

    [<TestMethod>]
    member _.EigenSteps() =
        let result = exact "eigen" true "2,1,0\n1,2,1\n0,1,2"
        let steps = result.Steps
        let kinds = steps |> Array.map (fun s -> s.Kind) |> Array.distinct
        CollectionAssert.AreEqual(
            [| StepKind.CharPolyTerm; StepKind.SyntheticDivision; StepKind.QuadraticRoots; StepKind.ReadBasis; StepKind.DivideRow
               StepKind.SubtractRowMultiple; StepKind.SwapRows; StepKind.Diagonalize |], kinds)
        let division = steps |> Array.find (fun s -> s.Kind = StepKind.SyntheticDivision)
        Assert.AreEqual("2", division.Value)
        Assert.AreEqual("1 -6 10 -4", division.Minor)
        Assert.AreEqual("1 -4 2", division.Element)
        CollectionAssert.AreEqual([| "1"; "-4"; "2"; "0" |], division.Snapshot.Cells[2])
        let quadratic = steps |> Array.find (fun s -> s.Kind = StepKind.QuadraticRoots)
        Assert.AreEqual("8", quadratic.Value)
        Assert.AreEqual("2±√2", quadratic.Element)
        let factored = steps |> Array.find (fun s -> s.Reading = "factored")
        CollectionAssert.AreEqual([| "1 -2"; "1"; "1 -4 2"; "1" |], factored.Terminal)
        // Each eigenspace in the order of λ: A − λI, then its reading; E3 is the conjugate of E1.
        let shifts = steps |> Array.filter (fun s -> s.Reading = "shift")
        CollectionAssert.AreEqual([| "E1"; "E2" |], shifts |> Array.map (fun s -> s.Space))
        CollectionAssert.AreEqual([| "2+√2"; "2" |], shifts |> Array.map (fun s -> s.Value))
        let conjugate = steps |> Array.find (fun s -> s.Reading = "conjugate")
        Assert.AreEqual("E3", conjugate.Space)
        Assert.AreEqual(1, conjugate.FreeIndex)
        CollectionAssert.AreEqual([| "P"; "D"; "AP"; "PD" |], steps |> Array.filter (fun s -> s.Kind = StepKind.Diagonalize) |> Array.map (fun s -> s.Reading))
        // Steps whose text says everything have no snapshot (PD would repeat AP; p(λ), the checks, the quadratic
        // formula and the factored p(λ) would repeat their own text); every other new step shows one.
        let textOnly = set [ "polynomial"; "trace"; "determinant"; "factored"; "quadratic"; "PD" ]
        for step in steps do
            let shows = MatrixFiles.ShowsSnapshot step
            Assert.AreEqual(not (textOnly.Contains step.Reading), shows, step.Description)
            if not shows then Assert.AreEqual(0, step.Snapshot.Cells.Length, step.Description)
        let ap = steps |> Array.find (fun s -> s.Reading = "AP")
        Assert.AreEqual(3, ap.Snapshot.Cells.Length)
        // Each term names its submatrix: the entry and cofactor of λI − A, then M1j.
        let term = steps |> Array.find (fun s -> s.Reading = "term" && s.Column = 2)
        StringAssert.StartsWith(term.Description, "(λI−A)12·C12 = ")
        StringAssert.EndsWith(term.Description, "; M12 (row 1 and column 2 removed):")
        CollectionAssert.AreEqual([| [| "-1"; "-1" |]; [| "0"; "λ-2" |] |], term.Snapshot.Cells)
        // TXT: a text-only step is one line, the next step follows at once.
        let txt = MatrixFiles.FormatReport(exact "eigen" true "1,1\n1,0", "txt").Replace("\r\n", "\n")
        StringAssert.Contains(txt, "4. p(λ) = λ^2-λ-1\n5. tr(A) = 1 = −c1\n6. det(A) = -1 = (−1)^2·c2\n7. ")
        // p(λ) = λ² − λ − 1 is one factor: no "factored" step repeats it.
        Assert.IsFalse((exact "eigen" true "1,1\n1,0").Steps |> Array.exists (fun s -> s.Reading = "factored"))
        // Repeated roots: one division per multiplicity; no Diagonalize for a Jordan block.
        let jordan = exact "eigen" true "2,1\n0,2"
        Assert.AreEqual(2, jordan.Steps |> Array.filter (fun s -> s.Kind = StepKind.SyntheticDivision) |> Array.length)
        Assert.IsFalse(jordan.Steps |> Array.exists (fun s -> s.Kind = StepKind.Diagonalize))
        // The integer option adds the scaling of each vector.
        let integer = MatrixEngine.Calculate(CalculationRequest(Operation = "eigen", Mode = ArithmeticMode.Exact, A = parse "1,1\n1,0", ShowSteps = true, IntegerBasis = true))
        let scaling = integer.Steps |> Array.find (fun s -> s.Reading = "integer")
        Assert.AreEqual("2", scaling.Factor)
        CollectionAssert.AreEqual([| "1+√5"; "2" |], scaling.Snapshot.Cells |> Array.map Array.head)

    [<TestMethod>]
    member _.SnapshotBudget() =
        // 16 distinct rational eigenvalues on a dense 16 × 16: far more row operations than 150 snapshots.
        let x = similar 16 (Array2D.init 16 16 (fun i j -> if i = j then Rational.Create(BigInteger(i - 7), 1I) else Rational.Zero))
        let result = MatrixEngine.Calculate(request "eigen" ArithmeticMode.Exact true (toText x))
        Assert.IsTrue(result.Steps.Length <= 150)
        CollectionAssert.Contains(result.Warnings, "Step limit reached (256 cells per snapshot, 150 snapshots).")
        // Every eigenspace keeps A − λI, its RREF (unless all its row operations show) and its reading; P, D, AP,
        // PD stay.
        for k in 1 .. 16 do
            let space = result.Steps |> Array.filter (fun s -> s.Space = $"E{k}") |> Array.map (fun s -> s.Reading)
            Assert.IsTrue(space = [| "shift"; "rref"; "free-variable" |] || space = [| "shift"; "free-variable" |], $"E{k}")
        Assert.IsTrue(result.Steps |> Array.exists (fun s -> s.Reading = "rref"))
        wellFormed (LatexFormat.Report(request "eigen" ArithmeticMode.Exact true (toText x), result, LatexOptions(), CancellationToken.None))
        Assert.AreEqual(4, result.Steps |> Array.filter (fun s -> s.Kind = StepKind.Diagonalize) |> Array.length)
        // 20 × 20: A − λI is past 256 cells, but the readings still show; no snapshot past 256 cells.
        let big = similar 20 (Array2D.init 20 20 (fun i j -> if i = j then Rational.Create(BigInteger(i % 4), 1I) else Rational.Zero))
        let r = MatrixEngine.Calculate(request "eigen" ArithmeticMode.Exact true (toText big))
        Assert.IsTrue(r.Steps |> Array.forall (fun s -> s.Snapshot.Cells.Length = 0 || s.Snapshot.Cells.Length * s.Snapshot.Cells[0].Length <= 256))
        Assert.AreEqual(20, r.Steps |> Array.filter (fun s -> s.Reading = "free-variable") |> Array.length)
        CollectionAssert.Contains(r.Warnings, "Step limit reached (256 cells per snapshot, 150 snapshots).")

    // ---- LaTeX ----

    [<TestMethod>]
    member _.RadicalPolynomialAndApproximateCells() =
        let cases =
            [ "(1+√5)/2", "\\frac{1 + \\sqrt{5}}{2}"; "(1-√5)/4", "\\frac{1 - \\sqrt{5}}{4}"; "2-√2", "2 - \\sqrt{2}"
              "-√3/3", "-\\frac{\\sqrt{3}}{3}"; "3√5", "3\\sqrt{5}"; "√2", "\\sqrt{2}"; "1+2i", "1 + 2i"; "1+i", "1 + i"
              "i", "i"; "-i", "-i"; "(1-i√3)/2", "\\frac{1 - i\\sqrt{3}}{2}"; "2i√3", "2i\\sqrt{3}"; "i√3/3", "\\frac{i\\sqrt{3}}{3}"
              "i/2", "\\frac{i}{2}"; "(-3+4i)/5", "\\frac{-3 + 4i}{5}"; "1+√5", "1 + \\sqrt{5}"
              "(1±√5)/2", "\\frac{1 \\pm \\sqrt{5}}{2}"; "1±2i", "1 \\pm 2i"; "±i", "\\pm i"; "±√3/3", "\\pm \\frac{\\sqrt{3}}{3}"
              "2±√2", "2 \\pm \\sqrt{2}"
              "≈1.324717957", "\\approx 1.324717957"; "≈-0.66+0.56i", "\\approx -0.66 + 0.56i"; "≈7", "\\approx 7"
              "λ", "\\lambda"; "λ-2", "\\lambda - 2"; "λ+1/2", "\\lambda + \\frac{1}{2}"; "λ-1.5E-05", "\\lambda - \\left(1.5 \\times 10^{-5}\\right)" ]
        for cell, latex in cases do Assert.AreEqual(latex, LatexFormat.Cell(cell, false), cell)
        Assert.AreEqual("\\lambda + 0.\\overline{3}", LatexFormat.Cell("λ+1/3", true))
        for bad in [ "√"; "√-5"; "1+√"; "2√2√2"; "(1+√5)/0"; "-√3/0"; "λλ"; "λ--2"; "λ-"; "λ+-1"; "≈"; "≈≈1"; "≈x"; "xy"; "\\sqrt{2}"
                     "(1+√5)"; "1+√5/2"; "√5i"; "i√"; "λ^-2" ] do
            Assert.ThrowsExactly<ArgumentException>((fun () -> LatexFormat.Cell(bad, false) |> ignore), bad) |> ignore

    [<TestMethod>]
    member _.NamesAndPolynomials() =
        let options = LatexOptions()
        let mixed = toText (blockDiagonal [ "1,1\n1,0"; "0,0,1\n1,0,1\n0,1,0"; "1/2" ])
        let result = MatrixEngine.Calculate(request "eigen" ArithmeticMode.Exact false mixed)
        let snippet = LatexFormat.Result(result, "eigen", ArithmeticMode.Exact, options)
        for expected in [ "p(\\lambda) = \\lambda^{6} - "; "\\lambda = \\begin{bmatrix}"; "\\operatorname{alg} = "; "\\operatorname{geo} = "
                          "E_{\\lambda_{1}} = "; "E_{\\lambda_{3}} = "; "q_{1}(\\lambda) = \\lambda^{3} - \\lambda - 1"
                          "\\tilde{\\lambda} = "; "\\approx 1.324717957" ] do
            StringAssert.Contains(snippet, expected)
        wellFormed snippet
        wellFormed (LatexFormat.Document(result, "eigen", ArithmeticMode.Exact, options))
        for output in result.Outputs do
            wellFormed (LatexFormat.Output(output, "eigen", ArithmeticMode.Exact, options))
            wellFormed (LatexFormat.Document(output, "eigen", ArithmeticMode.Exact, options))
        // p(λ): fractions, coefficients 1 left out, float exponents in parentheses.
        let p text = LatexFormat.Output((exact "char-poly" false text).Outputs[0], "char-poly", ArithmeticMode.Exact, options)
        StringAssert.Contains(p "2,1\n1,2", "p(\\lambda) = \\lambda^{2} - 4\\lambda + 3")
        StringAssert.Contains(p "1/2,0\n0,1", "p(\\lambda) = \\lambda^{2} - \\frac{3}{2}\\lambda + \\frac{1}{2}")
        StringAssert.Contains(p "0,0\n0,0", "p(\\lambda) = \\lambda^{2}\n")
        let tiny = MatrixEngine.Calculate(request "char-poly" ArithmeticMode.Float false [| [| "1e-5" |] |])
        StringAssert.Contains(LatexFormat.Output(tiny.Outputs[0], "char-poly", ArithmeticMode.Float, options),
                              "p(\\lambda) = \\lambda - 1 \\times 10^{-5}")
        // Only these names: E0, E100, q0(λ) are not.
        for name in [ "E0"; "E100"; "q0(λ)"; "q1(x)"; "E1 " ] do
            Assert.ThrowsExactly<ArgumentException>((fun () ->
                LatexFormat.Output(ResultMatrix(name, [| [| "1" |] |], [| [| "1" |] |], false), "eigen", ArithmeticMode.Exact, options) |> ignore), name) |> ignore

    [<TestMethod>]
    member _.StepLatex() =
        let steps = (exact "eigen" true "2,1,0\n1,2,1\n0,1,2").Steps
        let latex reading = LatexFormat.Step(steps |> Array.find (fun s -> s.Reading = reading), false)
        Assert.AreEqual("\\lambda I - A\\text{: the characteristic polynomial is } p(\\lambda) = \\det(\\lambda I - A)", latex "matrix")
        Assert.AreEqual("p(\\lambda) = \\lambda^{3} - 6\\lambda^{2} + 10\\lambda - 4", latex "polynomial")
        Assert.AreEqual("\\operatorname{tr}(A) = 6 = -c_{1}", latex "trace")
        Assert.AreEqual("\\det(A) = 4 = (-1)^{3} c_{3}", latex "determinant")
        Assert.AreEqual("(\\lambda I - A)_{1,2} C_{1,2} = \\left(-1\\right) \\cdot (-1)^{1+2} \\cdot \\left(\\left(-1\\right) \\cdot \\left(\\lambda - 2\\right) - \\left(-1\\right) \\cdot 0\\right) = -\\lambda + 2\\text{; } M_{1,2} \\text{ (row 1 and column 2 removed):}",
                        LatexFormat.Step(steps |> Array.find (fun s -> s.Reading = "term" && s.Column = 2), false))
        Assert.AreEqual("p(\\lambda) = \\left(\\lambda - 2\\right) \\left(\\lambda^{2} - 4\\lambda + 2\\right)", latex "factored")
        Assert.AreEqual("\\lambda = 2\\text{: } \\lambda^{3} - 6\\lambda^{2} + 10\\lambda - 4 = \\left(\\lambda - 2\\right)\\left(\\lambda^{2} - 4\\lambda + 2\\right)", latex "root")
        Assert.AreEqual("\\lambda^{2} - 4\\lambda + 2 = 0\\text{: } \\Delta = 8 \\Rightarrow \\lambda = 2 \\pm \\sqrt{2}", latex "quadratic")
        Assert.AreEqual("E_{\\lambda_{1}}\\text{: } A - \\lambda_{1} I\\text{, } \\lambda_{1} = 2 + \\sqrt{2}", latex "shift")
        Assert.AreEqual("E_{\\lambda_{3}} = \\overline{E_{\\lambda_{1}}} \\text{ (conjugate entries: } \\sqrt{d} \\to -\\sqrt{d})", latex "conjugate")
        Assert.AreEqual("PD = AP \\text{ (the matrix of the step before), so } A = PDP^{-1}", latex "PD")
        Assert.AreEqual("\\text{Check: } AP", latex "AP")
        // Row operations with radical factors.
        CollectionAssert.Contains(steps |> Array.map (fun s -> LatexFormat.Step(s, false)), "R_1 \\div \\left(-\\sqrt{2}\\right)")
        CollectionAssert.Contains(steps |> Array.map (fun s -> LatexFormat.Step(s, false)), "R_1 \\leftarrow R_1 + \\frac{\\sqrt{2}}{2}R_2")
        // A n = 4 term with a polynomial minor; a factored p(λ) with powers; a zero root.
        let four = (exact "char-poly" true "1,2,0,0\n3,4,1,0\n0,1,2,1\n0,0,1,1/2").Steps |> Array.find (fun s -> s.Reading = "term")
        StringAssert.StartsWith(LatexFormat.Step(four, false), "(\\lambda I - A)_{1,1} C_{1,1} = \\left(\\lambda - 1\\right) \\cdot (-1)^{1+1} \\cdot \\left(\\lambda^{3} - ")
        let repeated = (exact "eigen" true "0,0,0\n0,2,1\n0,0,2").Steps |> Array.find (fun s -> s.Reading = "factored")
        Assert.AreEqual("p(\\lambda) = \\left(\\lambda - 2\\right)^{2} \\lambda", LatexFormat.Step(repeated, false))

    [<TestMethod>]
    member _.StretchedDocumentsAndNamedMinors() =
        let options = LatexOptions()
        let stretch = "\\renewcommand{\\arraystretch}{1.4}\n"
        let fib = exact "eigen" false "1,1\n1,0"
        // Matrices with \sqrt (or \frac) in a v0.6.0 output: rows stretched, as in reports.
        StringAssert.Contains(LatexFormat.Document(fib, "eigen", ArithmeticMode.Exact, options), stretch)
        let p = fib.Outputs |> Array.find (fun o -> o.Name = "P")
        StringAssert.Contains(LatexFormat.Document(p, "eigen", ArithmeticMode.Exact, options), stretch)
        // Not for integer-only or floating-point outputs, nor for older operations (their documents are unchanged).
        let alg = fib.Outputs |> Array.find (fun o -> o.Name = "alg")
        Assert.IsFalse(LatexFormat.Document(alg, "eigen", ArithmeticMode.Exact, options).Contains stretch)
        let float = MatrixEngine.Calculate(request "eigen" ArithmeticMode.Float false (parse "1,1\n1,0"))
        Assert.IsFalse(LatexFormat.Document(float, "eigen", ArithmeticMode.Float, options).Contains stretch)
        let inverse = exact "inverse" false "1,2\n3,4"
        Assert.IsFalse(LatexFormat.Document(inverse, "inverse", ArithmeticMode.Exact, options).Contains stretch)
        // In a report each term of the expansion shows its submatrix by name.
        let r = request "eigen" ArithmeticMode.Exact true (parse "1,1\n1,0")
        let report = LatexFormat.Report(r, MatrixEngine.Calculate r, options, CancellationToken.None)
        StringAssert.Contains(report, "\\[\nM_{1,1} = \\begin{bmatrix}\n\\lambda\n\\end{bmatrix}\n\\]")
        StringAssert.Contains(report, "\\[\nM_{1,2} = \\begin{bmatrix}\n-1\n\\end{bmatrix}\n\\]")
        wellFormed report

    [<TestMethod>]
    member _.ReportsForTheExamples() =
        let options = LatexOptions()
        for text in examples do
            for steps in [ false; true ] do
                for repeating in [ false; true ] do
                    let r = request "eigen" ArithmeticMode.Exact steps (parse text)
                    let result = MatrixEngine.Calculate r
                    options.RepeatingDecimals <- repeating
                    let report = LatexFormat.Report(r, result, options, CancellationToken.None)
                    wellFormed report
                    wellFormed (LatexFormat.Document(result, "eigen", ArithmeticMode.Exact, options))
                    wellFormed (LatexFormat.Result(result, "eigen", ArithmeticMode.Exact, options))
                    Assert.AreEqual(steps, report.Contains "\\subsection*{Steps}")
                    // TXT shows every step; JSON writes steps with their two fields only (no new fields).
                    let txt = MatrixFiles.FormatReport(result, "txt", repeating)
                    for i in 1 .. result.Steps.Length do StringAssert.Contains(txt, $"\n{i}. ")
                    use json = JsonDocument.Parse(MatrixFiles.FormatReport(result, "json"))
                    for step in json.RootElement.GetProperty("Steps").EnumerateArray() do
                        CollectionAssert.AreEqual([| "Description"; "Snapshot" |], step.EnumerateObject() |> Seq.map (fun p -> p.Name) |> Array.ofSeq)
        for text in [ "2,1,0\n1,2,1\n0,1,2"; "1/2,1/3\n1/4,1/5"; "1,2,0,0\n3,4,1,0\n0,1,2,1\n0,0,1,1/2" ] do
            for mode in [ ArithmeticMode.Exact; ArithmeticMode.Float ] do
                let r = request "char-poly" mode true (parse text)
                wellFormed (LatexFormat.Report(r, MatrixEngine.Calculate r, LatexOptions(), CancellationToken.None))

    /// v0.6.0 refused the LaTeX report of a result whose warnings hold λ ("The text has characters LaTeX output does
    /// not allow.").
    [<TestMethod>]
    member _.WarningsWithFormulas() =
        // Two companion blocks of λ³ − 2: an unsplit factor that divides p(λ) twice.
        let r = request "eigen" ArithmeticMode.Exact false (parse "0,0,2,0,0,0\n1,0,0,0,0,0\n0,1,0,0,0,0\n0,0,0,0,0,2\n0,0,0,1,0,0\n0,0,0,0,1,0")
        let report = LatexFormat.Report(r, MatrixEngine.Calculate r, LatexOptions(), CancellationToken.None)
        wellFormed report
        StringAssert.Contains(report, "\\item Some factors $q(\\lambda)$ divide $p(\\lambda)$ more than once; $\\tilde{\\lambda}$ lists each of their roots once.\n")
        // Every other warning of Core with a symbol; √, superscripts and a lone ≈ are in none of them.
        let convert (warning: string) =
            let result = CalculationResult([||], [||], "", Nullable(), [| warning |])
            let text = LatexFormat.Report(r, result, LatexOptions(), CancellationToken.None)
            wellFormed text
            text.Split('\n') |> Array.find (fun line -> line.StartsWith "\\item ")
        for warning, expected in
            [ "Some approximations λ≈ could not be confirmed; treat them as rough estimates.",
              "Some approximations $\\tilde{\\lambda}$ could not be confirmed; treat them as rough estimates."
              "Some approximations λ≈ are shown with fewer digits: only those digits are proven.",
              "Some approximations $\\tilde{\\lambda}$ are shown with fewer digits: only those digits are proven."
              "Some roots of the factors q(λ) could not be approximated; λ≈ leaves them out.",
              "Some roots of the factors $q(\\lambda)$ could not be approximated; $\\tilde{\\lambda}$ leaves them out."
              "Cramer steps are available for matrices up to 16 × 16.", "Cramer steps are available for matrices up to 16 $\\times$ 16."
              "A is not symmetric; the quadratic form uses (A + Aᵀ)/2.",
              "A is not symmetric; the quadratic form uses $(A + A^{\\mathsf{T}})/2$."
              "λ", "$\\lambda$" ] do
            Assert.AreEqual("\\item " + expected, convert warning)
        // Unknown characters are still refused, also next to a known formula.
        for warning in [ "λ√2"; "λ²"; "≈ 1"; "a \\input{x}"; "λ $x$"; "50%"; "μ" ] do
            Assert.ThrowsExactly<ArgumentException>(fun () -> convert warning |> ignore) |> ignore
