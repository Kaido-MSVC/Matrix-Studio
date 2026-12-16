namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open System.Text.Json
open System.Text.RegularExpressions
open System.Threading
open MathNet.Numerics.LinearAlgebra.Double
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// power-formula and matrix-exp (v0.7.0 stage 5): projections, formulas, the Padé approximant, steps and LaTeX.
[<TestClass>]
type MatrixFunctionTests() =
    let none = CancellationToken.None
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let request operation mode steps a = CalculationRequest(Operation = operation, Mode = mode, A = a, ShowSteps = steps)
    let exact operation text = MatrixEngine.Calculate(request operation ArithmeticMode.Exact false (parse text))
    let output name (result: CalculationResult) = result.Outputs |> Array.find (fun o -> o.Name = name)
    let names (result: CalculationResult) = result.Outputs |> Array.map _.Name
    let show (cells: string array array) = cells |> Array.map (String.concat " ") |> String.concat ";"
    let formula (result: CalculationResult) = result.Outputs[0].Cells[0][0]
    let rational (cells: string array array) = array2D cells |> Array2D.map Rational.Parse
    let one = Rational.One

    let multiply add times zero (a: 'T[,]) (b: 'T[,]) =
        Array2D.init (a.GetLength 0) (b.GetLength 1) (fun i j ->
            Seq.fold (fun sum k -> add sum (times a[i,k] b[k,j])) zero (seq { 0 .. b.GetLength 0 - 1 }))
    let timesRational = multiply (fun a b -> Rational.Add(a, b)) (fun a b -> Rational.Multiply(a, b)) Rational.Zero
    let map2 f (x: 'T[,]) (y: 'T[,]) = Array2D.mapi (fun i j v -> f v y[i,j]) x
    let addRational = map2 (fun a b -> Rational.Add(a, b))
    let identity n = Array2D.init n n (fun i j -> if i = j then one else Rational.Zero)
    let isIdentity (x: Rational[,]) = Array2D.map string x = Array2D.map string (identity (x.GetLength 0))

    /// A value of ℚ(√2) stands for a rational one: it belongs to every field.
    let lift value = match value with Eigen.RationalValue r -> Radical.ofRational 2I r | Eigen.RadicalValue q -> q
    let liftBasis basis = match basis with Eigen.RationalBasis b -> Array2D.map (Radical.ofRational 2I) b | Eigen.RadicalBasis b -> b
    let timesRadical d = multiply Radical.add Radical.multiply (Radical.ofRational d Rational.Zero)

    /// Each eigenvalue with its G, its N (null: 0) and its largest block.
    let parts (a: Rational[,]) =
        let spectrum = Eigen.spectrum none a
        let groups = MatrixFunction.groups none spectrum a
        spectrum.Values |> Array.mapi (fun i (value, _) ->
            let g = groups |> Array.find (fun g -> g.Number = i + 1 || g.Other = i + 1)
            let projection, nilpotent = MatrixFunction.spectralParts none g (g.Other = i + 1)
            value, liftBasis projection, (if g.Size = 1 then null else liftBasis nilpotent), g.Size)

    /// The sum of matrices of conjugate pairs and rational ones: rational, pair by pair.
    let total (matrices: (Eigen.Eigenvalue * Quadratic[,])[]) =
        matrices |> Array.groupBy (fun (value, _) -> match value with Eigen.RationalValue _ -> 0I, "" | Eigen.RadicalValue q -> q.D, string q.A + " " + string (Rational.Multiply(q.B, q.B)))
        |> Array.map (fun (_, group) ->
            group |> Array.map snd |> Array.reduce (map2 Radical.add)
            |> Array2D.map (fun v ->
                Assert.IsTrue(v.B.IsZero)
                v.A))
        |> Array.reduce addRational

    let binomial (k: int) (j: int) = Seq.fold (fun c (i: int) -> c * BigInteger(k - i) / BigInteger(i + 1)) 1I (seq { 0 .. j - 1 })
    let rec radicalPower (v: Quadratic) k = if k = 0 then Radical.ofRational v.D one else Radical.multiply v (radicalPower v (k - 1))

    /// The matrix, the formula of A^k, and the first k it holds for.
    let powers =
        [ // Diagonalizable: rational, √d, ±i.
          "3 1 1;1 3 1;1 1 3", "5^k G1 + 2^k G2", 0
          "1 1;1 0", "((1+√5)/2)^k G1 + ((1-√5)/2)^k G2", 0
          "0 -1;1 0", "(i)^k G1 + (-i)^k G2", 0
          // Jordan blocks: rational, √2, ±i.
          "2 1 0;0 2 0;0 0 -1", "2^k G1 + C(k,1) 2^(k-1) N1 + (-1)^k G2", 0
          "0 2 1 0;1 0 0 1;0 0 0 2;0 0 1 0", "(√2)^k G1 + C(k,1) (√2)^(k-1) N1 + (-√2)^k G2 + C(k,1) (-√2)^(k-1) N2", 0
          "0 -1 1 0;1 0 0 1;0 0 0 -1;0 0 1 0", "(i)^k G1 + C(k,1) (i)^(k-1) N1 + (-i)^k G2 + C(k,1) (-i)^(k-1) N2", 0
          // The eigenvalue 0 with a block of 3, and with blocks of 1.
          "0 1 0 1;0 0 1 0;0 0 0 2;0 0 0 1/2", "(1/2)^k G1 + 0^k G2 + C(k,1) 0^(k-1) N2 + C(k,2) 0^(k-2) N2^2", 2
          "1 1;1 1", "2^k G1 + 0^k G2", 0 ]

    [<TestMethod>]
    member _.PowerFormulaGivesThePowers() =
        for text, expected, first in powers do
            let result = exact "power-formula" text
            Assert.AreEqual(expected, formula result, text)
            let a = rational (parse text)
            let found = parts a
            // The outputs are these matrices.
            found |> Array.iteri (fun i (value, g, n, _) ->
                Assert.AreEqual(Eigen.valueText value, (output "λ" result).Cells[i][0])
                Assert.AreEqual(show (Limits.jagged (Array2D.map Radical.format g)), show (output $"G{i + 1}" result).Cells, text)
                Assert.AreEqual(isNull n, not (Array.contains $"N{i + 1}" (names result)), text)
                if not (isNull n) then Assert.AreEqual(show (Limits.jagged (Array2D.map Radical.format n)), show (output $"N{i + 1}" result).Cells, text))
            for k in first .. 5 do
                let terms =
                    found |> Array.map (fun (value, g, n, size) ->
                        let lambda = lift value
                        let mutable sum = Array2D.map (Radical.multiply (radicalPower lambda k)) g
                        let mutable power = n
                        for j in 1 .. min k (size - 1) do
                            if j > 1 then power <- timesRadical lambda.D power n
                            let factor = Radical.multiply (Radical.ofRational lambda.D (Rational.Create(binomial k j, 1I))) (radicalPower lambda (k - j))
                            sum <- map2 Radical.add sum (Array2D.map (Radical.multiply factor) power)
                        value, sum)
                let request = request "power" ArithmeticMode.Exact false (parse text)
                request.Exponent <- k
                Assert.AreEqual(show (MatrixEngine.Calculate request).Outputs[0].Cells, show (Limits.jagged (Array2D.map string (total terms))), $"{text}: k = {k}")
            let notes = result.Warnings
            match text with
            | "0 1 0 1;0 0 1 0;0 0 0 2;0 0 0 1/2" -> Assert.AreSequenceEqual([| "The formula holds for k ≥ 2, with 0^0 = 1." |], notes)
            | "1 1;1 1" -> Assert.AreSequenceEqual([| "The formula uses 0^0 = 1." |], notes)
            | _ -> Assert.IsEmpty(notes, text)

    /// The projections are computed in ℚ only: checked here in ℚ(√d), where G² = G, (A − λI)G = N, N^s = 0 and AG = GA
    /// (with ΣG = I, checked by groups) leave no other choice.
    [<TestMethod>]
    member _.ProjectionsInTheirOwnField() =
        for text in [ "0 2 1 0;1 0 0 1;0 0 0 2;0 0 1 0"; "1 1;1 0"; "0 -1 1 0;1 0 0 1;0 0 0 -1;0 0 1 0"
                      // Blocks of 3 for (−1 ± i√3)/2, and −1/2.
                      "0 -1 1 0 0 0 1;1 -1 0 1 0 0 0;0 0 0 -1 1 0 0;0 0 1 -1 0 1 2;0 0 0 0 0 -1 0;0 0 0 0 1 -1 0;0 0 0 0 0 0 -1/2" ] do
            let a = rational (parse text)
            for value, g, n, size in parts a do
                let lambda = lift value
                let times = timesRadical lambda.D
                let equal (x: Quadratic[,]) y = Assert.AreEqual(show (Limits.jagged (Array2D.map Radical.format x)), show (Limits.jagged (Array2D.map Radical.format y)), text)
                let lifted = Array2D.map (Radical.ofRational lambda.D) a
                equal g (times g g)
                equal (times lifted g) (times g lifted)
                let shifted = lifted |> Array2D.mapi (fun i j v -> if i = j then Radical.subtract v lambda else v)
                let nilpotent = times shifted g
                if size > 1 then equal n nilpotent
                let power = Seq.fold (fun p _ -> times p nilpotent) nilpotent (seq { 2 .. size })
                Assert.IsTrue(power |> Seq.cast<Quadratic> |> Seq.forall Radical.isZero, text)
        // The size of a block that the formula needs.
        Assert.AreSequenceEqual([| 3; 1; 1 |] |> Array.sort, parts (rational (parse "1 1 0 0 0;0 1 1 0 0;0 0 1 0 0;0 0 0 2 0;0 0 0 0 3")) |> Array.map (fun (_, _, _, s) -> s) |> Array.sort)

    /// The formula of e^A as numbers, from its terms and the matrices of the outputs.
    member private _.Evaluate(result: CalculationResult) =
        let number (text: string) = Expression.parseFloat (Regex.Replace(text, "√([0-9]+)", "sqrt($1)"))
        let matrix name = (output name result).Cells |> array2D |> Array2D.map number |> DenseMatrix.OfArray :> MathNet.Numerics.LinearAlgebra.Matrix<double>
        result.Outputs[0].Factors
        |> Array.map (fun term ->
            match term.Split(' ') with
            | [| i; value; size |] ->
                let mutable sum = matrix $"G{i}"
                let mutable power = sum
                for j in 1 .. int size - 1 do
                    power <- power * matrix $"N{i}" / float j
                    sum <- sum + power
                exp (number value) * sum
            | [| i; a; b; root |] ->
                exp (number a) * (cos (number b) * matrix $"X{i}" - number root * sin (number b) * matrix $"Y{i}")
            | _ -> failwith "an unknown term")
        |> Array.reduce (+)

    [<TestMethod>]
    member this.ExactExponential() =
        for text, expected, outputs in
            [ // Rational with a block, 0 among the eigenvalues, √d, ±i (real form), a ± i√3/2 with blocks of 2.
              "2 1 0;0 2 0;0 0 -1", "e^2 (G1 + N1) + e^(-1) G2", "e^A λ G1 N1 G2"
              "1 0 0 0;0 0 1 0;0 0 0 1;0 0 0 0", "e G1 + G2 + N2 + N2^2/2!", "e^A λ G1 G2 N2"
              "1 2;1 1", "e^(1+√2) G1 + e^(1-√2) G2", "e^A λ G1 G2"
              "0 -1;1 0", "cos(1) X1 - sin(1) Y1", "e^A λ G1 G2 X1 Y1"
              "0 -1 1 0;1 -1 0 1;0 0 0 -1;0 0 1 -1", "e^(-1/2) (cos(√3/2) X1 - √3 sin(√3/2) Y1)", "e^A λ G1 N1 G2 N2 X1 Y1"
              "0 -1 1 0 1;1 0 0 1 0;0 0 0 -1 0;0 0 1 0 2;0 0 0 0 3", "e^3 G1 + cos(1) X2 - sin(1) Y2", "e^A λ G1 G2 N2 G3 N3 X2 Y2" ] do
            let result = exact "matrix-exp" text
            Assert.AreEqual(expected, formula result, text)
            Assert.AreEqual(outputs, String.Join(" ", names result), text)
            // Only rational matrices can be used again, never the formula; X and Y are always rational.
            Assert.IsFalse(result.Outputs[0].CanReuse)
            for o in result.Outputs do
                if o.Name[0] = 'X' || o.Name[0] = 'Y' then
                    Assert.IsTrue(o.CanReuse)
                    rational o.Cells |> ignore
                elif o.Name[0] = 'G' || o.Name[0] = 'N' then
                    Assert.AreEqual(not ((show o.Cells).Contains '√' || (show o.Cells).Contains 'i'), o.CanReuse, text + o.Name)
            // Against the Padé approximant.
            let floating = MatrixFunction.exponential none (DenseMatrix.OfArray(Array2D.map Radical.toDouble (rational (parse text))))
            Assert.IsLessThan(1e-13 * floating.FrobeniusNorm(), (this.Evaluate result - floating).FrobeniusNorm(), text)
        let rotation = exact "matrix-exp" "0 -1;1 0"
        Assert.AreEqual("1 0;0 1", show (output "X1" rotation).Cells)
        Assert.AreEqual("0 1;-1 0", show (output "Y1" rotation).Cells)

    /// Reports write the matrices of a complex conjugate as one sentence; JSON keeps them.
    [<TestMethod>]
    member _.ConjugatesInReports() =
        let report operation text =
            let r = request operation ArithmeticMode.Exact true (parse text)
            let result = MatrixEngine.Calculate r
            result, MatrixFiles.FormatReport(result, "txt"), LatexFormat.Report(r, result, LatexOptions(), none)
        for operation in [ "power-formula"; "matrix-exp" ] do
            let result, text, latex = report operation "0 -1 1 0;1 0 0 1;0 0 0 -1;0 0 1 0"
            Assert.AreEqual(("G1", "N1", null), ((output "G2" result).ConjugateOf, (output "N2" result).ConjugateOf, (output "G1" result).ConjugateOf))
            Assert.Contains("G2 = conj(G1), N2 = conj(N1)" + Environment.NewLine, text)
            Assert.DoesNotContain(Environment.NewLine + "G2" + Environment.NewLine, text)
            Assert.Contains(@"G_{2} = \overline{G_{1}}, \quad N_{2} = \overline{N_{1}}", latex)
            Assert.DoesNotContain("G_{2} = \\begin", latex)
            let steps = result.Steps |> Array.filter (fun s -> not (isNull s.Reading) && s.Reading.StartsWith "conjugate")
            Assert.IsNotEmpty steps
            Assert.IsTrue(steps |> Array.forall (fun s -> MatrixFiles.ShowsSnapshot s && not (MatrixFiles.ReportsSnapshot s)))
            use json = System.Text.Json.JsonDocument.Parse(MatrixFiles.FormatReport(result, "json"))
            let second = json.RootElement.GetProperty("Outputs").EnumerateArray() |> Seq.find (fun o -> o.GetProperty("Name").GetString() = "G2")
            Assert.AreEqual(4, second.GetProperty("Cells").GetArrayLength())
            Assert.AreSequenceEqual([| "Name"; "Cells"; "Display"; "CanReuse" |], [| for property in second.EnumerateObject() -> property.Name |])
            // Only G for simple eigenvalues; conjugate square roots are real numbers and stay.
            let _, simple, _ = report operation "0 -1;1 0"
            Assert.Contains("G2 = conj(G1)" + Environment.NewLine, simple)
            let real, text, _ = report operation "0 2;1 0"
            Assert.IsNull((output "G2" real).ConjugateOf)
            Assert.DoesNotContain("conj(", text)

    [<TestMethod>]
    member _.NilpotentExponential() =
        let negative (text: string) = parse text |> Array.map (Array.map (fun c -> string (Rational.Subtract(Rational.Zero, Rational.Parse c))))
        for text, expected in [ "0 1 0;0 0 1;0 0 0", "1 1 1/2;0 1 1;0 0 1"; "0 0;0 0", "1 0;0 1"; "2 -4;1 -2", "3 -4;1 -1"; "0", "1" ] do
            let result = exact "matrix-exp" text
            // A matrix named e^A, not a formula: CSV works, and the report says "e^A =".
            Assert.AreSequenceEqual([| "e^A" |], names result)
            Assert.IsFalse(MatrixFiles.IsFormulaOutput result.Outputs[0])
            Assert.Contains("e^A =" + Environment.NewLine, MatrixFiles.FormatReport(result, "txt"))
            Assert.Contains("e^{A} = \\begin{bmatrix}", LatexFormat.Result(result, "matrix-exp", ArithmeticMode.Exact, LatexOptions()))
            Assert.AreEqual(expected, show result.Outputs[0].Cells, text)
            Assert.IsTrue(result.Outputs[0].CanReuse)
            let inverse = MatrixEngine.Calculate(request "matrix-exp" ArithmeticMode.Exact false (negative text))
            Assert.IsTrue(isIdentity (timesRational (rational result.Outputs[0].Cells) (rational inverse.Outputs[0].Cells)), text)
        // Rational eigenvalues: e^A e^(-A) = Σ e^(λ−μ) H_λ K_μ, where every product with λ ≠ μ is 0 and the others add up to I.
        let text = "2 1 0 1;0 2 0 0;0 1 -1 0;0 0 0 2"
        let factors (result: CalculationResult) =
            result.Outputs[0].Factors |> Array.map (fun term ->
                let t = term.Split ' '
                let mutable sum = rational (output $"G{t[0]}" result).Cells
                let mutable power = sum
                for j in 1 .. int t[2] - 1 do
                    power <- timesRational power (rational (output $"N{t[0]}" result).Cells) |> Array2D.map (fun v -> Rational.Divide(v, Rational.Create(BigInteger j, 1I)))
                    sum <- addRational sum power
                Rational.Parse t[1], sum)
        let left, right = factors (exact "matrix-exp" text), factors (MatrixEngine.Calculate(request "matrix-exp" ArithmeticMode.Exact false (negative text)))
        let same =
            [ for lambda, h in left do
                for mu, k in right do
                    let product = timesRational h k
                    if Rational.Add(lambda, mu).IsZero then yield product
                    else Assert.IsTrue(product |> Seq.cast<Rational> |> Seq.forall _.IsZero) ]
        Assert.HasCount(2, same)
        Assert.IsTrue(isIdentity (List.reduce addRational same))

    [<TestMethod>]
    member _.FloatingPointExponential() =
        let close (expected: float[,]) (actual: float[,]) tolerance =
            actual |> Array2D.iteri (fun i j v -> Assert.AreEqual(expected[i,j], v, tolerance, $"{i}, {j}"))
        let calculate (a: float[,]) =
            let result = MatrixEngine.Calculate(request "matrix-exp" ArithmeticMode.Float true (Limits.jagged (Array2D.map Limits.roundTrip a)))
            Assert.IsEmpty(result.Steps)
            Assert.IsTrue(result.Outputs[0].CanReuse)
            array2D result.Outputs[0].Cells |> Array2D.map float
        close (array2D [ [ cos 1.0; -(sin 1.0) ]; [ sin 1.0; cos 1.0 ] ]) (calculate (array2D [ [ 0.0; -1.0 ]; [ 1.0; 0.0 ] ])) 1e-15
        close (array2D [ [ 1.0; 1.0; 0.5 ]; [ 0.0; 1.0; 1.0 ]; [ 0.0; 0.0; 1.0 ] ]) (calculate (array2D [ [ 0.0; 1.0; 0.0 ]; [ 0.0; 0.0; 1.0 ]; [ 0.0; 0.0; 0.0 ] ])) 1e-15
        // A large norm needs squarings.
        Assert.AreEqual(1.0, (calculate (array2D [ [ 50.0 ] ]))[0,0] / exp 50.0, 1e-13)
        let random = Random 5
        let a = Array2D.init 100 100 (fun _ _ -> (2.0 * random.NextDouble() - 1.0) / 10.0)
        let product = DenseMatrix.OfArray(calculate a) * DenseMatrix.OfArray(calculate (Array2D.map (~-) a))
        Assert.IsLessThan(1e-12, (product - DenseMatrix.CreateIdentity 100).FrobeniusNorm())
        let failure (text: string) =
            Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate(request "matrix-exp" ArithmeticMode.Float false (parse text)) |> ignore).Message
        Assert.AreEqual("Arithmetic produced an out-of-range result.", failure "1000")
        Assert.AreEqual("Arithmetic produced an out-of-range result.", failure "1e308 1e308;1e308 1e308")
        Assert.AreEqual("A square matrix is required.", failure "1 2")
        Assert.ThrowsExactly<OperationCanceledException>(fun () -> MatrixFunction.exponential (CancellationToken true) (DenseMatrix.CreateIdentity 3) |> ignore) |> ignore

    [<TestMethod>]
    member _.Refusals() =
        let failure operation mode a = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate(request operation mode false a) |> ignore).Message
        let cubic = parse "0 0 2;1 0 0;0 1 0"
        Assert.AreEqual("A formula for the matrix power needs eigenvalues with an exact form, but some are roots of a factor of degree 3 or more. Use power with a fixed exponent.",
                        failure "power-formula" ArithmeticMode.Exact cubic)
        Assert.AreEqual("The exact matrix exponential needs eigenvalues with an exact form, but some are roots of a factor of degree 3 or more. Use floating-point mode.",
                        failure "matrix-exp" ArithmeticMode.Exact cubic)
        Assert.AreEqual("This operation requires exact mode.", failure "power-formula" ArithmeticMode.Float cubic)
        let large = Array.init 33 (fun _ -> Array.create 33 "0")
        Assert.AreEqual("The formula of a matrix power supports at most 32 × 32 matrices.", failure "power-formula" ArithmeticMode.Exact large)
        Assert.AreEqual("The exact matrix exponential supports at most 32 × 32 matrices.", failure "matrix-exp" ArithmeticMode.Exact large)
        for operation in [ "power-formula"; "matrix-exp" ] do
            Assert.AreEqual("A square matrix is required.", failure operation ArithmeticMode.Exact (parse "1 2"))
        let a = rational (parse "0 2;1 0")
        let spectrum = Eigen.spectrum none a
        Assert.ThrowsExactly<OperationCanceledException>(fun () -> MatrixFunction.groups (CancellationToken true) spectrum a |> ignore) |> ignore

    [<TestMethod>]
    member _.StepsAndReports() =
        let steps operation text = MatrixEngine.Calculate(request operation ArithmeticMode.Exact true (parse text))
        let spectral (result: CalculationResult) = result.Steps |> Array.filter (fun s -> s.Kind = StepKind.SpectralTerm)
        let readings result = spectral result |> Array.map _.Reading |> String.concat " "
        let power = steps "power-formula" "2 1 0;0 2 0;0 0 -1"
        Assert.AreEqual("projection nilpotent projection check formula", readings power)
        Assert.AreEqual("A^k = 2^k G1 + C(k,1) 2^(k-1) N1 + (-1)^k G2", (Array.last power.Steps).Description)
        Assert.AreEqual("projection conjugate real imaginary check formula", readings (steps "matrix-exp" "0 -1;1 0"))
        let pair = steps "matrix-exp" "0 -1 1 0;1 -1 0 1;0 0 0 -1;0 0 1 -1"
        Assert.AreEqual("projection nilpotent conjugate conjugate-nilpotent real imaginary check formula", readings pair)
        let series = steps "matrix-exp" "0 1 0;0 0 1;0 0 0"
        Assert.AreEqual("power series", readings series)
        Assert.AreEqual("A^3 = 0, so e^A = I + A + A^2/2!", (Array.last series.Steps).Description)
        // Past 256 cells only the text is left.
        let diagonal = Array.init 17 (fun i -> Array.init 17 (fun j -> if i = j then string (i + 1) else "0"))
        let large = MatrixEngine.Calculate(request "power-formula" ArithmeticMode.Exact true diagonal)
        Assert.HasCount(19, spectral large)
        Assert.IsTrue(spectral large |> Array.forall (fun s -> not (MatrixFiles.ShowsSnapshot s)))
        // TXT: one line for the formula, with repeating decimals on request. JSON: the text as the only cell.
        let fractions = exact "power-formula" "1/3 1;0 1/3"
        Assert.StartsWith("A^k = (1/3)^k G1 + C(k,1) (1/3)^(k-1) N1" + Environment.NewLine + "λ", MatrixFiles.FormatReport(fractions, "txt"))
        Assert.StartsWith("A^k = (0.(3))^k G1", MatrixFiles.FormatReport(fractions, "txt", true))
        use json = JsonDocument.Parse(MatrixFiles.FormatReport(fractions, "json"))
        Assert.AreEqual("(1/3)^k G1 + C(k,1) (1/3)^(k-1) N1", json.RootElement.GetProperty("Outputs").[0].GetProperty("Cells").[0].[0].GetString())

    [<TestMethod>]
    member _.Latex() =
        let report operation text =
            let r = request operation ArithmeticMode.Exact true (parse text)
            let latex = LatexFormat.Report(r, MatrixEngine.Calculate r, LatexOptions(), none)
            Assert.IsTrue(latex |> Seq.forall Char.IsAscii, text)
            latex
        let contains (parts: string list) (latex: string) = for part in parts do Assert.Contains(part, latex)
        report "power-formula" "0 1 0 1;0 0 1 0;0 0 0 2;0 0 0 1/2"
        |> contains [ "\\begin{aligned}\nA^{k} = {} & \\left(\\frac{1}{2}\\right)^{k} G_{1} {} + 0^{k} G_{2} {} + \\binom{k}{1} 0^{k-1} N_{2} \\\\\n & {} + \\binom{k}{2} 0^{k-2} N_{2}^{2}\n\\end{aligned}"
                      "\\item The formula holds for $k \\geq$ 2, with $0^{0} = 1$."
                      "\\(G_{2} = V (W^{\\mathsf{T}} V)^{-1} W^{\\mathsf{T}}\\)"; "\\((A - \\lambda_{2} I)^{3}\\)"
                      "\\(N_{2} = (A - \\lambda_{2} I) G_{2}\\), \\(N_{2}^{3} = 0\\)"; "% G_{1}: projection onto the generalized eigenspace of \\lambda_{1}, 4 x 4" ]
        report "matrix-exp" "0 -1 1 0;1 -1 0 1;0 0 0 -1;0 0 1 -1"
        |> contains [ "e^{A} = e^{-\\frac{1}{2}} \\left(\\cos\\left(\\frac{\\sqrt{3}}{2}\\right) X_{1} {} - \\sqrt{3} \\sin\\left(\\frac{\\sqrt{3}}{2}\\right) Y_{1}\\right)"
                      "\\(G_{1}\\) \\({} + N_{1}\\) \\(= \\frac{1}{2} (X_{1} + i \\sqrt{3} Y_{1})\\); \\(X_{1}\\):"; "\\(G_{2}\\) \\(= \\overline{G_{1}}\\)" ]
        report "matrix-exp" "1 2;1 1" |> contains [ "e^{A} = e^{1 + \\sqrt{2}} G_{1} {} + e^{1 - \\sqrt{2}} G_{2}" ]
        report "matrix-exp" "2 1 0;0 2 1;0 0 2" |> contains [ "e^{A} = e^{2} \\left(G_{1} {} + N_{1} {} + \\frac{1}{2!} N_{1}^{2}\\right)" ]
        // \left and \right stay on one line of the formula: a group is not split, or closed and opened again.
        report "matrix-exp" "3 0 0;0 2 1;0 0 2" |> contains [ "e^{A} = e^{3} G_{1} {} + e^{2} \\left(G_{2} {} + N_{2}\\right)" ]
        report "matrix-exp" "2 1 0 0 0;0 2 1 0 0;0 0 2 1 0;0 0 0 2 0;0 0 0 0 1"
        |> contains [ "e^{A} = {} & e^{2} \\left(G_{1} {} + N_{1} {} + \\frac{1}{2!} N_{1}^{2}\\right. \\\\\n & {} + \\left. \\frac{1}{3!} N_{1}^{3}\\right) {} + e G_{2}\n" ]
        report "matrix-exp" "0 1 0;0 0 1;0 0 0" |> contains [ "\\(A^{3} = 0\\), so \\(e^{A} =\\) \\(I\\) \\({} + A\\) \\({} + \\frac{1}{2!} A^{2}\\)" ]
        // Each step also as one formula.
        let r = request "matrix-exp" ArithmeticMode.Exact true (parse "0 -1 1 0;1 -1 0 1;0 0 0 -1;0 0 1 -1")
        for step in (MatrixEngine.Calculate r).Steps do Assert.IsTrue(LatexFormat.Step(step, false) |> Seq.forall Char.IsAscii)
