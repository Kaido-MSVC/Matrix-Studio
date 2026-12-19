namespace MatrixStudio.Core.Tests

open System
open System.Diagnostics
open System.IO
open System.Numerics
open System.Text.Json
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// One parameter (v0.9.0 stage 1): input, ℚ[k] and ℚ(k), files, the basic operations and substitute.
[<TestClass>]
type ParametricTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let request operation mode a b scalar exponent =
        CalculationRequest(Operation = operation, Mode = mode, A = parse a, B = (if isNull b then null else parse b), Scalar = scalar, Exponent = exponent, ShowSteps = true)
    let exact operation a b scalar = MatrixEngine.Calculate(request operation ArithmeticMode.Exact a b scalar 3)
    let cells (result: CalculationResult) = result.Outputs[0].Cells |> Array.map (String.concat " ") |> String.concat ";"
    let refused (action: unit -> unit) = Assert.ThrowsExactly<ArgumentException>(action)
    let refusal operation a b scalar = (refused (fun () -> exact operation a b scalar |> ignore)).Message
    let value text = (MatrixExpression.Interpret(text, ArithmeticMode.Exact)).Value
    let code text mode =
        let info = MatrixExpression.Interpret(text, mode)
        if info.IsValid then None else Some info.Error.Code
    let rational (n: int) (d: int) = Rational.Create(BigInteger n, BigInteger d)
    let randomPolynomial (rnd: Random) degree =
        Array.init (1 + rnd.Next(degree + 1)) (fun _ -> rational (rnd.Next(-6, 7)) (1 + rnd.Next 4)) |> Poly.add [| Rational.Zero |]

    [<TestMethod>]
    member _.InputAndStandardText() =
        for text, expected in
            [ "k", "k"; "K", "k"; "λ", "λ"; "2k", "2k"; "k(k+1)", "k^2+k"; "1/2k", "(1/2)k"; "k/2", "(1/2)k"; "(k+1)^2", "k^2+2k+1"
              "-k^2+0.5", "-k^2+1/2"; "k-k", "0"; "k^0", "1"; "0.(3)*k", "(1/3)k"; "(k^2)^2", "k^4"; "0k^3", "0"; "3-2k", "-2k+3"; "k+1-k", "1" ] do
            Assert.AreEqual(expected, value text, text)
            // The standard text reads back to itself.
            Assert.AreEqual(expected, value expected, expected)
        let info = MatrixExpression.Interpret("2K", ArithmeticMode.Exact)
        Assert.AreEqual(("k", "2·k"), (info.Parameter, info.Normalized))
        Assert.IsNull((MatrixExpression.Interpret("1/2", ArithmeticMode.Exact)).Parameter)

    [<TestMethod>]
    member _.NamesAndRefusals() =
        let exactMode, floatMode = ArithmeticMode.Exact, ArithmeticMode.Float
        for text, mode, expected in
            [ "pi", exactMode, ExpressionErrorCode.NotExact            // π, never p·i
              "p+pi", exactMode, ExpressionErrorCode.NotExact
              "pk", exactMode, ExpressionErrorCode.UnknownName; "pp", exactMode, ExpressionErrorCode.UnknownName
              "e", exactMode, ExpressionErrorCode.NotExact
              "i", exactMode, ExpressionErrorCode.ParameterName; "L", exactMode, ExpressionErrorCode.ParameterName; "2o", floatMode, ExpressionErrorCode.ParameterName
              "k2", exactMode, ExpressionErrorCode.NumberNeedsOperator
              "k+t", exactMode, ExpressionErrorCode.SecondParameter; "k+λ", exactMode, ExpressionErrorCode.SecondParameter
              "k", floatMode, ExpressionErrorCode.ParameterNeedsExact; "p*pi", floatMode, ExpressionErrorCode.ParameterNeedsExact
              "k^5", exactMode, ExpressionErrorCode.DegreeTooHigh; "k^3*k^2", exactMode, ExpressionErrorCode.DegreeTooHigh
              "1/k", exactMode, ExpressionErrorCode.ParameterInDenominator; "k^-1", exactMode, ExpressionErrorCode.ParameterInDenominator
              "2^k", exactMode, ExpressionErrorCode.ParameterInExponent; "abs(k)", exactMode, ExpressionErrorCode.ParameterInFunction
              "k/0", exactMode, ExpressionErrorCode.DivisionByZero; "k/(1-1)", exactMode, ExpressionErrorCode.DivisionByZero
              "k^(1/2)", exactMode, ExpressionErrorCode.ExponentNotInteger ] do
            Assert.AreEqual(Some expected, code text mode, text)
        Assert.AreEqual("p*pi", (MatrixExpression.Interpret("ppi", floatMode)).Error.Suggestion)
        Assert.AreEqual("k*p", (MatrixExpression.Interpret("kp", exactMode)).Error.Suggestion)
        Assert.AreEqual("sin(pi)", (MatrixExpression.Interpret("sinpi", floatMode)).Error.Suggestion)
        Assert.AreEqual("The parameter 'k' needs exact mode.", (MatrixExpression.Interpret("1+k", floatMode)).Error.Message)
        Assert.AreEqual(Math.PI, float (MatrixExpression.Interpret("pi", floatMode)).Value, 1e-15)

    [<TestMethod>]
    member _.OneParameterInTheWholeCalculation() =
        let place operation a b scalar =
            let error = refused (fun () -> exact operation a b scalar |> ignore)
            let detail = error.InnerException :?> ExpressionException
            Assert.AreEqual(ExpressionErrorCode.SecondParameter, detail.Error.Code)
            error.Message, detail.Operand, detail.Row, detail.Column, detail.Error.Position
        // The same cell, different cells, A and B, the scalar. The same letter in both cases is one parameter.
        Assert.AreEqual(("A[1,2]: Only one parameter is allowed: found 'k' and 't'.", "A", 1, 2, 2), place "transpose" "1 k+t" null "1")
        Assert.AreEqual(("A[2,1]: Only one parameter is allowed: found 'k' and 't'.", "A", 2, 1, 0), place "transpose" "k 1;t 1" null "1")
        Assert.AreEqual(("B[1,1]: Only one parameter is allowed: found 'k' and 'λ'.", "B", 1, 1, 1), place "add" "k" "2λ" "1")
        Assert.AreEqual(("Scalar: Only one parameter is allowed: found 'k' and 't'.", "Scalar", 0, 0, 0), place "scale" "k" null "t")
        Assert.AreEqual("2k", cells (exact "add" "k" "K" "1"))
        // B is not read by transpose; also operations that take numbers only report a second name first.
        Assert.AreEqual("k", cells (exact "transpose" "k" "t" "t"))
        Assert.AreEqual("A[1,2]: Only one parameter is allowed: found 'k' and 't'.", refusal "lu" "k t" null "1")
        Assert.AreEqual("A[1,2]: This operation does not take the parameter 'k'; use substitute to give it a value first.", refusal "lu" "1 k" null "1")
        Assert.AreEqual("The parameter λ is the variable of the characteristic polynomial. Use another letter, e.g. k.", refusal "char-poly" "λ" null "1")
        let floating = refused (fun () -> MatrixEngine.Calculate(request "add" ArithmeticMode.Float "1 k" "1 1" "1" 1) |> ignore)
        Assert.AreEqual("A[1,2]: The parameter 'k' needs exact mode.", floating.Message)

    /// Calculating with the parameter and then putting a number in gives the same as the other way round.
    [<TestMethod>]
    member _.OperationsAgreeWithSubstitution() =
        let rnd = Random 20261219
        let matrix rows columns degree =
            Array.init rows (fun _ -> Array.init columns (fun _ -> Parametric.polynomialText "k" (randomPolynomial rnd degree)) |> String.concat " ") |> String.concat ";"
        let at (x: string) (text: string) = cells (exact "substitute" text null x)
        for round in 1 .. 12 do
            let a, b, scalar = matrix 3 3 3, matrix 3 3 3, Parametric.polynomialText "k" (randomPolynomial rnd 2)
            for operation in [ "add"; "subtract"; "multiply"; "scale"; "transpose"; "trace"; "power" ] do
                let symbolic = exact operation a b scalar
                for x in [ "0"; "2"; "-1"; "-3/5" ] do
                    // The result may have a degree past the input limit: read it as a result.
                    let direct = cells (exact operation (at x a) (at x b) (at x scalar))
                    let later =
                        symbolic.Outputs[0].Cells
                        |> Array.map (Array.map (fun cell ->
                            match Expression.tryResult cell with
                            | Some (_, f) -> string (Parametric.valueAt (Rational.Parse x) f).Value
                            | None -> cell) >> String.concat " ")
                        |> String.concat ";"
                    Assert.AreEqual(direct, later, $"round {round}, {operation} at {x}: {a} | {b} | {scalar}")

    [<TestMethod>]
    member _.OperationsStepsAndFields() =
        let product = exact "multiply" "k 1;1 k" "1;k" "1"
        Assert.AreEqual("2k;k^2+1", cells product)
        Assert.AreEqual("k", String.concat " " product.Parameters)
        Assert.IsTrue(product.Outputs[0].CanReuse)
        Assert.AreEqual(StepKind.ProductCell, product.Steps[0].Kind)
        // Degree 6 cannot be an input again.
        Assert.IsFalse((exact "power" "k^2" null "1").Outputs[0].CanReuse)
        let replaced = exact "substitute" "k^2 (1/2)k;1 -k" null "2/3"
        Assert.AreEqual("4/9 1/3;1 -2/3", cells replaced)
        Assert.HasCount(1, replaced.Steps)
        Assert.AreEqual((StepKind.Substitution, "k = 2/3"), (replaced.Steps[0].Kind, replaced.Steps[0].Description))
        Assert.AreEqual("k", String.concat " " replaced.Parameters)
        let plain = exact "substitute" "1 2" null "3"
        Assert.AreEqual(("1 2", 0, null), (cells plain, plain.Steps.Length, plain.Parameters))
        Assert.AreEqual("A has no parameter, so there was nothing to substitute.", plain.Warnings[0])
        Assert.AreEqual("Scalar: The value to substitute must be a number, not the parameter 'k'.", refusal "substitute" "k" null "k+1")
        // JSON gets the new field only with a parameter.
        Assert.Contains("\"Parameters\":[\"k\"]", JsonSerializer.Serialize product)
        Assert.DoesNotContain("Parameters", JsonSerializer.Serialize(exact "add" "1" "2" "1"))
        Assert.IsTrue(MatrixEngine.SupportsParameter "substitute")
        Assert.IsFalse(MatrixEngine.SupportsFloat "substitute")

    [<TestMethod>]
    member _.LimitsWithAParameter() =
        let wide n = Array.init n (fun i -> if i = 0 then "k" else "1") |> String.concat " "
        Assert.AreEqual(8, (exact "transpose" (wide 8) null "1").Outputs[0].Cells.Length)
        let size = "With a parameter, A and B can have at most 8 rows and 8 columns."
        Assert.AreEqual(size, refusal "transpose" (wide 9) null "1")
        Assert.AreEqual(size, refusal "multiply" "k" (String.replicate 9 "1 ") "1")
        let power exponent = cells (MatrixEngine.Calculate(request "power" ArithmeticMode.Exact "k^4" null "1" exponent))
        Assert.AreEqual("k^64", power 16)
        Assert.AreEqual("The result exceeds degree 64 in the parameter.", (refused (fun () -> power 17 |> ignore)).Message)
        for exponent in [ -17; -999999999; Int32.MinValue ] do
            Assert.AreEqual("The result exceeds degree 64 in the parameter.", (refused (fun () -> power exponent |> ignore)).Message)
        // Refused before anything is expanded.
        let watch = Stopwatch.StartNew()
        for text in [ "2^999999999"; "(k+1)^999999999"; "9^9^9"; "(k+1)^-999999999"; "k^9^9^9"; String.replicate 70 "(" + "k"; String.replicate 600 "k+" + "k" ] do
            Assert.IsFalse((MatrixExpression.Interpret(text, ArithmeticMode.Exact)).IsValid, text)
        Assert.IsLessThan(1000L, watch.ElapsedMilliseconds)

    [<TestMethod>]
    member _.RationalFunctions() =
        let token = CancellationToken.None
        let read text =
            match Expression.tryResult text with
            | Some (_, f) -> f
            | None -> raise (AssertFailedException $"not a result: {text}")
        for text in [ "-(k+1)/(k+2)"; "(k+1)^2/(k+2)"; "1/k"; "1/k^2"; "2k(k-1)^2/(3(k+2))"; "k/((k-1)(k+1))"; "(k^2+1)/(2k-1)"; "(2k+3)/(k(k-2))"; "1/(k^3-k-1)" ] do
            Assert.AreEqual(text, Parametric.text token "k" (read text), text)
        // Only the standard text is a result.
        for text in [ "kk"; "(k^2-1)/(k-1)"; "k+k"; "1"; "x+"; "λλ"; "2 k" ] do Assert.IsTrue((Expression.tryResult text).IsNone, text)
        // Field laws and the text, on random values with common factors to cancel.
        let rnd = Random 7
        let draw () =
            let rec nonzero () = match randomPolynomial rnd 2 with p when p.Length = 1 && p[0].IsZero -> nonzero () | p -> p
            Parametric.divide (Parametric.polynomial (randomPolynomial rnd 3)) (Parametric.polynomial (nonzero ()))
        for _ in 1 .. 300 do
            let f, g, h = draw (), draw (), draw ()
            let same a b = Assert.AreEqual(Parametric.text token "k" a, Parametric.text token "k" b)
            same (Parametric.multiply f (Parametric.add g h)) (Parametric.add (Parametric.multiply f g) (Parametric.multiply f h))
            same f (Parametric.subtract (Parametric.add f g) g)
            if not (Parametric.isZero g) then same f (Parametric.divide (Parametric.multiply f g) g)
            Assert.AreEqual("1", string f.Denominator[0])
            if not (Parametric.tryConstant f).IsSome then same f (read (Parametric.text token "k" f))
        // The factors multiply back to the polynomial.
        for _ in 1 .. 100 do
            let p = Array.init (2 + rnd.Next 5) (fun i -> BigInteger(if i = 0 then 1 + rnd.Next 6 else rnd.Next(-8, 9)))
            let content = p |> Array.fold (fun g c -> BigInteger.GreatestCommonDivisor(g, c)) BigInteger.Zero
            let p = p |> Array.map (fun c -> c / content)
            let back = (([| BigInteger.One |], Parametric.factors token p) ||> Array.fold (fun q (f, e) -> Seq.fold (fun q _ -> Poly.multiplyInteger q f) q (seq { 1 .. e })))
            CollectionAssert.AreEqual(p, back)

    [<TestMethod>]
    member _.Files() =
        let load (text: string) format = MatrixFiles.Parse(text, format)
        CollectionAssert.AreEqual([| "k+1"; "2pi"; "(1/2)k" |], (load "k+1,2pi,(1/2)k" "csv")[0])
        CollectionAssert.AreEqual([| "k+1"; "1/2" |], (load "k+1 1/2" "txt")[0])
        CollectionAssert.AreEqual([| "k^2"; "1" |], (load "[[\"k^2\", 1]]" "json")[0])
        let message text format = (refused (fun () -> load text format |> ignore)).Message
        Assert.AreEqual("Row 2, column 1: Unknown name 'kp' at character 1; did you mean k*p?", message "1,2\nkp,3" "csv")
        Assert.AreEqual("Row 1, column 1: 'i' cannot be a parameter because it is easily read as the imaginary unit.", message "i,2" "csv")
        Assert.AreEqual("A matrix cell is not valid numeric data.", message "1,,2" "csv")
        // Syntax only: evaluated by the calculation.
        for cell in [ "2^999999999"; "(k+1)^999999999"; "9^9^9" ] do CollectionAssert.AreEqual([| cell |], (load cell "csv")[0])
        Assert.Contains("1,000", message (String.replicate 600 "k+" + "k") "csv")
        Assert.Contains("64", message (String.replicate 70 "(" + "k" + String.replicate 70 ")") "csv")
        // Export, then import: the same cells and the same result.
        // CSV and TSV put a ' before everything but plain decimals.
        let result = exact "multiply" "(1/2)k -k;k^2-1 3" "-1 k;k 1/3" "1"
        for format in [ "csv"; "tsv"; "txt"; "json" ] do
            let back = load (MatrixFiles.Format(result.Outputs[0].Cells, format)) format
            Assert.AreEqual(cells result, back |> Array.map (String.concat " ") |> String.concat ";", format)
        CollectionAssert.AreEqual([| "2pi"; "-5"; "1/2" |], (load "\"'2pi\",'-5,\"'1/2\"" "csv")[0])
        Assert.AreEqual("Row 1, column 2: Unexpected character ''' at character 1.", message "1,''2" "csv")
        // An editor in floating point refuses the parameter at once.
        CollectionAssert.AreEqual([| "1"; "k" |], (MatrixFiles.ParseCells("1\tk", ArithmeticMode.Exact))[0])
        let pasted = refused (fun () -> MatrixFiles.ParseCells("1\tk", ArithmeticMode.Float) |> ignore)
        let detail = pasted.InnerException :?> ExpressionException
        Assert.AreEqual((1, 2, ExpressionErrorCode.ParameterNeedsExact), (detail.Row, detail.Column, detail.Error.Code))
        CollectionAssert.AreEqual([| "2pi"; "1" |], (MatrixFiles.ParseCells("2pi\t1", ArithmeticMode.Float))[0])

    [<TestMethod>]
    member _.ImportCanBeCancelled() =
        use source = new CancellationTokenSource()
        source.Cancel()
        let folder = Directory.CreateTempSubdirectory "matrix-core-"
        try
            let path = Path.Combine(folder.FullName, "a.csv")
            File.WriteAllText(path, "k,1\n1,k")
            Assert.ThrowsExactly<OperationCanceledException>(fun () ->
                use opened = MatrixFiles.Open(path, SizeLimits.Default, "", CancellationToken.None)
                opened.Read source.Token |> ignore) |> ignore
        finally folder.Delete true

    [<TestMethod>]
    member _.Latex() =
        for cell, latex in
            [ "k", "k"; "-k", "-k"; "k^2-1", "k^{2} - 1"; "(1/2)k", "\\frac{1}{2}k"; "-(2/3)k^2+1/3", "-\\frac{2}{3}k^{2} + \\frac{1}{3}"; "2λ-1", "2\\lambda - 1"
              "-(k+1)/(k+2)", "-\\frac{k + 1}{k + 2}"; "(k+1)^2/(k+2)", "\\frac{(k + 1)^{2}}{k + 2}"; "1/k", "\\frac{1}{k}"
              "2k/(3(k-1))", "\\frac{2k}{3(k - 1)}" ] do
            Assert.AreEqual(latex, LatexFormat.Cell(cell, false), cell)
            Assert.AreEqual(latex, LatexFormat.Cell(cell, true), cell)
        for bad in [ "kk"; "k+"; "≈k"; "kt"; "k^2 - 1"; "\\input{k}"; "k%" ] do
            refused (fun () -> LatexFormat.Cell(bad, false) |> ignore) |> ignore
        let options = LatexOptions()
        let snippet = LatexFormat.Result(exact "add" "λ 1" "1 λ" "1", "add", ArithmeticMode.Exact, options)
        Assert.Contains(", parameter \\lambda", snippet)
        Assert.Contains("\\lambda + 1", snippet)
        let request = request "substitute" ArithmeticMode.Exact "k^2 1" null "2" 1
        let report = LatexFormat.Report(request, MatrixEngine.Calculate request, options, CancellationToken.None)
        Assert.Contains("Parameter: $k$", report)
        Assert.Contains("k = 2", report)
        // The index of a product's sum is not the parameter.
        let heading name =
            let product = CalculationRequest(Operation = "multiply", Mode = ArithmeticMode.Exact, A = [| [| name |] |], B = [| [| "2" |] |], ShowSteps = true)
            LatexFormat.Report(product, MatrixEngine.Calculate product, options, CancellationToken.None)
        Assert.Contains("\\sum_{m} a_{1,m} b_{m,1}", heading "k")
        // Also when the parameter is the letter that replaces k.
        for other in [ "m"; "n"; "t"; "3" ] do Assert.Contains("\\sum_{k} a_{1,k} b_{k,1}", heading other)
        Assert.DoesNotContain("parameter", LatexFormat.Result(exact "add" "1" "1" "1", "add", ArithmeticMode.Exact, options).ToLowerInvariant())
