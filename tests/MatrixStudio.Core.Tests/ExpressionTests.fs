namespace MatrixStudio.Core.Tests

open System
open System.Diagnostics
open System.Globalization
open System.Numerics
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

[<TestClass>]
type ExpressionTests() =
    let invariant = CultureInfo.InvariantCulture
    let info text mode = MatrixExpression.Interpret(text, mode)
    let floatOf text =
        let result = info text ArithmeticMode.Float
        Assert.IsTrue(result.IsValid, $"{text}: {(if isNull result.Error then null else result.Error.Message)}")
        Double.Parse(result.Value, invariant)
    let exactOf text =
        let result = info text ArithmeticMode.Exact
        Assert.IsTrue(result.IsValid, $"{text}: {(if isNull result.Error then null else result.Error.Message)}")
        result.Value
    let failure text mode =
        let result = info text mode
        Assert.IsFalse(result.IsValid, $"{text} should be rejected")
        result.Error
    let near (expected: double) (actual: double) = Assert.AreEqual(expected, actual, 1e-12 * max 1.0 (abs expected))
    let same (expected: double) (actual: double) =
        Assert.AreEqual(BitConverter.DoubleToInt64Bits expected, BitConverter.DoubleToInt64Bits actual, $"{expected:R} vs {actual:R}")
    /// Runs a 1 × 1 trace through the engine, the path a calculation takes.
    let engine mode text =
        let request = CalculationRequest(Operation = "trace", Mode = mode, A = [| [| text |] |])
        MatrixEngine.Calculate(request).Outputs[0].Cells[0][0]
    let engineError mode operation (a: string array array) scalar =
        let request = CalculationRequest(Operation = operation, Mode = mode, A = a, Scalar = scalar)
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate request |> ignore)
        error, Assert.IsInstanceOfType<ExpressionException>(error.InnerException)

    [<TestMethod>]
    member _.AgreedSyntaxExamples() =
        Assert.AreEqual("512", exactOf "2^3^2")
        Assert.AreEqual("1/2", exactOf "2^-1")
        Assert.AreEqual("-4", exactOf "-2^2")
        near (Math.PI / 2.0) (floatOf "1/2pi")
        near (2.0 * Math.PI) (floatOf "2pi")
        near (2.0 * Math.PI) (floatOf "2 pi")
        Assert.AreEqual("9", exactOf "3(1+2)")
        Assert.AreEqual("21", exactOf "(1+2)(3+4)")
        near (2.0 * Math.Sin 1.0) (floatOf "2sin(1)")
        Assert.AreEqual("2000", exactOf "2e3")
        Assert.AreEqual("2000", exactOf "2e+3")
        near (2.0 * Math.E) (floatOf "2e")
        near (2.0 * Math.E + 3.0) (floatOf "2e + 3")
        Assert.AreEqual("1/3", exactOf "0.(3)")
        Assert.AreEqual("1/6", exactOf "0.1(6)")
        Assert.AreEqual("7/3", exactOf "2.(3)")
        Assert.AreEqual("1", exactOf "0.(9)")
        Assert.AreEqual("1/3", exactOf ".(3)")
        Assert.AreEqual("4/3", exactOf "1.(3)")
        Assert.AreEqual("3", exactOf "1(3)")
        // Repeating decimals are correctly rounded in floating point.
        same (1.0 / 3.0) (floatOf "0.(3)")
        same (1.0 / 6.0) (floatOf "0.1(6)")
        same (7.0 / 3.0) (floatOf "2.(3)")

    [<TestMethod>]
    member _.SupplementaryRulesNamesAndAliases() =
        Assert.AreEqual("2000", exactOf "2E3")
        near Math.PI (floatOf "PI")
        near (2.0 * Math.E) (floatOf "2E")
        Assert.AreEqual("5", exactOf "+5")
        Assert.AreEqual("1/2", exactOf "-2/-4")
        Assert.AreEqual("-6", exactOf "2*-3")
        Assert.AreEqual("5", exactOf "2--3")
        near 2.0 (floatOf "log(100)")
        near 1.0 (floatOf "ln(e)")
        near 0.5 (floatOf "sin(30deg)")
        near 3.0 (floatOf "cbrt(27)")
        Assert.AreEqual("3/4", exactOf "abs(-3/4)")
        near Math.PI (floatOf "π")
        Assert.AreEqual("1/2", exactOf "2×3÷4−1·1")
        near (Math.Sin 1.0 * 2.0) (floatOf "sin(1)(2)")
        let interpreted text = (info text ArithmeticMode.Float).Normalized
        Assert.AreEqual("(1/2)·π", interpreted "1/2pi")
        Assert.AreEqual("2^(3^2)", interpreted "2^3^2")
        Assert.AreEqual("-(2^2)", interpreted "-2^2")
        Assert.AreEqual("3·(1+2)", interpreted "3(1+2)")
        Assert.AreEqual("2·π^2", interpreted "2pi^2")
        Assert.AreEqual("2^3·π", interpreted "2^3pi")
        Assert.AreEqual("(1/2)/3", interpreted "1/2/3")
        Assert.AreEqual("2^(-1)", interpreted "2^-1")
        Assert.AreEqual("2-(-3)", interpreted "2--3")
        Assert.AreEqual("1·3", interpreted "1(3)")
        let plain text mode = (info text mode).IsPlainNumber
        for text in [ "  -1.5e3 "; "+.5"; "5."; "1E+05"; "7" ] do Assert.IsTrue(plain text ArithmeticMode.Float, text)
        for text in [ "-2/-4"; "+3/4"; ".5"; "5."; "-0.75" ] do Assert.IsTrue(plain text ArithmeticMode.Exact, text)
        for text in [ "1/2"; "1e"; "1e+"; "."; "-"; "1.2.3"; "2pi" ] do Assert.IsFalse(plain text ArithmeticMode.Float, text)
        for text in [ "1e5"; "1./2"; "1/"; "/2"; "1/2/3"; "0.(3)" ] do Assert.IsFalse(plain text ArithmeticMode.Exact, text)

    [<TestMethod>]
    member _.ErrorCodesAndPositions() =
        let check text mode (code: ExpressionErrorCode) position =
            let error = failure text mode
            Assert.AreEqual(code, error.Code, $"{text}: {error.Message}")
            Assert.AreEqual(position, error.Position, $"{text}: {error.Message}")
            error
        let float, exact = ArithmeticMode.Float, ArithmeticMode.Exact
        Assert.AreEqual("pie", (check "pie" float ExpressionErrorCode.UnknownName 0).Name)
        Assert.AreEqual("sin(pi)", (check "sinpi" float ExpressionErrorCode.UnknownName 0).Suggestion)
        check "  pie" float ExpressionErrorCode.UnknownName 2 |> ignore
        check "2pie" float ExpressionErrorCode.UnknownName 1 |> ignore
        check "sin2" float ExpressionErrorCode.FunctionNeedsParentheses 0 |> ignore
        check "sin 2" float ExpressionErrorCode.FunctionNeedsParentheses 0 |> ignore
        check "sin^2(1)" float ExpressionErrorCode.FunctionNeedsParentheses 0 |> ignore
        check "2 3" float ExpressionErrorCode.NumberNeedsOperator 2 |> ignore
        check "pi2" float ExpressionErrorCode.NumberNeedsOperator 2 |> ignore
        check "(1+2)3" float ExpressionErrorCode.NumberNeedsOperator 5 |> ignore
        check "2^3 4" float ExpressionErrorCode.NumberNeedsOperator 4 |> ignore
        check "1.2.3" float ExpressionErrorCode.NumberNeedsOperator 3 |> ignore
        check "2.(1+2)" float ExpressionErrorCode.RepetendInvalid 2 |> ignore
        check "0.()" float ExpressionErrorCode.RepetendInvalid 2 |> ignore
        check "0.(3)e2" float ExpressionErrorCode.RepetendWithExponent 5 |> ignore
        check "0.(3)(4)" float ExpressionErrorCode.RepetendNeedsOperator 5 |> ignore
        check "-0.(3)pi" float ExpressionErrorCode.RepetendNeedsOperator 6 |> ignore
        check "（1）" float ExpressionErrorCode.FullWidthCharacter 0 |> ignore
        check "1,5" float ExpressionErrorCode.DecimalComma 1 |> ignore
        check "1+@" float ExpressionErrorCode.UnexpectedCharacter 2 |> ignore
        check "(1+2" float ExpressionErrorCode.MissingCloseParen 0 |> ignore
        check "1+2)" float ExpressionErrorCode.UnexpectedCloseParen 3 |> ignore
        check "1+" float ExpressionErrorCode.MissingOperand 2 |> ignore
        check "sin()" float ExpressionErrorCode.MissingOperand 4 |> ignore
        check "  " float ExpressionErrorCode.Empty 2 |> ignore
        check "1/0" float ExpressionErrorCode.DivisionByZero 1 |> ignore
        check "1/(1-1)" exact ExpressionErrorCode.DivisionByZero 1 |> ignore
        check "0^-1" exact ExpressionErrorCode.DivisionByZero 1 |> ignore
        Assert.AreEqual("pi", (check "2pi" exact ExpressionErrorCode.NotExact 1).Name)
        Assert.AreEqual("sqrt", (check "sqrt(4)" exact ExpressionErrorCode.NotExact 0).Name)
        check "2^(1/2)" exact ExpressionErrorCode.ExponentNotInteger 1 |> ignore
        Assert.AreEqual("sqrt", (check "sqrt(-1)" float ExpressionErrorCode.DomainError 0).Name)
        check "ln(0)" float ExpressionErrorCode.DomainError 0 |> ignore
        check "(-8)^(1/3)" float ExpressionErrorCode.DomainError 4 |> ignore
        check "exp(1000)" float ExpressionErrorCode.NotFinite 0 |> ignore
        check "2*1e400" float ExpressionErrorCode.NotFinite 2 |> ignore
        Assert.AreEqual("Unknown name 'pie' at character 2.", (failure "2pie" float).Message)
        Assert.IsNull(MatrixExpression.CheckSyntax "2pi")
        Assert.IsNull(MatrixExpression.CheckSyntax "sqrt(2)")   // syntax only: valid in either mode's grammar
        Assert.AreEqual(ExpressionErrorCode.UnknownName, MatrixExpression.CheckSyntax("pie").Code)

    [<TestMethod>]
    member _.SafetyLimits() =
        let code text mode = (failure text mode).Code
        // Nesting is bounded below the stack depth: these return an error instead of overflowing the stack.
        Assert.AreEqual("1", exactOf (String('(', 63) + "1" + String(')', 63)))
        Assert.AreEqual(ExpressionErrorCode.TooDeep, code (String('(', 64) + "1" + String(')', 64)) ArithmeticMode.Exact)
        Assert.AreEqual(ExpressionErrorCode.TooDeep, code (String('(', 499) + "1" + String(')', 499)) ArithmeticMode.Float)
        Assert.AreEqual(ExpressionErrorCode.TooDeep, code (String('-', 998) + "1") ArithmeticMode.Float)
        Assert.AreEqual(ExpressionErrorCode.TooDeep, code (String.replicate 400 "2^" + "2") ArithmeticMode.Float)
        Assert.AreEqual(ExpressionErrorCode.TooDeep, code (String.replicate 150 "sin(" + "1" + String(')', 150)) ArithmeticMode.Float)
        // Limit reached at the end of the text (found by the fuzz test): the span stays inside the text.
        let open64 = String.replicate 64 "2("
        let atEnd = failure open64 ArithmeticMode.Float
        Assert.AreEqual(ExpressionErrorCode.TooDeep, atEnd.Code)
        Assert.AreEqual(open64.Length, atEnd.Position)
        Assert.AreEqual(0, atEnd.Length)
        // Exponents are estimated before computing.
        let watch = Stopwatch.StartNew()
        Assert.AreEqual(ExpressionErrorCode.ResultTooLarge, code "10^99999999" ArithmeticMode.Exact)
        Assert.AreEqual(ExpressionErrorCode.ResultTooLarge, code "9^9^9^9" ArithmeticMode.Exact)
        Assert.AreEqual(ExpressionErrorCode.ResultTooLarge, code "(1/3)^-99999999" ArithmeticMode.Exact)
        Assert.AreEqual(ExpressionErrorCode.ResultTooLarge, code "1e5001" ArithmeticMode.Exact)
        Assert.AreEqual(ExpressionErrorCode.NotFinite, code "10^99999999" ArithmeticMode.Float)
        Assert.AreEqual(ExpressionErrorCode.NotFinite, code "9^9^9^9" ArithmeticMode.Float)
        Assert.IsLessThan(1000L, watch.ElapsedMilliseconds)
        Assert.AreEqual("1", exactOf "1^99999999999")
        Assert.AreEqual("-1", exactOf "(-1)^99999999999")
        Assert.AreEqual(BigInteger.Pow(2I, 16000).ToString(), exactOf "2^16000")
        // Length: 1,000 characters for an expression; plain numbers keep their v0.2.0 limits.
        Assert.AreEqual("500", exactOf ("1" + String.replicate 499 "+1"))
        Assert.AreEqual(ExpressionErrorCode.TooLong, code ("1" + String.replicate 500 "+1") ArithmeticMode.Exact)
        Assert.AreEqual(ExpressionErrorCode.TooLong, code (String('1', 10_001)) ArithmeticMode.Exact)
        Assert.AreEqual(String('9', 4930), exactOf (String('9', 4930)))
        let long = failure ("1" + String('0', 260)) ArithmeticMode.Float
        Assert.AreEqual(ExpressionErrorCode.NumberOutOfRange, long.Code)
        Assert.AreEqual("A floating-point cell exceeds 260 characters.", long.Message)
        // Exact decimals have the integer limits, the same as inside an expression (found by the fuzz test): a
        // plain decimal over 122 characters used to be rejected while "(…)" or "…+0" with the same digits was not.
        let decimal = String('7', 240) + "." + String('3', 100)
        Assert.AreEqual(exactOf ("(" + decimal + ")"), exactOf decimal)
        Assert.AreEqual(exactOf ("-(" + decimal + ")"), exactOf ("-" + decimal))
        Assert.AreEqual(String('9', 4932) + "/10", exactOf (String('9', 4931) + ".9"))
        Assert.AreEqual(ExpressionErrorCode.NumberOutOfRange, code (String('9', 4933) + ".9") ArithmeticMode.Exact)
        // A large result shown as a repeating decimal reads back as the same fraction.
        let fraction = exactOf "7^300/40"
        Assert.AreEqual(fraction, exactOf (ExactFormat.ToRepeating(fraction, ExactFormat.DefaultMaxDigits)))

    [<TestMethod>]
    member _.PlainNumbersMatchVersion020Exactly() =
        // Inputs v0.2.0 accepted: floating point used Double.Parse, exact mode integers, fractions and decimals.
        let floats = [ "1"; "-2"; "+5"; "0.125"; ".5"; "5."; "1e5"; "1E+05"; "-1.5e-3"; "  7  "; "0.1"; "1e-400"
                       "123456789012345678901234567890"; "1.7976931348623157e308"; "4.9e-324" ]
        for text in floats do
            same (Double.Parse(text, NumberStyles.Float, invariant)) (Double.Parse(engine ArithmeticMode.Float text, invariant))
        let exacts = [ "1", "1"; "-2", "-2"; "+5", "5"; "0.125", "1/8"; ".5", "1/2"; "5.", "5"; "1/3", "1/3"; "-2/-4", "1/2"
                       "1/-2", "-1/2"; "+3/4", "3/4"; "6/4", "3/2"; "-0.75", "-3/4"; " 2/3 ", "2/3" ]
        for text, expected in exacts do
            Assert.AreEqual(expected, engine ArithmeticMode.Exact text, text)
        // Random literals: the plain path, the expression path and Double.Parse agree bit for bit.
        let random = Random(2026)
        for _ in 1 .. 2000 do
            let digits count = String(Array.init count (fun _ -> char (int '0' + random.Next 10)))
            let text =
                (if random.Next 3 = 0 then "-" else "") + digits (1 + random.Next 18) + "." + digits (random.Next 18)
                + (if random.Next 2 = 0 then $"e{random.Next(-320, 309)}" else "")
            let expected = Double.Parse(text, NumberStyles.Float, invariant)
            if Double.IsFinite expected then
                same expected (floatOf text)
                same expected (floatOf ("(" + text + ")"))
            let exactText = text.Split('e')[0]
            Assert.AreEqual(exactOf exactText, exactOf ("(" + exactText + ")"), exactText)
        // v0.2.0 errors for plain numbers keep their wording, now with the cell location.
        let error, detail = engineError ArithmeticMode.Float "trace" [| [| "1e3000" |] |] "1"
        Assert.AreEqual("A[1,1]: Expected a finite number in invariant format.", error.Message)
        Assert.AreEqual(ExpressionErrorCode.NumberOutOfRange, detail.Error.Code)
        let _, zero = engineError ArithmeticMode.Exact "trace" [| [| "2/0" |] |] "1"
        Assert.AreEqual(ExpressionErrorCode.DivisionByZero, zero.Error.Code)

    [<TestMethod>]
    member _.BehaviourExtensionsAndEngineIntegration() =
        // Report 2.15: fractions in floating point, scientific notation in exact mode, chained division.
        same (1.0 / 3.0) (Double.Parse(engine ArithmeticMode.Float "1/3", invariant))
        Assert.AreEqual("3/2000", engine ArithmeticMode.Exact "1.5e-3")
        Assert.AreEqual("1/6", engine ArithmeticMode.Exact "1/2/3")
        same (1.0 / 2.0 / 3.0) (Double.Parse(engine ArithmeticMode.Float "1/2/3", invariant))
        // Cells and scalars accept expressions in both modes.
        let scaled = MatrixEngine.Calculate(CalculationRequest(Operation = "scale", A = [| [| "1"; "1/2" |] |], Scalar = "2pi"))
        same (2.0 * Math.PI) (Double.Parse(scaled.Outputs[0].Cells[0][0], invariant))
        let exact = CalculationRequest(Operation = "scale", Mode = ArithmeticMode.Exact, A = [| [| "0.(3)"; "2^10" |] |], Scalar = "1/3+1/6")
        CollectionAssert.AreEqual([| "1/6"; "512" |], MatrixEngine.Calculate(exact).Outputs[0].Cells[0])
        let rotation = MatrixTransform.Parse2D([| [| "cos(pi/3)"; "-sin(pi/3)" |]; [| "sin(pi/3)"; "cos(pi/3)" |] |])
        Assert.AreEqual(1.0, MatrixTransform.Determinant rotation, 1e-12)
        // Errors name the operand and cell.
        let error, detail = engineError ArithmeticMode.Float "add" [| [| "1"; "2pie" |] |] "1"
        Assert.AreEqual("A[1,2]: Unknown name 'pie' at character 2.", error.Message)
        Assert.AreEqual(("A", 1, 2, 1), (detail.Operand, detail.Row, detail.Column, detail.Error.Position))
        Assert.AreEqual("2pie", detail.Text)
        let scalarError, scalar = engineError ArithmeticMode.Exact "scale" [| [| "1" |] |] "sqrt(2)"
        Assert.StartsWith("Scalar: 'sqrt' is unavailable in exact mode", scalarError.Message)
        Assert.AreEqual(ExpressionErrorCode.NotExact, scalar.Error.Code)
        // The transform page marks bad cells itself: its message has no location prefix.
        let transform = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.Parse2D([| [| "1"; "x" |]; [| "0"; "1" |] |]) |> ignore)
        Assert.AreEqual("Unknown name 'x' at character 1.", transform.Message)
        Assert.AreEqual(2, (transform.InnerException :?> ExpressionException).Column)

    [<TestMethod>]
    member _.ClipboardRoundTripAndFill() =
        // Copy (Format as TSV) then paste (ParseCells) gives back the same text, expressions and blanks included.
        let cells = [| [| "2pi"; "1/3"; "-1+2"; "" |]; [| "sqrt(2)/2"; "0.(3)"; "1.5e3"; "  7 " |] |]
        let pasted = MatrixFiles.ParseCells(MatrixFiles.Format(cells, "tsv"))
        CollectionAssert.AreEqual([| "2pi"; "1/3"; "-1+2"; "" |], pasted[0])
        CollectionAssert.AreEqual([| "sqrt(2)/2"; "0.(3)"; "1.5e3"; "  7 " |], pasted[1])
        // From Excel or plain text: Tab, comma and space separation as in v0.2.0, and a whole line when that reads.
        CollectionAssert.AreEqual([| "2pi"; "3" |], (MatrixFiles.ParseCells "2pi\t3\n1\t2")[0])
        CollectionAssert.AreEqual([| "1"; "2"; "3" |], (MatrixFiles.ParseCells "1 2 3")[0])
        CollectionAssert.AreEqual([| "1 + 2" |], (MatrixFiles.ParseCells "1 + 2")[0])
        CollectionAssert.AreEqual([| "pi" |], (MatrixFiles.ParseCells "pi")[0])
        // A bad cell is reported with its row and column and the position inside the cell.
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.ParseCells "1\t2\n3\t2pie" |> ignore)
        let detail = Assert.IsInstanceOfType<ExpressionException>(error.InnerException)
        Assert.AreEqual((null, 2, 2, ExpressionErrorCode.UnknownName, 1), (detail.Operand, detail.Row, detail.Column, detail.Error.Code, detail.Error.Position))
        // Syntax only: pi is accepted whatever mode the calculation will use. File import still takes numbers only.
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.Parse("2pi,1", "csv") |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.ParseCells "1\t2\n3" |> ignore) |> ignore

    [<TestMethod>]
    member _.CopyQuotesCellsWithSpacesInAnyShape() =
        // Copy quotes every cell containing white space, so the shape and text survive in one column (no Tab
        // separates the cells there) as well as in several columns.
        let roundTrip (cells: string array array) =
            let tsv = MatrixFiles.Format(cells, "tsv")
            for row in cells do
                for cell in row do
                    if cell.Contains ' ' then Assert.Contains($"\"'{cell}\"", tsv)
            let back = MatrixFiles.ParseCells tsv
            Assert.HasCount(cells.Length, back)
            Array.iter2 (fun (expected: string array) actual -> CollectionAssert.AreEqual(expected, actual)) cells back
        roundTrip [| [| "2 pi" |]; [| "3" |]; [| "" |]; [| " 7 " |]; [| "1 + 2" |] |]
        roundTrip [| [| "2 pi"; "1" |]; [| "sin(pi / 2)"; "" |] |]
        roundTrip [| [| "2 pi" |] |]
        roundTrip [| [| "2 pi"; "3"; "4" |] |]

    [<TestMethod>]
    member _.ExportConversionIsAllOrNothing() =
        let none = Threading.CancellationToken.None
        let cells = [| [| "2pi"; " 0.10 "; "1/3" |]; [| "1e3"; "0.(3)"; "-2^2" |] |]
        let floats = MatrixFiles.ToNumericCells(cells, ArithmeticMode.Float, "A", none)
        // Importable numbers keep their text; expressions become round-trip values.
        CollectionAssert.AreEqual([| (2.0 * Math.PI).ToString("R", invariant); "0.10"; "1/3" |], floats[0])
        CollectionAssert.AreEqual([| "1e3"; (1.0 / 3.0).ToString("R", invariant); "-4" |], floats[1])
        Assert.AreEqual(floats.Length, (MatrixFiles.Parse(MatrixFiles.Format(floats, "csv"), "csv")).Length)
        let exact = MatrixFiles.ToNumericCells([| [| "0.(3)"; "1/2/3"; "2^10" |] |], ArithmeticMode.Exact, "B", none)
        CollectionAssert.AreEqual([| "1/3"; "1/6"; "1024" |], exact[0])
        // One failing cell stops the whole export and names it.
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.ToNumericCells(cells, ArithmeticMode.Exact, "A", none) |> ignore)
        let detail = Assert.IsInstanceOfType<ExpressionException>(error.InnerException)
        Assert.AreEqual(("A", 1, 1, ExpressionErrorCode.NotExact), (detail.Operand, detail.Row, detail.Column, detail.Error.Code))
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.ToNumericCells([| [| "1"; "" |] |], ArithmeticMode.Float, "A", none) |> ignore) |> ignore

    [<TestMethod>]
    member _.EvaluateCellsAndPlainNumbers() =
        let values = MatrixExpression.EvaluateCells([| [| "2pi"; ""; "x"; "1/3" |] |], ArithmeticMode.Float)
        near (2.0 * Math.PI) values[0, 0]
        Assert.IsTrue(Double.IsNaN values[0, 1] && Double.IsNaN values[0, 2])
        same (1.0 / 3.0) values[0, 3]
        let exact = MatrixExpression.EvaluateCells([| [| "-0.(3)"; "pi" |] |], ArithmeticMode.Exact)
        same (-1.0 / 3.0) exact[0, 0]
        Assert.IsTrue(Double.IsNaN exact[0, 1])
        for text in [ "1"; " -2.5e3 "; "3/4"; ".5" ] do Assert.IsTrue(MatrixExpression.IsPlainNumber text, text)
        for text in [ "2pi"; "1/2/3"; ""; "abc"; null ] do Assert.IsFalse(MatrixExpression.IsPlainNumber text, string text)
