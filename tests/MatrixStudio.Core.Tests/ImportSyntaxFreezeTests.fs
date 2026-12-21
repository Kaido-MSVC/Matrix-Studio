namespace MatrixStudio.Core.Tests

open System
open System.IO
open System.Text
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// What the inputs take, frozen in v1.0 (docs/COMPATIBILITY.md, section 1.4): every written form accepted now keeps
/// its value. 1.x may accept more (a form refused now may become valid), so refusals are not frozen here; the limits
/// are frozen as the least 1.x accepts.
[<TestClass>]
type ImportSyntaxFreezeTests() =
    /// Text, exact value (null: refused in exact mode), floating-point value (null: refused in floating point).
    static let expressions: (string * string * string) list =
        [ "3", "3", "3"
          "-2", "-2", "-2"
          "+5", "5", "5"
          " 7 ", "7", "7"
          "1.5", "3/2", "1.5"
          ".5", "1/2", "0.5"
          "4.", "4", "4"
          "1e3", "1000", "1000"
          "2.5E-3", "1/400", "0.0025"
          "-1.e2", "-100", "-100"
          "1/3", "1/3", "0.3333333333333333"
          "-3/4", "-3/4", "-0.75"
          "2/-4", "-1/2", "-0.5"
          // Repeating decimals.
          "0.(3)", "1/3", "0.3333333333333333"
          "1.2(34)", "611/495", "1.2343434343434343"
          "-0.(142857)", "-1/7", "-0.14285714285714285"
          // Operators, precedence, implicit multiplication.
          "1+2", "3", "3"
          "2*3-4", "2", "2"
          "(1+2)*3", "9", "9"
          "2^10", "1024", "1024"
          "2^-2", "1/4", "0.25"
          "-2^2", "-4", "-4"
          "(-2)^2", "4", "4"
          "2^3^2", "512", "512"
          "2(3+1)", "8", "8"
          "abs(-3)", "3", "3"
          // Constants and functions: floating point only.
          "2pi", null, "6.283185307179586"
          "1/2pi", null, "1.5707963267948966"
          "pi", null, "3.141592653589793"
          "e", null, "2.718281828459045"
          "sqrt(2)", null, "1.4142135623730951"
          "2^0.5", null, "1.4142135623730951"
          "cbrt(27)", null, "3"
          "exp(1)", null, "2.718281828459045"
          "ln(e)", null, "1"
          "log(100)", null, "2"
          "sin(pi/2)", null, "1"
          "cos(0)", null, "1"
          "tan(0)", null, "0"
          "asin(1)", null, "1.5707963267948966"
          "acos(1)", null, "0"
          "atan(1)", null, "0.7853981633974483"
          "sinh(0)", null, "0"
          "cosh(0)", null, "1"
          "tanh(0)", null, "0"
          "sin(90deg)", null, "1"
          "180deg", null, "3.141592653589793"
          // One parameter: exact mode only (v0.9.0); the value is its polynomial, the letter in lower case.
          "k^2-1", "k^2-1", null
          "(k+1)/2", "(1/2)k+1/2", null
          "2k(k-3)", "2k^2-6k", null
          "K+1", "k+1", null
          "λ", "λ", null ]

    static let temporary (name: string) (bytes: byte array) (check: string -> unit) =
        let folder = Directory.CreateTempSubdirectory("matrix-import-freeze-")
        try
            let path = Path.Combine(folder.FullName, name)
            File.WriteAllBytes(path, bytes)
            check path
        finally folder.Delete(true)

    static let cells (rows: string array array) = rows |> Array.map (String.concat ",") |> String.concat ";"

    [<TestMethod>]
    member _.EveryAcceptedExpressionKeepsItsValue() =
        for text, exact, float in expressions do
            let check (mode: ArithmeticMode) (expected: string) =
                let info = MatrixExpression.Interpret(text, mode)
                if isNull expected then Assert.IsFalse(info.IsValid, $"{text} ({mode}) is accepted now: move it to a value")
                else
                    Assert.IsTrue(info.IsValid, $"{text} ({mode}) is refused")
                    if mode = ArithmeticMode.Exact then Assert.AreEqual(expected, info.Value, text)
                    else
                        // Floating point: the value, not the last digit (section 3 of COMPATIBILITY).
                        let e = Double.Parse(expected, Globalization.CultureInfo.InvariantCulture)
                        let a = Double.Parse(info.Value, Globalization.CultureInfo.InvariantCulture)
                        Assert.AreEqual(e, a, 4.0 * Double.Epsilon + 2e-16 * abs e, text)
            check ArithmeticMode.Exact exact
            check ArithmeticMode.Float float

    [<TestMethod>]
    member _.FileLayoutsKeepTheirCells() =
        let read format (text: string) = cells (MatrixFiles.Parse(text, format))
        // CSV: commas; cells trimmed; quotes and the leading ' that exports add are removed; blank lines skipped;
        // CR LF, LF and no final line end alike.
        Assert.AreEqual("1,-2,+3;.5,4.,-0.25", read "csv" "1,-2,+3\n.5,4.,-0.25\n")
        Assert.AreEqual("1,2;3,4", read "csv" "\n1 , 2\r\n\r\n   \n 3,4\n\n")
        Assert.AreEqual("1,2", read "csv" "1,2")
        // Inside quotes the spaces stay; the value ignores them.
        Assert.AreEqual("1,1/2,3/4;-5, 6 ,-7/8", read "csv" "\"1\",\"'1/2\",'3/4\r\n\"-5\",\" 6 \",\"'-7/8\"\r\n")
        // TSV: tabs.
        Assert.AreEqual("1,1/2;3,-2.5", read "tsv" "1\t1/2\n3\t-2.5\n")
        // Plain text: the first non-blank line picks tabs, commas or white space.
        Assert.AreEqual("1,1/2,-3;4,5.5,6", read "auto" "1   1/2 -3\n 4\t5.5 6 \n")
        Assert.AreEqual("1,1/2;3,4", read "auto" "1,1/2\n3,4\n")
        Assert.AreEqual("1,2;3,4", read "auto" "1\t2\n3\t4\n")
        // JSON: numbers as written, strings as given.
        Assert.AreEqual("1,-2.50,1E-2;0.25,3e2,12345678901234567890", read "json" "[[1, -2.50, 1E-2], [0.25, 3e2, 12345678901234567890]]")
        Assert.AreEqual("1,-2/3, 4 ;1e3,.5,+6.", read "json" """[["1", "-2/3", " 4 "], ["1e3", ".5", "+6."]]""")
        // A UTF-8 byte order mark is skipped; the extension picks the format.
        let bom = Array.append [| 239uy; 187uy; 191uy |] (Encoding.UTF8.GetBytes "1,2\n3,4\n")
        temporary "a.csv" bom (fun path -> Assert.AreEqual("1,2;3,4", cells (MatrixFiles.Load path)))
        temporary "a.txt" (Encoding.UTF8.GetBytes "1 2\n3 4\n") (fun path -> Assert.AreEqual("1,2;3,4", cells (MatrixFiles.Load path)))
        temporary "a.json" (Encoding.UTF8.GetBytes "[[1,2],[3,4]]") (fun path -> Assert.AreEqual("1,2;3,4", cells (MatrixFiles.Load path)))

    [<TestMethod>]
    member _.FilesTakeExpressionsAndOneParameter() =
        // v0.9.0: a cell may be an expression; in exact mode it may hold one parameter. The cells are kept as written
        // and evaluated by the calculation.
        Assert.AreEqual("1/2+1/3,2pi;sqrt(2),0.(3)", cells (MatrixFiles.Parse("1/2+1/3,2pi\nsqrt(2),0.(3)\n", "csv")))
        Assert.AreEqual("k^2-1,1/2;2k,k", cells (MatrixFiles.Parse("k^2-1\t1/2\n2k\tk\n", "tsv")))
        Assert.AreEqual("1+2,3*4", cells (MatrixFiles.Parse("1+2 3*4\n", "auto")))
        // A parameter needs exact mode.
        MatrixFiles.CheckParameters([| [| "k"; "1" |] |], ArithmeticMode.Exact)
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.CheckParameters([| [| "k"; "1" |] |], ArithmeticMode.Float)) |> ignore
        // In a file separated by spaces an expression has none: "1 + 2" is three fields there.
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.Parse("1 + 2\n", "auto") |> ignore) |> ignore
        // The calculation evaluates them.
        let a = MatrixFiles.Parse("1/2+1/3,2^3\n4,5/7\n", "csv")
        let result = MatrixEngine.Calculate(CalculationRequest(Operation = "transpose", Mode = ArithmeticMode.Exact, A = a))
        Assert.AreEqual("5/6,4;8,5/7", cells result.Outputs[0].Cells)

    [<TestMethod>]
    member _.LimitsAreAtLeastThoseOfV1() =
        // The least 1.x accepts: larger limits are an addition, smaller ones a breaking change.
        let limits = SizeLimits.Default
        Assert.IsGreaterThanOrEqualTo(2000, limits.FloatAxis)
        Assert.IsGreaterThanOrEqualTo(1_000_000, limits.FloatCells)
        Assert.IsGreaterThanOrEqualTo(1000, limits.SubspaceAxis)
        Assert.IsGreaterThanOrEqualTo(32L * 1024L * 1024L, limits.FileBytes)
        // Exact mode: 64 × 64 (a 64 × 64 identity is 4,096 small cells).
        let identity n = Array.init n (fun r -> Array.init n (fun c -> if r = c then "1" else "0"))
        let transpose n = MatrixEngine.Calculate(CalculationRequest(Operation = "transpose", Mode = ArithmeticMode.Exact, A = identity n))
        Assert.AreEqual(64, (transpose 64).Outputs[0].Cells.Length)
        Assert.ThrowsExactly<ArgumentException>(fun () -> transpose 65 |> ignore) |> ignore

    [<TestMethod>]
    member _.ParenthesesNestUpTo63() =
        // 63 parentheses, 64 levels with the expression itself (since v0.3.0). 64 parentheses are refused now; 1.x may
        // allow more, and then this second check moves up.
        let nested n = String('(', n) + "1" + String(')', n)
        for mode in [ ArithmeticMode.Exact; ArithmeticMode.Float ] do
            let deepest = MatrixExpression.Interpret(nested 63, mode)
            Assert.IsTrue(deepest.IsValid, $"63 parentheses ({mode})")
            Assert.AreEqual("1", deepest.Value)
            Assert.IsFalse(MatrixExpression.Interpret(nested 64, mode).IsValid, $"64 parentheses ({mode})")

    [<TestMethod>]
    member _.FileLimitsHoldAtTheirBoundary() =
        // Small limits instead of large files: 4 rows or columns, 12 cells, 200 bytes.
        let limits = SizeLimits(4, 12, 4, 200L)
        let file (rows: int) (columns: int) =
            String.concat "\n" [ for _ in 1 .. rows -> String.concat "," [ for _ in 1 .. columns -> "1" ] ] + "\n"
        let load (text: string) = fun () -> temporary "m.csv" (Encoding.UTF8.GetBytes text) (fun path -> MatrixFiles.Load(path, limits) |> ignore)
        load (file 4 3) ()                               // at every limit: 4 rows, 12 cells
        load (file 3 4) ()
        Assert.ThrowsExactly<ArgumentException>(load (file 5 1)) |> ignore      // a row more
        Assert.ThrowsExactly<ArgumentException>(load (file 1 5)) |> ignore      // a column more
        Assert.ThrowsExactly<ArgumentException>(load (file 4 4)) |> ignore      // a cell more than 12
        load ("1," + String('0', 190) + "\n") ()          // 193 bytes

        Assert.ThrowsExactly<ArgumentException>(load ("1," + String('0', 200) + "\n")) |> ignore   // over 200 bytes
