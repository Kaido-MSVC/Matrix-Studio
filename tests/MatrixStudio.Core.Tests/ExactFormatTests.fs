namespace MatrixStudio.Core.Tests

open System
open System.Diagnostics
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

[<TestClass>]
type ExactFormatTests() =
    let show cell = ExactFormat.ToRepeating(cell, ExactFormat.DefaultMaxDigits)

    [<TestMethod>]
    member _.RepeatingDecimals() =
        Assert.AreEqual("0.(142857)", show "1/7")
        Assert.AreEqual("0.1(6)", show "1/6")
        Assert.AreEqual("-0.(3)", show "-1/3")
        Assert.AreEqual("-0.1(6)", show "-1/6")
        Assert.AreEqual("2.(3)", show "7/3")
        Assert.AreEqual("3.(142857)", show "22/7")
        Assert.AreEqual("0.0(5)", show "1/18")
        Assert.AreEqual("0.(09)", show "1/11")
        // Finite decimals, integers and anything that is not a fraction come back as they are.
        Assert.AreEqual("0.125", show "1/8")
        Assert.AreEqual("-2.5", show "-5/2")
        Assert.AreEqual("0.0001", show "1/10000")
        for cell in [ "5"; "-12"; "0"; "1.5"; "1e3"; ""; "abc"; "1/0"; "1/x"; "/3" ] do
            Assert.AreEqual(cell, show cell, cell)
        // 0.(9) is read as 1 and so shown as 1; an unreduced input is reduced.
        let one = MatrixExpression.Interpret("0.(9)", ArithmeticMode.Exact)
        Assert.AreEqual("1", show one.Value)
        Assert.AreEqual("0.(3)", show "2/6")
        Assert.AreEqual("2", show "4/2")
        Assert.AreEqual("0.(3)", show "-1/-3")

    [<TestMethod>]
    member _.LimitKeepsTheFraction() =
        // The non-repeating part plus the period count against the limit: exactly at it is fine, one over is not.
        Assert.AreEqual("0.(142857)", ExactFormat.ToRepeating("1/7", 6))
        Assert.AreEqual("1/7", ExactFormat.ToRepeating("1/7", 5))
        Assert.AreEqual("0.1(6)", ExactFormat.ToRepeating("1/6", 2))
        Assert.AreEqual("1/6", ExactFormat.ToRepeating("1/6", 1))
        Assert.AreEqual("0.125", ExactFormat.ToRepeating("1/8", 3))
        Assert.AreEqual("1/8", ExactFormat.ToRepeating("1/8", 2))
        // 1/9967 repeats every 9,966 digits; 1/9973 every 554 (report 3.2).
        Assert.AreEqual("1/9967", show "1/9967")
        Assert.AreEqual("1/9973", show "1/9973")
        let long = ExactFormat.ToRepeating("1/9973", 1000)
        Assert.StartsWith("0.(0001", long)
        Assert.HasCount(554, long.Substring(3, long.Length - 4))   // "0.(" + 554 digits + ")"
        // A finite decimal with thousands of digits is too long as well.
        let huge = "1/" + string (Numerics.BigInteger.Pow(2I, 16000))
        Assert.AreEqual(huge, show huge)
        Assert.ThrowsExactly<ArgumentOutOfRangeException>(fun () -> ExactFormat.ToRepeating("1/3", 0) |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentNullException>(fun () -> ExactFormat.ToRepeating(null, 100) |> ignore) |> ignore

    [<TestMethod>]
    member _.GivingUpIsQuick() =
        // 1/(10^40 + 7) has a period far beyond any limit: the cost is bounded by the limit, not the denominator.
        let cell = "1/" + string (Numerics.BigInteger.Pow(10I, 40) + 7I)
        let watch = Stopwatch.StartNew()
        Assert.AreEqual(cell, show cell)
        Assert.AreEqual(cell, ExactFormat.ToRepeating(cell, 100000))
        // A 16,000-bit denominator with no factor 2 or 5 as well.
        let large = "1/" + string (Numerics.BigInteger.Pow(3I, 10000) + 2I)
        Assert.AreEqual(large, show large)
        Assert.IsLessThan(2000L, watch.ElapsedMilliseconds)

    [<TestMethod>]
    member _.TextReportOption() =
        let result = MatrixEngine.Calculate(CalculationRequest(Operation = "inverse", Mode = ArithmeticMode.Exact, A = [| [| "3"; "0" |]; [| "0"; "8" |] |], ShowSteps = true))
        let plain = MatrixFiles.FormatReport(result, "txt")
        Assert.AreEqual(plain, MatrixFiles.FormatReport(result, "txt", false))
        let repeating = MatrixFiles.FormatReport(result, "txt", true)
        Assert.Contains("1/3 0", plain)
        Assert.Contains("0.(3) 0", repeating)
        Assert.Contains("0 0.125", repeating)
        // JSON never changes: Cells and Display stay fractions.
        Assert.AreEqual(MatrixFiles.FormatReport(result, "json"), MatrixFiles.FormatReport(result, "json", true))
