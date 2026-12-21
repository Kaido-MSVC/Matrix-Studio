namespace MatrixStudio.Core.Tests

open System
open System.Globalization
open Microsoft.VisualStudio.TestTools.UnitTesting
open MathNet.Numerics.LinearAlgebra.Double
open MatrixStudio.Core

/// The floating-point determinant (v1.0): it overflows or underflows only when det(A) itself is out of the range of
/// doubles, whatever the order and size of the pivots; below the normal range it warns.
[<TestClass>]
type DeterminantRangeTests() =
    let warning = "The determinant is smaller than the floating-point range and is shown as 0 or with lost digits. Exact mode gives the exact value."
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let calculate (a: string array array) =
        MatrixEngine.Calculate(CalculationRequest(Operation = "determinant", Mode = ArithmeticMode.Float, A = a))
    let run text = calculate (parse text)
    let value (result: CalculationResult) = Double.Parse(result.Outputs[0].Cells[0][0], CultureInfo.InvariantCulture)
    let warned (result: CalculationResult) = result.Warnings |> Array.contains warning
    let relative expected actual = abs (actual - expected) / abs expected

    [<TestMethod>]
    member _.BelowTheRangeIsZeroWithAWarning() =
        // det = 1E-400: v0.9.0 gave 0 without a warning.
        let result = run "1E-200 0;0 1E-200"
        Assert.AreEqual("0", result.Outputs[0].Cells[0][0])
        Assert.IsTrue(warned result)
        // det = 1E-320, a subnormal: v0.9.0 gave 9.999888672E-321 without a warning; now the nearest subnormal.
        let subnormal = run "1E-160 0;0 1E-160"
        Assert.IsTrue(Double.IsSubnormal(value subnormal))
        Assert.IsLessThanOrEqualTo(Double.Epsilon, abs (value subnormal - 1E-320))
        Assert.IsTrue(warned subnormal)
        Assert.HasCount(1, subnormal.Warnings)

    [<TestMethod>]
    member _.InRangeDespiteThePivots() =
        // det = 1E-100: v0.9.0 gave 0, the product of 1E-200 · 1E-200 underflowed before 1E300.
        let low = run "1E-200 0 0;0 1E-200 0;0 0 1E300"
        Assert.IsLessThan(1e-15, relative 1E-100 (value low))
        Assert.IsFalse(warned low)
        // det = 1E100: v0.9.0 refused it (exit code 4), 1E200 · 1E200 overflowed before 1E-300.
        let high = run "1E200 0 0;0 1E200 0;0 0 1E-300"
        Assert.IsLessThan(1e-15, relative 1E100 (value high))
        Assert.IsEmpty(high.Warnings)

    [<TestMethod>]
    member _.AboveTheRangeIsStillRefused() =
        // det = 1E400: as in v0.9.0, the CLI exits with code 4.
        let failure = Assert.ThrowsExactly<ArgumentException>(fun () -> run "1E200 0;0 1E200" |> ignore)
        Assert.AreEqual("Arithmetic produced an out-of-range result.", failure.Message)
        // det = 1E500 with pivots of mixed sizes: refused as well.
        Assert.ThrowsExactly<ArgumentException>(fun () -> run "1E300 0 0;0 1E-100 0;0 0 1E300" |> ignore) |> ignore

    [<TestMethod>]
    member _.TheSignIsKept() =
        Assert.IsLessThan(1e-15, relative -1E-100 (value (run "-1E-200 0 0;0 1E-200 0;0 0 1E300")))
        // One row swap (odd permutation): −1E-100; a cycle of three rows (even): +1E-100.
        Assert.IsLessThan(1e-15, relative -1E-100 (value (run "0 1E-200 0;1E-200 0 0;0 0 1E300")))
        Assert.IsLessThan(1e-15, relative 1E-100 (value (run "0 0 1E300;1E-200 0 0;0 1E-200 0")))
        Assert.IsLessThan(1e-15, relative -1E100 (value (run "0 1E200 0;1E200 0 0;0 0 1E-300")))
        // Below the range a negative determinant keeps its sign as well.
        let negative = run "-1E-160 0;0 1E-160"
        Assert.IsLessThan(0.0, value negative)
        Assert.IsTrue(warned negative)

    [<TestMethod>]
    member _.SingularHasNoWarning() =
        // The last: 1E200 · 1E200 overflows before the pivot 0, and ∞ · 0 is NaN; v0.9.0 refused it (exit code 4).
        for text in [ "1 2;2 4"; "1E-200 1E-200;1E-200 1E-200"; "1E200 1E200 0;1E200 1E200 0;0 0 1E-300"; "1E200 0 0;0 1E200 0;0 0 0" ] do
            let result = run text
            Assert.AreEqual(0.0, value result, text)
            Assert.IsEmpty(result.Warnings, text)

    [<TestMethod>]
    member _.SingularAtTheToleranceIsWordedSo() =
        // det = 1E100, but rank 2 at the tolerance: "treated as singular", not "singular" (v1.0).
        for operation in [ "inverse"; "power" ] do
            let request = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Float, A = parse "1E200 0 0;0 1E200 0;0 0 1E-300", Exponent = -1)
            let failure = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate request |> ignore)
            Assert.AreEqual("At the selected tolerance, the matrix is treated as singular, so it cannot be inverted.", failure.Message, operation)

    [<TestMethod>]
    member _.OrdinaryMatricesAreBitForBitAsBefore() =
        // No partial product of the pivots leaves the normal range: the result is MathNet's Determinant(), as in
        // v0.9.0, to the last bit.
        let random = Random 20261221
        for scale in [ 1.0; 1e-30; 1e30; 1e-150 ] do
            for n in 1 .. 12 do
                let a = Array2D.init n n (fun _ _ -> scale * (2.0 * random.NextDouble() - 1.0))
                let expected = DenseMatrix.OfArray(a).Determinant()
                if Double.IsNormal expected then
                    let result = calculate (Array.init n (fun r -> Array.init n (fun c -> a[r,c].ToString("R", CultureInfo.InvariantCulture))))
                    Assert.AreEqual(BitConverter.DoubleToInt64Bits expected, BitConverter.DoubleToInt64Bits(value result), $"{scale} {n}")
                    Assert.IsEmpty(result.Warnings)
