namespace MatrixStudio.Core.Tests

open System
open System.Globalization
open Microsoft.VisualStudio.TestTools.UnitTesting
open MathNet.Numerics.LinearAlgebra.Double
open MatrixStudio.Core

/// Cramer's rule in floating point (v1.0): refused when det(A), det(Aᵢ) or xᵢ is above the range of doubles, as
/// in v0.9.0; below it, 0 or subnormal with one warning, and xᵢ from the scaled determinants.
[<TestClass>]
type CramerRangeTests() =
    let valuesWarning = "Some values in this result are smaller than the floating-point range and are shown as 0 or with lost digits. Exact mode gives the exact values."
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let run a b = MatrixEngine.Calculate(CalculationRequest(Operation = "cramer", Mode = ArithmeticMode.Float, A = parse a, B = parse b))
    let number (text: string) = Double.Parse(text, CultureInfo.InvariantCulture)
    let column name (result: CalculationResult) =
        (result.Outputs |> Array.find (fun o -> o.Name = name)).Cells |> Array.map (fun row -> number (Array.head row))
    let relative expected actual = abs (actual - expected) / abs expected
    let underflowWarnings (result: CalculationResult) = result.Warnings |> Array.filter (fun w -> w.Contains "floating-point range")
    let text (a: double[,]) =
        String.Join(";", Array.init (Array2D.length1 a) (fun r ->
            String.Join(" ", Array.init (Array2D.length2 a) (fun c -> a[r,c].ToString("R", CultureInfo.InvariantCulture)))))

    [<TestMethod>]
    member _.DeterminantsAboveTheRangeAreRefused() =
        // det(A) = 1E400 and det(Aᵢ) = 1E400, the solution [1; 1] in range: refused (exit code 4), as in v0.9.0.
        let failure = Assert.ThrowsExactly<ArgumentException>(fun () -> run "1E200 0;0 1E200" "1E200;1E200" |> ignore)
        Assert.AreEqual("Arithmetic produced an out-of-range result.", failure.Message)

    [<TestMethod>]
    member _.DeterminantsBelowTheRangeStillGiveTheSolution() =
        // det(A) = 1E-400, det(A₁) = 1E-400, det(A₂) = 2E-400: shown as 0; x = [1; 2] from the scaled forms.
        let result = run "1E-200 0;0 1E-200" "1E-200;2E-200"
        CollectionAssert.AreEqual([| 0.0 |], column "det(A)" result)
        CollectionAssert.AreEqual([| 0.0; 0.0 |], column "det(A_i)" result)
        let x = column "solution" result
        Assert.IsLessThan(1e-15, relative 1.0 x[0])
        Assert.IsLessThan(1e-15, relative 2.0 x[1])
        CollectionAssert.AreEqual([| valuesWarning |], underflowWarnings result)

    [<TestMethod>]
    member _.SolutionBelowTheRange() =
        // xᵢ = 1E-10 / 1E300 = 1E-310, a subnormal, with the warning; every determinant is in range.
        let result = run "1E150 0;0 1E150" "1E-160;1E-160"
        for value in column "solution" result do
            Assert.IsTrue(Double.IsSubnormal value)
            Assert.IsLessThan(1e-4, relative 1E-310 value)
        CollectionAssert.AreEqual([| valuesWarning |], underflowWarnings result)
        // x₁ = 1E-350: 0 with the same single warning.
        let zero = run "1E150 0;0 1E150" "1E-200;1E-200"
        Assert.AreEqual(0.0, (column "solution" zero)[0])
        CollectionAssert.AreEqual([| valuesWarning |], underflowWarnings zero)

    [<TestMethod>]
    member _.SingularIsStillRefused() =
        let failure = Assert.ThrowsExactly<ArgumentException>(fun () -> run "1 2;2 4" "1;2" |> ignore)
        StringAssert.StartsWith(failure.Message, "At the selected tolerance, A is treated as singular")

    [<TestMethod>]
    member _.OrdinarySystemsAreBitForBitAsBefore() =
        let random = Random 20261221
        for n in 2 .. 8 do
            let a = Array2D.init n n (fun _ _ -> 2.0 * random.NextDouble() - 1.0)
            let b = Array2D.init n 1 (fun _ _ -> 2.0 * random.NextDouble() - 1.0)
            let result = run (text a) (text b)
            let detA = DenseMatrix.OfArray(a).LU().Determinant
            let x = column "solution" result
            for i in 0 .. n - 1 do
                let replaced = DenseMatrix.OfArray a
                replaced.SetColumn(i, Array.init n (fun r -> b[r,0]))
                let expected = replaced.LU().Determinant / detA + 0.0
                Assert.AreEqual(BitConverter.DoubleToInt64Bits expected, BitConverter.DoubleToInt64Bits x[i], $"{n} {i}")
            Assert.IsEmpty(underflowWarnings result)
