namespace MatrixStudio.Core.Tests

open System
open System.Globalization
open Microsoft.VisualStudio.TestTools.UnitTesting
open MathNet.Numerics.LinearAlgebra.Double
open MatrixStudio.Core

/// Minors and cofactors in floating point (v1.0): out of range only when the value itself is, as determinant;
/// an underflow gives one warning per calculation.
[<TestClass>]
type CofactorRangeTests() =
    let determinantWarning = "The determinant is smaller than the floating-point range and is shown as 0 or with lost digits. Exact mode gives the exact value."
    let valuesWarning = "Some values in this result are smaller than the floating-point range and are shown as 0 or with lost digits. Exact mode gives the exact values."
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let request operation text = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Float, A = parse text)
    let calculate (r: CalculationRequest) = MatrixEngine.Calculate r
    let run operation text = calculate (request operation text)
    let number (text: string) = Double.Parse(text, CultureInfo.InvariantCulture)
    let output name (result: CalculationResult) = (result.Outputs |> Array.find (fun o -> o.Name = name)).Cells
    let relative expected actual = abs (actual - expected) / abs expected
    let text (grid: string array array) row column =
        let line = grid[row]
        line[column]
    let at grid row column = number (text grid row column)
    /// Every partial product of 1E200 · 1E200 · … overflows, but each cofactor is in range:
    /// C₁₁ = C₂₂ = 1E-200, C₃₃ = 1E300, C₄₄ = 1E100.
    let wide = "1E200 0 0 0;0 1E200 0 0;0 0 1E-300 0;0 0 0 1E-100"

    [<TestMethod>]
    member _.CofactorsInRangeDespiteThePivots() =
        // v0.9.0 refused both (exit code 4).
        for operation, name in [ "cofactor-matrix", "cofactors"; "adjugate", "adj(A)" ] do
            let result = run operation wide
            let c = output name result
            Assert.IsLessThan(1e-15, relative 1E-200 (at c 0 0), operation)
            Assert.IsLessThan(1e-15, relative 1E-200 (at c 1 1), operation)
            Assert.IsLessThan(1e-15, relative 1E300 (at c 2 2), operation)
            Assert.IsLessThan(1e-15, relative 1E100 (at c 3 3), operation)
            Assert.AreEqual("0", c[0][1], operation)
            // The matrix is ill-conditioned (and warned about), but nothing underflows.
            Assert.IsFalse(result.Warnings |> Array.exists (fun w -> w.Contains "floating-point range"), operation)
        let minor = request "minor" wide
        minor.MinorRow <- 4
        minor.MinorColumn <- 4
        let m = calculate minor
        Assert.IsLessThan(1e-15, relative 1E100 (at (output "M[4,4]" m) 0 0))
        Assert.IsLessThan(1e-15, relative 1E100 (at (output "C[4,4]" m) 0 0))
        // Along row 4: a₄₄ · C₄₄ = 1E-100 · 1E100 = 1.
        let expansion = request "cofactor-expansion" wide
        expansion.ExpansionIndex <- 4
        let e = calculate expansion
        Assert.IsLessThan(1e-15, relative 1.0 (at (output "det(A)" e) 0 0))

    [<TestMethod>]
    member _.AboveTheRangeIsStillRefused() =
        // C₃₃ = 1E200 · 1E200 = 1E400.
        let failure = Assert.ThrowsExactly<ArgumentException>(fun () -> run "cofactor-matrix" "1E200 0 0;0 1E200 0;0 0 1" |> ignore)
        Assert.AreEqual("Arithmetic produced an out-of-range result.", failure.Message)
        Assert.ThrowsExactly<ArgumentException>(fun () -> run "adjugate" "1E200 0 0;0 1E200 0;0 0 1" |> ignore) |> ignore

    [<TestMethod>]
    member _.UnderflowGivesOneWarning() =
        // C₃₃ = 1E-400 and C₁₁ · … : one warning for the whole matrix, not one per value.
        let tiny = "1E-200 0 0;0 1E-200 0;0 0 1E-200"
        for operation, name in [ "cofactor-matrix", "cofactors"; "adjugate", "adj(A)" ] do
            let result = run operation tiny
            Assert.AreEqual("0", text (output name result) 2 2, operation)
            CollectionAssert.AreEqual([| valuesWarning |], result.Warnings |> Array.filter (fun w -> w.Contains "floating-point range"), operation)
        let expansion = run "cofactor-expansion" tiny
        CollectionAssert.AreEqual([| valuesWarning |], expansion.Warnings |> Array.filter (fun w -> w.Contains "floating-point range"))
        // minor has one value: the determinant's warning.
        let minor = request "minor" "1 0 0;0 1E-200 0;0 0 1E-200"
        let m = calculate minor
        Assert.AreEqual("0", text (output "M[1,1]" m) 0 0)
        CollectionAssert.Contains(m.Warnings, determinantWarning)
        CollectionAssert.DoesNotContain(m.Warnings, valuesWarning)
        // In range: no warning.
        Assert.IsFalse((run "cofactor-matrix" "1 2;3 4").Warnings |> Array.exists (fun w -> w.Contains "floating-point range"))

    [<TestMethod>]
    member _.OrdinaryCofactorsAreBitForBitAsBefore() =
        let random = Random 20261221
        for n in 2 .. 7 do
            let a = Array2D.init n n (fun _ _ -> 2.0 * random.NextDouble() - 1.0)
            let text = String.Join(";", Array.init n (fun r -> String.Join(" ", Array.init n (fun c -> a[r,c].ToString("R", CultureInfo.InvariantCulture)))))
            let c = output "cofactors" (run "cofactor-matrix" text)
            for i in 0 .. n - 1 do
                for j in 0 .. n - 1 do
                    let minor = Array2D.init (n - 1) (n - 1) (fun r k -> a[(if r < i then r else r + 1), (if k < j then k else k + 1)])
                    let expected = (if (i + j) % 2 = 0 then 1.0 else -1.0) * DenseMatrix.OfArray(minor).LU().Determinant + 0.0
                    Assert.AreEqual(BitConverter.DoubleToInt64Bits expected, BitConverter.DoubleToInt64Bits(at c i j), $"{n} {i} {j}")
