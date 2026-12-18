namespace MatrixStudio.Core.Tests

open System
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MathNet.Numerics.LinearAlgebra.Double
open MatrixStudio.Core

/// Least squares, the pseudoinverse and the projection matrix (v0.8.0 stage 2).
[<TestClass>]
type LeastSquaresTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let floating operation a b =
        MatrixEngine.Calculate(CalculationRequest(Operation = operation, A = parse a, B = parse b))
    let oldWarning = "Relative residual exceeds the requested tolerance."

    [<TestMethod>]
    member _.InconsistentSystemsNoLongerWarn() =
        // Decision D10. Each system has no solution, so b − Ax ≠ 0 and the relative residual is far above
        // 100 × tolerance: v0.7.0 warned "Relative residual exceeds the requested tolerance." for these correct
        // least-squares solutions. Now the warning follows Aᵀ(b − Ax) = 0; the relative residual is still reported.
        for a, b, solution, residual in
            [ "1 1;1 0;0 1", "1;1;1", [| 2.0 / 3.0; 2.0 / 3.0 |], 1.0 / 3.0
              "1;1;1", "1;2;9", [| 4.0 |], Math.Sqrt 38.0 / Math.Sqrt 86.0
              // Rank deficient: the minimum-norm solution.
              "1 1;1 1;1 1", "1;2;4", [| 7.0 / 6.0; 7.0 / 6.0 |], Math.Sqrt (14.0 / 3.0) / Math.Sqrt 21.0
              // A line fit: y = 1 + x through (0, 1), (1, 1), (2, 4) misses every point.
              "1 0;1 1;1 2", "1;1;4", [| 0.5; 1.5 |], Math.Sqrt 1.5 / Math.Sqrt 18.0 ] do
            let result = floating "least-squares" a b
            Assert.AreEqual("least-squares", result.Status, a)
            Assert.IsEmpty(result.Warnings, a)
            for i, expected in Array.indexed solution do
                Assert.AreEqual(expected, Double.Parse(result.Outputs[0].Cells[i][0], Globalization.CultureInfo.InvariantCulture), 1e-12, a)
            Assert.IsTrue(result.RelativeResidual.HasValue)
            Assert.AreEqual(residual, result.RelativeResidual.Value, 1e-12, a)
            // What made v0.7.0 warn.
            Assert.IsGreaterThan(100.0 * 1e-12, result.RelativeResidual.Value, a)
        // A consistent system: no warning before, none now.
        let exact = floating "least-squares" "1 0;0 1;1 1" "1;2;3"
        Assert.IsEmpty(exact.Warnings)
        Assert.IsLessThan(1e-12, exact.RelativeResidual.Value)
        // The old message stays for the other operations (solve, inverse, …).
        Assert.AreEqual("Relative residual exceeds the requested tolerance.", oldWarning)

    [<TestMethod>]
    member _.TheNormalResidualMeasuresTheNormalEquations() =
        let a = DenseMatrix.OfArray(array2D [ [ 1.0; 1.0 ]; [ 1.0; 0.0 ]; [ 0.0; 1.0 ] ])
        let b = DenseMatrix.OfArray(array2D [ [ 1.0 ]; [ 1.0 ]; [ 1.0 ] ])
        let sigma = a.Svd(false).S[0]
        let solution = DenseMatrix.OfArray(array2D [ [ 2.0 / 3.0 ]; [ 2.0 / 3.0 ] ])
        Assert.IsLessThan(1e-15, Numeric.normalResidual a solution b sigma)
        // A wrong x: the solution of the first two equations only, (1, 0).
        let wrong = DenseMatrix.OfArray(array2D [ [ 1.0 ]; [ 0.0 ] ])
        Assert.IsGreaterThan(0.01, Numeric.normalResidual a wrong b sigma)
        // Zero A, or zero x and b: 0, not NaN.
        let zero = DenseMatrix.Create(3, 2, 0.0)
        Assert.AreEqual(0.0, Numeric.normalResidual zero solution b 0.0)
        Assert.AreEqual(0.0, Numeric.normalResidual a (DenseMatrix.Create(2, 1, 0.0)) (DenseMatrix.Create(3, 1, 0.0)) sigma)

    [<TestMethod>]
    member _.TheNewWarningInLatex() =
        let request = CalculationRequest(Operation = "least-squares", A = parse "1;1", B = parse "1;2")
        let result = CalculationResult([||], [||], "least-squares", Nullable(), [| Numeric.normalEquationWarning |])
        let report = LatexFormat.Report(request, result, LatexOptions(), CancellationToken.None)
        StringAssert.Contains(report, @"\item The least-squares solution does not satisfy $A^{\mathsf{T}}(b - Ax) = 0$ within the requested tolerance.")
