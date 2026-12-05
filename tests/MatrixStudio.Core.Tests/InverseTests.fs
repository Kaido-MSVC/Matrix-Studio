namespace MatrixStudio.Core.Tests

open System
open System.Globalization
open MatrixStudio.Core
open MathNet.Numerics.LinearAlgebra
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Floating-point inverse: from order 128 on it is computed by blocked substitution on Math.NET's LU (v0.4.0);
/// below that it must stay the v0.3.0 result (Math.NET's Inverse() of the matrix scaled by its largest entry).
[<TestClass>]
type InverseTests() =
    let invariant = CultureInfo.InvariantCulture
    let text (x: Matrix<double>) =
        Array.init x.RowCount (fun r -> Array.init x.ColumnCount (fun c -> x[r, c].ToString("R", invariant)))
    let parse (cells: string array array) =
        Matrix<double>.Build.Dense(cells.Length, cells[0].Length, fun r c -> Double.Parse(cells[r][c], invariant))
    let maxAbs (x: Matrix<double>) = x.Enumerate() |> Seq.fold (fun s v -> max s (abs v)) 0.0
    /// The v0.3.0 path, written out from public Math.NET calls.
    let reference (x: Matrix<double>) =
        let s = maxAbs x
        x.Map(fun v -> v / s).Inverse().Map(fun v -> v / s)
    let residual (x: Matrix<double>) (inverse: Matrix<double>) =
        (x * inverse - Matrix<double>.Build.DenseIdentity x.RowCount).FrobeniusNorm() / sqrt (float x.RowCount)
    let inverse (cells: string array array) =
        let result = MatrixEngine.Calculate(CalculationRequest(Operation = "inverse", A = cells))
        result, parse result.Outputs[0].Cells
    let random (rng: Random) n = Matrix<double>.Build.Dense(n, n, fun _ _ -> rng.NextDouble() * 2.0 - 1.0)
    /// U·diag(s)·Vᵀ with random orthogonal U, V and singular values from 1 down to 1/condition.
    let conditioned (rng: Random) n (condition: float) =
        let orthogonal () = (random rng n).QR().Q
        let s = Array.init n (fun i -> Math.Pow(condition, -(float i) / float (n - 1)))
        orthogonal () * Matrix<double>.Build.DenseOfDiagonalArray s * orthogonal().Transpose()

    [<TestMethod>]
    member _.BelowTheThresholdTheResultIsUnchanged() =
        let rng = Random(11)
        for n in [ 2; 11; 64; 127 ] do
            let x = random rng n
            let cells = text x
            let _, actual = inverse cells
            let expected = text (reference (parse cells))
            Array.iteri2 (fun r (e: string array) a -> CollectionAssert.AreEqual(e, a, $"order {n}, row {r}")) expected (text actual)

    [<TestMethod>]
    member _.AboveTheThresholdTheResidualMatchesTheReference() =
        let rng = Random(12)
        let cases = [ "random 128", random rng 128, 1.0; "random 300", random rng 300, 1.0
                      "cond 1e6", conditioned rng 256 1e6, 1e6; "cond 1e10", conditioned rng 256 1e10, 1e10 ]
        for name, matrix, condition in cases do
            let cells = text matrix
            let x = parse cells
            let result, actual = inverse cells
            let expected = reference x
            let rNew, rOld = residual x actual, residual x expected
            Assert.IsTrue(rNew <= max (10.0 * rOld) 1e-10, $"{name}: residual {rNew} against {rOld}")
            let difference = maxAbs (actual - expected) / maxAbs expected
            // Random matrices have a modest condition number; 1e-8 · 1e3 bounds them generously.
            let bound = 1e-8 * max condition 1e3
            Assert.IsTrue(difference <= bound, $"{name}: difference {difference} over {bound}")
            Assert.IsTrue(result.RelativeResidual.HasValue, name)

    [<TestMethod>]
    member _.SingularAndIllConditionedHandlingIsUnchanged() =
        // A rank-deficient 200 × 200 matrix is still rejected by the SVD test before any inverse is formed.
        let rng = Random(13)
        let x = random rng 200
        for c in 0 .. 199 do x[199, c] <- x[0, c] + x[1, c]
        Assert.ThrowsExactly<ArgumentException>(fun () -> inverse (text x) |> ignore) |> ignore
        // An ill-conditioned one (1e10 > 1/√tolerance) inverts with the usual warning.
        let result, _ = inverse (text (conditioned rng 200 1e10))
        CollectionAssert.Contains(result.Warnings, "The matrix is ill-conditioned at the selected tolerance.")
