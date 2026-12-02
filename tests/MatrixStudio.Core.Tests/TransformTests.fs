namespace MatrixStudio.Core.Tests

open System
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

[<TestClass>]
type TransformTests() =
    let near (expected: double) (actual: double) = Assert.AreEqual(expected, actual, 1e-12)
    let points (values: (double * double) list) =
        let a = values |> List.toArray
        Array2D.init a.Length 2 (fun i c -> if c = 0 then fst a[i] else snd a[i])

    [<TestMethod>]
    member _.PresetsHaveKnownEntriesAndDeterminants() =
        let rotation = MatrixTransform.Rotation2D(Math.PI / 2.0, false)
        Assert.AreEqual(TransformKind.Linear2D, rotation.Kind)
        near 0.0 rotation[0, 0]
        near -1.0 rotation[0, 1]
        near 1.0 rotation[1, 0]
        near 1.0 (MatrixTransform.Determinant rotation)
        near 6.0 (MatrixTransform.Determinant(MatrixTransform.Scale2D(2.0, 3.0, false)))
        let shear = MatrixTransform.Shear2D(2.0, 0.0, true)
        Assert.AreEqual(TransformKind.Homogeneous2D, shear.Kind)
        near 2.0 shear[0, 1]
        near 1.0 shear[2, 2]
        near 1.0 (MatrixTransform.Determinant shear)
        let mirror = MatrixTransform.Reflection2D(0.0, false)
        near 1.0 mirror[0, 0]
        near -1.0 mirror[1, 1]
        near -1.0 (MatrixTransform.Determinant mirror)
        Assert.IsTrue(MatrixTransform.Analyze(mirror).ReversesOrientation)
        let move = MatrixTransform.Translation2D(5.0, -2.0)
        near 5.0 move[0, 2]
        near -2.0 move[1, 2]
        let info = MatrixTransform.Analyze move
        Assert.IsTrue info.IsAffine
        near 1.0 info.AreaScale.Value
        Assert.IsFalse info.IsSingular

    [<TestMethod>]
    member _.ParsesAndAppliesAffineTransforms() =
        let parsed = MatrixTransform.Parse2D [| [| "2"; "0"; "1" |]; [| "0"; "3"; "-1" |]; [| "0"; "0"; "1" |] |]
        Assert.AreEqual(TransformKind.Homogeneous2D, parsed.Kind)
        near 6.0 (MatrixTransform.Analyze(parsed).AreaScale.Value)
        let result = MatrixTransform.Apply(parsed, points [ (1.0, 1.0); (0.0, 0.0) ])
        near 3.0 result.Points[0, 0]
        near 2.0 result.Points[0, 1]
        near 1.0 result.Points[1, 0]
        near -1.0 result.Points[1, 1]
        Assert.AreEqual(0, result.InfiniteCount)
        let rotated = MatrixTransform.Apply(MatrixTransform.Rotation2D(Math.PI / 2.0, false), points [ (1.0, 0.0) ])
        near 0.0 rotated.Points[0, 0]
        near 1.0 rotated.Points[0, 1]
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.Parse2D [| [| "1"; "2"; "3" |]; [| "4"; "5"; "6" |] |] |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.Parse2D [| [| "1"; "x" |]; [| "0"; "1" |] |] |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.From2D(Array2D.zeroCreate 3 3) |> ignore) |> ignore

    [<TestMethod>]
    member _.SingularAndProjectiveCases() =
        let flat = MatrixTransform.Parse2D [| [| "1"; "2" |]; [| "2"; "4" |] |]
        let info = MatrixTransform.Analyze flat
        Assert.IsTrue info.IsSingular
        Assert.AreEqual(1, info.ImageDimension)
        Assert.AreEqual(0, MatrixTransform.Analyze(MatrixTransform.Scale2D(0.0, 0.0, true)).ImageDimension)
        Assert.AreEqual(2, MatrixTransform.Analyze(MatrixTransform.Rotation2D(1.0, false)).ImageDimension)
        near 0.0 info.Determinant
        Assert.IsFalse info.ReversesOrientation
        // A large translation must not make a regular affine map look singular.
        Assert.IsFalse(MatrixTransform.Analyze(MatrixTransform.Translation2D(1e9, 1e9)).IsSingular)
        // w = x + 1: the point x = -1 maps to infinity.
        let projective = MatrixTransform.From2D(array2D [ [ 1.0; 0.0; 0.0 ]; [ 0.0; 1.0; 0.0 ]; [ 1.0; 0.0; 1.0 ] ])
        let projectiveInfo = MatrixTransform.Analyze projective
        Assert.IsFalse projectiveInfo.IsAffine
        Assert.IsFalse projectiveInfo.AreaScale.HasValue
        Assert.AreEqual(2, projectiveInfo.ImageDimension)
        let crossing = MatrixTransform.Apply(projective, points [ (0.0, 0.0); (-3.0, 0.0) ])
        near 1.0 crossing.Weights[0]
        near -2.0 crossing.Weights[1]
        let result = MatrixTransform.Apply(projective, points [ (1.0, 2.0); (-1.0, 5.0) ])
        near 0.5 result.Points[0, 0]
        near 1.0 result.Points[0, 1]
        Assert.IsTrue result.Finite[0]
        Assert.IsFalse result.Finite[1]
        Assert.IsTrue(Double.IsNaN result.Points[1, 0])
        Assert.AreEqual(1, result.InfiniteCount)
        Assert.HasCount(1, result.Warnings)
