namespace MatrixStudio.Core.Tests

open System
open MatrixStudio.Core
open MathNet.Numerics.LinearAlgebra
open Microsoft.VisualStudio.TestTools.UnitTesting

[<TestClass>]
type Transform3DTests() =
    let near (expected: double) (actual: double) = Assert.AreEqual(expected, actual, 1e-12)
    let points (values: (double * double * double) list) =
        let a = values |> List.toArray
        Array2D.init a.Length 3 (fun i c -> let x, y, z = a[i] in [| x; y; z |][c])
    let entries (expected: int list list) (matrix: TransformMatrix) =
        expected |> List.iteri (fun r row -> row |> List.iteri (fun c v -> near (double v) matrix[r, c]))
    let throws (f: unit -> obj) = Assert.ThrowsExactly<ArgumentException>(fun () -> f () |> ignore) |> ignore

    [<TestMethod>]
    member _.PresetsHaveKnownEntriesAndDeterminants() =
        let quarter = Math.PI / 2.0
        let x = MatrixTransform.Rotation3D(Axis3D.X, quarter, false)
        Assert.AreEqual(TransformKind.Linear3D, x.Kind)
        x |> entries [ [ 1; 0; 0 ]; [ 0; 0; -1 ]; [ 0; 1; 0 ] ]
        MatrixTransform.Rotation3D(Axis3D.Y, quarter, false) |> entries [ [ 0; 0; 1 ]; [ 0; 1; 0 ]; [ -1; 0; 0 ] ]
        let z = MatrixTransform.Rotation3D(Axis3D.Z, quarter, true)
        Assert.AreEqual(TransformKind.Homogeneous3D, z.Kind)
        z |> entries [ [ 0; -1; 0; 0 ]; [ 1; 0; 0; 0 ]; [ 0; 0; 1; 0 ]; [ 0; 0; 0; 1 ] ]
        for axis in [ Axis3D.X; Axis3D.Y; Axis3D.Z ] do
            near 1.0 (MatrixTransform.Determinant(MatrixTransform.Rotation3D(axis, 0.7, false)))
        // Rodrigues about (0, 0, 2) is the rotation about Z, at any axis length.
        let about = MatrixTransform.RotationAbout3D(0.0, 0.0, 2.0, 0.7, false)
        let aboutZ = MatrixTransform.Rotation3D(Axis3D.Z, 0.7, false)
        for r in 0 .. 2 do
            for c in 0 .. 2 do near aboutZ[r, c] about[r, c]
        // About (1, 1, 1) by 120° the axes cycle x → y → z.
        MatrixTransform.RotationAbout3D(1.0, 1.0, 1.0, 2.0 * Math.PI / 3.0, false) |> entries [ [ 0; 0; 1 ]; [ 1; 0; 0 ]; [ 0; 1; 0 ] ]
        let mirror = MatrixTransform.Reflection3D(0.0, 0.0, 5.0, false)
        mirror |> entries [ [ 1; 0; 0 ]; [ 0; 1; 0 ]; [ 0; 0; -1 ] ]
        near -1.0 (MatrixTransform.Determinant(MatrixTransform.Reflection3D(1.0, 2.0, 3.0, true)))
        Assert.IsTrue(MatrixTransform.Analyze(mirror).ReversesOrientation)
        near 24.0 (MatrixTransform.Determinant(MatrixTransform.Scale3D(2.0, 3.0, 4.0, false)))
        near 24.0 (MatrixTransform.Analyze(MatrixTransform.Scale3D(2.0, 3.0, 4.0, true)).VolumeScale.Value)
        let shear = MatrixTransform.Shear3D(1.0, 2.0, 3.0, 4.0, 5.0, 6.0, false)
        shear |> entries [ [ 1; 1; 2 ]; [ 3; 1; 4 ]; [ 5; 6; 1 ] ]
        Assert.AreEqual(TransformKind.Linear3D, MatrixTransform.Identity3D(false).Kind)
        let move = MatrixTransform.Translation3D(1.0, -2.0, 3.0)
        Assert.AreEqual(TransformKind.Homogeneous3D, move.Kind)
        let info = MatrixTransform.Analyze move
        Assert.IsTrue info.IsAffine
        Assert.IsFalse info.IsProjective
        Assert.IsFalse info.AreaScale.HasValue
        near 1.0 info.VolumeScale.Value
        Assert.AreEqual(3, info.ImageDimension)
        let moved = MatrixTransform.Apply(move, points [ (1.0, 1.0, 1.0) ])
        near 2.0 moved.Points[0, 0]
        near -1.0 moved.Points[0, 1]
        near 4.0 moved.Points[0, 2]
        // 2D analyses carry no volume scale.
        Assert.IsFalse(MatrixTransform.Analyze(MatrixTransform.Scale2D(2.0, 3.0, false)).VolumeScale.HasValue)
        Assert.IsFalse(MatrixTransform.Analyze(MatrixTransform.Translation2D(1.0, 1.0)).IsProjective)

    [<TestMethod>]
    member _.FourByFourDeterminantMatchesMathNet() =
        let random = Random(4)
        let cases =
            [ yield! List.init 20 (fun _ -> Array2D.init 4 4 (fun _ _ -> random.NextDouble() * 20.0 - 10.0))
              // Zero leading pivots: row exchanges are needed.
              array2D [ [ 0.0; 2.0; 1.0; 3.0 ]; [ 0.0; 0.0; 4.0; 1.0 ]; [ 5.0; 1.0; 0.0; 2.0 ]; [ 1.0; 0.0; 0.0; 0.0 ] ]
              array2D [ [ 0.0; 1.0; 0.0; 0.0 ]; [ 1.0; 0.0; 0.0; 0.0 ]; [ 0.0; 0.0; 0.0; 1.0 ]; [ 0.0; 0.0; 1.0; 0.0 ] ]
              // Singular.
              array2D [ [ 1.0; 2.0; 3.0; 4.0 ]; [ 2.0; 4.0; 6.0; 8.0 ]; [ 0.0; 1.0; 0.0; 1.0 ]; [ 1.0; 0.0; 1.0; 0.0 ] ] ]
        for values in cases do
            let expected = Matrix<double>.Build.DenseOfArray(values).Determinant()
            Assert.AreEqual(expected, MatrixTransform.Determinant(MatrixTransform.From3D values), 1e-12 * max 1.0 (abs expected))
        near 1.0 (MatrixTransform.Determinant(MatrixTransform.From3D(array2D [ [ 0.0; 1.0; 0.0; 0.0 ]; [ 1.0; 0.0; 0.0; 0.0 ]; [ 0.0; 0.0; 0.0; 1.0 ]; [ 0.0; 0.0; 1.0; 0.0 ] ])))

    [<TestMethod>]
    member _.CollapsedSpacesHaveTheRightImageDimension() =
        let dimension (values: int list list) =
            MatrixTransform.Analyze(MatrixTransform.From3D(array2D values |> Array2D.map double)).ImageDimension
        // Linear: onto a plane, a line, a point.
        Assert.AreEqual(2, dimension [ [ 1; 0; 0 ]; [ 0; 1; 0 ]; [ 0; 0; 0 ] ])
        Assert.AreEqual(1, dimension [ [ 1; 2; 3 ]; [ 2; 4; 6 ]; [ -1; -2; -3 ] ])
        Assert.AreEqual(0, dimension [ [ 0; 0; 0 ]; [ 0; 0; 0 ]; [ 0; 0; 0 ] ])
        Assert.AreEqual(3, dimension [ [ 2; 1; 0 ]; [ 0; 1; 0 ]; [ 0; 0; 3 ] ])
        // Affine (a translation does not count): onto a plane, a line, a point.
        Assert.AreEqual(2, dimension [ [ 1; 0; 0; 5 ]; [ 0; 1; 0; 5 ]; [ 0; 0; 0; 5 ]; [ 0; 0; 0; 1 ] ])
        Assert.AreEqual(1, dimension [ [ 1; 1; 0; 5 ]; [ 0; 0; 0; 5 ]; [ 0; 0; 0; 5 ]; [ 0; 0; 0; 1 ] ])
        Assert.AreEqual(0, dimension [ [ 0; 0; 0; 5 ]; [ 0; 0; 0; 5 ]; [ 0; 0; 0; 5 ]; [ 0; 0; 0; 1 ] ])
        let flat = MatrixTransform.Analyze(MatrixTransform.Scale3D(1.0, 1.0, 0.0, true))
        Assert.IsTrue flat.IsSingular
        near 0.0 flat.VolumeScale.Value
        Assert.IsFalse flat.ReversesOrientation
        // A large translation must not make a regular affine map look singular.
        Assert.IsFalse(MatrixTransform.Analyze(MatrixTransform.Translation3D(1e9, -1e9, 1e9)).IsSingular)
        // Projective: rank 4, 3, 2, 1 → space, plane, line, point.
        Assert.AreEqual(3, dimension [ [ 1; 0; 0; 0 ]; [ 0; 1; 0; 0 ]; [ 0; 0; 1; 0 ]; [ 0; 0; 1; 1 ] ])
        Assert.AreEqual(2, dimension [ [ 1; 0; 0; 0 ]; [ 0; 1; 0; 0 ]; [ 0; 0; 0; 0 ]; [ 0; 0; 1; 1 ] ])
        Assert.AreEqual(1, dimension [ [ 1; 0; 0; 0 ]; [ 0; 0; 0; 0 ]; [ 0; 0; 0; 0 ]; [ 0; 0; 1; 1 ] ])
        Assert.AreEqual(0, dimension [ [ 0; 0; 0; 0 ]; [ 0; 0; 0; 0 ]; [ 0; 0; 0; 0 ]; [ 0; 0; 1; 1 ] ])
        let projective = MatrixTransform.Analyze(MatrixTransform.From3D(array2D [ [ 1.0; 0.0; 0.0; 0.0 ]; [ 0.0; 1.0; 0.0; 0.0 ]; [ 0.0; 0.0; 0.0; 0.0 ]; [ 0.0; 0.0; 1.0; 1.0 ] ]))
        Assert.IsTrue projective.IsProjective
        Assert.IsTrue projective.IsSingular
        Assert.IsFalse projective.VolumeScale.HasValue

    [<TestMethod>]
    member _.PerspectiveAndScaledAffineMaps() =
        // w = 1 + z/2: z = −2 goes to infinity, beyond it w < 0.
        let perspective = MatrixTransform.Perspective3D 2.0
        let info = MatrixTransform.Analyze perspective
        Assert.IsTrue info.IsProjective
        Assert.IsFalse info.IsAffine
        Assert.IsFalse info.VolumeScale.HasValue
        Assert.AreEqual(3, info.ImageDimension)
        let result = MatrixTransform.Apply(perspective, points [ (2.0, 4.0, 2.0); (1.0, 1.0, -2.0); (1.0, 0.0, -4.0); (0.0, 0.0, 0.0) ])
        near 1.0 result.Points[0, 0]
        near 2.0 result.Points[0, 1]
        near 1.0 result.Points[0, 2]
        near 2.0 result.Weights[0]
        Assert.IsFalse result.Finite[1]
        Assert.IsTrue(Double.IsNaN result.Points[1, 2])
        near -1.0 result.Weights[2]
        Assert.IsTrue result.Finite[2]
        near -1.0 result.Points[2, 0]
        near 4.0 result.Points[2, 2]
        Assert.AreEqual(1, result.InfiniteCount)
        Assert.HasCount(1, result.Warnings)
        // An affine map with c = 2: the same as scale 1 and translation (1, 2, 3).
        let scaled = MatrixTransform.From3D(array2D [ [ 2.0; 0.0; 0.0; 2.0 ]; [ 0.0; 2.0; 0.0; 4.0 ]; [ 0.0; 0.0; 2.0; 6.0 ]; [ 0.0; 0.0; 0.0; 2.0 ] ])
        let scaledInfo = MatrixTransform.Analyze scaled
        Assert.IsTrue scaledInfo.IsAffine
        near 1.0 scaledInfo.VolumeScale.Value
        near 16.0 scaledInfo.Determinant
        let moved = MatrixTransform.Apply(scaled, points [ (1.0, 1.0, 1.0) ])
        near 2.0 moved.Points[0, 0]
        near 3.0 moved.Points[0, 1]
        near 4.0 moved.Points[0, 2]
        near 2.0 moved.Weights[0]
        // Linear 3D maps take n × 3 points; 2D maps keep n × 2.
        let linear = MatrixTransform.Apply(MatrixTransform.Rotation3D(Axis3D.Z, Math.PI / 2.0, false), points [ (1.0, 0.0, 5.0) ])
        near 0.0 linear.Points[0, 0]
        near 1.0 linear.Points[0, 1]
        near 5.0 linear.Points[0, 2]
        throws (fun () -> MatrixTransform.Apply(perspective, Array2D.zeroCreate 1 2) :> obj)
        throws (fun () -> MatrixTransform.Apply(MatrixTransform.Identity2D false, Array2D.zeroCreate 1 3) :> obj)

    [<TestMethod>]
    member _.BadInputIsRejected() =
        throws (fun () -> MatrixTransform.From3D(Array2D.zeroCreate 2 2) :> obj)
        throws (fun () -> MatrixTransform.From3D(Array2D.zeroCreate 3 4) :> obj)
        throws (fun () -> MatrixTransform.From3D(Array2D.zeroCreate 5 5) :> obj)
        throws (fun () -> MatrixTransform.Parse3D [| [| "1"; "0" |]; [| "0"; "1" |] |] :> obj)
        let allZeroLastRow = Array2D.init 4 4 (fun r c -> if r < 3 && r = c then 1.0 else 0.0)
        let error = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.From3D allZeroLastRow |> ignore)
        Assert.AreEqual("The last row of a homogeneous transformation cannot be all zero.", error.Message)
        let withNaN = Array2D.init 3 3 (fun r c -> if r = 1 && c = 2 then nan else 1.0)
        Assert.AreEqual("Transformation entries must be finite.", Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.From3D withNaN |> ignore).Message)
        throws (fun () -> MatrixTransform.Rotation3D(Axis3D.X, nan, false) :> obj)
        Assert.AreEqual("The rotation axis cannot be the zero vector.",
                        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.RotationAbout3D(0.0, 0.0, 0.0, 1.0, false) |> ignore).Message)
        throws (fun () -> MatrixTransform.RotationAbout3D(nan, 0.0, 1.0, 1.0, false) :> obj)
        Assert.AreEqual("The reflection normal cannot be the zero vector.",
                        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.Reflection3D(0.0, 0.0, 0.0, true) |> ignore).Message)
        Assert.AreEqual("The perspective distance d cannot be zero.",
                        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.Perspective3D 0.0 |> ignore).Message)
        throws (fun () -> MatrixTransform.Perspective3D infinity :> obj)
        throws (fun () -> MatrixTransform.Perspective3D 1e-320 :> obj)   // 1/d overflows
        throws (fun () -> MatrixTransform.Scale3D(1.0, infinity, 1.0, false) :> obj)
        // Expressions parse as in 2D; a bad cell carries the expression error.
        let parsed = MatrixTransform.Parse3D [| [| "cos(pi/2)"; "-1"; "0" |]; [| "1"; "0"; "0" |]; [| "0"; "0"; "2^1" |] |]
        near 2.0 (MatrixTransform.Determinant parsed)
        let bad = Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixTransform.Parse3D [| [| "1"; "0"; "0" |]; [| "0"; "x"; "0" |]; [| "0"; "0"; "1" |] |] |> ignore)
        Assert.IsInstanceOfType<ExpressionException>(bad.InnerException) |> ignore
