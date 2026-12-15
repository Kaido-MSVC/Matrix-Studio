namespace MatrixStudio.Core

open System
open MathNet.Numerics.LinearAlgebra

/// The coordinate model of a transformation matrix.
type TransformKind =
    /// 2 × 2 linear map of the plane.
    | Linear2D = 0
    /// 3 × 3 homogeneous map of the plane (affine or projective).
    | Homogeneous2D = 1
    /// 3 × 3 linear map of space.
    | Linear3D = 2
    /// 4 × 4 homogeneous map of space (affine or projective).
    | Homogeneous3D = 3

/// A coordinate axis of space, for rotations about it (right-hand rule).
type Axis3D =
    | X = 0
    | Y = 1
    | Z = 2

/// An immutable, validated transformation matrix with finite entries.
type TransformMatrix internal (kind: TransformKind, values: double[,]) =
    member _.Kind = kind
    member _.Size = values.GetLength 0
    member _.Item with get (row: int, column: int) = values[row, column]
    /// A copy of the entries, indexed [row, column].
    member _.ToArray() = Array2D.copy values
    member internal _.Values = values

/// Geometric facts about a transformation that the visualizer needs.
type TransformAnalysis internal (determinant: double, areaScale: Nullable<double>, volumeScale: Nullable<double>,
                                  isAffine: bool, isSingular: bool, imageDimension: int) =
    /// Determinant of the full matrix.
    member _.Determinant = determinant
    /// Dimension of the image. In 2D: 2 (plane), 1 (collapses onto a line) or 0 (a point); in 3D: 3 (space),
    /// 2 (collapses onto a plane), 1 (a line) or 0 (a point).
    member _.ImageDimension = imageDimension
    /// Signed area scale factor of a 2D map; null for a projective map, whose scale varies with position, and in 3D.
    member _.AreaScale = areaScale
    /// Signed volume scale factor of a 3D map; null for a projective map, whose scale varies with position, and in 2D.
    member _.VolumeScale = volumeScale
    /// True for a linear map, or a homogeneous one whose last row is (0, …, 0, c) with c ≠ 0.
    member _.IsAffine = isAffine
    /// True for a homogeneous map that is not affine: straight lines may pass through infinity, so they must be
    /// sampled densely rather than drawn from their end points.
    member _.IsProjective = not isAffine
    member _.IsSingular = isSingular
    /// True when the map reverses orientation (a reflection); false for singular or projective maps.
    member _.ReversesOrientation =
        let scale = if areaScale.HasValue then areaScale else volumeScale
        scale.HasValue && not isSingular && scale.Value < 0.0

/// Points after a transformation. Points whose homogeneous w is near zero map to infinity:
/// their coordinates are NaN and their entry in Finite is false.
type TransformedPoints internal (points: double[,], finite: bool[], weights: double[], infiniteCount: int, warnings: string array) =
    /// Transformed coordinates, n × 2 (x, y) in 2D or n × 3 (x, y, z) in 3D.
    member _.Points = points
    member _.Finite = finite
    /// Homogeneous w of each point before division (1 for a linear map). A segment whose end points
    /// have w of opposite sign passes through infinity and must not be drawn as a straight segment.
    member _.Weights = weights
    member _.InfiniteCount = infiniteCount
    member _.Warnings = warnings

module internal TransformMath =
    let maxPoints = 1_000_000

    let square n (f: int -> int -> double) = Array2D.init n n f

    let identity n = square n (fun r c -> if r = c then 1.0 else 0.0)

    let embed homogeneous (linear: double[,]) =
        if not homogeneous then linear
        else square 3 (fun r c -> if r < 2 && c < 2 then linear[r, c] elif r = c then 1.0 else 0.0)

    /// A 3 × 3 linear part, or the 4 × 4 homogeneous matrix holding it.
    let embed3D homogeneous (linear: double[,]) =
        if not homogeneous then linear
        else square 4 (fun r c -> if r < 3 && c < 3 then linear[r, c] elif r = c then 1.0 else 0.0)

    /// Determinant of a 4 × 4 matrix by LU decomposition with partial pivoting.
    let private determinant4 (m: double[,]) =
        let a = Array2D.copy m
        let mutable det = 1.0
        let mutable k = 0
        while k < 4 && det <> 0.0 do
            let mutable pivot = k
            for r in k + 1 .. 3 do
                if abs a[r, k] > abs a[pivot, k] then pivot <- r
            if a[pivot, k] = 0.0 then det <- 0.0
            else
                if pivot <> k then
                    for c in 0 .. 3 do
                        let t = a[k, c]
                        a[k, c] <- a[pivot, c]
                        a[pivot, c] <- t
                    det <- -det
                det <- det * a[k, k]
                for r in k + 1 .. 3 do
                    let factor = a[r, k] / a[k, k]
                    for c in k + 1 .. 3 do a[r, c] <- a[r, c] - factor * a[k, c]
            k <- k + 1
        det

    let determinant (m: double[,]) =
        match m.GetLength 0 with
        | 2 -> m[0, 0] * m[1, 1] - m[0, 1] * m[1, 0]
        | 3 ->
            m[0, 0] * (m[1, 1] * m[2, 2] - m[1, 2] * m[2, 1])
            - m[0, 1] * (m[1, 0] * m[2, 2] - m[1, 2] * m[2, 0])
            + m[0, 2] * (m[1, 0] * m[2, 1] - m[1, 1] * m[2, 0])
        | 4 -> determinant4 m
        | _ -> Limits.fail "Determinant is implemented for 2 × 2, 3 × 3 and 4 × 4 matrices."

    /// Numerical rank by SVD, with the threshold of Numeric's rank (largest singular value × tolerance).
    let svdRank tolerance (m: double[,]) =
        let s = Matrix<double>.Build.DenseOfArray(m).Svd(false).S
        let threshold = s[0] * tolerance
        s |> Seq.filter (fun x -> x > threshold) |> Seq.length

    let maxAbs (m: double[,]) =
        let mutable result = 0.0
        m |> Array2D.iter (fun v -> result <- max result (abs v))
        result

    /// Numerical rank of a 2 × 2 or 3 × 3 matrix, relative to its largest entry.
    let rank tolerance (m: double[,]) =
        let n = m.GetLength 0
        let scale = maxAbs m
        if scale = 0.0 then 0
        elif abs (determinant m) > tolerance * Math.Pow(scale, double n) then n
        elif n = 2 then 1
        else
            let minor r0 r1 c0 c1 = m[r0, c0] * m[r1, c1] - m[r0, c1] * m[r1, c0]
            let pairs = [ (0, 1); (0, 2); (1, 2) ]
            let full =
                pairs |> List.exists (fun (r0, r1) ->
                    pairs |> List.exists (fun (c0, c1) -> abs (minor r0 r1 c0 c1) > tolerance * scale * scale))
            if full then 2 else 1

    let isAffine (kind: TransformKind) (m: double[,]) =
        match kind with
        | TransformKind.Homogeneous2D -> m[2, 0] = 0.0 && m[2, 1] = 0.0 && m[2, 2] <> 0.0
        | TransformKind.Homogeneous3D -> m[3, 0] = 0.0 && m[3, 1] = 0.0 && m[3, 2] = 0.0 && m[3, 3] <> 0.0
        | _ -> true

    let checkTolerance tolerance =
        if not (Double.IsFinite tolerance) || tolerance < 1e-16 || tolerance > 0.1 then
            Limits.fail "Relative tolerance must be from 1e-16 to 0.1."

    let checkFinite (m: double[,]) =
        m |> Array2D.iter (fun v -> if not (Double.IsFinite v) then Limits.fail "Transformation entries must be finite.")

    /// The dimension of the space a transform acts on: 2 or 3.
    let dimension (matrix: TransformMatrix) =
        ArgumentNullException.ThrowIfNull matrix
        match matrix.Kind with
        | TransformKind.Linear2D | TransformKind.Homogeneous2D -> 2
        | TransformKind.Linear3D | TransformKind.Homogeneous3D -> 3
        | _ -> Limits.fail "Unknown transformation kind."

    /// Checks that points fit the transform: n × 2 (x, y) in 2D, n × 3 (x, y, z) in 3D. Returns the dimension.
    let requireDimension (matrix: TransformMatrix) (points: double[,]) =
        let n = dimension matrix
        ArgumentNullException.ThrowIfNull points
        if points.GetLength 1 <> n then
            Limits.fail (if n = 2 then "Points must be an n × 2 array of (x, y)." else "Points must be an n × 3 array of (x, y, z).")
        n

    let checkArguments (values: double list) =
        if values |> List.exists (fun v -> not (Double.IsFinite v)) then Limits.fail "Transformation entries must be finite."

    /// A direction vector scaled to unit length (scaled first, so very small or large vectors do not under- or overflow).
    let unit (x: double) (y: double) (z: double) message =
        checkArguments [ x; y; z ]
        let largest = max (abs x) (max (abs y) (abs z))
        if largest = 0.0 then Limits.fail message
        let x, y, z = x / largest, y / largest, z / largest
        let length = sqrt (x * x + y * y + z * z)
        x / length, y / length, z / length

/// Builds, analyses and applies 2D and 3D transformation matrices (linear, or homogeneous affine and projective).
[<AbstractClass; Sealed>]
type MatrixTransform private () =
    /// Default relative tolerance for singularity and w ≈ 0 tests.
    static member DefaultTolerance = 1e-12

    /// Wraps a numeric matrix as a 2D transform: 2 × 2 → Linear2D, 3 × 3 → Homogeneous2D.
    static member From2D(values: double[,]) =
        ArgumentNullException.ThrowIfNull values
        let rows, columns = values.GetLength 0, values.GetLength 1
        if rows <> columns || (rows <> 2 && rows <> 3) then
            Limits.fail "A 2D transformation must be 2 × 2 (linear) or 3 × 3 (homogeneous)."
        TransformMath.checkFinite values
        let kind = if rows = 2 then TransformKind.Linear2D else TransformKind.Homogeneous2D
        let copy = Array2D.copy values
        if kind = TransformKind.Homogeneous2D && copy[2, 0] = 0.0 && copy[2, 1] = 0.0 && copy[2, 2] = 0.0 then
            Limits.fail "The last row of a homogeneous transformation cannot be all zero."
        TransformMatrix(kind, copy)

    /// Parses text cells (plain numbers or floating-point expressions such as "cos(pi/6)") into a 2D transform.
    /// A bad cell raises an ArgumentException carrying an ExpressionException; plain-number errors keep their v0.2.0 text.
    static member Parse2D(cells: string array array) =
        let rows = Expression.readFloat SizeLimits.Default null System.Threading.CancellationToken.None cells
        MatrixTransform.From2D rows

    static member Identity2D(homogeneous: bool) =
        TransformMatrix((if homogeneous then TransformKind.Homogeneous2D else TransformKind.Linear2D),
                        TransformMath.identity (if homogeneous then 3 else 2))

    /// Counter-clockwise rotation by angle (radians) about the origin.
    static member Rotation2D(angle: double, homogeneous: bool) =
        if not (Double.IsFinite angle) then Limits.fail "Transformation entries must be finite."
        let c, s = Math.Cos angle, Math.Sin angle
        MatrixTransform.From2D(TransformMath.embed homogeneous (array2D [ [ c; -s ]; [ s; c ] ]))

    static member Scale2D(sx: double, sy: double, homogeneous: bool) =
        MatrixTransform.From2D(TransformMath.embed homogeneous (array2D [ [ sx; 0.0 ]; [ 0.0; sy ] ]))

    /// Shear: x' = x + kx·y, y' = ky·x + y.
    static member Shear2D(kx: double, ky: double, homogeneous: bool) =
        MatrixTransform.From2D(TransformMath.embed homogeneous (array2D [ [ 1.0; kx ]; [ ky; 1.0 ] ]))

    /// Reflection across the line through the origin at lineAngle (radians) from the x-axis.
    static member Reflection2D(lineAngle: double, homogeneous: bool) =
        if not (Double.IsFinite lineAngle) then Limits.fail "Transformation entries must be finite."
        let c, s = Math.Cos(2.0 * lineAngle), Math.Sin(2.0 * lineAngle)
        MatrixTransform.From2D(TransformMath.embed homogeneous (array2D [ [ c; s ]; [ s; -c ] ]))

    /// Translation by (tx, ty); always homogeneous because a translation is not linear.
    static member Translation2D(tx: double, ty: double) =
        MatrixTransform.From2D(array2D [ [ 1.0; 0.0; tx ]; [ 0.0; 1.0; ty ]; [ 0.0; 0.0; 1.0 ] ])

    /// Wraps a numeric matrix as a 3D transform: 3 × 3 → Linear3D, 4 × 4 → Homogeneous3D.
    static member From3D(values: double[,]) =
        ArgumentNullException.ThrowIfNull values
        let rows, columns = values.GetLength 0, values.GetLength 1
        if rows <> columns || (rows <> 3 && rows <> 4) then
            Limits.fail "A 3D transformation must be 3 × 3 (linear) or 4 × 4 (homogeneous)."
        TransformMath.checkFinite values
        let kind = if rows = 3 then TransformKind.Linear3D else TransformKind.Homogeneous3D
        let copy = Array2D.copy values
        if kind = TransformKind.Homogeneous3D && copy[3, 0] = 0.0 && copy[3, 1] = 0.0 && copy[3, 2] = 0.0 && copy[3, 3] = 0.0 then
            Limits.fail "The last row of a homogeneous transformation cannot be all zero."
        TransformMatrix(kind, copy)

    /// Parses text cells (plain numbers or floating-point expressions such as "cos(pi/4)") into a 3D transform.
    /// A bad cell raises an ArgumentException carrying an ExpressionException, as Parse2D does.
    static member Parse3D(cells: string array array) =
        let rows = Expression.readFloat SizeLimits.Default null System.Threading.CancellationToken.None cells
        MatrixTransform.From3D rows

    static member Identity3D(homogeneous: bool) =
        TransformMatrix((if homogeneous then TransformKind.Homogeneous3D else TransformKind.Linear3D),
                        TransformMath.identity (if homogeneous then 4 else 3))

    /// Rotation by angle (radians) about a coordinate axis, counter-clockwise looking from the positive axis
    /// towards the origin (right-hand rule).
    static member Rotation3D(axis: Axis3D, angle: double, homogeneous: bool) =
        TransformMath.checkArguments [ angle ]
        let c, s = Math.Cos angle, Math.Sin angle
        let linear =
            match axis with
            | Axis3D.X -> array2D [ [ 1.0; 0.0; 0.0 ]; [ 0.0; c; -s ]; [ 0.0; s; c ] ]
            | Axis3D.Y -> array2D [ [ c; 0.0; s ]; [ 0.0; 1.0; 0.0 ]; [ -s; 0.0; c ] ]
            | Axis3D.Z -> array2D [ [ c; -s; 0.0 ]; [ s; c; 0.0 ]; [ 0.0; 0.0; 1.0 ] ]
            | _ -> Limits.fail "The rotation axis must be X, Y or Z."
        MatrixTransform.From3D(TransformMath.embed3D homogeneous linear)

    /// Rotation by angle (radians) about the axis (ax, ay, az) through the origin, by Rodrigues' formula
    /// R = cos θ·I + sin θ·[k]× + (1 − cos θ)·kkᵀ with k the unit axis.
    static member RotationAbout3D(ax: double, ay: double, az: double, angle: double, homogeneous: bool) =
        TransformMath.checkArguments [ angle ]
        let x, y, z = TransformMath.unit ax ay az "The rotation axis cannot be the zero vector."
        let c, s = Math.Cos angle, Math.Sin angle
        let t = 1.0 - c
        let linear =
            array2D [ [ c + t * x * x; t * x * y - s * z; t * x * z + s * y ]
                      [ t * y * x + s * z; c + t * y * y; t * y * z - s * x ]
                      [ t * z * x - s * y; t * z * y + s * x; c + t * z * z ] ]
        MatrixTransform.From3D(TransformMath.embed3D homogeneous linear)

    static member Scale3D(sx: double, sy: double, sz: double, homogeneous: bool) =
        MatrixTransform.From3D(TransformMath.embed3D homogeneous (array2D [ [ sx; 0.0; 0.0 ]; [ 0.0; sy; 0.0 ]; [ 0.0; 0.0; sz ] ]))

    /// Shear: x' = x + xy·y + xz·z, y' = yx·x + y + yz·z, z' = zx·x + zy·y + z.
    static member Shear3D(xy: double, xz: double, yx: double, yz: double, zx: double, zy: double, homogeneous: bool) =
        MatrixTransform.From3D(TransformMath.embed3D homogeneous (array2D [ [ 1.0; xy; xz ]; [ yx; 1.0; yz ]; [ zx; zy; 1.0 ] ]))

    /// Reflection across the plane through the origin with normal (nx, ny, nz): I − 2nnᵀ/|n|².
    static member Reflection3D(nx: double, ny: double, nz: double, homogeneous: bool) =
        let x, y, z = TransformMath.unit nx ny nz "The reflection normal cannot be the zero vector."
        let n = [| x; y; z |]
        let linear = Array2D.init 3 3 (fun r c -> (if r = c then 1.0 else 0.0) - 2.0 * n[r] * n[c])
        MatrixTransform.From3D(TransformMath.embed3D homogeneous linear)

    /// Translation by (tx, ty, tz); always 4 × 4 because a translation is not linear.
    static member Translation3D(tx: double, ty: double, tz: double) =
        MatrixTransform.From3D(array2D [ [ 1.0; 0.0; 0.0; tx ]; [ 0.0; 1.0; 0.0; ty ]; [ 0.0; 0.0; 1.0; tz ]; [ 0.0; 0.0; 0.0; 1.0 ] ])

    /// A perspective map with last row (0, 0, 1/d, 1): w = 1 + z/d, so the plane z = −d goes to infinity and
    /// points beyond it get w &lt; 0. A projective map, to show what happens where w changes sign.
    static member Perspective3D(d: double) =
        TransformMath.checkArguments [ d ]
        if d = 0.0 then Limits.fail "The perspective distance d cannot be zero."
        MatrixTransform.From3D(array2D [ [ 1.0; 0.0; 0.0; 0.0 ]; [ 0.0; 1.0; 0.0; 0.0 ]; [ 0.0; 0.0; 1.0; 0.0 ]; [ 0.0; 0.0; 1.0 / d; 1.0 ] ])

    static member Determinant(matrix: TransformMatrix) =
        TransformMath.dimension matrix |> ignore
        TransformMath.determinant matrix.Values

    static member Analyze(matrix: TransformMatrix, tolerance: double) =
        if TransformMath.dimension matrix = 3 then MatrixTransform.Analyze3D(matrix, tolerance)
        else
        TransformMath.checkTolerance tolerance
        let m = matrix.Values
        let det = TransformMath.determinant m
        let affine = TransformMath.isAffine matrix.Kind m
        // Affine maps are judged on their 2 × 2 linear part so that a large translation
        // does not make a well-conditioned map look singular.
        let tested =
            if matrix.Kind = TransformKind.Linear2D || not affine then m
            else Array2D.init 2 2 (fun r c -> m[r, c] / m[2, 2])
        let testedDet = TransformMath.determinant tested
        let rank = TransformMath.rank tolerance tested
        let singular = rank < tested.GetLength 0
        // A projective map acts on lines through the origin of 3-space, so its image has one dimension less.
        let imageDimension = if tested.GetLength 0 = 3 then rank - 1 else rank
        let area =
            match matrix.Kind with
            | TransformKind.Linear2D -> Nullable det
            | _ when affine -> Nullable testedDet
            | _ -> Nullable()
        TransformAnalysis(det, area, Nullable(), affine, singular, max 0 imageDimension)

    /// The 3D branch of Analyze. Linear and affine maps are judged on their 3 × 3 linear part (divided by c for a
    /// last row (0, 0, 0, c)); a projective 4 × 4 map by SVD, its image having one dimension less than its rank.
    static member private Analyze3D(matrix: TransformMatrix, tolerance: double) =
        TransformMath.checkTolerance tolerance
        let m = matrix.Values
        let det = TransformMath.determinant m
        let affine = TransformMath.isAffine matrix.Kind m
        if matrix.Kind = TransformKind.Linear3D || affine then
            let linear =
                if matrix.Kind = TransformKind.Linear3D then m else Array2D.init 3 3 (fun r c -> m[r, c] / m[3, 3])
            let rank = TransformMath.rank tolerance linear
            TransformAnalysis(det, Nullable(), Nullable(TransformMath.determinant linear), true, rank < 3, rank)
        else
            let rank = TransformMath.svdRank tolerance m
            TransformAnalysis(det, Nullable(), Nullable(), false, rank < 4, max 0 (rank - 1))

    static member Analyze(matrix: TransformMatrix) =
        MatrixTransform.Analyze(matrix, MatrixTransform.DefaultTolerance)

    /// Applies the transform to n points given as an n × 2 array of (x, y), or n × 3 of (x, y, z) for a 3D transform.
    /// For a homogeneous matrix each point is lifted to (x, y, 1) or (x, y, z, 1) and divided by w afterwards;
    /// points with |w| ≤ tolerance · (Σ|m_wj·x_j| + |m_ww|) are reported as infinite.
    static member Apply(matrix: TransformMatrix, points: double[,], tolerance: double) =
        TransformMath.checkTolerance tolerance
        if TransformMath.requireDimension matrix points = 3 then MatrixTransform.Apply3D(matrix, points, tolerance)
        else
        let count = points.GetLength 0
        if count > TransformMath.maxPoints then Limits.fail "At most 1,000,000 points can be transformed at once."
        TransformMath.checkFinite points
        let m = matrix.Values
        let output = Array2D.zeroCreate count 2
        let finite = Array.create count true
        let weights = Array.create count 1.0
        let mutable infinite = 0
        for i in 0 .. count - 1 do
            let x, y = points[i, 0], points[i, 1]
            let px = m[0, 0] * x + m[0, 1] * y
            let py = m[1, 0] * x + m[1, 1] * y
            if matrix.Kind = TransformKind.Linear2D then
                output[i, 0] <- px
                output[i, 1] <- py
            else
                let w = m[2, 0] * x + m[2, 1] * y + m[2, 2]
                weights[i] <- w
                let wScale = abs (m[2, 0] * x) + abs (m[2, 1] * y) + abs m[2, 2]
                if abs w <= tolerance * wScale then
                    output[i, 0] <- nan
                    output[i, 1] <- nan
                    finite[i] <- false
                    infinite <- infinite + 1
                else
                    output[i, 0] <- (px + m[0, 2]) / w
                    output[i, 1] <- (py + m[1, 2]) / w
                    if not (Double.IsFinite output[i, 0] && Double.IsFinite output[i, 1]) then
                        output[i, 0] <- nan
                        output[i, 1] <- nan
                        finite[i] <- false
                        infinite <- infinite + 1
        let warnings = if infinite > 0 then [| "Some points map to infinity (w is near zero)." |] else [||]
        TransformedPoints(output, finite, weights, infinite, warnings)

    /// The 3D branch of Apply: n × 3 points.
    static member private Apply3D(matrix: TransformMatrix, points: double[,], tolerance: double) =
        let count = points.GetLength 0
        if count > TransformMath.maxPoints then Limits.fail "At most 1,000,000 points can be transformed at once."
        TransformMath.checkFinite points
        let m = matrix.Values
        let homogeneous = matrix.Kind = TransformKind.Homogeneous3D
        let output = Array2D.zeroCreate count 3
        let finite = Array.create count true
        let weights = Array.create count 1.0
        let mutable infinite = 0
        let markInfinite i =
            for c in 0 .. 2 do output[i, c] <- nan
            finite[i] <- false
            infinite <- infinite + 1
        for i in 0 .. count - 1 do
            let x, y, z = points[i, 0], points[i, 1], points[i, 2]
            let row r = m[r, 0] * x + m[r, 1] * y + m[r, 2] * z
            if not homogeneous then
                for r in 0 .. 2 do output[i, r] <- row r
            else
                let w = row 3 + m[3, 3]
                weights[i] <- w
                let wScale = abs (m[3, 0] * x) + abs (m[3, 1] * y) + abs (m[3, 2] * z) + abs m[3, 3]
                if abs w <= tolerance * wScale then markInfinite i
                else
                    for r in 0 .. 2 do output[i, r] <- (row r + m[r, 3]) / w
                    if not (Double.IsFinite output[i, 0] && Double.IsFinite output[i, 1] && Double.IsFinite output[i, 2]) then
                        markInfinite i
        let warnings = if infinite > 0 then [| "Some points map to infinity (w is near zero)." |] else [||]
        TransformedPoints(output, finite, weights, infinite, warnings)

    static member Apply(matrix: TransformMatrix, points: double[,]) =
        MatrixTransform.Apply(matrix, points, MatrixTransform.DefaultTolerance)
