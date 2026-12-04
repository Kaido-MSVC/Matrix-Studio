namespace MatrixStudio.Core

open System

/// The coordinate model of a transformation matrix.
type TransformKind =
    /// 2 × 2 linear map of the plane.
    | Linear2D = 0
    /// 3 × 3 homogeneous map of the plane (affine or projective).
    | Homogeneous2D = 1

/// An immutable, validated transformation matrix with finite entries.
type TransformMatrix internal (kind: TransformKind, values: double[,]) =
    member _.Kind = kind
    member _.Size = values.GetLength 0
    member _.Item with get (row: int, column: int) = values[row, column]
    /// A copy of the entries, indexed [row, column].
    member _.ToArray() = Array2D.copy values
    member internal _.Values = values

/// Geometric facts about a transformation that the visualizer needs.
type TransformAnalysis internal (determinant: double, areaScale: Nullable<double>, isAffine: bool, isSingular: bool, imageDimension: int) =
    /// Determinant of the full matrix.
    member _.Determinant = determinant
    /// Dimension of the image of the plane: 2 (plane), 1 (collapses onto a line) or 0 (collapses to a point).
    member _.ImageDimension = imageDimension
    /// Signed area scale factor; null for a projective map, whose scale varies with position.
    member _.AreaScale = areaScale
    member _.IsAffine = isAffine
    member _.IsSingular = isSingular
    /// True when the map reverses orientation (a reflection); false for singular or projective maps.
    member _.ReversesOrientation = areaScale.HasValue && not isSingular && areaScale.Value < 0.0

/// Points after a transformation. Points whose homogeneous w is near zero map to infinity:
/// their coordinates are NaN and their entry in Finite is false.
type TransformedPoints internal (points: double[,], finite: bool[], weights: double[], infiniteCount: int, warnings: string array) =
    /// Transformed coordinates, n × 2 (x, y).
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

    let determinant (m: double[,]) =
        match m.GetLength 0 with
        | 2 -> m[0, 0] * m[1, 1] - m[0, 1] * m[1, 0]
        | 3 ->
            m[0, 0] * (m[1, 1] * m[2, 2] - m[1, 2] * m[2, 1])
            - m[0, 1] * (m[1, 0] * m[2, 2] - m[1, 2] * m[2, 0])
            + m[0, 2] * (m[1, 0] * m[2, 1] - m[1, 1] * m[2, 0])
        | _ -> Limits.fail "Determinant is implemented for 2 × 2 and 3 × 3 matrices."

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
        | _ -> true

    let checkTolerance tolerance =
        if not (Double.IsFinite tolerance) || tolerance < 1e-16 || tolerance > 0.1 then
            Limits.fail "Relative tolerance must be from 1e-16 to 0.1."

    let checkFinite (m: double[,]) =
        m |> Array2D.iter (fun v -> if not (Double.IsFinite v) then Limits.fail "Transformation entries must be finite.")

    let require2D (matrix: TransformMatrix) =
        ArgumentNullException.ThrowIfNull matrix
        if matrix.Kind <> TransformKind.Linear2D && matrix.Kind <> TransformKind.Homogeneous2D then
            Limits.fail "A 2D transformation (2 × 2 or 3 × 3 homogeneous) is required."

/// Builds, analyses and applies 2D transformation matrices. 3D support is planned for v0.3.0.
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
        let rows = Expression.readFloat null System.Threading.CancellationToken.None cells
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

    static member Determinant(matrix: TransformMatrix) =
        TransformMath.require2D matrix
        TransformMath.determinant matrix.Values

    static member Analyze(matrix: TransformMatrix, tolerance: double) =
        TransformMath.require2D matrix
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
        TransformAnalysis(det, area, affine, singular, max 0 imageDimension)

    static member Analyze(matrix: TransformMatrix) =
        MatrixTransform.Analyze(matrix, MatrixTransform.DefaultTolerance)

    /// Applies the transform to n points given as an n × 2 array of (x, y).
    /// For a homogeneous matrix each point is lifted to (x, y, 1) and divided by w afterwards;
    /// points with |w| ≤ tolerance · (|m20·x| + |m21·y| + |m22|) are reported as infinite.
    static member Apply(matrix: TransformMatrix, points: double[,], tolerance: double) =
        TransformMath.require2D matrix
        TransformMath.checkTolerance tolerance
        ArgumentNullException.ThrowIfNull points
        let count = points.GetLength 0
        if points.GetLength 1 <> 2 then Limits.fail "Points must be an n × 2 array of (x, y)."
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

    static member Apply(matrix: TransformMatrix, points: double[,]) =
        MatrixTransform.Apply(matrix, points, MatrixTransform.DefaultTolerance)
