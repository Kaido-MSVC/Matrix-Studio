/// How long a floating-point calculation takes and how much memory it needs, known from the sizes alone. Used before
/// anything large is loaded or allocated.
module MatrixStudio.Cli.Estimate

open System
open System.Globalization
open MatrixStudio.Core

/// Seconds, and the peak memory of the process in bytes.
[<Struct>]
type Cost = { Seconds: float; Bytes: float }

/// The measured calculations (tests/Measure-Limits.ps1 and the v0.7.0 feasibility report, section 2.6.1). Order and
/// seconds of an n × n matrix, without reading and writing it, and how many n × n arrays of doubles the peak memory
/// of the process amounts to beyond the cells as text.
type private Measured = { Points: (float * float) list; Arrays: float }

/// The tables up to 6,000 for the determinant, LU and the inverse are the report's. The other operations were
/// measured at 1,000 and 2,000; beyond that they are taken to grow like LU (2,000 → 4,000 → 6,000).
let private luTable = [ 2000.0, 17.6; 4000.0, 180.0; 6000.0, 774.0 ]
let private likeLu at1000 at2000 =
    let start = snd luTable[0]
    (1000.0, at1000) :: (luTable |> List.map (fun (n, seconds) -> n, at2000 * seconds / start))

let private determinant = { Points = [ 2000.0, 8.0; 4000.0, 110.0; 6000.0, 491.0 ]; Arrays = 3.0 }
let private lu = { Points = luTable; Arrays = 9.0 }
let private inverse = { Points = [ 2000.0, 35.7; 4000.0, 298.0; 6000.0, 1159.0 ]; Arrays = 11.0 }
let private product = { Points = likeLu 0.5 3.2; Arrays = 2.0 }
let private singularValues = { Points = likeLu 2.1 15.5; Arrays = 4.0 }
let private fullSvd = { Points = likeLu 13.0 92.0; Arrays = 9.0 }
let private qr = { Points = likeLu 2.0 8.5; Arrays = 4.0 }
let private eigen = { Points = likeLu 13.4 110.0; Arrays = 9.0 }
/// Evd of a symmetric matrix and the residual (quadratic-form, v0.7.0 stage 2).
let private symmetricEigen = { Points = likeLu 4.2 30.2; Arrays = 8.0 }
/// matrix-exp of a matrix with a small 1-norm (v0.7.0 stage 5). Every doubling of the norm beyond 5.4 adds a product, which
/// the sizes alone do not tell.
let private exponential = { Points = likeLu 4.9 24.9; Arrays = 26.0 }
let private elimination ={ Points = likeLu 7.5 59.0; Arrays = 2.0 }

/// Piecewise n³: between two measured orders the factor t/n³ is interpolated, because the time grows faster than n³.
let private secondsAt (table: Measured) n =
    let factor (order: float, seconds: float) = seconds / (order * order * order)
    let rec find points =
        match points with
        | [] -> 0.0
        | [ last ] -> factor last
        | first :: _ when n <= fst first -> factor first
        | low :: (high :: _ as rest) ->
            if n > fst high then find rest
            else
                let share = (n - fst low) / (fst high - fst low)
                factor low + share * (factor high - factor low)
    find table.Points * n * n * n

/// The string pipeline: about 300 bytes a cell for one matrix read and one written (100 in, 200 out; a zero costs
/// next to nothing), and the time to parse or write a cell (trace and transpose at 2,000).
let private bytesPerInputCell, bytesPerOutputCell = 100.0, 200.0
let private secondsPerInputCell, secondsPerOutputCell = 1.1e-6, 0.9e-6
/// The process itself, before any matrix.
let private processBytes = 60.0 * 1024.0 * 1024.0

let private generators = set [ "zeros"; "ones"; "identity"; "diagonal"; "random"; "symmetric"; "upper"; "lower"; "hilbert" ]

/// The message with which the floating-point calculation refuses these sizes whatever the numbers are, or null: the
/// same checks, in the same order and with the same texts, as in Core. Sizes are given as for cost.
let sizeProblem (operation: string) (rows: int, columns: int) (a: struct (int * int)) (b: struct (int * int)) (limits: SizeLimits) : string =
    let struct (ar, ac) = a
    let struct (br, bc) = b
    let m, n, p, q = int64 ar, int64 ac, int64 br, int64 bc
    let isVector r c = r = 1L || c = 1L
    let aLength, bLength = m * n, p * q
    // Each check: whether it fails, and the message.
    let square = m <> n, "A square matrix is required."
    let same = (m <> p || n <> q), "Matrix dimensions must match."
    let bounds r c =
        let axis = int64 limits.FloatAxis
        (r > axis || c > axis || r * c > int64 limits.FloatCells), $"Dimensions exceed bounds ({axis} per axis, {limits.FloatCells} cells)."
    let wide =
        let axis = int64 limits.SubspaceAxis
        (m > axis || n > axis), $"Dimensions exceed bounds ({axis} per axis, {axis * axis} cells)."
    let at64 = n > 64L, "Dimensions exceed bounds (64 per axis, 4096 cells)."
    let sameRows = m <> p, "A and B must have the same number of rows."
    let oneColumn = q <> 1L, "The right-hand side must be a single column."
    let dependent = n > m, "The vectors must be linearly independent."
    let vectorA, vectorB = (not (isVector m n), "Expected a row or column vector."), (not (isVector p q), "Expected a row or column vector.")
    let sameLength = aLength <> bLength, "Vector lengths must match."
    let checks =
        match operation with
        | "identity" | "symmetric" -> [ bounds (int64 rows) (int64 columns); rows <> columns, snd square ]
        | "diagonal" ->
            [ bounds (int64 rows) (int64 columns); vectorA
              aLength <> int64 (min rows columns), "The input vector must match the diagonal length." ]
        | _ when generators.Contains operation -> [ bounds (int64 rows) (int64 columns) ]
        | "add" | "subtract" | "hadamard" -> [ same ]
        | "multiply" -> [ n <> p, "A columns must equal B rows."; bounds m q ]
        | "kronecker" -> [ bounds (m * p) (n * q) ]
        | "power" | "inverse" | "trace" | "determinant" | "lu" | "cholesky" | "eigen" | "orth-diag" | "quadratic-form" | "matrix-exp" -> [ square ]
        | "char-poly" -> [ square; n > 64L, "The characteristic polynomial supports at most 64 × 64 matrices." ]
        | "minor" | "cofactor-matrix" | "adjugate" | "cofactor-expansion" -> [ square; at64 ]
        | "cramer" -> [ square; at64; oneColumn; sameRows ]
        | "svd" | "pinv" | "projection-matrix" -> [ bounds m m; bounds n n ]
        | "solve" | "least-squares" -> [ sameRows; bounds m m; bounds n n; bounds n q ]
        | "qr" | "orthogonalize" -> [ bounds m m ]
        | "subspaces" -> [ wide ]
        | "extend-basis" -> [ wide; dependent ]
        | "span" -> [ oneColumn; sameRows ]
        | "coordinates" -> [ oneColumn; sameRows; dependent ]
        | "change-of-basis" -> [ (m <> n || p <> m || q <> m), "Both bases must be n × n and invertible." ]
        | "outer" -> [ vectorA; vectorB; bounds aLength bLength ]
        | "cross" -> [ vectorA; vectorB; (aLength <> 3L || bLength <> 3L), "Cross product requires two three-dimensional vectors." ]
        | "vector-add" | "vector-subtract" | "dot" | "angle" | "project" -> [ vectorA; vectorB; sameLength ]
        | "vector-scale" | "length" | "normalize" -> [ vectorA ]
        | _ -> []
    match checks |> List.tryFind fst with
    | Some (_, message) -> message
    | None -> null

/// Whether v0.6.0 took these sizes: the inputs, and every size it checked during the calculation (results, square
/// orthogonal factors, the 1,000 of subspaces), are within SizeLimits.Default. Such a calculation never asks.
let isWithinDefaults (operation: string) (rows: int, columns: int) (a: struct (int * int)) (b: struct (int * int)) =
    let limits = SizeLimits.Default
    let fits (struct (r, c)) = r <= limits.FloatAxis && c <= limits.FloatAxis && int64 r * int64 c <= int64 limits.FloatCells
    fits a && fits b && isNull (sizeProblem operation (rows, columns) a b limits)

/// The cost of an operation in floating point; a and b are the rows and columns of the inputs, (0, 0) without one,
/// and rows and columns the size asked of a generator. Only for sizes without a sizeProblem.
let cost (operation: string) (exponent: int) (rows: int, columns: int) (a: struct (int * int)) (b: struct (int * int)) =
    let struct (ar, ac) = a
    let struct (br, bc) = b
    let m, n, p, q = float ar, float ac, float br, float bc
    let longer, shorter = max m n, min m n
    let cube x y z = Math.Cbrt(x * y * z)
    let thin = cube m n shorter          // elimination, singular values
    let full = cube longer longer shorter  // with square orthogonal factors
    /// The cells of all outputs, and the calculations with the order each is like.
    let outputs, work =
        match operation with
        | _ when generators.Contains operation -> float rows * float columns, []
        | "multiply" -> m * q, [ product, cube m n q ]
        | "kronecker" -> m * p * n * q, []
        | "outer" -> m * n * p * q, []
        | "determinant" -> 1.0, [ determinant, n ]
        | "lu" -> 3.0 * n * n, [ lu, n ]
        | "cholesky" -> n * n, [ lu, n ]
        | "inverse" -> n * n, [ inverse, n ]
        | "power" ->
            let bits = Math.Log2(max 1.0 (abs (float exponent))) |> floor
            n * n, (if exponent < 0 then [ inverse, n ] else []) @ List.replicate (2 * int bits + 1) (product, n)
        | "rank" | "condition" | "norm-2" -> 1.0, [ singularValues, thin ]
        | "trace" | "norm" | "norm-1" | "norm-inf" -> 1.0, []
        | "svd" -> m * m + m * n + n * n, [ fullSvd, full ]
        | "pinv" -> m * n, [ fullSvd, full ]
        | "projection-matrix" -> m * m, [ fullSvd, full ]
        | "solve" | "least-squares" -> n * q, [ fullSvd, full ]
        | "qr" -> m * m + m * n, [ qr, cube m m n ]
        | "orthogonalize" -> m * shorter, [ qr, cube m m n ]
        | "eigen" -> n * n, [ eigen, n ]
        | "matrix-exp" -> n * n, [ exponential, n ]
        | "quadratic-form" -> n, [ symmetricEigen, n ]
        | "orth-diag" -> 2.0 * n * n, [ symmetricEigen, n ]
        | "ref" | "rref" | "gaussian" | "gauss-jordan" -> m * n, [ elimination, thin ]
        | "null-space" | "independence" | "span" | "basis" | "coordinates" -> m * n, [ elimination, thin; singularValues, thin ]
        | "change-of-basis" -> n * n, [ elimination, n; elimination, n; elimination, n; singularValues, n; singularValues, n ]
        // RREF of A and of its transpose, or of [A | I].
        | "subspaces" | "extend-basis" ->
            m * m + m * n + n * n, [ elimination, longer; elimination, longer; singularValues, thin ]
        | _ -> m * n, []
    // The cells of the outputs that are not zeros by construction (the triangles of P, L and U, Σ, R).
    let stored =
        match operation with
        | "lu" -> 1.5 * n * n
        | "svd" -> m * m + n * n
        | "qr" -> m * m + m * n / 2.0
        | _ -> outputs
    let inputs = m * n + p * q
    let seconds = work |> List.sumBy (fun (table, order) -> secondsAt table order)
    let arrays = if work.IsEmpty then 8.0 * (inputs + outputs) else work |> List.map (fun (table, order) -> table.Arrays * 8.0 * order * order) |> List.max
    { Seconds = seconds + secondsPerInputCell * inputs + secondsPerOutputCell * outputs
      Bytes = processBytes + bytesPerInputCell * inputs + bytesPerOutputCell * stored + arrays }

/// Beyond this time, or half of the available memory, the CLI asks first.
let askSeconds = 60.0
/// Estimates below this never ask for memory, so small calculations do not even look at what is available.
let private smallBytes = 256.0 * 1024.0 * 1024.0

/// The physical memory this process can still get, including what it already has. A collection refreshes the numbers.
let availableBytes () =
    GC.Collect 0
    let info = GC.GetGCMemoryInfo()
    max 0.0 (float info.TotalAvailableMemoryBytes - float info.MemoryLoadBytes) + float Environment.WorkingSet

/// Whether to ask; available is called only when the estimate is large enough to matter.
let needsConsent (cost: Cost) (available: unit -> float) =
    cost.Seconds > askSeconds || (cost.Bytes > smallBytes && cost.Bytes > available () / 2.0)

let private duration seconds =
    let number (format: string) (value: float) = value.ToString(format, CultureInfo.InvariantCulture)
    if seconds < 1.0 then "under 1 s"
    elif seconds < 90.0 then number "0 s" seconds
    elif seconds < 5400.0 then number "0 min" (seconds / 60.0)
    else number "0.0 h" (seconds / 3600.0)

/// "Estimated: 4 min, 4.1 GiB peak (available 9.8 GiB)."
let describe (cost: Cost) (available: float) =
    let gib (bytes: float) = (bytes / 1073741824.0).ToString("0.0", CultureInfo.InvariantCulture)
    $"Estimated: {duration cost.Seconds}, {gib cost.Bytes} GiB peak (available {gib available} GiB)."
