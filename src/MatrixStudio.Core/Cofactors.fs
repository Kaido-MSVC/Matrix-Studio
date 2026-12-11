namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra
open MathNet.Numerics.LinearAlgebra.Double

/// Minors, cofactors, the adjugate, cofactor expansion and Cramer's rule (v0.5.0). Exact mode uses Bareiss
/// (textbook elimination past 16,384 bits); the adjugate of an invertible matrix comes from the same work as the
/// inverse, a matrix of rank n − 1 from adj(A) = α·x·yᵀ, and rank ≤ n − 2 gives zero (decision D1). Floating point
/// takes each determinant from Math.NET's LU, up to 64 × 64, and warns when the SVD finds the matrix ill-conditioned.
module internal Cofactors =
    let operations = [| "minor"; "cofactor-matrix"; "adjugate"; "cofactor-expansion"; "cramer" |]

    let private singularCramer () =
        Limits.fail "det(A) = 0: Cramer's rule does not apply. Use Solve AX = B to classify the system."

    let private atLeastTwo n = if n < 2 then Limits.fail "A matrix of at least 2 × 2 is required."

    let private within n (row: int) (column: int) =
        if row < 1 || row > n || column < 1 || column > n then Limits.fail "The row and column must be within the matrix."

    let private singleColumn (b: 'T[,]) =
        if b.GetLength 1 <> 1 then Limits.fail "The right-hand side must be a single column."

    /// x without row `row` and column `column` (0-based).
    let submatrix (x: 'T[,]) row column =
        let n = x.GetLength 0
        Array2D.init (n - 1) (n - 1) (fun r c -> x[(if r < row then r else r + 1), (if c < column then c else c + 1)])

    let private sign row column = if (row + column) % 2 = 0 then 1 else -1

    // ---- Exact ------------------------------------------------------------------------------------------------

    let private field = Elimination.rationalField

    let private same (a: Rational) (b: Rational) = a.Numerator = b.Numerator && a.Denominator = b.Denominator

    let private negate (value: Rational) = Rational.Subtract(Rational.Zero, value)

    let private signed s (value: Rational) = if s > 0 then value else negate value

    /// det(x) as the exact determinant computes it: Bareiss, or the textbook elimination (with its steps when shown,
    /// or when Bareiss exceeds 16,384 bits). The determinant of a 0 × 0 matrix is 1.
    let determinant (trace: Trace<Rational>) showSteps (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        if n = 0 then Rational.One
        else
            match Elimination.fast trace showSteps token false n x with
            | Some state -> Elimination.fractionFreeDeterminant state n
            | None ->
                let m, pivots, swaps = Elimination.reduce field trace false 0.0 n x
                if pivots.Length <> n then Rational.Zero
                else
                    let start = if swaps % 2 = 0 then Rational.One else negate Rational.One
                    Seq.fold (fun product i -> Rational.Multiply(product, m[i,i])) start (seq { 0 .. n - 1 })

    /// The cofactor matrix by its definition, C[i,j] = (−1)^(i+j)·det(M[i,j]), one determinant per entry (n²
    /// Bareiss eliminations of order n − 1). Used to cross-check the adjugate and, from stage 4, for its steps.
    let cofactorsByDefinition (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        Limits.square n (x.GetLength 1)
        let silent = Trace(field, false, token)
        if n = 1 then Array2D.create 1 1 Rational.One
        else
            Array2D.init n n (fun i j ->
                token.ThrowIfCancellationRequested()
                signed (sign i j) (determinant silent false token (submatrix x i j)))

    let private transpose (x: 'T[,]) = Array2D.init (x.GetLength 1) (x.GetLength 0) (fun r c -> x[c,r])

    /// adj(A) of a singular A: α·x·yᵀ when the rank is n − 1 (Ax = 0, yᵀA = 0, α from one non-zero cofactor
    /// C[i,j] = α·x_j·y_i), zero when the rank is at most n − 2.
    let private singularAdjugate (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let silent = Trace(field, false, token)
        let nullVector (m: Rational[,]) =
            let reduced, pivots, _ = Elimination.eliminate field silent false token true n m
            pivots.Length, snd (Elimination.solutions field reduced pivots n 0)
        let rank, right = nullVector x
        if rank < n - 1 then Array2D.create n n Rational.Zero
        else
            let rankT, left = nullVector (transpose x)
            if rank <> n - 1 || rankT <> n - 1 then raise (InvalidOperationException("Internal check failed: rank n − 1."))
            let j = Seq.find (fun k -> not right[k,0].IsZero) (seq { 0 .. n - 1 })
            let i = Seq.find (fun k -> not left[k,0].IsZero) (seq { 0 .. n - 1 })
            let cofactor = signed (sign i j) (determinant silent false token (submatrix x i j))
            if cofactor.IsZero then raise (InvalidOperationException("Internal check failed: a non-zero cofactor."))
            let alpha = Rational.Divide(cofactor, Rational.Multiply(right[j,0], left[i,0]))
            Array2D.init n n (fun r c -> Rational.Multiply(alpha, Rational.Multiply(right[r,0], left[c,0])))

    /// adj(A) of a square exact matrix (decision D1).
    let adjugate (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        Limits.square n (x.GetLength 1)
        if n = 1 then Array2D.create 1 1 Rational.One
        else
            let augmented = Elimination.augment x (Elimination.identity field n)
            match Elimination.fractionFreeAdjugate token augmented with
            | Some (Some adj) -> adj
            | Some None -> singularAdjugate token x
            | None ->
                // Past 16,384 bits: the textbook inverse times det(A), or the singular formula.
                let silent = Trace(field, false, token)
                let reduced, pivots, _ = Elimination.reduce field silent true 0.0 n augmented
                if pivots.Length <> n then singularAdjugate token x
                else
                    let d = determinant silent false token x
                    Elimination.slice n n n reduced |> Array2D.map (fun v -> Rational.Multiply(d, v))

    /// The (row, column) of term t of an expansion along row `index` or, alongColumn, column `index` (0-based).
    let private expansionEntry alongColumn index t = if alongColumn then t, index else index, t

    /// The terms a[i,j]·C[i,j] of a cofactor expansion, each minor by its own Bareiss determinant, checking
    /// cancellation between terms. Kept for the steps (stage 4) and for tests; the operation uses the adjugate.
    let expansionTermsByMinors (token: CancellationToken) (x: Rational[,]) alongColumn index =
        let silent = Trace(field, false, token)
        Array.init (x.GetLength 0) (fun t ->
            token.ThrowIfCancellationRequested()
            let r, c = expansionEntry alongColumn index t
            if x[r,c].IsZero then Rational.Zero
            else Rational.Multiply(x[r,c], signed (sign r c) (determinant silent false token (submatrix x r c))))

    /// The same terms from the adjugate, C[i,j] = adj[j,i]: one O(n³) computation instead of n minors, for any
    /// rank (the adjugate covers the invertible, rank n − 1 and rank ≤ n − 2 cases).
    let expansionTermsByAdjugate (token: CancellationToken) (x: Rational[,]) alongColumn index =
        let adj = adjugate token x
        Array.init (x.GetLength 0) (fun t ->
            let r, c = expansionEntry alongColumn index t
            if x[r,c].IsZero then Rational.Zero else Rational.Multiply(x[r,c], adj[c,r]))

    let private exact (request: CalculationRequest) (token: CancellationToken) =
        let trace = Trace(field, request.ShowSteps, token)
        let silent = Trace(field, false, token)
        let output name = Limits.output name field.Format field.Pretty
        let scalar name value = output name (array2D [[value]])
        let result outputs = CalculationResult(outputs, trace.Steps, "", Nullable(), trace.Warnings)
        let a = lazy (Expression.readExact "A" token request.A)
        let squareA () =
            let x = a.Value
            Limits.square (x.GetLength 0) (x.GetLength 1)
            x
        match request.Operation with
        | "minor" ->
            let x = squareA ()
            let n = x.GetLength 0
            atLeastTwo n
            within n request.MinorRow request.MinorColumn
            let i, j = request.MinorRow, request.MinorColumn
            trace.Record("A", x)
            // The steps of det(M[i,j]) start from the submatrix ("Start").
            let minor = determinant trace request.ShowSteps token (submatrix x (i - 1) (j - 1))
            result [| scalar $"M[{i},{j}]" minor; scalar $"C[{i},{j}]" (signed (sign i j) minor) |]
        | "cofactor-matrix" -> result [| output "cofactors" (transpose (adjugate token (squareA ()))) |]
        | "adjugate" -> result [| output "adj(A)" (adjugate token (squareA ())) |]
        | "cofactor-expansion" ->
            let x = squareA ()
            let n = x.GetLength 0
            atLeastTwo n
            let k = request.ExpansionIndex
            within n k k
            let terms = expansionTermsByAdjugate token x request.ExpandAlongColumn (k - 1)
            let total = Array.fold (fun sum term -> Rational.Add(sum, term)) Rational.Zero terms
            if not (same total (determinant silent false token x)) then
                raise (InvalidOperationException("Internal check failed: the cofactor expansion equals det(A)."))
            result [| scalar "det(A)" total; output "terms" (Array2D.init n 1 (fun r _ -> terms[r])) |]
        | "cramer" ->
            let x = squareA ()
            let b = Expression.readExact "B" token request.B
            singleColumn b
            let n = x.GetLength 0
            let augmented = Elimination.augment x b
            // One elimination (decision D13): det(A) from its pivots, x from its RREF, det(A_i) = det(A)·x_i.
            let det, solution =
                match Elimination.fast silent false token true n augmented with
                | Some state ->
                    let det = Elimination.fractionFreeDeterminant state n
                    if det.IsZero then singularCramer ()
                    det, Elimination.fractionFreeMatrix state
                | None ->
                    let det = determinant silent false token x
                    if det.IsZero then singularCramer ()
                    let reduced, _, _ = Elimination.reduce field silent true 0.0 n augmented
                    det, reduced
            let xs = Array2D.init n 1 (fun r _ -> solution[r,n])
            result [| scalar "det(A)" det
                      output "det(A_i)" (Array2D.map (fun v -> Rational.Multiply(det, v)) xs)
                      output "solution" xs |]
        | _ -> Limits.fail "Unknown operation."

    // ---- Floating point -----------------------------------------------------------------------------------------

    let private floating (request: CalculationRequest) (token: CancellationToken) =
        let format v =
            if not (Double.IsFinite v) then Limits.fail "Arithmetic produced an out-of-range result."
            Limits.roundTrip v
        let pretty = Limits.display request.Precision
        let field =
            { Zero = 0.0; One = 1.0; Add = (+); Subtract = (-); Multiply = (*); Divide = (/)
              Score = abs; Format = format; Pretty = pretty }
        let trace = Trace(field, request.ShowSteps, token)
        let output name = Limits.output name format pretty
        let scalar name (value: double) = output name (array2D [[value]])
        let x = Expression.readFloat "A" token request.A |> DenseMatrix.OfArray :> Matrix<double>
        let n = x.RowCount
        Limits.square n x.ColumnCount
        if n > 64 then Limits.fail "Dimensions exceed bounds (64 per axis, 4096 cells)."
        // The SVD of A scaled to max|aᵢⱼ| = 1: its rank at the tolerance, and the ill-conditioning warning.
        let scale = x.Enumerate() |> Seq.fold (fun m v -> max m (abs v)) 0.0
        let rank =
            if scale = 0.0 then 0
            else
                let s = x.Map(fun v -> v / scale).Svd(false).S
                if s[n - 1] < s[0] * sqrt request.Tolerance then trace.Warn("The matrix is ill-conditioned at the selected tolerance.")
                s |> Seq.filter (fun value -> value > s[0] * request.Tolerance) |> Seq.length
        token.ThrowIfCancellationRequested()
        let det (m: Matrix<double>) = if m.RowCount = 0 then 1.0 else m.LU().Determinant
        let minor i j = DenseMatrix.OfArray(submatrix (x.ToArray()) i j) :> Matrix<double>
        // + 0.0 turns a negative zero into 0, so a zero cofactor is not shown as "-0".
        let cofactor i j = float (sign i j) * det (minor i j) + 0.0
        let result residual outputs =
            let reported =
                match residual with
                | Some v when Double.IsFinite v -> Nullable(v)
                | _ -> Nullable()
            if residual |> Option.exists (fun v -> not (Double.IsFinite v) || v > 100.0 * request.Tolerance) then
                trace.Warn("Relative residual exceeds the requested tolerance.")
            CalculationResult(outputs, trace.Steps, "", reported, trace.Warnings)
        let cofactors () =
            if n = 1 then Array2D.create 1 1 1.0
            else
                Array2D.init n n (fun i j ->
                    token.ThrowIfCancellationRequested()
                    cofactor i j)
        match request.Operation with
        | "minor" ->
            atLeastTwo n
            within n request.MinorRow request.MinorColumn
            let i, j = request.MinorRow, request.MinorColumn
            let sub = minor (i - 1) (j - 1)
            trace.Record("A", x.ToArray())
            trace.Record("Submatrix", sub.ToArray())
            let value = det sub
            result None [| scalar $"M[{i},{j}]" (value + 0.0); scalar $"C[{i},{j}]" (float (sign i j) * value + 0.0) |]
        | "cofactor-matrix" -> result None [| output "cofactors" (cofactors ()) |]
        | "adjugate" -> result None [| output "adj(A)" (transpose (cofactors ())) |]
        | "cofactor-expansion" ->
            atLeastTwo n
            let k = request.ExpansionIndex
            within n k k
            let terms =
                Array.init n (fun t ->
                    token.ThrowIfCancellationRequested()
                    let r, c = if request.ExpandAlongColumn then t, k - 1 else k - 1, t
                    if x[r,c] = 0.0 then 0.0 else x[r,c] * cofactor r c + 0.0)
            result None [| scalar "det(A)" (Array.sum terms); output "terms" (Array2D.init n 1 (fun r _ -> terms[r])) |]
        | "cramer" ->
            let b = Expression.readFloat "B" token request.B |> DenseMatrix.OfArray :> Matrix<double>
            singleColumn (b.ToArray())
            if b.RowCount <> n then Limits.fail "A and B must have the same number of rows."
            if rank < n then singularCramer ()
            let detA = det x
            // Cramer's rule as taught: det(A_i), A with column i replaced by b, one LU each.
            let dets =
                Array.init n (fun i ->
                    token.ThrowIfCancellationRequested()
                    let replaced = x.Clone()
                    replaced.SetColumn(i, b.Column(0))
                    det replaced)
            let solution = DenseMatrix.Create(n, 1, Func<int,int,double>(fun r _ -> dets[r] / detA)) :> Matrix<double>
            let residual =
                let error = x * solution - b
                let bScale = b.Enumerate() |> Seq.fold (fun m v -> max m (abs v)) 0.0
                if bScale = 0.0 then error.FrobeniusNorm()
                else error.Map(fun v -> v / bScale).FrobeniusNorm() / b.Map(fun v -> v / bScale).FrobeniusNorm()
            result (Some residual)
                [| scalar "det(A)" detA
                   output "det(A_i)" (Array2D.init n 1 (fun r _ -> dets[r]))
                   output "solution" (solution.ToArray()) |]
        | _ -> Limits.fail "Unknown operation."

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Mode with
        | ArithmeticMode.Exact -> exact request token
        | ArithmeticMode.Float -> floating request token
        | _ -> Limits.fail "Unknown arithmetic mode."
