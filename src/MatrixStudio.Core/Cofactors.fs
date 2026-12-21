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

    /// Floating point (v1.0): the rank at the tolerance is below n; det(A) itself need not be 0.
    let private toleranceSingularCramer () =
        Limits.fail "At the selected tolerance, A is treated as singular, so Cramer's rule does not apply. Use Solve AX = B to classify the system."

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

    /// The (row, column) of term t of an expansion along row `index` or, alongColumn, column `index` (0-based).
    let private expansionEntry alongColumn index t = if alongColumn then t, index else index, t

    // ---- Steps (stage 4), shared by both modes -------------------------------------------------------------------

    /// The step size limits (decision 3, D11, decision 4).
    let private cellStepLimit = 6
    let private expansionStepLimit = 10
    let private fullExpansionLimit = 4
    let private cramerStepLimit = 16

    /// A value as the step text writes it: negative values in parentheses after an operator.
    let private paren (text: string) = if text.StartsWith('-') then $"({text})" else text

    /// v + 0, which turns a floating-point −0 into 0 (an exact value is unchanged).
    let private normal (field: Field<'T>) v = field.Add v field.Zero

    let private negateIn (field: Field<'T>) s v = if s > 0 then v else field.Subtract field.Zero v

    /// The cofactor matrix filled one entry at a time from its definition, a CofactorCell step per entry (n ≤ 6).
    /// minorValue i j is det(M[i,j]) (0-based); the result is the cofactor matrix.
    let private cellSteps (trace: Trace<'T>) (field: Field<'T>) n (minorValue: int -> int -> 'T) =
        let data = Array2D.create n n field.Zero
        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do
                let minor = minorValue i j
                let value = normal field (negateIn field (sign i j) minor)
                data[i,j] <- value
                let m, c = field.Format minor, field.Format value
                let at = $"[{i + 1},{j + 1}]"
                trace.RecordDetail($"C{at} = (−1)^({i + 1}+{j + 1}) · M{at}, M{at} = {m}: C{at} = {c}", data, StepKind.CofactorCell,
                                   i + 1, j + 1, null, 0, { StepDetail.Empty with Minor = m; Value = c })
        data

    /// det by expansion along the first row, down to 2 × 2 (the full-recursion steps, n ≤ 4).
    let rec private expandedDeterminant (field: Field<'T>) (m: 'T[,]) =
        match m.GetLength 0 with
        | 0 -> field.One
        | 1 -> m[0,0]
        | 2 -> field.Subtract (field.Multiply m[0,0] m[1,1]) (field.Multiply m[0,1] m[1,0])
        | n ->
            Seq.fold (fun sum j -> field.Add sum (negateIn field (sign 0 j) (field.Multiply m[0,j] (expandedDeterminant field (submatrix m 0 j)))))
                field.Zero (seq { 0 .. n - 1 })

    /// The CofactorTerm steps of an expansion of m along row or column `index` (0-based) at `depth`: one step per
    /// term, its snapshot the minor. With full, each minor larger than 2 × 2 is expanded in turn along its first
    /// row (depth + 1), right after its own step; a 2 × 2 minor's determinant is written in its step. minorDet gives
    /// the minors' determinants at this depth (deeper levels use expandedDeterminant). Returns the terms.
    let rec private termSteps (trace: Trace<'T>) (field: Field<'T>) depth full (minorDet: 'T[,] -> 'T)
                              (m: 'T[,]) alongColumn index =
        Array.init (m.GetLength 0) (fun t ->
            let r, c = expansionEntry alongColumn index t
            let sub = submatrix m r c
            let minor = minorDet sub
            let value = normal field (field.Multiply m[r,c] (negateIn field (sign r c) minor))
            let element, shownValue = field.Format m[r,c], field.Format value
            let terminal = if sub.GetLength 0 = 2 then Array.map field.Format [| sub[0,0]; sub[0,1]; sub[1,0]; sub[1,1] |] else null
            let minorText =
                if isNull terminal then paren (field.Format minor)
                else $"({paren terminal[0]}·{paren terminal[3]} − {paren terminal[1]}·{paren terminal[2]})"
            let at = $"[{r + 1},{c + 1}]"
            let head = if depth = 1 then $"a{at}·C{at}" else $"Level {depth}: m{at}·C{at}"
            trace.RecordDetail($"{head} = {paren element} · (−1)^({r + 1}+{c + 1}) · {minorText} = {shownValue}", sub,
                               StepKind.CofactorTerm, r + 1, c + 1, null, 0,
                               { StepDetail.Empty with Element = element; Minor = field.Format minor; Value = shownValue
                                                       Depth = depth; Terminal = terminal })
            if full && sub.GetLength 0 > 2 then
                termSteps trace field (depth + 1) full (expandedDeterminant field) sub false 0 |> ignore
            value)

    /// The steps of an expansion of x (n ≥ 2): full recursion up to 4 × 4, one level up to 10 × 10, none beyond
    /// (a warning). minorDet gives the depth-1 minors. Returns the depth-1 terms the steps show, or None.
    let private expansionSteps (trace: Trace<'T>) (field: Field<'T>) (minorDet: 'T[,] -> 'T) (x: 'T[,]) alongColumn index =
        let n = x.GetLength 0
        if n > expansionStepLimit then
            trace.Warn("Cofactor expansion steps are available for matrices up to 10 × 10.")
            None
        else
            trace.Record("A", x)
            // Depth 1 uses the operation's own minors (the output's values); deeper levels the recursion.
            Some (termSteps trace field 1 (n <= fullExpansionLimit) minorDet x alongColumn index)

    /// Cramer's rule step by step (n ≤ 16): A with det(A), each A_i with det(A_i), then x_i = det(A_i)/det(A).
    let private cramerSteps (trace: Trace<'T>) (field: Field<'T>) (x: 'T[,]) (b: 'T[,]) det (dets: 'T array) (solution: 'T[,]) =
        let n = x.GetLength 0
        let detail reading value = { StepDetail.Empty with Reading = reading; Value = value }
        let d = field.Format det
        trace.RecordDetail($"det(A) = {d}", x, StepKind.ReplaceColumn, 0, 0, null, 0, detail "determinant" d)
        for i in 0 .. n - 1 do
            let replaced = Array2D.init n n (fun r c -> if c = i then b[r,0] else x[r,c])
            let v = field.Format dets[i]
            trace.RecordDetail($"A{i + 1}: column {i + 1} replaced by b, det(A{i + 1}) = {v}", replaced, StepKind.ReplaceColumn,
                               0, i + 1, null, 0, detail "column" v)
        trace.RecordDetail("x_i = det(A_i) / det(A)", solution, StepKind.ReplaceColumn, 0, 0, null, 0, detail "solution" d)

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
        | "cofactor-matrix" | "adjugate" ->
            let x = squareA ()
            let adj = adjugate token x
            let n = x.GetLength 0
            if request.ShowSteps then
                if n > cellStepLimit then trace.Warn("Cofactor steps are available for matrices up to 6 × 6.")
                else
                    trace.Record("A", x)
                    // The definition, n² minors (decision 3); it must agree with the fast path.
                    let cofactors = cellSteps trace field n (fun i j -> determinant silent false token (submatrix x i j))
                    if not (Seq.forall2 same (Seq.cast<Rational> cofactors) (Seq.cast<Rational> (transpose adj))) then
                        raise (InvalidOperationException("Internal check failed: the cofactors by definition equal the adjugate's."))
                    if request.Operation = "adjugate" then trace.Record("Transpose", adj)
            if request.Operation = "adjugate" then result [| output "adj(A)" adj |]
            else result [| output "cofactors" (transpose adj) |]
        | "cofactor-expansion" ->
            let x = squareA ()
            let n = x.GetLength 0
            atLeastTwo n
            let k = request.ExpansionIndex
            within n k k
            let terms = expansionTermsByAdjugate token x request.ExpandAlongColumn (k - 1)
            if request.ShowSteps then
                // Each term the steps show must equal the fast path's.
                match expansionSteps trace field (determinant silent false token) x request.ExpandAlongColumn (k - 1) with
                | Some shown when not (Array.forall2 same shown terms) ->
                    raise (InvalidOperationException("Internal check failed: the expansion steps equal the terms."))
                | _ -> ()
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
            let dets = Array2D.map (fun v -> Rational.Multiply(det, v)) xs
            if request.ShowSteps then
                if n > cramerStepLimit then trace.Warn("Cramer steps are available for matrices up to 16 × 16.")
                else
                    // Each det(A_i) by its own elimination, checked against det(A)·x_i (D13).
                    let each =
                        Array.init n (fun i ->
                            token.ThrowIfCancellationRequested()
                            determinant silent false token (Array2D.init n n (fun r c -> if c = i then b[r,0] else x[r,c])))
                    if not (Array.forall2 same each (Array.init n (fun i -> dets[i,0]))) then
                        raise (InvalidOperationException("Internal check failed: det(A_i) = det(A)·x_i."))
                    cramerSteps trace field x b det each xs
            result [| scalar "det(A)" det
                      output "det(A_i)" dets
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
        // + 0.0 turns a negative zero into 0 in every output (C, adj(A), terms, det(A_i), the solution), not only the cofactors.
        let output name (x: double[,]) = Limits.output name format pretty (Array2D.map (fun v -> v + 0.0) x)
        let scalar name (value: double) = output name (array2D [[value]])
        let x = Expression.readFloat request.Limits "A" token request.A |> DenseMatrix.OfArray :> Matrix<double>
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
        // v1.0: minors and cofactors overflow or underflow only when the value itself is out of range (the
        // determinant of Numeric, bit for bit the old LU product otherwise); an underflow gives one warning per
        // calculation, not one per value.
        let mutable underflow = false
        let det (m: Matrix<double>) =
            if m.RowCount = 0 then 1.0
            else
                let value, under = Numeric.determinant m
                if under then underflow <- true
                value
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
            if underflow then
                // minor has one value (M and C differ only in sign): the determinant's own warning.
                trace.Warn(if request.Operation = "minor" then Numeric.determinantUnderflowWarning else Numeric.valuesUnderflowWarning)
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
        | "cofactor-matrix" | "adjugate" ->
            let c =
                if request.ShowSteps && n <= cellStepLimit then
                    trace.Record("A", x.ToArray())
                    let c = cellSteps trace field n (fun i j -> if n = 1 then 1.0 else det (minor i j))
                    if request.Operation = "adjugate" then trace.Record("Transpose", transpose c)
                    c
                else
                    if request.ShowSteps then trace.Warn("Cofactor steps are available for matrices up to 6 × 6.")
                    cofactors ()
            if request.Operation = "adjugate" then result None [| output "adj(A)" (transpose c) |]
            else result None [| output "cofactors" c |]
        | "cofactor-expansion" ->
            atLeastTwo n
            let k = request.ExpansionIndex
            within n k k
            let terms =
                Array.init n (fun t ->
                    token.ThrowIfCancellationRequested()
                    let r, c = if request.ExpandAlongColumn then t, k - 1 else k - 1, t
                    if x[r,c] = 0.0 then 0.0 else x[r,c] * cofactor r c + 0.0)
            // The steps show the same LU minors at depth 1, so their terms are the output's.
            if request.ShowSteps then
                expansionSteps trace field (fun m -> det (DenseMatrix.OfArray m)) (x.ToArray()) request.ExpandAlongColumn (k - 1) |> ignore
            result None [| scalar "det(A)" (Array.sum terms); output "terms" (Array2D.init n 1 (fun r _ -> terms[r])) |]
        | "cramer" ->
            let b = Expression.readFloat request.Limits "B" token request.B |> DenseMatrix.OfArray :> Matrix<double>
            singleColumn (b.ToArray())
            if b.RowCount <> n then Limits.fail "A and B must have the same number of rows."
            if rank < n then toleranceSingularCramer ()
            // v1.0: the determinants of Numeric. One of them above the range of doubles is refused, as in v0.9.0
            // (exit code 4, when it is written). One below it is 0 or subnormal; xᵢ then comes from the scaled forms
            // (mantissa · 2^exponent), so it is right whenever it is itself in range. Singularity is still the rank
            // above (pivots), never a determinant that became 0.
            let partsA = Numeric.determinantParts x
            // Cramer's rule as taught: det(A_i), A with column i replaced by b, one LU each.
            let parts =
                Array.init n (fun i ->
                    token.ThrowIfCancellationRequested()
                    let replaced = x.Clone()
                    replaced.SetColumn(i, b.Column(0))
                    Numeric.determinantParts replaced)
            let detA = fst partsA
            let dets = parts |> Array.map fst
            if Numeric.underflowed partsA || parts |> Array.exists Numeric.underflowed then underflow <- true
            // det = mantissa · 2^exponent: the scaled form, or the double split exactly (normal or subnormal).
            let scaled (value: double, form: (double * int) voption) =
                match form with
                | ValueSome form -> form
                | ValueNone -> let e = Math.ILogB value in Math.ScaleB(value, -e), e
            // A pivot of 0: the determinant is exactly 0, not an underflow.
            let exactZero (value: double, form: (double * int) voption) = value = 0.0 && form.IsNone
            let quotient i =
                let di = dets[i]
                // det(A) normal, det(Aᵢ) normal or exactly 0 (every matrix whose pivots stay in range): the division of
                // v0.9.0, bit for bit.
                if Double.IsNormal detA && (Double.IsNormal di || exactZero parts[i]) then di / detA
                elif exactZero parts[i] then 0.0
                // det(A) exactly 0 with full rank: as v0.9.0 (∞ or NaN, refused when written).
                elif exactZero partsA then di / detA
                else
                    let mi, ei = scaled parts[i]
                    let ma, ea = scaled partsA
                    Math.ScaleB(mi / ma, ei - ea)
            let xs = Array.init n quotient
            // xᵢ below the normal range while det(Aᵢ) is not exactly 0: xᵢ itself underflowed.
            for i in 0 .. n - 1 do
                if Double.IsFinite xs[i] && not (Double.IsNormal xs[i]) && not (exactZero parts[i]) then underflow <- true
            let solution = DenseMatrix.Create(n, 1, Func<int,int,double>(fun r _ -> xs[r])) :> Matrix<double>
            if request.ShowSteps then
                if n > cramerStepLimit then trace.Warn("Cramer steps are available for matrices up to 16 × 16.")
                else cramerSteps trace field (x.ToArray()) (b.ToArray()) detA dets (solution.ToArray())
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
