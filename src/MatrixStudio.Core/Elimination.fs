namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading

module internal Elimination =
    let augment (a: 'T[,]) (b: 'T[,]) =
        let rows, columns = a.GetLength 0, a.GetLength 1
        if b.GetLength 0 <> rows then Limits.fail "A and B must have the same number of rows."
        let width = columns + b.GetLength 1
        Array2D.init rows width (fun r c -> if c < columns then a[r,c] else b[r,c-columns])

    let slice rowCount columnStart columnCount (a: 'T[,]) =
        Array2D.init rowCount columnCount (fun r c -> a[r,c+columnStart])

    /// What an elimination records for an LU factorization: Lower[r,k] is the multiple of pivot row k subtracted
    /// from row r (strictly below the diagonal), Rows[r] the original row now at r. Both follow the row swaps.
    type LuRecord<'T> = { Lower: 'T[,]; Rows: int array }

    let private luRecord (zero: 'T) rows = { Lower = Array2D.create rows rows zero; Rows = Array.init rows id }

    /// Swaps rows i and j of a record, the multiples found so far (columns before `found`) included.
    let private swapRecord (record: LuRecord<'T>) i j found =
        for k in 0 .. found - 1 do
            let held = record.Lower[i,k]
            record.Lower[i,k] <- record.Lower[j,k]
            record.Lower[j,k] <- held
        let held = record.Rows[i]
        record.Rows[i] <- record.Rows[j]
        record.Rows[j] <- held

    /// What floating-point elimination writes of a matrix (decision D8, v1.0): a nonzero entry within cutoff, the test
    /// that already decides that it is no pivot, as 0. Exact arithmetic passes cutoff 0 and gets the matrix unchanged.
    let shown (field: Field<'T>) (cutoff: float) (a: 'T[,]) =
        if cutoff > 0.0 then
            a |> Array2D.map (fun v -> let score = field.Score v in if score > 0.0 && score <= cutoff then field.Zero else v)
        else a

    /// Textbook elimination; with lu (forward elimination only) it also records the multiples and row swaps.
    /// onPivot (v0.9.0) is told each pivot before the first division by it.
    /// A positive cutoff (floating point) also takes an entry within it below or above a pivot as 0, without a row
    /// operation, and the snapshots show such entries as 0 (decision D8, v1.0). Exact arithmetic passes cutoff 0.
    let private reduceNoting (onPivot: 'T -> unit) (field: Field<'T>) (trace: Trace<'T>) reduced cutoff coefficientColumns (lu: LuRecord<'T> option) (input: 'T[,]) =
        let a = Array2D.copy input
        let rows, columns = a.GetLength 0, a.GetLength 1
        let pivots = ResizeArray<int>()
        let mutable pivotRow = 0
        let mutable swaps = 0
        // An augmented matrix [A | B] (inverse, solve) is drawn with a bar after the coefficient columns.
        let split = if coefficientColumns < columns then coefficientColumns else 0
        // The snapshot to record; the copy is made only when the trace keeps it.
        let snapshot () = if trace.CanRecord then shown field cutoff a else a
        trace.Record("Start", snapshot (), StepKind.Text, 0, 0, 0, null, split)
        for c in 0 .. coefficientColumns - 1 do
            trace.Token.ThrowIfCancellationRequested()
            if pivotRow < rows then
                let mutable candidate = pivotRow
                for r in pivotRow + 1 .. rows - 1 do
                    if field.Score a[r,c] > field.Score a[candidate,c] then candidate <- r
                if field.Score a[candidate,c] > cutoff then
                    if candidate <> pivotRow then
                        for j in 0 .. columns - 1 do
                            let previous = a[pivotRow,j]
                            a[pivotRow,j] <- a[candidate,j]
                            a[candidate,j] <- previous
                        swaps <- swaps + 1
                        lu |> Option.iter (fun record -> swapRecord record pivotRow candidate pivotRow)
                        trace.Record($"R{pivotRow+1} ↔ R{candidate+1}", snapshot (), StepKind.SwapRows, pivotRow + 1, candidate + 1, 0, null, split)
                    let pivot = a[pivotRow,c]
                    if reduced || seq { pivotRow + 1 .. rows - 1 } |> Seq.exists (fun r -> field.Score a[r,c] > 0.0) then onPivot pivot
                    if reduced then
                        for j in 0 .. columns - 1 do
                            a[pivotRow,j] <- field.Divide a[pivotRow,j] pivot
                        // A pivot that is exactly 1 changes nothing: no "R1 ÷ (1)" step (v1.0). Every other step stays.
                        if trace.CanRecord then
                            let divisor = field.Format pivot
                            if divisor <> field.Format field.One then
                                trace.Record($"R{pivotRow+1} ÷ ({divisor})", snapshot (), StepKind.DivideRow, pivotRow + 1, 0, 0, divisor, split)
                    let start = if reduced then 0 else pivotRow + 1
                    for r in start .. rows - 1 do
                        if r <> pivotRow && field.Score a[r,c] > 0.0 && field.Score a[r,c] <= cutoff then
                            a[r,c] <- field.Zero
                        elif r <> pivotRow && field.Score a[r,c] > 0.0 then
                            let factor = if reduced then a[r,c] else field.Divide a[r,c] pivot
                            for j in 0 .. columns - 1 do
                                a[r,j] <- field.Subtract a[r,j] (field.Multiply factor a[pivotRow,j])
                            a[r,c] <- field.Zero
                            lu |> Option.iter (fun record -> record.Lower[r,pivotRow] <- factor)
                            if trace.CanRecord then
                                let multiple = field.Format factor
                                trace.Record($"R{r+1} ← R{r+1} − ({multiple}) × R{pivotRow+1}", snapshot (),
                                             StepKind.SubtractRowMultiple, r + 1, pivotRow + 1, 0, multiple, split)
                    pivots.Add(c)
                    pivotRow <- pivotRow + 1
        a, pivots.ToArray(), swaps

    let private reduceRecording field trace reduced cutoff coefficientColumns lu input =
        reduceNoting ignore field trace reduced cutoff coefficientColumns lu input

    /// reduce with onPivot (see reduceNoting).
    let reduceWith onPivot (field: Field<'T>) (trace: Trace<'T>) reduced cutoff coefficientColumns (input: 'T[,]) =
        reduceNoting onPivot field trace reduced cutoff coefficientColumns None input

    let reduce (field: Field<'T>) (trace: Trace<'T>) reduced cutoff coefficientColumns (input: 'T[,]) =
        reduceRecording field trace reduced cutoff coefficientColumns None input

    /// State after fraction-free elimination: integer rows, pivot columns, the pivot value of each step, the factor
    /// each row was scaled by (after swaps) and the swap count. Lu (only when asked for): Lower[r,k] holds the
    /// integer entry of row r in the pivot column of step k just before that step, the numerator of the LU
    /// multiple; it and Rows follow the row swaps.
    type Fractionless =
        { Values: BigInteger[,]; Pivots: int array; PivotValues: BigInteger array; Scale: BigInteger array
          Swaps: int; Reduced: bool; Lu: LuRecord<BigInteger> option }

    /// Raised inside fractionFree when the integers grow past the limit (or, defensively, a division is not exact).
    exception private Abandon

    let private bounded (value: BigInteger) =
        if value.GetBitLength() > 16384L then raise Abandon
        value

    /// Exact division expected by Bareiss' theorem; a remainder would mean a bug, so give up rather than be wrong.
    let private divideExactly (value: BigInteger) (divisor: BigInteger) =
        let mutable remainder = BigInteger.Zero
        let quotient = BigInteger.DivRem(value, divisor, &remainder)
        if not remainder.IsZero then raise Abandon
        bounded quotient

    /// Fewer rows to update than this in one step are updated on the calling thread: below it the cost of
    /// scheduling a parallel loop outweighs the work.
    let private parallelRows = 8

    /// Bareiss (fraction-free) elimination of an exact matrix, with the textbook pivot rule of `reduce` (first
    /// non-zero entry, columns 0 .. coefficientColumns − 1), so the swaps and the resulting matrix are the same.
    /// The rows of each step are updated in parallel (from 8 rows on); the integers do not depend on the order.
    /// Each row is first scaled to integers by the LCM of its denominators. Every step computes
    /// (pivot · a[i,j] − a[i,c] · a[k,j]) / previous pivot, an exact integer division, for the rows below the pivot
    /// (and, when reduced, the rows above: fraction-free Gauss–Jordan). None when an integer would exceed
    /// 16,384 bits: the caller then repeats the work with `reduce`, which decides success or the usual error.
    /// With recordLu (forward elimination only) the state also carries the LU multiples (Fractionless.Lu).
    let private fractionFreeRecording reduced coefficientColumns recordLu (token: CancellationToken) (input: Rational[,]) =
        let rows, columns = input.GetLength 0, input.GetLength 1
        let lu = if recordLu then Some (luRecord BigInteger.Zero rows) else None
        try
            let m = Array2D.zeroCreate<BigInteger> rows columns
            let scale = Array.zeroCreate<BigInteger> rows
            for r in 0 .. rows - 1 do
                let mutable lcm = BigInteger.One
                for c in 0 .. columns - 1 do
                    let d = input[r,c].Denominator
                    if not d.IsOne then lcm <- bounded (lcm / BigInteger.GreatestCommonDivisor(lcm, d) * d)
                scale[r] <- lcm
                for c in 0 .. columns - 1 do
                    let value = input[r,c]
                    m[r,c] <- bounded (value.Numerator * (lcm / value.Denominator))
            let pivots = ResizeArray<int>()
            let pivotValues = ResizeArray<BigInteger>()
            let mutable previous = BigInteger.One
            let mutable pivotRow = 0
            let mutable swaps = 0
            for c in 0 .. coefficientColumns - 1 do
                token.ThrowIfCancellationRequested()
                if pivotRow < rows then
                    let mutable candidate = pivotRow
                    while candidate < rows && m[candidate,c].IsZero do candidate <- candidate + 1
                    if candidate < rows then
                        if candidate <> pivotRow then
                            for j in 0 .. columns - 1 do
                                let held = m[pivotRow,j]
                                m[pivotRow,j] <- m[candidate,j]
                                m[candidate,j] <- held
                            let held = scale[pivotRow]
                            scale[pivotRow] <- scale[candidate]
                            scale[candidate] <- held
                            swaps <- swaps + 1
                            lu |> Option.iter (fun record -> swapRecord record pivotRow candidate pivotRow)
                        lu |> Option.iter (fun record ->
                            for r in pivotRow + 1 .. rows - 1 do record.Lower[r,pivotRow] <- m[r,c])
                        let pivot = m[pivotRow,c]
                        let divisor = previous
                        let currentRow = pivotRow
                        // Writes only row r; reads the pivot row, which no update changes.
                        let update r =
                            let factor = m[r,c]
                            // Rows below are zero left of c; rows above (Gauss–Jordan) are updated in full.
                            for j in (if r > currentRow then c + 1 else 0) .. columns - 1 do
                                if j <> c then
                                    let product = pivot * m[r,j]
                                    let value = if factor.IsZero then product else product - factor * m[currentRow,j]
                                    m[r,j] <- divideExactly value divisor
                            m[r,c] <- BigInteger.Zero
                        let first = if reduced then 0 else pivotRow + 1
                        let updated = rows - first - (if reduced then 1 else 0)
                        if updated < parallelRows then
                            for r in first .. rows - 1 do
                                if r <> pivotRow then
                                    token.ThrowIfCancellationRequested()
                                    update r
                        else
                            // The rows are independent and exact arithmetic gives the same integers in any order.
                            // As in fractionFreeInverse, nothing is thrown inside the loop (it would arrive wrapped
                            // in AggregateException): too large an integer only sets a flag.
                            let abandoned = ref false
                            Tasks.Parallel.For(first, rows, fun r (loop: Tasks.ParallelLoopState) ->
                                if r <> currentRow && not loop.IsStopped then
                                    if token.IsCancellationRequested then loop.Stop()
                                    else
                                        try update r
                                        with Abandon ->
                                            abandoned.Value <- true
                                            loop.Stop()) |> ignore
                            token.ThrowIfCancellationRequested()
                            if abandoned.Value then raise Abandon
                        previous <- pivot
                        pivots.Add(c)
                        pivotValues.Add(pivot)
                        pivotRow <- pivotRow + 1
            Some { Values = m; Pivots = pivots.ToArray(); PivotValues = pivotValues.ToArray(); Scale = scale
                   Swaps = swaps; Reduced = reduced; Lu = lu }
        with Abandon -> None

    /// Bareiss elimination as described at fractionFreeRecording, without the LU record (Fractionless.Lu = None).
    let fractionFree reduced coefficientColumns (token: CancellationToken) (input: Rational[,]) =
        fractionFreeRecording reduced coefficientColumns false token input

    /// The rational matrix `reduce` would have produced. Bareiss row i equals the textbook row times its scale and
    /// times the pivot of the last step that updated it (the step before its own pivot, or the last step for the
    /// rows below the rank). In reduced form a pivot row is divided by its own pivot entry instead.
    let fractionFreeMatrix (state: Fractionless) =
        let m = state.Values
        let rank = state.Pivots.Length
        let last k = if k <= 0 then BigInteger.One else state.PivotValues[k - 1]
        Array2D.init (m.GetLength 0) (m.GetLength 1) (fun r c ->
            if state.Reduced && r < rank then Rational.Create(m[r,c], m[r,state.Pivots[r]])
            else Rational.Create(m[r,c], last (min r rank) * state.Scale[r]))

    /// Determinant of a square matrix eliminated by fractionFree: ± the last pivot over the product of the row scales.
    let fractionFreeDeterminant (state: Fractionless) order =
        if state.Pivots.Length <> order then Rational.Zero
        else
            let sign = if state.Swaps % 2 = 0 then BigInteger.One else BigInteger.MinusOne
            Rational.Create(sign * state.PivotValues[order - 1], Array.fold (fun p s -> p * s) BigInteger.One state.Scale)

    /// Inverse of a square matrix: forward Bareiss elimination of [A | I], then integer back substitution. With d the
    /// last pivot (the determinant of the row-scaled, row-swapped A), Y = d·A⁻¹ is an integer matrix, and each
    /// d·r − Σ U[i,k]·Y[k] is exactly U[i,i]·Y[i]; one reduction per entry at the end. Some None for a singular
    /// matrix, None when an integer would exceed 16,384 bits (the caller then uses the textbook path).
    /// The work of fractionFreeInverse: the elimination state and Y = d·A⁻¹; with buildInverse also A⁻¹ itself
    /// (built column by column inside the parallel loop, as v0.4.0 did), otherwise null in its place.
    let private fractionFreeInverseParts buildInverse (token: CancellationToken) (augmented: Rational[,]) =
        let n = augmented.GetLength 0
        match fractionFree false n token augmented with
        | None -> None
        | Some state when state.Pivots.Length <> n -> Some None
        | Some state ->
            let m = state.Values
            let d = state.PivotValues[n - 1]
            let y = Array2D.zeroCreate<BigInteger> n n
            let inverse = if buildInverse then Array2D.zeroCreate<Rational> n n else null
            let abandoned = ref false
            // The columns are independent: exact arithmetic gives the same result in any order. Nothing is thrown
            // inside the loop (it would arrive wrapped in AggregateException); cancellation is checked after it.
            Tasks.Parallel.For(0, n, fun j (loop: Tasks.ParallelLoopState) ->
                try
                    let mutable i = n - 1
                    while i >= 0 && not token.IsCancellationRequested && not loop.IsStopped do
                        let mutable sum = d * m[i,n+j]
                        for k in i + 1 .. n - 1 do
                            let u = m[i,k]
                            if not u.IsZero then sum <- sum - u * y[k,j]
                        y[i,j] <- divideExactly sum m[i,i]
                        i <- i - 1
                    if i < 0 && buildInverse then
                        for r in 0 .. n - 1 do inverse[r,j] <- Rational.Create(y[r,j], d)
                with Abandon ->
                    abandoned.Value <- true
                    loop.Stop()) |> ignore
            token.ThrowIfCancellationRequested()
            if abandoned.Value then None else Some (Some (state, y, inverse))

    let fractionFreeInverse (token: CancellationToken) (augmented: Rational[,]) =
        match fractionFreeInverseParts true token augmented with
        | None -> None
        | Some None -> Some None
        | Some (Some (_, _, inverse)) -> Some (Some inverse)

    /// adj(A) = det(A)·A⁻¹ of an invertible A from the same work as fractionFreeInverse ([A | I] augmented). With d
    /// the last pivot, d = ±det(A)·Π Scale (row swaps, row scales), so adj(A) = ±Y ÷ Π Scale: no second
    /// elimination. Some None for a singular matrix, None when an integer would exceed 16,384 bits.
    let fractionFreeAdjugate (token: CancellationToken) (augmented: Rational[,]) =
        match fractionFreeInverseParts false token augmented with
        | None -> None
        | Some None -> Some None
        | Some (Some (state, y, _)) ->
            let sign = if state.Swaps % 2 = 0 then BigInteger.One else BigInteger.MinusOne
            let scale = Array.fold (fun p s -> p * s) BigInteger.One state.Scale
            Some (Some (Array2D.init (y.GetLength 0) (y.GetLength 1) (fun r c -> Rational.Create(sign * y[r,c], scale))))

    let identity field order =
        Array2D.init order order (fun r c -> if r = c then field.One else field.Zero)

    let solutions field (reduced: 'T[,]) (pivots: int array) columns rhsCount =
        let particular = Array2D.create columns rhsCount field.Zero
        for r in 0 .. pivots.Length - 1 do
            for j in 0 .. rhsCount - 1 do
                particular[pivots[r],j] <- reduced[r,columns+j]
        let free = [| 0 .. columns - 1 |] |> Array.filter (fun c -> not (Array.contains c pivots))
        let basis = Array2D.create columns free.Length field.Zero
        for j in 0 .. free.Length - 1 do
            basis[free[j],j] <- field.One
            for r in 0 .. pivots.Length - 1 do
                basis[pivots[r],j] <- field.Subtract field.Zero reduced[r,free[j]]
        particular, basis

    /// The exact field. One function object for Format and Pretty, so Limits.output formats each value once.
    let rationalField: Field<Rational> =
        let text: Rational -> string = fun value -> value.ToString()
        { Zero = Rational.Zero; One = Rational.One
          Add = fun a b -> Rational.Add(a,b)
          Subtract = fun a b -> Rational.Subtract(a,b)
          Multiply = fun a b -> Rational.Multiply(a,b)
          Divide = fun a b -> Rational.Divide(a,b)
          Score = fun a -> if a.IsZero then 0.0 else 1.0
          Format = text; Pretty = text }

    // Exact elimination as every exact operation uses it. Shown steps (up to 256 cells, the most a snapshot holds)
    // use the textbook elimination, so they match v0.2.0. Otherwise the fraction-free path computes the same result
    // faster; it gives way to the textbook path when its integers exceed 16,384 bits, so whatever v0.2.0 could
    // calculate still calculates. The token is the one the trace was made with.

    /// Whether the textbook elimination (with its steps) is used for x.
    let textbook showSteps (x: Rational[,]) = showSteps && x.Length <= 256

    /// The fraction-free elimination of x, or None when the textbook path must be taken (steps shown, or integers
    /// over 16,384 bits). With steps on and x over 256 cells the "Start" record only adds the v0.2.0
    /// "Step limit reached" warning.
    let fast (trace: Trace<Rational>) showSteps (token: CancellationToken) reduced coefficientColumns (x: Rational[,]) =
        if textbook showSteps x then None
        else
            trace.Record("Start", x)
            fractionFree reduced coefficientColumns token x

    /// REF or RREF of x (columns 0 .. coefficientColumns − 1): the rational matrix, its pivot columns and swap count.
    let eliminate (field: Field<Rational>) (trace: Trace<Rational>) showSteps (token: CancellationToken) reduced coefficientColumns (x: Rational[,]) =
        match fast trace showSteps token reduced coefficientColumns x with
        | Some state -> fractionFreeMatrix state, state.Pivots, state.Swaps
        | None -> reduce field trace reduced 0.0 coefficientColumns x

    /// The inverse of a square x; "The matrix is singular." otherwise.
    let invert (field: Field<Rational>) (trace: Trace<Rational>) showSteps (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        Limits.square n (x.GetLength 1)
        let augmented = augment x (identity field n)
        let textbookInverse () =
            let reduced, pivot, _ = reduce field trace true 0.0 n augmented
            if pivot.Length <> n then Limits.fail "The matrix is singular."
            slice n n n reduced
        if textbook showSteps augmented then textbookInverse ()
        else
            trace.Record("Start", augmented)
            match fractionFreeInverse token augmented with
            | Some (Some inverse) -> inverse
            | Some None -> Limits.fail "The matrix is singular."
            | None -> textbookInverse ()

    /// PA = LU of an m × n exact matrix: P the m × m permutation of the row swaps, L unit lower triangular m × m
    /// (the multiples of the elimination), U the row echelon form. The pivot is the first non-zero entry of each
    /// column, as in REF; a column without one is skipped, so singular and non-square matrices factor too. The
    /// fraction-free path gives U as fractionFreeMatrix does and each multiple as
    /// Lower[i,k]·Scale[k] / (PivotValues[k]·Scale[i]); with useFractionFree false (tests) or when its integers
    /// exceed 16,384 bits the textbook elimination is used, which gives the same factors. With steps on, the
    /// elimination steps are followed by snapshots of L and P (the last working matrix is U).
    let luFactors (field: Field<Rational>) (trace: Trace<Rational>) showSteps (token: CancellationToken) useFractionFree (x: Rational[,]) =
        let m, n = x.GetLength 0, x.GetLength 1
        let fromFractionFree =
            if not useFractionFree || textbook showSteps x then None
            else
                trace.Record("Start", x)
                fractionFreeRecording false n true token x
        let rows, lower, upper =
            match fromFractionFree with
            | Some ({ Lu = Some record } as state) ->
                let lower = identity field m
                let steps = state.Pivots.Length
                for i in 1 .. m - 1 do
                    for k in 0 .. min (i - 1) (steps - 1) do
                        let numerator = record.Lower[i,k]
                        if not numerator.IsZero then
                            lower[i,k] <- Rational.Create(numerator * state.Scale[k], state.PivotValues[k] * state.Scale[i])
                record.Rows, lower, fractionFreeMatrix state
            | _ ->
                let record = luRecord field.Zero m
                let upper, _, _ = reduceRecording field trace false 0.0 n (Some record) x
                let lower = record.Lower
                for i in 0 .. m - 1 do lower[i,i] <- field.One
                record.Rows, lower, upper
        let permutation = Array2D.init m m (fun r c -> if rows[r] = c then field.One else field.Zero)
        token.ThrowIfCancellationRequested()
        if trace.CanRecord then
            trace.Record("L", lower)
            trace.Record("P", permutation)
        permutation, lower, upper

    // Sums, products and powers with their steps, over any exact field: ℚ, and ℚ(k) with a parameter (v0.9.0).

    let entrywise (trace: Trace<'T>) operation (x: 'T[,]) (y: 'T[,]) =
        if x.GetLength 0 <> y.GetLength 0 || x.GetLength 1 <> y.GetLength 1 then Limits.fail "Matrix dimensions must match."
        trace.Record("A", x)
        trace.Record("B", y)
        let data = Array2D.mapi (fun r c v -> operation v y[r,c]) x
        trace.Record("Result", data)
        data

    let product (field: Field<'T>) (trace: Trace<'T>) showSteps (token: CancellationToken) (x: 'T[,]) (y: 'T[,]) =
        if x.GetLength 1 <> y.GetLength 0 then Limits.fail "A columns must equal B rows."
        let data = Array2D.create (x.GetLength 0) (y.GetLength 1) field.Zero
        for r in 0 .. x.GetLength 0 - 1 do
            for c in 0 .. y.GetLength 1 - 1 do
                token.ThrowIfCancellationRequested()
                let mutable sum = field.Zero
                for k in 0 .. x.GetLength 1 - 1 do
                    sum <- field.Add sum (field.Multiply x[r,k] y[k,c])
                data[r,c] <- sum
                if trace.CanRecord && data.Length <= 256 then
                    trace.Record($"C[{r+1},{c+1}] ← A row {r+1} · B column {c+1}", data, StepKind.ProductCell, r + 1, 0, c + 1, null, 0)
        if showSteps && data.Length > 256 then trace.Record("Result", data)
        data

    /// start · x^exponent (exponent ≥ 0) by squaring.
    let powerOf multiply (token: CancellationToken) (x: 'T[,]) (exponent: int64) (start: 'T[,]) =
        let rec power (factor: 'T[,]) exp (acc: 'T[,]) =
            token.ThrowIfCancellationRequested()
            if exp = 0L then acc
            else
                let next = if exp % 2L = 1L then multiply acc factor else acc
                if exp = 1L then next else power (multiply factor factor) (exp / 2L) next
        power x exponent start

    let exact (request: CalculationRequest) (token: CancellationToken) =
        let field = rationalField
        let trace = Trace(field, request.ShowSteps, token)
        let output name = Limits.output name field.Format field.Pretty
        let result status outputs = CalculationResult(outputs, trace.Steps, status, Nullable(), trace.Warnings)
        let a = lazy (Expression.readExact "A" token request.A)
        let b = lazy (Expression.readExact "B" token request.B)
        let binary operation = entrywise trace operation a.Value b.Value
        let multiply = product field trace request.ShowSteps token
        let fast = fast trace request.ShowSteps token
        let eliminate = eliminate field trace request.ShowSteps token
        let invert = invert field trace request.ShowSteps token
        let scalar value = result "" [| output "result" (array2D [[value]]) |]
        let matrix value = result "" [| output "result" value |]
        match request.Operation with
        | "add" -> binary field.Add |> matrix
        | "subtract" -> binary field.Subtract |> matrix
        | "hadamard" -> binary field.Multiply |> matrix
        | "multiply" -> multiply a.Value b.Value |> matrix
        | "scale" | "divide" ->
            let factor = Expression.scalarExact request.Scalar
            if request.Operation = "divide" && factor.IsZero then Limits.fail "Cannot divide by zero."
            let apply v = if request.Operation = "scale" then field.Multiply v factor else field.Divide v factor
            Array2D.map apply a.Value |> matrix
        | "transpose" -> Array2D.init (a.Value.GetLength 1) (a.Value.GetLength 0) (fun r c -> a.Value[c,r]) |> matrix
        | "inverse" -> invert a.Value |> matrix
        | "power" ->
            let n = a.Value.GetLength 0
            Limits.square n (a.Value.GetLength 1)
            let factor = if request.Exponent < 0 then invert a.Value else a.Value
            powerOf multiply token factor (abs (int64 request.Exponent)) (identity field n) |> matrix
        | "trace" ->
            let n = a.Value.GetLength 0
            Limits.square n (a.Value.GetLength 1)
            [0 .. n-1] |> List.fold (fun sum i -> field.Add sum a.Value[i,i]) Rational.Zero |> scalar
        | "ref" | "gaussian" | "rref" | "gauss-jordan" | "rank" | "determinant" ->
            let x = a.Value
            let n = x.GetLength 1
            if request.Operation = "determinant" then Limits.square (x.GetLength 0) n
            let reduced = request.Operation = "rref" || request.Operation = "gauss-jordan"
            let fromMatrix (m: Rational[,], pivots: int array, swaps) =
                match request.Operation with
                | "rank" -> scalar (Rational.Create(bigint pivots.Length, 1I))
                | "determinant" when pivots.Length <> n -> scalar Rational.Zero
                | "determinant" ->
                    let sign = Rational.Create((if swaps % 2 = 0 then 1I else -1I), 1I)
                    [0 .. n-1] |> List.fold (fun product i -> field.Multiply product m[i,i]) sign |> scalar
                | _ -> matrix m
            if reduced then fromMatrix (eliminate true n x)
            else
                match fast false n x with
                // Rank and determinant need only the pivots, not the rational matrix.
                | Some state when request.Operation = "rank" -> scalar (Rational.Create(bigint state.Pivots.Length, 1I))
                | Some state when request.Operation = "determinant" -> scalar (fractionFreeDeterminant state n)
                | Some state -> matrix (fractionFreeMatrix state)
                | None -> fromMatrix (reduce field trace false 0.0 n x)
        | "solve" ->
            let x, y = a.Value, b.Value
            let columns = x.GetLength 1
            let m, pivots, _ = eliminate true columns (augment x y)
            let inconsistent =
                seq { for r in pivots.Length .. m.GetLength 0 - 1 do
                          for c in columns .. m.GetLength 1 - 1 -> not m[r,c].IsZero }
                |> Seq.exists id
            if inconsistent then result "inconsistent" [||]
            else
                let particular, basis = solutions field m pivots columns (y.GetLength 1)
                if basis.GetLength 1 = 0 then result "unique" [| output "solution" particular |]
                else result "infinite" [| output "solution" particular; output "null-space" basis |]
        | "lu" ->
            let p, l, u = luFactors field trace request.ShowSteps token true a.Value
            result "" [| output "P" p; output "L" l; output "U" u |]
        | _ -> Limits.fail "This operation is unavailable in exact mode."
