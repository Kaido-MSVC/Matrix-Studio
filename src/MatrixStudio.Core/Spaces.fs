namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra.Double

/// Subspaces, linear independence and bases (v0.5.0). Vectors are the columns of A. Every operation is one
/// elimination to RREF, its pivot columns and Elimination.solutions, the same reading of RREF as Solve, in exact
/// mode (Bareiss first, textbook elimination for shown steps or past 16,384 bits) and in floating point (partial
/// pivoting with tolerance × max|x|, cross-checked against the singular values).
module internal Spaces =
    let operations =
        [| "subspaces"; "null-space"; "independence"; "span"; "basis"; "extend-basis"; "coordinates"; "change-of-basis" |]

    /// What differs between the exact and the floating-point modes.
    type private Kit<'T> =
        { Field: Field<'T>
          /// The trace of the shown steps.
          Trace: Trace<'T>
          /// A trace that records nothing: eliminations whose steps are not shown (Aᵀ, the check of B's rank).
          Silent: Trace<'T>
          ShowSteps: bool
          Exact: bool
          /// Entries with Field.Score at most this are zero: 0 in exact mode, tolerance × max|x| in floating point.
          Cutoff: 'T[,] -> float
          /// RREF of x over its first coefficientColumns columns, recorded on the given trace (with steps on or
          /// off): the reduced matrix and its pivot columns. The cutoff is ignored in exact mode.
          Rref: Trace<'T> -> bool -> float -> int -> 'T[,] -> 'T[,] * int array
          OfInt: int -> 'T
          /// Exact mode with IntegerBasis: each column scaled to coprime integers. Otherwise unchanged.
          IntegerColumns: 'T[,] -> 'T[,]
          /// Whether IntegerColumns scales (exact mode with IntegerBasis): the steps then show each factor.
          Integer: bool
          /// Floating point: the SVD cross-check of a matrix of vectors (columns) whose elimination rank is given;
          /// with nearly also the near-dependence warning. Nothing in exact mode.
          Check: 'T[,] -> int -> bool -> unit
          /// What an output holds: floating point turns -0 into 0 (x + 0.0), so no output shows "-0"; exact unchanged.
          Clean: 'T[,] -> 'T[,] }

    let private columnsAt (x: 'T[,]) (indices: int array) =
        Array2D.init (x.GetLength 0) indices.Length (fun r j -> x[r,indices[j]])

    let private transpose (x: 'T[,]) = Array2D.init (x.GetLength 1) (x.GetLength 0) (fun r c -> x[c,r])

    /// Each column times the LCM of its denominators, divided by the GCD of the resulting integers: the shortest
    /// integer vector in the same direction (sign kept). A zero column stays zero.
    let integerColumns (x: Rational[,]) =
        let rows = x.GetLength 0
        let result = Array2D.copy x
        for j in 0 .. x.GetLength 1 - 1 do
            let mutable lcm = BigInteger.One
            for r in 0 .. rows - 1 do
                let d = x[r,j].Denominator
                if not d.IsOne then lcm <- lcm / BigInteger.GreatestCommonDivisor(lcm, d) * d
            let scaled = Array.init rows (fun r -> x[r,j].Numerator * (lcm / x[r,j].Denominator))
            let gcd = scaled |> Array.fold (fun g v -> BigInteger.GreatestCommonDivisor(g, v)) BigInteger.Zero
            if not gcd.IsZero then
                for r in 0 .. rows - 1 do result[r,j] <- Rational.Create(scaled[r] / gcd, BigInteger.One)
        result

    let private maxAbs (x: double[,]) =
        let mutable m = 0.0
        for v in Seq.cast<double> x do m <- max m (abs v)
        m

    /// Floating-point subspaces and extend-basis eliminate twice ([A | I] is twice as wide), so they have their own
    /// limit (SizeLimits.SubspaceAxis, 1,000 by default).
    let private wideBounds (limits: SizeLimits) (x: 'T[,]) =
        let axis = limits.SubspaceAxis
        if x.GetLength 0 > axis || x.GetLength 1 > axis then
            Limits.fail $"Dimensions exceed bounds ({axis} per axis, {int64 axis * int64 axis} cells)."

    let private oneBased (indices: int array) = Array.map ((+) 1) indices
    let private reading name space = { StepDetail.Empty with Reading = name; Space = space }
    let private freeColumns (pivots: int array) columns = [| 0 .. columns - 1 |] |> Array.filter (fun c -> not (Array.contains c pivots))

    /// How N(A) or N(Aᵀ) (variables x or y) is read off the RREF: one step per free variable set to 1, the others 0.
    /// afterVector runs after the step of each vector, counted from 0. Only with steps shown.
    let readNullSpace (trace: Trace<'T>) space variable (reduced: 'T[,]) (pivots: int array) columns (basis: 'T[,]) (afterVector: int -> unit) =
        let read (message: string) (data: 'T[,]) (detail: StepDetail) = trace.RecordDetail(message, data, StepKind.ReadBasis, 0, 0, null, 0, detail)
        let free = freeColumns pivots columns
        if free.Length = 0 then
            read $"No free variables: {space} = {{0}}" reduced { reading "zero-space" space with Pivots = oneBased pivots }
        else
            free |> Array.iteri (fun k f ->
                let settings = free |> Array.map (fun g -> $"{variable}{g + 1} = {(if g = f then 1 else 0)}") |> String.concat ", "
                let names = free |> Array.map (fun g -> $"{variable}{g + 1}") |> String.concat ", "
                let plural = if free.Length = 1 then "Free variable" else "Free variables"
                read $"{plural} {names}: {settings} gives {space} basis vector {k + 1}" (Array2D.init columns 1 (fun r _ -> basis[r,k]))
                     { reading "free-variable" space with Pivots = oneBased pivots; Free = oneBased free; FreeIndex = f + 1 }
                afterVector k)

    /// How independence is read off the RREF; first is the first vector of the null space, null for independent columns.
    let readIndependence (trace: Trace<'T>) (reduced: 'T[,]) (pivots: int array) columns (first: 'T[,]) =
        let read (message: string) (data: 'T[,]) (detail: StepDetail) = trace.RecordDetail(message, data, StepKind.ReadBasis, 0, 0, null, 0, detail)
        if isNull first then
            read "Every column is a pivot column: the vectors are linearly independent" reduced
                 { reading "independent" "coefficients" with Pivots = oneBased pivots }
        else
            let free = freeColumns pivots columns
            let settings = free |> Array.map (fun g -> $"x{g + 1} = {(if g = free[0] then 1 else 0)}") |> String.concat ", "
            read $"Column {free[0] + 1} is not a pivot column: {settings} gives the coefficients" first
                 { reading "dependent" "coefficients" with Pivots = oneBased pivots; Free = oneBased free; FreeIndex = free[0] + 1 }

    let private calculate (limits: SizeLimits) (kit: Kit<'T>)(operation: string) (a: Lazy<'T[,]>) (b: Lazy<'T[,]>) =
        let field = kit.Field
        let trace = kit.Trace
        let output name (x: 'T[,]) = Limits.output name field.Format field.Pretty (kit.Clean x)
        let count name value = output name (array2D [[kit.OfInt value]])
        let result status outputs = CalculationResult(outputs, trace.Steps, status, Nullable(), trace.Warnings)
        let rref (x: 'T[,]) coefficientColumns = kit.Rref trace kit.ShowSteps (kit.Cutoff x) coefficientColumns x
        let nullBasis reduced pivots columns = snd (Elimination.solutions field reduced pivots columns 0)
        let singleColumn (v: 'T[,]) =
            if v.GetLength 1 <> 1 then Limits.fail "The right-hand side must be a single column."
        /// Whether a row below the rank has a non-zero right-hand side: the system is inconsistent.
        let inconsistent (reduced: 'T[,]) (pivots: int array) coefficientColumns cutoff =
            seq { for r in pivots.Length .. reduced.GetLength 0 - 1 do
                      for c in coefficientColumns .. reduced.GetLength 1 - 1 -> field.Score reduced[r,c] > cutoff }
            |> Seq.exists id
        /// Asserts what the reading of RREF guarantees; a failure is a bug, never a result.
        let assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))
        // ---- The ReadBasis steps: how each output is read off the RREF (recorded only with steps shown). ----
        let read (message: string) (data: 'T[,]) split (detail: StepDetail) =
            if kit.ShowSteps then trace.RecordDetail(message, data, StepKind.ReadBasis, 0, 0, null, split, detail)
        let list (indices: int array) = indices |> Array.map string |> String.concat ", "
        let column (x: 'T[,]) j = Array.init (x.GetLength 0) (fun r -> x[r,j])
        /// With IntegerBasis, a step after a vector's reading with the factor that made it an integer vector (also
        /// when the factor is 1). asRow: the vector is a row (R(A)).
        let integerStep space number (original: 'T array) (scaled: 'T array) asRow =
            if kit.ShowSteps && kit.Integer then
                match Array.tryFindIndex (fun v -> field.Score v > 0.0) original with
                | Some r ->
                    let factor = field.Format (field.Divide scaled[r] original[r])
                    let data =
                        if asRow then Array2D.init 1 scaled.Length (fun _ c -> scaled[c])
                        else Array2D.init scaled.Length 1 (fun r _ -> scaled[r])
                    trace.RecordDetail($"{space} vector {number} scaled by {factor} to integer entries", data, StepKind.ReadBasis, 0, 0,
                                       factor, 0, { reading "integer" space with FreeIndex = number })
                | None -> ()
        /// N(A) or N(Aᵀ) (variables x or y): one step per free variable set to 1, the others 0, then its scaling.
        let readNull space variable (reduced: 'T[,]) (pivots: int array) columns (basis: 'T[,]) (scaled: 'T[,]) =
            if kit.ShowSteps then
                readNullSpace trace space variable reduced pivots columns basis (fun k ->
                    integerStep space (k + 1) (column basis k) (column scaled k) false)
        match operation with
        | "subspaces" ->
            let x = a.Value
            if not kit.Exact then wideBounds limits x
            let m, n = x.GetLength 0, x.GetLength 1
            let reduced, pivots = rref x n
            let rank = pivots.Length
            let nullSpace = nullBasis reduced pivots n
            let rowSpace = Array2D.init rank n (fun r c -> reduced[r,c])
            let scaledRows = rowSpace |> transpose |> kit.IntegerColumns |> transpose
            if rank = 0 then
                read "No pivot columns: C(A) = {0}" reduced 0 (reading "zero-space" "C(A)")
                read "No nonzero rows: R(A) = {0}" reduced 0 (reading "zero-space" "R(A)")
            else
                let p = oneBased pivots
                read $"Pivot columns {list p}: C(A) is columns {list p} of A" (columnsAt x pivots) 0
                     { reading "pivot-columns" "C(A)" with Pivots = p }
                let rows = [| 1 .. rank |]
                read $"Nonzero rows {list rows} of the RREF: R(A)" rowSpace 0 { reading "nonzero-rows" "R(A)" with Pivots = rows }
                for k in 0 .. rank - 1 do
                    integerStep "R(A)" (k + 1) (Array.init n (fun c -> rowSpace[k,c])) (Array.init n (fun c -> scaledRows[k,c])) true
            readNull "N(A)" "x" reduced pivots n nullSpace (kit.IntegerColumns nullSpace)
            // Aᵀ: two snapshots only (decision D6), so its RREF is shown however large A is.
            let t = transpose x
            trace.Record("Transpose", t)
            let reducedT, pivotsT = kit.Rref kit.Silent false (kit.Cutoff t) m t
            trace.Record("Transpose RREF", reducedT)
            if pivotsT.Length <> rank then
                if kit.Exact then assertion false "rank(Aᵀ) = rank(A)"
                else
                    Limits.fail ("A and its transpose have different ranks at this tolerance; the matrix is nearly rank deficient. "
                                 + "Adjust the tolerance or use exact mode.")
            let leftNullSpace = nullBasis reducedT pivotsT m
            readNull "N(Aᵀ)" "y" reducedT pivotsT m leftNullSpace (kit.IntegerColumns leftNullSpace)
            assertion (rank + nullSpace.GetLength 1 = n) "rank + nullity = n"
            assertion (rank + leftNullSpace.GetLength 1 = m) "rank + left nullity = m"
            kit.Check x rank false
            result "" [|
                count "rank" rank
                count "nullity" (n - rank)
                if rank > 0 then
                    output "C(A)" (columnsAt x pivots)
                    output "R(A)" scaledRows
                if rank < n then output "N(A)" (kit.IntegerColumns nullSpace)
                if rank < m then output "N(Aᵀ)" (kit.IntegerColumns leftNullSpace) |]
        | "null-space" ->
            let x = a.Value
            let n = x.GetLength 1
            let reduced, pivots = rref x n
            let basis = nullBasis reduced pivots n
            readNull "N(A)" "x" reduced pivots n basis (kit.IntegerColumns basis)
            assertion (pivots.Length + basis.GetLength 1 = n) "rank + nullity = n"
            kit.Check x pivots.Length false
            // N(A) = {0} has no basis to write: the nullity 0 says so.
            if basis.GetLength 1 = 0 then result "" [| count "nullity" 0 |]
            else result "" [| output "N(A)" (kit.IntegerColumns basis) |]
        | "independence" ->
            let x = a.Value
            let k = x.GetLength 1
            let reduced, pivots = rref x k
            kit.Check x pivots.Length true
            // The rank in both cases, so an independent result still has one output (CSV and TSV write it).
            let rank = count "rank" pivots.Length
            if pivots.Length = k then
                if kit.ShowSteps then readIndependence trace reduced pivots k null
                result "independent" [| rank |]
            else
                // The first null-space vector: the first non-pivot column as a combination of the pivot columns before it.
                let basis = nullBasis reduced pivots k
                let first = Array2D.init k 1 (fun r _ -> basis[r,0])
                let scaled = kit.IntegerColumns first
                if kit.ShowSteps then
                    readIndependence trace reduced pivots k first
                    integerStep "coefficients" 1 (column first 0) (column scaled 0) false
                result "dependent" [| rank; output "coefficients" scaled |]
        | "basis" ->
            let x = a.Value
            let _, pivots = rref x (x.GetLength 1)
            kit.Check x pivots.Length false
            if pivots.Length = 0 then result "" [| count "rank" 0 |]
            else
                let numbers = Array2D.init 1 pivots.Length (fun _ j -> kit.OfInt (pivots[j] + 1))
                let p = oneBased pivots
                read $"Pivot columns {list p}: the basis is columns {list p} of A" (columnsAt x pivots) 0
                     { reading "pivot-columns" "basis" with Pivots = p }
                result "" [| output "basis" (columnsAt x pivots); output "pivot-columns" numbers |]
        | "span" ->
            let x, v = a.Value, b.Value
            singleColumn v
            let k = x.GetLength 1
            let augmented = Elimination.augment x v
            let cutoff = kit.Cutoff augmented
            let reduced, pivots = kit.Rref trace kit.ShowSteps cutoff k augmented
            kit.Check x pivots.Length false
            if inconsistent reduced pivots k cutoff then
                read "The last column is a pivot column: v is not in the span" reduced k
                     { reading "not-in-span" "coefficients" with Pivots = oneBased pivots }
                result "not-in-span" [||]
            else
                if pivots.Length < k then trace.Warn("The coefficients are not unique (the vectors are dependent).")
                let particular, _ = Elimination.solutions field reduced pivots k 1
                read "The last column is not a pivot column: v is in the span; free variables 0 give the coefficients" particular 0
                     { reading "in-span" "coefficients" with Pivots = oneBased pivots }
                result "in-span" [| output "coefficients" particular |]
        | "extend-basis" ->
            let x = a.Value
            if not kit.Exact then wideBounds limits x
            let n, k = x.GetLength 0, x.GetLength 1
            let augmented = Elimination.augment x (Elimination.identity field n)
            let _, pivots = rref augmented (k + n)
            // A is independent exactly when each of its columns is a pivot column.
            if (pivots |> Array.filter (fun p -> p < k)).Length <> k then Limits.fail "The vectors must be linearly independent."
            assertion (pivots.Length = n) "[A | I] has rank n"
            kit.Check x k true
            let basis = columnsAt augmented pivots
            if kit.ShowSteps then
                let p = oneBased pivots
                let units = p |> Array.filter (fun c -> c > k) |> Array.map (fun c -> $"e{c - k}")
                let added = if units.Length = 0 then "no unit vectors" else String.concat ", " units
                let given = if k = 1 then "Column 1 is the vector" else $"Columns 1 to {k} are the vectors"
                read $"{given} and columns {k + 1} to {k + n} are e1 to e{n}; pivot columns {list p} add {added}"
                     basis 0 { reading "extend-basis" "basis" with Pivots = p; Count = k }
            result "" [| output "basis" basis |]
        | "coordinates" ->
            let x, v = a.Value, b.Value
            singleColumn v
            let k = x.GetLength 1
            let augmented = Elimination.augment x v
            let cutoff = kit.Cutoff augmented
            let reduced, pivots = kit.Rref trace kit.ShowSteps cutoff k augmented
            if pivots.Length <> k then Limits.fail "The vectors must be linearly independent."
            if inconsistent reduced pivots k cutoff then Limits.fail "The vector is not in the span of the basis."
            kit.Check x k true
            let coordinates, _ = Elimination.solutions field reduced pivots k 1
            read "Every column of B is a pivot column and the last column is not: [v]_B is the last column of the RREF" coordinates 0
                 { reading "coordinates" "[v]_B" with Pivots = oneBased pivots }
            result "" [| output "[v]_B" coordinates |]
        | "change-of-basis" ->
            // A holds the basis B and B the basis C (one vector per column): P = C⁻¹B from RREF([C | B]) = [I | P].
            let fromBasis, toBasis = a.Value, b.Value
            let n = fromBasis.GetLength 0
            let invalid () = Limits.fail "Both bases must be n × n and invertible."
            if fromBasis.GetLength 1 <> n || toBasis.GetLength 0 <> n || toBasis.GetLength 1 <> n then invalid ()
            let _, fromPivots = kit.Rref kit.Silent false (kit.Cutoff fromBasis) n fromBasis
            if fromPivots.Length <> n then invalid ()
            let reduced, pivots = rref (Elimination.augment toBasis fromBasis) n
            if pivots.Length <> n then invalid ()
            kit.Check toBasis n true
            kit.Check fromBasis n true
            let p = Elimination.slice n n n reduced
            read "RREF([C | B]) = [I | P]: P(B→C) is the right block" p 0 (reading "change-of-basis" "P(B→C)")
            result "" [| output "P(B→C)" p |]
        | _ -> Limits.fail "Unknown operation."

    /// The rank the singular values give at the tolerance (σᵢ > σ₁ × tolerance, as Numeric's rank) compared with
    /// the elimination's; with nearly, σ_min / σ_max < √tolerance warns that independent vectors are nearly dependent.
    let private svdCheck (trace: Trace<double>) tolerance (token: CancellationToken) (x: double[,]) rank nearly =
        let warn message = if not (Array.contains message trace.Warnings) then trace.Warn message
        let scale = maxAbs x
        if scale > 0.0 then
            token.ThrowIfCancellationRequested()
            let s = (DenseMatrix.OfArray x).Map(fun v -> v / scale).Svd(false).S
            token.ThrowIfCancellationRequested()
            let top = s[0]
            let svdRank = s |> Seq.filter (fun value -> value > top * tolerance) |> Seq.length
            if svdRank <> rank then
                warn "Elimination and SVD disagree on the rank at this tolerance; the matrix is nearly rank deficient."
            elif nearly && rank = x.GetLength 1 && s.Count = rank && s[s.Count - 1] < top * sqrt tolerance then
                warn "The vectors are nearly dependent at the selected tolerance."

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Mode with
        | ArithmeticMode.Exact ->
            let field = Elimination.rationalField
            let kit =
                { Field = field
                  Trace = Trace(field, request.ShowSteps, token)
                  Silent = Trace(field, false, token)
                  ShowSteps = request.ShowSteps
                  Exact = true
                  Cutoff = fun _ -> 0.0
                  Rref = fun trace showSteps _ columns x ->
                      let reduced, pivots, _ = Elimination.eliminate field trace showSteps token true columns x
                      reduced, pivots
                  OfInt = fun value -> Rational.Create(bigint value, BigInteger.One)
                  IntegerColumns = if request.IntegerBasis then integerColumns else id
                  Integer = request.IntegerBasis
                  Check = fun _ _ _ -> ()
                  Clean = id }
            calculate request.Limits kit request.Operation (lazy (Expression.readExact "A" token request.A)) (lazy (Expression.readExact "B" token request.B))
        | ArithmeticMode.Float ->
            let format v =
                if not (Double.IsFinite v) then Limits.fail "Arithmetic produced an out-of-range result."
                Limits.roundTrip v
            let field =
                { Zero = 0.0; One = 1.0; Add = (+); Subtract = (-); Multiply = (*); Divide = (/)
                  Score = abs; Format = format; Pretty = Limits.display request.Precision }
            let trace = Trace(field, request.ShowSteps, token)
            let kit =
                { Field = field
                  Trace = trace
                  Silent = Trace(field, false, token)
                  ShowSteps = request.ShowSteps
                  Exact = false
                  Cutoff = fun x -> request.Tolerance * maxAbs x
                  Rref = fun trace _ cutoff columns x ->
                      let reduced, pivots, _ = Elimination.reduce field trace true cutoff columns x
                      reduced, pivots
                  OfInt = double
                  IntegerColumns = id
                  Integer = false
                  Check = svdCheck trace request.Tolerance token
                  Clean = Array2D.map (fun v -> v + 0.0) }
            calculate request.Limits kit request.Operation
                (lazy (Expression.readFloat request.Limits "A" token request.A)) (lazy (Expression.readFloat request.Limits "B" token request.B))
        | _ -> Limits.fail "Unknown arithmetic mode."
