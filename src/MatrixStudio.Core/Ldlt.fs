namespace MatrixStudio.Core

open System
open System.Collections.Generic
open System.Numerics
open System.Threading

/// LDLᵀ and exact Cholesky (v0.8.0 stage 3, report section 3.4), both on the congruence of quadratic-form
/// (QuadraticForm.diagonalize). ldlt allows only symmetric swaps (decision D9): PᵀAP = LDLᵀ, L unit lower triangular,
/// D diagonal, all rational (D6: 64 × 64). Cholesky A = LLᵀ needs A positive definite, where no swap is needed:
/// A = MDMᵀ and L = M√D, so column k of L is √dₖ times a rational vector (D2; 32 × 32). Floating-point Cholesky
/// stays in Numeric, unchanged.
module internal Ldlt =
    /// The operations whose exact mode is here (ldlt has no other).
    let operations = [| "ldlt"; "cholesky" |]

    /// The most rows of exact Cholesky (decision D6: results with radicals).
    let choleskyOrder = 32

    /// The pivot sets ldlt tries before it gives up (each costs one Schur complement).
    let searchLimit = 4096

    let private field = Elimination.rationalField

    /// Asserts what the algorithms guarantee; a failure is a bug, never a result.
    let private assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))

    let private same (a: Rational) (b: Rational) = a.Numerator = b.Numerator && a.Denominator = b.Denominator

    let private symmetric (a: Rational[,]) =
        let n = a.GetLength 0
        seq { for i in 0 .. n - 1 do for j in 0 .. i - 1 -> same a[i,j] a[j,i] } |> Seq.forall id

    let private detail reading = { StepDetail.Empty with Reading = reading }

    let notSymmetric = "LDLᵀ requires a symmetric matrix: A is not symmetric. quadratic-form uses its symmetric part (A + Aᵀ)/2."

    let impossible =
        "A has no LDLᵀ factorization with symmetric row and column swaps: in every order, elimination reaches a zero pivot " +
        "with a nonzero entry below it. quadratic-form diagonalizes A by congruence (PᵀAP = D), adding rows where swaps are not enough."

    /// The search stopped: it neither found an order nor showed that none exists, so A may still have one.
    let undecided =
        $"The search for an order of the pivots stopped at its limit ({searchLimit} pivot sets) without deciding whether A has an " +
        "LDLᵀ factorization with symmetric row and column swaps; it may still have one. " +
        "quadratic-form diagonalizes A by congruence (PᵀAP = D), adding rows where swaps are not enough."

    type private Order =
        | Found of int list
        | Impossible
        | Undecided

    /// An order of the rows and columns such that elimination of PᵀAP never meets a zero pivot with a nonzero entry below
    /// it. Depth first on the Schur complement s of the indices taken so far:
    /// - the first index left with a zero row is taken where it stands (d = 0; it never changes again);
    /// - otherwise only the connected block of the first index left is tried (an elimination changes nothing outside
    ///   its block, so some solution, if any, takes its next pivot there), its nonzero diagonal entries in their order
    ///   in A. A block with a zero diagonal has no pivot: no order works.
    /// So P = I whenever elimination without swaps works. s depends only on the set taken, not on the order, so a set
    /// that failed is not tried again. The first pivot met is not always right: in [[1,1,−1],[1,1,−2],[−1,−2,1]]
    /// pivot 1 leaves [[0,−1],[−1,0]], pivot 2 works.
    /// The answer is fixed: the first order that these rules reach (nothing depends on hashing or timing), so the same
    /// A always gives the same P. It is not always the lexicographically first order of all: trying the other blocks too
    /// would multiply the work by every independent block. limit: the pivot sets tried before giving up.
    let internal pivotOrderWithin (limit: int) (token: CancellationToken) (a: Rational[,]) =
        let n = a.GetLength 0
        let bit i = 1UL <<< i
        let failed = HashSet<uint64>()
        let mutable expanded = 0
        let rec search (s: Rational[,]) (taken: uint64) =
            token.ThrowIfCancellationRequested()
            let left = [ for i in 0 .. n - 1 do if (taken &&& bit i) = 0UL then yield i ]
            match left with
            | [] -> Found []
            | first :: _ when left |> List.forall (fun j -> s[first,j].IsZero) ->
                match search s (taken ||| bit first) with
                | Found order -> Found (first :: order)
                | other -> other
            | first :: _ ->
                // The block of first: the indices left that nonzero entries of s connect to it.
                let block = HashSet<int>([ first ])
                let pending = Stack<int>([ first ])
                while pending.Count > 0 do
                    let i = pending.Pop()
                    for j in left do
                        if not (block.Contains j) && not s[i,j].IsZero then
                            block.Add j |> ignore
                            pending.Push j
                let rec next candidates =
                    match candidates with
                    | [] -> Impossible
                    | i :: rest ->
                        let set = taken ||| bit i
                        if failed.Contains set then next rest
                        elif expanded >= limit then Undecided
                        else
                            expanded <- expanded + 1
                            let t = Array2D.copy s
                            for r in left do
                                if r <> i && not s[r,i].IsZero then
                                    let f = Rational.Divide(s[r,i], s[i,i])
                                    for c in left do
                                        if c <> i && not s[i,c].IsZero then t[r,c] <- Rational.Subtract(t[r,c], Rational.Multiply(f, s[i,c]))
                            match search t set with
                            | Found order -> Found (i :: order)
                            | Impossible ->
                                failed.Add set |> ignore
                                next rest
                            | Undecided -> Undecided
                next (left |> List.filter (fun i -> block.Contains i && not s[i,i].IsZero))
        match search a 0UL with
        | Found order -> Ok (Array.ofList order)
        | Impossible -> Error impossible
        | Undecided -> Error undecided

    let private pivotOrder token a = pivotOrderWithin searchLimit token a

    /// The congruence of a matrix that needs no swap (PᵀAP after pivotOrder, or a positive-definite A), the
    /// "Eliminate" of QuadraticForm.diagonalize alone: Rᵣ ← Rᵣ − f·Rₖ, Cᵣ ← Cᵣ − f·Cₖ. A zero pivot is left where it
    /// is (diagonalize would swap it with a later nonzero diagonal entry even when its row is zero). M unit lower
    /// triangular with the multiples, D, and each elimination with the matrix after it (only when steps are shown).
    /// None when a zero pivot has a nonzero entry below it.
    let private eliminate (token: CancellationToken) shown (b: Rational[,]) =
        let n = b.GetLength 0
        let a = Array2D.copy b
        let m = Elimination.identity field n
        let changes = ResizeArray<int * int * Rational * Rational[,]>()
        let mutable stuck = false
        for k in 0 .. n - 1 do
            token.ThrowIfCancellationRequested()
            if stuck then ()
            elif a[k,k].IsZero then
                if seq { k + 1 .. n - 1 } |> Seq.exists (fun r -> not a[r,k].IsZero) then stuck <- true
            else
                for r in k + 1 .. n - 1 do
                    if not a[r,k].IsZero then
                        let f = Rational.Divide(a[r,k], a[k,k])
                        for c in 0 .. n - 1 do
                            if not a[k,c].IsZero then a[r,c] <- Rational.Subtract(a[r,c], Rational.Multiply(f, a[k,c]))
                        for t in 0 .. n - 1 do
                            if not a[t,k].IsZero then a[t,r] <- Rational.Subtract(a[t,r], Rational.Multiply(f, a[t,k]))
                        m[r,k] <- f
                        if shown then changes.Add((r, k, f, Array2D.copy a))
        if stuck then None else Some (m, Array.init n (fun i -> a[i,i]), changes)

    /// Whether B = LDLᵀ, entry by entry in ℚ, the lower half (both sides are symmetric). Entry by entry because the
    /// columns of L have different denominators (leading minors): one common integer scale makes the products slow.
    let private isLdl (token: CancellationToken) (b: Rational[,]) (l: Rational[,]) (d: Rational[]) =
        let n = b.GetLength 0
        let ld = Array2D.init n n (fun i k -> if k > i || l[i,k].IsZero || d[k].IsZero then Rational.Zero else Rational.Multiply(l[i,k], d[k]))
        seq { for i in 0 .. n - 1 do
                  token.ThrowIfCancellationRequested()
                  for j in 0 .. i ->
                      let mutable sum = Rational.Zero
                      for k in 0 .. j do
                          if not ld[i,k].IsZero && not l[j,k].IsZero then sum <- Rational.Add(sum, Rational.Multiply(ld[i,k], l[j,k]))
                      same sum b[i,j] }
        |> Seq.forall id

    /// The congruence steps of quadratic-form (StepKind.Congruence, "eliminate"), cells as format writes them.
    let private recordEliminations (trace: Trace<'T>) (format: Rational -> 'T) (changes: ResizeArray<int * int * Rational * Rational[,]>) =
        for r, k, f, after in changes do
            if trace.CanRecord then
                let f = field.Format f
                trace.RecordDetail($"R{r + 1} ← R{r + 1} − ({f}) × R{k + 1}, C{r + 1} ← C{r + 1} − ({f}) × C{k + 1}", Array2D.map format after,
                                   StepKind.Congruence, r + 1, k + 1, f, 0, detail "eliminate")

    let private output name (x: Rational[,]) = Limits.output name field.Format field.Pretty x

    /// Exact ldlt up to 64 × 64: P, L and D (n × n) with PᵀAP = LDLᵀ.
    let private ldlt (request: CalculationRequest) (token: CancellationToken) =
        let a = Expression.readExact "A" token request.A
        let n = a.GetLength 0
        Limits.square n (a.GetLength 1)
        if not (symmetric a) then Limits.fail notSymmetric
        let trace = Trace(field, request.ShowSteps, token)
        // Past 256 cells the first snapshot gives the step limit warning and nothing more is recorded.
        if request.ShowSteps && a.Length > 256 then trace.Record("A", a)
        let shown = trace.CanRecord
        // Without swaps first (P = I); the search only when that meets a zero pivot with a nonzero entry below it.
        let order, b, (l, diagonal, changes) =
            match eliminate token shown a with
            | Some factors -> Array.init n id, a, factors
            | None ->
                let order = match pivotOrder token a with Ok order -> order | Error message -> Limits.fail message
                let b = Array2D.init n n (fun i j -> a[order[i], order[j]])
                match eliminate token shown b with
                | Some factors -> order, b, factors
                | None -> raise (InvalidOperationException("Internal check failed: PᵀAP has no zero pivot with a nonzero entry below it."))
        let reordered = order |> Array.indexed |> Array.exists (fun (i, o) -> i <> o)
        let p = Array2D.init n n (fun i j -> if order[j] = i then Rational.One else Rational.Zero)
        let d = Array2D.init n n (fun i j -> if i = j then diagonal[i] else Rational.Zero)
        assertion (isLdl token b l diagonal) "PᵀAP = LDLᵀ"
        if shown then
            if reordered then
                let list = order |> Array.map (fun i -> string (i + 1)) |> String.concat ", "
                trace.RecordDetail($"PᵀAP: the rows and columns of A in the order {list}, so that no zero pivot has a nonzero entry below it",
                                   b, StepKind.SymmetricFactor, 0, 0, null, 0, { detail "order" with Pivots = order |> Array.map (fun i -> i + 1) })
            recordEliminations trace id changes
            if trace.CanRecord then
                let equation = if reordered then "PᵀAP = LDLᵀ" else "A = LDLᵀ"
                trace.RecordDetail($"L: unit lower triangular, lᵣₖ the multiples of the steps above; {equation}", l, StepKind.SymmetricFactor,
                                   0, 0, null, 0, { detail "L" with Count = (if reordered then 1 else 0) })
        CalculationResult([| output "P" p; output "L" l; output "D" d |], trace.Steps, "", Nullable(), trace.Warnings)

    /// Why A has no Cholesky factorization, from the inertia of the congruence (decision D9: point to quadratic-form).
    let notPositiveDefinite plus minus zero =
        let inertia = $"n₊ = {plus}, n₋ = {minus}, n₀ = {zero}"
        let reason =
            match plus, minus, zero with
            | _, 0, _ -> $"A is positive semidefinite but singular ({inertia}). ldlt factors it as PᵀAP = LDLᵀ; quadratic-form gives its inertia."
            // −A is positive (semi)definite: its pivots never need a swap that does not work, so ldlt always succeeds.
            | 0, _, 0 -> $"A is negative definite ({inertia}). ldlt factors it as PᵀAP = LDLᵀ; quadratic-form gives its inertia and standard form."
            | 0, _, _ -> $"A is negative semidefinite ({inertia}). ldlt factors it as PᵀAP = LDLᵀ; quadratic-form gives its inertia and standard form."
            | _ -> $"A is indefinite ({inertia}). ldlt factors it as PᵀAP = LDLᵀ when symmetric swaps are enough; quadratic-form gives its inertia and standard form."
        "Cholesky requires a symmetric positive-definite matrix: " + reason

    /// Exact cholesky up to 32 × 32: L (n × n, lower triangular, lₖₖ > 0) with A = LLᵀ; "L" as in floating point.
    let private cholesky (request: CalculationRequest) (token: CancellationToken) =
        let a = Expression.readExact "A" token request.A
        let n = a.GetLength 0
        Limits.square n (a.GetLength 1)
        if n > choleskyOrder then Limits.fail $"Exact Cholesky supports at most {choleskyOrder} rows and {choleskyOrder} columns."
        if not (symmetric a) then Limits.fail "Cholesky requires a symmetric positive-definite matrix: A is not symmetric."
        // The congruence decides (swaps and additions allowed): A is positive definite exactly when every d > 0, and
        // then no pivot is ever 0, so the same congruence without swaps gives A = MDMᵀ.
        let congruence = QuadraticForm.diagonalize token false (fun _ _ -> ()) a
        let count sign = congruence.Diagonal |> Array.filter (fun v -> v.Numerator.Sign = sign) |> Array.length
        let plus, minus, zero = count 1, count -1, count 0
        if plus < n then Limits.fail (notPositiveDefinite plus minus zero)
        let trace = Trace(Orthogonal.textField, request.ShowSteps, token)
        if request.ShowSteps && a.Length > 256 then trace.Record("A", Array2D.map field.Format a)
        let shown = trace.CanRecord
        let m, diagonal, changes =
            match eliminate token shown a with
            | Some factors -> factors
            | None -> raise (InvalidOperationException("Internal check failed: a positive-definite matrix has no zero pivot."))
        let roots = diagonal |> Array.map Surd.sqrt
        let zero = Surd.ofRational Rational.Zero
        let l = Array2D.init n n (fun i k -> if i < k then zero else Surd.scale m[i,k] roots[k])
        // LLᵀ = A from the cells written: the nonzero cells of a column share their √m.
        let entry i j =
            let mutable sum = Rational.Zero
            for k in 0 .. min i j do
                let x, y = l[i,k], l[j,k]
                if not x.C.IsZero && not y.C.IsZero then
                    assertion (x.M = y.M) "a column of L has one radical"
                    sum <- Rational.Add(sum, Rational.Multiply(Rational.Multiply(x.C, y.C), Rational.Create(x.M, BigInteger.One)))
            sum
        assertion (seq { for i in 0 .. n - 1 do
                             token.ThrowIfCancellationRequested()
                             for j in 0 .. i -> same (entry i j) a[i,j] } |> Seq.forall id) "LLᵀ = A"
        if shown then
            recordEliminations trace field.Format changes
            if trace.CanRecord then
                trace.RecordDetail("M: unit lower triangular, mᵣₖ the multiples of the steps above; A = MDMᵀ, all dₖ > 0",
                                   Array2D.map field.Format m, StepKind.SymmetricFactor, 0, 0, null, 0, detail "unit")
            if trace.CanRecord then
                let texts = roots |> Array.map Surd.format
                let list = texts |> Array.mapi (fun k v -> $"√d{k + 1} = {v}") |> String.concat ", "
                trace.RecordDetail($"L = M√D: column k of M times √dₖ; {list}", Array2D.map Surd.format l, StepKind.SymmetricFactor,
                                   0, 0, null, 0, { detail "cholesky" with Terminal = texts })
        CalculationResult([| Orthogonal.surdOutput "L" l |], trace.Steps, "", Nullable(), trace.Warnings)

    let exact (request: CalculationRequest) (token: CancellationToken) =
        match request.Operation with
        | "ldlt" -> ldlt request token
        | "cholesky" -> cholesky request token
        | _ -> Limits.fail "Unknown operation."
