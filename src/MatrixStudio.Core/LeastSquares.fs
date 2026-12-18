namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra
open MathNet.Numerics.LinearAlgebra.Double

/// Exact least squares, the pseudoinverse and the projection matrix (v0.8.0 stage 2, report sections 3.2 and 3.3).
/// All three are rational (decision D6: 64 × 64). Least squares solves the normal equations AᵀAx = Aᵀb, which always
/// have a solution; when A has dependent columns the minimum-norm one, as floating point gives. The pseudoinverse
/// and the projection come from the full-rank factorization A = CF (C the pivot columns of A, F the nonzero rows of
/// its RREF): A⁺ = Fᵀ(FFᵀ)⁻¹(CᵀC)⁻¹Cᵀ and P = C(CᵀC)⁻¹Cᵀ. Every result is checked: Aᵀe = 0, the four Penrose
/// conditions, P² = P = Pᵀ and PA = A, on integers (each matrix times the LCM of its denominators).
module internal LeastSquares =
    /// The operations whose exact mode is here. projection-matrix (new in v0.8.0) has both modes here.
    let operations = [| "least-squares"; "pinv"; "projection-matrix" |]

    /// Asserts what the algorithms guarantee; a failure is a bug, never a result.
    let private assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))

    let private field = Elimination.rationalField

    let transpose (x: 'T[,]) = Array2D.init (x.GetLength 1) (x.GetLength 0) (fun i j -> x[j,i])

    /// The integer product of two integer matrices.
    let private integerProduct (token: CancellationToken) (x: BigInteger[,]) (y: BigInteger[,]) =
        let m, inner, n = x.GetLength 0, x.GetLength 1, y.GetLength 1
        let result = Array2D.zeroCreate<BigInteger> m n
        for i in 0 .. m - 1 do
            token.ThrowIfCancellationRequested()
            for t in 0 .. inner - 1 do
                let left = x[i,t]
                if not left.IsZero then
                    for j in 0 .. n - 1 do
                        let right = y[t,j]
                        if not right.IsZero then result[i,j] <- result[i,j] + left * right
        result

    /// x·y in ℚ through integers: (Lx·x)(Ly·y)/(Lx·Ly), one reduction per cell instead of one per product.
    let multiply (token: CancellationToken) (x: Rational[,]) (y: Rational[,]) =
        let xi, lx = Poly.toInteger x
        let yi, ly = Poly.toInteger y
        let d = lx * ly
        integerProduct token xi yi |> Array2D.map (fun v -> Rational.Create(v, d))

    /// The inverse of an invertible square matrix, without steps (fraction-free).
    let private invert (token: CancellationToken) (x: Rational[,]) =
        Elimination.invert field (Trace(field, false, token)) false token x

    /// A = CF: the RREF of A, its pivot columns, C (m × r) and F (r × n).
    let factorization (token: CancellationToken) (a: Rational[,]) =
        let m, n = a.GetLength 0, a.GetLength 1
        let rref, pivots, _ = Elimination.eliminate field (Trace(field, false, token)) false token true n a
        let r = pivots.Length
        rref, pivots, Array2D.init m r (fun i k -> a[i, pivots[k]]), Array2D.init r n (fun k j -> rref[k,j])

    /// Integers L·x with L the LCM of the denominators.
    let private integers (x: Rational[,]) = Poly.toInteger x

    let private sameIntegers (x: BigInteger[,]) (y: BigInteger[,]) =
        x.GetLength 0 = y.GetLength 0 && x.GetLength 1 = y.GetLength 1
        && seq { for i in 0 .. x.GetLength 0 - 1 do for j in 0 .. x.GetLength 1 - 1 -> x[i,j] = y[i,j] } |> Seq.forall id

    let private isSymmetric (x: BigInteger[,]) = sameIntegers x (transpose x)

    /// The four Penrose conditions AXA = A, XAX = X, (AX)ᵀ = AX, (XA)ᵀ = XA, on integers: with A = Ai/a and X = Xi/x,
    /// AXA = A is Ai·Xi·Ai = a·x·Ai, and XAX = X is Xi·Ai·Xi = a·x·Xi.
    let isPseudoinverse (token: CancellationToken) (a: Rational[,]) (x: Rational[,]) =
        let ai, la = integers a
        let xi, lx = integers x
        let ax = integerProduct token ai xi
        let xa = integerProduct token xi ai
        let scale (m: BigInteger[,]) = Array2D.map (fun v -> v * la * lx) m
        isSymmetric ax && isSymmetric xa
        && sameIntegers (integerProduct token ax ai) (scale ai)
        && sameIntegers (integerProduct token xa xi) (scale xi)

    /// P² = P, Pᵀ = P and PA = A, on integers: with P = Pi/p and A = Ai/a, Pi·Pi = p·Pi and Pi·Ai = p·Ai.
    let isProjection (token: CancellationToken) (a: Rational[,]) (p: Rational[,]) =
        let pi, lp = integers p
        let ai, _ = integers a
        isSymmetric pi
        && sameIntegers (integerProduct token pi pi) (Array2D.map (fun v -> v * lp) pi)
        && sameIntegers (integerProduct token pi ai) (Array2D.map (fun v -> v * lp) ai)

    let private output name (x: Rational[,]) = Limits.output name field.Format field.Pretty x

    let private detail reading = { StepDetail.Empty with Reading = reading }

    /// Steps only for A up to 256 cells; past that the first record gives the step limit warning, as elsewhere.
    let private startTrace (request: CalculationRequest) (token: CancellationToken) (a: Rational[,]) =
        let trace = Trace(field, request.ShowSteps, token)
        if request.ShowSteps && a.Length > 256 then trace.Record("A", a)
        trace

    /// The RREF and A = CF as steps: C for both, F only for pinv (P = C(CᵀC)⁻¹Cᵀ does not use it).
    let private recordFactors (trace: Trace<Rational>) (rref: Rational[,]) (pivots: int[]) (c: Rational[,]) (f: Rational[,] option) =
        if trace.CanRecord then
            let shown = pivots |> Array.map (fun p -> p + 1)
            let list = shown |> Array.map string |> String.concat ", "
            let text = if pivots.Length = 0 then "none" else list
            trace.RecordDetail($"RREF of A: pivot columns {text}, rank {pivots.Length}", rref, StepKind.FullRank, 0, 0, null, 0,
                               { detail "rref" with Pivots = shown; Count = pivots.Length })
            if pivots.Length > 0 then
                trace.RecordDetail($"C: the pivot columns {list} of A", c, StepKind.FullRank, 0, 0, null, 0, { detail "C" with Pivots = shown })
                f |> Option.iter (fun f -> trace.RecordDetail("F: the nonzero rows of the RREF, A = CF", f, StepKind.FullRank, 0, 0, null, 0, detail "F"))

    /// Exact pinv up to 64 × 64: A⁺ (n × m), "result" as in floating point; the zero matrix for rank 0.
    let private pseudoinverse (request: CalculationRequest) (token: CancellationToken) =
        let a = Expression.readExact "A" token request.A
        let m, n = a.GetLength 0, a.GetLength 1
        let trace = startTrace request token a
        let rref, pivots, c, f = factorization token a
        recordFactors trace rref pivots c (Some f)
        let x =
            if pivots.Length = 0 then Array2D.create n m Rational.Zero
            else
                let ct = transpose c
                let gi = invert token (multiply token ct c)
                let hi = invert token (multiply token f (transpose f))
                if trace.CanRecord then
                    trace.RecordDetail("(CᵀC)⁻¹", gi, StepKind.FullRank, 0, 0, null, 0, detail "inverse-C")
                    trace.RecordDetail("(FFᵀ)⁻¹", hi, StepKind.FullRank, 0, 0, null, 0, detail "inverse-F")
                multiply token (transpose f) (multiply token hi (multiply token gi ct))
        assertion (isPseudoinverse token a x) "the Penrose conditions"
        if trace.CanRecord then
            let text = if pivots.Length = 0 then "A = 0, so A⁺ = 0 (n × m)" else "A⁺ = Fᵀ(FFᵀ)⁻¹(CᵀC)⁻¹Cᵀ"
            trace.RecordDetail(text, x, StepKind.FullRank, 0, 0, null, 0, { detail "pinv" with Count = pivots.Length })
        CalculationResult([| output "result" x |], trace.Steps, "", Nullable(), trace.Warnings)

    /// Exact projection-matrix up to 64 × 64: P (m × m), the orthogonal projection onto C(A); 0 for rank 0.
    let private projection (request: CalculationRequest) (token: CancellationToken) =
        let a = Expression.readExact "A" token request.A
        let m = a.GetLength 0
        let trace = startTrace request token a
        let rref, pivots, c, _ = factorization token a
        recordFactors trace rref pivots c None
        let p =
            if pivots.Length = 0 then Array2D.create m m Rational.Zero
            else
                let ct = transpose c
                let gi = invert token (multiply token ct c)
                if trace.CanRecord then trace.RecordDetail("(CᵀC)⁻¹", gi, StepKind.FullRank, 0, 0, null, 0, detail "inverse-C")
                multiply token c (multiply token gi ct)
        assertion (isProjection token a p) "P² = P = Pᵀ and PA = A"
        if trace.CanRecord then
            let text = if pivots.Length = 0 then "A = 0, so P = 0 (m × m)" else "P = C(CᵀC)⁻¹Cᵀ, the projection onto C(A)"
            trace.RecordDetail(text, p, StepKind.FullRank, 0, 0, null, 0, { detail "P" with Count = pivots.Length })
        CalculationResult([| output "P" p |], trace.Steps, "", Nullable(), trace.Warnings)

    /// Exact least-squares up to 64 × 64. Outputs: solution x̂ (n × k), p = Ax̂ (m × k, the projection of b onto
    /// C(A)), e = b − p (m × k) and ‖e‖² (1 × k). Status "least-squares", as in floating point. Steps: [AᵀA | Aᵀb], its
    /// elimination (the textbook steps of rref), the minimum-norm correction when AᵀA is singular, then p and e.
    let private solve (request: CalculationRequest) (token: CancellationToken) =
        let a = Expression.readExact "A" token request.A
        let b = Expression.readExact "B" token request.B
        let m, n, k = a.GetLength 0, a.GetLength 1, b.GetLength 1
        if b.GetLength 0 <> m then Limits.fail "A and B must have the same number of rows."
        let trace = startTrace request token a
        let at = transpose a
        let normal = Elimination.augment (multiply token at a) (multiply token at b)
        // RecordDetail does not look at the step limit, so every record here asks CanRecord first.
        let showElimination = trace.CanRecord
        if showElimination then
            // No snapshot: the elimination's "Start" right after shows [AᵀA | Aᵀb], with the bar.
            trace.RecordDetail("Normal equations AᵀAx = Aᵀb: [AᵀA | Aᵀb]", Array2D.zeroCreate 0 0, StepKind.LeastSquares, 0, 0, null, 0, detail "normal")
        // Without steps, a trace of its own: the fast path would otherwise record "Start".
        let eliminationTrace = if showElimination then trace else Trace(field, false, token)
        let rref, pivots, _ = Elimination.eliminate field eliminationTrace showElimination token true n normal
        // AᵀAx = Aᵀb always has a solution: no pivot in the right-hand side, zero rows below the pivots.
        assertion (pivots |> Array.forall (fun p -> p < n)) "the normal equations are consistent"
        assertion (seq { for r in pivots.Length .. n - 1 do for j in n .. n + k - 1 -> rref[r,j].IsZero } |> Seq.forall id)
                  "the normal equations are consistent"
        let x0, basis = Elimination.solutions field rref pivots n k
        let x =
            if basis.GetLength 1 = 0 then x0
            else
                // The solutions are x₀ + N(A)·t; the shortest is the one orthogonal to N(A) = N(AᵀA).
                let bt = transpose basis
                let correction = multiply token basis (multiply token (invert token (multiply token bt basis)) (multiply token bt x0))
                let x = Array2D.init n k (fun i j -> Rational.Subtract(x0[i,j], correction[i,j]))
                assertion (multiply token bt x |> Seq.cast<Rational> |> Seq.forall (fun v -> v.IsZero)) "x̂ is orthogonal to N(A)"
                if trace.CanRecord then
                    let free = [| 0 .. n - 1 |] |> Array.filter (fun c -> not (Array.contains c pivots)) |> Array.map (fun c -> c + 1)
                    let names = free |> Array.map (fun c -> $"x{c}") |> String.concat ", "
                    let record text snapshot reading = trace.RecordDetail(text, snapshot, StepKind.LeastSquares, 0, 0, null, 0, { detail reading with Free = free })
                    record $"AᵀA is singular: x₀, the solution with {names} set to 0" x0 "particular"
                    record "N: a basis of N(A) = N(AᵀA), one column for each free variable" basis "null-space"
                    record "x̂ = x₀ − N(NᵀN)⁻¹Nᵀx₀, the solution orthogonal to N(A)" x "minimum-norm"
                x
        let p = multiply token a x
        let e = Array2D.init m k (fun i j -> Rational.Subtract(b[i,j], p[i,j]))
        assertion (multiply token at e |> Seq.cast<Rational> |> Seq.forall (fun v -> v.IsZero)) "Aᵀe = 0"
        let squares = Array2D.init 1 k (fun _ j -> Seq.fold (fun s i -> Rational.Add(s, Rational.Multiply(e[i,j], e[i,j]))) Rational.Zero (seq { 0 .. m - 1 }))
        if trace.CanRecord then
            trace.RecordDetail("p = Ax̂, the projection of b onto C(A)", p, StepKind.LeastSquares, 0, 0, null, 0, detail "projection")
            let lengths = Array.init k (fun j -> string squares[0,j])
            let list = String.concat ", " lengths
            trace.RecordDetail($"e = b − p, ‖e‖² = {list}; Aᵀe = 0", e, StepKind.LeastSquares, 0, 0, null, 0,
                               { detail "error" with Terminal = lengths })
        let outputs = [| output "solution" x; output "p" p; output "e" e; output "‖e‖²" squares |]
        CalculationResult(outputs, trace.Steps, "least-squares", Nullable(), trace.Warnings)

    let exact (request: CalculationRequest) (token: CancellationToken) =
        match request.Operation with
        | "least-squares" -> solve request token
        | "pinv" -> pseudoinverse request token
        | "projection-matrix" -> projection request token
        | _ -> Limits.fail "Unknown operation."

    /// Floating-point projection-matrix: U_r·U_rᵀ from the SVD, r the rank at the tolerance (singular values above
    /// tolerance · σ₁, as rank and pinv count them). No steps; the relative residual is that of PA = A.
    let private floating (request: CalculationRequest) (token: CancellationToken) =
        let data = Expression.readFloat request.Limits "A" token request.A
        let m, n = data.GetLength 0, data.GetLength 1
        Limits.dimensions request.Limits false m m
        Limits.dimensions request.Limits false n n
        let a = DenseMatrix.OfArray data :> Matrix<double>
        let scale = a.Enumerate() |> Seq.fold (fun s v -> max s (abs v)) 0.0
        let normalized = if scale = 0.0 then a else a.Map(fun v -> v / scale)
        let svd = normalized.Svd(true)
        token.ThrowIfCancellationRequested()
        let cutoff = svd.S[0] * request.Tolerance
        let r = svd.S |> Seq.filter (fun s -> s > cutoff) |> Seq.length
        let u = svd.U.SubMatrix(0, m, 0, r)
        let p = if r = 0 then DenseMatrix.Create(m, m, 0.0) :> Matrix<double> else u.TransposeAndMultiply u
        token.ThrowIfCancellationRequested()
        let residual =
            let expected = normalized.FrobeniusNorm()
            let error = (p * normalized - normalized).FrobeniusNorm()
            if expected = 0.0 then error else error / expected
        let warnings = if not (Double.IsFinite residual) || residual > 100.0 * request.Tolerance then [| "Relative residual exceeds the requested tolerance." |] else [||]
        let format v =
            if not (Double.IsFinite v) then Limits.fail "Arithmetic produced an out-of-range result."
            Limits.roundTrip v
        let shown = Limits.output "P" format (Limits.display request.Precision) (p.ToArray())
        CalculationResult([| shown |], [||], "", (if Double.IsFinite residual then Nullable(residual) else Nullable()), warnings)

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Mode with
        | ArithmeticMode.Exact -> exact request token
        | ArithmeticMode.Float -> floating request token
        | _ -> Limits.fail "Unknown arithmetic mode."
