namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra
open MathNet.Numerics.LinearAlgebra.Double

/// The quadratic form q(x) = xᵀAx (v0.7.0, report section 2.3): its inertia, signature and definiteness. Exact mode
/// diagonalizes by congruence (completing the square), PᵀAP = diag(D), and gives the leading principal minors too;
/// floating point counts the signs of the eigenvalues. Only the symmetric part (A + Aᵀ)/2 matters for q (decision D6).
/// (Quadratic itself is the type of a + b√d in Radical.fs.)
module internal QuadraticForm =
    let operations = [| "quadratic-form" |]

    /// Up to this order the inertia is checked against the signs of p(λ) (decision D5).
    let descartesOrder = 32

    let private notSymmetric = "A is not symmetric; the quadratic form uses (A + Aᵀ)/2."

    /// Asserts what the algorithms guarantee; a failure is a bug, never a result.
    let private assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))

    /// One pair of symmetric row and column operations, 0-based.
    type Change =
        /// Rₖ ↔ Rⱼ, Cₖ ↔ Cⱼ.
        | Swap of k: int * j: int
        /// Rₖ ← Rₖ + Rⱼ, Cₖ ← Cₖ + Cⱼ.
        | Add of k: int * j: int
        /// Rᵣ ← Rᵣ − f·Rₖ, Cᵣ ← Cᵣ − f·Cₖ.
        | Eliminate of r: int * k: int * f: Rational

    /// PᵀSP = diag(Diagonal). Inverse is P⁻¹ (null unless asked for). The first Regular leading principal minors are
    /// the products d₁…dₖ: until there, no swap or addition changed the leading blocks.
    type Congruence = { Diagonal: Rational[]; P: Rational[,]; Inverse: Rational[,]; Regular: int }

    /// Diagonalizes a symmetric matrix by congruence. A zero pivot is swapped with the next non-zero diagonal entry;
    /// when all of those are zero but S[k,j] ≠ 0, row and column j are added to k, which makes the pivot 2·S[k,j].
    /// observe gets each change and the matrix after it. Not public: v0.8.0 builds ldlt on it (decision D8).
    let diagonalize (token: CancellationToken) withInverse (observe: Change -> Rational[,] -> unit) (s: Rational[,]) =
        let n = s.GetLength 0
        let a = Array2D.copy s
        let p = Elimination.identity Elimination.rationalField n
        let inverse = if withInverse then Array2D.copy p else null
        let mutable regular = n
        let swapRows (m: Rational[,]) i j =
            for c in 0 .. n - 1 do
                let held = m[i,c]
                m[i,c] <- m[j,c]
                m[j,c] <- held
        let swapColumns (m: Rational[,]) i j =
            for r in 0 .. n - 1 do
                let held = m[r,i]
                m[r,i] <- m[r,j]
                m[r,j] <- held
        /// Row (column) target ← target + f · source.
        let addRow (m: Rational[,]) target f source =
            for c in 0 .. n - 1 do
                if not m[source,c].IsZero then m[target,c] <- Rational.Add(m[target,c], Rational.Multiply(f, m[source,c]))
        let addColumn (m: Rational[,]) target f source =
            for r in 0 .. n - 1 do
                if not m[r,source].IsZero then m[r,target] <- Rational.Add(m[r,target], Rational.Multiply(f, m[r,source]))
        let negative f = Rational.Subtract(Rational.Zero, f)
        for k in 0 .. n - 1 do
            token.ThrowIfCancellationRequested()
            if a[k,k].IsZero then
                let later = seq { k + 1 .. n - 1 }
                match later |> Seq.tryFind (fun j -> not a[j,j].IsZero) with
                | Some j ->
                    regular <- min regular k
                    swapRows a k j
                    swapColumns a k j
                    swapColumns p k j
                    if withInverse then swapRows inverse k j
                    observe (Swap(k, j)) a
                | None ->
                    match later |> Seq.tryFind (fun j -> not a[k,j].IsZero) with
                    | Some j ->
                        regular <- min regular k
                        addRow a k Rational.One j
                        addColumn a k Rational.One j
                        addColumn p k Rational.One j
                        if withInverse then addRow inverse j (negative Rational.One) k
                        observe (Add(k, j)) a
                    | None -> ()   // row and column k are zero: d = 0, and so are all later leading minors
            if not a[k,k].IsZero then
                for r in k + 1 .. n - 1 do
                    if not a[r,k].IsZero then
                        token.ThrowIfCancellationRequested()
                        let f = Rational.Divide(a[r,k], a[k,k])
                        addRow a r (negative f) k
                        addColumn a r (negative f) k
                        addColumn p r (negative f) k
                        if withInverse then addRow inverse k f r
                        observe (Eliminate(r, k, f)) a
        { Diagonal = Array.init n (fun i -> a[i,i]); P = p; Inverse = inverse; Regular = regular }

    /// Whether PᵀSP = diag(d), on integers (each column of P times the LCM of its denominators).
    let private isCongruence (token: CancellationToken) (s: Rational[,]) (c: Congruence) =
        let n = s.GetLength 0
        let integers, l = Poly.toInteger s
        let scales =
            Array.init n (fun j ->
                let mutable lcm = BigInteger.One
                for i in 0 .. n - 1 do
                    let d = c.P[i,j].Denominator
                    if not d.IsOne then lcm <- lcm / BigInteger.GreatestCommonDivisor(lcm, d) * d
                lcm)
        let p = Array2D.init n n (fun i j -> c.P[i,j].Numerator * (scales[j] / c.P[i,j].Denominator))
        let dot (f: int -> BigInteger) (g: int -> BigInteger) =
            let mutable sum = BigInteger.Zero
            for t in 0 .. n - 1 do
                let left = f t
                if not left.IsZero then sum <- sum + left * g t
            sum
        let product =
            Array2D.init n n (fun i j ->
                if j = 0 then token.ThrowIfCancellationRequested()
                dot (fun t -> p[t,j]) (fun t -> integers[i,t]))
        seq { for i in 0 .. n - 1 do
                  token.ThrowIfCancellationRequested()
                  for j in i .. n - 1 do
                      let value = dot (fun t -> p[t,i]) (fun t -> product[t,j])
                      if i <> j then value.IsZero
                      else
                          let d = c.Diagonal[i]
                          value * d.Denominator = d.Numerator * l * scales[i] * scales[i] }
        |> Seq.forall id

    /// Δ₁ … Δₙ, the determinants of the leading blocks: products of D while the congruence left the blocks alone,
    /// 0 where it had to swap or add, and a determinant each after that.
    let leadingMinors (token: CancellationToken) (s: Rational[,]) (c: Congruence) =
        let n = s.GetLength 0
        let minors = Array.create n Rational.Zero
        let mutable product = Rational.One
        for k in 0 .. c.Regular - 1 do
            product <- Rational.Multiply(product, c.Diagonal[k])
            minors[k] <- product
        for k in c.Regular + 1 .. n - 1 do
            token.ThrowIfCancellationRequested()
            minors[k] <- Eigen.determinant token (Array2D.init (k + 1) (k + 1) (fun i j -> s[i,j]))
        minors

    /// (n₊, n₋, n₀) from p(λ) by Descartes' rule of signs, which counts exactly when every root is real.
    let inertiaByDescartes (p: BigInteger[]) =
        let n = p.Length - 1
        let variations (c: BigInteger[]) =
            c |> Array.filter (fun v -> not v.IsZero) |> Array.pairwise |> Array.filter (fun (x, y) -> x.Sign <> y.Sign) |> Array.length
        let zero = p |> Array.rev |> Array.takeWhile (fun v -> v.IsZero) |> Array.length
        variations p, variations (p |> Array.mapi (fun i v -> if (n - i) % 2 = 1 then -v else v)), zero

    let private status (plus, minus, zero) =
        match plus, minus, zero with
        | 0, 0, _ -> "zero"
        | _, 0, 0 -> "positive-definite"
        | _, 0, _ -> "positive-semidefinite"
        | 0, _, 0 -> "negative-definite"
        | 0, _, _ -> "negative-semidefinite"
        | _ -> "indefinite"

    /// The outputs both modes share: inertia (1 × 3) and signature.
    let private countOutputs (plus: int, minus: int, zero: int) =
        let text name (cells: string array) = ResultMatrix(name, [| cells |], [| cells |], false)
        [| text "inertia" [| string plus; string minus; string zero |]; text "signature" [| string (plus - minus) |] |]

    let private exact (request: CalculationRequest) (token: CancellationToken) =
        let field = Elimination.rationalField
        let x = Expression.readExact "A" token request.A
        let n = x.GetLength 0
        Limits.square n (x.GetLength 1)
        let trace = Trace(field, request.ShowSteps, token)
        let same (a: Rational) (b: Rational) = a.Numerator = b.Numerator && a.Denominator = b.Denominator
        let symmetric = seq { for i in 0 .. n - 1 do for j in 0 .. i - 1 -> same x[i,j] x[j,i] } |> Seq.forall id
        if not symmetric then trace.Warn notSymmetric
        let two = Rational.Create(2I, BigInteger.One)
        let s = if symmetric then x else Array2D.init n n (fun i j -> Rational.Divide(Rational.Add(x[i,j], x[j,i]), two))
        // Steps only where a snapshot fits (n ≤ 16); beyond, the first Record adds the step limit warning.
        let shown = request.ShowSteps && s.Length <= 256
        let detail reading = { StepDetail.Empty with Reading = reading; Count = if symmetric then 0 else 1 }
        // The minors come first in the steps but need the congruence, so its steps wait in this list.
        let changes = ResizeArray<Change * Rational[,]>()
        let congruence = diagonalize token shown (fun change a -> if shown then changes.Add(change, Array2D.copy a)) s
        assertion (isCongruence token s congruence) "P^T A P = D"
        let d = congruence.Diagonal
        let count sign = d |> Array.filter (fun v -> v.Numerator.Sign = sign) |> Array.length
        let inertia = count 1, count -1, count 0
        if n <= descartesOrder then
            // Past 16,384 bits there is no p(λ) to compare with; the congruence is verified in any case.
            let polynomial =
                try
                    let _, _, integers = Poly.characteristic token s
                    Some integers
                with :? ArgumentException -> None
            polynomial |> Option.iter (fun p -> assertion (inertiaByDescartes p = inertia) "the inertia equals the signs of p(λ)")
        let minors = leadingMinors token s congruence
        let name = if symmetric then "A" else "S"
        if request.ShowSteps then
            let texts = minors |> Array.map string
            let verdict =
                if minors |> Array.forall (fun v -> v.Numerator.Sign > 0) then "positive-definite"
                elif minors |> Array.indexed |> Array.forall (fun (i, v) -> v.Numerator.Sign = (if i % 2 = 0 then -1 else 1)) then "negative-definite"
                else "undecided"
            let conclusion =
                match verdict with
                | "positive-definite" -> "all positive, so positive definite (Sylvester)"
                | "negative-definite" -> "alternating signs from −, so negative definite (Sylvester)"
                | _ -> "neither positive nor negative definite, the congruence decides"
            let list = texts |> Array.mapi (fun i v -> $"Δ{i + 1} = {v}") |> String.concat ", "
            let head = if symmetric then "Leading principal minors" else "S = (A + Aᵀ)/2, leading principal minors"
            // A symmetric A is the input, already shown. Past 256 cells s itself gives the step limit warning.
            let snapshot = if shown && symmetric then Array2D.zeroCreate 0 0 else s
            trace.RecordDetail($"{head}: {list}; {conclusion}", snapshot, StepKind.Congruence, 0, 0, null, 0,
                               { detail "minors" with Value = verdict; Terminal = texts })
        if shown then
            for change, after in changes do
                match change with
                | Swap (k, j) ->
                    trace.RecordDetail($"R{k + 1} ↔ R{j + 1}, C{k + 1} ↔ C{j + 1}", after, StepKind.Congruence, k + 1, j + 1, null, 0, detail "swap")
                | Add (k, j) ->
                    trace.RecordDetail($"R{k + 1} ← R{k + 1} + R{j + 1}, C{k + 1} ← C{k + 1} + C{j + 1}", after, StepKind.Congruence,
                                       k + 1, j + 1, null, 0, detail "add")
                | Eliminate (r, k, f) ->
                    let f = string f
                    trace.RecordDetail($"R{r + 1} ← R{r + 1} − ({f}) × R{k + 1}, C{r + 1} ← C{r + 1} − ({f}) × C{k + 1}", after,
                                       StepKind.Congruence, r + 1, k + 1, f, 0, detail "eliminate")
            // y = P⁻¹x completes the squares: q = Σ dᵢyᵢ².
            let cells = d |> Array.map string
            let rows = Array.init n (fun i -> Array.init n (fun j -> string congruence.Inverse[i,j]))
            let forms = rows |> Array.mapi (fun i row -> $"y_{i + 1} = {ExactFormat.LinearForm(row)}") |> String.concat ", "
            let normal = ExactFormat.NormalForm cells
            trace.RecordDetail($"With P of the result, x = Py: Pᵀ{name}P = D, q = {ExactFormat.StandardForm(cells, false)}; {forms}; normal form {normal}",
                               Array2D.zeroCreate 0 0, StepKind.Congruence, 0, 0, null, 0,
                               { detail "standard-form" with Element = String.concat " " cells; Terminal = rows |> Array.map (String.concat " ") })
        let column name (values: Rational[]) = Limits.output name field.Format field.Pretty (Array2D.init n 1 (fun i _ -> values[i]))
        let outputs =
            Array.append (countOutputs inertia)
                [| column "Δ" minors; column "D" d; Limits.output "P" field.Format field.Pretty congruence.P |]
        CalculationResult(outputs, trace.Steps, status inertia, Nullable(), trace.Warnings)

    /// The signs of the eigenvalues of (A + Aᵀ)/2. |λ| ≤ tolerance · max|λ| counts as zero, as rank does with the
    /// singular values. No steps, as floating-point eigen.
    let private floating (request: CalculationRequest) (token: CancellationToken) =
        let data = Expression.readFloat request.Limits "A" token request.A
        let n = data.GetLength 0
        Limits.square n (data.GetLength 1)
        let warnings = ResizeArray<string>()
        let mutable scale = 0.0
        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do scale <- max scale (abs data[i,j])
        if scale = 0.0 then scale <- 1.0
        // Scaled to max|aᵢⱼ| = 1, so nothing overflows. Asymmetry is measured as cholesky does.
        let mutable asymmetry, size = 0.0, 0.0
        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do
                let v, t = data[i,j] / scale, data[j,i] / scale
                asymmetry <- asymmetry + (v - t) * (v - t)
                size <- size + v * v
        if sqrt asymmetry > request.Tolerance * sqrt size then warnings.Add notSymmetric
        let s = DenseMatrix.Create(n, n, Func<int,int,double>(fun i j -> (data[i,j] / scale + data[j,i] / scale) / 2.0)) :> Matrix<double>
        token.ThrowIfCancellationRequested()
        let evd = s.Evd(Symmetricity.Symmetric)
        token.ThrowIfCancellationRequested()
        let values = Array.init n (fun i -> evd.EigenValues[i].Real)
        let residual =
            let v = evd.EigenVectors
            let scaled = v.MapIndexed(fun _ c value -> value * values[c])
            let norm = s.FrobeniusNorm()
            let error = (s * v - scaled).FrobeniusNorm()
            if norm = 0.0 then error else error / norm
        let largest = values |> Array.fold (fun m v -> max m (abs v)) 0.0
        let cutoff = request.Tolerance * largest
        let isZero v = abs v <= cutoff
        if largest > 0.0 && values |> Array.exists (fun v -> abs v > cutoff / 100.0 && abs v <= cutoff * 100.0) then
            warnings.Add "Some eigenvalues are close to the tolerance; whether they count as zero, and so the result, depends on it."
        if not (Double.IsFinite residual) || residual > 100.0 * request.Tolerance then
            warnings.Add "Relative residual exceeds the requested tolerance."
        let count test = values |> Array.filter test |> Array.length
        let inertia = count (fun v -> not (isZero v) && v > 0.0), count (fun v -> not (isZero v) && v < 0.0), count isZero
        let format v =
            if not (Double.IsFinite v) then Limits.fail "Arithmetic produced an out-of-range result."
            Limits.roundTrip v
        // From largest to smallest, as exact eigen lists them.
        let sorted = values |> Array.map (fun v -> v * scale + 0.0) |> Array.sortDescending
        let eigenvalues = Limits.output "λ" format (Limits.display request.Precision) (Array2D.init n 1 (fun i _ -> sorted[i]))
        let reported = if Double.IsFinite residual then Nullable(residual) else Nullable()
        CalculationResult(Array.append (countOutputs inertia) [| eigenvalues |], [||], status inertia, reported, warnings.ToArray())

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Mode with
        | ArithmeticMode.Exact -> exact request token
        | ArithmeticMode.Float -> floating request token
        | _ -> Limits.fail "Unknown arithmetic mode."
