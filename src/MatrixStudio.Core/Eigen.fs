namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra.Double

/// The characteristic polynomial and exact eigenvalues (v0.6.0, report sections 2.2–2.4). Stage 1: char-poly in
/// both modes. Stage 2: the eigenvalues (spectrum). Stage 3: exact eigen (eigenspaces, multiplicities,
/// diagonalization). Floating-point eigen stays in Numeric.run, unchanged (D8).
module internal Eigen =
    let operations = [| "char-poly"; "eigen"; "min-poly"; "jordan" |]

    /// The largest char-poly order in both modes (decision D4).
    let charPolyOrder = 64

    /// Above this order the exact Cayley–Hamilton check p(A) = 0 is skipped at run time (risk R4: 2.7–12 s at 64);
    /// the tests cover the larger orders.
    let cayleyHamiltonOrder = 32

    /// Asserts what the algorithms guarantee; a failure is a bug, never a result.
    let private assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))

    let private orderCheck (x: 'T[,]) =
        Limits.square (x.GetLength 0) (x.GetLength 1)
        if x.GetLength 0 > charPolyOrder then
            Limits.fail $"The characteristic polynomial supports at most {charPolyOrder} × {charPolyOrder} matrices."

    /// det(A) of a square rational matrix: Bareiss, or the textbook elimination past 16,384 bits.
    let determinant (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        match Elimination.fractionFree false n token x with
        | Some state -> Elimination.fractionFreeDeterminant state n
        | None ->
            let field = Elimination.rationalField
            let m, pivots, swaps = Elimination.reduce field (Trace(field, false, token)) false 0.0 n x
            if pivots.Length <> n then Rational.Zero
            else
                let sign = Rational.Create((if swaps % 2 = 0 then BigInteger.One else BigInteger.MinusOne), BigInteger.One)
                [ 0 .. n - 1 ] |> List.fold (fun product i -> Rational.Multiply(product, m[i,i])) sign

    /// p(λ) = det(λI − A) with its checks: −c₁ = tr(A), (−1)ⁿcₙ = det(A) and, for n ≤ 32, p(A) = 0 exactly.
    let exactCharacteristic (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let coefficients, la, integers = Poly.characteristic token x
        let mutable trace = Rational.Zero
        for i in 0 .. n - 1 do trace <- Rational.Add(trace, x[i,i])
        assertion (Rational.Add(trace, coefficients[1]).IsZero) "-c1 = tr(A)"
        let det = determinant token x
        let last = if n % 2 = 0 then coefficients[n] else Rational.Subtract(Rational.Zero, coefficients[n])
        assertion (Rational.Subtract(last, det).IsZero) "(-1)^n cn = det(A)"
        if n <= cayleyHamiltonOrder then assertion (Poly.vanishesAt token la integers) "p(A) = 0 (Cayley-Hamilton)"
        coefficients, la, integers

    /// An eigenvalue with an exact form (decision D1 (B)): rational, or a root of an irreducible quadratic factor.
    type Eigenvalue =
        | RationalValue of Rational
        | RadicalValue of Quadratic

    /// A factor of p(λ) left unsplit ("未分解的因式"): monic in λ, with its multiplicity in p(λ), whether it is
    /// known to be irreducible (degree 3 without rational roots; a larger one may still factor) and approximations
    /// of its roots (λ≈), sorted as D11 (empty when they are not finite), each with a proven bound on its distance
    /// to a root (Errors, +∞ when none could be proven: see certify).
    type Unresolved = { Factor: Rational[]; Multiplicity: int; Irreducible: bool; Roots: Complex[]; Errors: float[] }

    /// p(λ) split as far as decision D1 (B) goes: the exact eigenvalues with their algebraic multiplicities, sorted
    /// (D11), and the unsplit factors. Σ multiplicity·degree = n.
    type Spectrum = { Polynomial: Rational[]; Values: (Eigenvalue * int)[]; Unresolved: Unresolved[] }

    /// The value text of an eigenvalue: "3", "-1/2", "(1+√5)/2", "1-2i".
    let valueText value =
        match value with
        | RationalValue r -> string r
        | RadicalValue q -> Radical.format q

    let private toReal value =
        match value with
        | RationalValue r -> Some { Radical.R = r; Radical.S = Rational.Zero; Radical.Root = BigInteger.One }
        | RadicalValue q when q.D.Sign > 0 -> Some { Radical.R = q.A; Radical.S = q.B; Radical.Root = q.D }
        | RadicalValue _ -> None

    /// D11: real values from large to small, then complex ones by real part (large to small), then by the size of
    /// the imaginary part (large to small, so that conjugates stay next to each other), the positive one first.
    let compareValues x y =
        match toReal x, toReal y with
        | Some a, Some b -> -(Radical.compareReal a b)
        | Some _, None -> -1
        | None, Some _ -> 1
        | None, None ->
            match x, y with
            | RadicalValue p, RadicalValue q ->
                let real = (Rational.Subtract(p.A, q.A)).Numerator.Sign
                if real <> 0 then -real
                else
                    let size (v: Quadratic) = Rational.Multiply(Rational.Multiply(v.B, v.B), Rational.Create(BigInteger.Abs v.D, BigInteger.One))
                    let imaginary = (Rational.Subtract(size p, size q)).Numerator.Sign
                    if imaginary <> 0 then -imaginary else -(p.B.Numerator.Sign - q.B.Numerator.Sign)
            | _ -> 0

    /// The same order for approximations.
    let compareApproximations (x: Complex) (y: Complex) =
        let real (z: Complex) = abs z.Imaginary <= 1e-12 * (1.0 + abs z.Real)
        match real x, real y with
        | true, true -> compare y.Real x.Real
        | true, false -> -1
        | false, true -> 1
        | false, false ->
            if x.Real <> y.Real then compare y.Real x.Real
            elif abs x.Imaginary <> abs y.Imaginary then compare (abs y.Imaginary) (abs x.Imaginary)
            else compare y.Imaginary x.Imaginary

    /// The k-th coefficient of a factor of p_LA(μ) divided by Lᵏ: the factor in λ = μ/L, monic.
    let private unscale (q: BigInteger[]) (l: BigInteger) =
        let mutable power = BigInteger.One
        q |> Array.mapi (fun k c ->
            if k > 0 then power <- power * l
            Rational.Create(c, power))

    /// The two roots of μ² + bμ + c (no rational roots) in λ = μ/L: (−b ± k√d)/(2L) with b² − 4c = k²d.
    let private quadraticRoots (q: BigInteger[]) (l: BigInteger) =
        let b, c = q[1], q[2]
        let k, d = Poly.squareFreeInteger (b * b - 4I * c)
        assertion (not d.IsOne && not d.IsZero) "an irreducible quadratic factor"
        let a = Rational.Create(-b, 2I * l)
        let s = Rational.Create(k, 2I * l)
        [ Radical.create d a s; Radical.create d a (Rational.Subtract(Rational.Zero, s)) ]

    /// Floating-point eigenvalues of A (Math.NET Evd), the source of every approximation: A is far better
    /// conditioned than its characteristic polynomial (the roots of a degree-32 polynomial with nearby roots are
    /// lost in double precision, while the eigenvalues of A are not). Empty when A does not fit in doubles.
    let floatEigenvalues (x: Rational[,]) =
        let a = Array2D.map Radical.toDouble x
        if a |> Seq.cast<double> |> Seq.forall Double.IsFinite then
            DenseMatrix.OfArray(a).Evd().EigenValues.ToArray()
            |> Array.filter (fun z -> Double.IsFinite z.Real && Double.IsFinite z.Imaginary)
        else [||]

    /// ln|q(z)| for a polynomial with integer coefficients at a double z, exactly: z = (X + iY)/2^E with Gaussian
    /// integer X + iY, so 2^(E·d)·q(z) = Σ cₖ (X + iY)^(d−k) 2^(E·k) is a Gaussian integer (Horner, no rounding and
    /// no bit limit: d ≤ 32 and doubles keep the sizes to a few thousand bits). −∞ when z is a root.
    let private logAbsAt (c: BigInteger[]) (z: Complex) =
        let split (v: double) =
            if v = 0.0 then BigInteger.Zero, Int32.MaxValue
            else
                let bits = BitConverter.DoubleToInt64Bits v
                let exponent = int ((bits >>> 52) &&& 0x7FFL)
                let mantissa = bits &&& 0xFFFFFFFFFFFFFL
                let m, e = if exponent = 0 then mantissa, -1074 else (mantissa ||| (1L <<< 52)), exponent - 1075
                BigInteger(if v < 0.0 then -m else m), e
        let mx, ex = split z.Real
        let my, ey = split z.Imaginary
        let low = min ex ey
        let e = if low = Int32.MaxValue then 0 else max 0 (-low)
        let lift (m: BigInteger) (k: int) = if m.IsZero then m else m <<< (k + e)
        let x, y = lift mx ex, lift my ey
        let d = c.Length - 1
        let mutable re = c[0]
        let mutable im = BigInteger.Zero
        for k in 1 .. d do
            let r = re * x - im * y
            let i = re * y + im * x
            re <- r + (c[k] <<< (e * k))
            im <- i
        let size = re * re + im * im
        if size.IsZero then Double.NegativeInfinity
        else 0.5 * BigInteger.Log size - double (e * d) * Math.Log 2.0

    /// Proven error bounds for approximations z₁…z_d of the d roots of a monic square-free q (Smith 1970): every
    /// root lies in the union of the disks |z − zᵢ| ≤ d·|q(zᵢ)| / Π_{j≠i}|zᵢ − zⱼ|, and a connected group of k disks
    /// holds exactly k roots. q(zᵢ) is exact (logAbsAt); the rest is double arithmetic with a margin. A disk apart
    /// from the others gives its radius; a group gives each of its centres the sum of the group's diameters. The
    /// approximations are first polished by Newton's method on q in double precision; the polished set is kept
    /// when its largest bound is smaller. Bounds are +∞ when two approximations coincide or q(z) is not finite.
    let certify (q: Rational[]) (roots: Complex[]) =
        let d = q.Length - 1
        if roots.Length <> d || d < 1 then roots, Array.create roots.Length Double.PositiveInfinity
        else
            let lcm = q |> Array.fold (fun l c -> l / BigInteger.GreatestCommonDivisor(l, c.Denominator) * c.Denominator) BigInteger.One
            let integers = q |> Array.map (fun c -> c.Numerator * (lcm / c.Denominator))
            let logLcm = BigInteger.Log lcm
            let bounds (z: Complex[]) =
                let radius =
                    z |> Array.mapi (fun i zi ->
                        let mutable log = Math.Log(double d) + logAbsAt integers zi - logLcm
                        for j in 0 .. d - 1 do
                            if j <> i then log <- log - Math.Log(Complex.Abs(zi - z[j]))
                        let r = Math.Exp log * (1.0 + 1e-9)
                        if Double.IsNaN r then Double.PositiveInfinity else r)
                // Groups of overlapping disks (union-find over the pairs).
                let group = Array.init d id
                let rec find i = if group[i] = i then i else find group[i]
                for i in 0 .. d - 1 do
                    for j in i + 1 .. d - 1 do
                        if not (Complex.Abs(z[i] - z[j]) > radius[i] + radius[j]) then group[find i] <- find j
                let size = Array.init d (fun i -> Array.init d id |> Array.filter (fun j -> find j = find i) |> Array.sumBy (fun j -> 2.0 * radius[j]))
                Array.init d (fun i ->
                    if Array.init d id |> Array.exists (fun j -> j <> i && find j = find i) then size[i] else radius[i])
            let coefficients = q |> Array.map (fun c -> Complex(Radical.toDouble c, 0.0))
            let newton (z: Complex) =
                let mutable z = z
                for _ in 1 .. 4 do
                    let mutable value = Complex.Zero
                    let mutable slope = Complex.Zero
                    for c in coefficients do
                        slope <- slope * z + value
                        value <- value * z + c
                    if slope <> Complex.Zero then
                        let next = z - value / slope
                        if Double.IsFinite next.Real && Double.IsFinite next.Imaginary then z <- next
                z
            let original = bounds roots
            let polished = roots |> Array.map newton
            let improved = bounds polished
            if Array.max improved < Array.max original then polished, improved else roots, original

    /// The roots of each unsplit factor from the eigenvalues of A: take away, for each exact value with
    /// multiplicity m, the m nearest approximations; give each one left to the factor where it has the smallest
    /// relative residual |q(z)| / Σ|qₖ||z|ᵏ; a factor of multiplicity m gets m approximations of each root: they are
    /// grouped (m nearest) and averaged. A factor whose count does not come out right falls back to the roots of
    /// its companion matrix (Poly.approximateRoots), and to none if those are not finite.
    let private assignRoots (approximations: Complex[]) (values: (Eigenvalue * int) seq) (factors: (Rational[] * int) list) =
        let pool = ResizeArray<Complex>(approximations)
        let nearest (target: Complex) (from: ResizeArray<Complex>) =
            let mutable best = 0
            for i in 1 .. from.Count - 1 do
                if Complex.Abs(from[i] - target) < Complex.Abs(from[best] - target) then best <- i
            best
        for value, m in values do
            let target =
                match value with
                | RationalValue r -> Complex(Radical.toDouble r, 0.0)
                | RadicalValue q -> Radical.toComplex q
            for _ in 1 .. m do
                if pool.Count > 0 then pool.RemoveAt(nearest target pool)
        let residual (q: Rational[]) (z: Complex) =
            let mutable value = Complex.Zero
            let mutable size = 0.0
            for c in q do
                value <- value * z + Complex(Radical.toDouble c, 0.0)
                size <- size * Complex.Abs z + abs (Radical.toDouble c)
            if size = 0.0 then 0.0 else Complex.Abs value / size
        let groups = factors |> List.map (fun _ -> ResizeArray<Complex>()) |> Array.ofList
        let factorArray = Array.ofList factors
        for z in pool do
            let best = factorArray |> Array.mapi (fun i (q, _) -> i, residual q z) |> Array.minBy snd |> fst
            groups[best].Add z
        factorArray |> Array.mapi (fun i (q, m) ->
            let degree = q.Length - 1
            let assigned = groups[i]
            let roots =
                if assigned.Count = degree * m then
                    let left = ResizeArray<Complex>(assigned)
                    [| while left.Count > 0 do
                        let first = left[0]
                        left.RemoveAt 0
                        let mutable sum = first
                        for _ in 2 .. m do
                            let k = nearest first left
                            sum <- sum + left[k]
                            left.RemoveAt k
                        yield sum / Complex(double m, 0.0) |]
                else Poly.approximateRoots q
            let finite = roots |> Array.filter (fun z -> Double.IsFinite z.Real && Double.IsFinite z.Imaginary)
            if finite.Length = degree then Array.sortWith compareApproximations finite else [||])

    /// The spectrum of a square rational matrix (report 2.3): p_LA by Berkowitz; its square-free parts (a modular
    /// test, else Yun's decomposition, limited to limit bits: risk R2); the integer roots of each part by p-adic
    /// lifting (complete); quadratic factors (a remaining degree 2 at once, from degree 4 on from pairs of
    /// approximate roots, each verified by exact division); the rest unsplit. approximate gives approximations of
    /// the eigenvalues of A (floatEigenvalues; tests pass poor ones). Cancellable between steps.
    let spectrumWith limit (approximate: Rational[,] -> Complex[]) (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let polynomial, la, integers = exactCharacteristic token x
        let _, l = Poly.toInteger x
        let approximations = approximate x
        let scale = Complex(Radical.toDouble (Rational.Create(l, BigInteger.One)), 0.0)
        let mutable bound = BigInteger.One
        for i in 0 .. n - 1 do
            let mutable row = BigInteger.Zero
            for j in 0 .. n - 1 do row <- row + BigInteger.Abs la[i,j]
            bound <- BigInteger.Max(bound, row)
        // λ = 0 as often as λ divides p.
        let mutable f = integers
        let mutable zeros = 0
        while f.Length > 1 && f[f.Length - 1].IsZero do
            f <- f[.. f.Length - 2]
            zeros <- zeros + 1
        let parts =
            try Poly.squareFreeParts limit token f
            with Poly.TooLarge ->
                Limits.fail "The characteristic polynomial could not be split into square-free factors within 16,384 bits."
        let values = ResizeArray<Eigenvalue * int>()
        let unresolved = ResizeArray<Unresolved>()
        // One d per field: d is square-free (Poly.squareFreeInteger), but a huge d could keep the square of a large
        // prime. Two d with d·e a perfect square name the same field ℚ(√d) = ℚ(√e): write √d = (√(de)/e)·√e.
        let fields = ResizeArray<BigInteger>()
        let canonical (v: Quadratic) =
            match fields |> Seq.tryFind (fun e -> e = v.D || (let r = Poly.isqrt (v.D * e) in (v.D * e).Sign > 0 && r * r = v.D * e)) with
            | Some e when e = v.D -> v
            | Some e -> Radical.create e v.A (Rational.Multiply(v.B, Rational.Create(Poly.isqrt (v.D * e), e)))
            | None ->
                fields.Add v.D
                v
        if zeros > 0 then values.Add(RationalValue Rational.Zero, zeros)
        for s, multiplicity in parts do
            token.ThrowIfCancellationRequested()
            let mutable rest = s
            for r in Poly.integerRoots token s bound do
                let quotient, remainder = Poly.syntheticDivision rest r
                assertion remainder.IsZero "an integer root divides its factor"
                rest <- quotient
                values.Add(RationalValue (Rational.Create(r, l)), multiplicity)
            let quadratics, left =
                if rest.Length = 3 then [| rest |], [| BigInteger.One |]
                elif rest.Length >= 5 then
                    // The roots of p_LA are L times the eigenvalues; without approximations of A, those of the factor.
                    let roots =
                        if approximations.Length = n then approximations |> Array.map (fun z -> z * scale)
                        else Poly.approximateRoots (rest |> Array.map (fun c -> Rational.Create(c, BigInteger.One)))
                    Poly.quadraticFactors token rest roots
                else [||], rest
            for q in quadratics do
                for root in quadraticRoots q l do values.Add(RadicalValue (canonical root), multiplicity)
            if left.Length > 1 then
                unresolved.Add { Factor = unscale left l; Multiplicity = multiplicity; Irreducible = left.Length <= 4; Roots = [||]; Errors = [||] }
        let unresolved =
            if unresolved.Count = 0 then unresolved.ToArray()
            else
                let roots = assignRoots approximations values [ for u in unresolved -> u.Factor, u.Multiplicity ]
                unresolved.ToArray() |> Array.mapi (fun i u ->
                    token.ThrowIfCancellationRequested()
                    let polished, errors = certify u.Factor roots[i]
                    let order = Array.init polished.Length id |> Array.sortWith (fun a b -> compareApproximations polished[a] polished[b])
                    { u with Roots = order |> Array.map (fun k -> polished[k]); Errors = order |> Array.map (fun k -> errors[k]) })
        let degree = (values |> Seq.sumBy snd) + (unresolved |> Seq.sumBy (fun u -> u.Multiplicity * (u.Factor.Length - 1)))
        assertion (degree = n) "the multiplicities add up to n"
        { Polynomial = polynomial
          Values = values.ToArray() |> Array.sortWith (fun (x, _) (y, _) -> compareValues x y)
          Unresolved = unresolved }

    let spectrum token x = spectrumWith Poly.bitLimit floatEigenvalues token x

    /// The output p(λ): one row of coefficients, highest power first. Not reusable as a matrix.
    let private polynomialOutput (cells: string array) (display: string array) =
        ResultMatrix("p(λ)", [| cells |], [| display |], false)

    // ---- Exact eigen (stage 3, report 2.4) ----

    /// The largest order of exact eigen (decision D4).
    let eigenOrder = 32

    /// An eigenspace basis (columns) over ℚ or over the ℚ(√d) of its eigenvalue.
    type Basis =
        | RationalBasis of Rational[,]
        | RadicalBasis of Quadratic[,]

    let private columns basis =
        match basis with
        | RationalBasis b -> b.GetLength 1
        | RadicalBasis b -> b.GetLength 1

    let private cellTexts basis =
        match basis with
        | RationalBasis b -> Array2D.map string b
        | RadicalBasis b -> Array2D.map Radical.format b

    /// One eigenspace N(A − λI) over a field, with its steps (shown or not, on the eigenspace's own trace): the
    /// snapshot A − λI (ReadBasis "shift", Space "E{number}"), the elimination to RREF (Bareiss for ℚ, textbook
    /// with steps shown or in ℚ(√d)), then, as Spaces reads N(A), one reading per free variable (set to 1, the
    /// others 0) and, with the integer option, the factor of each vector. Returns the basis before and after
    /// scaling.
    let private eigenspace (field: Field<'T>) (trace: Trace<'T>) (eliminate: Trace<'T> -> 'T[,] -> 'T[,] * int[])
                           (scale: 'T[,] -> 'T[,]) showSteps integer number (lambdaText: string) (m: 'T[,]) =
        let n = m.GetLength 0
        let space = $"E{number}"
        trace.RecordDetail($"{space}: A − λ{number}I with λ{number} = {lambdaText}", m, StepKind.ReadBasis, 0, 0, null, 0,
                           { StepDetail.Empty with Reading = "shift"; Space = space; Value = lambdaText; FreeIndex = number })
        let reduced, pivots = eliminate trace m
        let basis = snd (Elimination.solutions field reduced pivots n 0)
        let scaled = scale basis
        // The RREF and the readings on a trace of their own, so a long elimination that reaches the trace's 150
        // snapshots never takes them away (EigenSteps.assemble drops the RREF again when every row operation shows).
        let readings = Trace(field, showSteps, trace.Token)
        // Not CanRecord: A − λI past 256 cells is left out, but the readings (n × 1) still fit.
        if showSteps then
            readings.RecordDetail($"{space}: RREF of A − λ{number}I", reduced, StepKind.ReadBasis, 0, 0, null, 0,
                                  { StepDetail.Empty with Reading = "rref"; Space = space; FreeIndex = number })
            let trace = readings
            let oneBased (indices: int array) = Array.map ((+) 1) indices
            let free = [| 0 .. n - 1 |] |> Array.filter (fun c -> not (Array.contains c pivots))
            let column (x: 'T[,]) j = Array2D.init n 1 (fun r _ -> x[r,j])
            free |> Array.iteri (fun k f ->
                let settings = free |> Array.map (fun g -> $"x{g + 1} = {(if g = f then 1 else 0)}") |> String.concat ", "
                let names = free |> Array.map (fun g -> $"x{g + 1}") |> String.concat ", "
                let plural = if free.Length = 1 then "Free variable" else "Free variables"
                trace.RecordDetail($"{plural} {names}: {settings} gives {space} basis vector {k + 1}", column basis k,
                                   StepKind.ReadBasis, 0, 0, null, 0,
                                   { StepDetail.Empty with Reading = "free-variable"; Space = space; Pivots = oneBased pivots
                                                           Free = oneBased free; FreeIndex = f + 1 })
                if integer then
                    match [ 0 .. n - 1 ] |> List.tryFind (fun r -> field.Score basis[r,k] > 0.0) with
                    | Some r ->
                        let factor = field.Format (field.Divide scaled[r,k] basis[r,k])
                        trace.RecordDetail($"{space} vector {k + 1} scaled by {factor} to integer entries", column scaled k,
                                           StepKind.ReadBasis, 0, 0, factor, 0,
                                           { StepDetail.Empty with Reading = "integer"; Space = space; FreeIndex = k + 1 })
                    | None -> ())
        basis, scaled, readings

    /// Whether A·v = λ·v for every column v of the basis, exactly, in the field of λ: each column is checked in its
    /// own ℚ or ℚ(√d), never mixed with another field. This is also the column-by-column check of AP = PD, since
    /// P is made of these columns and D of the matching λ.
    let private isEigenbasis (x: Rational[,]) value basis =
        let n = x.GetLength 0
        match value, basis with
        | RationalValue lambda, RationalBasis b ->
            seq { for j in 0 .. b.GetLength 1 - 1 do
                    for i in 0 .. n - 1 ->
                        let mutable sum = Rational.Zero
                        for k in 0 .. n - 1 do sum <- Rational.Add(sum, Rational.Multiply(x[i,k], b[k,j]))
                        Rational.Subtract(sum, Rational.Multiply(lambda, b[i,j])).IsZero }
            |> Seq.forall id
        | RadicalValue lambda, RadicalBasis b ->
            seq { for j in 0 .. b.GetLength 1 - 1 do
                    for i in 0 .. n - 1 ->
                        let mutable sum = Radical.ofRational lambda.D Rational.Zero
                        for k in 0 .. n - 1 do sum <- Radical.add sum (Radical.multiply (Radical.ofRational lambda.D x[i,k]) b[k,j])
                        Radical.isZero (Radical.subtract sum (Radical.multiply lambda b[i,j])) }
            |> Seq.forall id
        | _ -> false

    /// q(A) for a polynomial q with rational coefficients (Horner).
    let private atMatrix (token: CancellationToken) (x: Rational[,]) (q: Rational[]) =
        let n = x.GetLength 0
        let mutable b = Array2D.init n n (fun i j -> if i = j then q[0] else Rational.Zero)
        for k in 1 .. q.Length - 1 do
            token.ThrowIfCancellationRequested()
            let current = b
            b <- Array2D.init n n (fun i j ->
                    let mutable sum = if i = j then q[k] else Rational.Zero
                    for t in 0 .. n - 1 do sum <- Rational.Add(sum, Rational.Multiply(current[i,t], x[t,j]))
                    sum)
        b

    /// The number of real roots of an unsplit factor (square-free, no rational roots): every root is real for a
    /// symmetric A; otherwise Poly.realRootCount on the factor times the LCM of its denominators. None past
    /// 16,384 bits.
    let private realRootCount (token: CancellationToken) symmetric (q: Rational[]) =
        if symmetric then Some (q.Length - 1)
        else
            let lcm = q |> Array.fold (fun l c -> l / BigInteger.GreatestCommonDivisor(l, c.Denominator) * c.Denominator) BigInteger.One
            let integers = q |> Array.map (fun c -> c.Numerator * (lcm / c.Denominator))
            try Some (Poly.realRootCount Poly.bitLimit token integers) with Poly.TooLarge -> None

    let private isRealValue value =
        match value with
        | RationalValue _ -> true
        | RadicalValue q -> q.D.Sign > 0

    let private fromApproximations = "Whether every eigenvalue is real was decided from approximations."
    let private unresolvedValues = "Some eigenvalues are roots of a factor of degree 3 or more; they are shown as decimal approximations, without eigenvectors."
    let private missingRoots = "Some roots of the factors q(λ) could not be approximated; λ≈ leaves them out."

    /// Whether every eigenvalue of x is real; a warning is added when only the approximations could tell.
    let private allReal (token: CancellationToken) (x: Rational[,]) (spectrum: Spectrum) (warnings: ResizeArray<string>) =
        let symmetric = seq { for i in 0 .. x.GetLength 0 - 1 do for j in 0 .. i - 1 -> Rational.Subtract(x[i,j], x[j,i]).IsZero } |> Seq.forall id
        spectrum.Values |> Array.forall (fst >> isRealValue)
        && spectrum.Unresolved |> Array.forall (fun u ->
            match realRootCount token symmetric u.Factor with
            | Some c -> c = u.Factor.Length - 1
            | None ->
                if not (warnings.Contains fromApproximations) then warnings.Add fromApproximations
                u.Roots |> Array.forall (fun z -> abs z.Imaginary <= 1e-12 * (1.0 + abs z.Real)))

    /// The quadratic with the roots a ± b√d: λ² − 2aλ + (a² − d·b²).
    let private quadraticOf (q: Quadratic) =
        let two = Rational.Create(2I, BigInteger.One)
        let norm = Rational.Subtract(Rational.Multiply(q.A, q.A),
                                     Rational.Multiply(Rational.Multiply(q.B, q.B), Rational.Create(q.D, BigInteger.One)))
        [| Rational.One; Rational.Subtract(Rational.Zero, Rational.Multiply(two, q.A)); norm |]

    /// The factors of p(λ) with their multiplicities: the rational roots, the quadratic factors (each with its pair of
    /// roots as text) and the unsplit ones.
    let private factorLists (spectrum: Spectrum) =
        let roots = [ for v, m in spectrum.Values do match v with RationalValue r -> yield r, m | _ -> () ]
        // Each quadratic factor once, from the first of its pair.
        let quadratics =
            [ for i, (v, m) in Array.indexed spectrum.Values do
                match v with
                | RadicalValue q ->
                    let conjugate = valueText (RadicalValue (Radical.conjugate q))
                    if not (spectrum.Values[.. i - 1] |> Array.exists (fun (w, _) -> valueText w = conjugate)) then
                        yield quadraticOf q, Radical.formatPair q, m
                | RationalValue _ -> () ]
        roots, quadratics, [ for u in spectrum.Unresolved -> u.Factor, u.Multiplicity ]

    /// An approximation as a cell: "≈1.3247179572", "≈-0.66+0.56i" (format: the number format of the cell).
    let private approximationText (format: double -> string) (z: Complex) =
        if abs z.Imaginary <= 1e-12 * (1.0 + abs z.Real) then "≈" + format (z.Real + 0.0)
        else
            let sign = if z.Imaginary >= 0.0 then "+" else ""
            $"≈{format (z.Real + 0.0)}{sign}{format z.Imaginary}i"

    /// The index before i of the conjugate of the i-th exact eigenvalue, when it comes first; None otherwise.
    let private conjugateOf (spectrum: Spectrum) i =
        match fst spectrum.Values[i] with
        | RadicalValue q ->
            let conjugate = valueText (RadicalValue (Radical.conjugate q))
            spectrum.Values[.. i - 1] |> Array.tryFindIndex (fun (v, _) -> valueText v = conjugate)
        | RationalValue _ -> None

    /// Array.Parallel.init whose exceptions come out as themselves, not wrapped in an AggregateException: cancellation
    /// first, else the first one in order (for example the 16,384-bit message).
    let private parallelInit count (f: int -> 'T) =
        try Array.Parallel.init count f
        with :? AggregateException as e ->
            let inner = e.Flatten().InnerExceptions
            let first = inner |> Seq.tryFind (fun x -> x :? OperationCanceledException) |> Option.defaultValue inner[0]
            Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(first).Throw()
            [||]

    /// Exact eigen of a square rational matrix up to 32 × 32 (decisions D1, D7, D11). Outputs: p(λ); λ, alg, geo
    /// and E1 … Ek (eigenspaces in the order of λ) for the exact eigenvalues; q1(λ) … and λ≈ for the unsplit factors;
    /// P and D when A is diagonalizable and every eigenvalue is exact. Status: diagonalizable (over ℝ),
    /// diagonalizable-complex (over ℂ only) or not-diagonalizable, decided exactly in every case: for an unsplit
    /// factor q of multiplicity m, its roots all have geometric multiplicity m exactly when nullity q(A) = m·deg q
    /// (q is square-free, so ker q(A) is the sum of their eigenspaces).
    /// The decision and the eigenspaces of exact eigen, before they become text. AllReal is meaningful when
    /// Diagonalizable (it is only computed then).
    type Decomposition =
        { Spectrum: Spectrum
          Spaces: (Eigenvalue * int * Basis)[]
          Diagonalizable: bool
          AllReal: bool
          Warnings: string[]
          /// The steps of each eigenspace, in the order of Spaces (empty when steps are off).
          SpaceSteps: CalculationStep[][]
          StepWarnings: string[] }

    /// decompose with the eigenspace bit limit spaceLimit (16,384 in use; tests lower it to show that a failure in
    /// one parallel eigenspace comes out as the plain message) and the source of approximations (as spectrumWith).
    let decomposeWith (spaceLimit: int64) approximate showSteps integerBasis (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let spectrum = spectrumWith Poly.bitLimit approximate token x
        // Eigenspaces in the order of λ, computed in parallel (they are independent), each with its own trace; the
        // conjugate of an irrational λ takes the conjugate basis (A is rational) instead of a second elimination.
        let conjugateOf = conjugateOf spectrum
        let tooLarge (r: Rational) = r.Numerator.GetBitLength() > spaceLimit || r.Denominator.GetBitLength() > spaceLimit
        let checkBits (cells: seq<Rational>) =
            if cells |> Seq.exists tooLarge then Limits.fail "An intermediate fraction exceeds 16,384 bits."
        let own =
            parallelInit spectrum.Values.Length (fun i ->
                    token.ThrowIfCancellationRequested()
                    let number = i + 1
                    let value = fst spectrum.Values[i]
                    match conjugateOf i, value with
                    | Some _, _ -> None
                    | None, RationalValue r ->
                        let field = Elimination.rationalField
                        let trace = Trace(field, showSteps, token)
                        let m = Array2D.init n n (fun a b -> if a = b then Rational.Subtract(x[a,b], r) else x[a,b])
                        let eliminate trace m =
                            let reduced, pivots, _ = Elimination.eliminate field trace showSteps token true n m
                            reduced, pivots
                        let scale = if integerBasis then Spaces.integerColumns else id
                        let basis, scaled, readings = eigenspace field trace eliminate scale showSteps integerBasis number (valueText value) m
                        checkBits (Seq.cast<Rational> basis)
                        Some (RationalBasis scaled, Array.append trace.Steps readings.Steps, Array.append trace.Warnings readings.Warnings)
                    | None, RadicalValue q ->
                        let field = Radical.field q.D
                        let trace = Trace(field, showSteps, token)
                        let m = Array2D.init n n (fun a b ->
                            let entry = Radical.ofRational q.D x[a,b]
                            if a = b then Radical.subtract entry q else entry)
                        let eliminate trace m =
                            let reduced, pivots, _ = Elimination.reduce field trace true 0.0 n m
                            reduced, pivots
                        let scale = if integerBasis then Radical.integerColumns else id
                        let basis, scaled, readings = eigenspace field trace eliminate scale showSteps integerBasis number (valueText value) m
                        checkBits (seq { for v in Seq.cast<Quadratic> basis do yield v.A; yield v.B })
                        Some (RadicalBasis scaled, Array.append trace.Steps readings.Steps, Array.append trace.Warnings readings.Warnings))
        token.ThrowIfCancellationRequested()
        let bases = Array.zeroCreate<Basis> spectrum.Values.Length
        let spaceSteps = Array.zeroCreate<CalculationStep[]> spectrum.Values.Length
        let stepWarnings = ResizeArray<string>()
        let spaces =
            spectrum.Values |> Array.mapi (fun i (value, algebraic) ->
                let basis, steps =
                    match own[i], conjugateOf i with
                    | Some (b, steps, warnings), _ ->
                        stepWarnings.AddRange warnings
                        // Elimination's own "Start" repeats the snapshot A − λI.
                        b, steps |> Array.filter (fun s -> not (s.Kind = StepKind.Text && s.Description = "Start"))
                    | None, Some j ->
                        match bases[j] with
                        | RadicalBasis other ->
                            let b = Array2D.map Radical.conjugate other
                            let trace = Trace(Radical.field (match value with RadicalValue q -> q.D | _ -> BigInteger.One), showSteps, token)
                            trace.RecordDetail($"E{i + 1} is the conjugate of E{j + 1}", b, StepKind.ReadBasis, 0, 0, null, 0,
                                               { StepDetail.Empty with Reading = "conjugate"; Space = $"E{i + 1}"; FreeIndex = j + 1 })
                            stepWarnings.AddRange trace.Warnings
                            RadicalBasis b, trace.Steps
                        | RationalBasis _ -> invalidOp "Internal check failed: the basis of a conjugate."
                    | None, None -> invalidOp "Internal check failed: an eigenspace."
                bases[i] <- basis
                spaceSteps[i] <- steps
                let geometric = columns basis
                assertion (geometric >= 1 && geometric <= algebraic) "1 <= geo <= alg"
                value, algebraic, basis)
        // (A − λI)v = 0 for every basis vector, each in its own field; together the column-by-column AP = PD.
        let checks = Array.Parallel.map (fun (value, _, basis) -> isEigenbasis x value basis) spaces
        assertion (Array.forall id checks) "(A - λI)v = 0"
        // Unsplit factors: geometric = algebraic for all their roots when nullity q(A) = m·deg q (always for m = 1).
        let unsplitDiagonal =
            spectrum.Unresolved |> Array.forall (fun u ->
                token.ThrowIfCancellationRequested()
                let degree = u.Factor.Length - 1
                if u.Multiplicity = 1 then true
                else
                    let field = Elimination.rationalField
                    let _, pivots, _ = Elimination.eliminate field (Trace(field, false, token)) false token false n (atMatrix token x u.Factor)
                    let nullity = n - pivots.Length
                    assertion (nullity >= degree && nullity <= u.Multiplicity * degree) "deg q <= nullity q(A) <= m deg q"
                    nullity = u.Multiplicity * degree)
        let diagonalizable = unsplitDiagonal && spaces |> Array.forall (fun (_, algebraic, basis) -> columns basis = algebraic)
        let warnings = ResizeArray<string>()
        // Real or not matters only for a diagonalizable A (diagonalizable over ℝ or only over ℂ).
        let allReal = diagonalizable && allReal token x spectrum warnings
        if spectrum.Unresolved.Length > 0 then
            warnings.Insert(0, unresolvedValues)
            if diagonalizable then warnings.Add "P and D are not shown: some eigenvalues have no exact form."
            if spectrum.Unresolved |> Array.exists (fun u -> u.Multiplicity > 1) then
                warnings.Add "Some factors q(λ) divide p(λ) more than once; λ≈ lists each of their roots once."
        { Spectrum = spectrum; Spaces = spaces; Diagonalizable = diagonalizable; AllReal = allReal; Warnings = warnings.ToArray()
          SpaceSteps = spaceSteps; StepWarnings = stepWarnings.ToArray() }

    let decompose integerBasis token x = decomposeWith Poly.bitLimit floatEigenvalues false integerBasis token x

    /// An approximation with only the digits its proven error bound supports: each part (real, imaginary) gets
    /// ⌊log₁₀(|part| / error)⌋ significant digits, at most limit and at least 1; roundTrip when the bound allows
    /// all 17. Returns the text and whether digits were dropped (fewer than limit).
    let private provenText (limit: int) roundTrip (z: Complex) (error: float) =
        let digits (part: float) =
            if error = 0.0 then 17
            elif Double.IsFinite error && part <> 0.0 then int (Math.Floor(Math.Log10(abs part / error)))
            else 0
        let mutable dropped = false
        let show (part: float) =
            let k = digits part
            if k < limit then dropped <- true
            if roundTrip && k >= 17 then Limits.roundTrip (part + 0.0)
            else (part + 0.0).ToString($"G{max 1 (min k limit)}", Globalization.CultureInfo.InvariantCulture)
        let text =
            if abs z.Imaginary <= 1e-12 * (1.0 + abs z.Real) then "≈" + show z.Real
            else
                let real = show z.Real
                let imaginary = show (abs z.Imaginary)
                $"""≈{real}{(if z.Imaginary >= 0.0 then "+" else "-")}{imaginary}i"""
        text, dropped

    /// The cells and the display texts of approximations with their proven bounds, and the warnings about them.
    let private approximationTexts precision (warnings: ResizeArray<string>) (roots: (Complex * float)[]) =
        let cells = roots |> Array.map (fun (z, e) -> fst (provenText 17 true z e))
        let shown = roots |> Array.map (fun (z, e) -> provenText precision false z e)
        if roots |> Array.exists (fun (_, e) -> not (Double.IsFinite e)) then
            warnings.Add "Some approximations λ≈ could not be confirmed; treat them as rough estimates."
        elif shown |> Array.exists snd then
            warnings.Add "Some approximations λ≈ are shown with fewer digits: only those digits are proven."
        cells, Array.map fst shown

    /// exactEigen with the eigenspace bit limit and the source of approximations (see decomposeWith).
    let exactEigenWith spaceLimit approximate (request: CalculationRequest) (token: CancellationToken) =
        let x = Expression.readExact "A" token request.A
        Limits.square (x.GetLength 0) (x.GetLength 1)
        let n = x.GetLength 0
        if n > eigenOrder then Limits.fail $"Exact eigenvalues support at most {eigenOrder} × {eigenOrder} matrices."
        let result = decomposeWith spaceLimit approximate request.ShowSteps request.IntegerBasis token x
        let spectrum, spaces, diagonalizable = result.Spectrum, result.Spaces, result.Diagonalizable
        let warnings = ResizeArray<string>(result.Warnings)
        let status =
            if not diagonalizable then "not-diagonalizable"
            elif result.AllReal then "diagonalizable"
            else "diagonalizable-complex"
        // Outputs (D7). Every one is text; only rational matrices can be used again as A or B.
        let column (texts: string seq) = texts |> Seq.map (fun t -> [| t |]) |> Array.ofSeq
        let jagged (cells: string[,]) = Array.init (cells.GetLength 0) (fun r -> Array.init (cells.GetLength 1) (fun c -> cells[r,c]))
        let textOutput name (cells: string array array) reusable = ResultMatrix(name, cells, cells, reusable)
        let polynomialText = spectrum.Polynomial |> Array.map string
        let outputs = ResizeArray<ResultMatrix>()
        outputs.Add(ResultMatrix("p(λ)", [| polynomialText |], [| polynomialText |], false))
        if spaces.Length > 0 then
            outputs.Add(textOutput "λ" (spaces |> Seq.map (fun (v, _, _) -> valueText v) |> column) false)
            outputs.Add(textOutput "alg" (spaces |> Seq.map (fun (_, a, _) -> string a) |> column) false)
            outputs.Add(textOutput "geo" (spaces |> Seq.map (fun (_, _, b) -> string (columns b)) |> column) false)
            spaces |> Array.iteri (fun i (_, _, basis) ->
                let reusable = match basis with RationalBasis _ -> true | RadicalBasis _ -> false
                outputs.Add(textOutput $"E{i + 1}" (jagged (cellTexts basis)) reusable))
        if spectrum.Unresolved.Length > 0 then
            spectrum.Unresolved |> Array.iteri (fun i u ->
                let coefficients = u.Factor |> Array.map string
                outputs.Add(ResultMatrix($"q{i + 1}(λ)", [| coefficients |], [| coefficients |], false)))
            // λ≈: each root with only the digits its proven bound supports (certify), in the order of D11.
            let roots =
                spectrum.Unresolved |> Array.collect (fun u -> Array.zip u.Roots u.Errors)
                |> Array.sortWith (fun (a, _) (b, _) -> compareApproximations a b)
            if roots.Length > 0 then
                let cells, shown = approximationTexts request.Precision warnings roots
                outputs.Add(ResultMatrix("λ≈", column cells, column shown, false))
            if spectrum.Unresolved |> Array.exists (fun u -> u.Roots.Length <> u.Factor.Length - 1) then
                warnings.Add missingRoots
        let tail = EigenSteps.textTrace request.ShowSteps token
        if diagonalizable && spectrum.Unresolved.Length = 0 then
            // P: the eigenspace bases side by side in the order of λ; D: each λ repeated alg times. AP = PD holds
            // column by column (checked in decompose, each column in its own field).
            let pColumns = spaces |> Array.collect (fun (_, _, basis) ->
                let cells = cellTexts basis
                Array.init (cells.GetLength 1) (fun j -> Array.init n (fun r -> cells[r,j])))
            let diagonal = spaces |> Array.collect (fun (v, a, _) -> Array.create a (valueText v))
            assertion (pColumns.Length = n && diagonal.Length = n) "P and D are n × n"
            let rational = spaces |> Array.forall (fun (_, _, b) -> match b with RationalBasis _ -> true | _ -> false)
            let pCells = Array2D.init n n (fun r c -> pColumns[c][r])
            let dCells = Array2D.init n n (fun r c -> if r = c then diagonal[r] else "0")
            outputs.Add(textOutput "P" (jagged pCells) rational)
            outputs.Add(textOutput "D" (jagged dCells) rational)
            if request.ShowSteps && n * n <= EigenSteps.cellLimit then
                // AP and PD, each column in the field of its λ.
                let products =
                    spaces |> Array.collect (fun (value, _, basis) ->
                        match value, basis with
                        | RationalValue lambda, RationalBasis b ->
                            Array.init (b.GetLength 1) (fun j ->
                                Array.init n (fun i ->
                                    let mutable sum = Rational.Zero
                                    for k in 0 .. n - 1 do sum <- Rational.Add(sum, Rational.Multiply(x[i,k], b[k,j]))
                                    string sum),
                                Array.init n (fun i -> string (Rational.Multiply(lambda, b[i,j]))))
                        | RadicalValue lambda, RadicalBasis b ->
                            Array.init (b.GetLength 1) (fun j ->
                                Array.init n (fun i ->
                                    let mutable sum = Radical.ofRational lambda.D Rational.Zero
                                    for k in 0 .. n - 1 do sum <- Radical.add sum (Radical.multiply (Radical.ofRational lambda.D x[i,k]) b[k,j])
                                    Radical.format sum),
                                Array.init n (fun i -> Radical.format (Radical.multiply lambda b[i,j])))
                        | _ -> invalidOp "Internal check failed: a basis in the wrong field.")
                let ap = Array2D.init n n (fun r c -> (fst products[c])[r])
                let pd = Array2D.init n n (fun r c -> (snd products[c])[r])
                assertion (ap = pd) "AP = PD"
                EigenSteps.diagonalization tail pCells dCells ap
        let steps, allWarnings =
            if not request.ShowSteps then [||], warnings.ToArray()
            else
                // The head: det(λI − A), then its factorization.
                let head = EigenSteps.textTrace true token
                EigenSteps.characteristic head x spectrum.Polynomial
                let factors = EigenSteps.textTrace true token
                let roots, quadratics, unsplit = factorLists spectrum
                EigenSteps.factorization factors spectrum.Polynomial roots quadratics unsplit
                EigenSteps.assemble (Array.append head.Steps factors.Steps) result.SpaceSteps tail.Steps
                                    (Seq.concat [ warnings :> seq<string>; head.Warnings; factors.Warnings; result.StepWarnings; tail.Warnings ])
        CalculationResult(outputs.ToArray(), steps, status, Nullable(), allWarnings)

    let exactEigen request token = exactEigenWith Poly.bitLimit floatEigenvalues request token

    // ---- The minimal polynomial (v0.7.0 stage 3, report 2.1) ----

    /// The product of factors with exponents.
    let private expand one multiply (factors: ('P * int) list) : 'P =
        factors |> List.collect (fun (q, e) -> List.replicate e q) |> List.fold multiply one

    /// What a factor gives in the minimal polynomial of M = L·A when it may factor further: the least common multiple
    /// of the minimal polynomials of the vectors of a basis of kernel = N(q(M)^a) (its columns), each from the first
    /// dependent vector among v, Mv, M²v, … As a product of square-free parts with their exponents (Yun).
    let private krylov limit (token: CancellationToken) (la: BigInteger[,]) (kernel: Rational[,]) =
        let field = Elimination.rationalField
        let n = la.GetLength 0
        let dimension = kernel.GetLength 1
        let vectors = Spaces.integerColumns kernel |> Array2D.map _.Numerator
        let apply (v: BigInteger[]) =
            Array.init n (fun i ->
                let mutable sum = BigInteger.Zero
                for j in 0 .. n - 1 do sum <- sum + la[i,j] * v[j]
                sum)
        try
            let mutable found = [| BigInteger.One |]
            for c in 0 .. dimension - 1 do
                token.ThrowIfCancellationRequested()
                let v = vectors[*, c]
                // found(M)·v = 0: this vector adds nothing.
                let value = found |> Array.fold (fun w k -> Array.map2 (fun a b -> a + k * b) (apply w) v) (Array.create n BigInteger.Zero)
                if value |> Array.exists (fun e -> not e.IsZero) then
                    let powers = Array.zeroCreate<BigInteger[]> (dimension + 1)
                    powers[0] <- v
                    for k in 1 .. dimension do powers[k] <- apply powers[k - 1]
                    let columns = Array2D.init n (dimension + 1) (fun i k -> Rational.Create(powers[k][i], BigInteger.One))
                    let reduced, pivots, _ = Elimination.eliminate field (Trace(field, false, token)) false token true (dimension + 1) columns
                    // The first column without a pivot is the combination of those before it that the RREF shows.
                    let degree = pivots.Length
                    assertion (degree <= dimension && pivots = Array.init degree id) "Krylov vectors"
                    let own = Array.init (degree + 1) (fun k ->
                        if k = 0 then BigInteger.One
                        else
                            let coefficient = reduced[degree - k, degree]
                            assertion coefficient.Denominator.IsOne "an integer minimal polynomial"
                            -coefficient.Numerator)
                    found <- Poly.lcmInteger limit token found own
            [ for s, e in Poly.squareFreeParts limit token found -> s, e ]
        with Poly.TooLarge -> Limits.fail "An intermediate fraction exceeds 16,384 bits."

    /// The rank sequence of M: the ranks of M, M², …, up to the first equal to target, where the null space has its
    /// full dimension (at most most powers), and those powers (up to a factor when multiply leaves one out).
    let private rankSequence (token: CancellationToken) (rank: 'T[,] -> int) (multiply: 'T[,] -> 'T[,]) most target (first: 'T[,]) =
        let ranks = ResizeArray<int>()
        let powers = ResizeArray<'T[,]>()
        let rec grow m =
            token.ThrowIfCancellationRequested()
            let r = rank m
            assertion (r >= target && ranks.Count < most && (ranks.Count = 0 || r < ranks[ranks.Count - 1]))
                "the ranks of f(A)^k fall to n - a deg f"
            ranks.Add r
            powers.Add m
            if r <> target then grow (multiply m)
        grow first
        ranks.ToArray(), powers.ToArray()

    /// REF or RREF of an integer matrix over ℚ, and its pivots.
    let private eliminateInteger (token: CancellationToken) reduced (m: BigInteger[,]) =
        let m = Array2D.map (fun v -> Rational.Create(v, BigInteger.One)) m
        let reduced, pivots, _ = Elimination.eliminate Elimination.rationalField (Trace(Elimination.rationalField, false, token)) false token reduced (m.GetLength 1) m
        reduced, pivots

    /// Lᵈ·q(μ/L) for a monic factor q of p, the factor of the characteristic polynomial of L·A: integer coefficients.
    let private scaledFactor (l: BigInteger) (q: Rational[]) =
        q |> Array.mapi (fun k c ->
            let v = Rational.Create(c.Numerator * BigInteger.Pow(l, k), c.Denominator)
            assertion v.Denominator.IsOne "an integer factor of the characteristic polynomial of L·A"
            v.Numerator)

    /// q(A) for a factor q of p with its multiplicity, from the integer matrix L·A: the rank sequence of q(A), the
    /// last power (up to a factor) and Lᵈ·q(A).
    let private factorRanks (token: CancellationToken) (la: BigInteger[,]) l (q: Rational[]) multiplicity =
        let value = Poly.valueAt token la (scaledFactor l q)
        let rank m = (snd (eliminateInteger token false m)).Length
        let target = la.GetLength 0 - multiplicity * (q.Length - 1)
        let ranks, powers = rankSequence token rank (fun m -> Poly.primitiveProduct m value) multiplicity target value
        ranks, Array.last powers, value

    /// The minimal polynomial m(λ), its factors with their exponents, and how each repeated factor of p(λ) was decided.
    type Minimal =
        { Spectrum: Spectrum; Polynomial: Rational[]; Factors: (Rational[] * int) list; Repeated: EigenSteps.Repeated list }

    /// m(λ) of a square rational matrix. p = Π fᵢ^aᵢ comes from spectrum; fᵢ has the exponent 1 when aᵢ = 1, and
    /// otherwise the smallest e with rank fᵢ(A)^e = n − aᵢ·deg fᵢ. That needs an irreducible fᵢ: one of degree 4 or
    /// more that may factor goes through krylov on its null space (alwaysKrylov, for tests: every repeated one).
    /// All on the integer matrix L·A, whose factors are those of A in μ = Lλ. m(A) = 0 is checked exactly; when no
    /// factor is repeated m = p, where the Cayley–Hamilton check already did.
    let minimalWith alwaysKrylov limit (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let spectrum = spectrum token x
        let la, l = Poly.toInteger x
        let scaled = scaledFactor l
        let decide (q: Rational[], multiplicity, irreducible) =
            if multiplicity = 1 then [ scaled q, 1 ], None
            else
                let ranks, last, value = factorRanks token la l q multiplicity
                let factors, split =
                    if irreducible && not alwaysKrylov then [ scaled q, ranks.Length ], None
                    else
                        let reduced, pivots = eliminateInteger token true last
                        let parts = krylov limit token la (snd (Elimination.solutions Elimination.rationalField reduced pivots n 0))
                        assertion (List.max (List.map snd parts) = ranks.Length) "the largest exponent is the number of ranks"
                        parts, Some [ for s, e in parts -> unscale s l, e ]
                let repeated: EigenSteps.Repeated =
                    { Factor = q; Multiplicity = multiplicity; Ranks = ranks; Split = split
                      Value = Array2D.map (fun v -> Rational.Create(v, BigInteger.Pow(l, q.Length - 1))) value }
                factors, Some repeated
        let roots, quadratics, _ = factorLists spectrum
        let decided =
            [ for r, m in roots -> [| Rational.One; Rational.Subtract(Rational.Zero, r) |], m, true ]
            @ [ for q, _, m in quadratics -> q, m, true ]
            @ [ for u in spectrum.Unresolved -> u.Factor, u.Multiplicity, u.Irreducible ]
            |> List.map decide
        let factors = decided |> List.collect fst
        let repeated = decided |> List.choose snd
        let polynomial =
            if repeated.IsEmpty then spectrum.Polynomial
            else
                let integers = expand [| BigInteger.One |] Poly.multiplyInteger factors
                assertion (Poly.vanishesAt token la integers) "m(A) = 0"
                unscale integers l
        { Spectrum = spectrum; Polynomial = polynomial; Factors = [ for q, e in factors -> unscale q l, e ]; Repeated = repeated }

    let minimal token x = minimalWith false Poly.bitLimit token x

    /// Exact min-poly up to 32 × 32 (decision D2): m(λ), p(λ) and the status of eigen: A is diagonalizable over ℂ
    /// exactly when m has no repeated root.
    let private minimalPolynomial (request: CalculationRequest) (token: CancellationToken) =
        let x = Expression.readExact "A" token request.A
        Limits.square (x.GetLength 0) (x.GetLength 1)
        let n = x.GetLength 0
        if n > eigenOrder then Limits.fail $"The minimal polynomial supports at most {eigenOrder} × {eigenOrder} matrices."
        let result = minimal token x
        let p = result.Spectrum.Polynomial
        let warnings = ResizeArray<string>()
        let status =
            if result.Factors |> List.exists (fun (_, e) -> e > 1) then "not-diagonalizable"
            elif allReal token x result.Spectrum warnings then "diagonalizable"
            else "diagonalizable-complex"
        let steps, allWarnings =
            if not request.ShowSteps then [||], warnings.ToArray()
            else
                let head, factors, tail = EigenSteps.textTrace true token, EigenSteps.textTrace true token, EigenSteps.textTrace true token
                EigenSteps.characteristic head x p
                let roots, quadratics, unsplit = factorLists result.Spectrum
                EigenSteps.factorization factors p roots quadratics unsplit
                EigenSteps.minimal tail n result.Polynomial result.Factors result.Repeated
                EigenSteps.assemble (Array.append head.Steps factors.Steps) [||] tail.Steps
                                    (Seq.concat [ warnings :> seq<string>; head.Warnings; factors.Warnings; tail.Warnings ])
        let row (c: Rational[]) = [| Array.map string c |]
        let product = match result.Factors with [ _, 1 ] -> null | factors -> EigenSteps.factorsText factors
        let m, p = row result.Polynomial, row p
        CalculationResult([| ResultMatrix("m(λ)", m, m, false, product); ResultMatrix("p(λ)", p, p, false) |], steps, status, Nullable(), allWarnings)

    // ---- The Jordan form (v0.7.0 stage 4, report 2.2) ----

    /// What the chains need from ℚ or ℚ(√d): the field, REF or RREF (true) with the pivots, and each column as
    /// coprime integers (the --integer-basis form).
    type private ChainField<'T> =
        { Field: Field<'T>; Eliminate: bool -> 'T[,] -> 'T[,] * int[]; IntegerColumns: 'T[,] -> 'T[,] }

    let private rationalChains token =
        { Field = Elimination.rationalField
          Eliminate = fun reduced m ->
            let result, pivots, _ = Elimination.eliminate Elimination.rationalField (Trace(Elimination.rationalField, false, token)) false token reduced (m.GetLength 1) m
            result, pivots
          IntegerColumns = Spaces.integerColumns }

    let private radicalChains d token =
        let field = Radical.field d
        { Field = field
          Eliminate = fun reduced m ->
            let result, pivots, _ = Elimination.reduce field (Trace(field, false, token)) reduced 0.0 (m.GetLength 1) m
            result, pivots
          IntegerColumns = Radical.integerColumns }

    let private multiplyIn (field: Field<'T>) (token: CancellationToken) (a: 'T[,]) (b: 'T[,]) =
        let result = Array2D.create (a.GetLength 0) (b.GetLength 1) field.Zero
        for i in 0 .. a.GetLength 0 - 1 do
            token.ThrowIfCancellationRequested()
            for k in 0 .. a.GetLength 1 - 1 do
                if field.Score a[i,k] > 0.0 then
                    for j in 0 .. b.GetLength 1 - 1 do
                        if field.Score b[k,j] > 0.0 then result[i,j] <- field.Add result[i,j] (field.Multiply a[i,k] b[k,j])
        result

    /// The whole matrix times one number, so that its entries are coprime integers.
    let private scaledWhole (kit: ChainField<'T>) (m: 'T[,]) =
        let columns = m.GetLength 1
        let flat = kit.IntegerColumns (Array2D.init m.Length 1 (fun i _ -> m[i / columns, i % columns]))
        Array2D.init (m.GetLength 0) columns (fun i j -> flat[i * columns + j, 0])

    /// The sizes of the Jordan blocks, from large to small, from the ranks of f(A), f(A)², … (f of the degree given, the
    /// blocks of each of its roots): rank f(A)^(k−1) − rank f(A)^k is deg f times the number of blocks of size ≥ k.
    let private blockSizes n degree (ranks: int[]) =
        let rank k = if k = 0 then n else ranks[min k ranks.Length - 1]
        let atLeast k = rank (k - 1) - rank k
        [ for k in ranks.Length .. -1 .. 1 do
            let count = atLeast k - atLeast (k + 1)
            assertion (count >= 0 && count % degree = 0) "the ranks of f(A)^k give whole blocks"
            for _ in 1 .. count / degree -> k ]

    /// The rank sequence of A − λI for an exact eigenvalue, from rational matrices only: those of f(A), f(A)², …, f the
    /// minimal polynomial of λ over ℚ. The null space of f(A)^k is the sum of those of (A − λI)^k and, for an irrational
    /// λ, of (A − λ̄I)^k, which are conjugate and so have the same dimension: nullity (A − λI)^k = nullity f(A)^k / deg f.
    let shiftRanks (token: CancellationToken) (la: BigInteger[,]) l value multiplicity =
        let n = la.GetLength 0
        let f =
            match value with
            | RationalValue r -> [| Rational.One; Rational.Subtract(Rational.Zero, r) |]
            | RadicalValue q -> quadraticOf q
        let degree = f.Length - 1
        let ranks, _, _ = factorRanks token la l f multiplicity
        ranks |> Array.map (fun r ->
            assertion ((n - r) % degree = 0) "nullity f(A)^k is a multiple of deg f"
            n - (n - r) / degree)

    /// The Jordan chains of A for λ, with N = A − λI: the ranks of N, N², … give the block sizes; then, from the
    /// longest chain on, the chains of length k start with the vectors of the basis of N(N^k) (as N(A) reads it off
    /// the RREF) that are independent of N(N^(k−1)) and of the vectors the longer chains have in N(N^k). A chain is
    /// v, Nv, …, N^(k−1)v as columns. With integer each chain is multiplied by one number, which keeps it a chain.
    /// Returns the sizes, the chains and their numbers (null without integer).
    let private chains (kit: ChainField<'T>) (token: CancellationToken) integer multiplicity (ranks: int[]) (a: 'T[,]) (lambda: 'T) =
        let field = kit.Field
        let n = a.GetLength 0
        let shift = a |> Array2D.mapi (fun i j v -> if i = j then field.Subtract v lambda else v)
        // The powers of a multiple of N have the same null spaces, with smaller numbers.
        let small = scaledWhole kit shift
        let powers = Array.create ranks.Length small
        for k in 1 .. powers.Length - 1 do powers[k] <- scaledWhole kit (multiplyIn field token powers[k - 1] small)
        let sizes = blockSizes n 1 ranks
        assertion (List.sum sizes = multiplicity) "the block sizes add up to alg"
        let kernels =
            powers |> Array.map (fun m -> lazy (let reduced, pivots = kit.Eliminate true m in snd (Elimination.solutions field reduced pivots n 0)))
        let found = ResizeArray<'T[,]>()
        for k in ranks.Length .. -1 .. 1 do
            token.ThrowIfCancellationRequested()
            let wanted = sizes |> List.filter ((=) k) |> List.length
            if wanted > 0 then
                let candidates = kernels[k - 1].Value
                assertion (candidates.GetLength 1 = n - ranks[k - 1]) "nullity N^k"
                let known =
                    [| if k > 1 then
                           let below = kernels[k - 2].Value
                           for j in 0 .. below.GetLength 1 - 1 -> below[*, j]
                       for chain in found -> chain[*, chain.GetLength 1 - k] |]
                let stack =
                    Array2D.init n (known.Length + candidates.GetLength 1) (fun i j ->
                        if j < known.Length then known[j][i] else candidates[i, j - known.Length])
                let pivots = snd (kit.Eliminate false stack)
                let heads = pivots |> Array.filter (fun c -> c >= known.Length)
                assertion (heads.Length = wanted && pivots.Length = candidates.GetLength 1) "the chains fill the null space of N^k"
                for head in heads do
                    let chain = Array2D.create n k field.Zero
                    let mutable v = Array2D.init n 1 (fun i _ -> candidates[i, head - known.Length])
                    for j in 0 .. k - 1 do
                        if j > 0 then v <- multiplyIn field token shift v
                        for i in 0 .. n - 1 do chain[i,j] <- v[i,0]
                    found.Add chain
        let scaled = if integer then Seq.map (scaledWhole kit) found |> Array.ofSeq else found.ToArray()
        let factors =
            Seq.zip found scaled |> Seq.map (fun (before, after) ->
                if not integer then null
                else
                    let i = Seq.find (fun i -> field.Score before[i,0] > 0.0) (seq { 0 .. n - 1 })
                    field.Format (field.Divide after[i,0] before[i,0]))
            |> Array.ofSeq
        sizes, scaled, factors

    /// The chains side by side as columns of P: each from its eigenvector N^(k−1)v to its head v, so that J has its
    /// ones above the diagonal.
    let private chainColumns n (found: 'T[,][]) =
        let columns = [| for chain in found do for j in chain.GetLength 1 - 1 .. -1 .. 0 -> chain[*, j] |]
        Array2D.init n columns.Length (fun i j -> columns[j][i])

    /// A·P for the columns of one eigenvalue, after checking AP = PJ column by column in the field of λ: A·p = λp for
    /// the first column of a block and A·p = λp + (the column before) for the others.
    let private checkedImage (field: Field<'T>) (token: CancellationToken) (a: 'T[,]) (lambda: 'T) (sizes: int list) (columns: 'T[,]) =
        let image = multiplyIn field token a columns
        let first = sizes |> List.scan (+) 0 |> set
        for j in 0 .. columns.GetLength 1 - 1 do
            for i in 0 .. columns.GetLength 0 - 1 do
                let eigen = field.Multiply lambda columns[i,j]
                let expected = if first.Contains j then eigen else field.Add eigen columns[i,j - 1]
                assertion (field.Score (field.Subtract image[i,j] expected) = 0.0) "AP = PJ"
        image

    /// One exact eigenvalue: its columns of P and of AP, the rank sequence of A − λI, its block sizes, the number each
    /// chain was multiplied by, and the index of the conjugate eigenvalue its chains come from.
    type JordanSpace =
        { Value: Eigenvalue; Algebraic: int; Ranks: int[]; Sizes: int list; Columns: Basis; Image: Basis
          Factors: string[]; Conjugate: int option }

    /// The chains of one eigenvalue (lambda in the field of kit, value as it is in the spectrum), checked.
    let private jordanSpace (kit: ChainField<'T>) (wrap: 'T[,] -> Basis) token integer value multiplicity ranks (a: 'T[,]) (lambda: 'T) =
        let sizes, found, factors = chains kit token integer multiplicity ranks a lambda
        let columns = chainColumns (a.GetLength 0) found
        let image = checkedImage kit.Field token a lambda sizes columns
        assertion ((snd (kit.Eliminate false columns)).Length = multiplicity) "rank P = n"
        { Value = value; Algebraic = multiplicity; Ranks = ranks; Sizes = sizes; Columns = wrap columns
          Image = wrap image; Factors = factors; Conjugate = None }

    /// One unsplit factor: the rank sequence of q(A) and the block sizes every root of q has. No ranks when q divides p
    /// once; Sizes is None when q may factor further, divides p more than once and needs more than one rank (risk R1: its
    /// roots can differ).
    type JordanFactor = { Source: Unresolved; Image: Rational[,]; Ranks: int[]; Sizes: int list option }

    type Jordan = { Spectrum: Spectrum; Spaces: JordanSpace[]; Factors: JordanFactor[] }

    /// The Jordan structure of a square rational matrix, with the chains of its exact eigenvalues. The eigenvalues are
    /// independent of each other and run in parallel; the conjugate of an irrational one takes the conjugate chains.
    /// Every column of P is checked (AP = PJ); P has the rank n because the columns of each eigenvalue are independent
    /// (checked) and those of different eigenvalues always are.
    let jordan integer (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let spectrum = spectrum token x
        let la, l = Poly.toInteger x
        let own =
            parallelInit spectrum.Values.Length (fun i ->
                token.ThrowIfCancellationRequested()
                let value, multiplicity = spectrum.Values[i]
                match conjugateOf spectrum i, value with
                | Some _, _ -> None
                | None, RationalValue r ->
                    let ranks = shiftRanks token la l value multiplicity
                    Some (jordanSpace (rationalChains token) RationalBasis token integer value multiplicity ranks x r)
                | None, RadicalValue q ->
                    let ranks = shiftRanks token la l value multiplicity
                    Some (jordanSpace (radicalChains q.D token) RadicalBasis token integer value multiplicity ranks (Array2D.map (Radical.ofRational q.D) x) q))
        let spaces =
            own |> Array.mapi (fun i space ->
                match space, conjugateOf spectrum i with
                | Some space, _ -> space
                | None, Some j ->
                    match own[j], fst spectrum.Values[i] with
                    | Some ({ Columns = RadicalBasis b } as other), RadicalValue q ->
                        let columns = Array2D.map Radical.conjugate b
                        let image = checkedImage (Radical.field q.D) token (Array2D.map (Radical.ofRational q.D) x) q other.Sizes columns
                        { other with Value = RadicalValue q; Columns = RadicalBasis columns; Image = RadicalBasis image; Conjugate = Some j }
                    | _ -> invalidOp "Internal check failed: the chains of a conjugate."
                | None, None -> invalidOp "Internal check failed: the chains of an eigenvalue.")
        let factors =
            spectrum.Unresolved |> Array.map (fun u ->
                if u.Multiplicity = 1 then { Source = u; Image = null; Ranks = [||]; Sizes = Some [ 1 ] }
                else
                    let degree = u.Factor.Length - 1
                    let ranks, _, value = factorRanks token la l u.Factor u.Multiplicity
                    { Source = u; Ranks = ranks; Image = Array2D.map (fun v -> Rational.Create(v, BigInteger.Pow(l, degree))) value
                      // One rank: q(A) has its full null space already, so every block has the size 1, whatever q is.
                      Sizes = if u.Irreducible || ranks.Length = 1 then Some (blockSizes n degree ranks) else None })
        { Spectrum = spectrum; Spaces = spaces; Factors = factors }

    /// Exact jordan up to 32 × 32 (decisions D3, D4). Outputs: λ (the exact eigenvalues in the order of eigen, then the
    /// approximations of the others), alg, geo, blocks (a row of block sizes for each λ, filled up with 0), J (upper
    /// Jordan blocks) and P with A = PJP⁻¹. P only when every eigenvalue is exact; only λ and alg when the block sizes
    /// of some roots are not known (risk R1).
    let private jordanForm (request: CalculationRequest) (token: CancellationToken) =
        let x = Expression.readExact "A" token request.A
        Limits.square (x.GetLength 0) (x.GetLength 1)
        let n = x.GetLength 0
        if n > eigenOrder then Limits.fail $"The Jordan form supports at most {eigenOrder} × {eigenOrder} matrices."
        let result = jordan request.IntegerBasis token x
        let spectrum = result.Spectrum
        let exact = result.Factors.Length = 0
        let known = result.Factors |> Array.forall (fun f -> f.Sizes.IsSome)
        // Every root is there unless its approximation was not finite.
        let complete = spectrum.Unresolved |> Array.forall (fun u -> u.Roots.Length = u.Factor.Length - 1)
        let warnings = ResizeArray<string>()
        if not exact then
            warnings.Add unresolvedValues
            if not known then
                warnings.Add "J and the block sizes are not shown: p(λ) has a repeated factor of degree 4 or more that may factor further."
            else warnings.Add "P is not shown: some eigenvalues have no exact form."
        // A is diagonalizable over ℂ when every block has the size 1: the rank sequence of every A − λI and q(A) is done
        // after one step (for q also when its block sizes are not known).
        let diagonalizable =
            result.Spaces |> Array.forall (fun s -> s.Ranks.Length = 1) && result.Factors |> Array.forall (fun f -> f.Ranks.Length <= 1)
        let status =
            if not diagonalizable then "not-diagonalizable"
            elif allReal token x spectrum warnings then "diagonalizable"
            else "diagonalizable-complex"
        // One row for each eigenvalue: its cell, its display text, alg and the block sizes.
        let roots =
            result.Factors |> Array.collect (fun f -> Array.zip f.Source.Roots f.Source.Errors |> Array.map (fun (z, e) -> (z, e), f))
            |> Array.sortWith (fun ((a, _), _) ((b, _), _) -> compareApproximations a b)
        let cells, shown = approximationTexts request.Precision warnings (Array.map fst roots)
        if not complete then warnings.Add missingRoots
        let rows =
            Array.append
                (result.Spaces |> Array.map (fun s -> let text = valueText s.Value in text, text, s.Algebraic, s.Sizes))
                (roots |> Array.mapi (fun i (_, f) -> cells[i], shown[i], f.Source.Multiplicity, defaultArg f.Sizes []))
        let outputs = ResizeArray<ResultMatrix>()
        let add name (cells: string[][]) display reusable = outputs.Add(ResultMatrix(name, cells, display, reusable))
        let column (text: string * string * int * int list -> string) = rows |> Array.map (fun r -> [| text r |])
        let numbers name text = let c = column text in add name c c false
        let rational = exact && result.Spaces |> Array.forall (fun s -> match s.Value with RationalValue _ -> true | RadicalValue _ -> false)
        let jCells, jShown =
            if not known || not complete then null, null
            else
                let blocks = rows |> Array.collect (fun (cell, display, _, sizes) -> [| for size in sizes do for k in 1 .. size -> cell, display, k < size |])
                assertion (blocks.Length = n) "J is n × n"
                let matrix pick = Array.init n (fun i -> Array.init n (fun j ->
                    if i = j then pick blocks[i] elif j = i + 1 && (let _, _, inside = blocks[i] in inside) then "1" else "0"))
                matrix (fun (cell, _, _) -> cell), matrix (fun (_, display, _) -> display)
        if rows.Length > 0 then
            add "λ" (column (fun (cell, _, _, _) -> cell)) (column (fun (_, display, _, _) -> display)) false
            numbers "alg" (fun (_, _, algebraic, _) -> string algebraic)
            if known then
                numbers "geo" (fun (_, _, _, sizes) -> string sizes.Length)
                let width = rows |> Array.map (fun (_, _, _, sizes) -> sizes.Length) |> Array.max
                let blocks = rows |> Array.map (fun (_, _, _, sizes) -> Array.init width (fun k -> string (List.tryItem k sizes |> Option.defaultValue 0)))
                add "blocks" blocks blocks false
        if not (isNull jCells) then add "J" jCells jShown rational
        let sideBySide (pick: JordanSpace -> Basis) =
            let parts = result.Spaces |> Array.map (pick >> cellTexts)
            let columns = [| for part in parts do for j in 0 .. part.GetLength 1 - 1 -> part[*, j] |]
            assertion (columns.Length = n) "P is n × n"
            Array2D.init n n (fun i j -> columns[j][i])
        let p = if exact then sideBySide _.Columns else null
        if exact then
            let cells = Limits.jagged p
            add "P" cells cells rational
        let steps, allWarnings =
            if not request.ShowSteps then [||], warnings.ToArray()
            else
                let trace () = EigenSteps.textTrace true token
                let head, factors, tail = trace (), trace (), trace ()
                EigenSteps.characteristic head x spectrum.Polynomial
                let roots, quadratics, unsplit = factorLists spectrum
                EigenSteps.factorization factors spectrum.Polynomial roots quadratics unsplit
                let first = result.Spaces |> Array.map _.Algebraic |> Array.scan (+) 0
                let small = n * n <= EigenSteps.cellLimit
                let spaceTraces =
                    result.Spaces |> Array.mapi (fun i s ->
                        let trace = trace ()
                        let shift =
                            match s.Value with
                            | _ when not small || s.Conjugate.IsSome -> null
                            | RationalValue r when r.IsZero -> null
                            | RationalValue r -> x |> Array2D.mapi (fun a b v -> string (if a = b then Rational.Subtract(v, r) else v))
                            | RadicalValue q ->
                                x |> Array2D.mapi (fun a b v -> if a = b then Radical.format (Radical.subtract (Radical.ofRational q.D v) q) else string v)
                        let isZero = match s.Value with RationalValue r -> r.IsZero | RadicalValue _ -> false
                        EigenSteps.jordanValue trace n
                            { Number = i + 1; Value = valueText s.Value; IsZero = isZero; Multiplicity = s.Algebraic; Shift = shift
                              Ranks = s.Ranks; Sizes = s.Sizes; Conjugate = Option.map ((+) 1) s.Conjugate; FirstColumn = first[i] + 1
                              Columns = (if small then cellTexts s.Columns else null); Factors = s.Factors }
                        trace)
                let factorTraces =
                    result.Factors |> Array.mapi (fun i f ->
                        let trace = trace ()
                        let value = if small && not (isNull f.Image) then Array2D.map string f.Image else null
                        EigenSteps.jordanFactor trace n (i + 1) f.Source.Factor f.Source.Multiplicity value f.Ranks f.Sizes
                        trace)
                if small && not (isNull jCells) then
                    if exact then EigenSteps.jordanForm tail p (array2D jShown) (sideBySide _.Image)
                    else EigenSteps.jordanApproximate tail (array2D jShown)
                let own = Array.append spaceTraces factorTraces
                EigenSteps.assemble (Array.append head.Steps factors.Steps) (own |> Array.map _.Steps) tail.Steps
                                    (Seq.concat [ warnings :> seq<string>; head.Warnings; factors.Warnings; own |> Seq.collect _.Warnings; tail.Warnings ])
        CalculationResult(outputs.ToArray(), steps, status, Nullable(), allWarnings)

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Operation, request.Mode with
        | "char-poly", ArithmeticMode.Exact ->
            let x = Expression.readExact "A" token request.A
            orderCheck x
            let coefficients, _, _ = exactCharacteristic token x
            let text = coefficients |> Array.map (fun c -> c.ToString())
            let trace = EigenSteps.textTrace request.ShowSteps token
            if request.ShowSteps then EigenSteps.characteristic trace x coefficients
            CalculationResult([| polynomialOutput text text |], trace.Steps, "", Nullable(), trace.Warnings)
        | "char-poly", ArithmeticMode.Float ->
            let x = Expression.readFloat request.Limits "A" token request.A
            orderCheck x
            let c = Poly.berkowitzFloat token x |> Array.map (fun v -> v + 0.0)
            let format v =
                if not (Double.IsFinite v) then Limits.fail "Arithmetic produced an out-of-range result."
                Limits.roundTrip v
            let cells = Array.map format c
            let display = Array.map (Limits.display request.Precision) c
            // The residual: the coefficients against those multiplied out from Math.NET's eigenvalues, relative to
            // the latter (whose leading 1 keeps the norm at least 1).
            let fromEigenvalues = DenseMatrix.OfArray(x).Evd().EigenValues.ToArray() |> Poly.fromRoots
            let norm (v: double array) = sqrt (Array.sumBy (fun e -> e * e) v)
            let residual = norm (Array.map2 (-) c fromEigenvalues) / norm fromEigenvalues
            let warnings =
                if not (Double.IsFinite residual) || residual > 100.0 * request.Tolerance then
                    [| "Floating-point characteristic polynomial coefficients are unreliable for large or ill-conditioned matrices." |]
                else [||]
            let reported = if Double.IsFinite residual then Nullable(residual) else Nullable()
            let trace = EigenSteps.textTrace request.ShowSteps token
            if request.ShowSteps then
                let n = x.GetLength 0
                let tr = Seq.sum (seq { for i in 0 .. n - 1 -> x[i,i] })
                EigenSteps.characteristicFloat trace (Limits.display request.Precision) x c tr (DenseMatrix.OfArray(x).Determinant())
            CalculationResult([| polynomialOutput cells display |], trace.Steps, "", reported, Array.append warnings trace.Warnings)
        | "eigen", ArithmeticMode.Exact -> exactEigen request token
        | "min-poly", ArithmeticMode.Exact -> minimalPolynomial request token
        | "jordan", ArithmeticMode.Exact -> jordanForm request token
        // Floating-point eigen is exactly as in v0.5.0 (D8).
        | "eigen", _ -> Numeric.run request token
        | _ -> Limits.fail "Unknown operation."
