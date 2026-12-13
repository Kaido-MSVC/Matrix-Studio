namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra.Double

/// The characteristic polynomial and exact eigenvalues (v0.6.0, report sections 2.2–2.4). Stage 1: char-poly in
/// both modes. Stage 2: the eigenvalues (spectrum). Stage 3: exact eigen (eigenspaces, multiplicities,
/// diagonalization). Floating-point eigen stays in Numeric.run, unchanged (D8).
module internal Eigen =
    let operations = [| "char-poly"; "eigen" |]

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
    /// of its roots (λ≈), sorted as D11 (empty when they are not finite).
    type Unresolved = { Factor: Rational[]; Multiplicity: int; Irreducible: bool; Roots: Complex[] }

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
                unresolved.Add { Factor = unscale left l; Multiplicity = multiplicity; Irreducible = left.Length <= 4; Roots = [||] }
        let unresolved =
            if unresolved.Count = 0 then unresolved.ToArray()
            else
                let roots = assignRoots approximations values [ for u in unresolved -> u.Factor, u.Multiplicity ]
                unresolved.ToArray() |> Array.mapi (fun i u -> { u with Roots = roots[i] })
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

    /// N(A − λI) for a rational λ: Bareiss (textbook past 16,384 bits), read as Spaces reads N(A).
    let private rationalSpace (token: CancellationToken) (x: Rational[,]) (lambda: Rational) =
        let n = x.GetLength 0
        let field = Elimination.rationalField
        let m = Array2D.init n n (fun i j -> if i = j then Rational.Subtract(x[i,j], lambda) else x[i,j])
        let reduced, pivots, _ = Elimination.eliminate field (Trace(field, false, token)) false token true n m
        snd (Elimination.solutions field reduced pivots n 0)

    /// N(A − λI) for λ in ℚ(√d): the textbook elimination in that field (Elimination is generic over Field).
    let private radicalSpace (token: CancellationToken) (x: Rational[,]) (lambda: Quadratic) =
        let n = x.GetLength 0
        let field = Radical.field lambda.D
        let m = Array2D.init n n (fun i j ->
            let entry = Radical.ofRational lambda.D x[i,j]
            if i = j then Radical.subtract entry lambda else entry)
        let reduced, pivots, _ = Elimination.reduce field (Trace(field, false, token)) true 0.0 n m
        snd (Elimination.solutions field reduced pivots n 0)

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

    /// An approximation as a cell: "≈1.3247179572", "≈-0.66+0.56i" (format: the number format of the cell).
    let private approximationText (format: double -> string) (z: Complex) =
        if abs z.Imaginary <= 1e-12 * (1.0 + abs z.Real) then "≈" + format (z.Real + 0.0)
        else
            let sign = if z.Imaginary >= 0.0 then "+" else ""
            $"≈{format (z.Real + 0.0)}{sign}{format z.Imaginary}i"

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
          Warnings: string[] }

    let decompose integerBasis (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let spectrum = spectrum token x
        // Eigenspaces in the order of λ, computed in parallel (they are independent); the conjugate of an
        // irrational λ takes the conjugate basis (A is rational) instead of a second elimination. An exception in
        // one of them comes out as itself, not wrapped in an AggregateException: cancellation first, else the
        // first one (for example the 16,384-bit message).
        let isConjugateOfEarlier i =
            match fst spectrum.Values[i] with
            | RadicalValue q ->
                let conjugate = valueText (RadicalValue (Radical.conjugate q))
                spectrum.Values[.. i - 1] |> Array.exists (fun (v, _) -> valueText v = conjugate)
            | RationalValue _ -> false
        let own =
            try
                Array.Parallel.init spectrum.Values.Length (fun i ->
                    token.ThrowIfCancellationRequested()
                    if isConjugateOfEarlier i then None
                    else
                        match fst spectrum.Values[i] with
                        | RationalValue r ->
                            let b = rationalSpace token x r
                            Some (RationalBasis (if integerBasis then Spaces.integerColumns b else b))
                        | RadicalValue q ->
                            let b = radicalSpace token x q
                            Some (RadicalBasis (if integerBasis then Radical.integerColumns b else b)))
            with :? AggregateException as e ->
                let inner = e.Flatten().InnerExceptions
                let first = inner |> Seq.tryFind (fun x -> x :? OperationCanceledException) |> Option.defaultValue inner[0]
                Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(first).Throw()
                [||]
        token.ThrowIfCancellationRequested()
        let byText = Collections.Generic.Dictionary<string, Basis>()
        let spaces =
            spectrum.Values |> Array.mapi (fun i (value, algebraic) ->
                let basis =
                    match own[i], value with
                    | Some b, _ -> b
                    | None, RadicalValue q ->
                        match byText[valueText (RadicalValue (Radical.conjugate q))] with
                        | RadicalBasis other -> RadicalBasis (Array2D.map Radical.conjugate other)
                        | RationalBasis _ -> invalidOp "Internal check failed: the basis of a conjugate."
                    | None, RationalValue _ -> invalidOp "Internal check failed: a rational basis."
                byText[valueText value] <- basis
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
        let symmetric = seq { for i in 0 .. n - 1 do for j in 0 .. i - 1 -> Rational.Subtract(x[i,j], x[j,i]).IsZero } |> Seq.forall id
        // Real or not matters only for a diagonalizable A (diagonalizable over ℝ or only over ℂ).
        let allReal =
            diagonalizable
            && (spaces |> Array.forall (fun (value, _, _) -> isRealValue value))
            && spectrum.Unresolved |> Array.forall (fun u ->
                match realRootCount token symmetric u.Factor with
                | Some c -> c = u.Factor.Length - 1
                | None ->
                    if not (warnings.Contains "Whether every eigenvalue is real was decided from approximations.") then
                        warnings.Add "Whether every eigenvalue is real was decided from approximations."
                    u.Roots |> Array.forall (fun z -> abs z.Imaginary <= 1e-12 * (1.0 + abs z.Real)))
        if spectrum.Unresolved.Length > 0 then
            warnings.Insert(0, "Some eigenvalues are roots of a factor of degree 3 or more; they are shown as decimal approximations, without eigenvectors.")
            if diagonalizable then warnings.Add "P and D are not shown: some eigenvalues have no exact form."
            if spectrum.Unresolved |> Array.exists (fun u -> u.Multiplicity > 1) then
                warnings.Add "Some factors q(λ) divide p(λ) more than once; λ≈ lists each of their roots once."
        { Spectrum = spectrum; Spaces = spaces; Diagonalizable = diagonalizable; AllReal = allReal; Warnings = warnings.ToArray() }

    /// Exact eigen as a calculation: decompose, then the outputs of D7 as text.
    let exactEigen (request: CalculationRequest) (token: CancellationToken) =
        let x = Expression.readExact "A" token request.A
        Limits.square (x.GetLength 0) (x.GetLength 1)
        let n = x.GetLength 0
        if n > eigenOrder then Limits.fail $"Exact eigenvalues support at most {eigenOrder} × {eigenOrder} matrices."
        let result = decompose request.IntegerBasis token x
        let spectrum, spaces, diagonalizable = result.Spectrum, result.Spaces, result.Diagonalizable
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
            let roots = spectrum.Unresolved |> Array.collect (fun u -> u.Roots) |> Array.sortWith compareApproximations
            if roots.Length > 0 then
                let cells = roots |> Seq.map (approximationText Limits.roundTrip) |> column
                let display = roots |> Seq.map (approximationText (Limits.display request.Precision)) |> column
                outputs.Add(ResultMatrix("λ≈", cells, display, false))
        if diagonalizable && spectrum.Unresolved.Length = 0 then
            // P: the eigenspace bases side by side in the order of λ; D: each λ repeated alg times. AP = PD holds
            // column by column (checked above, each column in its own field).
            let pColumns = spaces |> Array.collect (fun (_, _, basis) ->
                let cells = cellTexts basis
                Array.init (cells.GetLength 1) (fun j -> Array.init n (fun r -> cells[r,j])))
            let diagonal = spaces |> Array.collect (fun (v, a, _) -> Array.create a (valueText v))
            assertion (pColumns.Length = n && diagonal.Length = n) "P and D are n × n"
            let rational = spaces |> Array.forall (fun (_, _, b) -> match b with RationalBasis _ -> true | _ -> false)
            outputs.Add(textOutput "P" (Array.init n (fun r -> Array.init n (fun c -> pColumns[c][r]))) rational)
            outputs.Add(textOutput "D" (Array.init n (fun r -> Array.init n (fun c -> if r = c then diagonal[r] else "0"))) rational)
        CalculationResult(outputs.ToArray(), [||], status, Nullable(), result.Warnings)

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Operation, request.Mode with
        | "char-poly", ArithmeticMode.Exact ->
            let x = Expression.readExact "A" token request.A
            orderCheck x
            let coefficients, _, _ = exactCharacteristic token x
            let text = coefficients |> Array.map (fun c -> c.ToString())
            CalculationResult([| polynomialOutput text text |], [||], "", Nullable(), [||])
        | "char-poly", ArithmeticMode.Float ->
            let x = Expression.readFloat "A" token request.A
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
            CalculationResult([| polynomialOutput cells display |], [||], "", reported, warnings)
        | "eigen", ArithmeticMode.Exact -> exactEigen request token
        // Floating-point eigen is exactly as in v0.5.0 (D8).
        | "eigen", _ -> Numeric.run request token
        | _ -> Limits.fail "Unknown operation."
