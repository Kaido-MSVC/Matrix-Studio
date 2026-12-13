namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra.Double

/// The characteristic polynomial and exact eigenvalues (v0.6.0, report sections 2.2–2.4). Stage 1: char-poly in
/// both modes. Stage 2: the eigenvalues (spectrum). Floating-point eigen stays in Numeric.run.
module internal Eigen =
    let operations = [| "char-poly" |]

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

    /// The spectrum of a square rational matrix (report 2.3): p_LA by Berkowitz; its square-free parts (a modular
    /// test, else Yun's decomposition, limited to limit bits: risk R2); the integer roots of each part by p-adic
    /// lifting (complete); quadratic factors (a remaining degree 2 at once, from degree 4 on from pairs of
    /// approximate roots, each verified by exact division); the rest unsplit. approximate gives the approximate
    /// roots of a monic polynomial in μ (Poly.approximateRoots; tests pass poor ones). Cancellable between steps.
    let spectrumWith limit (approximate: Rational[] -> Complex[]) (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let polynomial, la, integers = exactCharacteristic token x
        let _, l = Poly.toInteger x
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
                    let asRational = rest |> Array.map (fun c -> Rational.Create(c, BigInteger.One))
                    Poly.quadraticFactors token rest (approximate asRational)
                else [||], rest
            for q in quadratics do
                for root in quadraticRoots q l do values.Add(RadicalValue root, multiplicity)
            if left.Length > 1 then
                let factor = unscale left l
                let roots =
                    approximate factor
                    |> Array.filter (fun z -> Double.IsFinite z.Real && Double.IsFinite z.Imaginary)
                    |> Array.sortWith compareApproximations
                unresolved.Add { Factor = factor; Multiplicity = multiplicity; Irreducible = left.Length <= 4
                                 Roots = if roots.Length = left.Length - 1 then roots else [||] }
        let degree = (values |> Seq.sumBy snd) + (unresolved |> Seq.sumBy (fun u -> u.Multiplicity * (u.Factor.Length - 1)))
        assertion (degree = n) "the multiplicities add up to n"
        { Polynomial = polynomial
          Values = values.ToArray() |> Array.sortWith (fun (x, _) (y, _) -> compareValues x y)
          Unresolved = unresolved.ToArray() }

    let spectrum token x = spectrumWith Poly.bitLimit Poly.approximateRoots token x

    /// The output p(λ): one row of coefficients, highest power first. Not reusable as a matrix.
    let private polynomialOutput (cells: string array) (display: string array) =
        ResultMatrix("p(λ)", [| cells |], [| display |], false)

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
        | _ -> Limits.fail "Unknown operation."
