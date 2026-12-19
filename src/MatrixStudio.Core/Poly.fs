namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra.Double

/// Polynomials in λ for the characteristic polynomial (v0.6.0). A polynomial is its coefficients, highest power
/// first: [| 1; -5; 6 |] is λ² − 5λ + 6. The characteristic polynomial is p(λ) = det(λI − A), monic, with
/// c₁ = −tr(A) and cₙ = (−1)ⁿ det(A).
module internal Poly =
    /// Raised when an integer of Berkowitz or Faddeev–LeVerrier grows past the bit limit.
    exception TooLarge

    /// The bit limit of every exact intermediate (Rational.Create has the same).
    let bitLimit = 16384L

    /// Fewer rows than this in one matrix product are computed on the calling thread (as Elimination does).
    let private parallelRows = 8

    let private bounded limit (value: BigInteger) =
        if value.GetBitLength() > limit then raise TooLarge
        value

    /// rows × columns values, in parallel from parallelRows rows on; the order of the results does not depend on it.
    /// TooLarge inside the parallel loop arrives wrapped in an AggregateException: it is raised again as itself, so
    /// the fallback to Faddeev–LeVerrier sees it.
    let private initRows rows (f: int -> 'T) =
        if rows >= parallelRows then
            try Array.Parallel.init rows f
            with :? AggregateException as e when e.InnerExceptions |> Seq.exists (function TooLarge -> true | _ -> false) ->
                raise TooLarge
        else Array.init rows f

    /// M·x for the leading r × r block of m.
    let private leadingProduct limit (m: BigInteger[,]) r (x: BigInteger[]) =
        initRows r (fun i ->
            let mutable s = BigInteger.Zero
            for j in 0 .. r - 1 do s <- s + m[i,j] * x[j]
            bounded limit s)

    /// Berkowitz' division-free algorithm: the coefficients of det(λI − M) for an integer matrix M, highest power
    /// first (c₀ = 1). For each leading block it multiplies the previous coefficients by the Toeplitz column
    /// 1, −m[r,r], −R·C, −R·M·C, …, −R·M^(r−1)·C (R the row and C the column beside the block). O(n⁴) products;
    /// TooLarge when an integer exceeds limit bits.
    let berkowitz limit (token: CancellationToken) (m: BigInteger[,]) =
        let n = m.GetLength 0
        let mutable v = [| BigInteger.One; bounded limit (-m[0,0]) |]
        for r in 1 .. n - 1 do
            token.ThrowIfCancellationRequested()
            let toeplitz = Array.zeroCreate<BigInteger> (r + 2)
            toeplitz[0] <- BigInteger.One
            toeplitz[1] <- -m[r,r]
            let mutable x = Array.init r (fun i -> m[i,r])
            for k in 0 .. r - 1 do
                let mutable s = BigInteger.Zero
                for j in 0 .. r - 1 do s <- s + m[r,j] * x[j]
                toeplitz[k + 2] <- bounded limit (-s)
                if k < r - 1 then x <- leadingProduct limit m r x
            let previous = v
            v <- Array.init (r + 2) (fun i ->
                    let mutable s = BigInteger.Zero
                    for j in 0 .. min i r do s <- s + toeplitz[i - j] * previous[j]
                    bounded limit s)
        v

    /// Faddeev–LeVerrier on an integer matrix: M₁ = I, cₖ = −tr(A·Mₖ)/k, Mₖ₊₁ = A·Mₖ + cₖI. Every cₖ and Mₖ is an
    /// integer (the division by k is exact). Slower than Berkowitz (n matrix products) but its integers grow about
    /// half as fast on Hilbert-like matrices: the fallback when Berkowitz exceeds the limit.
    let faddeev limit (token: CancellationToken) (a: BigInteger[,]) =
        let n = a.GetLength 0
        let c = Array.zeroCreate<BigInteger> (n + 1)
        c[0] <- BigInteger.One
        let mutable m = Array2D.init n n (fun i j -> if i = j then BigInteger.One else BigInteger.Zero)
        for k in 1 .. n do
            token.ThrowIfCancellationRequested()
            let current = m
            let rows = initRows n (fun i ->
                Array.init n (fun j ->
                    let mutable s = BigInteger.Zero
                    for t in 0 .. n - 1 do s <- s + a[i,t] * current[t,j]
                    bounded limit s))
            let mutable trace = BigInteger.Zero
            for i in 0 .. n - 1 do trace <- trace + rows[i][i]
            let mutable remainder = BigInteger.Zero
            let ck = BigInteger.DivRem(-trace, BigInteger(k), &remainder)
            if not remainder.IsZero then raise (InvalidOperationException("Internal check failed: Faddeev–LeVerrier division."))
            c[k] <- bounded limit ck
            m <- Array2D.init n n (fun i j -> if i = j then bounded limit (rows[i][j] + ck) else rows[i][j])
        c

    /// p(M) for the integer matrix M and integer coefficients c (Horner: B ← B·M + cₖI). No bit limit (n ≤ 32).
    let valueAt (token: CancellationToken) (m: BigInteger[,]) (c: BigInteger[]) =
        let n = m.GetLength 0
        let mutable b = Array2D.init n n (fun i j -> if i = j then c[0] else BigInteger.Zero)
        for k in 1 .. c.Length - 1 do
            token.ThrowIfCancellationRequested()
            let current = b
            let rows = initRows n (fun i ->
                Array.init n (fun j ->
                    let mutable s = BigInteger.Zero
                    for t in 0 .. n - 1 do s <- s + current[i,t] * m[t,j]
                    if i = j then s + c[k] else s))
            b <- Array2D.init n n (fun i j -> rows[i][j])
        b

    /// Whether p(M) = 0, exactly: the Cayley–Hamilton check and m(A) = 0.
    let vanishesAt token m c = valueAt token m c |> Seq.cast<BigInteger> |> Seq.forall _.IsZero

    /// The product of two square integer matrices, divided by the GCD of its entries (the rank stays the same).
    let primitiveProduct (a: BigInteger[,]) (b: BigInteger[,]) =
        let n = a.GetLength 0
        let rows = initRows n (fun i ->
            Array.init n (fun j ->
                let mutable s = BigInteger.Zero
                for t in 0 .. n - 1 do s <- s + a[i,t] * b[t,j]
                s))
        let content = rows |> Array.fold (Array.fold (fun g v -> BigInteger.GreatestCommonDivisor(g, v))) BigInteger.Zero
        Array2D.init n n (fun i j -> if content.IsZero then BigInteger.Zero else rows[i][j] / content)

    /// L·A with L the least common multiple of A's denominators: an integer matrix and L.
    let toInteger (a: Rational[,]) =
        let mutable l = BigInteger.One
        a |> Array2D.iter (fun v -> if not v.Denominator.IsOne then l <- l / BigInteger.GreatestCommonDivisor(l, v.Denominator) * v.Denominator)
        Array2D.map (fun (v: Rational) -> v.Numerator * (l / v.Denominator)) a, l

    /// The exact characteristic polynomial of a square rational matrix, from L·A: p_A(λ) = L⁻ⁿ·p_LA(Lλ), so the
    /// k-th coefficient is the k-th of p_LA over Lᵏ. Berkowitz first; Faddeev–LeVerrier when an integer of Berkowitz
    /// exceeds limit bits; "An intermediate fraction exceeds 16,384 bits." when that does too. Also returns L·A
    /// and the integer coefficients of p_LA (for the Cayley–Hamilton check). useBerkowitz false (tests) starts with
    /// Faddeev–LeVerrier.
    let characteristicWith limit useBerkowitz (token: CancellationToken) (a: Rational[,]) =
        let la, l = toInteger a
        let faddeevOrFail () =
            try faddeev limit token la
            with TooLarge -> Limits.fail "An intermediate fraction exceeds 16,384 bits."
        let integers =
            if useBerkowitz then
                try berkowitz limit token la with TooLarge -> faddeevOrFail ()
            else faddeevOrFail ()
        let mutable power = BigInteger.One
        let coefficients =
            integers |> Array.mapi (fun k c ->
                if k > 0 then power <- power * l
                Rational.Create(c, power))
        coefficients, la, integers

    let characteristic token a = characteristicWith bitLimit true token a

    // ---- Polynomial arithmetic over ℚ (for det(λI − A) by cofactor expansion: tests now, steps in stage 4). ----

    /// Without leading zeros; the zero polynomial is [| 0 |].
    let private trim (p: Rational[]) =
        match p |> Array.tryFindIndex (fun c -> not c.IsZero) with
        | Some k -> p[k..]
        | None -> [| Rational.Zero |]

    let add (p: Rational[]) (q: Rational[]) =
        let n = max p.Length q.Length
        let at (x: Rational[]) i = let k = i - (n - x.Length) in if k >= 0 then x[k] else Rational.Zero
        trim (Array.init n (fun i -> Rational.Add(at p i, at q i)))

    let multiply (p: Rational[]) (q: Rational[]) =
        let r = Array.create (p.Length + q.Length - 1) Rational.Zero
        for i in 0 .. p.Length - 1 do
            for j in 0 .. q.Length - 1 do r[i + j] <- Rational.Add(r[i + j], Rational.Multiply(p[i], q[j]))
        trim r

    let scale (c: Rational) (p: Rational[]) = trim (Array.map (fun v -> Rational.Multiply(c, v)) p)

    /// The entry (i, j) of λI − A as a polynomial: λ − aᵢᵢ on the diagonal, −aᵢⱼ elsewhere.
    let entry (a: Rational[,]) i j =
        let negative = Rational.Subtract(Rational.Zero, a[i,j])
        if i = j then trim [| Rational.One; negative |] else [| negative |]

    /// det(λI − A) by cofactor expansion along the first row, recursively (O(n!): small matrices only).
    let expansion (a: Rational[,]) =
        let rec det (rows: int list) (columns: int list) =
            match rows with
            | [] -> [| Rational.One |]
            | r :: rest ->
                columns
                |> List.mapi (fun k c ->
                    let term = multiply (entry a r c) (det rest (List.filter ((<>) c) columns))
                    if k % 2 = 0 then term else scale (Rational.Create(BigInteger.MinusOne, BigInteger.One)) term)
                |> List.fold add [| Rational.Zero |]
        let n = a.GetLength 0
        det [ 0 .. n - 1 ] [ 0 .. n - 1 ]

    // ---- Floating point ----

    /// Berkowitz in double precision (the same recurrence as berkowitz).
    let berkowitzFloat (token: CancellationToken) (m: double[,]) =
        let n = m.GetLength 0
        let mutable v = [| 1.0; -m[0,0] |]
        for r in 1 .. n - 1 do
            token.ThrowIfCancellationRequested()
            let toeplitz = Array.zeroCreate<double> (r + 2)
            toeplitz[0] <- 1.0
            toeplitz[1] <- -m[r,r]
            let mutable x = Array.init r (fun i -> m[i,r])
            for k in 0 .. r - 1 do
                let mutable s = 0.0
                for j in 0 .. r - 1 do s <- s + m[r,j] * x[j]
                toeplitz[k + 2] <- -s
                if k < r - 1 then
                    let current = x
                    x <- Array.init r (fun i ->
                        let mutable t = 0.0
                        for j in 0 .. r - 1 do t <- t + m[i,j] * current[j]
                        t)
            let previous = v
            v <- Array.init (r + 2) (fun i ->
                    let mutable s = 0.0
                    for j in 0 .. min i r do s <- s + toeplitz[i - j] * previous[j]
                    s)
        v

    /// The real coefficients of Π (λ − zᵢ), highest power first (the imaginary parts of conjugate pairs cancel).
    let fromRoots (roots: Complex seq) =
        let mutable c = [| Complex.One |]
        for z in roots do
            let previous = c
            c <- Array.init (previous.Length + 1) (fun i ->
                    (if i < previous.Length then previous[i] else Complex.Zero) - (if i > 0 then z * previous[i - 1] else Complex.Zero))
        c |> Array.map (fun z -> z.Real)

    // ---- Integer polynomials (highest power first), for factoring p_LA (v0.6.0 stage 2, report 2.3) ----
    // p_LA is monic with integer coefficients, so its rational roots are integers, and every eigenvalue of L·A
    // lies in [−N, N] with N = ‖L·A‖∞ (the largest absolute row sum).

    /// Without leading zeros; the zero polynomial is [||].
    let trimInteger (p: BigInteger[]) =
        match p |> Array.tryFindIndex (fun c -> not c.IsZero) with
        | Some k -> p[k..]
        | None -> [||]

    let evaluate (p: BigInteger[]) (x: BigInteger) = p |> Array.fold (fun acc c -> acc * x + c) BigInteger.Zero

    let derivativeInteger (p: BigInteger[]) =
        let d = p.Length - 1
        Array.init (max d 0) (fun i -> p[i] * BigInteger(d - i))

    /// p ÷ (λ − r): the quotient and the remainder p(r).
    let syntheticDivision (p: BigInteger[]) (r: BigInteger) =
        let quotient = Array.zeroCreate<BigInteger> (p.Length - 1)
        let mutable acc = BigInteger.Zero
        for i in 0 .. p.Length - 2 do
            acc <- acc * r + p[i]
            quotient[i] <- acc
        quotient, acc * r + p[p.Length - 1]

    /// p ÷ q for a monic q: Some quotient when the division is exact, None otherwise.
    let tryDivideMonic (p: BigInteger[]) (q: BigInteger[]) =
        if q.Length = 0 || not q[0].IsOne then raise (InvalidOperationException("Internal check failed: monic divisor."))
        let p = trimInteger p
        if p.Length = 0 then Some [||]
        elif p.Length < q.Length then None
        else
            let r = Array.copy p
            let quotient = Array.zeroCreate<BigInteger> (p.Length - q.Length + 1)
            for i in 0 .. quotient.Length - 1 do
                let c = r[i]
                quotient[i] <- c
                if not c.IsZero then
                    for j in 0 .. q.Length - 1 do r[i + j] <- r[i + j] - c * q[j]
            if r |> Array.forall (fun v -> v.IsZero) then Some quotient else None

    let private divideMonic p q =
        match tryDivideMonic p q with
        | Some quotient -> quotient
        | None -> raise (InvalidOperationException("Internal check failed: exact polynomial division."))

    let private subtractInteger (p: BigInteger[]) (q: BigInteger[]) =
        let n = max p.Length q.Length
        let at (x: BigInteger[]) i = let k = i - (n - x.Length) in if k >= 0 then x[k] else BigInteger.Zero
        trimInteger (Array.init n (fun i -> at p i - at q i))

    /// p divided by the GCD of its coefficients, with a positive leading coefficient.
    let private primitivePart limit (p: BigInteger[]) =
        let p = trimInteger p
        if p.Length = 0 then p
        else
            let content = p |> Array.fold (fun g c -> BigInteger.GreatestCommonDivisor(g, c)) BigInteger.Zero
            let divisor = if p[0].Sign < 0 then -content else content
            p |> Array.map (fun c -> bounded limit (c / divisor))

    /// GCD over ℤ by the primitive polynomial remainder sequence (each pseudo-remainder made primitive), with a
    /// positive leading coefficient. TooLarge past limit bits (risk R2: repeated irrational factors with large
    /// coefficients).
    let gcdInteger limit (token: CancellationToken) (a: BigInteger[]) (b: BigInteger[]) =
        let mutable x = primitivePart limit a
        let mutable y = primitivePart limit b
        if x.Length < y.Length then
            let t = x
            x <- y
            y <- t
        let mutable result = None
        while result.IsNone do
            token.ThrowIfCancellationRequested()
            if y.Length = 0 then result <- Some x
            elif y.Length = 1 then result <- Some [| BigInteger.One |]
            else
                let mutable r = x
                let lead = y[0]
                while r.Length >= y.Length do
                    let lr = r[0]
                    let next = Array.init r.Length (fun i -> bounded limit (lead * r[i] - (if i < y.Length then lr * y[i] else BigInteger.Zero)))
                    r <- primitivePart limit next[1..]
                x <- y
                y <- r
        result.Value

    let multiplyInteger (p: BigInteger[]) (q: BigInteger[]) =
        let r = Array.create (p.Length + q.Length - 1) BigInteger.Zero
        for i in 0 .. p.Length - 1 do
            for j in 0 .. q.Length - 1 do r[i + j] <- r[i + j] + p[i] * q[j]
        r

    /// The least common multiple of two monic integer polynomials (monic too). TooLarge from the GCD.
    let lcmInteger limit (token: CancellationToken) (p: BigInteger[]) (q: BigInteger[]) =
        multiplyInteger p (divideMonic q (gcdInteger limit token p q)) |> Array.map (bounded limit)

    /// Yun's square-free decomposition of a monic f: [s₁; s₂; …] with f = Π sⱼ^j, each sⱼ monic and square-free
    /// (s = [| 1 |] when no factor has multiplicity j). TooLarge from the GCD (R2).
    let yun limit (token: CancellationToken) (f: BigInteger[]) =
        let derivative = derivativeInteger f
        let a0 = gcdInteger limit token f derivative
        let mutable b = divideMonic f a0
        let mutable d = subtractInteger (divideMonic derivative a0) (derivativeInteger b)
        let parts = ResizeArray<BigInteger[]>()
        while b.Length > 1 do
            token.ThrowIfCancellationRequested()
            let s = if d.Length = 0 then b else gcdInteger limit token b d
            parts.Add s
            b <- divideMonic b s
            let c = if d.Length = 0 then [||] else divideMonic d s
            d <- subtractInteger c (derivativeInteger b)
        parts.ToArray()

    // ---- Modulo a small prime ----

    /// The primes below 2^20, for the modular tests (below 2^16) and for square factors of integers.
    let private primes =
        lazy (
            let limit = 1 <<< 20
            let composite = Array.zeroCreate<bool> limit
            let found = ResizeArray<int>()
            for i in 2 .. limit - 1 do
                if not composite[i] then
                    found.Add i
                    let mutable j = int64 i * int64 i
                    while j < int64 limit do
                        composite[int j] <- true
                        j <- j + int64 i
            found.ToArray())

    let private modulo (v: BigInteger) (m: BigInteger) =
        let r = BigInteger.Remainder(v, m)
        if r.Sign < 0 then r + m else r

    let private reduceModulo (p: BigInteger[]) (prime: int64) = p |> Array.map (fun c -> int64 (modulo c (BigInteger prime)))

    /// The degree of gcd(a, b) over GF(p); −1 when both are zero.
    let private gcdDegreeModulo (a: int64[]) (b: int64[]) (p: int64) =
        let trim (x: int64[]) = match x |> Array.tryFindIndex ((<>) 0L) with Some k -> x[k..] | None -> [||]
        let inverse (v: int64) = int64 (BigInteger.ModPow(BigInteger v, BigInteger(p - 2L), BigInteger p))
        let mutable x = trim a
        let mutable y = trim b
        while y.Length > 0 do
            let mutable r = x
            let lead = inverse y[0]
            while r.Length >= y.Length && r.Length > 0 do
                let f = r[0] * lead % p
                r <- trim (Array.init r.Length (fun i -> ((r[i] - (if i < y.Length then f * y[i] % p else 0L)) % p + p) % p))
            x <- y
            y <- r
        x.Length - 1

    /// Whether f mod p keeps its degree and has no repeated root over GF(p): then p divides neither the leading
    /// coefficient nor the discriminant, and f has no repeated factor over ℚ either.
    let squareFreeModulo (f: BigInteger[]) (p: int) =
        let fp = reduceModulo f (int64 p)
        fp[0] <> 0L && gcdDegreeModulo fp (reduceModulo (derivativeInteger f) (int64 p)) (int64 p) = 0

    /// How many primes the quick square-free test tries before Yun's decomposition decides.
    let private quickPrimes = 30

    /// The square-free decomposition of a monic f as (sⱼ, j) with deg sⱼ ≥ 1: [(f, 1)] at once when f mod one of
    /// the first 30 primes is square-free (the usual case: no GCD over ℤ), otherwise Yun's.
    let squareFreeParts limit (token: CancellationToken) (f: BigInteger[]) =
        if f.Length <= 1 then [||]
        elif f.Length = 2 || primes.Value |> Array.take quickPrimes |> Array.exists (squareFreeModulo f) then [| f, 1 |]
        else
            yun limit token f
            |> Array.mapi (fun j s -> s, j + 1)
            |> Array.filter (fun (s, _) -> s.Length > 1)

    /// The integer roots of a monic, square-free g with |root| ≤ bound, complete (report 2.3.1). A prime p below
    /// 2^16 with g mod p square-free (so p divides neither the leading coefficient nor the discriminant); each root
    /// of g mod p (found by trying 0 … p − 1) is simple and lifts by Newton's iteration to a root modulo p^(2^k) >
    /// 2·bound; its symmetric residue is the only integer root that can reduce to it, and is kept when g vanishes
    /// there exactly. Sorted from large to small.
    let integerRoots (token: CancellationToken) (g: BigInteger[]) (bound: BigInteger) =
        if g.Length <= 1 then [||]
        else
            let prime =
                primes.Value
                |> Array.tryFind (fun p -> p < 65536 && (token.ThrowIfCancellationRequested(); squareFreeModulo g p))
            match prime with
            | None -> Limits.fail "No prime suitable for the exact root search was found."
            | Some p ->
                let bp = BigInteger p
                let derivative = derivativeInteger g
                let evaluateModulo (q: BigInteger[]) x m = q |> Array.fold (fun acc c -> modulo (acc * x + c) m) BigInteger.Zero
                /// x⁻¹ mod m (x and m coprime) by the extended Euclidean algorithm.
                let inverse (x: BigInteger) (m: BigInteger) =
                    let mutable r0, r1 = m, modulo x m
                    let mutable t0, t1 = BigInteger.Zero, BigInteger.One
                    while not r1.IsZero do
                        let q = r0 / r1
                        let r2 = r0 - q * r1
                        let t2 = t0 - q * t1
                        r0 <- r1
                        r1 <- r2
                        t0 <- t1
                        t1 <- t2
                    modulo t0 m
                let target = 2I * bound + BigInteger.One
                let gp = reduceModulo g (int64 p)
                let roots = ResizeArray<BigInteger>()
                for r0 in 0 .. p - 1 do
                    if r0 % 1024 = 0 then token.ThrowIfCancellationRequested()
                    let value = gp |> Array.fold (fun acc c -> (acc * int64 r0 + c) % int64 p) 0L
                    if value = 0L then
                        let mutable r = BigInteger r0
                        let mutable m = bp
                        while m <= target do
                            token.ThrowIfCancellationRequested()
                            m <- m * m
                            r <- modulo (r - evaluateModulo g r m * inverse (evaluateModulo derivative r m) m) m
                        let candidate = if r > m / 2I then r - m else r
                        if BigInteger.Abs candidate <= bound && (evaluate g candidate).IsZero then roots.Add candidate
                roots.ToArray() |> Array.sortDescending

    /// The Cauchy bound 1 + max|cᵢ| of the roots of a monic integer polynomial.
    let cauchyBound (f: BigInteger[]) = BigInteger.One + (f |> Array.skip 1 |> Array.fold (fun m c -> BigInteger.Max(m, BigInteger.Abs c)) BigInteger.Zero)

    /// Monic integer quadratics λ² + bλ + c dividing g, tried from pairs of approximate roots of g: b = −(z₁ + z₂)
    /// and c = z₁z₂ rounded, only when both are real and below 2^50 (where a double still rounds to the right
    /// integer). A candidate is used only when it divides g exactly (risk R3): poor approximations can only leave a
    /// factor unsplit, never give a wrong one. g has no integer roots, so a degree-2 rest after a split is a quadratic
    /// factor too. Returns the quadratics found and what is left of g.
    let quadraticFactors (token: CancellationToken) (g: BigInteger[]) (approximate: Complex[]) =
        let limit = 1125899906842624.0   // 2^50
        let used = Array.zeroCreate<bool> approximate.Length
        let found = ResizeArray<BigInteger[]>()
        let mutable rest = g
        for i in 0 .. approximate.Length - 1 do
            token.ThrowIfCancellationRequested()
            for j in i + 1 .. approximate.Length - 1 do
                if not used[i] && not used[j] && rest.Length > 3 then
                    let sum = approximate[i] + approximate[j]
                    let product = approximate[i] * approximate[j]
                    let real (z: Complex) = abs z.Imaginary <= 1e-6 * (1.0 + abs z.Real)
                    if real sum && real product && Double.IsFinite sum.Real && Double.IsFinite product.Real
                       && abs sum.Real < limit && abs product.Real < limit then
                        let q = [| BigInteger.One; BigInteger(Math.Round(-sum.Real)); BigInteger(Math.Round(product.Real)) |]
                        match tryDivideMonic rest q with
                        | Some quotient ->
                            found.Add q
                            rest <- quotient
                            // Two wrong approximations can round to a true factor (−2.85 and 3.37 give λ² − λ − 10):
                            // mark as used the approximations nearest to the roots of q, not z_i and z_j, so the roots
                            // of the other factors stay free to pair.
                            let b, c = float q[1], float q[2]
                            let root = Complex.Sqrt(Complex(b * b - 4.0 * c, 0.0))
                            for target in [ (Complex(-b, 0.0) + root) / 2.0; (Complex(-b, 0.0) - root) / 2.0 ] do
                                let mutable nearest = -1
                                for k in 0 .. approximate.Length - 1 do
                                    if not used[k]
                                       && (nearest < 0 || Complex.Abs(approximate[k] - target) < Complex.Abs(approximate[nearest] - target)) then
                                        nearest <- k
                                if nearest >= 0 then used[nearest] <- true
                        | None -> ()
        // What is left of degree 2 has no integer roots (g has none): an irreducible quadratic factor itself.
        if rest.Length = 3 && found.Count > 0 then
            found.Add rest
            rest <- [| BigInteger.One |]
        found.ToArray(), rest

    /// Whether one of the first 30 primes shows that f is square-free; false means undecided.
    let squareFreeQuickly (f: BigInteger[]) = primes.Value |> Array.take quickPrimes |> Array.exists (squareFreeModulo f)

    /// Every monic integer quadratic λ² + aλ + b dividing g, complete (v0.9.0: a parameter's special values a ± b√d must
    /// not be missed), and what is left of g. g is monic and square-free without integer roots, so each of them is
    /// irreducible; bound is at least the absolute value of every root. Modulo a prime p with g mod p square-free, a
    /// quadratic factor is one of the p² monic quadratics that divide g there; each of those lifts to exactly one
    /// factor modulo p^(2^k) (Newton's iteration on the remainder: Bairstow's method over the p-adic integers). Past
    /// twice the largest possible coefficient, the symmetric residues are the only candidate, kept when it divides g
    /// exactly.
    let allQuadraticFactors (token: CancellationToken) (g: BigInteger[]) (bound: BigInteger) =
        if g.Length < 3 || g.Length = 4 then [||], g   // a cubic with a quadratic factor would have an integer root
        elif g.Length = 3 then [| g |], [| BigInteger.One |]
        else
            match primes.Value |> Array.tryFind (fun p -> p < 65536 && (token.ThrowIfCancellationRequested(); squareFreeModulo g p)) with
            | None -> Limits.fail "No prime suitable for the exact factor search was found."
            | Some p ->
                let prime = int64 p
                let gp = reduceModulo g prime
                /// The remainder r₁λ + r₀ of g by λ² + aλ + b modulo p is 0.
                let dividesModulo (a: int64) (b: int64) =
                    let mutable u, v = 0L, 0L   // the last two coefficients of the quotient
                    for i in 0 .. gp.Length - 2 do
                        let next = ((gp[i] - a * u - b * v) % prime + prime) % prime
                        v <- u
                        u <- next
                    u = 0L && (gp[gp.Length - 1] - b * v) % prime = 0L
                /// x⁻¹ mod m (x and m coprime) by the extended Euclidean algorithm.
                let inverse (x: BigInteger) (m: BigInteger) =
                    let mutable r0, r1 = m, modulo x m
                    let mutable t0, t1 = BigInteger.Zero, BigInteger.One
                    while not r1.IsZero do
                        let q = r0 / r1
                        let r2 = r0 - q * r1
                        let t2 = t0 - q * t1
                        r0 <- r1
                        r1 <- r2
                        t0 <- t1
                        t1 <- t2
                    modulo t0 m
                /// Quotient and remainder (r₁, r₀) of f by λ² + aλ + b modulo m.
                let divide (f: BigInteger[]) a b m =
                    let r = Array.copy f
                    for i in 0 .. f.Length - 3 do
                        r[i] <- modulo r[i] m
                        r[i + 1] <- r[i + 1] - r[i] * a
                        r[i + 2] <- r[i + 2] - r[i] * b
                    r[.. f.Length - 3], modulo r[f.Length - 2] m, modulo r[f.Length - 1] m
                let largest = BigInteger.Max(2I * bound, bound * bound)
                let target = 2I * largest + BigInteger.One
                let found = ResizeArray<BigInteger[]>()
                let mutable rest = g
                for a0 in 0 .. p - 1 do
                    token.ThrowIfCancellationRequested()
                    for b0 in 0 .. p - 1 do
                        if rest.Length > 3 && dividesModulo (int64 a0) (int64 b0) then
                            let mutable a, b, m = BigInteger a0, BigInteger b0, BigInteger p
                            while m <= target do
                                token.ThrowIfCancellationRequested()
                                m <- m * m
                                let quotient, r1, r0 = divide g a b m
                                // (Δa·λ + Δb)·(s₁λ + s₀) = r₁λ + r₀ modulo λ² + aλ + b, with s the quotient's remainder.
                                let s1, s0 =
                                    let _, s1, s0 = divide (Array.append [| BigInteger.Zero; BigInteger.Zero |] quotient) a b m
                                    s1, s0
                                let t = s0 - a * s1
                                let d = inverse (t * s0 + b * s1 * s1) m
                                a <- modulo (a + (r1 * s0 - r0 * s1) * d) m
                                b <- modulo (b + (t * r0 + b * s1 * r1) * d) m
                            let symmetric (x: BigInteger) = if x > m / 2I then x - m else x
                            let a, b = symmetric a, symmetric b
                            if BigInteger.Abs a <= largest && BigInteger.Abs b <= largest then
                                match tryDivideMonic rest [| BigInteger.One; a; b |] with
                                | Some quotient ->
                                    found.Add [| BigInteger.One; a; b |]
                                    rest <- quotient
                                | None -> ()
                if rest.Length = 3 then
                    found.Add rest
                    rest <- [| BigInteger.One |]
                found.ToArray(), rest

    /// Approximate roots of a monic polynomial with rational coefficients: the eigenvalues of its companion matrix
    /// (Math.NET Evd), after the substitution λ = 2^e·t that brings the coefficients near 1, so that neither tiny
    /// nor huge coefficients leave the range of a double. For display (λ≈) and the quadratic search only.
    let approximateRoots (q: Rational[]) =
        let k = q.Length - 1
        if k < 1 then [||]
        else
            let log2 (r: Rational) = (BigInteger.Log(BigInteger.Abs r.Numerator) - BigInteger.Log r.Denominator) / Math.Log 2.0
            let e =
                [ 1 .. k ] |> List.filter (fun i -> not q[i].IsZero) |> List.map (fun i -> log2 q[i] / double i)
                |> function [] -> 0.0 | values -> List.max values
                |> Math.Round
            let scaled i =
                if q[i].IsZero then 0.0
                else double q[i].Numerator.Sign * Math.Pow(2.0, log2 q[i] - double i * e)
            let companion = DenseMatrix.OfArray(Array2D.init k k (fun r c ->
                if r = 0 then -(scaled (c + 1)) elif r = c + 1 then 1.0 else 0.0))
            let factor = Math.Pow(2.0, e)
            companion.Evd().EigenValues.ToArray() |> Array.map (fun t -> t * factor)

    /// The number of real roots of a square-free integer polynomial p without rational roots (highest power
    /// first), exactly, by Descartes' rule of signs with bisection (Vincent–Collins–Akritas): the roots in (0, ∞)
    /// are brought into (0, 1) by x ↦ 2ᵇx; on an interval, the sign variations of (x+1)ⁿ·q(1/(x+1)) bound the
    /// roots there and give the count when they are 0 or 1; otherwise the interval is halved. The same for p(−x).
    /// Only integer Taylor shifts: the coefficients grow by about n bits a level, far slower than a Sturm
    /// sequence. TooLarge past limit bits. Cancellable.
    let realRootCount limit (token: CancellationToken) (p: BigInteger[]) =
        let n = p.Length - 1
        let primitive (c: BigInteger[]) =
            let g = c |> Array.fold (fun g v -> BigInteger.GreatestCommonDivisor(g, v)) BigInteger.Zero
            let c = if g.IsZero || g.IsOne then c else c |> Array.map (fun v -> v / g)
            if c |> Array.exists (fun v -> v.GetBitLength() > limit) then raise TooLarge
            c
        let variations (c: BigInteger[]) =
            c |> Seq.filter (fun v -> not v.IsZero) |> Seq.map (fun v -> v.Sign) |> Seq.pairwise
            |> Seq.filter (fun (a, b) -> a <> b) |> Seq.length
        // q(x + 1).
        let shift (c: BigInteger[]) =
            let a = Array.copy c
            for i in 0 .. n - 1 do
                for j in 1 .. n - i do a[j] <- a[j] + a[j - 1]
            a
        // 2ⁿ·q(x/2): the coefficient of xⁿ⁻ⁱ times 2ⁱ.
        let half (c: BigInteger[]) = c |> Array.mapi (fun i v -> v <<< i)
        let rec count (q: BigInteger[]) =
            token.ThrowIfCancellationRequested()
            let v = variations (shift (Array.rev q))
            if v <= 1 then v
            else
                let left = primitive (half q)
                let right = primitive (shift left)
                if right[n].IsZero then invalidOp "Internal check failed: a rational root at a bisection point."
                count left + count right
        if n < 1 then 0
        else
            if p[n].IsZero then invalidOp "Internal check failed: a root 0."
            // Every root is below 2ᵇ in size: 1 + max |pᵢ/p₀| ≤ 2ᵇ.
            let b = int (p |> Array.map (fun v -> v.GetBitLength()) |> Array.max) + 1
            let positive = primitive (p |> Array.mapi (fun i v -> v <<< (b * (n - i))))
            let negative = primitive (positive |> Array.mapi (fun i v -> if (n - i) % 2 = 1 then -v else v))
            count positive + count negative

    /// ⌊√v⌋ for v ≥ 0 (Newton's method from above); 0 for v ≤ 0.
    let isqrt (v: BigInteger) =
        if v.Sign <= 0 then BigInteger.Zero
        else
            let mutable x = BigInteger.One <<< (int ((v.GetBitLength() + 1L) / 2L))
            let mutable y = (x + v / x) / 2I
            while y < x do
                x <- y
                y <- (x + v / x) / 2I
            x

    /// n = k²·d with d square-free (the sign kept in d): trial division by the primes below 2^20, then the rest R
    /// is 1, a prime, a product of two primes or a square when R < 2^60. A larger R that is not a perfect square
    /// is kept as it is (it could still hide the square of a prime above 2^20: not for textbook sizes).
    let squareFreeInteger (n: BigInteger) =
        if n.IsZero then BigInteger.Zero, BigInteger.Zero
        else
            let mutable rest = BigInteger.Abs n
            let mutable k = BigInteger.One
            let mutable d = BigInteger.One
            for p in primes.Value do
                let bp = BigInteger p
                if bp * bp <= rest then
                    let mutable e = 0
                    while (BigInteger.Remainder(rest, bp)).IsZero do
                        rest <- rest / bp
                        e <- e + 1
                    for _ in 1 .. e / 2 do k <- k * bp
                    if e % 2 = 1 then d <- d * bp
            let root = isqrt rest
            if root * root = rest then k <- k * root else d <- d * rest
            k, (if n.Sign < 0 then -d else d)
