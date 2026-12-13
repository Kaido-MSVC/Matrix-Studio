namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading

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

    /// Whether p(M) = 0 for the integer matrix M and integer coefficients c (Horner: B ← B·M + cₖI). The
    /// Cayley–Hamilton check; no bit limit (it runs only for n ≤ 32).
    let vanishesAt (token: CancellationToken) (m: BigInteger[,]) (c: BigInteger[]) =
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
        let mutable zero = true
        b |> Array2D.iter (fun v -> if not v.IsZero then zero <- false)
        zero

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
