namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading

/// p(λ) = det(λI − A) of a matrix with one parameter k (v0.9.0): a polynomial in λ whose coefficients are polynomials in
/// k, highest power first in both. It holds for every value of k, so there are no cases.
module internal ParametricCharacteristic =
    let private assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))
    let private minusOne = Rational.Create(BigInteger.MinusOne, BigInteger.One)
    let private zero, one = [| Rational.Zero |], [| Rational.One |]
    let private sum = Seq.fold Poly.add zero

    /// The coefficients by Berkowitz' division-free algorithm (see Poly.berkowitz), here over ℚ[k].
    let coefficients (token: CancellationToken) (a: Rational[][,]) : Rational[][] =
        let n = a.GetLength 0
        let product p q = token.ThrowIfCancellationRequested(); Parametric.multiplyPolynomials p q
        let negate = Poly.scale minusOne
        let mutable v = [| one; negate a[0,0] |]
        for r in 1 .. n - 1 do
            let toeplitz = Array.create (r + 2) one
            toeplitz[1] <- negate a[r,r]
            let mutable x = Array.init r (fun i -> a[i,r])
            for k in 0 .. r - 1 do
                let column = x
                toeplitz[k + 2] <- negate (sum (Seq.init r (fun j -> product a[r,j] column[j])))
                if k < r - 1 then x <- Array.init r (fun i -> sum (Seq.init r (fun j -> product a[i,j] column[j])))
            let previous = v
            v <- Array.init (r + 2) (fun i -> sum (Seq.init (min i r + 1) (fun j -> product toeplitz[i - j] previous[j])))
        v

    let multiply (p: Rational[][]) (q: Rational[][]) =
        let result = Array.create (p.Length + q.Length - 1) zero
        p |> Array.iteri (fun i u -> q |> Array.iteri (fun j v -> result[i + j] <- Poly.add result[i + j] (Parametric.multiplyPolynomials u v)))
        result

    /// c = Σ dᵢKⁱ with |dᵢ| ≤ K/2, as a polynomial.
    let private digits (k: BigInteger) (c: BigInteger) =
        let rec next (c: BigInteger) (found: Rational list) =
            if c.IsZero then found
            else
                let r = ((c % k) + k) % k
                let d = if 2I * r > k then r - k else r
                next ((c - d) / k) (Rational.Create(d, BigInteger.One) :: found)
        match next c [] with
        | [] -> zero
        | found -> List.toArray found

    /// The monic factors of p(λ) over ℚ(k) with their multiplicities: every factor of degree 1 and 2 in λ, and the rest
    /// of each multiplicity in one piece (its factors have degree 3 or more in λ).
    ///
    /// With λ = μ/L, L the common denominator of A, p has integer coefficients and so have its monic factors (Gauss). At
    /// an integer K the factors of p(μ, K) over ℤ include the values of those factors, and K is larger than twice any of
    /// their coefficients (at most 2^d times the largest one of p, d the sum of both degrees; 4^d here), so its balanced
    /// digits give them back. p(μ, K) can split further than p by chance (μ² − k at a square): then the product of what
    /// was read is not p, and the next K is tried. A product that is p cannot split further: it would at K too.
    let factors (token: CancellationToken) (a: Rational[][,]) (p: Rational[][]) : (Rational[][] * int) list =
        let common =
            a |> Seq.cast<Rational[]> |> Seq.collect id
            |> Seq.fold (fun (l: BigInteger) c -> l / BigInteger.GreatestCommonDivisor(l, c.Denominator) * c.Denominator) BigInteger.One
        let power i = BigInteger.Pow(common, i)
        let scaled = p |> Array.mapi (fun i c -> Poly.scale (Rational.Create(power i, BigInteger.One)) c)
        assertion (scaled |> Array.forall (Array.forall _.Denominator.IsOne)) "integer coefficients"
        let height = scaled |> Seq.collect id |> Seq.map (fun c -> BigInteger.Abs c.Numerator) |> Seq.max
        let degree = p.Length - 1 + (scaled |> Array.map Parametric.degree |> Array.max)
        let start = 2I * height * BigInteger.Pow(4I, degree) + 3I
        let attempt k =
            let value = scaled |> Array.map (fun c -> Poly.evaluate (c |> Array.map _.Numerator) k)
            let found =
                [ for f, multiplicity in Parametric.factors token value ->
                      f |> Array.mapi (fun i c -> Poly.scale (Rational.Create(BigInteger.One, power i)) (digits k c)), multiplicity ]
            let back: Rational[][] = found |> List.collect (fun (f, m) -> List.replicate m f) |> List.reduce multiply
            let same (x: Rational) (y: Rational) = x.Numerator = y.Numerator && x.Denominator = y.Denominator
            if back.Length = p.Length && Array.forall2 (fun (x: Rational[]) (y: Rational[]) -> x.Length = y.Length && Array.forall2 same x y) back p then Some found
            else None
        match Seq.init 50 (fun i -> start + BigInteger i) |> Seq.tryPick attempt with
        | None -> raise (InvalidOperationException "Internal check failed: the factors of p(λ).")
        | Some found ->
            // By degree in λ; of the same degree those without the parameter first, then as they were found.
            found |> List.sortBy (fun (f, _) -> f.Length, f |> Array.map Parametric.degree |> Array.max)

    let run (token: CancellationToken) (parameter: string) (a: Rational[][,]) =
        let p = coefficients token a
        let cells = p |> Array.map (Parametric.polynomialText parameter)
        let found = factors token a p
        let product =
            match found with
            | [ _, 1 ] -> null
            | _ -> [| for f, m in found do yield f |> Array.map (Parametric.polynomialText parameter) |> String.concat " "
                                           yield string m |]
        CalculationResult([| ResultMatrix("p(λ)", [| cells |], [| cells |], false, product) |], [||], "", Nullable(), [||], [| parameter |])
