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

    /// The steps of det(λI − A), as without a parameter (EigenSteps.characteristic): λI − A; for n = 2 to 4 the expansion
    /// along the first row; p(λ) and its factors; the checks tr(A) = −c₁ and det(A) = (−1)ⁿcₙ.
    let private record (trace: Trace<string>) parameter (a: Rational[][,]) (p: Rational[][]) (product: string[]) =
        let n = a.GetLength 0
        let none : string[,] = Array2D.zeroCreate 0 0
        let text = Parametric.polynomialText parameter
        let negate = Poly.scale minusOne
        let isZero (c: Rational[]) = c.Length = 1 && c[0].IsZero
        /// Coefficients without white space, so that they can be told apart in a list.
        let cells (q: Rational[][]) = q |> Array.map text |> String.concat " "
        let shown (q: Rational[][]) = ExactFormat.Polynomial(Array.map text q, false).Replace(" ", "")
        let entry i j = if i = j then [| one; negate a[i,j] |] else [| negate a[i,j] |]
        /// "λ-k-1", "λ", "-k+1".
        let entryText i j =
            let c = text (negate a[i,j])
            if i <> j then c elif c = "0" then "λ" elif c.StartsWith '-' then "λ" + c else "λ+" + c
        let trim (q: Rational[][]) = match Array.tryFindIndex (isZero >> not) q with Some k -> q[k..] | None -> [| zero |]
        let add (q: Rational[][]) (r: Rational[][]) =
            let length = max q.Length r.Length
            let at (x: Rational[][]) i = let k = i - (length - x.Length) in if k >= 0 then x[k] else zero
            trim (Array.init length (fun i -> Poly.add (at q i) (at r i)))
        let rec minor rows columns =
            match rows with
            | [] -> [| one |]
            | r :: rest ->
                columns |> List.mapi (fun k c ->
                    let term = multiply (entry r c) (minor rest (List.filter ((<>) c) columns))
                    if k % 2 = 0 then term else Array.map negate term)
                |> List.fold add [| zero |]
        let detail reading = { StepDetail.Empty with Reading = reading }
        let record message data column details = trace.RecordDetail(message, data, StepKind.CharPolyTerm, (if details.Reading = "term" then 1 else 0), column, null, 0, details)
        let shifted = Array2D.init n n entryText
        record "λI − A" shifted 0 (detail "matrix")
        if n >= 2 && n <= 4 then
            let mutable sum = [| zero |]
            for j in 0 .. n - 1 do
                let columns = [ 0 .. n - 1 ] |> List.filter ((<>) j)
                let m = minor [ 1 .. n - 1 ] columns
                let term = multiply (entry 0 j) m |> trim |> (if j % 2 = 0 then id else Array.map negate)
                sum <- add sum term
                let snapshot = Array2D.init (n - 1) (n - 1) (fun r c -> shifted[r + 1, List.item c columns])
                let terminal = if n = 3 then [| snapshot[0,0]; snapshot[0,1]; snapshot[1,0]; snapshot[1,1] |] else null
                let sign = if j % 2 = 0 then "+" else "−"
                record $"(λI−A)1{j + 1}·C1{j + 1} = ({entryText 0 j})·({sign}1)·({shown m}) = {shown term}; M1{j + 1} (row 1 and column {j + 1} removed):"
                       snapshot (j + 1)
                       { detail "term" with Element = entryText 0 j; Minor = cells m; Value = cells term; Depth = 1; Terminal = terminal }
            assertion (cells sum = cells p) "the expansion of det(λI − A)"
        record $"p(λ) = {shown p}" none 0 { detail "polynomial" with Value = cells p }
        if not (isNull product) then
            let factored = ExactFormat.Factored(product, false, false).Replace(" ", "")
            record $"p(λ) = {factored}" none 0 { detail "factored" with Value = cells p; Terminal = product }
        let tr = Seq.init n (fun i -> a[i,i]) |> sum
        assertion (text tr = text (negate p[1])) "tr(A) = −c1"
        record $"tr(A) = {text tr} = −c1" none 0 { detail "trace" with Value = text tr }
        let det = if n % 2 = 0 then p[n] else negate p[n]
        record $"det(A) = {text det} = (−1)^{n}·c{n}" none n { detail "determinant" with Value = text det }

    let run (token: CancellationToken) showSteps (parameter: string) (a: Rational[][,]) =
        let p = coefficients token a
        let cells = p |> Array.map (Parametric.polynomialText parameter)
        let found = factors token a p
        let product =
            match found with
            | [ _, 1 ] -> null
            | _ -> [| for f, m in found do yield f |> Array.map (Parametric.polynomialText parameter) |> String.concat " "
                                           yield string m |]
        let trace = EigenSteps.textTrace showSteps token
        if showSteps then record trace parameter a p product
        CalculationResult([| ResultMatrix("p(λ)", [| cells |], [| cells |], false, product) |], trace.Steps, "", Nullable(), trace.Warnings, [| parameter |])
