namespace MatrixStudio.Core

open System
open System.Collections.Generic
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra
open MathNet.Numerics.LinearAlgebra.Double

/// (R + S√D)·√M, an entry of a column of Q or V (v0.8.0 orth-diag). D is the d of the column's field ℚ(√d), 1 for ℚ
/// (then S = 0); M the square-free m of a normalized rational column, √m times a rational vector (1 otherwise). A
/// column never has both D > 1 and M > 1.
type internal AxisCell = { R: Rational; S: Rational; D: BigInteger; M: BigInteger }

/// Orthogonal diagonalization A = QDQᵀ of a symmetric matrix (v0.8.0 stage 4, report section 3.5, decision D4).
/// Exact mode builds on exact eigen (v0.6.0): the eigenvalues and the bases of the eigenspaces, then Gram–Schmidt
/// inside each eigenspace (eigenspaces of different eigenvalues are orthogonal already) and normalization. Three
/// levels, never a silent switch to floating point:
/// 1. every column normalizes exactly: Q and D. A rational eigenvalue's column is √m times a rational vector; a
///    column of a ± b√d lies in ℚ(√d) exactly when √‖v‖² does (‖v‖² = s + t√d), else it needs a nested radical
///    or two radicals in one entry;
/// 2. every eigenvalue is exact but some column does not normalize: V (orthogonal, not normalized), ‖v‖² and D;
/// 3. some eigenvalues are roots of an unsplit factor (degree 3 or more): λ, alg and λ≈ only.
/// Floating point: Evd of the symmetric matrix, from the largest eigenvalue to the smallest.
module internal OrthDiag =
    let operations = [| "orth-diag" |]

    /// The most rows of exact orth-diag (decision D6: eigenvalues and radicals), as exact eigen.
    let order = 32

    let assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))

    let same (a: Rational) (b: Rational) = a.Numerator = b.Numerator && a.Denominator = b.Denominator
    let private ofInteger (n: BigInteger) = Rational.Create(n, BigInteger.One)

    let notSymmetric =
        "Orthogonal diagonalization requires a symmetric matrix: A is not symmetric. eigen gives A = PDP⁻¹ when A is diagonalizable."

    /// Level 2 and 3 warnings (plain text: LaTeX writes them as they are).
    let notNormalized =
        "Q has no exact form: normalizing some columns would need nested radicals or two radicals in one entry. V is shown instead: orthogonal columns, not normalized."
    /// Level 3: one warning in place of eigen's own on the approximations (Eigen.unresolvedValues).
    let noExactQ =
        "Q has no exact form: some eigenvalues are roots of a factor of degree 3 or more and are shown only as decimal approximations. Floating-point mode gives Q and D."

    // ---- Level 3: why a factor has no exact roots ----

    /// The divisors of |x|, when |x| ≤ 10⁶.
    let private divisors (x: BigInteger) =
        let x = BigInteger.Abs x
        if x > BigInteger 1000000 then None
        else
            let n = int x
            Some [ for d in 1 .. n do if n % d = 0 then yield d ]

    /// The candidates p/q > 0 of the rational root theorem for an integer polynomial (p | c₀, q | cₙ), at most 8 and
    /// in increasing order; None when there are more or the coefficients are too large to list them.
    let private candidates (constant: BigInteger) (leading: BigInteger) =
        match divisors constant, divisors leading with
        | Some ps, Some qs ->
            let values =
                [ for p in ps do for q in qs -> Rational.Create(BigInteger p, BigInteger q) ]
                |> List.distinctBy string |> List.sortBy Radical.toDouble
            if values.Length <= 8 then Some values else None
        | _ -> None

    let private evaluate (p: Rational[]) (x: Rational) = p |> Array.fold (fun acc c -> Rational.Add(Rational.Multiply(acc, x), c)) Rational.Zero

    /// The step for the k-th unsplit factor (monic, highest power first): no rational root (the candidates ±p/q of the
    /// integer polynomial, each value nonzero), and why its roots have no exact form. Value: the coefficient list;
    /// Element, Minor: |c₀| and cₙ; Terminal: r, q(r), q(−r) for each candidate (empty when not listed); Count 1:
    /// degree 3, so irreducible.
    let unsplitStep (trace: Trace<string>) k (u: Eigen.Unresolved) =
        let lcm = u.Factor |> Array.fold (fun l c -> l / BigInteger.GreatestCommonDivisor(l, c.Denominator) * c.Denominator) BigInteger.One
        let integers = u.Factor |> Array.map (fun c -> c.Numerator * (lcm / c.Denominator))
        let g = integers |> Array.fold (fun g c -> BigInteger.GreatestCommonDivisor(g, c)) BigInteger.Zero
        let integers = integers |> Array.map (fun c -> c / g)
        let constant, leading = BigInteger.Abs integers[integers.Length - 1], integers[0]
        let name = $"q{k}"
        let found = candidates constant leading
        let terminal =
            match found with
            | Some values ->
                [| for r in values do
                     let plus, minus = evaluate u.Factor r, evaluate u.Factor (Rational.Subtract(Rational.Zero, r))
                     assertion (not plus.IsZero && not minus.IsZero) "an unsplit factor has no rational root"
                     yield! [| string r; string plus; string minus |] |]
            | None -> [||]
        let listed =
            if terminal.Length = 0 then "too many to list, none is a root"
            else
                let rs = terminal |> Array.chunkBySize 3
                let list = rs |> Array.map (fun r -> "±" + r[0]) |> String.concat ", "
                let values = rs |> Array.map (fun r -> $"{name}({r[0]}) = {r[1]}, {name}(-{r[0]}) = {r[2]}") |> String.concat ", "
                $"{list}; {values}"
        let degree = u.Factor.Length - 1
        let reason =
            if u.Irreducible then "Degree 3 without a rational root: irreducible, so its roots are neither rational nor a + b√d."
            else $"Degree {degree}: no rational root and no quadratic factor was found, so its roots are left as decimal approximations."
        trace.RecordDetail($"{name}(λ) = {EigenSteps.polynomialText u.Factor}: no rational root; candidates ±p/q with p | {constant} and q | {leading}: {listed}. {reason}",
                           Array2D.zeroCreate 0 0, StepKind.OrthogonalDiagonal, 0, 0, null, 0,
                           { StepDetail.Empty with Reading = "unsplit"; FreeIndex = k; Value = EigenSteps.coefficientsText u.Factor
                                                   Element = string constant; Minor = string leading; Terminal = terminal
                                                   Count = (if u.Irreducible then 1 else 0) })

    // ---- Exact square roots and cells ----

    /// √n for a perfect square n ≥ 0 (Newton's method from above), None otherwise.
    let private integerSqrt (n: BigInteger) =
        if n.Sign < 0 then None
        elif n.IsZero then Some BigInteger.Zero
        else
            let mutable x = BigInteger.One <<< int ((n.GetBitLength() + 1L) / 2L)
            let mutable y = (x + n / x) / 2I
            while y < x do
                x <- y
                y <- (x + n / x) / 2I
            if x * x = n then Some x else None

    let private rationalSqrt (r: Rational) =
        match integerSqrt r.Numerator, integerSqrt r.Denominator with
        | Some p, Some q -> Some (Rational.Create(p, q))
        | _ -> None

    /// The positive √x in ℚ(√d) of a positive x = s + t√d, if there is one: (a + b√d)² = x means a² + db² = s and
    /// 2ab = t. For t ≠ 0, a² = (s ± √(s² − dt²))/2, so s² − dt² must be a rational square (else √x is a nested
    /// radical); for t = 0, x or x/d must be a rational square. Checked by squaring.
    let sqrtIn (x: Quadratic) =
        let d = x.D
        let two = ofInteger 2I
        let candidates =
            if x.B.IsZero then
                [ match rationalSqrt x.A with Some r -> yield Radical.create d r Rational.Zero | None -> ()
                  match rationalSqrt (Rational.Divide(x.A, ofInteger d)) with Some r -> yield Radical.create d Rational.Zero r | None -> () ]
            else
                let norm = Rational.Subtract(Rational.Multiply(x.A, x.A), Rational.Multiply(Rational.Multiply(x.B, x.B), ofInteger d))
                match rationalSqrt norm with
                | None -> []
                | Some root ->
                    [ for half in [ Rational.Add(x.A, root); Rational.Subtract(x.A, root) ] do
                        match rationalSqrt (Rational.Divide(half, two)) with
                        | Some a when not a.IsZero -> yield Radical.create d a (Rational.Divide(x.B, Rational.Multiply(two, a)))
                        | _ -> () ]
        candidates
        |> List.map (fun c -> if Radical.sign c.A c.B d < 0 then Radical.subtract (Radical.ofRational d Rational.Zero) c else c)
        |> List.tryFind (fun c -> Radical.isZero (Radical.subtract (Radical.multiply c c) x))

    let cellText (c: AxisCell) =
        if c.D.IsOne then Surd.format ({ C = c.R; M = c.M }: Surd)
        else Radical.format (Radical.create c.D c.R c.S)

    let isRationalCell (c: AxisCell) = (c.D.IsOne || c.S.IsZero) && (c.M.IsOne || c.R.IsZero)

    let ofValue (value: Eigen.Eigenvalue) =
        match value with
        | Eigen.RationalValue r -> { R = r; S = Rational.Zero; D = BigInteger.One; M = BigInteger.One }
        | Eigen.RadicalValue q -> { R = q.A; S = q.B; D = q.D; M = BigInteger.One }

    /// √p·√q = g·√((p/g)(q/g)) for square-free p and q, g = gcd(p, q): the product is square-free again.
    let private rootProduct (p: BigInteger) (q: BigInteger) =
        let g = BigInteger.GreatestCommonDivisor(p, q)
        g, (p / g) * (q / g)

    /// A cell as rational multiples of square roots of square-free integers: R√M + S√(DM).
    let private terms (c: AxisCell) =
        [ if not c.R.IsZero then yield c.M, c.R
          if not c.S.IsZero then
              let g, m = rootProduct c.D c.M
              yield m, Rational.Multiply(c.S, ofInteger g) ]

    /// sum += x·y, kept as one rational per square-free radicand.
    let accumulate (sum: Dictionary<BigInteger, Rational>) (x: AxisCell) (y: AxisCell) =
        for m1, c1 in terms x do
            for m2, c2 in terms y do
                let g, m = rootProduct m1 m2
                let v = Rational.Multiply(Rational.Multiply(c1, c2), ofInteger g)
                match sum.TryGetValue m with
                | true, old -> sum[m] <- Rational.Add(old, v)
                | _ -> sum[m] <- v

    /// Whether a sum equals a cell. Square roots of different square-free integers are linearly independent over ℚ,
    /// so the sums are equal exactly when the rational of every radicand is.
    let equals (sum: Dictionary<BigInteger, Rational>) (expected: AxisCell) =
        let target = Dictionary<BigInteger, Rational>()
        accumulate target expected { R = Rational.One; S = Rational.Zero; D = BigInteger.One; M = BigInteger.One }
        let value (d: Dictionary<BigInteger, Rational>) m = match d.TryGetValue m with | true, v -> v | _ -> Rational.Zero
        Seq.append sum.Keys target.Keys |> Seq.forall (fun m -> same (value sum m) (value target m))

    let zero = { R = Rational.Zero; S = Rational.Zero; D = BigInteger.One; M = BigInteger.One }

    /// Whether XᵀY = E (columns as cells), entry by entry.
    let isProduct (token: CancellationToken) (x: AxisCell[][]) (y: AxisCell[][]) (expected: int -> int -> AxisCell) =
        seq { for i in 0 .. x.Length - 1 do
                  token.ThrowIfCancellationRequested()
                  for j in 0 .. y.Length - 1 ->
                      let sum = Dictionary<BigInteger, Rational>()
                      for t in 0 .. x[i].Length - 1 do accumulate sum (x[i][t]) (y[j][t])
                      equals sum (expected i j) }
        |> Seq.forall id

    /// A·column, in the column's own field: the D and M of the column stay.
    let private times (a: Rational[,]) (column: AxisCell[]) =
        let n = column.Length
        let d, m = column[0].D, column[0].M
        Array.init n (fun i ->
            let mutable r, s = Rational.Zero, Rational.Zero
            for t in 0 .. n - 1 do
                if not a[i,t].IsZero then
                    if not column[t].R.IsZero then r <- Rational.Add(r, Rational.Multiply(a[i,t], column[t].R))
                    if not column[t].S.IsZero then s <- Rational.Add(s, Rational.Multiply(a[i,t], column[t].S))
            { R = r; S = s; D = d; M = m })

    // ---- Gram–Schmidt in ℚ(√d) (the rational eigenspaces use Orthogonal.gramSchmidt of stage 1) ----

    /// The columns of an independent basis over ℚ(√d), made orthogonal: the vₖ, ‖vₖ‖² and, for each, the
    /// (bₖ·vᵢ)/‖vᵢ‖² of the vᵢ before it.
    let private gramSchmidtIn (d: BigInteger) (token: CancellationToken) (columns: Quadratic[][]) =
        let field = Radical.field d
        let dot (x: Quadratic[]) (y: Quadratic[]) =
            token.ThrowIfCancellationRequested()
            let mutable sum = field.Zero
            for i in 0 .. x.Length - 1 do
                if not (Radical.isZero x[i]) && not (Radical.isZero y[i]) then sum <- Radical.add sum (Radical.multiply x[i] y[i])
            sum
        let vs = ResizeArray<Quadratic[]>()
        let lengths = ResizeArray<Quadratic>()
        let coefficients =
            columns |> Array.map (fun column ->
                let c = Array.init vs.Count (fun i -> Radical.divide (dot column vs[i]) lengths[i])
                let v = Array.copy column
                for i in 0 .. vs.Count - 1 do
                    if not (Radical.isZero c[i]) then
                        for t in 0 .. v.Length - 1 do v[t] <- Radical.subtract v[t] (Radical.multiply c[i] (vs[i][t]))
                assertion (v |> Array.exists (Radical.isZero >> not)) "an eigenspace basis is independent"
                vs.Add v
                lengths.Add(dot v v)
                c)
        vs.ToArray(), lengths.ToArray(), coefficients

    /// One column of V: its eigenvalue, eigenspace (1-based), vₖ, ‖vₖ‖², the coefficients on the earlier vᵢ of
    /// its eigenspace (global 0-based indices) and bₖ, the column of P it came from.
    type Column =
        { Value: Eigen.Eigenvalue; Space: int; V: AxisCell[]; Length: AxisCell; Coefficients: string[]; Minus: string[]; Earlier: int[]; B: string[] }

    /// The columns of V, eigenspace by eigenspace in the order of λ.
    let orthogonalColumns (token: CancellationToken) (spaces: (Eigen.Eigenvalue * int * Eigen.Basis)[]) =
        let result = ResizeArray<Column>()
        spaces |> Array.iteri (fun s (value, algebraic, basis) ->
            let first = result.Count
            match basis with
            | Eigen.RationalBasis b ->
                let n, g = b.GetLength 0, b.GetLength 1
                let f = Orthogonal.gramSchmidt token b
                assertion (f.Kept.Length = g && g = algebraic) "an eigenspace basis is independent and complete"
                for k in 0 .. g - 1 do
                    result.Add
                        { Value = value; Space = s + 1
                          V = f.V[k] |> Array.map (fun r -> { zero with R = r })
                          Length = { zero with R = f.Lengths[k] }
                          Coefficients = f.Coefficients[k] |> Array.map string
                          Minus = f.Coefficients[k] |> Array.map (fun c -> string (Rational.Subtract(Rational.Zero, c)))
                          Earlier = Array.init k (fun i -> first + i)
                          B = Array.init n (fun i -> string b[i,k]) }
            | Eigen.RadicalBasis b ->
                let n, g = b.GetLength 0, b.GetLength 1
                let d = match value with Eigen.RadicalValue q -> q.D | _ -> invalidOp "Internal check failed: a basis in the wrong field."
                assertion (g = algebraic) "an eigenspace basis is complete"
                let vs, lengths, coefficients = gramSchmidtIn d token (Array.init g (fun k -> Array.init n (fun i -> b[i,k])))
                for k in 0 .. g - 1 do
                    let cell (q: Quadratic) = { R = q.A; S = q.B; D = d; M = BigInteger.One }
                    result.Add
                        { Value = value; Space = s + 1; V = vs[k] |> Array.map cell; Length = cell lengths[k]
                          Coefficients = coefficients[k] |> Array.map Radical.format
                          Minus = coefficients[k] |> Array.map (fun c -> Radical.format (Radical.subtract (Radical.ofRational d Rational.Zero) c))
                          Earlier = Array.init k (fun i -> first + i)
                          B = Array.init n (fun i -> Radical.format b[i,k]) })
        result.ToArray()

    /// qₖ = vₖ/‖vₖ‖ when it has an exact form here (level 1), else None.
    let normalize (column: Column) =
        let l = column.Length
        if l.D.IsOne then
            // √m times a rational vector: 1/√s = (k/p)√m.
            let inverse = Surd.inverseSqrt l.R
            Some (column.V |> Array.map (fun c -> { zero with R = Rational.Multiply(c.R, inverse.C); M = inverse.M }))
        else
            match sqrtIn (Radical.create l.D l.R l.S) with
            | Some root ->
                Some (column.V |> Array.map (fun c ->
                    let q = Radical.divide (Radical.create l.D c.R c.S) root
                    { R = q.A; S = q.B; D = l.D; M = BigInteger.One }))
            | None -> None

    // ---- Text ----

    /// "b3 − (1/2)v2 + (2-√2)v1": a coefficient with a √ and two terms, or a fraction of them, keeps parentheses.
    let combination (first: string) (cells: string[]) (names: string[]) =
        let terms =
            [ for i in 0 .. cells.Length - 1 do
                let cell = cells[i]
                if cell <> "0" then
                    let negative = cell.StartsWith '-'
                    let magnitude = if negative then cell.Substring 1 else cell
                    let single = not (magnitude.Contains '+' || magnitude.Contains '-')
                    if single then
                        let coefficient = if magnitude = "1" then "" elif magnitude.Contains '/' then $"({magnitude})" else magnitude
                        yield negative, coefficient + names[i]
                    elif cell.StartsWith '(' then yield false, cell + "·" + names[i]
                    else yield false, $"({cell}){names[i]}" ]
        first + (terms |> List.map (fun (negative, t) -> (if negative then " − " else " + ") + t) |> String.concat "")

    let jagged (cells: string[,]) = Limits.jagged cells

    let textOutput name (cells: string[,]) reusable = ResultMatrix(name, jagged cells, jagged cells, reusable)

    /// The steps P (the bₖ as columns) and, for each column after the first of its eigenspace, its Gram–Schmidt.
    let recordColumns (tail: Trace<string>) (columns: Column[]) =
        let n = columns[0].B.Length
        let detail reading = { StepDetail.Empty with Reading = reading }
        let p = Array2D.init n columns.Length (fun i j -> columns[j].B[i])
        tail.RecordDetail("P: the eigenvectors bₖ as columns, in the order of λ", p, StepKind.OrthogonalDiagonal, 0, 0, null, 0, detail "P")
        columns |> Array.iteri (fun k c ->
            if c.Earlier.Length > 0 then
                let names = c.Earlier |> Array.map (fun i -> $"v{i + 1}")
                let equation = combination $"b{k + 1}" c.Minus names
                tail.RecordDetail($"E{c.Space}: v{k + 1} = {equation}", Array2D.init n 1 (fun i _ -> cellText c.V[i]), StepKind.OrthogonalDiagonal,
                                  0, 0, null, 0,
                                  { detail "vector" with Space = $"E{c.Space}"; FreeIndex = k + 1; Pivots = c.Earlier |> Array.map (fun i -> i + 1)
                                                         Terminal = c.Coefficients }))

    // ---- Exact ----

    let private exact (request: CalculationRequest) (token: CancellationToken) =
        let a = Expression.readExact "A" token request.A
        let n = a.GetLength 0
        Limits.square n (a.GetLength 1)
        if n > order then Limits.fail $"Exact orthogonal diagonalization supports at most {order} rows and {order} columns."
        if not (seq { for i in 0 .. n - 1 do for j in 0 .. i - 1 -> same a[i,j] a[j,i] } |> Seq.forall id) then Limits.fail notSymmetric
        let result = Eigen.decomposeWith Poly.bitLimit Eigen.floatEigenvalues request.ShowSteps request.IntegerBasis token a
        assertion result.Diagonalizable "a symmetric matrix is diagonalizable"
        let spectrum, spaces = result.Spectrum, result.Spaces
        // Eigen's own: P and D belong to eigen.
        let warnings = ResizeArray<string>(result.Warnings |> Array.filter (fun w -> not (w.StartsWith "P and D are not shown") && w <> Eigen.unresolvedValues))
        let outputs = ResizeArray<ResultMatrix>()
        let tail = EigenSteps.textTrace (request.ShowSteps && n * n <= EigenSteps.cellLimit) token
        let detail reading = { StepDetail.Empty with Reading = reading }
        if spectrum.Unresolved.Length > 0 then
            // Level 3: no Q, the eigenvalues as eigen writes them.
            warnings.Insert(0, noExactQ)
            if spaces.Length > 0 then
                let column (texts: string seq) = array2D (texts |> Seq.map (fun t -> [ t ]))
                outputs.Add(textOutput "λ" (column (spaces |> Seq.map (fun (v, _, _) -> Eigen.valueText v))) false)
                outputs.Add(textOutput "alg" (column (spaces |> Seq.map (fun (_, m, _) -> string m))) false)
            let roots =
                spectrum.Unresolved |> Array.collect (fun u -> Array.zip u.Roots u.Errors)
                |> Array.sortWith (fun (x, _) (y, _) -> Eigen.compareApproximations x y)
            if roots.Length > 0 then
                let cells, shown = Eigen.approximationTexts request.Precision warnings roots
                let column (texts: string[]) = texts |> Array.map (fun t -> [| t |])
                outputs.Add(ResultMatrix("λ≈", column cells, column shown, false))
            if spectrum.Unresolved |> Array.exists (fun u -> u.Roots.Length <> u.Factor.Length - 1) then warnings.Add Eigen.missingRoots
            if tail.CanRecord then spectrum.Unresolved |> Array.iteri (fun k u -> unsplitStep tail (k + 1) u)
        else
            let columns = orthogonalColumns token spaces
            assertion (columns.Length = n) "V is n × n"
            let v = columns |> Array.map (fun c -> c.V)
            let diagonal = columns |> Array.map (fun c -> ofValue c.Value)
            let valueTexts = columns |> Array.map (fun c -> Eigen.valueText c.Value)
            let lengths = columns |> Array.map (fun c -> cellText c.Length)
            let d = Array2D.init n n (fun i j -> if i = j then valueTexts[i] else "0")
            let rationalValues = diagonal |> Array.forall isRationalCell
            let normalized = columns |> Array.map normalize
            let matrix (cs: AxisCell[][]) = Array2D.init n n (fun i j -> cellText (cs[j][i]))
            if tail.CanRecord then recordColumns tail columns
            let list = lengths |> Array.mapi (fun k t -> $"‖v{k + 1}‖² = {t}") |> String.concat ", "
            if normalized |> Array.forall Option.isSome then
                // Level 1: Q and D; QᵀQ = I and QᵀAQ = D, exactly.
                let q = normalized |> Array.map Option.get
                assertion (isProduct token q q (fun i j -> if i = j then { zero with R = Rational.One } else zero)) "QᵀQ = I"
                let aq = q |> Array.map (times a)
                assertion (isProduct token q aq (fun i j -> if i = j then diagonal[i] else zero)) "QᵀAQ = D"
                let cells = matrix q
                outputs.Add(textOutput "Q" cells (q |> Array.forall (Array.forall isRationalCell)))
                outputs.Add(textOutput "D" d rationalValues)
                if tail.CanRecord then
                    tail.RecordDetail($"Q: qₖ = vₖ/‖vₖ‖; {list}", cells, StepKind.OrthogonalDiagonal, 0, 0, null, 0,
                                      { detail "normalize" with Terminal = lengths })
                    tail.RecordDetail("D: the eigenvalues in the same order; QᵀAQ = D, so A = QDQᵀ", d, StepKind.OrthogonalDiagonal, 0, 0, null, 0, detail "D")
                    let form = combination "" valueTexts (Array.init n (fun k -> $"y{k + 1}²"))
                    let form = if form.StartsWith " + " then form.Substring 3 elif form.StartsWith " − " then "−" + form.Substring 3 else form
                    tail.RecordDetail($"With x = Qy: q = xᵀAx = {form}", Array2D.zeroCreate 0 0, StepKind.OrthogonalDiagonal, 0, 0, null, 0,
                                      { detail "axes" with Terminal = valueTexts })
            else
                // Level 2: V, ‖v‖² and D; VᵀV = diag(‖v‖²) and AV = VD, exactly.
                warnings.Insert(0, notNormalized)
                assertion (isProduct token v v (fun i j -> if i = j then columns[i].Length else zero)) "VᵀV = diag(‖v‖²)"
                let av = v |> Array.map (times a)
                let vd = Array.init n (fun k ->
                    let l = diagonal[k]
                    v[k] |> Array.map (fun c ->
                        if l.D.IsOne && c.D.IsOne then { c with R = Rational.Multiply(l.R, c.R) }
                        else
                            let dd = if l.D.IsOne then c.D else l.D
                            let x = Radical.multiply (Radical.create dd l.R l.S) (Radical.create dd c.R c.S)
                            { R = x.A; S = x.B; D = dd; M = BigInteger.One }))
                assertion (Array.forall2 (Array.forall2 (fun (x: AxisCell) (y: AxisCell) -> same x.R y.R && same x.S y.S)) av vd) "AV = VD"
                let cells = matrix v
                outputs.Add(textOutput "V" cells (v |> Array.forall (Array.forall isRationalCell)))
                outputs.Add(textOutput "‖v‖²" (Array2D.init n 1 (fun k _ -> lengths[k])) (columns |> Array.forall (fun c -> isRationalCell c.Length)))
                outputs.Add(textOutput "D" d rationalValues)
                if tail.CanRecord then
                    tail.RecordDetail($"V: orthogonal columns vₖ, not normalized; {list}", cells, StepKind.OrthogonalDiagonal, 0, 0, null, 0,
                                      { detail "V" with Terminal = lengths })
                    tail.RecordDetail("D: the eigenvalues in the same order; VᵀV = diag(‖vₖ‖²) and AV = VD", d, StepKind.OrthogonalDiagonal,
                                      0, 0, null, 0, { detail "D" with Count = 1 })
        let steps, allWarnings =
            if not request.ShowSteps then [||], warnings.ToArray()
            else
                let head = EigenSteps.textTrace true token
                EigenSteps.characteristic head a spectrum.Polynomial
                let factors = EigenSteps.textTrace true token
                let roots, quadratics, unsplit = Eigen.factorLists spectrum
                EigenSteps.factorization factors spectrum.Polynomial roots quadratics unsplit
                // Level 3 gives the eigenvalues only: no eigenspace steps.
                let level3 = spectrum.Unresolved.Length > 0
                let spaceSteps, spaceWarnings = if level3 then [||], [||] else result.SpaceSteps, result.StepWarnings
                EigenSteps.assemble (Array.append head.Steps factors.Steps) spaceSteps tail.Steps
                                    (Seq.concat [ warnings :> seq<string>; head.Warnings; factors.Warnings; spaceWarnings; tail.Warnings ])
        CalculationResult(outputs.ToArray(), steps, "", Nullable(), allWarnings)

    // ---- Floating point ----

    let private floating (request: CalculationRequest) (token: CancellationToken) =
        let data = Expression.readFloat request.Limits "A" token request.A
        let n = data.GetLength 0
        Limits.square n (data.GetLength 1)
        let mutable scale = 0.0
        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do scale <- max scale (abs data[i,j])
        if scale = 0.0 then scale <- 1.0
        // Scaled to max|aᵢⱼ| = 1, so nothing overflows; asymmetry measured as cholesky and quadratic-form do.
        let mutable asymmetry, size = 0.0, 0.0
        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do
                let x, y = data[i,j] / scale, data[j,i] / scale
                asymmetry <- asymmetry + (x - y) * (x - y)
                size <- size + x * x
        if sqrt asymmetry > request.Tolerance * sqrt size then Limits.fail notSymmetric
        let s = DenseMatrix.Create(n, n, Func<int,int,double>(fun i j -> (data[i,j] / scale + data[j,i] / scale) / 2.0)) :> Matrix<double>
        token.ThrowIfCancellationRequested()
        let evd = s.Evd(Symmetricity.Symmetric)
        token.ThrowIfCancellationRequested()
        // From the largest eigenvalue to the smallest, as exact mode; each column with its first clearly nonzero
        // entry positive, so the signs do not depend on the library.
        let order = Array.init n id |> Array.sortBy (fun k -> -evd.EigenValues[k].Real)
        let values = order |> Array.map (fun k -> evd.EigenValues[k].Real)
        let q = DenseMatrix.Create(n, n, 0.0) :> Matrix<double>
        order |> Array.iteri (fun c k ->
            let column = evd.EigenVectors.Column k
            let largest = column.AbsoluteMaximum()
            let lead = column |> Seq.tryFind (fun x -> abs x > 1e-8 * largest) |> Option.defaultValue 1.0
            q.SetColumn(c, if lead < 0.0 then column.Negate() else column))
        let residual =
            let dq = q.MapIndexed(fun _ c value -> value * values[c])
            let norm = s.FrobeniusNorm()
            let error = (s * q - dq).FrobeniusNorm()
            if norm = 0.0 then error else error / norm
        let warnings = if not (Double.IsFinite residual) || residual > 100.0 * request.Tolerance then [| "Relative residual exceeds the requested tolerance." |] else [||]
        let format v =
            if not (Double.IsFinite v) then Limits.fail "Arithmetic produced an out-of-range result."
            Limits.roundTrip (v + 0.0)
        let display = Limits.display request.Precision
        let d = Array2D.init n n (fun i j -> if i = j then values[i] * scale else 0.0)
        let reported = if Double.IsFinite residual then Nullable(residual) else Nullable()
        // Shown: an entry within 1e-8 of the column's largest, below the sign rule's threshold, as 0 (v0.8.0).
        let shown = q.ToArray()
        for c in 0 .. n - 1 do
            let largest = q.Column(c).AbsoluteMaximum()
            for i in 0 .. n - 1 do
                if abs shown[i,c] <= 1e-8 * largest then shown[i,c] <- 0.0
        CalculationResult([| Limits.output "Q" format display shown; Limits.output "D" format display d |], [||], "", reported, warnings)

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Mode with
        | ArithmeticMode.Exact -> exact request token
        | ArithmeticMode.Float -> floating request token
        | _ -> Limits.fail "Unknown arithmetic mode."
