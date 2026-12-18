namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading

/// c·√m with c rational and m a square-free positive integer; m = 1 is the rational c (v0.8.0, decision D2). One
/// cell of a column of Q (a row of R): the whole column (row) shares its m, so it is "√m times a rational vector".
type internal Surd = { C: Rational; M: BigInteger }

/// Values c·√m: square roots of positive rationals in lowest radical form, and their text.
module internal Surd =
    let ofRational (c: Rational) = { C = c; M = BigInteger.One }

    /// √(p/q) for p/q > 0 as (k/q)·√d with pq = k²·d (decision D3: Poly.squareFreeInteger, as v0.6.0 eigenvalues).
    let sqrt (r: Rational) =
        if r.Numerator.Sign <= 0 then raise (InvalidOperationException("Internal check failed: the square root of a non-positive value."))
        let k, d = Poly.squareFreeInteger (r.Numerator * r.Denominator)
        { C = Rational.Create(k, r.Denominator); M = d }

    /// 1/√(p/q) = √(pq)/p for p/q > 0, as (k/p)·√d.
    let inverseSqrt (r: Rational) =
        if r.Numerator.Sign <= 0 then raise (InvalidOperationException("Internal check failed: the square root of a non-positive value."))
        let k, d = Poly.squareFreeInteger (r.Numerator * r.Denominator)
        { C = Rational.Create(k, r.Numerator); M = d }

    /// √r and 1/√r from one factorization of pq (the trial division is most of the time of a large QR).
    let sqrtAndInverse (r: Rational) =
        if r.Numerator.Sign <= 0 then raise (InvalidOperationException("Internal check failed: the square root of a non-positive value."))
        let k, d = Poly.squareFreeInteger (r.Numerator * r.Denominator)
        { C = Rational.Create(k, r.Denominator); M = d }, { C = Rational.Create(k, r.Numerator); M = d }

    /// x·s for a rational x.
    let scale (x: Rational) (s: Surd) = { s with C = Rational.Multiply(x, s.C) }

    let isRational (s: Surd) = s.M.IsOne || s.C.IsZero

    /// The text v0.6.0 already writes for these values: "√3", "-√3/3", "2√6/9"; a rational as Rational writes it.
    let format (s: Surd) = if isRational s then string s.C else Radical.format (Radical.create s.M Rational.Zero s.C)

    /// A double approximation (tests and estimates).
    let toDouble (s: Surd) = Radical.toDouble s.C * Math.Sqrt(Radical.toDouble (Rational.Create(s.M, BigInteger.One)))

/// Exact Gram–Schmidt, QR and the vector operations (v0.8.0 stage 1, report section 3.1). Gram–Schmidt runs in ℚ
/// without normalizing, A = VU (the columns of V orthogonal, U unit upper triangular in echelon form); then
/// qₖ = vₖ/‖vₖ‖ and R = diag(‖vₖ‖)U, where ‖vₖ‖² is rational, so each column of Q and row of R has one √m (D2).
/// Compact form (D8): Q is m × r, R is r × n, rₖₖ > 0, and a column that depends on earlier ones is skipped.
/// Floating point is unchanged (Numeric.fs, Householder).
module internal Orthogonal =
    /// The operations whose exact mode is here; their floating-point mode stays in Numeric.
    let operations =
        [| "qr"; "orthogonalize"; "vector-add"; "vector-subtract"; "vector-scale"; "dot"; "cross"; "outer"; "length"; "normalize"; "project" |]

    /// The most rows, and the most columns, of exact QR and Gram–Schmidt (decision D6: results with radicals).
    let order = 32

    /// Asserts what the algorithms guarantee; a failure is a bug, never a result.
    let private assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))

    let private negate (x: Rational) = Rational.Subtract(Rational.Zero, x)

    let private dot (token: CancellationToken) (x: Rational[]) (y: Rational[]) =
        token.ThrowIfCancellationRequested()
        let mutable sum = Rational.Zero
        for i in 0 .. x.Length - 1 do
            if not x[i].IsZero && not y[i].IsZero then sum <- Rational.Add(sum, Rational.Multiply(x[i], y[i]))
        sum

    /// A rational Gram–Schmidt of the columns of A. Kept: the columns of A that gave vₖ (0-based, ascending).
    /// V: the vₖ (m × r); Lengths: ‖vₖ‖²; U: r × n with A = VU; Coefficients: for each column j of A, the
    /// (a_j·vᵢ)/‖vᵢ‖² of the vᵢ found before it (all r of them for a skipped column).
    type Factors = { Kept: int[]; V: Rational[][]; Lengths: Rational[]; U: Rational[,]; Coefficients: Rational[][] }

    let gramSchmidt (token: CancellationToken) (a: Rational[,]) =
        let m, n = a.GetLength 0, a.GetLength 1
        let kept = ResizeArray<int>()
        let vs = ResizeArray<Rational[]>()
        let lengths = ResizeArray<Rational>()
        let coefficients = Array.zeroCreate<Rational[]> n
        for j in 0 .. n - 1 do
            let column = Array.init m (fun i -> a[i,j])
            let c = Array.init vs.Count (fun i -> Rational.Divide(dot token column vs[i], lengths[i]))
            coefficients[j] <- c
            let v = Array.copy column
            for i in 0 .. vs.Count - 1 do
                if not c[i].IsZero then
                    let w = vs[i]
                    for t in 0 .. m - 1 do
                        if not w[t].IsZero then v[t] <- Rational.Subtract(v[t], Rational.Multiply(c[i], w[t]))
            if v |> Array.exists (fun x -> not x.IsZero) then
                kept.Add j
                vs.Add v
                lengths.Add(dot token v v)
        let r = vs.Count
        let u = Array2D.create r n Rational.Zero
        for j in 0 .. n - 1 do
            for i in 0 .. coefficients[j].Length - 1 do u[i,j] <- coefficients[j][i]
        for k in 0 .. r - 1 do u[k,kept[k]] <- Rational.One
        { Kept = kept.ToArray(); V = vs.ToArray(); Lengths = lengths.ToArray(); U = u; Coefficients = coefficients }

    /// VᵀV = diag(‖vₖ‖²) and VU = A, in ℚ (report 3.1: the √mᵢ√mⱼ of different columns share no field ℚ(√d), so the
    /// check is on the rational factors).
    let isFactorization (token: CancellationToken) (a: Rational[,]) (f: Factors) =
        let m, n = a.GetLength 0, a.GetLength 1
        let r = f.V.Length
        let same (x: Rational) (y: Rational) = x.Numerator = y.Numerator && x.Denominator = y.Denominator
        let orthogonal =
            seq { for i in 0 .. r - 1 do
                      for j in i .. r - 1 ->
                          let value = dot token f.V[i] f.V[j]
                          if i = j then same value f.Lengths[i] else value.IsZero }
            |> Seq.forall id
        let product =
            seq { for t in 0 .. m - 1 do
                      token.ThrowIfCancellationRequested()
                      for j in 0 .. n - 1 ->
                          let mutable sum = Rational.Zero
                          for k in 0 .. r - 1 do
                              if not f.U[k,j].IsZero then sum <- Rational.Add(sum, Rational.Multiply(f.V[k][t], f.U[k,j]))
                          same sum a[t,j] }
            |> Seq.forall id
        orthogonal && product

    /// The output of cells; reusable (can be sent to A or B) only without a radical, as the v0.6.0 eigenvectors.
    let surdOutput name (cells: Surd[,]) =
        let text = Array2D.map Surd.format cells |> Limits.jagged
        let rational = seq { for i in 0 .. cells.GetLength 0 - 1 do for j in 0 .. cells.GetLength 1 - 1 -> Surd.isRational cells[i,j] } |> Seq.forall id
        ResultMatrix(name, text, text, rational)

    let private rationalOutput name (cells: Rational[,]) =
        let field = Elimination.rationalField
        Limits.output name field.Format field.Pretty cells

    /// The Field of the step snapshots: they are written as text already (rational V, or Q and R with radicals).
    let textField: Field<string> =
        let fail _ _ = raise (InvalidOperationException("Internal check failed: arithmetic on step text."))
        let text: string -> string = id
        { Zero = "0"; One = "1"; Add = fail; Subtract = fail; Multiply = fail; Divide = fail
          Score = (fun _ -> 1.0); Format = text; Pretty = text }

    /// "a3 − (1/2)v1 + 2v2" for the terms named, coefficients as Core writes them.
    let private combination (cells: string array) (names: string array) =
        let terms =
            [ for i in 0 .. cells.Length - 1 do
                let cell = cells[i]
                if cell <> "0" then
                    let negative = cell.StartsWith '-'
                    let magnitude = if negative then cell.Substring 1 else cell
                    let coefficient = if magnitude = "1" then "" elif magnitude.Contains '/' then $"({magnitude})" else magnitude
                    yield negative, coefficient + names[i] ]
        match terms with
        | [] -> "0"
        | (negative, first) :: rest ->
            (if negative then "−" else "") + first + (rest |> List.map (fun (n, t) -> (if n then " − " else " + ") + t) |> String.concat "")

    /// Exact qr and orthogonalize up to 32 × 32. Outputs: Q (m × r, orthonormal columns) and, for qr, R (r × n, upper
    /// triangular in echelon form with rₖₖ > 0); then V (the orthogonal, unnormalized columns, rational) and ‖v‖²
    /// (r × 1). Steps (A up to 256 cells): each vₖ = aⱼ − Σ cᵢvᵢ with ‖vₖ‖², each skipped column, then Q and R.
    let private factor (request: CalculationRequest) (token: CancellationToken) =
        let isQr = request.Operation = "qr"
        let a = Expression.readExact "A" token request.A
        let m, n = a.GetLength 0, a.GetLength 1
        if m > order || n > order then
            Limits.fail (if isQr then $"Exact QR supports at most {order} rows and {order} columns."
                         else $"Exact orthogonalization supports at most {order} rows and {order} columns.")
        let trace = Trace(textField, request.ShowSteps, token)
        // Past 256 cells the first record gives the step limit warning, as elsewhere; then nothing more is recorded.
        if request.ShowSteps && a.Length > 256 then trace.Record("A", Array2D.map string a)
        let f = gramSchmidt token a
        assertion (isFactorization token a f) "VᵀV is diagonal and VU = A"
        let r = f.V.Length
        if r = 0 then Limits.fail "A has rank 0: there is no nonzero column to orthogonalize."
        let lengths, inverses = f.Lengths |> Array.map (fun r -> token.ThrowIfCancellationRequested(); Surd.sqrtAndInverse r) |> Array.unzip
        let q = Array2D.init m r (fun i k -> Surd.scale (f.V[k][i]) inverses[k])
        let rFactor = Array2D.init r n (fun k j -> Surd.scale f.U[k,j] lengths[k])
        let v = Array2D.init m r (fun i k -> f.V[k][i])
        if trace.CanRecord then
            let detail reading = { StepDetail.Empty with Reading = reading }
            let names j count = Array.append [| $"a{j + 1}" |] (Array.init count (fun i -> $"v{i + 1}"))
            let found = ref 0
            for j in 0 .. n - 1 do
                let c = f.Coefficients[j] |> Array.map string
                if found.Value < r && f.Kept[found.Value] = j then
                    let k = found.Value
                    found.Value <- k + 1
                    let expression = combination (Array.append [| "1" |] (f.Coefficients[j] |> Array.map (negate >> string))) (names j c.Length)
                    let length = string f.Lengths[k]
                    trace.RecordDetail($"v{k + 1} = {expression}, ‖v{k + 1}‖² = {length}", Array2D.init m 1 (fun i _ -> string (f.V[k][i])),
                                       StepKind.GramSchmidt, 0, j + 1, null, 0,
                                       { detail "vector" with FreeIndex = k + 1; Terminal = c; Value = length })
                else
                    let sum = combination c (Array.init c.Length (fun i -> $"v{i + 1}"))
                    trace.RecordDetail($"a{j + 1} = {sum}: depends on earlier columns, skipped", Array2D.zeroCreate 0 0,
                                       StepKind.GramSchmidt, 0, j + 1, null, 0, { detail "dependent" with Terminal = c })
            let norms = lengths |> Array.map Surd.format
            let list = norms |> Array.mapi (fun k t -> $"‖v{k + 1}‖ = {t}") |> String.concat ", "
            trace.RecordDetail($"Q: qₖ = vₖ/‖vₖ‖ with {list}", Array2D.map Surd.format q, StepKind.GramSchmidt, 0, 0, null, 0,
                               { detail "normalize" with Terminal = norms })
            if isQr then
                // With a skipped column R is r × n in echelon form: rₖₖ is not the pivot, the first nonzero entry is.
                let echelon = r < n
                let text =
                    if echelon then "R = QᵀA: rₖⱼ = qₖ · aⱼ, in echelon form: the first nonzero entry of row k is ‖vₖ‖ > 0"
                    else "R = QᵀA: rₖⱼ = qₖ · aⱼ, rₖₖ = ‖vₖ‖ > 0"
                trace.RecordDetail(text, Array2D.map Surd.format rFactor, StepKind.GramSchmidt, 0, 0, null, 0,
                                   { detail "R" with Count = (if echelon then 1 else 0) })
        let skipped = [| 0 .. n - 1 |] |> Array.filter (fun j -> not (Array.contains j f.Kept))
        if skipped.Length > 0 then
            let list = skipped |> Array.map (fun j -> string (j + 1)) |> String.concat ", "
            let noun = if skipped.Length = 1 then "Column" else "Columns"
            let verb, was = if skipped.Length = 1 then "depends", "was" else "depend", "were"
            let size = if r = 1 then "1 column" else $"{r} columns"
            trace.Warn $"{noun} {list} {verb} on earlier columns and {was} skipped; Q has {size}."
        let outputs =
            [| yield surdOutput "Q" q
               if isQr then yield surdOutput "R" rFactor
               yield rationalOutput "V" v
               yield rationalOutput "‖v‖²" (Array2D.init r 1 (fun k _ -> f.Lengths[k])) |]
        CalculationResult(outputs, trace.Steps, "", Nullable(), trace.Warnings)

    /// A row or column vector as an array, as floating point reads it.
    let private vectorOf (x: Rational[,]) =
        if x.GetLength 1 = 1 then Array.init (x.GetLength 0) (fun i -> x[i,0])
        elif x.GetLength 0 = 1 then Array.init (x.GetLength 1) (fun j -> x[0,j])
        else Limits.fail "Expected a row or column vector."

    /// The exact vector operations (decision D6: 64; no steps, D16). The messages are those of floating point.
    let private vectors (request: CalculationRequest) (token: CancellationToken) =
        let x = Expression.readExact "A" token request.A |> vectorOf
        let y = lazy (Expression.readExact "B" token request.B |> vectorOf)
        let sameLength () = if x.Length <> y.Value.Length then Limits.fail "Vector lengths must match."
        let column name (values: Rational[]) = rationalOutput name (Array2D.init values.Length 1 (fun i _ -> values[i]))
        let single outputs = CalculationResult(outputs, [||], "", Nullable(), [||])
        let vector values = single [| column "result" values |]
        let scalar value = single [| rationalOutput "result" (array2D [ [ value ] ]) |]
        let nonzero (v: Rational[]) = if v |> Array.forall (fun value -> value.IsZero) then Limits.fail "A nonzero vector is required."
        match request.Operation with
        | "vector-add" -> sameLength (); Array.map2 (fun p q -> Rational.Add(p, q)) x y.Value |> vector
        | "vector-subtract" -> sameLength (); Array.map2 (fun p q -> Rational.Subtract(p, q)) x y.Value |> vector
        | "vector-scale" ->
            let factor = Expression.scalarExact request.Scalar
            x |> Array.map (fun value -> Rational.Multiply(value, factor)) |> vector
        | "dot" -> sameLength (); dot token x y.Value |> scalar
        | "outer" ->
            let z = y.Value
            Limits.dimensions request.Limits true x.Length z.Length
            single [| rationalOutput "result" (Array2D.init x.Length z.Length (fun i j -> Rational.Multiply(x[i], z[j]))) |]
        | "cross" ->
            let z = y.Value
            if x.Length <> 3 || z.Length <> 3 then Limits.fail "Cross product requires two three-dimensional vectors."
            let term i j = Rational.Subtract(Rational.Multiply(x[i], z[j]), Rational.Multiply(x[j], z[i]))
            vector [| term 1 2; term 2 0; term 0 1 |]
        | "length" ->
            let squared = dot token x x
            let value = if squared.IsZero then Surd.ofRational Rational.Zero else Surd.sqrt squared
            single [| surdOutput "result" (array2D [ [ value ] ]) |]
        | "normalize" ->
            nonzero x
            let inverse = Surd.inverseSqrt (dot token x x)
            single [| surdOutput "result" (Array2D.init x.Length 1 (fun i _ -> Surd.scale x[i] inverse)) |]
        | "project" ->
            sameLength ()
            let z = y.Value
            nonzero z
            let c = Rational.Divide(dot token x z, dot token z z)
            z |> Array.map (fun value -> Rational.Multiply(c, value)) |> vector
        | _ -> Limits.fail "Unknown operation."

    let exact (request: CalculationRequest) (token: CancellationToken) =
        match request.Operation with
        | "qr" | "orthogonalize" -> factor request token
        | _ -> vectors request token
