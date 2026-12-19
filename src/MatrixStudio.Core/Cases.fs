namespace MatrixStudio.Core

open System
open System.Globalization
open System.Numerics
open System.Threading

/// How the rank of a matrix with one parameter depends on its value (v0.9.0).
///
/// 1. Fraction-free (Bareiss) elimination over ℚ[k] gives the rank r in general and a minor D of order r that is not the
///    zero polynomial. Where D(k₀) ≠ 0 the rank is r, so every special value is a root of D.
/// 2. At the roots of each factor of D the rank is calculated anew, never read off the general result: over ℚ or ℚ(√d)
///    with the value put in, and for every factor also by rankAtRoots, which needs no root. The two must agree.
/// 3. Roots where the rank is r after all are dropped. The parameter is real (decision D8): a factor without real
///    roots is only noted.
module internal CaseAnalysis =
    let private assertion condition what = if not condition then invalidOp $"Internal check failed: {what}."
    let private isZero (p: Rational[]) = p.Length = 1 && p[0].IsZero
    let private ofIntegers (p: BigInteger[]) = p |> Array.map (fun c -> Rational.Create(c, BigInteger.One))

    // ---- The rank in general and at the roots of a polynomial ----

    type private Elimination = { Rank: int; Minor: Rational[]; Negative: bool }

    /// Bareiss elimination over ℚ[k] with rows and columns swapped freely: the pivot is the entry of the lowest degree that
    /// accept takes. Every entry is a minor of A (up to its sign), so nothing grows beyond the size of the minors. Ends
    /// when accept takes none of the entries left. Minor is the last pivot.
    let private eliminate (token: CancellationToken) (accept: Rational[] -> bool) (input: Rational[][,]) =
        let m = Array2D.copy input
        let rows, columns = m.GetLength 0, m.GetLength 1
        let mutable rank = 0
        let mutable previous = [| Rational.One |]
        let mutable negative = false
        let mutable searching = true
        while searching && rank < min rows columns do
            token.ThrowIfCancellationRequested()
            let best =
                seq { for r in rank .. rows - 1 do
                          for c in rank .. columns - 1 do
                              if not (isZero m[r,c]) then yield r, c }
                |> Seq.sortBy (fun (r, c) -> m[r,c].Length)
                |> Seq.tryFind (fun (r, c) -> accept m[r,c])
            match best with
            | None -> searching <- false
            | Some (r, c) ->
                if r <> rank then
                    negative <- not negative
                    for j in 0 .. columns - 1 do
                        let held = m[rank,j]
                        m[rank,j] <- m[r,j]
                        m[r,j] <- held
                if c <> rank then
                    negative <- not negative
                    for i in 0 .. rows - 1 do
                        let held = m[i,rank]
                        m[i,rank] <- m[i,c]
                        m[i,c] <- held
                let pivot = m[rank,rank]
                for i in rank + 1 .. rows - 1 do
                    for j in rank + 1 .. columns - 1 do
                        token.ThrowIfCancellationRequested()
                        let left = Parametric.multiplyPolynomials pivot m[i,j]
                        let right = Parametric.multiplyPolynomials m[i,rank] m[rank,j]
                        let difference = Poly.add left (Poly.scale (Rational.Create(BigInteger.MinusOne, BigInteger.One)) right)
                        m[i,j] <- Parametric.dividePolynomials difference previous
                    m[i,rank] <- [| Rational.Zero |]
                previous <- pivot
                rank <- rank + 1
        { Rank = rank; Minor = previous; Negative = negative }

    let private gcd = Parametric.gcd

    /// Raised when a polynomial turns out to have a factor of its own: the rank may differ between their roots.
    exception private Splits of BigInteger[]

    /// The rank of A at the roots of the square-free primitive polynomial f, without the roots: elimination with pivots
    /// that are not 0 at any of them. When every minor of order s + 1 around a minor of order s that is not 0 there is
    /// 0 there, the rank is s (bordered minors). A pivot that is 0 at some of the roots only splits f, so f need not
    /// be irreducible. Returns the pieces of f, each with its rank.
    let rankAtRoots (token: CancellationToken) (input: Rational[][,]) (f: BigInteger[]) =
        let rec pieces (f: BigInteger[]) : (BigInteger[] * int) list =
            let accept (p: Rational[]) =
                let g = gcd token (Parametric.primitivePart p) f
                if g.Length = 1 then true
                elif g.Length = f.Length then false
                else raise (Splits g)
            match (try Choice1Of2 (eliminate token accept input) with Splits g -> Choice2Of2 g) with
            | Choice1Of2 result -> [ f, result.Rank ]
            | Choice2Of2 g ->
                let rest = Parametric.dividePolynomials (ofIntegers f) (ofIntegers g) |> Parametric.primitivePart
                pieces g @ pieces rest
        pieces f

    // ---- Real roots ----

    /// The real roots of a square-free polynomial without rational roots, from large to small, each rounded correctly to
    /// digits significant digits. Exact throughout: Sturm's theorem separates them, halving narrows them until both
    /// ends of an interval round to the same decimal (the root is irrational, so that always happens).
    let realRoots (token: CancellationToken) digits (f: BigInteger[]) : string[] =
        let trim (p: BigInteger[]) =
            match p |> Array.tryFindIndex (fun c -> not c.IsZero) with
            | None -> [||]
            | Some i ->
                let content = p |> Array.fold (fun g c -> BigInteger.GreatestCommonDivisor(g, c)) BigInteger.Zero
                p[i ..] |> Array.map (fun c -> c / content)
        /// A positive multiple of the remainder of p ÷ q.
        let remainder (p: BigInteger[]) (q: BigInteger[]) =
            let mutable r = p
            while r.Length >= q.Length do
                token.ThrowIfCancellationRequested()
                let scale, lead = BigInteger.Abs q[0], (if q[0].Sign < 0 then -r[0] else r[0])
                r <- r |> Array.mapi (fun i c -> scale * c - (if i < q.Length then lead * q[i] else BigInteger.Zero)) |> trim
            r
        let chain =
            let rec extend (p: BigInteger[]) (q: BigInteger[]) =
                if q.Length = 0 then [ p ] else p :: extend q (remainder p q |> Array.map (~-))
            extend f (trim (Poly.derivativeInteger f)) |> List.toArray
        /// The sign of p(n/2^e).
        let sign (p: BigInteger[]) (n: BigInteger) (e: int) =
            let mutable value = BigInteger.Zero
            for i in 0 .. p.Length - 1 do value <- value * n + (p[i] <<< (e * i))
            value.Sign
        let variations n e =
            chain |> Seq.map (fun p -> sign p n e) |> Seq.filter ((<>) 0) |> Seq.pairwise |> Seq.filter (fun (a, b) -> a <> b) |> Seq.length
        let bound =
            let largest = f |> Array.fold (fun m c -> BigInteger.Max(m, BigInteger.Abs c)) BigInteger.Zero
            BigInteger.One <<< int ((largest / BigInteger.Abs f[0] + 2I).GetBitLength())
        // Intervals (low, high]/2^e with exactly one root.
        let rec isolate low high e before after =
            token.ThrowIfCancellationRequested()
            match before - after with
            | 0 -> []
            | 1 -> [ low, high, e ]
            | _ ->
                let low, high, e = low * 2I, high * 2I, e + 1
                let middle = (low + high) / 2I
                let between = variations middle e
                isolate middle high e between after @ isolate low middle e before between
        /// |x| = value as an integer of digits digits and the power of ten of the first.
        let rounded (value: Rational) =
            let ten (n: int) = BigInteger.Pow(10I, n)
            let shifted (power: int) =   // value / 10^(power − digits + 1), rounded
                let k = power - digits + 1
                let n, d = if k >= 0 then value.Numerator, value.Denominator * ten k else value.Numerator * ten -k, value.Denominator
                (2I * n + d) / (2I * d)
            let mutable power = int (floor (BigInteger.Log10 value.Numerator - BigInteger.Log10 value.Denominator))
            // The estimate can be one off next to a power of ten.
            while shifted power >= ten digits do power <- power + 1
            while shifted power < ten (digits - 1) do power <- power - 1
            shifted power, power
        let refine (low: BigInteger, high: BigInteger, e: int) =
            let mutable low, high, e = low, high, e
            let mutable answer = None
            while answer.IsNone do
                token.ThrowIfCancellationRequested()
                if low.Sign * high.Sign > 0 then
                    let at (n: BigInteger) = rounded (Rational.Create(BigInteger.Abs n, BigInteger.One <<< e))
                    let first = at low
                    if first = at high then answer <- Some (low.Sign < 0, fst first, snd first)
                if answer.IsNone then
                    low <- low * 2I
                    high <- high * 2I
                    e <- e + 1
                    let middle = (low + high) / 2I
                    let s = sign f middle e
                    assertion (s <> 0) "an irrational root"
                    if s = sign f high e then high <- middle else low <- middle
            answer.Value
        let write (negative, value: BigInteger, power: int) =
            let text = (string value).TrimEnd '0'
            let body =
                if power < -5 || power >= 15 then
                    let exponent = (if power < 0 then "-" else "+") + (abs power).ToString("00", CultureInfo.InvariantCulture)
                    $"""{text[0]}{(if text.Length > 1 then "." + text.Substring 1 else "")}E{exponent}"""
                elif power < 0 then "0." + String('0', -power - 1) + text
                elif text.Length <= power + 1 then text.PadRight(power + 1, '0')
                else text.Substring(0, power + 1) + "." + text.Substring(power + 1)
            (if negative then "-" else "") + body
        isolate -bound bound 0 (variations -bound 0) (variations bound 0) |> List.map (refine >> write) |> List.toArray

    // ---- Special values ----

    type Roots =
        | RationalRoot of Rational
        | RadicalRoots of Quadratic * Quadratic   // the larger first
        | OtherRoots of string[]
        | NoRealRoot

    /// The real roots of a factor of degree 1, 2 or more.
    let rootsOf token digits (f: BigInteger[]) =
        match f with
        | [| a; b |] -> RationalRoot (Rational.Create(-b, a))
        | [| a; b; c |] ->
            let s, d = Poly.squareFreeInteger (b * b - 4I * a * c)
            if d.Sign < 0 then NoRealRoot
            else
                assertion (not d.IsZero && not d.IsOne) "a quadratic factor without rational roots"
                let root (s: BigInteger) = Radical.create d (Rational.Create(-b, 2I * a)) (Rational.Create(s, 2I * a))
                RadicalRoots (root s, root -s)   // a > 0
        | _ ->
            match realRoots token digits f with
            | [||] -> NoRealRoot
            | roots -> OtherRoots roots

    let private valueAt (field: Field<'T>) (ofRational: Rational -> 'T) (x: 'T) (p: Rational[]) =
        p |> Array.fold (fun acc c -> field.Add (field.Multiply acc x) (ofRational c)) field.Zero

    /// Steps that the report can show: at most 150, as for every calculation.
    let private stepLimit = 150
    let private stepWarning = "Step limit reached (256 cells per snapshot, 150 snapshots)."

    /// Collects the steps of several eliminations, each in its own field.
    type private Steps(show: bool, token: CancellationToken) =
        let steps = ResizeArray<CalculationStep>()
        let mutable truncated = false
        member _.Show = show
        member _.Append(own: CalculationStep array, incomplete) =
            truncated <- truncated || incomplete
            steps.AddRange own
        member this.Add(trace: Trace<'T>) = this.Append(trace.Steps, trace.Warnings.Length > 0)
        /// A step without a snapshot.
        member this.Note(parameter: string, reading, value, count, depth, message: string) =
            if show then
                let trace = Trace(Elimination.rationalField, true, token)
                trace.RecordDetail(message, Array2D.zeroCreate 0 0, StepKind.ParameterCase, 0, 0, null, 0,
                                   { StepDetail.Empty with Reading = reading; Element = parameter; Value = value; Count = count; Depth = depth })
                this.Add trace
        member _.Result = steps.ToArray() |> Array.truncate stepLimit
        member _.Warnings = if truncated || steps.Count > stepLimit then [| stepWarning |] else [||]

    /// ℚ(k) for the elimination in general: constants as pivots where there are some, else the lowest degree.
    let private generalField token parameter =
        { Parametric.field token parameter with
            Add = Parametric.add; Subtract = Parametric.subtract; Multiply = Parametric.multiply; Divide = Parametric.divide
            Score = fun f -> if Parametric.isZero f then 0.0 else 1.0 / (1.0 + double (Parametric.degreeOf f)) }

    /// The elimination in general, with a note before a division by a pivot with the parameter.
    let private generalElimination (trace: Trace<RationalFunction>) field token parameter reduced columns (a: Rational[][,]) =
        let onPivot (pivot: RationalFunction) =
            if (Parametric.tryConstant pivot).IsNone then
                let p = pivot.Numerator |> Parametric.primitivePart |> Parametric.factors token
                // Only where it is 0 matters: each factor once.
                let p = p |> Array.fold (fun product (f, _) -> Poly.multiplyInteger product f) [| BigInteger.One |]
                if p.Length > 1 then
                    let value = Parametric.factoredText token parameter (ofIntegers p)
                    trace.RecordDetail($"Assume {value} ≠ 0", Array2D.zeroCreate 0 0, StepKind.ParameterCase, 0, 0, null, 0,
                                       { StepDetail.Empty with Reading = "assume"; Element = parameter; Value = value })
        Elimination.reduceWith onPivot field trace reduced 0.0 columns (Array2D.map Parametric.polynomial a)

    /// The steps of the echelon form in general; returns the rank and the signed product of the pivots.
    let private generalSteps (steps: Steps) token parameter (a: Rational[][,]) =
        let field = generalField token parameter
        let trace = Trace(field, true, token)
        let m, pivots, swaps = generalElimination trace field token parameter false (a.GetLength 1) a
        steps.Add trace
        let product = pivots |> Array.mapi (fun r c -> m[r,c]) |> Array.fold Parametric.multiply Parametric.unit
        pivots.Length, (if swaps % 2 = 0 then product else Parametric.negate product)

    let private noRealRoot parameter f =
        $"{Parametric.integerText parameter f} has no real root, so it is never 0 for real {parameter}."

    /// A result by cases: the general one, the special values from large to small, the roots of polynomials.
    let private assemble parameter (steps: Steps) warnings general (values: (Radical.Real * string * string * ResultMatrix[])[])
                         (others: (BigInteger[] * string[] * string * ResultMatrix[])[]) =
        let values = values |> Array.sortWith (fun (x, _, _, _) (y, _, _, _) -> Radical.compareReal y x)
        let others = others |> Array.map (fun (f, approximate, status, outputs) -> Parametric.integerText parameter f, approximate, status, outputs)
        let excluded = Array.append (values |> Array.map (fun (_, text, _, _) -> text)) (others |> Array.map (fun (text, _, _, _) -> text))
        let status, outputs = general
        let cases =
            [| yield ParameterCase("general", null, null, null, excluded, status, outputs)
               for _, text, status, outputs in values do yield ParameterCase("value", text, null, null, null, status, outputs)
               for text, approximate, status, outputs in others do yield ParameterCase("roots", null, text, approximate, null, status, outputs) |]
        CalculationResult([||], steps.Result, "depends-on-parameter", Nullable(), warnings, [| parameter |], cases)

    /// det(A) of a square matrix as a polynomial.
    let determinantOf (token: CancellationToken) (a: Rational[][,]) =
        let result = eliminate token (fun _ -> true) a
        if result.Rank < a.GetLength 0 then [| Rational.Zero |]
        elif result.Negative then Poly.scale (Rational.Create(BigInteger.MinusOne, BigInteger.One)) result.Minor
        else result.Minor

    /// det(A), the same polynomial for every value of the parameter: no cases.
    let determinant (token: CancellationToken) showSteps parameter (a: Rational[][,]) =
        let n = a.GetLength 0
        Limits.square n (a.GetLength 1)
        let result = eliminate token (fun _ -> true) a
        let value =
            if result.Rank < n then [| Rational.Zero |]
            elif result.Negative then Poly.scale (Rational.Create(BigInteger.MinusOne, BigInteger.One)) result.Minor
            else result.Minor
        let factored = if isZero value then "0" else Parametric.factoredText token parameter value
        let steps = Steps(showSteps, token)
        if showSteps then
            let rank, product = generalSteps steps token parameter a
            assertion (rank = result.Rank) "the rank by the steps"
            if rank = n then
                assertion (Parametric.text token parameter product = Parametric.polynomialText parameter value) "the determinant by the steps"
            steps.Note(parameter, "determinant", factored, 0, 0, $"det(A) = {factored}: a polynomial, so this also holds where a pivot is 0")
        let expanded = Parametric.polynomialText parameter value
        let warnings =
            if value.Length < 3 then [||]
            else
                Parametric.factors token (Parametric.primitivePart value) |> Array.map fst
                |> Array.filter (fun f -> f.Length > 2 && (match rootsOf token 1 f with NoRealRoot -> true | _ -> false))
                |> Array.map (noRealRoot parameter)
        let cells = [| [| expanded |] |]
        // Factors marks the cell as a polynomial with another form as a product (see ExactFormat.FactoredDeterminant).
        let output = ResultMatrix("result", cells, cells, value.Length - 1 <= Parametric.maxInputDegree, (if factored = expanded then null else [| factored |]))
        CalculationResult([| output |], steps.Result, "", Nullable(), Array.append steps.Warnings warnings, [| parameter |])

    /// The rank by cases; a single result when it is the same for every real value.
    let rank (token: CancellationToken) showSteps digits parameter (a: Rational[][,]) =
        let rows, columns = a.GetLength 0, a.GetLength 1
        let general = eliminate token (fun _ -> true) a
        let r = general.Rank
        let steps = Steps(showSteps, token)
        if showSteps then
            let rank, _ = generalSteps steps token parameter a
            assertion (rank = r) "the rank by the steps"
            if r > 0 then
                let value = if general.Negative then Poly.scale (Rational.Create(BigInteger.MinusOne, BigInteger.One)) general.Minor else general.Minor
                let text = Parametric.factoredText token parameter value
                let isDeterminant = rows = columns && r = rows
                let what = if isDeterminant then $"det(A) = {text}" else $"A minor of order {r} is {text}"
                let conclusion = if value.Length = 1 then $"never 0, so the rank is always {r}" else $"where it is not 0, the rank is {r}"
                steps.Note(parameter, "minor", text, r, (if isDeterminant then 1 else 0), $"{what}: {conclusion}")
        let output name (rank: int) =
            let cells = [| [| string rank |] |]
            ResultMatrix(name, cells, cells, true)
        let status rank = if rows <> columns then "" elif rank = rows then "invertible" else "singular"
        let warnings = ResizeArray<string>()
        let values = ResizeArray<Radical.Real * string * int>()
        let others = ResizeArray<BigInteger[] * string[] * int>()
        /// The rank with a value put in, by the same elimination as for numbers, with its steps.
        let calculate (field: Field<'T>) (ofRational: Rational -> 'T) (x: 'T) =
            let m = a |> Array2D.map (valueAt field ofRational x)
            let trace = Trace(field, showSteps, token)
            let text = field.Format x
            trace.RecordDetail($"{parameter} = {text}", m, StepKind.ParameterCase, 0, 0, null, 0,
                               { StepDetail.Empty with Reading = "value"; Element = parameter; Value = text })
            let _, pivots, _ = Elimination.reduce field trace false 0.0 columns m
            // "Start" repeats the matrix just shown.
            let own = trace.Steps |> Array.filter (fun s -> not (s.Kind = StepKind.Text && s.Description = "Start"))
            own, trace.Warnings.Length > 0, pivots.Length
        let add (own: CalculationStep[], incomplete: bool, found: int) expected real text =
            assertion (found = expected) "the rank at a special value"
            steps.Append(own, incomplete)
            values.Add(real, text, found)
        if r > 0 then
            let factors =
                if general.Minor.Length = 1 then [||]
                else Parametric.factors token (Parametric.primitivePart general.Minor) |> Array.map fst
            let found =
                [ for f in factors do
                      for piece, rank in rankAtRoots token a f -> piece, rank, (if rank = r then NoRealRoot else rootsOf token digits piece) ]
            for f, rank, roots in found do
                token.ThrowIfCancellationRequested()
                let text = Parametric.integerText parameter f
                if rank = r then steps.Note(parameter, "unchanged", text, r, 0, $"{text} = 0: the rank is still {r}")
                else
                    assertion (rank < r) "a smaller rank at a special value"
                    match roots with
                    | RationalRoot x ->
                        let field = Elimination.rationalField
                        add (calculate field id x) rank { R = x; S = Rational.Zero; Root = BigInteger.One } (string x)
                    | RadicalRoots (first, second) ->
                        let field = Radical.field first.D
                        for x in [ first; second ] do
                            add (calculate field (Radical.ofRational first.D) x) rank { R = x.A; S = x.B; Root = x.D } (Radical.format x)
                    | OtherRoots approximate ->
                        steps.Note(parameter, "roots", text, rank, 0, $"{text} = 0: the rank is {rank}")
                        others.Add(f, approximate, rank)
                    | NoRealRoot ->
                        steps.Note(parameter, "no-real-root", text, 0, 0, $"{text} has no real root")
                        warnings.Add(noRealRoot parameter f)
        let warnings = Array.append steps.Warnings (warnings.ToArray())
        if values.Count = 0 && others.Count = 0 then
            CalculationResult([| output "result" r |], steps.Result, "", Nullable(), warnings, [| parameter |])
        else
            let case rank = status rank, [| output "rank" rank |]
            assemble parameter steps warnings (case r)
                (values.ToArray() |> Array.map (fun (x, text, rank) -> let status, outputs = case rank in x, text, status, outputs))
                (others.ToArray() |> Array.map (fun (f, approximate, rank) -> let status, outputs = case rank in f, approximate, status, outputs))

    // ---- Results that are formulas: REF, RREF, solutions, inverse ----

    /// What an operation reads from the (reduced) echelon form: its status and its outputs by name.
    let private interpret operation (field: Field<'T>) (m: 'T[,]) (pivots: int[]) columns : string * (string * 'T[,]) list =
        match operation with
        | "ref" | "rref" -> "", [ operation, m ]
        | "solve" ->
            let inconsistent =
                seq { for r in pivots.Length .. m.GetLength 0 - 1 do
                          for c in columns .. m.GetLength 1 - 1 -> field.Score m[r,c] > 0.0 }
                |> Seq.exists id
            if inconsistent then "inconsistent", []
            else
                let particular, basis = Elimination.solutions field m pivots columns (m.GetLength 1 - columns)
                if basis.GetLength 1 = 0 then "unique", [ "solution", particular ]
                else "infinite", [ "solution", particular; "null-space", basis ]
        // The outputs have the names they have without a parameter.
        | "null-space" ->
            let basis = snd (Elimination.solutions field m pivots columns 0)
            "", [ (if basis.GetLength 1 = 0 then "nullity", array2D [ [ field.Zero ] ] else "N(A)", basis) ]
        | "independence" ->
            let rank = array2D [ [ pivots |> Array.fold (fun sum _ -> field.Add sum field.One) field.Zero ] ]
            if pivots.Length = columns then "independent", [ "rank", rank ]
            else
                let basis = snd (Elimination.solutions field m pivots columns 0)
                "dependent", [ "rank", rank; "coefficients", basis[*,0..0] ]
        | _ ->   // inverse, and power with a negative exponent
            if pivots.Length < columns then "singular", []
            else "invertible", [ operation, Array2D.init columns columns (fun r c -> m[r,columns + c]) ]

    /// The steps that read a null space or a dependence off the reduced form, as without a parameter.
    let private recordReading operation (trace: Trace<'T>) (m: 'T[,]) pivots columns (items: (string * 'T[,]) list) =
        match operation, items with
        | "null-space", [ _, basis ] -> Spaces.readNullSpace trace "N(A)" "x" m pivots columns basis ignore
        | "independence", [ _; _, coefficients ] -> Spaces.readIndependence trace m pivots columns coefficients
        | "independence", _ -> Spaces.readIndependence trace m pivots columns null
        | _ -> ()

    /// The list with f added, kept pairwise coprime by splitting.
    let private addCoprime token (basis: BigInteger[] list) (f: BigInteger[]) =
        let quotient p q = Parametric.dividePolynomials (ofIntegers p) (ofIntegers q) |> Parametric.primitivePart
        let mutable f = f
        let split =
            [ for e in basis do
                  let g = if f.Length = 1 then f else gcd token e f
                  if g.Length = 1 then yield e
                  else
                      f <- quotient f g
                      yield g
                      if g.Length < e.Length then yield quotient e g ]
        if f.Length = 1 then split else split @ [ f ]

    /// ref, rref, solve, null-space, independence, inverse and power (a negative one: finish makes the power of the
    /// inverse) by cases. right is what stands beside A: B, or the identity; null for the operations on A alone.
    ///
    /// The formulas in general are true at k₀ when A has the same rank there and they are defined there: every row of
    /// the matrix is a combination of their rows at k₀ too (by continuity), and as many rows as the rank span no more.
    /// A row echelon form also needs its pivots to stay different from 0. Where the minor of the pivot columns is not 0,
    /// all that holds, so its roots are the only candidates (for a row echelon form also those of its pivots and
    /// denominators; for a system without solutions also those of a minor of [A | B]). Each one is calculated anew.
    let formulas (token: CancellationToken) showSteps digits parameter operation (finish: Trace<RationalFunction> -> RationalFunction[,] -> RationalFunction[,])
                 (a: Rational[][,]) (right: Rational[][,]) =
        let columns = a.GetLength 1
        let input = if isNull right then a else Elimination.augment a right
        let split = if isNull right then 0 else columns
        let reduced = operation <> "ref"
        let steps = Steps(showSteps, token)
        let outputs reusable format (items: (string * 'T[,]) list) =
            items |> List.map (fun (name, data) ->
                let cells = Array.init (data.GetLength 0) (fun r -> Array.init (data.GetLength 1) (fun c -> format data[r,c]))
                ResultMatrix(name, cells, cells, data |> Seq.cast<'T> |> Seq.forall reusable))
            |> List.toArray
        // In general.
        let field = generalField token parameter
        let trace = Trace(field, showSteps, token)
        let m, pivots, _ = generalElimination trace field token parameter reduced columns input
        let r = pivots.Length
        let status, items = interpret operation field m pivots columns
        if status = "singular" then Limits.fail "The matrix is singular."
        if showSteps then recordReading operation trace m pivots columns items
        let items = items |> List.map (fun (name, data) -> name, (if status = "invertible" then finish trace data else data) |> Array2D.map Parametric.checkedResult)
        steps.Add trace
        let generalItems = items
        let general =
            outputs (fun f -> Parametric.isPolynomial f && Parametric.degreeOf f <= Parametric.maxInputDegree) (Parametric.text token parameter) items
        // Candidates: polynomials at whose roots something can change.
        let minor (m: Rational[][,]) = (eliminate token (fun _ -> true) m).Minor
        /// Where one of these is 0, the formulas are not defined, or the pivots of a row echelon form are lost.
        let conditions =
            if status = "inconsistent" then []
            else
                // A dependence is not unique either: the one in general holds wherever it is defined and the rank is the same.
                let shown = if operation = "independence" then items |> List.map snd else [ m ]
                [ for data in shown do
                      for f in Seq.cast<RationalFunction> data do yield f.Denominator
                  if not reduced then yield! [ for i in 0 .. r - 1 -> m[i,pivots[i]].Numerator ] ]
                |> List.filter (fun p -> p.Length > 1) |> List.map Parametric.primitivePart |> List.distinct
        let candidates =
            let minors =
                [ if r > 0 then yield minor (Array2D.init (a.GetLength 0) r (fun i j -> a[i,pivots[j]]))
                  if status = "inconsistent" then yield minor input ]
                |> List.filter (fun p -> p.Length > 1) |> List.map Parametric.primitivePart
            // The denominators of a reduced form divide the first minor.
            minors @ (if reduced then [] else conditions)
            |> List.collect (Parametric.factors token >> Array.map fst >> Array.toList)
            |> List.fold (addCoprime token) []
        /// The pieces of f at whose roots the ranks of A and of the whole matrix and the conditions are the same.
        let refine f =
            let bySide = [ for piece, rank in rankAtRoots token a f do
                               if operation = "solve" then yield! [ for piece, whole in rankAtRoots token input piece -> piece, rank, whole ]
                               else yield piece, rank, rank ]
            let separate pieces (condition: BigInteger[]) =
                pieces |> List.collect (fun (piece: BigInteger[], rank, whole, lost) ->
                    let g = gcd token piece condition
                    if g.Length = 1 then [ piece, rank, whole, lost ]
                    elif g.Length = piece.Length then [ piece, rank, whole, true ]
                    else
                        let rest = Parametric.dividePolynomials (ofIntegers piece) (ofIntegers g) |> Parametric.primitivePart
                        [ g, rank, whole, true; rest, rank, whole, lost ])
            conditions |> List.fold separate (bySide |> List.map (fun (piece, rank, whole) -> piece, rank, whole, false))
        if showSteps && not candidates.IsEmpty then
            let product = candidates |> List.fold Poly.multiplyInteger [| BigInteger.One |]
            let text = Parametric.factoredText token parameter (ofIntegers product)
            steps.Note(parameter, "candidates", text, 0, 0, $"{text} = 0: the result is recomputed separately for each of these values")
        let statusAt rank whole =
            match operation with
            | "ref" | "rref" | "null-space" -> ""
            | "independence" -> if rank = columns then "independent" else "dependent"
            | "solve" -> if whole > rank then "inconsistent" elif rank = columns then "unique" else "infinite"
            | _ -> if rank < columns then "singular" else "invertible"
        let warnings = ResizeArray<string>()
        let values = ResizeArray<Radical.Real * string * string * ResultMatrix[]>()
        let others = ResizeArray<BigInteger[] * string[] * string * ResultMatrix[]>()
        /// The result with a value put in, by the same elimination as for numbers. A value that is not special must give
        /// what the formulas give.
        let calculate (field: Field<'T>) (ofRational: Rational -> 'T) reusable special (rank, whole) (x: 'T) =
            let data = input |> Array2D.map (valueAt field ofRational x)
            let trace = Trace(field, showSteps && special, token)
            let text = field.Format x
            trace.RecordDetail($"{parameter} = {text}", data, StepKind.ParameterCase, 0, 0, null, split,
                               { StepDetail.Empty with Reading = "value"; Element = parameter; Value = text })
            let found, pivots, _ = Elimination.reduce field trace reduced 0.0 columns data
            assertion (pivots.Length = rank) "the rank at a special value"
            let status, items = interpret operation field found pivots columns
            assertion (status = statusAt rank whole) "the status at a special value"
            if special then recordReading operation trace found pivots columns items
            elif operation = "independence" then
                for coefficients in generalItems |> List.filter (fst >> (=) "coefficients") |> List.map snd do
                    let c = coefficients |> Array2D.map (fun (f: RationalFunction) -> field.Divide (valueAt field ofRational x f.Numerator) (valueAt field ofRational x f.Denominator))
                    let product = Elimination.product field (Trace(field, false, token)) false token data c
                    assertion (product |> Seq.cast<'T> |> Seq.forall (fun v -> field.Score v = 0.0)) "the coefficients at a value that is not special"
            elif reduced && status <> "inconsistent" then
                let same (f: RationalFunction) (v: 'T) =
                    let top, bottom = valueAt field ofRational x f.Numerator, valueAt field ofRational x f.Denominator
                    field.Score (field.Subtract top (field.Multiply bottom v)) = 0.0
                assertion (Seq.forall2 same (Seq.cast<RationalFunction> m) (Seq.cast<'T> found)) "the formulas at a value that is not special"
            let own = trace.Steps |> Array.filter (fun s -> not (s.Kind = StepKind.Text && s.Description = "Start"))
            if special then steps.Append(own, trace.Warnings.Length > 0)
            text, status, outputs reusable field.Format items
        /// A row echelon form is not unique: whether the one in general, with x put in, is one of A there although a pivot
        /// is lost (k²−1 beside 0 at k = 1). It is when it has the shape, as many rows as the rank, and the same row space.
        let stillEchelon (field: Field<'T>) (ofRational: Rational -> 'T) rank (x: 'T) =
            let isZero v = field.Score v = 0.0
            let value = valueAt field ofRational x
            if reduced || Seq.cast<RationalFunction> m |> Seq.exists (fun f -> isZero (value f.Denominator)) then false
            else
                let g = m |> Array2D.map (fun f -> field.Divide (value f.Numerator) (value f.Denominator))
                let leads = [ for i in 0 .. g.GetLength 0 - 1 -> g[i,*] |> Array.tryFindIndex (isZero >> not) |> Option.defaultValue Int32.MaxValue ]
                let count = leads |> List.filter ((<>) Int32.MaxValue) |> List.length
                let rows = g.GetLength 0
                let both = Array2D.init (2 * rows) (g.GetLength 1) (fun i j -> if i < rows then g[i,j] else value input[i - rows,j])
                let _, pivots, _ = Elimination.reduce field (Trace(field, false, token)) false 0.0 columns both
                count = rank && pivots.Length = rank && leads |> List.pairwise |> List.forall (fun (i, j) -> i < j || j = Int32.MaxValue)
        for f in candidates do
            for piece, rank, whole, lost in refine f do
                token.ThrowIfCancellationRequested()
                let text = Parametric.integerText parameter piece
                let roots = rootsOf token digits piece
                let special =
                    (if status = "inconsistent" then whole = rank else rank < r || lost)
                    && (match roots with
                        | RationalRoot x -> not (stillEchelon Elimination.rationalField id rank x)
                        | RadicalRoots (x, _) -> not (stillEchelon (Radical.field x.D) (Radical.ofRational x.D) rank x)   // and so at its conjugate
                        | _ -> true)
                if not special then steps.Note(parameter, "same", text, 0, 0, $"{text} = 0: the general result holds")
                match roots with
                | RationalRoot x ->
                    let text, status, found = calculate Elimination.rationalField id (fun _ -> true) special (rank, whole) x
                    if special then values.Add({ R = x; S = Rational.Zero; Root = BigInteger.One }, text, status, found)
                | RadicalRoots (first, second) ->
                    for x in [ first; second ] do
                        let text, status, found = calculate (Radical.field first.D) (Radical.ofRational first.D) (fun v -> v.B.IsZero) special (rank, whole) x
                        if special then values.Add({ R = x.A; S = x.B; Root = x.D }, text, status, found)
                | OtherRoots approximate when special ->
                    let status = statusAt rank whole
                    let shown = status <> "inconsistent" && status <> "singular"
                    let what =
                        match status with
                        | "" -> $"the rank is {rank}"
                        | _ when shown -> $"{status}, the rank of A is {rank}"
                        | _ -> status
                    let trace = Trace(Elimination.rationalField, showSteps, token)
                    trace.RecordDetail($"{text} = 0: {what}", Array2D.zeroCreate 0 0, StepKind.ParameterCase, 0, 0, null, 0,
                                       { StepDetail.Empty with Reading = "roots-status"; Element = parameter; Value = text; Space = status; Count = (if shown then rank else 0) })
                    steps.Add trace
                    let cells = [| [| string rank |] |]
                    others.Add(piece, approximate, status, (if shown then [| ResultMatrix("rank", cells, cells, true) |] else [||]))
                | NoRealRoot when special ->
                    steps.Note(parameter, "no-real-root", text, 0, 0, $"{text} has no real root")
                    warnings.Add(noRealRoot parameter piece)
                | _ -> ()
        let warnings = Array.append steps.Warnings (warnings.ToArray())
        if values.Count = 0 && others.Count = 0 then
            // As without a parameter: the same names, "result" where there is only one, and no status for an inverse.
            let named = operation = "solve" || operation = "null-space" || operation = "independence"
            let general = if named then general else general |> Array.map (fun o -> ResultMatrix("result", o.Cells, o.Display, o.CanReuse))
            CalculationResult(general, steps.Result, (if named then status else ""), Nullable(), warnings, [| parameter |])
        else assemble parameter steps warnings (status, general) (values.ToArray()) (others.ToArray())
