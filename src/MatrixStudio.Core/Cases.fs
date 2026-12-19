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
    let private tooLarge () = Limits.fail "An intermediate fraction exceeds 16,384 bits."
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

    let private gcd token (p: BigInteger[]) (q: BigInteger[]) =
        try Poly.gcdInteger Poly.bitLimit token p q with Poly.TooLarge -> tooLarge ()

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

    type private Roots =
        | RationalRoot of Rational
        | RadicalRoots of Quadratic * Quadratic   // the larger first
        | OtherRoots of string[]
        | NoRealRoot

    /// The real roots of a factor of degree 1, 2 or more.
    let private rootsOf token digits (f: BigInteger[]) =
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

    /// The elimination in general with its steps, over ℚ(k): constants as pivots where there are some, else the lowest
    /// degree, and a note before a division by a pivot with the parameter. Returns the rank and the signed product of
    /// the pivots.
    let private generalSteps (steps: Steps) token parameter (a: Rational[][,]) =
        let format = Parametric.text token parameter
        let field =
            { Parametric.field token parameter with
                Add = Parametric.add; Subtract = Parametric.subtract; Multiply = Parametric.multiply; Divide = Parametric.divide
                Score = fun f -> if Parametric.isZero f then 0.0 else 1.0 / (1.0 + double (Parametric.degreeOf f)) }
        let parts = ResizeArray<CalculationStep>()
        let trace = Trace(field, true, token)
        let onPivot (pivot: RationalFunction) =
            if (Parametric.tryConstant pivot).IsNone then
                let p = pivot.Numerator |> Parametric.primitivePart |> Parametric.factors token
                // Only where it is 0 matters: each factor once.
                let p = p |> Array.fold (fun product (f, _) -> Poly.multiplyInteger product f) [| BigInteger.One |]
                if p.Length > 1 then
                    let value = Parametric.factoredText token parameter (ofIntegers p)
                    trace.RecordDetail($"Assume {value} ≠ 0", Array2D.zeroCreate 0 0, StepKind.ParameterCase, 0, 0, null, 0,
                                       { StepDetail.Empty with Reading = "assume"; Element = parameter; Value = value })
        let m, pivots, swaps = Elimination.reduceWith onPivot field trace false 0.0 (a.GetLength 1) (Array2D.map Parametric.polynomial a)
        steps.Add trace
        let product = pivots |> Array.mapi (fun r c -> m[r,c]) |> Array.fold Parametric.multiply Parametric.unit
        pivots.Length, (if swaps % 2 = 0 then product else Parametric.negate product)

    let private noRealRoot parameter f =
        $"{Parametric.integerText parameter f} has no real root, so it is never 0 for real {parameter}."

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
                      // Left whole past the bit limit, f could have repeated roots; rankAtRoots needs it square-free.
                      if f.Length > 2 && (gcd token f (Poly.derivativeInteger f)).Length > 1 then tooLarge ()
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
            let ordered = values.ToArray() |> Array.sortWith (fun (x, _, _) (y, _, _) -> Radical.compareReal y x)
            let others = others.ToArray() |> Array.map (fun (f, approximate, rank) -> Parametric.integerText parameter f, approximate, rank)
            let excluded = Array.append (ordered |> Array.map (fun (_, text, _) -> text)) (others |> Array.map (fun (text, _, _) -> text))
            let cases =
                [| yield ParameterCase("general", null, null, null, excluded, status r, [| output "rank" r |])
                   for _, text, rank in ordered do yield ParameterCase("value", text, null, null, null, status rank, [| output "rank" rank |])
                   for text, approximate, rank in others do
                       yield ParameterCase("roots", null, text, approximate, null, status rank, [| output "rank" rank |]) |]
            CalculationResult([||], steps.Result, "depends-on-parameter", Nullable(), warnings, [| parameter |], cases)
