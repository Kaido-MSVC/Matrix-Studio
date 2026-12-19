namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading

/// quadratic-form with one parameter (v0.9.0): the real line in maximal intervals and single values, each with the
/// definiteness of S = (A + Aᵀ)/2 there (S as without a parameter, see QuadraticForm).
///
/// Where the form can change: if det(S) is not identically 0, S is regular between the roots of the leading principal
/// minors Δ₁ … Δₙ, and Sylvester's criterion decides there from their signs. If det(S) is 0 for every value, a regular
/// principal minor of the order of the rank exists, so the rank, and with it the inertia, can only change at a root of one
/// of the 2ⁿ − 1 principal minors. These roots must all be rational or a + b√d; otherwise the calculation is refused, and
/// no approximate interval is given.
///
/// Every root is calculated on its own, with all principal minors where det(S) is 0: the signs of the leading ones say
/// nothing about semidefinite forms. Each class is checked against the inertia from the signs of the coefficients of
/// p(λ) = det(λI − S) at the same place (Descartes; every root is real).
module internal ParametricQuadratic =
    /// 2⁶ − 1 = 63 principal minors.
    let maxOrder = 6

    let private assertion condition what = if not condition then invalidOp $"Internal check failed: {what}."
    let private isZero (p: Rational[]) = p.Length = 1 && p[0].IsZero
    let private ofInteger (n: BigInteger) = Rational.Create(n, BigInteger.One)

    // ---- Points of the real line ----

    /// A root: a + b√d, exactly (b = 0 for a rational one).
    type private Point = { Value: Quadratic; Text: string }
    /// r + 0·√2: Radical takes no d that is a square.
    let private rational (r: Rational) = Radical.ofRational 2I r

    let private real (p: Point) : Radical.Real = { R = p.Value.A; S = p.Value.B; Root = p.Value.D }
    let private compare p q = Radical.compareReal (real p) (real q)

    let private valueAt (point: Point) (p: Rational[]) =
        let d = point.Value.D
        p |> Array.fold (fun sum c -> Radical.add (Radical.multiply sum point.Value) (Radical.ofRational d c)) (Radical.ofRational d Rational.Zero)
    let private signOf (v: Quadratic) = Radical.sign v.A v.B v.D

    /// The floor of x · 2^e, or one less.
    let private below (x: Radical.Real) (e: int) =
        let scale = BigInteger.One <<< e
        let floor (r: Rational) = BigInteger.Divide(r.Numerator - (if r.Numerator.Sign < 0 then r.Denominator - BigInteger.One else BigInteger.Zero), r.Denominator)
        // b√d = ±√(b²d).
        let radical =
            if x.S.IsZero then BigInteger.Zero
            else
                let square = Rational.Multiply(Rational.Multiply(x.S, x.S), ofInteger (x.Root * scale * scale))
                let root = Poly.isqrt (floor square)
                if x.S.Numerator.Sign > 0 then root else -root - BigInteger.One
        floor (Rational.Multiply(x.R, ofInteger scale)) + radical

    /// A rational number strictly between two points; null is the infinite end.
    let private between (low: Point option) (high: Point option) =
        match low, high with
        | None, None -> Rational.Zero
        | None, Some h -> ofInteger (below (real h) 0 - BigInteger.One)
        | Some l, None -> ofInteger (below (real l) 0 + 3I)
        | Some l, Some h ->
            let inside (r: Rational) =
                let x : Radical.Real = { R = r; S = Rational.Zero; Root = 2I }
                Radical.compareReal x (real l) > 0 && Radical.compareReal x (real h) < 0
            Seq.initInfinite id
            |> Seq.pick (fun e ->
                let middle = Rational.Create(below (real l) e + below (real h) e + BigInteger.One, BigInteger.One <<< (e + 1))
                if inside middle then Some middle else None)

    /// The real roots of a minor from small to large, each once.
    let private rootsOf token parameter name (factors: (BigInteger[] * int)[]) =
        [| for f, _ in factors do
             match CaseAnalysis.rootsOf token 10 f with
             | CaseAnalysis.RationalRoot r -> yield { Value = rational r; Text = string r }
             | CaseAnalysis.RadicalRoots (x, y) -> for v in [ x; y ] do yield { Value = v; Text = Radical.format v }
             | CaseAnalysis.NoRealRoot -> ()
             | CaseAnalysis.OtherRoots _ ->
                 let text = Parametric.integerText parameter f
                 let text = if text.Length > 100 then $"of degree {f.Length - 1}" else text
                 Limits.fail ($"Not supported: the principal minor {name} has a factor {text} whose real roots are neither rational nor of the form a+b√d, "
                              + "so the intervals have no exact ends. Give the parameter a value instead.") |]
        |> Array.sortWith compare

    // ---- Definiteness from principal minors ----

    /// The class from the signs of all principal minors, each with its order.
    let private classify (minors: (int * int)[]) =
        let definite sign = minors |> Array.forall (fun (order, s) -> (if order % 2 = 1 then sign * s else s) > 0)
        let semidefinite sign = minors |> Array.forall (fun (order, s) -> (if order % 2 = 1 then sign * s else s) >= 0)
        if minors |> Array.forall (fun (_, s) -> s = 0) then "zero"
        elif definite 1 then "positive-definite"
        elif definite -1 then "negative-definite"
        elif semidefinite 1 then "positive-semidefinite"
        elif semidefinite -1 then "negative-semidefinite"
        else "indefinite"

    /// The classes in the sign table.
    let private shortName status =
        match status with
        | "positive-definite" -> "PD"
        | "negative-definite" -> "ND"
        | "positive-semidefinite" -> "PSD"
        | "negative-semidefinite" -> "NSD"
        | "indefinite" -> "I"
        | _ -> "0"

    let private reason status =
        match status with
        | "positive-definite" | "positive-semidefinite" -> "none is negative"
        | "negative-definite" | "negative-semidefinite" -> "those of odd order are not positive, those of even order not negative"
        | "zero" -> "all are 0"
        | _ -> "their signs fit no semidefinite form"

    /// A principal minor: its rows and columns, its name ("Δ2", "M{1,3}") and value.
    type private Minor = { Order: int; Name: string; Value: Rational[]; Factors: (BigInteger[] * int)[] }

    /// One place of the line: a point, or the open interval between two neighbours.
    type private Place = { Low: Point option; High: Point option; IsPoint: bool; Signs: int[]; Status: string }

    let private lowText (p: Place) = match p.Low with Some x -> x.Text | None -> "-∞"
    let private highText (p: Place) = match p.High with Some x -> x.Text | None -> "∞"

    /// a is what the request holds, polynomials in the parameter; square, at most maxOrder rows.
    let run (token: CancellationToken) showSteps parameter (a: Rational[][,]) =
        let n = a.GetLength 0
        if n > maxOrder then
            Limits.fail "With a parameter, quadratic-form takes at most 6 rows and 6 columns: it may need all 2^n-1 principal minors."
        let text = Parametric.polynomialText parameter
        let half = Rational.Create(BigInteger.One, 2I)
        let symmetric = seq { for i in 0 .. n - 1 do for j in 0 .. i - 1 -> text a[i,j] = text a[j,i] } |> Seq.forall id
        let s = if symmetric then a else Array2D.init n n (fun i j -> Poly.scale half (Poly.add a[i,j] a[j,i]))
        let trace = EigenSteps.textTrace showSteps token
        if not symmetric then trace.Warn QuadraticForm.notSymmetric

        let minor name (rows: int[]) =
            token.ThrowIfCancellationRequested()
            let value = CaseAnalysis.determinantOf token (Array2D.init rows.Length rows.Length (fun i j -> s[rows[i],rows[j]]))
            { Order = rows.Length; Name = name; Value = value
              Factors = if value.Length = 1 then [||] else Parametric.factors token (Parametric.primitivePart value) }
        let leading = Array.init n (fun k -> minor $"Δ{k + 1}" [| 0 .. k |])
        /// By order, then by the rows.
        let all =
            lazy ([| 1 .. (1 <<< n) - 1 |]
                  |> Array.map (fun set -> [| for i in 0 .. n - 1 do if set &&& (1 <<< i) <> 0 then yield i |])
                  |> Array.sortBy (fun rows -> rows.Length, List.ofArray rows)
                  |> Array.map (fun rows -> minor ("M{" + String.Join(",", rows |> Array.map ((+) 1)) + "}") rows))
        let regular = not (isZero leading[n - 1].Value)
        let used = if regular then leading else all.Value
        let roots = used |> Array.map (fun m -> rootsOf token parameter m.Name m.Factors)
        let points =
            Array.concat roots |> Array.sortWith compare
            |> Array.fold (fun (kept: Point list) p -> match kept with last :: _ when compare last p = 0 -> kept | _ -> p :: kept) []
            |> List.rev |> List.toArray

        let characteristic = ParametricCharacteristic.coefficients token s
        let sample low high = { Value = rational (between low high); Text = "" }
        let signsOf (minors: Minor[]) at = minors |> Array.map (fun m -> signOf (valueAt at m.Value))
        let place low high isPoint =
            token.ThrowIfCancellationRequested()
            let at = if isPoint then Option.get low else sample low high
            let signs = signsOf used at
            let ordered (minors: Minor[]) signs = Array.map2 (fun (m: Minor) sign -> m.Order, sign) minors signs
            let status =
                if not regular then classify (ordered used signs)
                elif signs[n - 1] = 0 then classify (ordered all.Value (signsOf all.Value at))
                else
                    // Regular here, so definite (Sylvester) or indefinite.
                    match classify (ordered used signs) with
                    | "positive-definite" | "negative-definite" as definite -> definite
                    | _ -> "indefinite"
            let inertia = characteristic |> Array.map (valueAt at >> signOf >> BigInteger) |> QuadraticForm.inertiaByDescartes
            assertion (QuadraticForm.status inertia = status) "the principal minors agree with the signs of p(λ)"
            { Low = low; High = high; IsPoint = isPoint; Signs = signs; Status = status }
        let places =
            [| for i in 0 .. points.Length do
                 let low = if i = 0 then None else Some points[i - 1]
                 let high = if i = points.Length then None else Some points[i]
                 yield place low high false
                 if high.IsSome then yield place high high true |]

        /// Neighbours with the same class as one.
        let regions =
            let runs = ResizeArray<ResizeArray<Place>>()
            for p in places do
                match Seq.tryLast runs with
                | Some run when run[0].Status = p.Status -> run.Add p
                | _ -> runs.Add(ResizeArray [ p ])
            [| for run in runs do
                 let first, last = run[0], run[run.Count - 1]
                 if run.Count = 1 && first.IsPoint then yield ParameterCase("value", first.Low.Value.Text, null, null, null, first.Status, [||])
                 else
                     let interval = ParameterInterval(lowText first, highText last, first.IsPoint, last.IsPoint)
                     yield ParameterCase("interval", null, null, null, null, first.Status, [||], interval) |]

        if showSteps then
            let none : string[,] = Array2D.zeroCreate 0 0
            let detail reading = { StepDetail.Empty with Reading = reading; Element = parameter }
            let record message data detail = trace.RecordDetail(message, data, StepKind.ParameterCase, 0, 0, null, 0, detail)
            let list (minors: Minor[]) (values: string[]) = Array.map2 (fun (m: Minor) v -> $"{m.Name} = {v}") minors values |> String.concat ", "
            let pairs (minors: Minor[]) (values: string[]) = Array.map2 (fun (m: Minor) v -> [| m.Name; v |]) minors values |> Array.concat
            if not symmetric then record "S = (A + Aᵀ)/2" (Array2D.map text s) (detail "symmetric-part")
            let values (minors: Minor[]) = minors |> Array.map (fun m -> text m.Value)
            record $"Leading principal minors: {list leading (values leading)}" none
                   { detail "leading-minors" with Terminal = pairs leading (values leading) }
            if not regular then
                record $"Δ{n} = 0 for every {parameter}, so all principal minors decide (M with its rows and columns): {list used (values used)}" none
                       { detail "all-minors" with Count = n; Terminal = pairs used (values used) }
            Array.zip used roots |> Array.iter (fun (m, found) ->
                if m.Value.Length > 1 then
                    let factored = Parametric.factoredText token parameter m.Value
                    let where =
                        if found.Length = 0 then "no real root"
                        else "0 at " + (found |> Array.map (fun p -> $"{parameter} = {p.Text}") |> String.concat ", ")
                    record $"{m.Name} = {factored}: {where}" none
                           { detail "minor-roots" with Space = m.Name; Value = factored; Terminal = found |> Array.map _.Text })
            let header = places |> Array.map (fun p -> if p.IsPoint then lowText p else $"({lowText p},{highText p})")
            let signs i = places |> Array.map (fun p -> match p.Signs[i] with 0 -> "0" | 1 -> "+" | _ -> "-")
            let forms = places |> Array.map (fun p -> shortName p.Status)
            let message = "Signs (PD, ND: positive, negative definite; PSD, NSD: semidefinite; I: indefinite; 0: zero form)"
            // A step shows at most 256 cells: many minors go on in further tables, each with its first and last row.
            for part in [| 0 .. used.Length - 1 |] |> Array.chunkBySize (max 1 (256 / places.Length - 2)) do
                let rows = Array.concat [ [| header |]; Array.map signs part; [| forms |] ]
                let labels = Array.concat [ [| parameter |]; part |> Array.map (fun i -> used[i].Name); [| "form" |] ]
                record message (Array2D.init rows.Length places.Length (fun r c -> rows[r][c])) { detail "sign-table" with Terminal = labels }
            // Where det(S) becomes 0 the signs of the leading minors are not enough.
            if regular then
                for p in places do
                    if p.IsPoint && p.Signs[n - 1] = 0 then
                        let at = p.Low.Value
                        let values = all.Value |> Array.map (fun m -> Radical.format (valueAt at m.Value))
                        record $"{parameter} = {at.Text}: all principal minors (M with its rows and columns): {list all.Value values}; {reason p.Status}: {p.Status}" none
                               { detail "endpoint" with Value = at.Text; Space = p.Status; Terminal = pairs all.Value values }
            let conclusion = regions |> Array.map (fun item -> $"{ExactFormat.CaseCondition(parameter, item)}: {item.Status}") |> String.concat "; "
            let ends (item: ParameterCase) =
                if item.Kind = "value" then [| item.Status; item.Value; null; null |]
                else
                    let i = item.Interval
                    [| item.Status; null; (if i.LowerClosed then "[" else "(") + i.Lower; i.Upper + (if i.UpperClosed then "]" else ")") |]
            record $"Result: {conclusion}" none { detail "regions" with Terminal = regions |> Array.collect ends }

        let cells = leading |> Array.map (fun m -> [| text m.Value |])
        let reusable = leading |> Array.forall (fun m -> Parametric.degree m.Value <= Parametric.maxInputDegree)
        let status = if regions.Length = 1 then regions[0].Status else "depends-on-parameter"
        CalculationResult([| ResultMatrix("Δ", cells, cells, reusable) |], trace.Steps, status, Nullable(), trace.Warnings, [| parameter |], regions)
