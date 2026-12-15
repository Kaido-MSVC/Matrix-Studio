namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading

/// The shown steps of char-poly and exact eigen (v0.6.0 stage 4, report 2.5). Their snapshots hold text cells
/// (the entries λ − aᵢᵢ of λI − A, radicals), so they are recorded on a trace of strings; the structured fields of
/// the new kinds hold cells and coefficient lists ("1 -4 3", highest power first), from which LatexFormat and the
/// GUI write the formulas. Descriptions are for TXT reports only.
module internal EigenSteps =
    /// The step limits of Trace (Types.fs), shared by every part of one calculation.
    let cellLimit = 256
    let snapshotLimit = 150
    let limitWarning = "Step limit reached (256 cells per snapshot, 150 snapshots)."

    /// Text cells recorded as they are: a trace for snapshots that are not one field's numbers.
    let private textField : Field<string> =
        let none _ _ : string = raise (InvalidOperationException("Internal check failed: arithmetic on step text."))
        { Zero = "0"; One = "1"; Add = none; Subtract = none; Multiply = none; Divide = none
          Score = (fun _ -> 0.0); Format = id; Pretty = id }

    let textTrace enabled (token: CancellationToken) = Trace(textField, enabled, token)

    let private detail reading = { StepDetail.Empty with Reading = reading }

    /// "1 -4 3": the coefficients as cells, highest power first (the structured value of a polynomial).
    let coefficientsText (p: Rational[]) = p |> Array.map string |> String.concat " "

    /// A polynomial in λ as Core text: "λ^3-6λ^2+11λ-6", "-λ+1/2", "(1/2)λ^2-λ", "0". A non-constant term's
    /// fraction coefficient is in parentheses, so "(1/2)λ" never reads as 1/(2λ).
    let polynomialText (p: Rational[]) =
        let d = p.Length - 1
        let terms =
            [ for i in 0 .. d do
                let c = p[i]
                if not c.IsZero then
                    let power = d - i
                    let negative = c.Numerator.Sign < 0
                    let magnitude = if negative then Rational.Subtract(Rational.Zero, c) else c
                    let coefficient =
                        if power = 0 then string magnitude
                        elif magnitude.Numerator.IsOne && magnitude.Denominator.IsOne then ""
                        elif magnitude.Denominator.IsOne then string magnitude
                        else $"({magnitude})"
                    let variable = if power = 0 then "" elif power = 1 then "λ" else $"λ^{power}"
                    yield negative, coefficient + variable ]
        match terms with
        | [] -> "0"
        | (negative, first) :: rest ->
            (if negative then "-" else "") + first
            + (rest |> List.map (fun (n, t) -> (if n then "-" else "+") + t) |> String.concat "")

    /// "(λ-2)^2(λ^2-4λ+2)", "λ^2(λ-1)": monic factors with their multiplicities; λ itself without parentheses.
    let factoredText (factors: (Rational[] * int) list) =
        factors
        |> List.map (fun (q, m) ->
            let isLambda = q.Length = 2 && q[1].IsZero
            let body = if isLambda then "λ" else $"({polynomialText q})"
            if m = 1 then body else $"{body}^{m}")
        |> String.concat ""

    /// λI − A as text cells: λ − aᵢᵢ on the diagonal ("λ-2", "λ+1/2", "λ"), −aᵢⱼ elsewhere.
    let shiftCells (x: Rational[,]) =
        let n = x.GetLength 0
        Array2D.init n n (fun i j -> polynomialText (Poly.entry x i j))

    /// λI − A in floating point, with the display precision.
    let shiftCellsFloat (display: double -> string) (x: double[,]) =
        let n = x.GetLength 0
        Array2D.init n n (fun i j ->
            let a = x[i,j] + 0.0
            if i <> j then display (-a + 0.0)
            elif a = 0.0 then "λ"
            elif a > 0.0 then "λ-" + display a
            else "λ+" + display (-a))

    /// No snapshot: the step's text says everything (p(λ), the checks, the quadratic formula, the factored p(λ),
    /// PD = AP). Reports and the GUI show only the text for an empty snapshot of a v0.6.0 step.
    let private none : string[,] = Array2D.zeroCreate 0 0

    /// det of the submatrix of λI − A on the given rows and columns, by cofactor expansion (orders 1 to 3 only).
    let rec private minorDeterminant (x: Rational[,]) (rows: int list) (columns: int list) =
        match rows with
        | [] -> [| Rational.One |]
        | r :: rest ->
            columns |> List.mapi (fun k c ->
                let term = Poly.multiply (Poly.entry x r c) (minorDeterminant x rest (List.filter ((<>) c) columns))
                if k % 2 = 0 then term else Poly.scale (Rational.Create(BigInteger.MinusOne, BigInteger.One)) term)
            |> List.fold Poly.add [| Rational.Zero |]

    /// The steps of det(λI − A) (decision D4): the snapshot λI − A; for n = 2 and 3 the cofactor expansion along
    /// the first row with every minor written out (a 2 × 2 minor as p·s − q·r), for n = 4 one level (four 3 × 3
    /// minors given as polynomials); then p(λ) and the two checks tr(A) = −c₁ and det(A) = (−1)ⁿcₙ.
    let characteristic (trace: Trace<string>) (x: Rational[,]) (coefficients: Rational[]) =
        let n = x.GetLength 0
        let cells = shiftCells x
        trace.RecordDetail("λI − A", cells, StepKind.CharPolyTerm, 0, 0, null, 0, detail "matrix")
        if n >= 2 && n <= 4 then
            let rest = [ 1 .. n - 1 ]
            for j in 0 .. n - 1 do
                if trace.CanRecord then
                    let columns = [ 0 .. n - 1 ] |> List.filter ((<>) j)
                    let element = Poly.entry x 0 j
                    let minor = minorDeterminant x rest columns
                    let sign = if j % 2 = 0 then BigInteger.One else BigInteger.MinusOne
                    let term = Poly.scale (Rational.Create(sign, BigInteger.One)) (Poly.multiply element minor)
                    let snapshot = Array2D.init (n - 1) (n - 1) (fun r c -> cells[r + 1, (List.item c columns)])
                    let terminal = if n = 3 then [| snapshot[0,0]; snapshot[0,1]; snapshot[1,0]; snapshot[1,1] |] else null
                    let signText = if sign.IsOne then "+" else "−"
                    trace.RecordDetail(
                        $"(λI−A)1{j + 1}·C1{j + 1} = ({polynomialText element})·({signText}1)·({polynomialText minor}) = {polynomialText term}; M1{j + 1} (row 1 and column {j + 1} removed):",
                        snapshot, StepKind.CharPolyTerm, 1, j + 1, null, 0,
                        { detail "term" with Element = polynomialText element; Minor = coefficientsText minor
                                             Value = coefficientsText term; Depth = 1; Terminal = terminal })
        trace.RecordDetail($"p(λ) = {polynomialText coefficients}", none, StepKind.CharPolyTerm,
                           0, 0, null, 0, { detail "polynomial" with Value = coefficientsText coefficients })
        let mutable tr = Rational.Zero
        for i in 0 .. n - 1 do tr <- Rational.Add(tr, x[i,i])
        let det = if n % 2 = 0 then coefficients[n] else Rational.Subtract(Rational.Zero, coefficients[n])
        trace.RecordDetail($"tr(A) = {tr} = −c1", none, StepKind.CharPolyTerm, 0, 0, null, 0,
                           { detail "trace" with Value = string tr })
        trace.RecordDetail($"det(A) = {det} = (−1)^{n}·c{n}", none, StepKind.CharPolyTerm, 0, n, null, 0,
                           { detail "determinant" with Value = string det })

    /// The floating-point steps: λI − A, p(λ) and the two checks (no expansion: its terms would be rounded).
    let characteristicFloat (trace: Trace<string>) (display: double -> string) (x: double[,]) (coefficients: double[])
                            (tr: double) (det: double) =
        let n = x.GetLength 0
        trace.RecordDetail("λI − A", shiftCellsFloat display x, StepKind.CharPolyTerm, 0, 0, null, 0, detail "matrix")
        let cells = coefficients |> Array.map (fun c -> display (c + 0.0))
        trace.RecordDetail($"""p(λ): {String.Join(" ", cells)}""", none, StepKind.CharPolyTerm, 0, 0, null, 0,
                           { detail "polynomial" with Value = String.Join(" ", cells) })
        trace.RecordDetail($"tr(A) = {display (tr + 0.0)} = −c1", none, StepKind.CharPolyTerm, 0, 0, null, 0,
                           { detail "trace" with Value = display (tr + 0.0) })
        trace.RecordDetail($"det(A) = {display (det + 0.0)} = (−1)^{n}·c{n}", none, StepKind.CharPolyTerm,
                           0, n, null, 0, { detail "determinant" with Value = display (det + 0.0) })

    /// The factorization of p(λ): one synthetic division per rational root and per multiplicity (snapshot: the
    /// coefficients, the products and the sums, whose last is the remainder 0), the roots of each quadratic factor
    /// (Δ and the formula, its pair as "(1±√5)/2"), then p(λ) as a product.
    let factorization (trace: Trace<string>) (p: Rational[]) (roots: (Rational * int) list)
                      (quadratics: (Rational[] * string * int) list) (unsplit: (Rational[] * int) list) =
        let mutable rest = p
        for r, m in roots do
            for _ in 1 .. m do
                let d = rest.Length - 1
                let sums = Array.create (d + 1) Rational.Zero
                let products = Array.create (d + 1) Rational.Zero
                sums[0] <- rest[0]
                for k in 1 .. d do
                    products[k] <- Rational.Multiply(r, sums[k - 1])
                    sums[k] <- Rational.Add(rest[k], products[k])
                if not sums[d].IsZero then raise (InvalidOperationException("Internal check failed: a root divides p(λ)."))
                let quotient = sums[.. d - 1]
                do
                    let table = Array2D.init 3 (d + 1) (fun i k -> string (match i with 0 -> rest[k] | 1 -> products[k] | _ -> sums[k]))
                    let linear = polynomialText [| Rational.One; Rational.Subtract(Rational.Zero, r) |]
                    trace.RecordDetail($"λ = {r}: {polynomialText rest} = ({linear})({polynomialText quotient})", table,
                                       StepKind.SyntheticDivision, 0, 0, string r, 0,
                                       { detail "root" with Value = string r; Minor = coefficientsText rest; Element = coefficientsText quotient })
                rest <- quotient
        for q, pair, _ in quadratics do
            let delta = Rational.Subtract(Rational.Multiply(q[1], q[1]), Rational.Multiply(Rational.Create(4I, BigInteger.One), q[2]))
            trace.RecordDetail($"{polynomialText q} = 0: Δ = {delta}, λ = {pair}", none, StepKind.QuadraticRoots,
                               0, 0, null, 0, { detail "quadratic" with Minor = coefficientsText q; Value = string delta; Element = pair })
        let factors =
            [ for r, m in roots -> [| Rational.One; Rational.Subtract(Rational.Zero, r) |], m ]
            @ [ for q, _, m in quadratics -> q, m ]
            @ unsplit
        let terminal = factors |> List.collect (fun (q, m) -> [ coefficientsText q; string m ]) |> Array.ofList
        // One factor once is p(λ) itself, already shown: nothing to factor.
        match factors with
        | [ _, 1 ] -> ()
        | _ ->
            trace.RecordDetail($"p(λ) = {factoredText factors}", none, StepKind.CharPolyTerm, 0, 0, null, 0,
                               { detail "factored" with Value = coefficientsText p; Terminal = terminal })

    /// A factor f of p(λ) that occurs Multiplicity > 1 times: f(A), and the ranks of f(A), f(A)², … up to the first
    /// equal to n − Multiplicity·deg f, where the null space has its full dimension. Split is None when f is
    /// irreducible (the number of ranks is its exponent in m(λ)), else the factors Krylov vectors gave.
    type Repeated =
        { Factor: Rational[]; Multiplicity: int; Value: Rational[,]; Ranks: int[]; Split: (Rational[] * int) list option }

    /// Factors and exponents in turn, as in CharPolyTerm "factored" and ResultMatrix.Factors.
    let factorsText (factors: (Rational[] * int) list) =
        factors |> List.collect (fun (q, e) -> [ coefficientsText q; string e ]) |> Array.ofList

    /// The minimal polynomial: each repeated factor with its ranks in one table, then m(λ) as a product.
    let minimal (trace: Trace<string>) n (m: Rational[]) (factors: (Rational[] * int) list) (repeated: Repeated list) =
        repeated |> List.iteri (fun i r ->
            let number = i + 1
            let name = $"f{number}"
            let degree = r.Factor.Length - 1
            let isLambda = degree = 1 && r.Factor[1].IsZero
            let shown = not isLambda && n * n <= cellLimit
            let value = if isLambda then $"{name}(A) = A" elif shown then $"{name}(A):" else ""
            trace.RecordDetail($"{name}(λ) = {polynomialText r.Factor} divides p(λ) {r.Multiplicity} times; {value}".TrimEnd(' ', ';'),
                               (if shown then Array2D.map string r.Value else none), StepKind.MinimalExponent, 0, 0, null, 0,
                               { detail "factor" with FreeIndex = number; Minor = coefficientsText r.Factor; Count = r.Multiplicity })
            let last = r.Ranks.Length
            let target = n - r.Multiplicity * degree
            let conclusion = if r.Split.IsNone then $"the exponent of {name} in m(λ) is {last}" else "the null space stops growing there"
            let table = Array2D.init 2 last (fun row k -> string (if row = 0 then k + 1 else r.Ranks[k]))
            trace.RecordDetail($"k and rank {name}(A)^k: {n} − {r.Multiplicity}·{degree} = {target} is reached at k = {last}; {conclusion}",
                               table, StepKind.MinimalExponent, 0, 0, null, 0,
                               { detail "ranks" with FreeIndex = number; Count = last; Value = string target
                                                     Depth = (if r.Split.IsSome then 1 else 0)
                                                     Terminal = [| string n; string r.Multiplicity; string degree |] })
            match r.Split with
            | None -> ()
            | Some split ->
                let dimension = r.Multiplicity * degree
                trace.RecordDetail($"{name} may factor further: the vectors of that null space, of dimension {dimension}, have the minimal polynomials whose least common multiple is {factoredText split}",
                                   none, StepKind.MinimalExponent, 0, 0, null, 0,
                                   { detail "krylov" with FreeIndex = number; Count = dimension; Terminal = factorsText split }))
        let product = match factors with [ _, 1 ] -> "" | _ -> $" = {factoredText factors}"
        let reason = if repeated.IsEmpty then "No factor of p(λ) is repeated, so m(λ) = p(λ)" else "m(λ)"
        trace.RecordDetail($"{reason}{product} = {polynomialText m}; check: m(A) = 0", none, StepKind.MinimalExponent, 0, 0, null, 0,
                           { detail "minimal" with Value = coefficientsText m; Terminal = factorsText factors
                                                   Count = (if repeated.IsEmpty then 1 else 0) })

    /// One exact eigenvalue of the Jordan form as text. Shift is N = A − λI (null: not shown), Columns its columns of P
    /// (null past 256 cells), FirstColumn the first of them (1-based), Factors the number each chain was multiplied
    /// by (null: none), Conjugate the number of the eigenvalue whose conjugate chains these are.
    type JordanValue =
        { Number: int; Value: string; IsZero: bool; Multiplicity: int; Shift: string[,]; Ranks: int[]; Sizes: int list
          Conjugate: int option; FirstColumn: int; Columns: string[,]; Factors: string[] }

    let private sizesText (sizes: int list) = sizes |> List.map string |> String.concat ", "

    /// k, the rank of the k-th power, the blocks of size ≥ k and the blocks of size k (without sizes: the first two).
    let private rankTable (ranks: int[]) (sizes: int list option) =
        let count holds = sizes |> Option.defaultValue [] |> List.filter holds |> List.length
        Array2D.init (if sizes.IsSome then 4 else 2) ranks.Length (fun row c ->
            let k = c + 1
            string (match row with 0 -> k | 1 -> ranks[c] | 2 -> count (fun s -> s >= k) | _ -> count ((=) k)))

    /// "v, N1v, N1^2v" (up to 4 vectors), "v, N1v, ..., N1^7v".
    let private chainText (name: string) length =
        let vector k = if k = 0 then "v" elif k = 1 then $"{name}v" else $"{name}^{k}v"
        (if length <= 4 then [ for k in 0 .. length - 1 -> vector k ] else [ vector 0; vector 1; "..."; vector (length - 1) ])
        |> String.concat ", "

    /// N = A − λI, its rank sequence with the block sizes, then each chain; for a conjugate one step.
    let jordanValue (trace: Trace<string>) n (j: JordanValue) =
        let i = j.Number
        let sizes = Array.ofList j.Sizes
        let orNone (m: string[,]) = if isNull m then none else m
        match j.Conjugate with
        | Some other ->
            trace.RecordDetail($"λ{i} = {j.Value} is the conjugate of λ{other}: the same blocks {sizesText j.Sizes} and the conjugate chains, columns {j.FirstColumn} to {j.FirstColumn + j.Multiplicity - 1} of P",
                               orNone j.Columns, StepKind.JordanRanks, 0, j.FirstColumn, null, 0,
                               { detail "conjugate" with FreeIndex = i; Value = j.Value; Count = other; Pivots = sizes
                                                         Depth = j.FirstColumn + j.Multiplicity - 1 })
        | None ->
            let name = $"N{i}"
            let definition = if j.IsZero then $"{name} = A − λ{i}I = A" else $"{name} = A − λ{i}I"
            trace.RecordDetail($"λ{i} = {j.Value} with alg = {j.Multiplicity}: {definition}", orNone j.Shift, StepKind.JordanRanks, 0, 0, null, 0,
                               { detail "shift" with FreeIndex = i; Value = j.Value; Count = j.Multiplicity; Depth = (if j.IsZero then 1 else 0) })
            let last = j.Ranks.Length
            trace.RecordDetail($"k, rank {name}^k, blocks of size ≥ k, blocks of size k: {n} − {j.Multiplicity} = {n - j.Multiplicity} is reached at k = {last}; block sizes {sizesText j.Sizes}",
                               rankTable j.Ranks (Some j.Sizes), StepKind.JordanRanks, 0, 0, null, 0,
                               { detail "ranks" with FreeIndex = i; Value = string (n - j.Multiplicity); Count = last; Pivots = sizes
                                                     Terminal = [| string n; string j.Multiplicity |] })
            let mutable column = j.FirstColumn
            sizes |> Array.iteri (fun c length ->
                let first = column
                let power k = if k = 1 then name else $"{name}^{k}"
                let conditions = if length = 1 then $"{name}v = 0" else $"{power length}v = 0, {power (length - 1)}v ≠ 0"
                let factor = if isNull j.Factors[c] then "" else $" (the chain times {j.Factors[c]} for integer entries)"
                let place = if length = 1 then $"column {first} of P" else $"columns {first} to {first + length - 1} of P in the reverse order"
                // In P the chain runs from N^(k−1)v to v.
                let snapshot =
                    if isNull j.Columns then none
                    else
                        let offset = first - j.FirstColumn
                        Array2D.init n length (fun r k -> j.Columns[r, offset + length - 1 - k])
                trace.RecordDetail($"Chain {c + 1} of λ{i}, length {length}: {conditions}; {chainText name length}: {place}{factor}", snapshot,
                                   StepKind.JordanChain, c + 1, first, j.Factors[c], 0,
                                   { detail "chain" with FreeIndex = i; Count = length })
                column <- first + length)

    /// An unsplit factor q with its multiplicity: q(A) and its rank sequence, from which every root of q gets the same
    /// block sizes; sizes is None when q may factor further, since its roots can then differ.
    let jordanFactor (trace: Trace<string>) n number (q: Rational[]) multiplicity (value: string[,]) (ranks: int[]) (sizes: int list option) =
        let name = $"q{number}"
        let degree = q.Length - 1
        let shown = not (isNull value)
        let conclusion =
            if multiplicity = 1 then "once, so each of its roots has one block, of size 1"
            elif shown then $"{multiplicity} times; {name}(A):"
            else $"{multiplicity} times"
        trace.RecordDetail($"{name}(λ) = {polynomialText q} divides p(λ) {conclusion}", (if shown then value else none), StepKind.JordanRanks, 0, 0, null, 0,
                           { detail "factor" with FreeIndex = number; Minor = coefficientsText q; Count = multiplicity })
        if multiplicity > 1 then
            let last = ranks.Length
            let target = n - multiplicity * degree
            let rows, conclusion =
                match sizes with
                | Some sizes -> ", blocks of size ≥ k, blocks of size k (for each root)", $"block sizes {sizesText sizes} for each root"
                | None -> "", $"{name} may factor further, so its roots can have different blocks"
            trace.RecordDetail($"k, rank {name}(A)^k{rows}: {n} − {multiplicity}·{degree} = {target} is reached at k = {last}; {conclusion}",
                               rankTable ranks sizes, StepKind.JordanRanks, 0, 0, null, 0,
                               { detail "factor-ranks" with FreeIndex = number; Value = string target; Count = last
                                                            Pivots = Array.ofList (defaultArg sizes []); Depth = (if sizes.IsNone then 1 else 0)
                                                            Terminal = [| string n; string multiplicity; string degree |] })

    /// P, J, AP, then PJ = AP as text (checked column by column in each field before).
    let jordanForm (trace: Trace<string>) (p: string[,]) (j: string[,]) (ap: string[,]) =
        trace.RecordDetail("P: the chains as columns, in the order of λ", p, StepKind.Diagonalize, 0, 0, null, 0, detail "chains")
        trace.RecordDetail("J: the Jordan blocks in the same order", j, StepKind.Diagonalize, 0, 0, null, 0, detail "J")
        trace.RecordDetail("AP", ap, StepKind.Diagonalize, 0, 0, null, 0, detail "AP")
        trace.RecordDetail("PJ = AP (the matrix of the step before), so A = PJP^-1", none, StepKind.Diagonalize, 0, 0, null, 0, detail "PJ")

    let jordanApproximate (trace: Trace<string>) (j: string[,]) =
        trace.RecordDetail("J: the Jordan blocks in the order of λ; the block sizes are exact, the eigenvalues marked ≈ are not", j,
                           StepKind.Diagonalize, 0, 0, null, 0, detail "J-approximate")

    /// P, D, AP, then PD = AP as text (checked column by column in each field before).
    let diagonalization (trace: Trace<string>) (p: string[,]) (d: string[,]) (ap: string[,]) =
        trace.RecordDetail("P: the eigenvectors as columns, in the order of λ", p, StepKind.Diagonalize, 0, 0, null, 0, detail "P")
        trace.RecordDetail("D: the eigenvalues in the same order", d, StepKind.Diagonalize, 0, 0, null, 0, detail "D")
        trace.RecordDetail("AP", ap, StepKind.Diagonalize, 0, 0, null, 0, detail "AP")
        // PD is the matrix AP of the step before: the text says so instead of showing it again.
        trace.RecordDetail("PD = AP (the matrix of the step before), so A = PDP^-1", none, StepKind.Diagonalize, 0, 0, null, 0, detail "PD")

    /// One exact eigenvalue of A^k or e^A as text: G and N (null past 256 cells; N also when the largest block has the
    /// size 1), and the number of the eigenvalue whose conjugates they are.
    type SpectralValue =
        { Number: int; Value: string; Multiplicity: int; Size: int; Conjugate: int option; Projection: string[,]; Nilpotent: string[,] }

    let spectralValue (trace: Trace<string>) (v: SpectralValue) =
        let i = v.Number
        let orNone (m: string[,]) = if isNull m then none else m
        let record text snapshot reading count =
            trace.RecordDetail(text, orNone snapshot, StepKind.SpectralTerm, 0, 0, null, 0,
                               { detail reading with FreeIndex = i; Value = v.Value; Count = count; Depth = v.Size })
        match v.Conjugate with
        | Some j ->
            record $"λ{i} = {v.Value} is the conjugate of λ{j}: G{i} is the conjugate of G{j}" v.Projection "conjugate" j
            if v.Size > 1 then record $"N{i} is the conjugate of N{j}" v.Nilpotent "conjugate-nilpotent" j
        | None ->
            let shifted = if v.Size = 1 then $"A − λ{i}I" else $"(A − λ{i}I)^{v.Size}"
            record $"λ{i} = {v.Value} with alg = {v.Multiplicity} and largest block {v.Size}: G{i} = V(WᵀV)^-1 Wᵀ, V and W bases of the null spaces of {shifted} and its transpose"
                   v.Projection "projection" v.Multiplicity
            if v.Size > 1 then record $"N{i} = (A − λ{i}I)G{i}, N{i}^{v.Size} = 0" v.Nilpotent "nilpotent" v.Size

    /// The rational matrices X and Y of a complex pair (numbers i and j) with the blocks size, and its term of e^A.
    let spectralPair (trace: Trace<string>) i j size (term: string) (x: string[,]) (y: string[,]) =
        let root = match (term.Split ' ')[3] with "1" -> "" | r -> r
        let sum = if size = 1 then $"G{i}" elif size = 2 then $"G{i} + N{i}" else $"G{i} + N{i} + … + N{i}^{size - 1}/{size - 1}!"
        let step text (snapshot: string[,]) reading =
            trace.RecordDetail(text, (if isNull snapshot then none else snapshot), StepKind.SpectralTerm, 0, 0, null, 0,
                               { detail reading with FreeIndex = i; Count = j; Depth = size; Terminal = [| term |] })
        step $"λ{i} and λ{j} together in real numbers: {sum} = (X{i} + i{root}Y{i})/2; X{i}:" x "real"
        step $"""Y{i}; the two terms add up to {ExactFormat.MatrixFunction("e^A", [| term |], false)}""" y "imaginary"

    /// The check of the projections, then the formula (name "A^k" or "e^A").
    let spectralFormula (trace: Trace<string>) name (terms: string[]) =
        let record text (d: StepDetail) = trace.RecordDetail(text, none, StepKind.SpectralTerm, 0, 0, null, 0, d)
        record "Check: the sum of all Gi is I, the sum of all λi Gi + Ni is A" (detail "check")
        record $"{name} = {ExactFormat.MatrixFunction(name, terms, false)}" { detail "formula" with Element = name; Terminal = terms }

    /// e^A of a nilpotent A: the powers A², A³, … that are not 0 (null: not shown), then the finite series; A^size = 0.
    let nilpotentSeries (trace: Trace<string>) size (powers: string[,][]) =
        let record text snapshot reading count =
            trace.RecordDetail(text, snapshot, StepKind.SpectralTerm, 0, 0, null, 0, { detail reading with Count = count })
        if not (isNull powers) then powers |> Array.iteri (fun k m -> record $"A^{k + 2}" m "power" (k + 2))
        let terms = [ for j in 0 .. size - 1 -> match j with 0 -> "I" | 1 -> "A" | _ -> $"A^{j}/{j}!" ]
        record $"""A^{size} = 0, so e^A = {String.concat " + " terms}""" none "series" size

    let private isReading (step: CalculationStep) =
        (step.Kind = StepKind.ReadBasis && step.Reading <> "shift" && step.Reading <> "rref")
        || step.Kind = StepKind.JordanRanks || step.Kind = StepKind.JordanChain || step.Kind = StepKind.SpectralTerm

    let private isRref (step: CalculationStep) = step.Kind = StepKind.ReadBasis && step.Reading = "rref"

    /// One calculation's steps from its parts, within 150 snapshots: the head (p(λ) and its factorization) and
    /// the tail (P, D, AP, PD) whole; the eigenspaces share what is left in the order of λ, each at most
    /// (left over)/(eigenspaces still to come), so a long elimination cannot crowd out the later ones, and what
    /// one does not use goes to the next. An eigenspace that fits shows every row operation (its separate RREF
    /// snapshot, the same as the last one, is dropped); one over its share keeps A − λI, the RREF and its reading
    /// of the basis, then as many of these as fit. Any cut adds the step-limit warning. The Jordan steps of an
    /// eigenvalue or a factor share in the same way, and one over its share keeps its first steps.
    let assemble (head: CalculationStep[]) (spaces: CalculationStep[][]) (tail: CalculationStep[]) (warnings: string seq) =
        let mutable cut = false
        let take (k: int) (steps: CalculationStep[]) =
            if steps.Length > k then
                cut <- true
                steps[.. k - 1]
            else steps
        let head = take snapshotLimit head
        let tail = take (snapshotLimit - head.Length) tail
        let mutable left = snapshotLimit - head.Length - tail.Length
        let shown =
            spaces |> Array.mapi (fun i steps ->
                let share = left / (spaces.Length - i)
                let whole = steps |> Array.filter (isRref >> not)
                // A trace that stopped at its own 150 snapshots did not show every row operation.
                let complete = not (steps |> Array.exists isRref) || whole.Length < snapshotLimit
                let kept =
                    if whole.Length <= share && complete then whole
                    else
                        cut <- true
                        let shift = steps |> Array.filter (fun s -> s.Reading = "shift" && s.Kind = StepKind.ReadBasis)
                        let rref = steps |> Array.filter isRref
                        let readings = steps |> Array.filter isReading
                        Array.concat [ shift; rref; readings ] |> fun s -> if s.Length > share then s[.. share - 1] else s
                left <- left - kept.Length
                kept)
        let all = Array.concat [ [| head |]; shown; [| tail |] ]
        let messages = ResizeArray<string>()
        for w in warnings do if not (messages.Contains w) then messages.Add w
        if cut && not (messages.Contains limitWarning) then messages.Add limitWarning
        Array.concat all, messages.ToArray()
