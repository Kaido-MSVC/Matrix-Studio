namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading

/// Exact singular value decomposition A = UΣVᵀ (v0.8.0 stage 5, report section 3.6, decision D5), full as the
/// floating-point svd: U is m × m, Σ is m × n and Vᵀ is n × n. σ² are the eigenvalues of AᵀA (exact eigen, v0.6.0).
/// When all of them are rational, V comes from the orthogonal diagonalization of AᵀA (stage 4: Gram–Schmidt inside
/// each eigenspace, then √m times a rational vector per column), σₖ = √λₖ from the largest, uₖ = Avₖ/σₖ for the r
/// positive σ, and the other m − r columns of U from a rational basis of N(Aᵀ) by Gram–Schmidt. Otherwise only σ²
/// (exact values, or approximations for an unsplit factor) and a warning: never a silent switch to floating point.
/// Every result is checked exactly: UᵀU = I, VᵀV = I and UᵀAV = Σ (so A = UΣVᵀ).
module internal ExactSvd =
    let operations = [| "svd" |]

    /// The most rows, and the most columns, of exact SVD (decision D6: eigenvalues and radicals).
    let order = 32

    /// σ² not all rational (plain text and formulas LaTeX knows).
    let notRational =
        "Some σ² (the eigenvalues of AᵀA) are not rational, so U, Σ and Vᵀ have no exact form here; σ² is shown instead. Floating-point mode gives U, Σ and Vᵀ."

    let private valueDouble (value: Eigen.Eigenvalue) =
        match value with
        | Eigen.RationalValue r -> Radical.toDouble r
        | Eigen.RadicalValue q -> Radical.toDouble q.A + Radical.toDouble q.B * sqrt (Radical.toDouble (Rational.Create(q.D, BigInteger.One)))

    /// A·column for an m × n matrix A, in the column's own √M.
    let private times (a: Rational[,]) (column: AxisCell[]) =
        let m, n = a.GetLength 0, a.GetLength 1
        let d, root = column[0].D, column[0].M
        Array.init m (fun i ->
            let mutable r, s = Rational.Zero, Rational.Zero
            for t in 0 .. n - 1 do
                if not a[i,t].IsZero then
                    if not column[t].R.IsZero then r <- Rational.Add(r, Rational.Multiply(a[i,t], column[t].R))
                    if not column[t].S.IsZero then s <- Rational.Add(s, Rational.Multiply(a[i,t], column[t].S))
            { R = r; S = s; D = d; M = root })

    /// x·(c√m) for a rational vector x: one column of U or V.
    let private scaled (x: Rational[]) (s: Surd) = x |> Array.map (fun v -> { OrthDiag.zero with R = Rational.Multiply(v, s.C); M = s.M })

    let exact (request: CalculationRequest) (token: CancellationToken) =
        let a = Expression.readExact "A" token request.A
        let m, n = a.GetLength 0, a.GetLength 1
        if m > order || n > order then Limits.fail $"Exact SVD supports at most {order} rows and {order} columns."
        let g =
            Array2D.init n n (fun i j ->
                if j = 0 then token.ThrowIfCancellationRequested()
                let mutable sum = Rational.Zero
                for t in 0 .. m - 1 do
                    if not a[t,i].IsZero && not a[t,j].IsZero then sum <- Rational.Add(sum, Rational.Multiply(a[t,i], a[t,j]))
                sum)
        let result = Eigen.decomposeWith Poly.bitLimit Eigen.floatEigenvalues false request.IntegerBasis token g
        OrthDiag.assertion result.Diagonalizable "AᵀA is diagonalizable"
        let spectrum, spaces = result.Spectrum, result.Spaces
        // Eigen's own warnings on AᵀA: P and D belong to eigen; the approximations are in notRational.
        let warnings =
            ResizeArray<string>(result.Warnings |> Array.filter (fun w -> not (w.StartsWith "P and D are not shown") && w <> Eigen.unresolvedValues))
        let outputs = ResizeArray<ResultMatrix>()
        let k = min m n
        let side = max m n
        let fits = side * side <= EigenSteps.cellLimit
        let tail = EigenSteps.textTrace (request.ShowSteps && fits) token
        let detail reading = { StepDetail.Empty with Reading = reading }
        let none : string[,] = Array2D.zeroCreate 0 0
        let record text cells reading = tail.RecordDetail(text, cells, StepKind.SingularValue, 0, 0, null, 0, reading)
        if tail.CanRecord then
            record "AᵀA: its eigenvalues are the σₖ²" (Array2D.map string g) (detail "gram")
            record $"p(λ) = det(λI − AᵀA) = {EigenSteps.polynomialText spectrum.Polynomial}" none
                   { detail "characteristic" with Value = EigenSteps.coefficientsText spectrum.Polynomial }
            let roots, quadratics, unsplit = Eigen.factorLists spectrum
            EigenSteps.factorization tail spectrum.Polynomial roots quadratics unsplit
        let rational = spectrum.Unresolved.Length = 0 && spectrum.Values |> Array.forall (fun (v, _) -> match v with Eigen.RationalValue _ -> true | _ -> false)
        if not rational then
            // σ² only: the k largest eigenvalues of AᵀA (the other n − k are 0 when m < n).
            warnings.Insert(0, notRational)
            let values = [| for v, multiplicity in spectrum.Values do for _ in 1 .. multiplicity -> v |] |> Array.sortByDescending valueDouble
            let zeros = values |> Array.filter (fun v -> match v with Eigen.RationalValue x -> x.IsZero | _ -> false) |> Array.length
            OrthDiag.assertion (zeros >= n - k) "AᵀA has n − rank(A) zero eigenvalues"
            let exactValues = values[.. values.Length - 1 - (n - k)]
            let column (texts: string[]) = Array2D.init texts.Length 1 (fun i _ -> texts[i])
            if exactValues.Length > 0 then outputs.Add(OrthDiag.textOutput "σ²" (column (exactValues |> Array.map Eigen.valueText)) false)
            let roots =
                spectrum.Unresolved
                |> Array.collect (fun u -> Array.zip u.Roots u.Errors |> Array.collect (fun r -> Array.replicate u.Multiplicity r))
                |> Array.sortWith (fun (x, _) (y, _) -> Eigen.compareApproximations x y)
            if roots.Length > 0 then
                let cells, shown = Eigen.approximationTexts request.Precision warnings roots
                let single (texts: string[]) = texts |> Array.map (fun t -> [| t |])
                outputs.Add(ResultMatrix("σ²≈", single cells, single shown, false))
            if spectrum.Unresolved |> Array.exists (fun u -> u.Roots.Length <> u.Factor.Length - 1) then warnings.Add Eigen.missingRoots
            if tail.CanRecord then
                spectrum.Unresolved |> Array.iteri (fun i u -> OrthDiag.unsplitStep tail (i + 1) u)
                if exactValues.Length > 0 then
                    record "σ²: the eigenvalues of AᵀA, from the largest" (column (exactValues |> Array.map Eigen.valueText)) (detail "sigma2")
        else
            let columns = OrthDiag.orthogonalColumns token spaces
            OrthDiag.assertion (columns.Length = n) "V is n × n"
            let lambdas = columns |> Array.map (fun c -> match c.Value with Eigen.RationalValue r -> r | _ -> invalidOp "Internal check failed: a rational σ².")
            OrthDiag.assertion (lambdas |> Array.pairwise |> Array.forall (fun (x, y) -> Rational.Subtract(x, y).Numerator.Sign >= 0)) "σ² from the largest"
            let r = lambdas |> Array.filter (fun l -> l.Numerator.Sign > 0) |> Array.length
            OrthDiag.assertion (lambdas |> Array.forall (fun l -> l.Numerator.Sign >= 0)) "AᵀA is positive semidefinite"
            let rationalV (c: OrthDiag.Column) = c.V |> Array.map (fun x -> x.R)
            let lengths = columns |> Array.map (fun c -> c.Length.R)
            let v = columns |> Array.map (fun c -> (OrthDiag.normalize c).Value)
            let sigma = Array.init r (fun i -> Surd.sqrt lambdas[i])
            // uᵢ = Avᵢ/σᵢ = A(rational vᵢ)/√(‖vᵢ‖²λᵢ).
            let av i =
                let x = rationalV columns[i]
                Array.init m (fun row ->
                    let mutable sum = Rational.Zero
                    for t in 0 .. n - 1 do
                        if not a[row,t].IsZero && not x[t].IsZero then sum <- Rational.Add(sum, Rational.Multiply(a[row,t], x[t]))
                    sum)
            let us = Array.init r (fun i -> scaled (av i) (Surd.inverseSqrt (Rational.Multiply(lengths[i], lambdas[i]))))
            // The rest of U: a rational basis of N(Aᵀ) (orthogonal to C(A) = span u₁ … uᵣ), Gram–Schmidt, normalized.
            let field = Elimination.rationalField
            let transposed = Array2D.init n m (fun i j -> a[j,i])
            let reduced, pivots, _ = Elimination.eliminate field (Trace(field, false, token)) false token true m transposed
            OrthDiag.assertion (pivots.Length = r) "rank(A) is the number of positive σ²"
            let basis = snd (Elimination.solutions field reduced pivots m 0)
            let completion = Orthogonal.gramSchmidt token basis
            OrthDiag.assertion (completion.Kept.Length = m - r) "a basis of N(Aᵀ) is independent"
            let ws = Array.init (m - r) (fun i -> scaled completion.V[i] (Surd.inverseSqrt completion.Lengths[i]))
            let u = Array.append us ws
            let one i j = if i = j then { OrthDiag.zero with R = Rational.One } else OrthDiag.zero
            OrthDiag.assertion (OrthDiag.isProduct token u u one) "UᵀU = I"
            OrthDiag.assertion (OrthDiag.isProduct token v v one) "VᵀV = I"
            let sigmaCell i j = if i = j && i < r then { OrthDiag.zero with R = sigma[i].C; M = sigma[i].M } else OrthDiag.zero
            OrthDiag.assertion (OrthDiag.isProduct token u (v |> Array.map (times a)) sigmaCell) "UᵀAV = Σ"
            let rationalColumns (x: AxisCell[][]) = x |> Array.forall (Array.forall OrthDiag.isRationalCell)
            let uCells = Array2D.init m m (fun i j -> OrthDiag.cellText (u[j][i]))
            let sigmaCells = Array2D.init m n (fun i j -> if i = j && i < r then Surd.format sigma[i] else "0")
            let vtCells = Array2D.init n n (fun i j -> OrthDiag.cellText (v[i][j]))
            outputs.Add(OrthDiag.textOutput "U" uCells (rationalColumns u))
            outputs.Add(OrthDiag.textOutput "Σ" sigmaCells (sigma |> Array.forall Surd.isRational))
            outputs.Add(OrthDiag.textOutput "Vᵀ" vtCells (rationalColumns v))
            if tail.CanRecord then
                spaces |> Array.iteri (fun i (value, _, b) ->
                    match b with
                    | Eigen.RationalBasis basis ->
                        let text = Eigen.valueText value
                        record $"E{i + 1}: a basis of N(AᵀA − λ{i + 1}I), λ{i + 1} = {text}" (Array2D.map string basis)
                               { detail "space" with Space = $"E{i + 1}"; FreeIndex = i + 1; Value = text }
                    | Eigen.RadicalBasis _ -> invalidOp "Internal check failed: a rational eigenspace.")
                OrthDiag.recordColumns tail columns
                let lengthTexts = lengths |> Array.map string
                let list = lengthTexts |> Array.mapi (fun i t -> $"‖v{i + 1}‖² = {t}") |> String.concat ", "
                record $"V: the vₖ/‖vₖ‖; {list}" (Array2D.init n n (fun i j -> OrthDiag.cellText (v[j][i]))) { detail "V" with Terminal = lengthTexts }
                let sigmaTexts = Array.init k (fun i -> if i < r then Surd.format sigma[i] else "0")
                let sigmas = sigmaTexts |> Array.mapi (fun i t -> $"σ{i + 1} = {t}") |> String.concat ", "
                record $"σₖ = √λₖ: {sigmas}" none { detail "sigma" with Terminal = sigmaTexts; Count = r }
                if r > 0 then
                    record (if r = 1 then "uₖ = Avₖ/σₖ, k = 1" else $"uₖ = Avₖ/σₖ, k = 1 to {r}") (Array2D.init m r (fun i j -> OrthDiag.cellText (u[j][i]))) { detail "U" with Count = r }
                if m > r then
                    record $"N(Aᵀ): a basis from the RREF of Aᵀ, for columns {r + 1} to {m} of U" (Array2D.map string basis)
                           { detail "left-null" with FreeIndex = r + 1; Count = m }
                    let wTexts = completion.Lengths |> Array.map string
                    let ws = wTexts |> Array.mapi (fun i t -> $"‖w{r + i + 1}‖² = {t}") |> String.concat ", "
                    record $"U: columns {r + 1} to {m} from N(Aᵀ), Gram–Schmidt, normalized; {ws}" uCells
                           { detail "complete" with FreeIndex = r + 1; Count = m; Terminal = wTexts }
                record "Σ: σₖ on the diagonal; A = UΣVᵀ" sigmaCells (detail "Sigma")
        // Past 16 × 16 no step fits a snapshot (AᵀA, U or V would be cut): none, and the limit warning.
        if request.ShowSteps && not fits then warnings.Add EigenSteps.limitWarning
        let steps, allWarnings =
            if not request.ShowSteps then [||], warnings.ToArray()
            else EigenSteps.assemble tail.Steps [||] [||] (Seq.append warnings tail.Warnings)
        CalculationResult(outputs.ToArray(), steps, "", Nullable(), allWarnings)
