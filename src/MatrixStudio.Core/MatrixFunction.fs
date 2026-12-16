namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra
open MathNet.Numerics.LinearAlgebra.Double

/// Functions of a square matrix (v0.7.0 stage 5, report 2.5): A^k for a symbolic k (power-formula, exact only) and e^A
/// (matrix-exp). Exact mode writes A = Σ(λG + N) over the distinct eigenvalues λ: G is the projection onto the
/// generalized eigenspace of λ along the others and N = (A − λI)G its nilpotent part, so that
/// A^k = Σ_λ Σ_{j<s} C(k,j) λ^(k−j) N^j and e^A = Σ_λ e^λ Σ_{j<s} N^j/j! with N^0 = G and s the largest Jordan block of λ.
module internal MatrixFunction =
    let operations = [| "power-formula"; "matrix-exp" |]

    let private rational (n: int) (d: int) = Rational.Create(BigInteger n, BigInteger d)

    // ---- Rational matrices over one common denominator: products without a GCD for every entry. ----

    /// Cells / Over with Over > 0 and no common factor of all cells and Over.
    type Scaled = { Cells: BigInteger[,]; Over: BigInteger }

    let private map2 f (x: 'T[,]) (y: 'U[,]) = Array2D.mapi (fun i j v -> f v y[i,j]) x

    let private reduced (cells: BigInteger[,]) (over: BigInteger) =
        let mutable g = over
        for v in Seq.cast<BigInteger> cells do
            if not g.IsOne then g <- BigInteger.GreatestCommonDivisor(g, v)
        if g.IsOne then { Cells = cells; Over = over }
        else
            let divisor = g
            { Cells = Array2D.map (fun v -> v / divisor) cells; Over = over / divisor }

    let private ofRational x =
        let cells, over = Poly.toInteger x
        { Cells = cells; Over = over }

    /// The entries in lowest terms, each within 16,384 bits (Rational.Create checks).
    let private toRational (m: Scaled) = Array2D.map (fun v -> Rational.Create(v, m.Over)) m.Cells

    let private isZero (m: Scaled) = Seq.cast<BigInteger> m.Cells |> Seq.forall _.IsZero

    let private multiply (token: CancellationToken) (a: Scaled) (b: Scaled) =
        token.ThrowIfCancellationRequested()
        let x, y = a.Cells, b.Cells
        let rows = x.GetLength 0
        let row i =
            Array.init (y.GetLength 1) (fun j ->
                let mutable sum = BigInteger.Zero
                for t in 0 .. y.GetLength 0 - 1 do
                    if not x[i,t].IsZero then sum <- sum + x[i,t] * y[t,j]
                sum)
        let product = if rows >= 8 then Eigen.parallelInit rows row else Array.init rows row
        reduced (Array2D.init rows (y.GetLength 1) (fun i j -> product[i][j])) (a.Over * b.Over)

    /// p·a + q·b.
    let private combine (p: Rational) (a: Scaled) (q: Rational) (b: Scaled) =
        let left, right = p.Numerator * q.Denominator * b.Over, q.Numerator * p.Denominator * a.Over
        reduced (map2 (fun u v -> left * u + right * v) a.Cells b.Cells) (p.Denominator * q.Denominator * a.Over * b.Over)

    let private scale (p: Rational) (a: Scaled) = reduced (Array2D.map (fun v -> p.Numerator * v) a.Cells) (p.Denominator * a.Over)

    let private identity n = { Cells = Array2D.init n n (fun i j -> if i = j then BigInteger.One else BigInteger.Zero); Over = BigInteger.One }

    let private same (a: Scaled) (b: Scaled) = isZero (combine Rational.One a (rational -1 1) b)

    /// Whether m^size = 0, by squaring.
    let private vanishes token size (m: Scaled) =
        let rec go power m = if isZero m then true elif power >= size then false else go (2 * power) (multiply token m m)
        go 1 m

    // ---- The spectral projections. ----

    /// The projection onto the null space of m = f(A)^s along its range: V(WᵀV)⁻¹Wᵀ with V and W bases of the null
    /// spaces of m and mᵀ. (WᵀV)⁻¹Wᵀ is read off the RREF of [WᵀV | Wᵀ].
    let private projection (token: CancellationToken) (m: BigInteger[,]) =
        let n = m.GetLength 0
        let kernel m =
            let reduced, pivots = Eigen.eliminateInteger token true m
            snd (Elimination.solutions Elimination.rationalField reduced pivots n 0) |> Spaces.integerColumns |> Array2D.map _.Numerator
        if Seq.cast<BigInteger> m |> Seq.forall _.IsZero then identity n
        else
            let transpose (x: BigInteger[,]) = Array2D.init (x.GetLength 1) (x.GetLength 0) (fun i j -> x[j,i])
            let plain cells = { Cells = cells; Over = BigInteger.One }
            let v, w = kernel m, transpose (kernel (transpose m))
            let size = v.GetLength 1
            Eigen.assertion (w.GetLength 0 = size) "nullity f(A)^s = nullity of its transpose"
            let product = (multiply token (plain w) (plain v)).Cells
            let augmented = Array2D.init size (size + n) (fun i j -> Rational.Create((if j < size then product[i,j] else w[i,j - size]), BigInteger.One))
            let solved, pivots, _ =
                Elimination.eliminate Elimination.rationalField (Trace(Elimination.rationalField, false, token)) false token true size augmented
            Eigen.assertion (pivots = Array.init size id) "W^T V is nonsingular"
            multiply token (plain v) (ofRational (Array2D.init size n (fun i j -> solved[i, j + size])))

    /// The eigenvalues of one irreducible factor f of p(λ): λ numbered Number and, for a quadratic f, its conjugate
    /// Other. With B the projection of f, all in ℚ: Nilpotent is N + N̄ and Semisimple (null for a rational λ) is
    /// S = (λ − a)G + (λ̄ − a)Ḡ for λ = a + b√d, so S² = b²d·B and G = B/2 + S/(2bd)·√d.
    type Group =
        { Number: int; Other: int; Value: Eigen.Eigenvalue; Algebraic: int; Size: int
          Projection: Scaled; Nilpotent: Scaled; Semisimple: Scaled }

    /// Σ(λG + N) of every irreducible factor of p(λ), in the order of the eigenvalues. For a quadratic factor nothing is
    /// computed in ℚ(√d): T = (A − aI)B = S + N with S² = δB, δ = b²d, so E = T² − δB is nilpotent and
    /// S = T(1 + E/δ)^(−1/2) is a finite binomial series. Checked: S² = δB, N^s = 0, ΣG = I and Σ(λG + N) = A.
    let groups (token: CancellationToken) (spectrum: Eigen.Spectrum) (x: Rational[,]) =
        let n = x.GetLength 0
        let la, l = Poly.toInteger x
        let a = { Cells = la; Over = l }
        let first = [| for i in 0 .. spectrum.Values.Length - 1 do if (Eigen.conjugateOf spectrum i).IsNone then i |]
        let found =
            Eigen.parallelInit first.Length (fun k ->
                let i = first[k]
                let value, algebraic = spectrum.Values[i]
                match value with
                | Eigen.RationalValue r ->
                    let ranks, power, _ = Eigen.factorRanks token la l [| Rational.One; Rational.Subtract(Rational.Zero, r) |] algebraic
                    let g = projection token power
                    let nilpotent = combine Rational.One (multiply token a g) (Rational.Subtract(Rational.Zero, r)) g
                    Eigen.assertion (vanishes token ranks.Length nilpotent) "N^s = 0"
                    { Number = i + 1; Other = 0; Value = value; Algebraic = algebraic; Size = ranks.Length
                      Projection = g; Nilpotent = nilpotent; Semisimple = Unchecked.defaultof<Scaled> }
                | Eigen.RadicalValue q ->
                    let ranks, power, _ = Eigen.factorRanks token la l (Eigen.quadraticOf q) algebraic
                    let size = ranks.Length
                    let b = projection token power
                    let delta = Rational.Multiply(Rational.Multiply(q.B, q.B), Rational.Create(q.D, BigInteger.One))
                    let minusDelta = Rational.Subtract(Rational.Zero, delta)
                    let t = combine Rational.One (multiply token a b) (Rational.Subtract(Rational.Zero, q.A)) b
                    let e = combine (Rational.Divide(Rational.One, delta)) (multiply token t t) (rational -1 1) b
                    // C(−1/2, j) = C(−1/2, j−1)·(1 − 2j)/(2j), then Horner from the highest power of E/δ.
                    let binomials = Array.scan (fun c j -> Rational.Multiply(c, rational (1 - 2 * j) (2 * j))) Rational.One [| 1 .. size - 1 |]
                    let mutable series = scale binomials[size - 1] b
                    for j in size - 2 .. -1 .. 0 do series <- combine Rational.One (multiply token series e) binomials[j] b
                    let semisimple = multiply token t series
                    let nilpotent = combine Rational.One t (rational -1 1) semisimple
                    Eigen.assertion (isZero (combine Rational.One (multiply token semisimple semisimple) minusDelta b)) "G^2 = G"
                    Eigen.assertion (vanishes token size nilpotent) "N^s = 0"
                    let other = seq { 0 .. spectrum.Values.Length - 1 } |> Seq.find (fun j -> Eigen.conjugateOf spectrum j = Some i)
                    { Number = i + 1; Other = other + 1; Value = value; Algebraic = algebraic; Size = size
                      Projection = b; Nilpotent = nilpotent; Semisimple = semisimple })
        // λG + N and its conjugate add up to aB + S + N.
        let add = fun u v -> combine Rational.One u Rational.One v
        let whole (g: Group) =
            match g.Value with
            | Eigen.RationalValue r -> combine r g.Projection Rational.One g.Nilpotent
            | Eigen.RadicalValue q -> add (combine q.A g.Projection Rational.One g.Semisimple) g.Nilpotent
        Eigen.assertion (same (found |> Array.map _.Projection |> Array.reduce add) (identity n)) "the projections add up to I"
        Eigen.assertion (same (found |> Array.map whole |> Array.reduce add) a) "A is the sum of the spectral terms"
        found

    /// M·G as a matrix over the field of λ, for an M that commutes with A: M·B/2 ± M·S/(2bd)·√d.
    let private inField token (g: Group) conjugate (m: Scaled) =
        match g.Value with
        | Eigen.RationalValue _ -> Eigen.RationalBasis (toRational m)
        | Eigen.RadicalValue q ->
            let factor = Rational.Divide(rational 1 2, Rational.Multiply(q.B, Rational.Create(q.D, BigInteger.One)))
            let p = toRational (scale (rational 1 2) m)
            let r = toRational (scale factor (multiply token m g.Semisimple))
            let g = map2 (Radical.create q.D) p r
            Eigen.RadicalBasis (if conjugate then Array2D.map Radical.conjugate g else g)

    /// G and N of the eigenvalue numbered Number (or Other, with conjugate); N is null when the size is 1.
    let spectralParts token (g: Group) conjugate =
        inField token g conjugate g.Projection,
        (if g.Size = 1 then Unchecked.defaultof<Eigen.Basis> else inField token g conjugate g.Nilpotent)

    /// X and Y of a complex pair a ± bi√|d| (b > 0), rational: e^λ(G + N + …) and its conjugate add up to
    /// e^a(cos(b√|d|)·X − √|d|·sin(b√|d|)·Y) with X = M and Y = M·S/(bd), M = Σ_{j<s}(N + N̄)^j/j!.
    let private realPair token (g: Group) (q: Quadratic) =
        let mutable m = g.Projection
        for j in g.Size - 1 .. -1 .. 1 do m <- combine Rational.One g.Projection (rational 1 j) (multiply token g.Nilpotent m)
        let factor = Rational.Divide(Rational.One, Rational.Multiply(q.B, Rational.Create(q.D, BigInteger.One)))
        toRational m, toRational (scale factor (multiply token m g.Semisimple))

    // ---- The two exact operations. ----

    let private readSquare (request: CalculationRequest) token what =
        let x = Expression.readExact "A" token request.A
        Limits.square (x.GetLength 0) (x.GetLength 1)
        if x.GetLength 0 > Eigen.eigenOrder then Limits.fail $"{what} supports at most {Eigen.eigenOrder} × {Eigen.eigenOrder} matrices."
        x

    let private head (token: CancellationToken) x (spectrum: Eigen.Spectrum) =
        let head, factors = EigenSteps.textTrace true token, EigenSteps.textTrace true token
        EigenSteps.characteristic head x spectrum.Polynomial
        let roots, quadratics, unsplit = Eigen.factorLists spectrum
        EigenSteps.factorization factors spectrum.Polynomial roots quadratics unsplit
        Array.append head.Steps factors.Steps, Array.append head.Warnings factors.Warnings

    /// The formula (text, its terms as Factors), λ, then G and N of every eigenvalue and, for e^A, X and Y of every
    /// complex pair.
    let private spectralResult (request: CalculationRequest) (token: CancellationToken) name x (spectrum: Eigen.Spectrum) warnings =
        let n = Array2D.length1 x
        let found = groups token spectrum x
        let small = n * n <= EigenSteps.cellLimit
        let text value = Eigen.valueText value
        let parts =
            spectrum.Values |> Array.mapi (fun i (value, _) ->
                let g = found |> Array.find (fun g -> g.Number = i + 1 || g.Other = i + 1)
                let conjugate = g.Other = i + 1
                let projection, nilpotent = spectralParts token g conjugate
                g, conjugate, text value, Eigen.cellTexts projection, (if g.Size = 1 then null else Eigen.cellTexts nilpotent))
        /// The complex pairs of e^A, each with its term and X and Y.
        let pairs =
            [| if name = "e^A" then
                   for g in found do
                       match g.Value with
                       | Eigen.RadicalValue q when q.D.Sign < 0 ->
                           let d = BigInteger.Negate q.D
                           let part b = if d.IsOne then string b else Radical.format (Radical.create d Rational.Zero b)
                           let root = if d.IsOne then "1" else part Rational.One
                           let xPart, yPart = realPair token g q
                           g, $"{g.Number} {q.A} {part q.B} {root}", Array2D.map string xPart, Array2D.map string yPart
                       | _ -> () |]
        let terms =
            [| for i, (g, _, value, _, _) in Array.indexed parts do
                   match pairs |> Array.tryFind (fun (p, _, _, _) -> p.Number = g.Number) with
                   | Some (_, term, _, _) -> if g.Number = i + 1 then term
                   | None -> $"{i + 1} {value} {g.Size}" |]
        let outputs = ResizeArray<ResultMatrix>()
        let formula = [| [| ExactFormat.MatrixFunction(name, terms, false) |] |]
        outputs.Add(ResultMatrix(name, formula, formula, false, terms))
        let values = parts |> Array.map (fun (_, _, value, _, _) -> [| value |])
        outputs.Add(ResultMatrix("λ", values, values, false))
        let add name (cells: string[,]) reusable conjugateOf =
            let cells = Limits.jagged cells
            outputs.Add(ResultMatrix(name, cells, cells, reusable, null, conjugateOf))
        for i, (g, conjugate, _, projection, nilpotent) in Array.indexed parts do
            let reusable = g.Other = 0
            let complex = match g.Value with Eigen.RadicalValue q -> q.D.Sign < 0 | _ -> false
            let first letter = if conjugate && complex then $"{letter}{g.Number}" else null
            add $"G{i + 1}" projection reusable (first "G")
            if not (isNull nilpotent) then add $"N{i + 1}" nilpotent reusable (first "N")
        for g, _, xPart, yPart in pairs do
            add $"X{g.Number}" xPart true null
            add $"Y{g.Number}" yPart true null
        let steps, allWarnings =
            if not request.ShowSteps then [||], warnings
            else
                let before, headWarnings = head token x spectrum
                let shown (m: string[,]) = if small then m else null
                let traces =
                    parts |> Array.mapi (fun i (g, conjugate, value, projection, nilpotent) ->
                        let trace = EigenSteps.textTrace true token
                        EigenSteps.spectralValue trace
                            { Number = i + 1; Value = value; Multiplicity = g.Algebraic; Size = g.Size
                              Conjugate = (if conjugate then Some g.Number else None); Projection = shown projection; Nilpotent = shown nilpotent }
                        if conjugate then
                            match pairs |> Array.tryFind (fun (p, _, _, _) -> p.Number = g.Number) with
                            | Some (_, term, xPart, yPart) -> EigenSteps.spectralPair trace g.Number g.Other g.Size term (shown xPart) (shown yPart)
                            | None -> ()
                        trace)
                let tail = EigenSteps.textTrace true token
                EigenSteps.spectralFormula tail name terms
                EigenSteps.assemble before (traces |> Array.map _.Steps) tail.Steps
                                    (Seq.concat [ warnings; headWarnings; traces |> Array.collect _.Warnings; tail.Warnings ])
        CalculationResult(outputs.ToArray(), steps, "", Nullable(), allWarnings)

    /// Exact power-formula up to 32 × 32. The terms of λ = 0 stay in the formula: with 0^0 = 1 it gives A^k for every
    /// k for which no exponent k − j is negative, so from its largest block minus 1 on (for other λ always).
    let private powerFormula (request: CalculationRequest) (token: CancellationToken) =
        let x = readSquare request token "The formula of a matrix power"
        let spectrum = Eigen.spectrum token x
        if spectrum.Unresolved.Length > 0 then
            Limits.fail "A formula for the matrix power needs eigenvalues with an exact form, but some are roots of a factor of degree 3 or more. Use power with a fixed exponent."
        let result = spectralResult request token "A^k" x spectrum [||]
        match result.Outputs[0].Factors |> Array.map _.Split(' ') |> Array.tryFind (fun term -> term[1] = "0") with
        | None -> result
        | Some term ->
            let size = int term[2]
            let note = if size = 1 then "The formula uses 0^0 = 1." else $"The formula holds for k ≥ {size - 1}, with 0^0 = 1."
            CalculationResult(result.Outputs, result.Steps, result.Status, Nullable(), Array.append [| note |] result.Warnings)

    /// Exact matrix-exp up to 32 × 32: the rational matrix Σ A^j/j! for a nilpotent A, else a formula in e^λ.
    let private exactExponential (request: CalculationRequest) (token: CancellationToken) =
        let x = readSquare request token "The exact matrix exponential"
        let n = x.GetLength 0
        let spectrum = Eigen.spectrum token x
        if spectrum.Unresolved.Length > 0 then
            Limits.fail "The exact matrix exponential needs eigenvalues with an exact form, but some are roots of a factor of degree 3 or more. Use floating-point mode."
        if spectrum.Polynomial |> Array.skip 1 |> Array.forall _.IsZero then
            let a = ofRational x
            let powers = ResizeArray<Scaled>()   // A, A², … that are not 0
            let mutable power = a
            let mutable sum = identity n
            let mutable factorial = BigInteger.One
            while not (isZero power) do
                powers.Add power
                Eigen.assertion (powers.Count < n) "A^n = 0"
                factorial <- factorial * BigInteger powers.Count
                sum <- combine Rational.One sum (Rational.Create(BigInteger.One, factorial)) power
                power <- multiply token power a
            let cells = toRational sum |> Array2D.map string |> Limits.jagged
            let steps, warnings =
                if not request.ShowSteps then [||], [||]
                else
                    let before, headWarnings = head token x spectrum
                    let trace = EigenSteps.textTrace true token
                    let shown = if n * n > EigenSteps.cellLimit then null else [| for p in Seq.skip (min 1 powers.Count) powers -> Array2D.map string (toRational p) |]
                    EigenSteps.nilpotentSeries trace (powers.Count + 1) shown
                    EigenSteps.assemble before [||] trace.Steps (Seq.append headWarnings trace.Warnings)
            // The name of the formula too, but without Factors: a matrix, to export and use again (IsFormulaOutput).
            CalculationResult([| ResultMatrix("e^A", cells, cells, true) |], steps, "", Nullable(), warnings)
        else spectralResult request token "e^A" x spectrum [||]

    // ---- Floating point. ----

    /// The coefficients b₀ … b₁₃ of the [13/13] Padé approximant of e^x, and the largest 1-norm it is used for (Higham,
    /// The scaling and squaring method for the matrix exponential revisited, 2005).
    let private pade =
        [| 64764752532480000.0; 32382376266240000.0; 7771770303897600.0; 1187353796428800.0; 129060195264000.0; 10559470521600.0
           670442572800.0; 33522128640.0; 1323241920.0; 40840800.0; 960960.0; 16380.0; 182.0; 1.0 |]
    let private padeNorm = 5.371920351148152

    let private outOfRange () = Limits.fail "Arithmetic produced an out-of-range result."

    /// e^A = (e^(A/2^s))^(2^s), with e^(A/2^s) ≈ (V − U)⁻¹(V + U) from the powers 2, 4 and 6 of A/2^s. Cancellable
    /// between the products (and inside the solve).
    let exponential (token: CancellationToken) (a: Matrix<double>) =
        let n = a.RowCount
        let norm = a.L1Norm()
        if not (Double.IsFinite norm) then outOfRange ()
        let squarings = if norm <= padeNorm then 0 else int (Math.Ceiling(Math.Log2(norm / padeNorm)))
        let a = if squarings = 0 then a else a.Map(fun v -> Math.ScaleB(v, -squarings))
        let times (x: Matrix<double>) (y: Matrix<double>) =
            token.ThrowIfCancellationRequested()
            x * y
        let a2 = times a a
        let a4 = times a2 a2
        let a6 = times a4 a2
        /// c₆A⁶ + c₄A⁴ + c₂A² + c₀I.
        let sum c6 c4 c2 c0 =
            let m = a6 * (c6: double)
            m.Add(a4 * (c4: double), m)
            m.Add(a2 * (c2: double), m)
            for i in 0 .. n - 1 do m[i,i] <- m[i,i] + c0
            m
        let b = pade
        let u = times a (times a6 (sum b[13] b[11] b[9] 0.0) + sum b[7] b[5] b[3] b[1])
        let v = times a6 (sum b[12] b[10] b[8] 0.0) + sum b[6] b[4] b[2] b[0]
        token.ThrowIfCancellationRequested()
        let mutable result = Numeric.blockedSolve token (v - u) (DenseMatrix.OfMatrix(v + u))
        for _ in 1 .. squarings do
            result <- times result result
            if not (Double.IsFinite(Numeric.maxAbs result)) then outOfRange ()
        result

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Operation, request.Mode with
        | "power-formula", ArithmeticMode.Exact -> powerFormula request token
        | "matrix-exp", ArithmeticMode.Exact -> exactExponential request token
        | "matrix-exp", ArithmeticMode.Float ->
            let x = Expression.readFloat request.Limits "A" token request.A
            Limits.square (x.GetLength 0) (x.GetLength 1)
            let result = exponential token (DenseMatrix.OfArray x)
            let format v =
                if not (Double.IsFinite v) then outOfRange ()
                Limits.roundTrip v
            let output = Limits.output "e^A" format (Limits.display request.Precision) (result.ToArray())
            CalculationResult([| output |], [||], "", Nullable(), [||])
        | _ -> Limits.fail "Unknown operation."
