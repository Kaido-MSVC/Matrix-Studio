namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra
open MathNet.Numerics.LinearAlgebra.Double
open MathNet.Numerics.LinearAlgebra.Factorization
open MathNet.Numerics.Providers.LinearAlgebra

module internal Numeric =
    /// From this order on the inverse uses blockedInverse instead of Matrix.Inverse() (measured in v0.4.0 stage 1:
    /// faster from 128 on, with residuals of the same order; below it the result stays bit for bit as in v0.3.0).
    let blockedInverseOrder = 128
    let private leafOrder = 32

    /// Solves the triangular block of order nb at (start, start) of t in place for the rows in r: unit lower
    /// when lower, else upper. The leaf goes through Math.NET's own LU solve (the block packed as the LU factors
    /// with an identity partner and no pivoting), the same substitution Matrix.Inverse() uses.
    let private solveLeaf (t: Matrix<double>) start nb lower (r: Matrix<double>) =
        let packed = Array.zeroCreate<double> (nb * nb)   // column-major, as the provider expects
        for c in 0 .. nb - 1 do
            for i in 0 .. nb - 1 do
                packed[c * nb + i] <-
                    if lower then (if i > c then t[start + i, start + c] elif i = c then 1.0 else 0.0)
                    elif i <= c then t[start + i, start + c]
                    else 0.0
        let provider = LinearAlgebraControl.Provider :> ILinearAlgebraProvider<double>
        provider.LUSolveFactored(r.ColumnCount, packed, nb, Array.init nb id, (r :?> DenseMatrix).Values)

    /// Solves A·X = B for a nonsingular square A of order n and a B with n columns, from Math.NET's LU (PA = LU):
    /// L·U·X = P·B, done as blocked forward and back substitution in x, which holds B and then X. The update of each
    /// block row is a matrix product (Math.NET's parallel, cache-blocked multiply) and only the small diagonal blocks
    /// are solved row by row. Math.NET solves all n columns at once instead, which is slow once the matrix outgrows
    /// the cache (the inverse: 6.5 s against 1.0 s at 1000).
    let blockedSolve (token: CancellationToken) (a: Matrix<double>) (x: DenseMatrix) =
        let n = a.RowCount
        let lu = a.LU()
        let lower, upper = lu.L, lu.U
        x.PermuteRows(lu.P)
        let starts = [| 0 .. leafOrder .. n - 1 |]
        for start in starts do
            let nb = min leafOrder (n - start)
            let r = x.SubMatrix(start, nb, 0, n)
            if start > 0 then r.Subtract(lower.SubMatrix(start, nb, 0, start) * x.SubMatrix(0, start, 0, n), r)
            solveLeaf lower start nb true r
            x.SetSubMatrix(start, 0, r)
            token.ThrowIfCancellationRequested()
        for start in Array.rev starts do
            let nb = min leafOrder (n - start)
            let after = start + nb
            let r = x.SubMatrix(start, nb, 0, n)
            if after < n then r.Subtract(upper.SubMatrix(start, nb, after, n - after) * x.SubMatrix(after, n - after, 0, n), r)
            solveLeaf upper start nb false r
            x.SetSubMatrix(start, 0, r)
            token.ThrowIfCancellationRequested()
        x :> Matrix<double>

    /// Inverse of a nonsingular square matrix: A·X = I.
    let blockedInverse token (a: Matrix<double>) = blockedSolve token a (DenseMatrix.CreateIdentity a.RowCount)

    let maxAbs (a: Matrix<double>) =
        a.Enumerate() |> Seq.fold (fun current value -> max current (abs value)) 0.0

    /// Decision D8 (v1.0): a floating-point decomposition writes an entry of one of its vectors as 0 when it is within
    /// vectorNoise of that vector's largest entry, as orth-diag has done with Q since v0.8.0. Only what is written
    /// changes: residuals and later calculations use the computed values.
    let vectorNoise = 1e-8

    /// m with the rule above for each group of columns that makes one vector: one column, or the real and the
    /// imaginary part of a complex vector.
    let private cleanVectors (m: Matrix<double>) (groups: int list seq) =
        let shown = m.Clone()
        for group in groups do
            let largest = group |> List.fold (fun current c -> max current (m.Column(c).AbsoluteMaximum())) 0.0
            for c in group do
                for r in 0 .. m.RowCount - 1 do
                    if m[r,c] <> 0.0 && abs m[r,c] <= vectorNoise * largest then shown[r,c] <- 0.0
        shown

    /// Each column of m is one vector (U, V, Q, R, a null-space basis).
    let cleanColumns (m: Matrix<double>) = cleanVectors m (seq { for c in 0 .. m.ColumnCount - 1 -> [ c ] })

    /// Each row of m is one vector (Vᵀ).
    let cleanRows (m: Matrix<double>) = (cleanColumns (m.Transpose())).Transpose()

    /// The eigenvectors of Evd: a real eigenvalue has its column; a complex pair a ± bi shares the columns c (real
    /// part) and c + 1 (imaginary part) of the eigenvalue with b > 0.
    let cleanEigenvectors (vectors: Matrix<double>) (values: Complex[]) =
        cleanVectors vectors (seq {
            for c in 0 .. values.Length - 1 do
                let imaginary = values[c].Imaginary
                if imaginary > 0.0 && c + 1 < values.Length then yield [ c; c + 1 ]
                elif imaginary = 0.0 || c = 0 || values[c - 1].Imaginary <= 0.0 then yield [ c ] })

    /// The warning of a floating-point determinant below the range of normal doubles (v1.0).
    let determinantUnderflowWarning =
        "The determinant is smaller than the floating-point range and is shown as 0 or with lost digits. Exact mode gives the exact value."

    /// The warning of an operation with several values (cofactors, Cramer's rule) when one or more of them is below
    /// the range of normal doubles (v1.0): at most one per calculation.
    let valuesUnderflowWarning =
        "Some values in this result are smaller than the floating-point range and are shown as 0 or with lost digits. Exact mode gives the exact values."

    /// det(A) from the LU factors (v1.0): the double, and when the pivots' partial products left the normal range,
    /// det(A) = mantissa · 2^exponent as well (mantissa ±[1, 2)), which holds the value even out of range.
    /// When every partial product of the pivots is a normal double, the double is the LU determinant as before, bit
    /// for bit, and there is no scaled form. Otherwise mantissas and exponents are multiplied apart and scaled back once
    /// at the end, so the double overflows (∞) or underflows (0, subnormal) only when det(A) itself is out of range,
    /// whatever the order and size of the pivots. A pivot of 0 keeps the old product (0: the matrix is singular),
    /// unless an earlier partial product overflowed and ∞ · 0 made it NaN: then 0 (v0.9.0 refused such a matrix).
    let determinantParts (a: Matrix<double>) =
        let lu = a.LU()
        let pivots = lu.U.Diagonal().ToArray()
        if pivots |> Array.exists (fun p -> p = 0.0) then
            let product = lu.Determinant
            (if Double.IsNaN product then 0.0 else product), ValueNone
        elif pivots |> Array.exists (fun p -> not (Double.IsFinite p))
             || (pivots |> Array.scan (*) 1.0 |> Array.forall Double.IsNormal) then
            lu.Determinant, ValueNone
        else
            // The sign of the row permutation: (−1)^(n − number of cycles).
            let permutation = lu.P
            let seen = Array.zeroCreate pivots.Length
            let mutable cycles = 0
            for start in 0 .. pivots.Length - 1 do
                if not seen[start] then
                    cycles <- cycles + 1
                    let mutable i = start
                    while not seen[i] do
                        seen[i] <- true
                        i <- permutation[i]
            let mutable mantissa = if (pivots.Length - cycles) % 2 = 0 then 1.0 else -1.0
            let mutable exponent = 0
            for p in pivots do
                // Scaling by a power of two is exact; each product of mantissas in [1, 2) rounds once, as before.
                let e = Math.ILogB p
                mantissa <- mantissa * Math.ScaleB(p, -e)
                let k = Math.ILogB mantissa
                mantissa <- Math.ScaleB(mantissa, -k)
                exponent <- exponent + e + k
            Math.ScaleB(mantissa, exponent), ValueSome(mantissa, exponent)

    /// Whether the double of determinantParts underflowed: not singular, but 0 or subnormal.
    let underflowed (value: double, scaled: (double * int) voption) =
        scaled.IsSome && Double.IsFinite value && not (Double.IsNormal value)

    /// det(A) and whether it underflowed (v1.0; see determinantParts).
    let determinant (a: Matrix<double>) =
        let parts = determinantParts a
        fst parts, underflowed parts

    /// The warning of floating-point least-squares (v0.8.0, decision D10).
    let normalEquationWarning = "The least-squares solution does not satisfy Aᵀ(b − Ax) = 0 within the requested tolerance."

    /// How far x is from solving the normal equations, per column of b, the largest: ‖Aᵀ(Ax − b)‖ / (σ₁(σ₁‖x‖ + ‖b‖)),
    /// σ₁ the largest singular value of A. A backward-stable least-squares solution keeps this near the rounding error
    /// whether or not Ax = b has a solution; singular values cut off below tolerance · σ₁ add at most about tolerance.
    /// 0 when A, or x and b, are zero.
    let normalResidual (a: Matrix<double>) (x: Matrix<double>) (b: Matrix<double>) (largest: double) =
        let r = a * x - b
        let g = a.TransposeThisAndMultiply r
        seq { for c in 0 .. b.ColumnCount - 1 ->
                  let scale = largest * (largest * x.Column(c).L2Norm() + b.Column(c).L2Norm())
                  if scale = 0.0 then 0.0 else g.Column(c).L2Norm() / scale }
        |> Seq.fold max 0.0

    let vector (a: Matrix<double>) =
        if a.ColumnCount = 1 then a.Column(0)
        elif a.RowCount = 1 then a.Row(0)
        else Limits.fail "Expected a row or column vector."

    let generator (request: CalculationRequest) =
        let rows, cols = request.Rows, request.Columns
        let checkSquare () = Limits.square rows cols
        let generate f = DenseMatrix.Create(rows, cols, Func<int,int,double>(f)) :> Matrix<double>
        Limits.dimensions request.Limits false rows cols
        let rng = if request.Seed.HasValue then Random(request.Seed.Value) else Random.Shared
        let next () =
            let minValue, maxValue = request.Minimum, request.Maximum
            if not (Double.IsFinite minValue && Double.IsFinite maxValue) || minValue > maxValue then
                Limits.fail "Expected a finite minimum no greater than the maximum."
            let t = rng.NextDouble()
            if minValue = maxValue then minValue else (1.0 - t) * minValue + t * maxValue
        match request.Operation with
        | "zeros" -> generate (fun _ _ -> 0.0)
        | "ones" -> generate (fun _ _ -> 1.0)
        | "identity" -> checkSquare (); generate (fun r c -> if r = c then 1.0 else 0.0)
        | "hilbert" -> generate (fun r c -> 1.0 / double (r + c + 1))
        | "diagonal" ->
            let diagonal = Expression.readFloat request.Limits "A" CancellationToken.None request.A |> DenseMatrix.OfArray |> vector
            if diagonal.Count <> min rows cols then Limits.fail "The input vector must match the diagonal length."
            generate (fun r c -> if r = c then diagonal[r] else 0.0)
        | "random" -> generate (fun _ _ -> next ())
        | "symmetric" ->
            checkSquare ()
            let result = generate (fun r c -> if r <= c then next () else 0.0)
            for r in 0 .. rows - 1 do
                for c in 0 .. r - 1 do result[r,c] <- result[c,r]
            result
        | "upper" -> generate (fun r c -> if r <= c then next () else 0.0)
        | "lower" -> generate (fun r c -> if r >= c then next () else 0.0)
        | _ -> Limits.fail "Unknown matrix generator."

    let run (request: CalculationRequest) (token: CancellationToken) =
        let format v =
            if not (Double.IsFinite v) then Limits.fail "Arithmetic produced an out-of-range result."
            Limits.roundTrip v
        let pretty = Limits.display request.Precision
        let field =
            { Zero = 0.0; One = 1.0; Add = (+); Subtract = (-); Multiply = (*); Divide = (/)
              Score = abs; Format = format; Pretty = pretty }
        let trace = Trace(field, request.ShowSteps, token)
        let output name (data: Matrix<double>) = Limits.output name format pretty (data.ToArray())
        let outputArray name = Limits.output name format pretty
        let outputVector name (v: Vector<double>) = outputArray name (Array2D.init v.Count 1 (fun r _ -> v[r]))
        let result status residual outputs =
            if residual |> Option.exists (fun v -> not (Double.IsFinite v) || v > 100.0 * request.Tolerance) then
                trace.Warn("Relative residual exceeds the requested tolerance.")
            let reported =
                match residual with
                | Some v when Double.IsFinite v -> Nullable(v)
                | _ -> Nullable()
            CalculationResult(outputs, trace.Steps, status, reported, trace.Warnings)
        let simple outputs = result "" None outputs
        let matrix value = simple [| output "result" value |]
        let scalar value = simple [| outputArray "result" (array2D [[value]]) |]
        let dimensions rows columns = Limits.dimensions request.Limits false rows columns
        let a = lazy (Expression.readFloat request.Limits "A" token request.A |> DenseMatrix.OfArray :> Matrix<double>)
        let b = lazy (Expression.readFloat request.Limits "B" token request.B |> DenseMatrix.OfArray :> Matrix<double>)
        let square (value: Matrix<double>) = Limits.square value.RowCount value.ColumnCount
        let same (x: Matrix<double>) (y: Matrix<double>) =
            if x.RowCount <> y.RowCount || x.ColumnCount <> y.ColumnCount then Limits.fail "Matrix dimensions must match."
        let normalizeScale (value: Matrix<double>) =
            let scale = maxAbs value
            if scale = 0.0 then value, 1.0
            else value.Map(fun v -> v / scale), scale
        let relative (actual: Matrix<double>) (expected: Matrix<double>) =
            let scale = maxAbs expected
            if scale = 0.0 then actual.FrobeniusNorm()
            else
                let scaled = expected.Map(fun value -> value / scale)
                let error = (actual.Map(fun value -> value / scale) - scaled).FrobeniusNorm()
                error / scaled.FrobeniusNorm()
        let relativeByColumn (actual: Matrix<double>) (expected: Matrix<double>) =
            seq { for c in 0 .. expected.ColumnCount - 1 ->
                      relative (actual.SubMatrix(0, actual.RowCount, c, 1)) (expected.SubMatrix(0, expected.RowCount, c, 1)) }
            |> Seq.max
        let sizeOfSvd (x: Matrix<double>) =
            dimensions x.RowCount x.RowCount
            dimensions x.ColumnCount x.ColumnCount
        let fullQr (x: Matrix<double>) =
            let rows = x.RowCount
            dimensions rows rows
            if rows >= x.ColumnCount then
                let f = x.QR(QRMethod.Full)
                f.Q, f.R
            else
                // Math.NET requires at least as many rows as columns. Factor the
                // leading square block, then apply the same Q to the remaining columns.
                let f = x.SubMatrix(0, rows, 0, rows).QR(QRMethod.Full)
                let transformed = f.Q.TransposeThisAndMultiply(x)
                for r in 0 .. rows - 1 do
                    for c in 0 .. rows - 1 do transformed[r,c] <- f.R[r,c]
                f.Q, transformed
        let threshold (s: Svd<double>) = s.S[0] * request.Tolerance
        let rankOf (s: Svd<double>) = s.S |> Seq.filter (fun x -> x > threshold s) |> Seq.length
        let invert (x: Matrix<double>) showSteps =
            square x
            let norm, scale = normalizeScale x
            let svd = norm.Svd(false)
            if rankOf svd <> x.RowCount then Limits.fail "At the selected tolerance, the matrix is treated as singular, so it cannot be inverted."
            if svd.S[svd.S.Count-1] < svd.S[0] * sqrt request.Tolerance then
                trace.Warn("The matrix is ill-conditioned at the selected tolerance.")
            if showSteps && x.RowCount <= 11 then
                let one = Elimination.identity field x.RowCount
                let reduced, pivots, _ = Elimination.reduce field trace true (request.Tolerance * scale) x.ColumnCount (Elimination.augment (x.ToArray()) one)
                if pivots.Length <> x.RowCount then Limits.fail "At the selected tolerance, elimination found no usable pivot in a column, so the matrix is treated as singular."
                Elimination.slice x.RowCount x.ColumnCount x.ColumnCount reduced |> DenseMatrix.OfArray :> Matrix<double>
            else
                if showSteps then trace.Warn("Inverse steps are available for matrices up to 11 × 11.")
                let inverse = if x.RowCount >= blockedInverseOrder then blockedInverse token norm else norm.Inverse()
                inverse.Map(fun v -> v / scale)
        let sumsForTrace operation (x: Matrix<double>) (y: Matrix<double>) =
            same x y
            if request.ShowSteps then
                trace.Record("A", x.ToArray())
                trace.Record("B", y.ToArray())
            let answer = operation x y
            if request.ShowSteps then trace.Record("Result", (answer : Matrix<double>).ToArray())
            answer
        let multiply (x: Matrix<double>) (y: Matrix<double>) =
            if x.ColumnCount <> y.RowCount then Limits.fail "A columns must equal B rows."
            dimensions x.RowCount y.ColumnCount
            if request.ShowSteps && x.RowCount * y.ColumnCount <= 256 then
                let data = Array2D.zeroCreate x.RowCount y.ColumnCount
                for r in 0 .. x.RowCount-1 do
                    for c in 0 .. y.ColumnCount-1 do
                        data[r,c] <- x.Row(r).DotProduct(y.Column(c))
                        trace.Record($"C[{r+1},{c+1}] ← A row {r+1} · B column {c+1}", data, StepKind.ProductCell, r + 1, 0, c + 1, null, 0)
                DenseMatrix.OfArray data :> Matrix<double>
            else
                if request.ShowSteps then trace.Warn("Multiplication steps are available for up to 256 output cells.")
                x * y
        let solveWithSvd leastSquares (x: Matrix<double>) (y: Matrix<double>) =
            if x.RowCount <> y.RowCount then Limits.fail "A and B must have the same number of rows."
            sizeOfSvd x
            dimensions x.ColumnCount y.ColumnCount
            let xNorm, xScale = normalizeScale x
            let scales = Array.init y.ColumnCount (fun c ->
                let scale = y.Column(c).InfinityNorm()
                if scale = 0.0 then 1.0 else scale)
            let yNorm = DenseMatrix.Create(y.RowCount, y.ColumnCount, Func<int,int,double>(fun r c -> y[r,c] / scales[c]))
            let svd = xNorm.Svd(true)
            token.ThrowIfCancellationRequested()
            let n = x.ColumnCount
            let rank = rankOf svd
            let v = svd.VT.Transpose()
            let transformed = svd.U.TransposeThisAndMultiply yNorm
            let weights = DenseMatrix.Create(n, y.ColumnCount, Func<int,int,double>(fun i j ->
                if i < rank then transformed[i,j] / svd.S[i] else 0.0))
            let normalizedSolution = v * weights
            let error = relativeByColumn (xNorm * normalizedSolution) yNorm
            if not (Double.IsFinite error) then Limits.fail "Numerical solve produced a non-finite residual."
            elif not leastSquares && error > request.Tolerance * 10.0 then result "inconsistent" (Some error) [||]
            else
                let answer = normalizedSolution.MapIndexed(fun _ c value ->
                    if value = 0.0 then 0.0
                    else
                        let yScale = scales[c]
                        let exponent = Math.ILogB(yScale) - Math.ILogB(xScale)
                        let ratio = Math.ScaleB(yScale, -Math.ILogB(yScale)) / Math.ScaleB(xScale, -Math.ILogB(xScale))
                        let valueExponent = Math.ILogB(abs value)
                        Math.ScaleB(Math.ScaleB(value, -valueExponent) * ratio, valueExponent + exponent))
                let outputs =
                    if rank = n || leastSquares then [| output "solution" answer |]
                    else [| output "solution" answer; output "null-space" (cleanColumns (v.SubMatrix(0,n,rank,n-rank))) |]
                let status = if leastSquares then "least-squares" elif rank = n then "unique" else "infinite"
                if leastSquares then
                    // Decision D10: an inconsistent system leaves a residual by definition, so the warning follows
                    // the normal equations Aᵀ(b − Ax) = 0 instead; the relative residual is still reported.
                    let normal = normalResidual xNorm normalizedSolution yNorm (svd.S[0])
                    if not (Double.IsFinite normal) || normal > 100.0 * request.Tolerance then trace.Warn normalEquationWarning
                    CalculationResult(outputs, trace.Steps, status, Nullable(error), trace.Warnings)
                else result status (Some error) outputs

        match request.Operation with
        | "zeros" | "ones" | "identity" | "diagonal" | "random" | "symmetric" | "upper" | "lower" | "hilbert" ->
            generator request |> matrix
        | "add" -> sumsForTrace (+) a.Value b.Value |> matrix
        | "subtract" -> sumsForTrace (-) a.Value b.Value |> matrix
        | "multiply" -> multiply a.Value b.Value |> matrix
        | "hadamard" -> same a.Value b.Value; a.Value.PointwiseMultiply(b.Value) |> matrix
        | "kronecker" ->
            let x, y = a.Value, b.Value
            dimensions (x.RowCount * y.RowCount) (x.ColumnCount * y.ColumnCount)
            x.KroneckerProduct(y) |> matrix
        | "scale" -> a.Value.Multiply(Expression.scalarFloat request.Scalar) |> matrix
        | "divide" ->
            let factor = Expression.scalarFloat request.Scalar
            if factor = 0.0 then Limits.fail "Cannot divide by zero."
            a.Value.Map(fun x -> x / factor) |> matrix
        | "transpose" -> a.Value.Transpose() |> matrix
        | "inverse" ->
            let x = a.Value
            let inv = invert x request.ShowSteps
            let identity = DenseMatrix.CreateIdentity(x.RowCount)
            result "" (Some (relative (x * inv) identity)) [| output "result" inv |]
        | "power" ->
            let x = a.Value
            square x
            let rec power (factor: Matrix<double>) exp (acc: Matrix<double>) =
                token.ThrowIfCancellationRequested()
                if exp = 0L then acc
                else
                    let next = if exp % 2L = 1L then acc * factor else acc
                    if exp = 1L then next else power (factor * factor) (exp / 2L) next
            let start = if request.Exponent < 0 then invert x false else x
            power start (abs (int64 request.Exponent)) (DenseMatrix.CreateIdentity(x.RowCount)) |> matrix
        | "trace" -> square a.Value; a.Value.Trace() |> scalar
        | "determinant" ->
            square a.Value
            let value, underflow = determinant a.Value
            if underflow then trace.Warn determinantUnderflowWarning
            scalar value
        | "rank" -> let x, _ = normalizeScale a.Value in x.Svd(false) |> rankOf |> double |> scalar
        | "condition" ->
            let x, _ = normalizeScale a.Value
            let s = x.Svd(false)
            if rankOf s < s.S.Count then
                trace.Warn("The matrix is numerically rank deficient. Its condition number is unbounded at this tolerance.")
                simple [| ResultMatrix("result", [|[|"∞"|]|], [|[|"∞"|]|], false) |]
            else s.ConditionNumber |> scalar
        | "norm" | "norm-frobenius" -> a.Value.FrobeniusNorm() |> scalar
        | "norm-1" -> a.Value.L1Norm() |> scalar
        | "norm-2" -> a.Value.L2Norm() |> scalar
        | "norm-inf" -> a.Value.InfinityNorm() |> scalar
        | "pinv" ->
            let x, scale = normalizeScale a.Value
            sizeOfSvd x
            let s = x.Svd(true)
            let cutoff = threshold s
            let diagonal = DenseMatrix.Create(x.ColumnCount, x.RowCount, Func<int,int,double>(fun i j ->
                if i = j && s.S[i] > cutoff then 1.0 / s.S[i] else 0.0))
            let inv = s.VT.TransposeThisAndMultiply(diagonal) * s.U.Transpose()
            result "" (Some (relative (x * inv * x) x)) [| output "result" (inv.Map(fun v -> v / scale)) |]
        | "ref" | "gaussian" | "rref" | "gauss-jordan" ->
            let x = a.Value
            let reduced = request.Operation = "rref" || request.Operation = "gauss-jordan"
            let cutoff = request.Tolerance * maxAbs x
            let answer, _, _ = Elimination.reduce field trace reduced cutoff x.ColumnCount (x.ToArray())
            simple [| outputArray "result" (Elimination.shown field cutoff answer) |]
        | "solve" when request.ShowSteps && a.Value.RowCount * (a.Value.ColumnCount + b.Value.ColumnCount) <= 256 ->
            let x, y = a.Value, b.Value
            let xs = maxAbs x
            let cols = x.ColumnCount
            let reduced, pivots, _ = Elimination.reduce field trace true (request.Tolerance * xs) cols (Elimination.augment (x.ToArray()) (y.ToArray()))
            let particular, basis = Elimination.solutions field reduced pivots cols y.ColumnCount
            let error = relativeByColumn (x * DenseMatrix.OfArray particular) y
            if not (Double.IsFinite error) then Limits.fail "Numerical elimination produced a non-finite residual."
            elif error > 10.0 * request.Tolerance then result "inconsistent" (Some error) [||]
            elif pivots.Length = cols then result "unique" (Some error) [| outputArray "solution" particular |]
            else result "infinite" (Some error) [| outputArray "solution" particular; outputArray "null-space" basis |]
        | "solve" ->
            if request.ShowSteps then trace.Warn("Solve steps are available for up to 256 augmented cells.")
            solveWithSvd false a.Value b.Value
        | "least-squares" -> solveWithSvd true a.Value b.Value
        | "lu" ->
            let x = a.Value
            square x
            let f = x.LU()
            let p = Matrix<double>.Build.DenseIdentity(x.RowCount)
            p.PermuteRows(f.P)
            result "" (Some (relative (f.L * f.U) (p * x))) [| output "P" p; output "L" f.L; output "U" f.U |]
        | "qr" ->
            let x = a.Value
            let q, r = fullQr x
            result "" (Some (relative (q * r) x)) [| output "Q" (cleanColumns q); output "R" (cleanColumns r) |]
        | "cholesky" ->
            let x = a.Value
            square x
            if relative x (x.Transpose()) > request.Tolerance then Limits.fail "Cholesky requires a symmetric positive-definite matrix."
            let f = x.Cholesky().Factor
            result "" (Some (relative (f * f.Transpose()) x)) [| output "L" f |]
        | "svd" ->
            let x = a.Value
            sizeOfSvd x
            let f = x.Svd(true)
            result "" (Some (relative (f.U * f.W * f.VT) x)) [| output "U" (cleanColumns f.U); output "Σ" f.W; output "Vᵀ" (cleanRows f.VT) |]
        | "eigen" ->
            let x = a.Value
            square x
            let f = x.Evd()
            let n = x.RowCount
            let vectors = f.EigenVectors
            let error = relative (x * vectors) (vectors * f.D)
            let vectors = cleanEigenvectors vectors (f.EigenValues.ToArray())
            let complex formatter (value: Complex) =
                if value.Imaginary = 0.0 then formatter value.Real
                else
                    let sign = if value.Imaginary >= 0.0 then "+" else ""
                    $"{formatter value.Real}{sign}{formatter value.Imaginary}i"
            let values formatter = Array.init n (fun r -> [|complex formatter f.EigenValues[r]|])
            let data formatter = Array.init n (fun r -> Array.init n (fun c ->
                let imaginary = f.EigenValues[c].Imaginary
                if imaginary > 0.0 then complex formatter (Complex(vectors[r,c], vectors[r,c+1]))
                elif imaginary < 0.0 then complex formatter (Complex(vectors[r,c-1], -vectors[r,c]))
                else formatter vectors[r,c]))
            result "" (Some error) [| ResultMatrix("λ", values format, values pretty, false); ResultMatrix("V", data format, data pretty, false) |]
        | "orthogonalize" ->
            let x = a.Value
            let q, _ = fullQr x
            matrix (cleanColumns (q.SubMatrix(0, q.RowCount, 0, min x.RowCount x.ColumnCount)))
        | operation ->
            let x = vector a.Value
            let y = lazy (vector b.Value)
            let vectorResult v = simple [| outputVector "result" v |]
            let unit (v: Vector<double>) =
                let maximum = v.Enumerate() |> Seq.fold (fun acc value -> max acc (abs value)) 0.0
                if maximum = 0.0 then Limits.fail "A nonzero vector is required."
                v.Map(fun value -> value / maximum).Normalize(2.0)
            let sameLength () =
                if x.Count <> y.Value.Count then Limits.fail "Vector lengths must match."
            match operation with
            | "vector-add" -> sameLength (); vectorResult (x + y.Value)
            | "vector-subtract" -> sameLength (); vectorResult (x - y.Value)
            | "vector-scale" -> vectorResult (x * Expression.scalarFloat request.Scalar)
            | "dot" -> sameLength (); x.DotProduct(y.Value) |> scalar
            | "outer" ->
                dimensions x.Count y.Value.Count
                x.OuterProduct(y.Value) |> matrix
            | "cross" ->
                let z = y.Value
                if x.Count <> 3 || z.Count <> 3 then Limits.fail "Cross product requires two three-dimensional vectors."
                let values = [| x[1]*z[2]-x[2]*z[1]; x[2]*z[0]-x[0]*z[2]; x[0]*z[1]-x[1]*z[0] |]
                DenseVector.OfArray values |> vectorResult
            | "length" -> x.L2Norm() |> scalar
            | "normalize" -> unit x |> vectorResult
            | "angle" -> sameLength (); (unit x).DotProduct(unit y.Value) |> (fun cosine -> acos (Math.Clamp(cosine,-1.0,1.0))) |> scalar
            | "project" ->
                sameLength ()
                let direction = unit y.Value
                vectorResult (direction * x.DotProduct(direction))
            | _ -> Limits.fail "Unknown operation."
