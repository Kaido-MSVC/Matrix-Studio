namespace MatrixStudio.Core

open System
open System.Numerics
open System.Threading
open MathNet.Numerics.LinearAlgebra.Double

/// The characteristic polynomial and exact eigenvalues (v0.6.0, report sections 2.2–2.4). Stage 1: char-poly in
/// both modes. Floating-point eigen stays in Numeric.run.
module internal Eigen =
    let operations = [| "char-poly" |]

    /// The largest char-poly order in both modes (decision D4).
    let charPolyOrder = 64

    /// Above this order the exact Cayley–Hamilton check p(A) = 0 is skipped at run time (risk R4: 2.7–12 s at 64);
    /// the tests cover the larger orders.
    let cayleyHamiltonOrder = 32

    /// Asserts what the algorithms guarantee; a failure is a bug, never a result.
    let private assertion holds what = if not holds then raise (InvalidOperationException($"Internal check failed: {what}."))

    let private orderCheck (x: 'T[,]) =
        Limits.square (x.GetLength 0) (x.GetLength 1)
        if x.GetLength 0 > charPolyOrder then
            Limits.fail $"The characteristic polynomial supports at most {charPolyOrder} × {charPolyOrder} matrices."

    /// det(A) of a square rational matrix: Bareiss, or the textbook elimination past 16,384 bits.
    let determinant (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        match Elimination.fractionFree false n token x with
        | Some state -> Elimination.fractionFreeDeterminant state n
        | None ->
            let field = Elimination.rationalField
            let m, pivots, swaps = Elimination.reduce field (Trace(field, false, token)) false 0.0 n x
            if pivots.Length <> n then Rational.Zero
            else
                let sign = Rational.Create((if swaps % 2 = 0 then BigInteger.One else BigInteger.MinusOne), BigInteger.One)
                [ 0 .. n - 1 ] |> List.fold (fun product i -> Rational.Multiply(product, m[i,i])) sign

    /// p(λ) = det(λI − A) with its checks: −c₁ = tr(A), (−1)ⁿcₙ = det(A) and, for n ≤ 32, p(A) = 0 exactly.
    let exactCharacteristic (token: CancellationToken) (x: Rational[,]) =
        let n = x.GetLength 0
        let coefficients, la, integers = Poly.characteristic token x
        let mutable trace = Rational.Zero
        for i in 0 .. n - 1 do trace <- Rational.Add(trace, x[i,i])
        assertion (Rational.Add(trace, coefficients[1]).IsZero) "-c1 = tr(A)"
        let det = determinant token x
        let last = if n % 2 = 0 then coefficients[n] else Rational.Subtract(Rational.Zero, coefficients[n])
        assertion (Rational.Subtract(last, det).IsZero) "(-1)^n cn = det(A)"
        if n <= cayleyHamiltonOrder then assertion (Poly.vanishesAt token la integers) "p(A) = 0 (Cayley-Hamilton)"
        coefficients

    /// The output p(λ): one row of coefficients, highest power first. Not reusable as a matrix.
    let private polynomialOutput (cells: string array) (display: string array) =
        ResultMatrix("p(λ)", [| cells |], [| display |], false)

    let run (request: CalculationRequest) (token: CancellationToken) =
        match request.Operation, request.Mode with
        | "char-poly", ArithmeticMode.Exact ->
            let x = Expression.readExact "A" token request.A
            orderCheck x
            let text = exactCharacteristic token x |> Array.map (fun c -> c.ToString())
            CalculationResult([| polynomialOutput text text |], [||], "", Nullable(), [||])
        | "char-poly", ArithmeticMode.Float ->
            let x = Expression.readFloat "A" token request.A
            orderCheck x
            let c = Poly.berkowitzFloat token x |> Array.map (fun v -> v + 0.0)
            let format v =
                if not (Double.IsFinite v) then Limits.fail "Arithmetic produced an out-of-range result."
                Limits.roundTrip v
            let cells = Array.map format c
            let display = Array.map (Limits.display request.Precision) c
            // The residual: the coefficients against those multiplied out from Math.NET's eigenvalues, relative to
            // the latter (whose leading 1 keeps the norm at least 1).
            let fromEigenvalues = DenseMatrix.OfArray(x).Evd().EigenValues.ToArray() |> Poly.fromRoots
            let norm (v: double array) = sqrt (Array.sumBy (fun e -> e * e) v)
            let residual = norm (Array.map2 (-) c fromEigenvalues) / norm fromEigenvalues
            let warnings =
                if not (Double.IsFinite residual) || residual > 100.0 * request.Tolerance then
                    [| "Floating-point characteristic polynomial coefficients are unreliable for large or ill-conditioned matrices." |]
                else [||]
            let reported = if Double.IsFinite residual then Nullable(residual) else Nullable()
            CalculationResult([| polynomialOutput cells display |], [||], "", reported, warnings)
        | _ -> Limits.fail "Unknown operation."
