namespace MatrixStudio.Core

open System
open System.Threading

[<AbstractClass; Sealed>]
type MatrixEngine private () =
    static let generators = [| "zeros"; "identity"; "ones"; "diagonal"; "random"; "symmetric"; "upper"; "lower"; "hilbert" |]
    static let basic = [| "add"; "subtract"; "multiply"; "scale"; "divide"; "power"; "matrix-exp"; "transpose"; "substitute"; "inverse"; "pinv"; "determinant";
                     "minor"; "cofactor-matrix"; "adjugate"; "cofactor-expansion"; "rank"; "trace"; "norm"; "norm-1"; "norm-2"; "norm-inf"; "condition"; "hadamard"; "kronecker" |]
    static let vectors = [| "vector-add"; "vector-subtract"; "vector-scale"; "dot"; "outer"; "cross"; "length"; "normalize"; "angle"; "project"; "orthogonalize";
                       "subspaces"; "null-space"; "independence"; "span"; "basis"; "extend-basis"; "coordinates"; "change-of-basis" |]
    static let decompositions = [| "lu"; "qr"; "cholesky"; "ldlt"; "quadratic-form"; "svd"; "eigen"; "orth-diag"; "char-poly"; "min-poly"; "jordan"; "power-formula" |]
    static let equations = [| "solve"; "gaussian"; "gauss-jordan"; "ref"; "rref"; "least-squares"; "projection-matrix"; "cramer" |]
    static let binary = [| "add"; "subtract"; "multiply"; "hadamard"; "kronecker"; "solve"; "least-squares"; "vector-add"; "vector-subtract"; "dot"; "outer"; "cross"; "angle"; "project";
                      "span"; "coordinates"; "change-of-basis"; "cramer" |]
    static let exact = [| "add"; "subtract"; "multiply"; "scale"; "divide"; "power"; "transpose"; "inverse"; "determinant"; "rank"; "trace"; "hadamard"; "ref"; "rref"; "gaussian"; "gauss-jordan"; "solve"; "lu";
                     "subspaces"; "null-space"; "independence"; "span"; "basis"; "extend-basis"; "coordinates"; "change-of-basis";
                     "minor"; "cofactor-matrix"; "adjugate"; "cofactor-expansion"; "cramer"; "char-poly"; "eigen"; "quadratic-form"; "min-poly"; "jordan"; "power-formula"; "matrix-exp";
                     // v0.8.0 stage 1: Gram–Schmidt, QR and the vectors (angle stays floating point: arccos is not exact).
                     "qr"; "orthogonalize"; "vector-add"; "vector-subtract"; "vector-scale"; "dot"; "cross"; "outer"; "length"; "normalize"; "project";
                     // v0.8.0 stage 2: rational results (decision D6: 64 × 64).
                     "least-squares"; "pinv"; "projection-matrix";
                     // v0.8.0 stage 3 (ldlt only exact, 64 × 64; exact Cholesky 32 × 32).
                     "ldlt"; "cholesky";
                     // v0.8.0 stage 4 (32 × 32, as exact eigen).
                     "orth-diag";
                     // v0.8.0 stage 5 (32 per axis; floating point stays in Numeric).
                     "svd";
                     // v0.9.0: a value for the parameter of A.
                     "substitute" |]
    // Operations without a floating-point mode (decision D12).
    static let exactOnly = [| "min-poly"; "jordan"; "power-formula"; "ldlt"; "substitute" |]
    static let scalarOperations =
        set [ "trace"; "determinant"; "rank"; "condition"; "norm"; "norm-frobenius"; "norm-1"; "norm-2"; "norm-inf"
              "dot"; "length"; "angle" ]
    // Outputs that are scalars by name, for results that mix scalars and matrices (v0.5.0: subspaces, minors,
    // cofactor expansion, Cramer's rule).
    static let scalarNames = set [ "rank"; "nullity"; "det(A)"; "signature"; "‖e‖²" ]
    static let entryName = Text.RegularExpressions.Regex(@"^[MC]\[[0-9]{1,2},[0-9]{1,2}\]$", Text.RegularExpressions.RegexOptions.CultureInvariant)
    static member BasicOperations = Array.copy basic
    static member GeneratorOperations = Array.copy generators
    static member VectorOperations = Array.copy vectors
    static member DecompositionOperations = Array.copy decompositions
    static member EquationOperations = Array.copy equations
    static member Operations = Array.concat [basic; generators; vectors; decompositions; equations]
    static member RequiresB(operation) = Array.contains operation binary
    static member RequiresA(operation) = operation = "diagonal" || not (Array.contains operation generators)
    static member SupportsExact(operation) = Array.contains operation exact
    /// Whether an exact operation takes a matrix with a parameter (v0.9.0).
    static member SupportsParameter(operation) = Array.contains operation ParameterOperations.operations
    /// Whether an operation has a floating-point mode; the others need exact mode (v0.7.0). False for unknown names.
    static member SupportsFloat(operation) = Array.contains operation MatrixEngine.Operations && not (Array.contains operation exactOnly)

    /// Whether an output of a result is a scalar, shown and written as a number alone: a 1 × 1 output that is the
    /// "result" of a scalar operation (trace, determinant, rank, norms, condition, dot, length, angle) or carries a
    /// scalar name (rank, nullity, det(A), M[i,j], C[i,j]).
    static member IsScalarOutput(operation: string, output: ResultMatrix) =
        ArgumentNullException.ThrowIfNull output
        let display = output.Display
        let single = not (isNull display) && display.Length = 1 && not (isNull display[0]) && display[0].Length = 1
        single
        && ((output.Name = "result" && not (isNull operation) && scalarOperations.Contains operation)
            || scalarNames.Contains output.Name
            || (not (isNull output.Name) && entryName.IsMatch output.Name))

    /// About how many seconds an exact calculation with a parameter takes (v0.9.0): 0 when it takes no time worth telling,
    /// null without a parameter and for a request Calculate refuses.
    static member EstimateParameterSeconds(request: CalculationRequest) : Nullable<float> =
        ArgumentNullException.ThrowIfNull request
        if request.Mode <> ArithmeticMode.Exact || not (MatrixEngine.SupportsParameter request.Operation) then Nullable()
        else
            try
                match ParameterOperations.find request (MatrixEngine.RequiresA request.Operation) (MatrixEngine.RequiresB request.Operation) with
                | null -> Nullable()
                | _ -> Nullable(ParameterOperations.estimateSeconds request)
            with :? ArgumentException | :? ArithmeticException | :? InvalidOperationException -> Nullable()

    static member Calculate(request: CalculationRequest, cancellationToken: CancellationToken) =
        ArgumentNullException.ThrowIfNull request
        ArgumentNullException.ThrowIfNull request.Limits
        cancellationToken.ThrowIfCancellationRequested()
        if not (Array.contains request.Operation MatrixEngine.Operations) then Limits.fail "Unknown operation."
        if request.Mode = ArithmeticMode.Float && not (MatrixEngine.SupportsFloat request.Operation) then
            Limits.fail "This operation requires exact mode."
        if request.Precision < 1 || request.Precision > 17 then Limits.fail "Display precision must be between 1 and 17."
        if not (Double.IsFinite request.Tolerance) || request.Tolerance < 1e-16 || request.Tolerance > 0.1 then
            Limits.fail "Relative tolerance must be from 1e-16 to 0.1."
        // v0.9.0: exact inputs may hold one parameter.
        let parameter =
            if request.Mode <> ArithmeticMode.Exact then null
            else ParameterOperations.find request (MatrixEngine.RequiresA request.Operation) (MatrixEngine.RequiresB request.Operation)
        if parameter = "λ" && request.Operation = "char-poly" then
            Limits.fail "The parameter λ is the variable of the characteristic polynomial. Use another letter, e.g. k."
        let result =
            if request.Operation = "substitute" || (not (isNull parameter) && Array.contains request.Operation ParameterOperations.operations) then
                ParameterOperations.run request parameter cancellationToken
            elif Array.contains request.Operation Spaces.operations then Spaces.run request cancellationToken
            elif Array.contains request.Operation Cofactors.operations then Cofactors.run request cancellationToken
            elif Array.contains request.Operation Eigen.operations then Eigen.run request cancellationToken
            elif Array.contains request.Operation MatrixFunction.operations then MatrixFunction.run request cancellationToken
            elif Array.contains request.Operation QuadraticForm.operations then QuadraticForm.run request cancellationToken
            // Only the exact mode: floating point stays in Numeric, unchanged (v0.8.0).
            elif request.Mode = ArithmeticMode.Exact && Array.contains request.Operation Orthogonal.operations then
                Orthogonal.exact request cancellationToken
            // projection-matrix in both modes; least-squares and pinv only exact (floating point stays in Numeric).
            elif request.Operation = "projection-matrix" then LeastSquares.run request cancellationToken
            elif request.Operation = "orth-diag" then OrthDiag.run request cancellationToken
            elif request.Mode = ArithmeticMode.Exact && request.Operation = "svd" then ExactSvd.exact request cancellationToken
            elif request.Mode = ArithmeticMode.Exact && Array.contains request.Operation LeastSquares.operations then
                LeastSquares.exact request cancellationToken
            // ldlt has only the exact mode; floating-point Cholesky stays in Numeric.
            elif request.Mode = ArithmeticMode.Exact && Array.contains request.Operation Ldlt.operations then
                Ldlt.exact request cancellationToken
            else
                match request.Mode with
                | ArithmeticMode.Exact -> Elimination.exact request cancellationToken
                | ArithmeticMode.Float -> Numeric.run request cancellationToken
                | _ -> Limits.fail "Unknown arithmetic mode."
        cancellationToken.ThrowIfCancellationRequested()
        result

    static member Calculate(request: CalculationRequest) =
        MatrixEngine.Calculate(request, CancellationToken.None)
