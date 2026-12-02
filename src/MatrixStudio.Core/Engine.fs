namespace MatrixStudio.Core

open System
open System.Threading

[<AbstractClass; Sealed>]
type MatrixEngine private () =
    static let generators = [| "zeros"; "identity"; "ones"; "diagonal"; "random"; "symmetric"; "upper"; "lower"; "hilbert" |]
    static let basic = [| "add"; "subtract"; "multiply"; "scale"; "divide"; "power"; "transpose"; "inverse"; "pinv"; "determinant"; "rank"; "trace"; "norm"; "norm-1"; "norm-2"; "norm-inf"; "condition"; "hadamard"; "kronecker" |]
    static let vectors = [| "vector-add"; "vector-subtract"; "vector-scale"; "dot"; "outer"; "cross"; "length"; "normalize"; "angle"; "project"; "orthogonalize" |]
    static let decompositions = [| "lu"; "qr"; "cholesky"; "svd"; "eigen" |]
    static let equations = [| "solve"; "gaussian"; "gauss-jordan"; "ref"; "rref"; "least-squares" |]
    static let binary = [| "add"; "subtract"; "multiply"; "hadamard"; "kronecker"; "solve"; "least-squares"; "vector-add"; "vector-subtract"; "dot"; "outer"; "cross"; "angle"; "project" |]
    static let exact = [| "add"; "subtract"; "multiply"; "scale"; "divide"; "power"; "transpose"; "inverse"; "determinant"; "rank"; "trace"; "hadamard"; "ref"; "rref"; "gaussian"; "gauss-jordan"; "solve" |]
    static member BasicOperations = Array.copy basic
    static member GeneratorOperations = Array.copy generators
    static member VectorOperations = Array.copy vectors
    static member DecompositionOperations = Array.copy decompositions
    static member EquationOperations = Array.copy equations
    static member Operations = Array.concat [basic; generators; vectors; decompositions; equations]
    static member RequiresB(operation) = Array.contains operation binary
    static member RequiresA(operation) = operation = "diagonal" || not (Array.contains operation generators)
    static member SupportsExact(operation) = Array.contains operation exact

    static member Calculate(request: CalculationRequest, cancellationToken: CancellationToken) =
        ArgumentNullException.ThrowIfNull request
        cancellationToken.ThrowIfCancellationRequested()
        if not (Array.contains request.Operation MatrixEngine.Operations) then Limits.fail "Unknown operation."
        if request.Precision < 1 || request.Precision > 17 then Limits.fail "Display precision must be between 1 and 17."
        if not (Double.IsFinite request.Tolerance) || request.Tolerance < 1e-16 || request.Tolerance > 0.1 then
            Limits.fail "Relative tolerance must be from 1e-16 to 0.1."
        let result =
            match request.Mode with
            | ArithmeticMode.Exact -> Elimination.exact request cancellationToken
            | ArithmeticMode.Float -> Numeric.run request cancellationToken
            | _ -> Limits.fail "Unknown arithmetic mode."
        cancellationToken.ThrowIfCancellationRequested()
        result

    static member Calculate(request: CalculationRequest) =
        MatrixEngine.Calculate(request, CancellationToken.None)
