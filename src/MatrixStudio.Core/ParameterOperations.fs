namespace MatrixStudio.Core

open System
open System.Threading

/// Exact operations on matrices with one parameter (v0.9.0). Entries are polynomials in the parameter; operations not
/// listed here take numbers only, and refuse the parameter where they read it (ParameterUnsupported).
module internal ParameterOperations =
    /// The operations that take a parameter. substitute gives it a value, and always runs here.
    let operations = [| "add"; "subtract"; "multiply"; "scale"; "transpose"; "trace"; "power"; "substitute"; "determinant"; "rank"
                        "solve"; "ref"; "gaussian"; "rref"; "gauss-jordan"; "inverse"; "null-space"; "independence"; "char-poly"; "quadratic-form" |]
    let private usesScalar operation =
        match operation with
        | "scale" | "divide" | "vector-scale" | "substitute" -> true
        | _ -> false

    /// The parameter of what an exact operation reads, or null. Only one name is allowed (decision D3): the first is
    /// the one found first in A, B and the scalar, by rows, columns and characters; a second one is an error at its
    /// place. Text that does not parse and matrices past the limits are skipped here: reading them reports the error.
    let find (request: CalculationRequest) usesA usesB =
        let mutable found = null
        let look operand row column (text: string) =
            match Expression.tryParametric text with
            | None -> ()
            | Some tree ->
                for position, length, name in Expression.parametersOf tree do
                    let refuse code other = Expression.raiseAt operand row column text (Expression.parameterError code position length name other)
                    if operand = "Scalar" && request.Operation = "substitute" then refuse ExpressionErrorCode.ParameterInValue null
                    elif isNull found then found <- name
                    elif name <> found then refuse ExpressionErrorCode.SecondParameter found
        let matrix operand (cells: string array array) =
            if not (isNull cells) && cells.Length <= 64 then
                cells |> Array.iteri (fun r row ->
                    if not (isNull row) && row.Length <= 64 then row |> Array.iteri (fun c cell -> look operand (r + 1) (c + 1) cell))
        if usesA then matrix "A" request.A
        if usesB then matrix "B" request.B
        if usesScalar request.Operation then look "Scalar" 0 0 request.Scalar
        found

    /// About how many seconds a calculation with a parameter takes, from the size n and the degree d: measured for dense
    /// 8 × 8 matrices of degree 4, and from 5 × 5 up it grows like n⁶d². 0 for the operations that take no time.
    let estimateSeconds (request: CalculationRequest) =
        let seconds =
            match request.Operation with
            | "inverse" -> 12.0
            | "power" when request.Exponent < 0 -> 12.0
            | "solve" | "ref" | "gaussian" | "rref" | "gauss-jordan" | "null-space" | "independence" -> 4.5
            | _ -> 0.0
        if seconds = 0.0 then 0.0
        else
            let degree =
                Seq.append request.A (if request.Operation = "solve" then request.B else [||]) |> Seq.collect id
                |> Seq.map (Expression.parseParametric >> Parametric.degreeOf) |> Seq.fold max 1
            let size = max request.A.Length request.A[0].Length
            seconds * Math.Pow(float size / float Parametric.maxAxis, 6.0) * Math.Pow(float degree / float Parametric.maxInputDegree, 2.0)

    /// Runs one of the operations above. parameter is what find returned; null only for substitute on plain numbers.
    let run (request: CalculationRequest) (parameter: string) (token: CancellationToken) =
        let name = if isNull parameter then "k" else parameter
        let field = Parametric.field token name
        let trace = Trace(field, request.ShowSteps, token)
        let read operand (cells: string array array) =
            let columns = Limits.rectangular SizeLimits.Default true cells
            if not (isNull parameter) && (cells.Length > Parametric.maxAxis || columns > Parametric.maxAxis) then
                Limits.fail "With a parameter, A and B can have at most 8 rows and 8 columns."
            Expression.read SizeLimits.Default true operand Expression.parseParametric token cells
        let a = read "A" request.A
        let b = lazy (read "B" request.B)
        let scalar = lazy (Expression.locate "Scalar" 0 0 Expression.parseParametric request.Scalar)
        let result (data: RationalFunction[,]) =
            // A and B take what a result can be sent back as: the limits of an input.
            let reusable =
                data.GetLength 0 <= 64 && data.GetLength 1 <= 64
                && data |> Seq.cast<RationalFunction>
                   |> Seq.forall (fun f -> Parametric.isPolynomial f && Parametric.degreeOf f <= Parametric.maxInputDegree)
            let output = Limits.output "result" field.Format field.Pretty data
            let parameters = if isNull parameter then null else [| parameter |]
            CalculationResult([| ResultMatrix(output.Name, output.Cells, output.Display, reusable) |], trace.Steps, "", Nullable(),
                              trace.Warnings, parameters)
        let multiply = Elimination.product field trace request.ShowSteps token
        let square () = Limits.square (a.GetLength 0) (a.GetLength 1)
        let numerators = Array2D.map (fun (f: RationalFunction) -> f.Numerator)
        let cases operation finish (right: RationalFunction[,]) =
            CaseAnalysis.formulas token request.ShowSteps request.Precision parameter operation finish (numerators a)
                (if isNull right then null else numerators right)
        let unchanged _ data = data
        match request.Operation with
        | "add" -> Elimination.entrywise trace field.Add a b.Value |> result
        | "subtract" -> Elimination.entrywise trace field.Subtract a b.Value |> result
        | "multiply" -> multiply a b.Value |> result
        | "scale" -> Array2D.map (fun v -> field.Multiply v scalar.Value) a |> result
        | "transpose" -> Array2D.init (a.GetLength 1) (a.GetLength 0) (fun r c -> a[c,r]) |> result
        | "trace" ->
            square ()
            let sum = seq { for i in 0 .. a.GetLength 0 - 1 -> a[i,i] } |> Seq.fold field.Add field.Zero
            result (array2D [ [ sum ] ])
        | "power" ->
            square ()
            let identity = Elimination.identity field (a.GetLength 0)
            if request.Exponent >= 0 then Elimination.powerOf multiply token a (int64 request.Exponent) identity |> result
            else
                let finish trace inverse =
                    let multiply = Elimination.product field trace request.ShowSteps token
                    Elimination.powerOf multiply token inverse (-(int64 request.Exponent)) identity
                cases "power" finish identity
        | "substitute" ->
            let value =
                match Parametric.tryConstant scalar.Value with
                | Some value -> value
                | None -> invalidOp "Internal check failed: the value of the parameter."
            let data =
                a |> Array2D.map (fun f ->
                    match Parametric.valueAt value f with
                    | Some v -> Parametric.constant v
                    | None -> invalidOp "Internal check failed: a denominator in an input.")
            if isNull parameter then trace.Warn "A has no parameter, so there was nothing to substitute."
            else
                trace.RecordDetail($"{parameter} = {value}", data, StepKind.Substitution, 0, 0, null, 0,
                                   { StepDetail.Empty with Reading = "value"; Element = parameter; Value = string value })
            result data
        | "determinant" -> CaseAnalysis.determinant token request.ShowSteps parameter (a |> Array2D.map _.Numerator)
        | "rank" -> CaseAnalysis.rank token request.ShowSteps request.Precision parameter (a |> Array2D.map _.Numerator)
        | "ref" | "gaussian" -> cases "ref" unchanged null
        | "rref" | "gauss-jordan" -> cases "rref" unchanged null
        | "solve" -> cases "solve" unchanged b.Value
        | "null-space" | "independence" ->
            let found = cases request.Operation unchanged null
            /// Dependent vectors with more relations than the one shown: the nullity is 2 or more.
            let oneOfMany (outputs: ResultMatrix[]) =
                match outputs with
                | [| rank; coefficients |] when coefficients.Name = "coefficients" -> coefficients.Cells.Length - int (rank.Cells[0].[0]) > 1
                | _ -> false
            let warnings =
                [| yield! found.Warnings
                   if oneOfMany found.Outputs || (not (isNull found.Cases) && found.Cases |> Array.exists (fun item -> oneOfMany item.Outputs)) then
                       yield "Where the vectors have more than one independent relation, the coefficients show only one of them; null-space gives a basis of all."
                   // Clearing denominators would multiply by a polynomial that can be 0.
                   if request.IntegerBasis then yield "With a parameter, vectors are not scaled to integers." |]
            if warnings.Length = found.Warnings.Length then found
            else
                CalculationResult(found.Outputs, found.Steps, found.Status, Nullable(), warnings, found.Parameters, found.Cases)
        | "char-poly" ->
            square ()
            ParametricCharacteristic.run token request.ShowSteps parameter (numerators a)
        | "quadratic-form" ->
            square ()
            ParametricQuadratic.run token request.ShowSteps parameter (numerators a)
        | "inverse" ->
            square ()
            cases "inverse" unchanged (Elimination.identity field (a.GetLength 0))
        | _ -> Limits.fail "Unknown operation."
