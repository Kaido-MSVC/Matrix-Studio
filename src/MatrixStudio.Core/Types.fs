namespace MatrixStudio.Core

open System
open System.Globalization
open System.Numerics
open System.Text.Json.Serialization
open System.Text.RegularExpressions
open System.Threading

type ArithmeticMode = Float = 0 | Exact = 1

type CalculationRequest() =
    member val Operation = "add" with get, set
    member val A: string array array = [||] with get, set
    member val B: string array array = [||] with get, set
    member val Mode = ArithmeticMode.Float with get, set
    member val Scalar = "1" with get, set
    member val Exponent = 2 with get, set
    member val Rows = 3 with get, set
    member val Columns = 3 with get, set
    member val Minimum = 0.0 with get, set
    member val Maximum = 1.0 with get, set
    member val Seed = Nullable<int>() with get, set
    member val ShowSteps = false with get, set
    member val Precision = 10 with get, set
    member val Tolerance = 1e-12 with get, set
    /// Exact mode: write the bases of N(A), N(Aᵀ) and R(A) and the dependence coefficients as coprime integer
    /// vectors (each scaled by the LCM of its denominators, then divided by the GCD). Ignored in floating point.
    member val IntegerBasis = false with get, set
    /// minor: the 1-based row i and column j of M[i,j] and C[i,j].
    member val MinorRow = 1 with get, set
    member val MinorColumn = 1 with get, set
    /// cofactor-expansion: along column ExpansionIndex when true, else along row ExpansionIndex (1-based).
    member val ExpandAlongColumn = false with get, set
    member val ExpansionIndex = 1 with get, set

type ResultMatrix internal (name: string, cells: string array array, display: string array array, canReuse: bool) =
    member _.Name = name
    member _.Cells = cells
    member _.Display = display
    member _.CanReuse = canReuse

/// What a calculation step did, so it can be written in other notations (LaTeX) without parsing Description.
type StepKind =
    /// A fixed label: Start, A, B or Result. Description is the whole text.
    | Text = 0
    /// R{Row} ↔ R{SourceRow}.
    | SwapRows = 1
    /// R{Row} ÷ (Factor).
    | DivideRow = 2
    /// R{Row} ← R{Row} − (Factor) × R{SourceRow}.
    | SubtractRowMultiple = 3
    /// C[Row,Column] ← A row Row · B column Column.
    | ProductCell = 4

/// One shown step. The structured members (Kind and after) are not written to JSON reports: they describe
/// Description, which stays as it was.
type CalculationStep internal (description: string, snapshot: ResultMatrix, kind: StepKind, row: int, sourceRow: int,
                               column: int, factor: string, split: int) =
    internal new(description, snapshot) = CalculationStep(description, snapshot, StepKind.Text, 0, 0, 0, null, 0)
    member _.Description = description
    member _.Snapshot = snapshot
    [<JsonIgnore>]
    member _.Kind = kind
    /// The 1-based row the step changes (SwapRows, DivideRow, SubtractRowMultiple) or the row of C (ProductCell).
    [<JsonIgnore>]
    member _.Row = row
    /// The other 1-based row: the one swapped with Row, or the one whose multiple is subtracted. 0 otherwise.
    [<JsonIgnore>]
    member _.SourceRow = sourceRow
    /// The 1-based column of C (ProductCell); 0 otherwise.
    [<JsonIgnore>]
    member _.Column = column
    /// The divisor (DivideRow) or the multiple (SubtractRowMultiple) as Core writes cells: a fraction in exact
    /// mode, a round-trip decimal in floating point. The same text Description shows. Null otherwise.
    [<JsonIgnore>]
    member _.Factor = factor
    /// For a snapshot of an augmented matrix [A | B]: the columns of A, left of the bar. 0 for a plain matrix.
    [<JsonIgnore>]
    member _.SplitColumn = split

type CalculationResult internal (outputs: ResultMatrix array, steps: CalculationStep array, status: string, residual: Nullable<double>, warnings: string array) =
    member _.Outputs = outputs
    member _.Steps = steps
    member _.Status = status
    member _.RelativeResidual = residual
    member _.Warnings = warnings

module internal Limits =
    let fail message = raise (ArgumentException(message))
    let dimensions exact rows columns =
        let axis = if exact then 64 else 2000
        let cells = if exact then 4096L else 1_000_000L
        if rows < 1 || columns < 1 || rows > axis || columns > axis || int64 rows * int64 columns > cells then
            fail $"Dimensions exceed bounds ({axis} per axis, {cells} cells)."

    let rectangular exact (data: string array array) =
        if isNull data || data.Length = 0 || isNull data[0] then fail "A non-empty matrix is required."
        let columns = data[0].Length
        dimensions exact data.Length columns
        if data |> Array.exists (fun row -> isNull row || row.Length <> columns) then fail "Matrix rows must have the same length."
        columns

    let square rows columns =
        if rows <> columns then fail "A square matrix is required."

    let token (value: string) =
        if isNull value || value.Length > 10_000 then fail "A numeric cell exceeds the character limit."
        value.Trim()

    let invariant = CultureInfo.InvariantCulture
    let parseFloat value =
        let text = token value
        if text.Length > 260 then fail "A floating-point cell exceeds 260 characters."
        match Double.TryParse(text, NumberStyles.Float, invariant) with
        | true, result when Double.IsFinite result -> result
        | _ -> fail "Expected a finite number in invariant format."

    let display precision (value: double) = value.ToString($"G{precision}", invariant)
    let roundTrip (value: double) = value.ToString("R", invariant)

    let jagged (data: 'T[,]) =
        Array.init (data.GetLength 0) (fun row -> Array.init (data.GetLength 1) (fun col -> data[row,col]))

    let output name format pretty (data: 'T[,]) =
        let map convert = Array.init (data.GetLength 0) (fun row -> Array.init (data.GetLength 1) (fun col -> convert data[row,col]))
        let cells = map format
        // Exact mode passes one function for both: format each (possibly huge) fraction once; nobody writes to them.
        ResultMatrix(name, cells, (if obj.ReferenceEquals(format, pretty) then cells else map pretty), true)

type internal Rational private (numerator: BigInteger, denominator: BigInteger) =
    member _.Numerator = numerator
    member _.Denominator = denominator
    member _.IsZero = numerator.IsZero
    override _.ToString() =
        if denominator.IsOne then string numerator else $"{numerator}/{denominator}"

    static member Create(n: BigInteger, d: BigInteger) =
        if d.IsZero then Limits.fail "A fraction cannot have a zero denominator."
        let divisor = BigInteger.GreatestCommonDivisor(n, d) * bigint d.Sign
        let reducedN = n / divisor
        let reducedD = d / divisor
        if reducedN.GetBitLength() > 16384L || reducedD.GetBitLength() > 16384L then
            Limits.fail "An intermediate fraction exceeds 16,384 bits."
        Rational(reducedN, reducedD)

    static member Zero = Rational(BigInteger.Zero, BigInteger.One)
    static member One = Rational(BigInteger.One, BigInteger.One)
    static member Add (a: Rational, b: Rational) =
        Rational.Create(a.Numerator * b.Denominator + b.Numerator * a.Denominator, a.Denominator * b.Denominator)
    static member Subtract (a: Rational, b: Rational) =
        Rational.Create(a.Numerator * b.Denominator - b.Numerator * a.Denominator, a.Denominator * b.Denominator)
    static member Multiply (a: Rational, b: Rational) =
        Rational.Create(a.Numerator * b.Numerator, a.Denominator * b.Denominator)
    static member Divide (a: Rational, b: Rational) =
        Rational.Create(a.Numerator * b.Denominator, a.Denominator * b.Numerator)

    static member Parse(value: string) =
        let limitDigits (text: string) = text.TrimStart('+', '-').Length <= 4933
        let parseInteger (s: string) =
            match BigInteger.TryParse(s, NumberStyles.AllowLeadingSign, Limits.invariant) with
            | true, n when limitDigits s && n.GetBitLength() <= 16384L -> n
            | _ -> Limits.fail "Expected an integer with at most 16,384 bits."
        let text = Limits.token value
        let parts = text.Split('/')
        match parts with
        | [| n; d |] -> Rational.Create(parseInteger n, parseInteger d)
        // A decimal has the integer limits (4,933 digits, 16,384 bits) on its digits and on 10^places. Up to v0.2.0
        // it was also capped at 122 characters, which the same digits inside an expression (and a long result
        // shown as a decimal, copied back) did not have.
        | [| s |] when Regex.IsMatch(s, @"^[+-]?(?:[0-9]+\.?[0-9]*|\.[0-9]+)$", RegexOptions.NonBacktracking) ->
            let point = s.IndexOf('.')
            let places = if point < 0 then 0 else s.Length - point - 1
            Rational.Create(parseInteger (s.Replace(".", "")), BigInteger.Pow(10I, places))
        | [| s |] -> Rational.Create(parseInteger s, BigInteger.One)
        | _ -> Limits.fail "Expected an integer, a fraction, or a finite decimal."

type internal Field<'T> =
    { Zero: 'T
      One: 'T
      Add: 'T -> 'T -> 'T
      Subtract: 'T -> 'T -> 'T
      Multiply: 'T -> 'T -> 'T
      Divide: 'T -> 'T -> 'T
      Score: 'T -> double
      Format: 'T -> string
      Pretty: 'T -> string }

type internal Trace<'T>(field: Field<'T>, enabled: bool, token: CancellationToken) =
    let steps = ResizeArray<CalculationStep>()
    let warnings = ResizeArray<string>()
    let mutable truncated = false
    member _.Token = token
    member _.CanRecord = enabled && not truncated
    member _.Steps = steps.ToArray()
    member _.Warnings = warnings.ToArray()
    member _.Warn message = warnings.Add(message)
    /// A labelled snapshot (StepKind.Text): Start, A, B or Result.
    member this.Record(message: string, data: 'T[,]) = this.Record(message, data, StepKind.Text, 0, 0, 0, null, 0)
    /// A snapshot with what the step did; message is its Description (see CalculationStep for the other values).
    member _.Record(message: string, data: 'T[,], kind: StepKind, row: int, sourceRow: int, column: int, factor: string, split: int) =
        token.ThrowIfCancellationRequested()
        if enabled then
            if data.Length <= 256 && steps.Count < 150 then
                let snapshot = Limits.output "step" field.Format field.Pretty data
                steps.Add(CalculationStep(message, snapshot, kind, row, sourceRow, column, factor, split))
            elif not truncated then
                truncated <- true
                warnings.Add("Step limit reached (256 cells per snapshot, 150 snapshots).")
