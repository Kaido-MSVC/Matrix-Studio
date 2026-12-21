namespace MatrixStudio.Core

open System
open System.Globalization
open System.Numerics
open System.Text.Json.Serialization
open System.Text.RegularExpressions
open System.Threading

type ArithmeticMode = Float = 0 | Exact = 1

/// The size limits of floating-point inputs, outputs and files. The GUI uses Default; the CLI passes larger ones
/// (v0.7.0). The limits of exact mode (64 × 64, exact eigen 32), of char-poly and of the floating-point cofactors
/// (64) are fixed and not part of this type.
[<Sealed; AllowNullLiteral>]
type SizeLimits(floatAxis: int, floatCells: int, subspaceAxis: int, fileBytes: int64) =
    do
        if floatAxis < 1 || floatCells < 1 || subspaceAxis < 1 || fileBytes < 1L then
            raise (ArgumentOutOfRangeException(nameof floatAxis, "Size limits must be positive."))
    /// 2,000 rows or columns, 1,000,000 cells, 1,000 per axis for subspaces and extend-basis, files of 32 MiB.
    /// Made anew each time, not kept in a "static let": that would give this file two static initializers that wait for
    /// each other (the type's and the file's, for Limits.invariant), and a first use from two threads could fail.
    static member Default = SizeLimits(2000, 1_000_000, 1000, 32L * 1024L * 1024L)
    /// The most rows, and the most columns, of a floating-point matrix.
    member _.FloatAxis = floatAxis
    /// The most cells of a floating-point matrix.
    member _.FloatCells = floatCells
    /// The most rows, and the most columns, of floating-point subspaces and extend-basis.
    member _.SubspaceAxis = subspaceAxis
    /// The most bytes of an input file.
    member _.FileBytes = fileBytes

type CalculationRequest() =
    /// The floating-point size limits; exact mode has its own fixed ones.
    member val Limits = SizeLimits.Default with get, set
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

type ResultMatrix internal (name: string, cells: string array array, display: string array array, canReuse: bool, factors: string array, conjugateOf: string) =
    internal new(name, cells, display, canReuse) = ResultMatrix(name, cells, display, canReuse, null, null)
    internal new(name, cells, display, canReuse, factors) = ResultMatrix(name, cells, display, canReuse, factors, null)
    member _.Name = name
    member _.Cells = cells
    member _.Display = display
    member _.CanReuse = canReuse
    /// m(λ) as a product (v0.7.0): each factor's coefficients ("1 -2") followed by its exponent, for
    /// ExactFormat.Factored. A^k and e^A (the formula of power-formula and exact matrix-exp): its terms, for
    /// ExactFormat.MatrixFunction. Null for other outputs and for a single factor with the exponent 1. Not written to
    /// JSON.
    [<JsonIgnore>]
    member _.Factors = if isNull factors then null else Array.copy factors
    /// The name of the output this one is the complex conjugate of ("G1" for G2, "N1" for N2 of power-formula and exact
    /// matrix-exp), else null (also for the conjugates of real square roots). TXT and LaTeX reports write "G2 = conj(G1)"
    /// instead of the matrix. Not written to JSON, which keeps every matrix.
    [<JsonIgnore>]
    member _.ConjugateOf = conjugateOf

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
    /// Reading a basis, a coefficient vector or a verdict off an RREF (v0.5.0): see CalculationStep.Reading.
    | ReadBasis = 5
    /// C[Row,Column] = (−1)^(Row+Column)·M[Row,Column]: Minor is M, Value is C; the snapshot is the cofactor
    /// matrix filled so far (v0.5.0).
    | CofactorCell = 6
    /// a[Row,Column]·C[Row,Column] = Element·(−1)^(Row+Column)·Minor = Value at Depth 1 (the expansion of A);
    /// at Depth 2 and more the term of the previous minor's expansion along its first row. The snapshot is the
    /// minor; a 2 × 2 minor's determinant is written in the step (Terminal) (v0.5.0).
    | CofactorTerm = 7
    /// Cramer's rule: Reading "determinant" (A and Value = det(A)), "column" (A_Column, A with column Column
    /// replaced by b, and Value = det(A_Column)) or "solution" (x_i = det(A_i)/det(A)) (v0.5.0).
    | ReplaceColumn = 8
    /// det(λI − A) (v0.6.0): Reading "matrix" (the snapshot λI − A), "term" (a₁ⱼ·C₁ⱼ with Column j: Element the
    /// entry, Minor and Value coefficient lists, Terminal the 2 × 2 minor p, q, r, s for n = 3), "polynomial"
    /// (Value: the coefficients of p(λ)), "trace" / "determinant" (Value: tr(A) = −c₁ / det(A) = (−1)ⁿcₙ, Column
    /// n), "factored" (Value: p(λ); Terminal: each factor's coefficients followed by its multiplicity).
    | CharPolyTerm = 9
    /// Division by λ − r (v0.6.0): Value (and Factor) r, Minor the dividend's coefficients, Element the quotient's;
    /// the snapshot is the table of coefficients, products and sums.
    | SyntheticDivision = 10
    /// The roots of a quadratic factor (v0.6.0): Minor its coefficients 1, b, c; Value Δ = b² − 4c; Element the
    /// pair, "(1±√5)/2".
    | QuadraticRoots = 11
    /// Diagonalization (v0.6.0): Reading "P", "D", "AP" or "PD" (AP = PD), the matrix as the snapshot. Jordan form
    /// (v0.7.0): "chains" (P), "J", "J-approximate" (J with approximate eigenvalues, without P), "AP", "PJ" (AP = PJ).
    | Diagonalize = 12
    /// Diagonalizing a quadratic form by congruence (v0.7.0). Count is 1 when S = (A + Aᵀ)/2 stands for A. Reading
    /// "minors" (the snapshot S, none when it is A, the input; Terminal Δ₁…Δₙ; Value "positive-definite",
    /// "negative-definite" or "undecided"), "swap" (rows and columns Row ↔ Column), "add" (Column added to Row),
    /// "eliminate" (Factor × Column subtracted from Row) or "standard-form" (no snapshot: P is an output; Element the
    /// coefficients "d₁ d₂ …" of q; Terminal the rows of P⁻¹, so y = P⁻¹x).
    | Congruence = 13
    /// The minimal polynomial (v0.7.0). FreeIndex numbers the repeated factors f₁, f₂, … of p(λ). Reading "factor"
    /// (Minor the coefficients of f, Count its multiplicity in p(λ); the snapshot f(A), none when f = λ or past 256
    /// cells), "ranks" (the snapshot: k and the rank of f(A)^k; Value the rank to reach, Terminal n, the
    /// multiplicity and the degree; Count the last k; Depth 1 when f may factor further, so that k is not yet its
    /// exponent), "krylov" (Terminal what f gives in m(λ), as for "factored"; Count the dimension of the null space)
    /// or "minimal" (Value the coefficients of m(λ), Terminal its factors, Count 1 when p(λ) has no repeated one).
    | MinimalExponent = 14
    /// The Jordan blocks of one eigenvalue or of the roots of one unsplit factor (v0.7.0). FreeIndex numbers the
    /// eigenvalue λᵢ (Nᵢ = A − λᵢI) or the factor qᵢ. Reading "shift" (Value λᵢ, Count its multiplicity; the snapshot
    /// Nᵢ, none when λᵢ = 0 or past 256 cells), "ranks" (the snapshot: k, rank Nᵢ^k, the blocks of size ≥ k and of
    /// size k; Value the rank to reach, Count the last k, Terminal n and the multiplicity, Pivots the block sizes),
    /// "conjugate" (Value λᵢ, Count the number of its conjugate; the snapshot its columns of P), "factor" (Minor the
    /// coefficients of q, Count its multiplicity; the snapshot q(A), none when the multiplicity is 1 or past 256
    /// cells) or "factor-ranks" (as "ranks" for q(A), Terminal n, the multiplicity and the degree, the blocks those of
    /// each root; Depth 1 when q may factor further: only k and the rank, no block sizes).
    | JordanRanks = 15
    /// One Jordan chain (v0.7.0), Reading "chain": chain Row of λᵢ (FreeIndex i), its length Count, its first column in
    /// P Column; the snapshot its columns of P: …, Nᵢ²v, Nᵢv, v (none past 256 cells, n × n); Factor the number the chain
    /// was multiplied by for integer entries, or null.
    | JordanChain = 16
    /// A^k and e^A by spectral projections (v0.7.0). FreeIndex i numbers the eigenvalue λᵢ; snapshots only up to 256
    /// cells. Reading "projection" (the snapshot Gᵢ; Value λᵢ, Count its multiplicity, Depth its largest block s),
    /// "nilpotent" (the snapshot Nᵢ = (A − λᵢI)Gᵢ; Count s), "conjugate" and "conjugate-nilpotent" (the snapshot Gᵢ or
    /// Nᵢ, the conjugate of the one numbered Count; Value λᵢ), "real" and "imaginary" (the snapshot Xᵢ or Yᵢ of the
    /// complex pair λᵢ and number Count; Terminal its one term, see ExactFormat.MatrixFunction; Depth s), "check"
    /// (ΣGᵢ = I and Σ(λᵢGᵢ + Nᵢ) = A) or "formula" (Element "A^k" or "e^A", Terminal its terms). For a nilpotent A
    /// "power" (the snapshot A^Count) and "series" (e^A = I + A + … with A^Count = 0).
    | SpectralTerm = 17
    /// Exact Gram–Schmidt (v0.8.0, qr and orthogonalize). Reading "vector" (vₖ = aⱼ − Σ cᵢvᵢ: Column j, FreeIndex k,
    /// Terminal the cᵢ = (aⱼ·vᵢ)/‖vᵢ‖² of v₁ … vₖ₋₁, Value ‖vₖ‖²; the snapshot vₖ), "dependent" (aⱼ = Σ cᵢvᵢ, skipped:
    /// Column j, Terminal the cᵢ; no snapshot), "normalize" (qₖ = vₖ/‖vₖ‖: Terminal the ‖vₖ‖; the snapshot Q) or "R"
    /// (R = QᵀA; the snapshot R; Count 1 when a column was skipped, so R is in echelon form and its pivots, not rₖₖ,
    /// are the ‖vₖ‖).
    | GramSchmidt = 18
    /// Exact least squares (v0.8.0). Reading "normal" (no snapshot: the elimination of [AᵀA | Aᵀb] follows, from its
    /// "Start"), "particular", "null-space" and "minimum-norm" (AᵀA singular, FreeColumns the free variables: the snapshots x₀ with
    /// them 0, the basis N of N(A), and x̂ = x₀ − N(NᵀN)⁻¹Nᵀx₀),
    /// "projection" (the snapshot p = Ax̂) or "error" (the snapshot e = b − p; Terminal ‖e‖² of each column).
    | LeastSquares = 19
    /// A = CF and what is built on it (v0.8.0, exact pinv and projection-matrix). Reading "rref" (the snapshot the RREF
    /// of A; Pivots the pivot columns, Count the rank), "C" (Pivots), "F", "inverse-C" ((CᵀC)⁻¹), "inverse-F"
    /// ((FFᵀ)⁻¹), "pinv" (A⁺) or "P" (the projection); Count of "pinv" and "P" is the rank (0: A = 0).
    | FullRank = 20
    /// ldlt and exact Cholesky (v0.8.0); the eliminations between are StepKind.Congruence "eliminate". Reading "order"
    /// (the snapshot PᵀAP; Pivots the rows of A in their new order), "L" (the snapshot L of ldlt; Count 1 when P ≠ I),
    /// "unit" (the snapshot M of A = MDMᵀ) or "cholesky" (the snapshot L = M√D; Terminal the √dₖ).
    | SymmetricFactor = 21
    /// Exact orth-diag (v0.8.0) after the steps of exact eigen. Reading "P" (the snapshot P, columns bₖ), "vector"
    /// (Gram–Schmidt in an eigenspace: Space "E{i}", FreeIndex k, Pivots the earlier vᵢ of the eigenspace, Terminal
    /// their coefficients (bₖ·vᵢ)/‖vᵢ‖²; the snapshot vₖ), "normalize" (the snapshot Q; Terminal the ‖vₖ‖²), "V" (the
    /// snapshot V, not normalized; Terminal the ‖vₖ‖²), "D" (the snapshot D; Count 1 with V: AV = VD) or "axes" (no
    /// snapshot; Terminal the eigenvalues, q = Σ λₖyₖ²) or "unsplit" (level 3, no snapshot: the FreeIndex-th unsplit factor
    /// has no rational root; Value its coefficients, Element and Minor |c₀| and cₙ, Terminal r, q(r), q(−r) for each
    /// candidate r, Count 1 when it has degree 3).
    | OrthogonalDiagonal = 22
    /// v0.8.0 exact SVD (Svd.fs). Reading "gram" (the snapshot AᵀA), "characteristic" (no snapshot; Value the
    /// coefficients of p(λ) = det(λI − AᵀA)), "space" (the snapshot a basis of E{i}; FreeIndex i, Value λᵢ), "V" (the
    /// snapshot V; Terminal the ‖vₖ‖²), "sigma" (no snapshot; Terminal the σₖ, Count the rank r), "U" (the snapshot
    /// u₁ … uᵣ; Count r), "left-null" (the snapshot a basis of N(Aᵀ); FreeIndex r + 1, Count m), "complete" (the
    /// snapshot U; FreeIndex r + 1, Count m, Terminal the ‖wₖ‖²), "Sigma" (the snapshot Σ) or "sigma2" (the snapshot
    /// σ², when not all are rational).
    | SingularValue = 23
    /// v0.9.0 substitute: Reading "value", Element the parameter, Value the number put in its place; the snapshot is the
    /// result.
    | Substitution = 24
    /// v0.9.0: a matrix with a parameter (Element its name) by cases. Reading "assume" (no snapshot: the pivot used next
    /// is not 0; Value the polynomial that must not be 0), "determinant" (no snapshot; Value det(A) as a product),
    /// "minor" (no snapshot: Value a minor of order Count, the rank in general, that is not 0; Depth 1 when it is
    /// ±det(A)), "value" (Value a special value; the snapshot A with it put in; its elimination follows), "unchanged" (no
    /// snapshot: Value a polynomial at whose roots the rank is Count as in general), "roots" (no snapshot: Value a
    /// polynomial at whose roots the rank is Count) or "no-real-root" (no snapshot: Value the polynomial). Systems, echelon
    /// forms and inverses: "candidates" (no snapshot: Value the product whose roots are calculated anew), "same" (no
    /// snapshot: the general result holds at the roots of Value) and "roots-status" (as "roots", Space the status).
    /// quadratic-form: "symmetric-part" (the snapshot (A + Aᵀ)/2), "leading-minors" and "all-minors" (no snapshot: Terminal
    /// names and values in turn), "minor-roots" (no snapshot: Space the name, Value the product, Terminal the roots),
    /// "sign-table" (the snapshot: a row of intervals and values, the signs, the classes; Terminal the labels of the rows),
    /// "endpoint" (no snapshot: Value the root, Space the class, Terminal as "all-minors") and "regions" (no snapshot:
    /// Terminal holds four for each case: the class, the value or null, "(" or "[" with the lower end, the upper end with
    /// ")" or "]").
    | ParameterCase = 25

/// The structured part of the v0.5.0 steps (not written to JSON). Reading and Space are fixed Core strings; the
/// numbers are cells as Core writes them.
type internal StepDetail =
    { Reading: string; Space: string; Pivots: int array; Free: int array; FreeIndex: int; Count: int
      Element: string; Minor: string; Value: string; Depth: int; Terminal: string array }
    static member Empty =
        { Reading = null; Space = null; Pivots = [||]; Free = [||]; FreeIndex = 0; Count = 0
          Element = null; Minor = null; Value = null; Depth = 0; Terminal = null }

/// One shown step. The structured members (Kind and after) are not written to JSON reports: they describe
/// Description, which stays as it was.
type CalculationStep internal (description: string, snapshot: ResultMatrix, kind: StepKind, row: int, sourceRow: int,
                               column: int, factor: string, split: int, detail: StepDetail) =
    internal new(description, snapshot) = CalculationStep(description, snapshot, StepKind.Text, 0, 0, 0, null, 0, StepDetail.Empty)
    internal new(description, snapshot, kind, row, sourceRow, column, factor, split) =
        CalculationStep(description, snapshot, kind, row, sourceRow, column, factor, split, StepDetail.Empty)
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
    /// ReadBasis: what is read — "pivot-columns", "nonzero-rows", "free-variable", "zero-space", "integer",
    /// "independent", "dependent", "in-span", "not-in-span", "extend-basis", "coordinates", "change-of-basis";
    /// v0.6.0 eigenspaces (Space "E1" …, FreeIndex the number of λ): "shift" (A − λI, Value λ), "rref", "conjugate"
    /// (the conjugate of the eigenspace numbered FreeIndex).
    /// ReplaceColumn: "determinant", "column" or "solution". Null otherwise.
    [<JsonIgnore>]
    member _.Reading = detail.Reading
    /// ReadBasis: the output read ("C(A)", "R(A)", "N(A)", "N(Aᵀ)", "basis", "coefficients", "[v]_B", "P(B→C)").
    [<JsonIgnore>]
    member _.Space = detail.Space
    /// ReadBasis: the 1-based pivot columns (the nonzero rows, for "nonzero-rows").
    [<JsonIgnore>]
    member _.Pivots = Array.copy detail.Pivots
    /// ReadBasis ("free-variable", "dependent"): the 1-based free columns.
    [<JsonIgnore>]
    member _.FreeColumns = Array.copy detail.Free
    /// ReadBasis: the free column set to 1 ("free-variable", "dependent"), or the number of the vector scaled to
    /// integers by Factor ("integer"), 1-based. 0 otherwise.
    [<JsonIgnore>]
    member _.FreeIndex = detail.FreeIndex
    /// ReadBasis ("extend-basis"): the number of given vectors k, before the unit vectors e₁…eₙ. 0 otherwise.
    [<JsonIgnore>]
    member _.Count = detail.Count
    /// CofactorTerm with a 2 × 2 minor [[p, q], [r, s]]: p, q, r, s, so the step reads p·s − q·r. Null otherwise.
    [<JsonIgnore>]
    member _.Terminal = if isNull detail.Terminal then null else Array.copy detail.Terminal
    /// CofactorTerm: the entry a[Row,Column]. Null otherwise.
    [<JsonIgnore>]
    member _.Element = detail.Element
    /// CofactorCell, CofactorTerm: det(M[Row,Column]). Null otherwise.
    [<JsonIgnore>]
    member _.Minor = detail.Minor
    /// CofactorCell: C[Row,Column]; CofactorTerm: the term; ReplaceColumn: det(A_Column). Null otherwise.
    [<JsonIgnore>]
    member _.Value = detail.Value
    /// CofactorTerm: 1 for a term of A's expansion, 2 and more for the terms of a minor's expansion. 0 otherwise.
    [<JsonIgnore>]
    member _.Depth = detail.Depth

/// An interval of real values of the parameter (v0.9.0): "(-∞, (1+√5)/2]". An infinite end is never closed.
type ParameterInterval internal (lower: string, upper: string, lowerClosed: bool, upperClosed: bool) =
    /// "-∞" or an exact value, as ParameterCase.Value.
    member _.Lower = lower
    /// "∞" or an exact value.
    member _.Upper = upper
    /// Whether Lower belongs to the interval.
    member _.LowerClosed = lowerClosed
    member _.UpperClosed = upperClosed
    /// "(-∞, 2]", with a bracket for a closed end.
    override _.ToString() = $"""{(if lowerClosed then "[" else "(")}{lower}, {upper}{(if upperClosed then "]" else ")")}"""

/// One case of a result that depends on the value of the parameter (v0.9.0). The members a Kind does not use are null
/// and left out of JSON.
type ParameterCase internal (kind: string, value: string, polynomial: string, approximate: string array, excluded: string array,
                             status: string, outputs: ResultMatrix array, interval: ParameterInterval) =
    internal new(kind, value, polynomial, approximate, excluded, status, outputs) =
        ParameterCase(kind, value, polynomial, approximate, excluded, status, outputs, Unchecked.defaultof<ParameterInterval>)
    /// "general" (every real value but those of the other cases), "value" (one special value) or "roots" (the real roots
    /// of a polynomial that have no exact form). quadratic-form: "interval" or "value" only.
    member _.Kind = kind
    /// "interval": where the case holds.
    [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
    member _.Interval = interval
    /// "value": the special value, "1", "-2/3", "(1+√5)/2".
    [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
    member _.Value = value
    /// "roots": the polynomial, "k^3-k-1".
    [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
    member _.Polynomial = polynomial
    /// "roots": all its real roots, from large to small, rounded to the display precision.
    [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
    member _.Approximate = approximate
    /// "general": what the other cases take out, in their order: a Value, or a Polynomial that must not be 0.
    [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
    member _.Excluded = excluded
    member _.Status = status
    member _.Outputs = outputs

type CalculationResult internal (outputs: ResultMatrix array, steps: CalculationStep array, status: string, residual: Nullable<double>, warnings: string array,
                                 parameters: string array, cases: ParameterCase array) =
    internal new(outputs, steps, status, residual, warnings) = CalculationResult(outputs, steps, status, residual, warnings, null, null)
    internal new(outputs, steps, status, residual, warnings, parameters) = CalculationResult(outputs, steps, status, residual, warnings, parameters, null)
    member _.Outputs = outputs
    member _.Steps = steps
    member _.Status = status
    member _.RelativeResidual = residual
    member _.Warnings = warnings
    /// The parameters found in the inputs ("k"), or null, and then left out of JSON (v0.9.0). At most one; an array, so
    /// that more could follow. substitute names the one it replaced.
    [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
    member _.Parameters = parameters
    /// The cases when the result depends on the value of the parameter (Status "depends-on-parameter"): "general" first,
    /// then the special values from large to small, then the roots of polynomials. Outputs then holds only what is true
    /// for every value. Null otherwise, and then left out of JSON (v0.9.0). quadratic-form with a parameter always has
    /// cases: they cover the real line from −∞ to ∞, and a single one (then Status is its class) covers all of it.
    [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
    member _.Cases = cases

module internal Limits =
    let fail message = raise (ArgumentException(message))
    /// Checks a size against the floating-point limits, or against the fixed ones of exact mode.
    let dimensions (limits: SizeLimits) exact rows columns =
        let axis = if exact then 64 else limits.FloatAxis
        let cells = if exact then 4096L else int64 limits.FloatCells
        if rows < 1 || columns < 1 || rows > axis || columns > axis || int64 rows * int64 columns > cells then
            fail $"Dimensions exceed bounds ({axis} per axis, {cells} cells)."

    let rectangular limits exact (data: string array array) =
        if isNull data || data.Length = 0 || isNull data[0] then fail "A non-empty matrix is required."
        let columns = data[0].Length
        dimensions limits exact data.Length columns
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

    // Outputs (v1.0): a negative zero is written 0 (+ 0.0 turns −0 into 0 and changes nothing else); every
    // floating-point result, step, report and export goes through these two.
    let display precision (value: double) = (value + 0.0).ToString($"G{precision}", invariant)
    let roundTrip (value: double) = (value + 0.0).ToString("R", invariant)
    /// An input value read back as text (a cell's expression): −0 stays −0, so the calculation sees what was typed.
    let roundTripInput (value: double) = value.ToString("R", invariant)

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
                steps.Add(CalculationStep(message, snapshot, kind, row, sourceRow, column, factor, split, StepDetail.Empty))
            elif not truncated then
                truncated <- true
                warnings.Add("Step limit reached (256 cells per snapshot, 150 snapshots).")
    /// A v0.5.0 step with its structured detail (ReadBasis, CofactorCell, CofactorTerm, ReplaceColumn).
    member internal _.RecordDetail(message: string, data: 'T[,], kind: StepKind, row: int, column: int, factor: string,
                                   split: int, detail: StepDetail) =
        token.ThrowIfCancellationRequested()
        if enabled then
            if data.Length <= 256 && steps.Count < 150 then
                let snapshot = Limits.output "step" field.Format field.Pretty data
                steps.Add(CalculationStep(message, snapshot, kind, row, 0, column, factor, split, detail))
            elif not truncated then
                truncated <- true
                warnings.Add("Step limit reached (256 cells per snapshot, 150 snapshots).")
