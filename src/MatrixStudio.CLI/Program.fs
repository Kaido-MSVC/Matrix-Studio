module MatrixStudio.Cli.Program

open System
open System.Collections.Generic
open System.Globalization
open System.IO
open System.Text
open System.Text.Json
open System.Threading
open MatrixStudio.Core

/// "Matrix Studio v0.3.0": the version comes from Directory.Build.props through the assembly.
let private title =
    let version = Reflection.Assembly.GetExecutingAssembly().GetName().Version
    sprintf "Matrix Studio v%d.%d.%d" version.Major version.Minor version.Build

let private help () =
    printfn "%s" title
    printfn "Usage"
    printfn "  matrixstudio-cli <operation> [--input A.csv | --a A.csv] [--b B.csv]"
    printfn "  matrixstudio-cli <operation> --batch jobs.json"
    printfn "  matrixstudio-cli --help | --version"
    printfn "Operations"
    printfn "  %s" (String.concat ", " MatrixEngine.Operations)
    printfn "Options"
    printfn "  --mode float|exact   --precision 1..17   --tolerance 1e-16..0.1"
    printfn "  --scalar N|EXPR   --exponent N   --rows N   --columns N"
    printfn "  --scalar also takes an expression; quote it, e.g. --scalar \"2pi\" or --scalar \"-1/3\"."
    printfn "  Expressions: + - * / ^ ( ), implicit multiplication (2pi), repeating decimals 0.(3),"
    printfn "  pi e deg sin cos tan asin acos atan sinh cosh tanh sqrt cbrt exp ln log abs (radians)."
    printfn "  Exact mode allows only rational arithmetic, integer powers and abs."
    printfn "  --exact-format fraction|repeating   exact-mode TXT and latex output (and reports) only:"
    printfn "  repeating shows 7/3 as 2.(3) (up to 100 digits after the point, otherwise the fraction)."
    printfn "  CSV, TSV and JSON always keep fractions. Default: fraction."
    printfn "  --min N   --max N   --seed N   --steps   --report"
    printfn "  --max-dim N   floating point: accept up to N rows, N columns and N x N cells (1 to 10000;"
    printfn "  default 2000, so 2000 x 2000). The app stops at 2,000 per axis and 1,000,000 cells. Exact"
    printfn "  mode, char-poly, cofactors and subspaces keep their own limits."
    printfn "  --yes   start without asking. A floating-point calculation estimated at more than 60 seconds"
    printfn "  or half of the available memory asks first; with --batch or redirected input it is not run"
    printfn "  (exit code 2; the other jobs of a batch still run) unless --yes is given. --max-dim and"
    printfn "  --yes always print the estimate. Sizes the app also takes never ask without --max-dim."
    printfn "  The estimate looks only at the size: matrix-exp of a matrix with a large norm takes longer."
    printfn "  --format txt|csv|tsv|json|latex   --output PATH   --force"
    printfn "  latex writes an amsmath snippet (every output, named, e.g. L = ...); matrices over"
    printfn "  20 rows or 10 columns are shortened with \\cdots, \\vdots and \\ddots. Floating-point"
    printfn "  values use --precision; --exact-format repeating writes 2.\\overline{3}."
    printfn "  --latex-env bmatrix|pmatrix (default bmatrix)   --latex-document  a complete .tex file."
    printfn "  Both apply to --format latex only and are ignored otherwise."
    printfn "  --report (or --steps, which adds the calculation steps) writes a report: TXT, JSON or latex."
    printfn "  A latex report is a complete .tex file: inputs, each step as its own paragraph with the"
    printfn "  matrix in full (augmented [A | B] with a bar), result and warnings; it raises MaxMatrixCols"
    printfn "  for wide steps. --latex-env and --exact-format repeating apply; --latex-document is implied."
    printfn "  Documents and reports of quadratic-form, min-poly, jordan, power-formula, matrix-exp, ldlt,"
    printfn "  orth-diag and projection-matrix, and of the exact modes under Orthogonality below, set"
    printfn "  matrices wider than the page in smaller type, or scaled (with graphicx). A wide approximate J"
    printfn "  of jordan names its eigenvalues by their row of λ instead."
    printfn "  --batch takes up to 100 JSON objects with optional a, b and output paths."
    printfn "  Batch-relative paths resolve from the batch file. Paths without output write to stdout."
    printfn "Expressions in files and one parameter"
    printfn "  A cell of a matrix file may be a number or an expression; in text files separated by spaces"
    printfn "  it cannot contain spaces."
    printfn "  Exact mode: cells may contain one parameter, a letter (not e, i, l or o; case is ignored) or λ,"
    printfn "  as a polynomial of degree up to 4: k^2-1, (k+1)/2, 2k(k-3). A and B up to 8 x 8. pi is always π;"
    printfn "  write p*q between two letters. Only one parameter is allowed in A, B and --scalar together;"
    printfn "  char-poly does not take λ. Supported by %s." (MatrixEngine.Operations |> Array.filter MatrixEngine.SupportsParameter |> String.concat ", ")
    printfn "  Other operations, and floating point, refuse a parameter. substitute --scalar N|EXPR puts a"
    printfn "  number in place of the parameter of A."
    printfn "  When the result depends on the parameter the status is depends-on-parameter, and each case is"
    printfn "  listed with its condition (json: Cases): k ≠ 1, k ≠ -2, then k = 1 and k = -2. Values without an"
    printfn "  exact form are given by their polynomial and decimals (≈). Results go up to degree 64."
    printfn "  quadratic-form with a parameter: up to 6 x 6. It divides the real line into intervals and"
    printfn "  single values, without D, P, inertia and signature. The ends must be rational or a + b√d;"
    printfn "  otherwise it writes \"Not supported: ...\" and no result, with exit code 4."
    printfn "  latex documents and reports set a matrix with a parameter that is too wide in blocks of columns."
    printfn "Subspaces"
    printfn "  subspaces, null-space, independence, span, basis, extend-basis, coordinates and"
    printfn "  change-of-basis take vectors as the columns of A (one vector per column)."
    printfn "  span: B is the vector v (one column); coordinates: A is the basis, B the vector v;"
    printfn "  change-of-basis: A is the basis B and B the basis C (both n x n), giving P with"
    printfn "  [x]_C = P [x]_B. subspaces writes rank, nullity, C(A), R(A) (one vector per row), N(A)"
    printfn "  and N(A^T); an empty basis is left out. independence writes the rank and, when the vectors"
    printfn "  are dependent, the coefficients. Results with several outputs use txt, json or latex."
    printfn "  --integer-basis   exact mode: N(A), N(A^T), R(A), dependence coefficients and the eigenvectors"
    printfn "  of eigen (the chains of jordan) as integer vectors; also the eigenvectors that orth-diag and"
    printfn "  svd start from, so V of orth-diag can change by a factor (Q, U and V^T do not)."
    printfn "  Floating point checks the elimination rank against the singular values (--tolerance);"
    printfn "  subspaces and extend-basis accept up to 1,000 rows and columns."
    printfn "Cofactors and Cramer's rule"
    printfn "  minor --entry I,J writes M[I,J] and C[I,J] (row and column from 1; default 1,1)."
    printfn "  cofactor-matrix and adjugate take any square A (rank n - 1 and lower included)."
    printfn "  cofactor-expansion --expand row:I | column:J (default row:1) writes det(A) and the terms"
    printfn "  a_ij C_ij. cramer: B is the right-hand side b (one column); det(A) must be non-zero;"
    printfn "  writes det(A), det(A_i) and the solution. Floating point: up to 64 x 64, determinants by"
    printfn "  LU, unstable for ill-conditioned matrices (use exact mode for exact values)."
    printfn "  determinant, floating point: out of range only when det(A) itself is: above it, exit code 4;"
    printfn "  below the normal range, 0 or a subnormal value with a warning."
    printfn "LU decomposition"
    printfn "  lu writes P, L and U with PA = LU. Floating point: square A, partial pivoting. Exact mode:"
    printfn "  any m x n A, the first non-zero entry as pivot, so P can differ from floating point."
    printfn "Eigenvalues and the characteristic polynomial"
    printfn "  char-poly writes p(λ) = det(λI - A): its coefficients from λ^n down to the constant; TXT adds"
    printfn "  the line p(λ) = ... . Square A up to 64 x 64 in both modes; floating-point coefficients are"
    printfn "  unreliable for large or ill-conditioned matrices (use exact mode for exact values)."
    printfn "  eigen --mode exact: square A up to 32 x 32. Writes p(λ); the distinct eigenvalues λ (real ones"
    printfn "  from largest to smallest, then complex ones); their algebraic and geometric multiplicities alg"
    printfn "  and geo; an eigenspace basis E1, E2, ... for each; and P and D with A = P D P^-1 when A is"
    printfn "  diagonalizable. Rational values and square roots (a + b√d, also complex) are exact. Factors"
    printfn "  q1(λ), ... of degree 3 or more have their roots in λ≈ as decimals with proven digits only,"
    printfn "  without eigenvectors. The status is diagonalizable, diagonalizable-complex (over C only) or"
    printfn "  not-diagonalizable. --integer-basis scales each eigenvector to integers."
    printfn "  Floating-point eigen is unchanged: λ and V, any size."
    printfn "  min-poly (--mode exact only): square A up to 32 x 32. Writes the minimal polynomial m(λ), the"
    printfn "  monic polynomial of lowest degree with m(A) = 0, and p(λ); TXT adds m(λ) as a product. The"
    printfn "  status is that of eigen: A is diagonalizable (over C) when m(λ) has no repeated root."
    printfn "  jordan (--mode exact only): square A up to 32 x 32. Writes the eigenvalues λ with alg and geo, as"
    printfn "  eigen does; blocks, one row of Jordan block sizes for each λ (from large to small, filled up"
    printfn "  with 0); J with upper Jordan blocks (ones above the diagonal) and P with A = P J P^-1, whose"
    printfn "  columns are the Jordan chains ..., N^2 v, N v, v. Eigenvalues without an exact form follow in λ as decimals (≈):"
    printfn "  their block sizes are still exact, but P is left out; J too when a repeated factor of degree 4"
    printfn "  or more may factor further and A is not diagonalizable because of it. --integer-basis multiplies each chain by one number."
    printfn "Powers and the exponential of a matrix"
    printfn "  power-formula (--mode exact only): square A up to 32 x 32. Writes A^k for a symbolic k, such as"
    printfn "  A^k = 3^k G1 + C(k,1) 3^(k-1) N1 + 1^k G2, the eigenvalues λ, the projections G1, G2, ... onto"
    printfn "  their generalized eigenspaces and the nilpotent parts N1 = (A - λ1 I) G1, ... (left out when"
    printfn "  0). C(k,j) is the binomial coefficient. For a fixed k use power --exponent N."
    printfn "  matrix-exp --mode exact: square A up to 32 x 32. A nilpotent A gives the rational matrix e^A;"
    printfn "  any other A a formula with λ, G1, ..., N1, ... as above. A complex pair a ± bi is written as"
    printfn "  e^a (cos(b) X1 - sin(b) Y1) with rational X1 and Y1. Both need eigenvalues with an exact form"
    printfn "  (see eigen); formulas use txt, json or latex. TXT and latex write the matrices of a complex"
    printfn "  conjugate as G2 = conj(G1); json has them all."
    printfn "  Floating-point matrix-exp: scaling and squaring with a Pade approximant, any size. No steps."
    printfn "Quadratic forms"
    printfn "  quadratic-form studies q(x) = x^T A x for a square A; a non-symmetric A is replaced by"
    printfn "  (A + A^T)/2, with a warning. The status is positive-definite, positive-semidefinite,"
    printfn "  negative-definite, negative-semidefinite, indefinite or zero (A = 0). Writes inertia (the"
    printfn "  numbers of positive, negative and zero coefficients) and signature (positive - negative)."
    printfn "  --mode exact, up to 64 x 64: also the leading principal minors Δ, the coefficients D of the"
    printfn "  standard form q = d_1 y_1^2 + ... + d_n y_n^2 and P with x = P y (P^T A P = diag(D)); TXT adds"
    printfn "  the line q = ... . The normal form has the signs of D only: z_i = sqrt(|d_i|) y_i."
    printfn "  Floating point: also the eigenvalues λ; |λ| up to --tolerance times the largest |λ| counts as"
    printfn "  zero, so a semidefinite result depends on it (use exact mode for a proven one). No steps."
    printfn "Orthogonality, least squares and symmetric matrices"
    printfn "  Exact mode writes square roots in lowest terms, such as 2√3/3 or (1+√5)/2; every result is"
    printfn "  checked exactly. Up to 32 rows and columns: qr, orthogonalize, cholesky, svd, orth-diag; up to"
    printfn "  64: least-squares, pinv, projection-matrix, ldlt and the vector operations (not angle). Steps"
    printfn "  up to 16 x 16, in exact mode; none for the vector operations."
    printfn "  qr, orthogonalize --mode exact: Gram-Schmidt on the columns of A. Dependent columns are"
    printfn "  skipped (with a warning), so Q is m x r and R is r x n with positive pivots ‖v_k‖; also the"
    printfn "  rational V before normalizing and the squared lengths ‖v‖². Floating-point qr is unchanged:"
    printfn "  a full Q, and its signs can differ."
    printfn "  least-squares --mode exact: the solution of A^T A x = A^T b with the smallest norm, the"
    printfn "  projection p = A x, the error e = b - p and ‖e‖². pinv --mode exact: the rational A^+."
    printfn "  projection-matrix writes P, the projection onto the column space of A, for any A."
    printfn "  ldlt (--mode exact only): symmetric A; P, L and D with P^T A P = L D L^T. Rows and columns are"
    printfn "  swapped together only where a zero pivot needs it. Some matrices have no such form, e.g."
    printfn "  [[0,1],[1,0]]; quadratic-form handles those. cholesky --mode exact: A = L L^T for a symmetric"
    printfn "  positive-definite A; otherwise the message says what A is."
    printfn "  orth-diag: symmetric A; Q and D with A = Q D Q^T. Exact mode gives the most it can write"
    printfn "  exactly: Q and D; or orthogonal columns V with ‖v‖² and D (A V = V D); or only the eigenvalues"
    printfn "  λ, alg and λ≈, with a warning. Floating point always gives Q and D."
    printfn "  svd --mode exact: U, Σ and V^T (U and V square) when every σ² is rational; otherwise only σ²,"
    printfn "  the eigenvalues of A^T A, with a warning. Floating point always gives U, Σ and V^T."
    printfn "Exit codes 0 success, 2 usage (or a large calculation not confirmed), 3 input/output,"
    printfn "4 calculation (also: not supported, past a limit, needs exact mode, not enough memory),"
    printfn "130 cancellation."

/// Columns a character takes in a console: 2 for East Asian wide and full-width forms.
let private columnWidth (c: char) =
    let code = int c
    if (code >= 0x1100 && code <= 0x115F) || (code >= 0x2E80 && code <= 0xA4CF) || (code >= 0xAC00 && code <= 0xD7A3)
       || (code >= 0xF900 && code <= 0xFAFF) || (code >= 0xFE30 && code <= 0xFE4F) || (code >= 0xFF00 && code <= 0xFF60)
       || (code >= 0xFFE0 && code <= 0xFFE6) then 2
    else 1

/// Prints an error; for an expression error also the input with a caret line under the faulty span.
let private printError (error: exn) =
    eprintfn "%s" error.Message
    match error.InnerException with
    | :? ExpressionException as detail when not (isNull detail.Text) && detail.Text.Length <= 200 ->
        let text = String(detail.Text.ToCharArray() |> Array.map (fun c -> if Char.IsControl c then ' ' else c))
        let position = min detail.Error.Position text.Length
        let padding = text.Substring(0, position) |> Seq.sumBy columnWidth
        let span = text.Substring(position, min detail.Error.Length (text.Length - position)) |> Seq.sumBy columnWidth
        eprintfn "  %s" text
        eprintfn "  %s%s" (String(' ', padding)) (String('^', max 1 span))
    | _ -> ()

let private parseArguments (args: string array) =
    let flags = set ["--steps"; "--report"; "--force"; "--latex-document"; "--integer-basis"; "--yes"]
    let values = set ["--input"; "--a"; "--b"; "--mode"; "--precision"; "--tolerance"; "--scalar"; "--exponent"; "--rows"; "--columns"; "--min"; "--max"; "--seed"; "--format"; "--output"; "--batch"; "--exact-format"; "--latex-env"; "--entry"; "--expand"; "--max-dim"]
    let options = Dictionary<string,string>(StringComparer.Ordinal)
    let mutable index = 0
    while index < args.Length do
        let key = args[index]
        if not (flags.Contains key || values.Contains key) || options.ContainsKey key then
            invalidArg "options" $"Unknown or duplicate option '{key}'."
        if flags.Contains key then
            options.Add(key, "")
            index <- index + 1
        else
            if index+1 = args.Length || args[index+1].StartsWith("--", StringComparison.Ordinal) then
                invalidArg "options" $"Missing value for '{key}'."
            options.Add(key, args[index+1])
            index <- index + 2
    options

/// The user did not agree to a large calculation, or nobody could be asked: exit code 2.
exception private NotConfirmed

/// The largest --max-dim, and its default. The default holds 2000 × 2000; the GUI keeps SizeLimits.Default.
let private largestAxis, defaultAxis = 10_000, 2_000

/// A file or an output of so many cells may take 64 bytes for each, and never less than 32 MiB.
let private bytesFor (cells: int64) = max SizeLimits.Default.FileBytes (64L * cells)

/// Whether memory ran out, also inside Math.NET's parallel loops.
let private isOutOfMemory (error: exn) =
    match error with
    | :? OutOfMemoryException -> true
    | :? AggregateException as several -> several.Flatten().InnerExceptions |> Seq.exists (fun e -> e :? OutOfMemoryException)
    | _ -> false

/// run with the operations that have a floating-point mode; tests pass their own rule.
let runWith (supportsFloat: string -> bool) (operation: string) (options: Dictionary<string,string>) (token: CancellationToken) =
    let get key fallback =
        match options.TryGetValue key with
        | true, v -> v
        | _ -> fallback
    let has key = options.ContainsKey key
    let culture = CultureInfo.InvariantCulture
    let intOption key fallback =
        match Int32.TryParse(get key fallback, NumberStyles.Integer, culture) with
        | true, value -> value
        | _ -> invalidArg key "Expected an integer."
    let realOption key fallback =
        match Double.TryParse(get key fallback, NumberStyles.Float, culture) with
        | true, value when Double.IsFinite value -> value
        | _ -> invalidArg key "Expected a finite number."
    if has "--input" && has "--a" then invalidArg "options" "Specify only one of --input and --a."
    if has "--batch" && (has "--input" || has "--a" || has "--b" || has "--output") then
        invalidArg "--batch" "Set a, b and output in each batch job."
    let mode =
        match get "--mode" "float" with
        | "float" -> ArithmeticMode.Float
        | "exact" -> ArithmeticMode.Exact
        | _ -> invalidArg "--mode" "Expected float or exact."
    let format = (get "--format" "txt").ToLowerInvariant()
    if not (Array.contains format [|"txt";"csv";"tsv";"json";"latex"|]) then invalidArg "--format" "Unknown output format."
    // Only text and LaTeX output show repeating decimals; CSV, TSV and JSON keep fractions so they can be read back.
    let repeating =
        match get "--exact-format" "fraction" with
        | "fraction" -> false
        | "repeating" -> mode = ArithmeticMode.Exact && (format = "txt" || format = "latex")
        | _ -> invalidArg "--exact-format" "Expected fraction or repeating."
    // Like --exact-format, the LaTeX options only shape LaTeX output; their values are checked in any case.
    let latex =
        LatexOptions(RepeatingDecimals = repeating,
                     Environment =
                         (match get "--latex-env" "bmatrix" with
                          | "bmatrix" -> LatexEnvironment.BMatrix
                          | "pmatrix" -> LatexEnvironment.PMatrix
                          | _ -> invalidArg "--latex-env" "Expected bmatrix or pmatrix."))
    let report = has "--report" || has "--steps"
    if report && (format = "csv" || format = "tsv") then invalidArg "--format" "Reports use TXT, JSON or LaTeX."
    let precision = intOption "--precision" "10"
    let tolerance = realOption "--tolerance" "1e-12"
    let scalar = get "--scalar" "1"
    let exponent = intOption "--exponent" "2"
    let rows = intOption "--rows" "3"
    let columns = intOption "--columns" "3"
    let minValue = realOption "--min" "0"
    let maxValue = realOption "--max" "1"
    let seed = if has "--seed" then Nullable(intOption "--seed" "0") else Nullable()
    let axis = intOption "--max-dim" (string defaultAxis)
    if axis < 1 || axis > largestAxis then invalidArg "--max-dim" $"Expected a size from 1 to {largestAxis}."
    // Exact mode has its own limits in Core (64 × 64), so its files keep those of v0.6.0.
    let limits =
        if mode = ArithmeticMode.Exact then SizeLimits.Default
        else SizeLimits(axis, axis * axis, SizeLimits.Default.SubspaceAxis, bytesFor (int64 axis * int64 axis))
    let limitHint = if mode = ArithmeticMode.Exact || axis = largestAxis then "" else "; use --max-dim"
    /// One estimate for all inputs of a calculation, and at most one question, before anything large is loaded.
    let confirm (a: MatrixSource) (b: MatrixSource) =
        let size (source: MatrixSource) = if isNull source then struct (0, 0) else struct (source.Rows, source.Columns)
        if mode = ArithmeticMode.Float then
            let dimensions = rows, columns
            let problem = Estimate.sizeProblem operation dimensions (size a) (size b) limits
            let loadable (source: MatrixSource) = isNull source || int64 source.Rows * int64 source.Columns <= int64 SizeLimits.Default.FloatCells
            if not (isNull problem) then
                // It fails whatever the numbers are. Files v0.6.0 could read are still read first, so that a bad
                // cell is reported before the sizes; larger ones are not loaded for nothing.
                if not (loadable a && loadable b) then raise (ArgumentException problem)
            else
                let known = not (has "--max-dim") && Estimate.isWithinDefaults operation dimensions (size a) (size b)
                if not known || has "--yes" then
                    let cost = Estimate.cost operation exponent dimensions (size a) (size b)
                    let available = lazy (Estimate.availableBytes ())
                    let large = Estimate.needsConsent cost available.Force
                    if large || has "--max-dim" || has "--yes" then eprintfn "%s" (Estimate.describe cost (available.Force()))
                    if large && not (has "--yes") then
                        if has "--batch" || Console.IsInputRedirected then
                            eprintfn "This calculation is large; add --yes to run it without asking."
                            raise NotConfirmed
                        eprintf "Continue? [y/N] "
                        let answer = Console.ReadLine()
                        token.ThrowIfCancellationRequested()
                        if isNull answer || not (Array.contains (answer.Trim().ToLowerInvariant()) [| "y"; "yes" |]) then raise NotConfirmed
    // --entry I,J (minor) and --expand row:I | column:J (cofactor-expansion), 1-based; the range is Core's to check.
    let positive key (text: string) =
        match Int32.TryParse(text, NumberStyles.None, culture) with
        | true, value -> value
        | _ -> invalidArg key "Expected a positive integer."
    let minorRow, minorColumn =
        if not (has "--entry") then 1, 1
        else
            match (get "--entry" "").Split(',') with
            | [| i; j |] -> positive "--entry" i, positive "--entry" j
            | _ -> invalidArg "--entry" "Expected I,J (row and column, from 1)."
    let alongColumn, expansionIndex =
        if not (has "--expand") then false, 1
        else
            match (get "--expand" "").Split(':') with
            | [| "row"; i |] -> false, positive "--expand" i
            | [| "column"; j |] -> true, positive "--expand" j
            | _ -> invalidArg "--expand" "Expected row:I or column:J (from 1)."
    // Without a value 1 would be put in silently (the default of --scalar).
    if operation = "substitute" && not (has "--scalar") then invalidArg "--scalar" "substitute needs the value of the parameter, e.g. --scalar 2."
    let requiresA, requiresB = MatrixEngine.RequiresA(operation), MatrixEngine.RequiresB(operation)
    let comparePath path1 path2 =
        String.Equals(Path.GetFullPath(path1), Path.GetFullPath(path2), StringComparison.OrdinalIgnoreCase)
    let jobs =
        if has "--batch" then
            let path = get "--batch" ""
            let directory = Path.GetDirectoryName(Path.GetFullPath(path))
            use doc = JsonDocument.Parse(MatrixFiles.ReadText path, JsonDocumentOptions(MaxDepth = 4))
            let root = doc.RootElement
            if root.ValueKind <> JsonValueKind.Array || root.GetArrayLength() < 1 || root.GetArrayLength() > 100 then
                invalidArg "--batch" "Expected an array of one to 100 jobs."
            [| for job in root.EnumerateArray() do
                   if job.ValueKind <> JsonValueKind.Object then invalidArg "--batch" "Expected a JSON object."
                   let read key =
                       // A property name can have such an escape too; it is compared as text.
                       let found =
                           try job.TryGetProperty(key: string)
                           with :? InvalidOperationException as error ->
                               raise (InvalidDataException("A property name in the batch file is not valid Unicode text.", error))
                       match found with
                       | true, value when value.ValueKind = JsonValueKind.String ->
                           // An unpaired surrogate escape ("\ud800") is valid JSON but no text: bad file content, exit
                           // code 3, instead of an unhandled exception (v0.8.0).
                           let text =
                               try value.GetString()
                               with :? InvalidOperationException as error ->
                                   raise (InvalidDataException($"The batch path for {key} is not valid Unicode text.", error))
                           Path.GetFullPath(text, directory)
                       | true, _ -> invalidArg "--batch" $"Expected a path string for {key}."
                       | _ -> ""
                   yield read "a", read "b", read "output" |]
        else [| get "--a" (get "--input" ""), get "--b" "", get "--output" "" |]
    let allInputs =
        Array.append [|get "--batch" ""|] (jobs |> Array.collect (fun (a,b,_) -> [|a;b|]))
        |> Array.filter (fun p -> p <> "")
    let destinations = HashSet<string>(StringComparer.OrdinalIgnoreCase)
    for ap,bp,op in jobs do
        if requiresA && ap = "" then invalidArg "--a" "This operation requires input A."
        if requiresB && bp = "" then invalidArg "--b" "This operation requires input B."
        if op <> "" && ((allInputs |> Array.exists (comparePath op)) || not (destinations.Add(Path.GetFullPath op))) then
            invalidArg "--output" "The output must differ from all inputs and other outputs."
    let mutable code = 0
    // Refused before any file is opened, so a large one is neither counted nor asked about (v0.7.0).
    let refused = mode = ArithmeticMode.Float && not (supportsFloat operation)
    if refused then
        eprintfn "This operation requires exact mode."
        code <- 4
    let writeOutput path maxBytes (write: TextWriter -> unit) =
        if not (has "--force") then MatrixFiles.WriteTo(path, false, maxBytes, write)
        else
            // Hold Windows file handles without delete sharing so an alternate
            // path cannot replace any input while exporting a batch.
            let protectedInputs = ResizeArray<FileStream>()
            try
                for input in allInputs |> Array.distinct do
                    if File.Exists input then
                        protectedInputs.Add(File.Open(input, FileMode.Open, FileAccess.Read, FileShare.Read))
                MatrixFiles.WriteTo(path, true, maxBytes, write)
            finally
                for stream in protectedInputs do stream.Dispose()
    for ap,bp,op in (if refused then [||] else jobs) do
        token.ThrowIfCancellationRequested()
        try
            let a, b =
                // Both files are counted first, then the calculation is estimated once, and only then are they read.
                let file (action: unit -> 'T) =
                    try action ()
                    with :? ArgumentException as error -> raise (InvalidDataException(error.Message, error))
                let scan path = if path = "" then null else file (fun () -> MatrixFiles.Open(path, limits, limitHint, token))
                let read (source: MatrixSource) = if isNull source then [||] else file (fun () -> source.Read token)
                use sourceA = scan ap
                use sourceB = scan bp
                confirm sourceA sourceB
                read sourceA, read sourceB
            let request =
                CalculationRequest(Operation = operation, Mode = mode, A = a, B = b, Limits = limits, Precision = precision,
                    Tolerance = tolerance, Scalar = scalar, Exponent = exponent, Rows = rows, Columns = columns,
                    Minimum = minValue, Maximum = maxValue, Seed = seed, ShowSteps = has "--steps",
                    IntegerBasis = has "--integer-basis", MinorRow = minorRow, MinorColumn = minorColumn,
                    ExpandAlongColumn = alongColumn, ExpansionIndex = expansionIndex)
            let result =
                // v0.9.0: only a calculation with a parameter that is not done after two seconds says so, once.
                let notify _ =
                    let seconds = MatrixEngine.EstimateParameterSeconds request
                    if seconds.HasValue then
                        let expected = if seconds.Value >= 3.0 then $" (estimated: about {Math.Round seconds.Value} s)" else ""
                        eprintfn "Still calculating%s; Ctrl+C cancels." expected
                use _ = new Timer(TimerCallback notify, null, 2000, Timeout.Infinite)
                MatrixEngine.Calculate(request, token)
            // What fails for this result fails here, before the status is printed; the text itself is streamed below.
            let write: TextWriter -> unit =
                if format = "latex" then
                    let text =
                        if report then LatexFormat.Report(request, result, latex, token)
                        elif has "--latex-document" then LatexFormat.Document(result, operation, mode, latex)
                        else LatexFormat.Result(result, operation, mode, latex)
                    fun writer -> writer.Write text
                elif report || result.Outputs.Length <> 1 || not (isNull result.Cases) then
                    // Without --report a result that is not one matrix is still written as a report (TXT or JSON).
                    if format = "csv" || format = "tsv" then
                        if not (isNull result.Cases) then
                            raise (InvalidOperationException(
                                $"This result has {result.Cases.Length} cases, one for each kind of parameter value; CSV and TSV hold one matrix. Use --format txt, json or latex."))
                        raise (InvalidOperationException(
                            $"This result has {result.Outputs.Length} output matrices; CSV and TSV hold one. Use --format txt, json or latex."))
                    fun writer -> MatrixFiles.FormatReportTo(writer, result, format, repeating)
                else
                    let item = result.Outputs[0]
                    let display =
                        if not repeating then item.Display
                        else item.Display |> Array.map (Array.map (fun cell -> ExactFormat.ToRepeating(cell, ExactFormat.DefaultMaxDigits)))
                    fun writer ->
                        MatrixFiles.FormatTo(writer, (if format = "txt" then display else item.Cells), format)
                        // char-poly: the coefficients, then p(λ) as a polynomial (TXT only; v0.6.0).
                        if format = "txt" && MatrixFiles.IsPolynomialOutput item then
                            writer.Write Environment.NewLine
                            writer.Write $"{item.Name} = {ExactFormat.Polynomial(display[0], false)}"
                            // With a parameter also as a product (v0.9.0).
                            if not (isNull item.Factors) then writer.Write(" = " + ExactFormat.Factored(item.Factors, false, repeating))
                        // A determinant with a parameter: the expanded polynomial, then the product (TXT only; v0.9.0).
                        if format = "txt" && not (isNull (ExactFormat.FactoredDeterminant item)) then
                            writer.Write Environment.NewLine
                            writer.Write(ExactFormat.FactoredDeterminant item)
            if not report then
                if result.Status <> "" then eprintfn "%s" result.Status
                if not (isNull result.Parameters) then eprintfn "parameter %s" result.Parameters[0]
                for warning in result.Warnings do eprintfn "Warning: %s" warning
                if result.RelativeResidual.HasValue then eprintfn "Relative residual = %.4g" result.RelativeResidual.Value
            if op = "" then
                // Console.Out writes through after every call; a large result goes out in blocks instead.
                use writer = new StreamWriter(Console.OpenStandardOutput(), UTF8Encoding(false), 65536)
                write writer
                writer.WriteLine()
            else
                // Reports hold Cells and Display, so each cell counts twice; A and B are in a LaTeX report too.
                let cells (matrix: string array array) = matrix |> Array.sumBy (fun row -> int64 row.Length)
                let written =
                    cells a + cells b + 2L * (result.Outputs |> Array.sumBy (fun output -> cells output.Cells))
                    + 2L * (result.Steps |> Array.sumBy (fun step -> cells step.Snapshot.Cells))
                writeOutput op (max limits.FileBytes (bytesFor written)) write
        with
        // As after any other error, the remaining jobs of a batch still run.
        | NotConfirmed -> code <- max code 2
        | e when isOutOfMemory e ->
            eprintfn "There is not enough memory for this calculation."
            code <- max code 4
        // InvalidDataException (bad file content) is not an IOException: list it, or it escapes as a crash.
        | :? IOException | :? InvalidDataException | :? UnauthorizedAccessException | :? JsonException | :? DecoderFallbackException as e ->
            eprintfn "%s" e.Message
            code <- max code 3
        | :? ArgumentException | :? ArithmeticException | :? InvalidOperationException as e ->
            printError e
            code <- max code 4
    code

[<EntryPoint>]
let main args =
    Console.InputEncoding <- UTF8Encoding(false)
    Console.OutputEncoding <- UTF8Encoding(false)
    use cancel = new CancellationTokenSource()
    Console.CancelKeyPress.Add(fun args -> args.Cancel <- true; cancel.Cancel())
    try
        match args with
        | [||] | [|"--help"|] -> help (); 0
        | [|"--version"|] -> printfn "%s" title; 0
        | _ when args.Length = 2 && args[1] = "--help" && Array.contains args[0] MatrixEngine.Operations -> help (); 0
        | _ when Array.contains args[0] MatrixEngine.Operations -> runWith MatrixEngine.SupportsFloat args[0] (parseArguments args[1..]) cancel.Token
        | _ -> invalidArg "operation" "Unknown operation. Run --help for usage."
    with
    | :? OperationCanceledException -> 130
    | :? IOException | :? InvalidDataException | :? UnauthorizedAccessException | :? JsonException | :? DecoderFallbackException as e -> eprintfn "%s" e.Message; 3
    | :? ArgumentException as e -> eprintfn "%s" e.Message; 2
