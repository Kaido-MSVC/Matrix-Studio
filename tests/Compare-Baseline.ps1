[CmdletBinding()]
param(
    # The CLI that writes the outputs (a v0.4.0 Portable CLI for the baseline, a new build to compare).
    [Parameter(Mandatory)][string]$Cli,
    # A new, empty directory for the inputs, the outputs and SHA256SUMS.txt.
    [Parameter(Mandatory)][string]$OutputDirectory,
    # Optional: a directory written earlier by this script (the baseline). Every output must have the same SHA-256.
    [string]$Baseline,
    # With -Baseline: a file whose SHA-256 differs still counts as the same when the only difference is the product
    # version in "Matrix Studio X.Y.Z" (the LaTeX comment line). Both files are read byte for byte (Latin-1), the
    # versions replaced by one marker, and the rest compared exactly.
    [switch]$NormalizeVersion
)

# Regression baseline for v0.5.0: existing operations must keep their outputs, steps and reports byte for byte.
#   - the 60 exact outputs of v0.4.0 (integers, fractions and Hilbert of order 8, 16, 32 and 64; inverse,
#     determinant, rank, REF and RREF; CSV), from the same seeded inputs as tests/Measure-Inverse.ps1;
#   - the step reports of v0.4.0 stage 6 (TXT and JSON, 15 cases, one TXT with repeating decimals), plus each
#     case as a LaTeX report and as a LaTeX snippet;
#   - floating-point LU (a matrix without and one with row swaps): TXT, JSON, LaTeX snippet and document, reports;
#   - since v0.6.0: the v0.5.0 operations in both modes with steps (TXT, JSON, LaTeX) and floating-point eigen;
#   - since v0.7.0: the v0.6.0 char-poly (both modes) and exact eigen, and power in both modes;
#   - since v0.8.0: the floating-point operations that get an exact mode (QR, orthogonalize, SVD, pseudoinverse,
#     Cholesky, least squares, vectors) and the v0.7.0 operations (quadratic-form, min-poly, jordan, power-formula,
#     matrix-exp);
#   - since v0.9.0: the v0.8.0 operations and exact modes, the exact operations that will take a parameter, and every
#     spelling of a number that v0.8.0 imports from CSV, TSV, JSON and plain text.
# Each output is a file; the CLI's error stream and exit code go to <name>.stderr.txt. Run it once with the
# baseline CLI, then with the new CLI and -Baseline pointing at the first directory.
$ErrorActionPreference = 'Stop'
$destination = [IO.Path]::GetFullPath($OutputDirectory)
if (Test-Path -LiteralPath $destination) { throw "Use a new output directory." }
$null = New-Item -ItemType Directory $destination
$inputs = Join-Path $destination 'inputs'
$outputs = Join-Path $destination 'outputs'
$null = New-Item -ItemType Directory $inputs, $outputs
$exe = (Resolve-Path -LiteralPath $Cli).Path

function Write-Matrix([string]$Path, [int]$Order, [scriptblock]$Cell) {
    $writer = [IO.StreamWriter]::new($Path)
    try {
        $row = [string[]]::new($Order)
        for ($r = 0; $r -lt $Order; $r++) {
            for ($c = 0; $c -lt $Order; $c++) { $row[$c] = & $Cell $r $c }
            $writer.WriteLine([string]::Join(',', $row))
        }
    }
    finally { $writer.Dispose() }
}

function Write-Text([string]$Name, [string[]]$Lines) {
    [IO.File]::WriteAllLines((Join-Path $inputs $Name), $Lines)
}

# Inputs: fixed seeds and fixed text, so every run writes the same files.
$rng = [Random]::new(20261205)
foreach ($order in 8, 16, 32, 64) {
    Write-Matrix (Join-Path $inputs "int-$order.csv") $order { param($r, $c) [string]$rng.Next(-99, 100) }
    Write-Matrix (Join-Path $inputs "fraction-$order.csv") $order { param($r, $c) "$($rng.Next(-99, 100))/$($rng.Next(1, 13))" }
    Write-Matrix (Join-Path $inputs "hilbert-$order.csv") $order { param($r, $c) "1/$($r + $c + 1)" }
}
# The inputs of v0.4.0 stage 6 (artifacts/v0.4.0-dev/latex-steps/baseline/inputs), written out here.
Write-Text 'det4.csv' '1,2,0,3', '2,-1,4,1', '0,3,1,-2', '5,1,2,2'
Write-Text 'inv11.csv' @(
    '30,4,2,5,3,1,4,2,5,3,1', '3,30,4,2,5,3,1,4,2,5,3', '5,3,30,4,2,5,3,1,4,2,5', '2,5,3,30,4,2,5,3,1,4,2',
    '4,2,5,3,30,4,2,5,3,1,4', '1,4,2,5,3,30,4,2,5,3,1', '3,1,4,2,5,3,30,4,2,5,3', '5,3,1,4,2,5,3,30,4,2,5',
    '2,5,3,1,4,2,5,3,30,4,2', '4,2,5,3,1,4,2,5,3,30,4', '1,4,2,5,3,1,4,2,5,3,30')
Write-Text 'inv3.csv' '2,1,1', '1,3,2', '1,0,0'
Write-Text 'lu3.csv' '4,3,2', '6,3,1', '8,5,7'
Write-Text 'lu3-noswap.csv' '4,1,0', '1,3,1', '0,1,2'
Write-Text 'mulA.csv' '1,2', '3,4'
Write-Text 'mulB.csv' '5,6', '7,8'
Write-Text 'rref3.csv' '2,1,-1', '-3,-1,2', '-2,1,2'
Write-Text 'solveA_rank2.csv' '1,2,3', '2,4,6', '1,1,1'
Write-Text 'solveA_unique.csv' '2,1,-1', '-3,-1,2', '-2,1,2'
Write-Text 'solveB_infinite.csv' '6', '12', '3'
Write-Text 'solveB_none.csv' '6', '13', '3'
Write-Text 'solveB_unique.csv' '8', '-11', '-3'
Write-Text 'swap3.csv' '0,1,2', '1,2,3', '3,1,1'

function Invoke-Case([string]$Name, [string[]]$Arguments) {
    $output = Join-Path $outputs $Name
    $all = @($Arguments) + @('--output', $output, '--force')
    $errors = & $exe @all 2>&1 | ForEach-Object { "$_" }
    $text = (@($errors) + "exit $LASTEXITCODE") -join "`n"
    [IO.File]::WriteAllText("$output.stderr.txt", $text + "`n")
}

# 1. The 60 exact outputs.
foreach ($kind in 'int', 'fraction', 'hilbert') {
    foreach ($order in 8, 16, 32, 64) {
        foreach ($operation in 'inverse', 'determinant', 'rank', 'ref', 'rref') {
            Invoke-Case "exact-$kind-$order-$operation.csv" @($operation, '--mode', 'exact', '--a', (Join-Path $inputs "$kind-$order.csv"), '--format', 'csv')
        }
    }
}

# 2. Step reports (name, operation, mode, A, B) as in v0.4.0 stage 6, and the same cases as LaTeX.
$cases = @(
    @('rref3-exact', 'rref', 'exact', 'rref3.csv', ''),
    @('rref3-float', 'rref', 'float', 'rref3.csv', ''),
    @('inverse3-exact', 'inverse', 'exact', 'inv3.csv', ''),
    @('inverse3-float', 'inverse', 'float', 'inv3.csv', ''),
    @('inverse11-exact', 'inverse', 'exact', 'inv11.csv', ''),
    @('determinant4-exact', 'determinant', 'exact', 'det4.csv', ''),
    @('determinant4-float', 'determinant', 'float', 'det4.csv', ''),
    @('lu3-float', 'lu', 'float', 'lu3.csv', ''),
    @('solve-unique-exact', 'solve', 'exact', 'solveA_unique.csv', 'solveB_unique.csv'),
    @('solve-infinite-exact', 'solve', 'exact', 'solveA_rank2.csv', 'solveB_infinite.csv'),
    @('solve-none-exact', 'solve', 'exact', 'solveA_rank2.csv', 'solveB_none.csv'),
    @('solve-unique-float', 'solve', 'float', 'solveA_unique.csv', 'solveB_unique.csv'),
    @('multiply2-exact', 'multiply', 'exact', 'mulA.csv', 'mulB.csv'),
    @('multiply2-float', 'multiply', 'float', 'mulA.csv', 'mulB.csv'),
    @('swap3-exact', 'rref', 'exact', 'swap3.csv', ''),
    @('swap3-gaussian-exact', 'gaussian', 'exact', 'swap3.csv', ''),
    @('swap3-gaussian-float', 'gaussian', 'float', 'swap3.csv', ''),
    @('swap3-ref-exact', 'ref', 'exact', 'swap3.csv', ''),
    @('det4-gauss-jordan-exact', 'gauss-jordan', 'exact', 'det4.csv', '')
)
foreach ($case in $cases) {
    $name, $operation, $mode, $a, $b = $case
    $common = @($operation, '--a', (Join-Path $inputs $a), '--mode', $mode)
    if ($b) { $common += @('--b', (Join-Path $inputs $b)) }
    Invoke-Case "steps-$name.txt" ($common + @('--steps', '--format', 'txt'))
    Invoke-Case "steps-$name.json" ($common + @('--steps', '--format', 'json'))
    Invoke-Case "steps-$name.tex" ($common + @('--steps', '--format', 'latex'))
    Invoke-Case "result-$name.tex" ($common + @('--format', 'latex'))
    Invoke-Case "result-$name.txt" ($common + @('--format', 'txt'))
}
Invoke-Case 'steps-inverse3-exact-repeating.txt' @('inverse', '--a', (Join-Path $inputs 'inv3.csv'), '--mode', 'exact', '--steps', '--exact-format', 'repeating')
Invoke-Case 'steps-inverse3-exact-repeating.tex' @('inverse', '--a', (Join-Path $inputs 'inv3.csv'), '--mode', 'exact', '--steps', '--exact-format', 'repeating', '--format', 'latex', '--latex-env', 'pmatrix')

# 3. Floating-point LU: one matrix needs row swaps (lu3), one does not.
foreach ($name in 'lu3', 'lu3-noswap') {
    $common = @('lu', '--a', (Join-Path $inputs "$name.csv"), '--mode', 'float')
    Invoke-Case "lu-float-$name.txt" ($common + @('--format', 'txt'))
    Invoke-Case "lu-float-$name.json" ($common + @('--format', 'json'))
    Invoke-Case "lu-float-$name.tex" ($common + @('--format', 'latex'))
    Invoke-Case "lu-float-$name-document.tex" ($common + @('--format', 'latex', '--latex-document'))
    Invoke-Case "lu-float-$name-report.txt" ($common + @('--report', '--format', 'txt'))
    Invoke-Case "lu-float-$name-report.tex" ($common + @('--report', '--format', 'latex'))
    Invoke-Case "lu-float-$name.csv" ($common + @('--format', 'csv'))   # refused: several outputs
}
Invoke-Case 'lu-float-int-64.json' @('lu', '--a', (Join-Path $inputs 'int-64.csv'), '--mode', 'float', '--format', 'json')

# 4. v0.6.0: the v0.5.0 operations (subspaces, bases, cofactors, Cramer, exact LU) and floating-point eigen, which
#    v0.6.0 must leave unchanged. The baseline comes from the v0.5.0 Portable CLI.
Write-Text 'sub34.csv' '1,2,0,1', '2,4,1,3', '3,6,1,4'
Write-Text 'dep3.csv' '1,2,3', '2,4,1', '3,6,0'
Write-Text 'vec3.csv' '3', '6', '1'
Write-Text 'ind32.csv' '1,0', '2,1', '0,1'
Write-Text 'basis3.csv' '1,1,0', '0,1,1', '1,0,1'
Write-Text 'basisC3.csv' '1,0,0', '1,1,0', '1,1,1'
Write-Text 'eig-sym3.csv' '2,1,0', '1,2,1', '0,1,2'
Write-Text 'eig-rot2.csv' '0,-1', '1,0'
Write-Text 'eig-jordan2.csv' '2,1', '0,2'
Write-Text 'eig-fib2.csv' '1,1', '1,0'
Write-Text 'eig-rank1.csv' '3,1,1', '1,3,1', '1,1,3'
$v050 = @(
    @('subspaces-sub34', 'subspaces', 'sub34.csv', '', @()),
    @('subspaces-sub34-integer', 'subspaces', 'sub34.csv', '', @('--integer-basis')),
    @('null-space-sub34', 'null-space', 'sub34.csv', '', @()),
    @('independence-dep3', 'independence', 'dep3.csv', '', @()),
    @('span-dep3', 'span', 'dep3.csv', 'vec3.csv', @()),
    @('basis-dep3', 'basis', 'dep3.csv', '', @()),
    @('extend-basis-ind32', 'extend-basis', 'ind32.csv', '', @()),
    @('coordinates-basis3', 'coordinates', 'basis3.csv', 'vec3.csv', @()),
    @('change-of-basis-basis3', 'change-of-basis', 'basis3.csv', 'basisC3.csv', @()),
    @('minor-det4', 'minor', 'det4.csv', '', @('--entry', '2,3')),
    @('cofactor-matrix-inv3', 'cofactor-matrix', 'inv3.csv', '', @()),
    @('adjugate-inv3', 'adjugate', 'inv3.csv', '', @()),
    @('cofactor-expansion-det4', 'cofactor-expansion', 'det4.csv', '', @('--expand', 'column:2')),
    @('cramer-unique', 'cramer', 'solveA_unique.csv', 'solveB_unique.csv', @()),
    @('lu-sub34', 'lu', 'sub34.csv', '', @())
)
foreach ($case in $v050) {
    $name, $operation, $a, $b, $options = $case
    foreach ($mode in 'exact', 'float') {
        if ($operation -eq 'lu' -and $mode -eq 'float') { continue }   # floating-point LU is square only
        $common = @($operation, '--a', (Join-Path $inputs $a), '--mode', $mode) + $options
        if ($b) { $common += @('--b', (Join-Path $inputs $b)) }
        Invoke-Case "v050-$name-$mode-steps.txt" ($common + @('--steps', '--format', 'txt'))
        Invoke-Case "v050-$name-$mode-steps.json" ($common + @('--steps', '--format', 'json'))
        Invoke-Case "v050-$name-$mode-steps.tex" ($common + @('--steps', '--format', 'latex'))
        Invoke-Case "v050-$name-$mode.tex" ($common + @('--format', 'latex'))
    }
}
foreach ($name in 'eig-sym3', 'eig-rot2', 'eig-jordan2', 'eig-fib2', 'eig-rank1', 'int-8', 'hilbert-8') {
    $common = @('eigen', '--a', (Join-Path $inputs "$name.csv"), '--mode', 'float')
    Invoke-Case "eigen-float-$name.txt" ($common + @('--format', 'txt'))
    Invoke-Case "eigen-float-$name.json" ($common + @('--format', 'json'))
    Invoke-Case "eigen-float-$name.tex" ($common + @('--format', 'latex'))
    Invoke-Case "eigen-float-$name-report.txt" ($common + @('--report', '--format', 'txt'))
    Invoke-Case "eigen-float-$name-report.tex" ($common + @('--report', '--format', 'latex'))
}
Invoke-Case 'eigen-float-int-64.json' @('eigen', '--a', (Join-Path $inputs 'int-64.csv'), '--mode', 'float', '--format', 'json')
# Exact eigen is refused by v0.5.0 and new in v0.6.0: not part of the v0.5.0 baseline (see section 5).

# 5. v0.7.0: char-poly and exact eigen as v0.6.0 released them, and power in both modes. The baseline comes from the
#    v0.6.0 Portable CLI. One matrix for each kind of eigenvalue: rational (5, 2, 2), quadratic radicals
#    ((1±√5)/2), complex (±i), not diagonalizable, and an irreducible factor of degree 3 (λ³ - λ - 1).
Write-Text 'eig-cubic3.csv' '0,0,1', '1,0,1', '0,1,0'
$v060 = @(
    @('rational', 'eig-rank1.csv'),
    @('radical', 'eig-fib2.csv'),
    @('complex', 'eig-rot2.csv'),
    @('not-diagonalizable', 'eig-jordan2.csv'),
    @('unfactored', 'eig-cubic3.csv')
)
foreach ($case in $v060) {
    $name, $a = $case
    foreach ($operation in 'char-poly', 'eigen') {
        $common = @($operation, '--a', (Join-Path $inputs $a), '--mode', 'exact')
        Invoke-Case "v060-$operation-$name-exact-steps.txt" ($common + @('--steps', '--format', 'txt'))
        Invoke-Case "v060-$operation-$name-exact-steps.json" ($common + @('--steps', '--format', 'json'))
        Invoke-Case "v060-$operation-$name-exact-steps.tex" ($common + @('--steps', '--format', 'latex'))
        Invoke-Case "v060-$operation-$name-exact.txt" ($common + @('--format', 'txt'))
        Invoke-Case "v060-$operation-$name-exact.tex" ($common + @('--format', 'latex'))
        Invoke-Case "v060-$operation-$name-exact-document.tex" ($common + @('--format', 'latex', '--latex-document'))
    }
    $common = @('char-poly', '--a', (Join-Path $inputs $a), '--mode', 'float')
    Invoke-Case "v060-char-poly-$name-float.txt" ($common + @('--format', 'txt'))
    Invoke-Case "v060-char-poly-$name-float.json" ($common + @('--format', 'json'))
    Invoke-Case "v060-char-poly-$name-float.tex" ($common + @('--format', 'latex'))
}
foreach ($case in @(@('positive', '5'), @('zero', '0'), @('negative', '-2'))) {
    $name, $exponent = $case
    foreach ($mode in 'exact', 'float') {
        $common = @('power', '--a', (Join-Path $inputs 'inv3.csv'), '--mode', $mode, '--exponent', $exponent)
        Invoke-Case "v060-power-$name-$mode.csv" ($common + @('--format', 'csv'))
        Invoke-Case "v060-power-$name-$mode.txt" ($common + @('--format', 'txt'))
        Invoke-Case "v060-power-$name-$mode.json" ($common + @('--format', 'json'))
        Invoke-Case "v060-power-$name-$mode.tex" ($common + @('--format', 'latex'))
        Invoke-Case "v060-power-$name-$mode-report.txt" ($common + @('--report', '--format', 'txt'))
    }
}

# 6. v0.8.0: what v0.8.0 works on, as v0.7.0 released it. The baseline comes from the v0.7.0 Portable CLI.
#    a) The floating-point operations that get an exact mode: their floating-point results must not change. Tall,
#       wide, square and rank-deficient matrices. Every least-squares system here is consistent: for others v0.8.0
#       changes the residual warning (decision D10), which the tests cover instead.
Write-Text 'wide23.csv' '1,2,0', '0,1,1'
Write-Text 'spd3.csv' '4,2,0', '2,5,3', '0,3,6'
Write-Text 'lsB-ind32.csv' '1', '3', '1'
Write-Text 'lsB-ind32-two.csv' '1,2', '3,3', '1,-1'
Write-Text 'vecA3.csv' '1', '2', '3'
Write-Text 'vecB3.csv' '2', '0', '-1'
$v070Float = @(
    @('qr-tall', 'qr', 'ind32.csv', ''),
    @('qr-square', 'qr', 'lu3.csv', ''),
    @('qr-wide', 'qr', 'wide23.csv', ''),
    @('qr-dependent', 'qr', 'dep3.csv', ''),
    @('orthogonalize-tall', 'orthogonalize', 'ind32.csv', ''),
    @('orthogonalize-square', 'orthogonalize', 'lu3.csv', ''),
    @('orthogonalize-wide', 'orthogonalize', 'wide23.csv', ''),
    @('orthogonalize-dependent', 'orthogonalize', 'dep3.csv', ''),
    @('svd-tall', 'svd', 'ind32.csv', ''),
    @('svd-square', 'svd', 'lu3.csv', ''),
    @('svd-wide', 'svd', 'wide23.csv', ''),
    @('svd-dependent', 'svd', 'dep3.csv', ''),
    @('pinv-tall', 'pinv', 'ind32.csv', ''),
    @('pinv-square', 'pinv', 'lu3.csv', ''),
    @('pinv-wide', 'pinv', 'wide23.csv', ''),
    @('pinv-dependent', 'pinv', 'dep3.csv', ''),
    @('cholesky-definite', 'cholesky', 'spd3.csv', ''),
    @('cholesky-indefinite', 'cholesky', 'swap3.csv', ''),      # refused
    @('cholesky-not-symmetric', 'cholesky', 'lu3.csv', ''),     # refused
    @('least-squares-tall', 'least-squares', 'ind32.csv', 'lsB-ind32.csv'),
    @('least-squares-two', 'least-squares', 'ind32.csv', 'lsB-ind32-two.csv'),
    @('least-squares-square', 'least-squares', 'solveA_unique.csv', 'solveB_unique.csv'),
    @('least-squares-dependent', 'least-squares', 'solveA_rank2.csv', 'solveB_infinite.csv'),
    @('vector-add', 'vector-add', 'vecA3.csv', 'vecB3.csv'),
    @('vector-subtract', 'vector-subtract', 'vecA3.csv', 'vecB3.csv'),
    @('vector-scale', 'vector-scale', 'vecA3.csv', ''),
    @('dot', 'dot', 'vecA3.csv', 'vecB3.csv'),
    @('cross', 'cross', 'vecA3.csv', 'vecB3.csv'),
    @('outer', 'outer', 'vecA3.csv', 'vecB3.csv'),
    @('length', 'length', 'vecA3.csv', ''),
    @('normalize', 'normalize', 'vecA3.csv', ''),
    @('project', 'project', 'vecA3.csv', 'vecB3.csv')
)
foreach ($case in $v070Float) {
    $name, $operation, $a, $b = $case
    $common = @($operation, '--a', (Join-Path $inputs $a), '--mode', 'float')
    if ($b) { $common += @('--b', (Join-Path $inputs $b)) }
    if ($operation -eq 'vector-scale') { $common += @('--scalar', '1/3') }
    Invoke-Case "v070-$name-float.csv" ($common + @('--format', 'csv'))   # refused with several outputs
    Invoke-Case "v070-$name-float.txt" ($common + @('--format', 'txt'))
    Invoke-Case "v070-$name-float.json" ($common + @('--format', 'json'))
    Invoke-Case "v070-$name-float.tex" ($common + @('--format', 'latex'))
    Invoke-Case "v070-$name-float-steps.txt" ($common + @('--steps', '--format', 'txt'))
    Invoke-Case "v070-$name-float-report.txt" ($common + @('--report', '--format', 'txt'))
    Invoke-Case "v070-$name-float-report.tex" ($common + @('--report', '--format', 'latex'))
}
foreach ($operation in 'qr', 'orthogonalize', 'svd', 'pinv') {
    Invoke-Case "v070-$operation-int-64-float.json" @($operation, '--a', (Join-Path $inputs 'int-64.csv'), '--mode', 'float', '--format', 'json')
}

#    b) The five v0.7.0 operations, with each kind of result: definite, swapped, added and not symmetric forms; chains,
#       radicals, complex pairs, unsplit factors (once and repeated); formulas, a nilpotent matrix, refused sizes.
Write-Text 'qf-hyperbolic2.csv' '0,1', '1,0'
Write-Text 'qf-swap3.csv' '0,1,2', '1,3,0', '2,0,-1'
Write-Text 'qf-semi2.csv' '1,2', '2,4'
Write-Text 'jordan4.csv' '3,1,0,0', '0,3,0,0', '0,0,3,0', '0,0,0,2'
Write-Text 'jordan-cubic6.csv' '0,0,1,1,0,0', '1,0,1,0,1,0', '0,1,0,0,0,1', '0,0,0,0,0,1', '0,0,0,1,0,1', '0,0,0,0,1,0'
Write-Text 'nilpotent3.csv' '0,1,2', '0,0,3', '0,0,0'
Write-Text 'complex2.csv' '1,-2', '2,1'
Write-Text 'fraction2.csv' '1/2,1/3', '1/4,-2/5'
$v070 = @(
    @('quadratic-form-definite', 'quadratic-form', 'spd3.csv', @('exact', 'float'), @()),
    @('quadratic-form-add', 'quadratic-form', 'qf-hyperbolic2.csv', @('exact', 'float'), @()),
    @('quadratic-form-swap', 'quadratic-form', 'qf-swap3.csv', @('exact', 'float'), @()),
    @('quadratic-form-semidefinite', 'quadratic-form', 'qf-semi2.csv', @('exact', 'float'), @()),
    @('quadratic-form-not-symmetric', 'quadratic-form', 'lu3.csv', @('exact', 'float'), @())
)
foreach ($operation in 'min-poly', 'jordan', 'power-formula', 'matrix-exp') {
    $modes = if ($operation -eq 'matrix-exp') { @('exact', 'float') } else { @('exact') }
    foreach ($matrix in @('repeated', 'jordan4.csv'), @('radical', 'eig-fib2.csv'), @('complex', 'complex2.csv'),
                       @('fraction', 'fraction2.csv'), @('nilpotent', 'nilpotent3.csv'), @('unfactored', 'eig-cubic3.csv'),
                       @('unfactored-repeated', 'jordan-cubic6.csv')) {
        $v070 += , @("$operation-$($matrix[0])", $operation, $matrix[1], $modes, @())
    }
}
$v070 += , @('jordan-integer-basis', 'jordan', 'fraction2.csv', @('exact'), @('--integer-basis'))
$v070 += , @('jordan-too-large', 'jordan', 'int-64.csv', @('exact'), @())
$v070 += , @('min-poly-float-refused', 'min-poly', 'jordan4.csv', @('float'), @())
foreach ($case in $v070) {
    $name, $operation, $a, $modes, $options = $case
    foreach ($mode in $modes) {
        $common = @($operation, '--a', (Join-Path $inputs $a), '--mode', $mode) + $options
        Invoke-Case "v070-$name-$mode-steps.txt" ($common + @('--steps', '--format', 'txt'))
        Invoke-Case "v070-$name-$mode-steps.json" ($common + @('--steps', '--format', 'json'))
        Invoke-Case "v070-$name-$mode-steps.tex" ($common + @('--steps', '--format', 'latex'))
        Invoke-Case "v070-$name-$mode.txt" ($common + @('--format', 'txt'))
        Invoke-Case "v070-$name-$mode.tex" ($common + @('--format', 'latex'))
        Invoke-Case "v070-$name-$mode-document.tex" ($common + @('--format', 'latex', '--latex-document'))
        Invoke-Case "v070-$name-$mode-report.txt" ($common + @('--report', '--format', 'txt'))
        Invoke-Case "v070-$name-$mode-report.tex" ($common + @('--report', '--format', 'latex'))
    }
}

# 7. v0.9.0: the baseline comes from the v0.8.0 Portable CLI.
#    a) The v0.8.0 operations and exact modes. orth-diag at each level of exactness (rational with a repeated eigenvalue,
#       radicals, an unsplit cubic), ldlt with and without swaps and refused, svd with rational and irrational σ².
Write-Text 'sym-cubic3.csv' '1,1,0', '1,0,1', '0,1,2'
Write-Text 'sym-swap3.csv' '0,1,0', '1,0,0', '0,0,2'
Write-Text 'svd-rational2.csv' '3,0', '4,5'
Write-Text 'zero2.csv' '0,0', '0,0'
Write-Text 'solveB_two.csv' '1', '1/2'
$v080 = @(
    @('orth-diag-rational', 'orth-diag', 'eig-rank1.csv', '', @('exact', 'float')),
    @('orth-diag-radical', 'orth-diag', 'eig-sym3.csv', '', @('exact', 'float')),
    @('orth-diag-golden', 'orth-diag', 'eig-fib2.csv', '', @('exact', 'float')),
    @('orth-diag-unfactored', 'orth-diag', 'sym-cubic3.csv', '', @('exact', 'float')),
    @('orth-diag-not-symmetric', 'orth-diag', 'lu3.csv', '', @('exact', 'float')),   # refused
    @('ldlt-definite', 'ldlt', 'spd3.csv', '', @('exact')),
    @('ldlt-swap', 'ldlt', 'qf-swap3.csv', '', @('exact')),
    @('ldlt-none', 'ldlt', 'qf-hyperbolic2.csv', '', @('exact')),                    # refused
    @('projection-tall', 'projection-matrix', 'ind32.csv', '', @('exact', 'float')),
    @('projection-dependent', 'projection-matrix', 'dep3.csv', '', @('exact', 'float')),
    @('qr-tall', 'qr', 'ind32.csv', '', @('exact')),
    @('qr-dependent', 'qr', 'dep3.csv', '', @('exact')),
    @('orthogonalize-wide', 'orthogonalize', 'wide23.csv', '', @('exact')),
    @('cholesky-definite', 'cholesky', 'spd3.csv', '', @('exact')),
    @('cholesky-indefinite', 'cholesky', 'swap3.csv', '', @('exact')),               # refused
    @('svd-rational', 'svd', 'svd-rational2.csv', '', @('exact')),
    @('svd-semidefinite', 'svd', 'qf-semi2.csv', '', @('exact')),
    @('svd-tall', 'svd', 'ind32.csv', '', @('exact')),
    @('svd-irrational', 'svd', 'eig-jordan2.csv', '', @('exact')),                   # only σ²
    @('pinv-wide', 'pinv', 'wide23.csv', '', @('exact')),
    @('pinv-dependent', 'pinv', 'dep3.csv', '', @('exact')),
    @('least-squares-inconsistent', 'least-squares', 'ind32.csv', 'vecA3.csv', @('exact', 'float')),
    @('least-squares-dependent', 'least-squares', 'solveA_rank2.csv', 'solveB_none.csv', @('exact', 'float')),
    @('vector-add', 'vector-add', 'vecA3.csv', 'vecB3.csv', @('exact')),
    @('vector-subtract', 'vector-subtract', 'vecA3.csv', 'vecB3.csv', @('exact')),
    @('vector-scale', 'vector-scale', 'vecA3.csv', '', @('exact')),
    @('dot', 'dot', 'vecA3.csv', 'vecB3.csv', @('exact')),
    @('cross', 'cross', 'vecA3.csv', 'vecB3.csv', @('exact')),
    @('outer', 'outer', 'vecA3.csv', 'vecB3.csv', @('exact')),
    @('length', 'length', 'vecA3.csv', '', @('exact')),
    @('normalize', 'normalize', 'vecA3.csv', '', @('exact')),
    @('project', 'project', 'vecA3.csv', 'vecB3.csv', @('exact')),
    #    b) Exact operations that v0.9.0 extends to a parameter and that the sections above cover little or not at all.
    @('add', 'add', 'fraction2.csv', 'mulA.csv', @('exact', 'float')),
    @('subtract', 'subtract', 'fraction2.csv', 'mulA.csv', @('exact', 'float')),
    @('multiply-wide', 'multiply', 'wide23.csv', 'ind32.csv', @('exact', 'float')),
    @('scale', 'scale', 'fraction2.csv', '', @('exact', 'float')),
    @('transpose', 'transpose', 'wide23.csv', '', @('exact', 'float')),
    @('trace', 'trace', 'fraction2.csv', '', @('exact', 'float')),
    @('determinant-singular', 'determinant', 'dep3.csv', '', @('exact')),
    @('determinant-fraction', 'determinant', 'fraction2.csv', '', @('exact')),
    @('rank-dependent', 'rank', 'sub34.csv', '', @('exact')),
    @('ref-wide', 'ref', 'sub34.csv', '', @('exact')),
    @('rref-wide', 'rref', 'sub34.csv', '', @('exact')),
    @('rref-zero', 'rref', 'zero2.csv', '', @('exact')),
    @('inverse-singular', 'inverse', 'dep3.csv', '', @('exact')),                    # refused
    @('solve-wide', 'solve', 'wide23.csv', 'solveB_two.csv', @('exact')),
    @('solve-two', 'solve', 'mulA.csv', 'mulB.csv', @('exact')),
    @('null-space-trivial', 'null-space', 'ind32.csv', '', @('exact')),
    @('independence-independent', 'independence', 'ind32.csv', '', @('exact')),
    @('char-poly-fraction', 'char-poly', 'fraction2.csv', '', @('exact')),
    @('quadratic-form-zero', 'quadratic-form', 'zero2.csv', '', @('exact'))
)
foreach ($case in $v080) {
    $name, $operation, $a, $b, $modes = $case
    foreach ($mode in $modes) {
        $common = @($operation, '--a', (Join-Path $inputs $a), '--mode', $mode)
        if ($b) { $common += @('--b', (Join-Path $inputs $b)) }
        if ($operation -in 'scale', 'vector-scale') { $common += @('--scalar', '-2/3') }
        Invoke-Case "v080-$name-$mode.csv" ($common + @('--format', 'csv'))          # refused with several outputs
        Invoke-Case "v080-$name-$mode.txt" ($common + @('--format', 'txt'))
        Invoke-Case "v080-$name-$mode.json" ($common + @('--format', 'json'))
        Invoke-Case "v080-$name-$mode.tex" ($common + @('--format', 'latex'))
        Invoke-Case "v080-$name-$mode-document.tex" ($common + @('--format', 'latex', '--latex-document'))
        Invoke-Case "v080-$name-$mode-steps.txt" ($common + @('--steps', '--format', 'txt'))
        Invoke-Case "v080-$name-$mode-steps.json" ($common + @('--steps', '--format', 'json'))
        Invoke-Case "v080-$name-$mode-steps.tex" ($common + @('--steps', '--format', 'latex'))
    }
}

#    c) File import (v0.9.0 decision D4: files also take expressions, but a file v0.8.0 reads must give exactly the same
#       matrix). scale by 1 writes the matrix as it was read. Files refused for their layout stay refused; files refused
#       only because a cell is an expression are not here, as v0.9.0 reads them.
function Write-Raw([string]$Name, [string]$Text, [switch]$Bom) {
    [IO.File]::WriteAllText((Join-Path $inputs $Name), $Text, [Text.UTF8Encoding]::new([bool]$Bom))
}
Write-Raw 'import-plain.csv' "1,-2,+3`n.5,4.,-0.25`n007,-0,12345678901234567890`n"
Write-Raw 'import-fractions.csv' "1/2,-3/4,+5/6`n2/-4,-6/-8,0/7`n"
Write-Raw 'import-scientific.csv' "1e3,2.5E-3,-1.e2`n+.5e+1,0e9,1E0`n"
Write-Raw 'import-quoted.csv' "`"1`",`"'1/2`",'3/4`r`n`"-5`",`" 6 `",`"'-7/8`"`r`n"
Write-Raw 'import-blank-lines.csv' "`n1 , 2`r`n`r`n   `n 3,4`n`n"
Write-Raw 'import-bom.csv' "1,2`n3,4`n" -Bom
Write-Raw 'import-no-newline.csv' '1,2'
Write-Raw 'import-tabs.tsv' "1`t1/2`n3`t-2.5`n"
Write-Raw 'import-quoted.tsv' "`"'1/3`"`t2`n`"4`"`t`"'-5/6`"`n"
Write-Raw 'import-spaces.txt' "1   1/2 -3`n 4`t5.5 6 `n"
Write-Raw 'import-commas.txt' "1,1/2`n3,4`n"
Write-Raw 'import-numbers.json' '[[1, -2.50, 1E-2], [0.25, 3e2, 12345678901234567890]]'
Write-Raw 'import-strings.json' '[["1", "-2/3", " 4 "], ["1e3", ".5", "+6."]]'
Write-Raw 'import-ragged.csv' "1,2`n3`n"                 # refused, as are the rest
Write-Raw 'import-trailing-comma.csv' "1,2,`n3,4,`n"
Write-Raw 'import-empty.csv' ''
Write-Raw 'import-zero-denominator.csv' "1/0,1`n"
Write-Raw 'import-ragged.json' '[[1, 2], [3]]'
Write-Raw 'import-object.json' '{"A": [[1]]}'
Write-Raw 'import-true.json' '[[true]]'
foreach ($file in Get-ChildItem -LiteralPath $inputs -File -Filter 'import-*' | Sort-Object Name) {
    foreach ($mode in 'exact', 'float') {
        Invoke-Case "$($file.Name)-$mode.json" @('scale', '--scalar', '1', '--a', $file.FullName, '--mode', $mode, '--precision', '17', '--format', 'json')
    }
}
# Every other input file of this script as well: it is read as A, so the matrix itself is compared, not only results.
foreach ($file in Get-ChildItem -LiteralPath $inputs -File -Filter '*.csv' | Where-Object Name -notlike 'import-*' | Sort-Object Name) {
    Invoke-Case "read-$($file.BaseName).json" @('scale', '--scalar', '1', '--a', $file.FullName, '--mode', 'exact', '--format', 'json')
}

$sums = Get-ChildItem -LiteralPath $outputs -File | Sort-Object Name |
    ForEach-Object { '{0}  {1}' -f (Get-FileHash -LiteralPath $_.FullName -Algorithm SHA256).Hash.ToLowerInvariant(), $_.Name }
$sums | Set-Content -LiteralPath (Join-Path $destination 'SHA256SUMS.txt') -Encoding ascii
"Wrote $(@($sums).Count) files to $outputs"

if ($Baseline) {
    $expected = @{}
    foreach ($line in Get-Content -LiteralPath (Join-Path $Baseline 'SHA256SUMS.txt')) {
        $hash, $name = $line -split '  ', 2
        $expected[$name] = $hash
    }
    $actual = @{}
    foreach ($line in $sums) { $hash, $name = $line -split '  ', 2; $actual[$name] = $hash }
    $different = @($expected.Keys | Where-Object { $actual[$_] -ne $expected[$_] } | Sort-Object)
    $extra = @($actual.Keys | Where-Object { -not $expected.ContainsKey($_) } | Sort-Object)
    $versionOnly = @()
    if ($NormalizeVersion) {
        $latin1 = [Text.Encoding]::Latin1
        $pattern = 'Matrix Studio \d+\.\d+\.\d+'
        function Read-Normalized([string]$Path) { $latin1.GetString([IO.File]::ReadAllBytes($Path)) -replace $pattern, 'Matrix Studio <version>' }
        $versionOnly = @($different | Where-Object {
            $old = Join-Path $Baseline "outputs/$_"; $new = Join-Path $outputs $_
            (Test-Path -LiteralPath $old) -and (Test-Path -LiteralPath $new) -and
                (Read-Normalized $old) -ceq (Read-Normalized $new) })
        $different = @($different | Where-Object { $_ -notin $versionOnly })
    }
    $same = $expected.Count - $different.Count - $versionOnly.Count
    $normalized = if ($NormalizeVersion) { " ($($versionOnly.Count) of them identical after normalizing the version)" } else { '' }
    "Compared $($expected.Count) files: $($expected.Count - $different.Count) identical$normalized, $($different.Count) different or missing, $($extra.Count) not in the baseline."
    if ($NormalizeVersion) { "  byte-identical: $same; version-only differences: $($versionOnly.Count)" }
    foreach ($name in $different) { "  DIFFERENT: $name" }
    foreach ($name in $extra) { "  EXTRA: $name" }
    if ($different.Count -gt 0) { exit 1 }
}
# Not the exit code of the last case, which the CLI may refuse on purpose.
exit 0
