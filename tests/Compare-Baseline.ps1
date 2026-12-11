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
#   - floating-point LU (a matrix without and one with row swaps): TXT, JSON, LaTeX snippet and document, reports.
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
