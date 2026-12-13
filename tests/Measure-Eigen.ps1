[CmdletBinding()]
param(
    # The CLI to measure (a self-contained publish, as in the Portable ZIP).
    [Parameter(Mandatory)][string]$Cli,
    # A new, empty directory for the inputs, outputs and results.json.
    [Parameter(Mandatory)][string]$OutputDirectory,
    [int]$TimeoutSeconds = 120,
    # Optional: another 32 x 32 matrix (CSV) to time with exact eigen, such as the stage 3 worst case with large
    # entries (artifacts/v0.6.0-dev/stage3/worst32.csv, not under version control).
    [string]$ExtraEigenInput = ''
)

# Timings of the v0.6.0 operations: char-poly at 64 x 64 and exact eigen at 32 x 32 (the size limits, decision D4).
# Each case runs once; the time includes process start-up, as a user sees it, and the memory is the highest working
# set sampled.
$ErrorActionPreference = 'Stop'
$destination = [IO.Path]::GetFullPath($OutputDirectory)
if (Test-Path -LiteralPath $destination) { throw "Use a new output directory." }
$null = New-Item -ItemType Directory $destination
$inputs = Join-Path $destination 'inputs'
$null = New-Item -ItemType Directory $inputs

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

function Invoke-Cli([string]$Exe, [string[]]$Arguments) {
    $info = [Diagnostics.ProcessStartInfo]::new($Exe)
    $info.RedirectStandardError = $true
    $info.RedirectStandardOutput = $true
    foreach ($argument in $Arguments) { $info.ArgumentList.Add($argument) }
    $watch = [Diagnostics.Stopwatch]::StartNew()
    $process = [Diagnostics.Process]::Start($info)
    try {
        $errorText = $process.StandardError.ReadToEndAsync()
        $null = $process.StandardOutput.ReadToEndAsync()
        $peak = 0L
        $timedOut = $false
        while (-not $process.HasExited) {
            try { $process.Refresh(); $peak = [Math]::Max($peak, $process.PeakWorkingSet64) }
            catch [InvalidOperationException] { if (-not $process.HasExited) { throw } }
            if ($watch.Elapsed.TotalSeconds -gt $TimeoutSeconds) { $process.Kill($true); $timedOut = $true; break }
            $null = $process.WaitForExit(5)
        }
        $process.WaitForExit()
        $watch.Stop()
        [pscustomobject]@{
            Seconds = [math]::Round($watch.Elapsed.TotalSeconds, 3)
            PeakWorkingSetMiB = [math]::Round($peak / 1MB, 1)
            Status = if ($timedOut) { 'timeout' } elseif ($process.ExitCode -eq 0) { 'ok' } else { 'failed' }
            Message = $errorText.GetAwaiter().GetResult().Trim()
        }
    }
    finally { $process.Dispose() }
}

# The worst cases for exact eigen at 32 x 32: 16 quadratic factors λ² − λ − m with distinct, non-square
# discriminants 1 + 4m (real radicals), or λ² − λ + m (discriminant 1 − 4m < 0: complex radicals), so all 32
# eigenvalues are radicals and every eigenspace is computed over Q(√d).
# The block-diagonal matrix D is made dense as S·D·S⁻¹, with S = I + N (N has ones on the first subdiagonal),
# whose inverse has the integer entries (−1)^(i−j) below the diagonal.
function New-WorstCase([int]$Order, [switch]$Complex) {
    $m = [Collections.Generic.List[long]]::new()
    for ($k = 1L; $m.Count -lt $Order / 2; $k++) {
        $root = [long][Math]::Floor([Math]::Sqrt(1 + 4 * $k))
        if ($root * $root -ne 1 + 4 * $k) { $m.Add($k) }
    }
    $d = [long[, ]]::new($Order, $Order)
    for ($b = 0; $b -lt $Order / 2; $b++) {
        # The companion matrix of λ² − λ ∓ m: [[0, ±m], [1, 1]].
        $i = 2 * $b
        $d[$i, ($i + 1)] = if ($Complex) { -$m[$b] } else { $m[$b] }; $d[($i + 1), $i] = 1; $d[($i + 1), ($i + 1)] = 1
    }
    $s = [long[, ]]::new($Order, $Order); $inverse = [long[, ]]::new($Order, $Order)
    for ($r = 0; $r -lt $Order; $r++) {
        $s[$r, $r] = 1
        if ($r -gt 0) { $s[$r, ($r - 1)] = 1 }
        for ($c = 0; $c -le $r; $c++) { $inverse[$r, $c] = if (($r - $c) % 2 -eq 0) { 1 } else { -1 } }
    }
    $sd = [long[, ]]::new($Order, $Order); $a = [long[, ]]::new($Order, $Order)
    for ($r = 0; $r -lt $Order; $r++) { for ($c = 0; $c -lt $Order; $c++) {
        $sum = 0L; for ($k = 0; $k -lt $Order; $k++) { $sum += $s[$r, $k] * $d[$k, $c] }; $sd[$r, $c] = $sum } }
    for ($r = 0; $r -lt $Order; $r++) { for ($c = 0; $c -lt $Order; $c++) {
        $sum = 0L; for ($k = 0; $k -lt $Order; $k++) { $sum += $sd[$r, $k] * $inverse[$k, $c] }; $a[$r, $c] = $sum } }
    , $a
}

# Inputs: fixed seed, −9 to 9 and −99 to 99 integers, the Hilbert matrix 1/(i+j+1) and the worst case above.
$rng = [Random]::new(20261213)
Write-Matrix (Join-Path $inputs 'int-64.csv') 64 { param($r, $c) [string]$rng.Next(-99, 100) }
Write-Matrix (Join-Path $inputs 'hilbert-64.csv') 64 { param($r, $c) "1/$($r + $c + 1)" }
Write-Matrix (Join-Path $inputs 'int-32.csv') 32 { param($r, $c) [string]$rng.Next(-9, 10) }
Write-Matrix (Join-Path $inputs 'hilbert-32.csv') 32 { param($r, $c) "1/$($r + $c + 1)" }
$worst = New-WorstCase 32
Write-Matrix (Join-Path $inputs 'worst-32.csv') 32 { param($r, $c) [string]$worst[$r, $c] }
$worstComplex = New-WorstCase 32 -Complex
Write-Matrix (Join-Path $inputs 'worst-complex-32.csv') 32 { param($r, $c) [string]$worstComplex[$r, $c] }

# Operation, mode, input, target in seconds. The report sets one target (stage 1: char-poly of Hilbert 64 within
# 5 s); the other cases are measured without a target ($null), for the record.
$cases = @(
    @{ Name = 'char-poly-exact-int-64'; Operation = 'char-poly'; Mode = 'exact'; Input = 'int-64.csv'; Target = $null }
    @{ Name = 'char-poly-exact-hilbert-64'; Operation = 'char-poly'; Mode = 'exact'; Input = 'hilbert-64.csv'; Target = 5.0 }
    @{ Name = 'char-poly-float-int-64'; Operation = 'char-poly'; Mode = 'float'; Input = 'int-64.csv'; Target = $null }
    @{ Name = 'eigen-exact-worst-32'; Operation = 'eigen'; Mode = 'exact'; Input = 'worst-32.csv'; Target = $null }
    @{ Name = 'eigen-exact-worst-complex-32'; Operation = 'eigen'; Mode = 'exact'; Input = 'worst-complex-32.csv'; Target = $null }
    @{ Name = 'eigen-exact-hilbert-32'; Operation = 'eigen'; Mode = 'exact'; Input = 'hilbert-32.csv'; Target = $null }
    @{ Name = 'eigen-exact-int-32'; Operation = 'eigen'; Mode = 'exact'; Input = 'int-32.csv'; Target = $null }
)
if ($ExtraEigenInput) {
    Copy-Item -LiteralPath $ExtraEigenInput (Join-Path $inputs 'extra-32.csv')
    $cases += @{ Name = 'eigen-exact-extra-32'; Operation = 'eigen'; Mode = 'exact'; Input = 'extra-32.csv'; Target = $null }
}
$exe = (Resolve-Path -LiteralPath $Cli).Path
# One untimed start first, so the first case does not pay for a cold disk cache.
$null = Invoke-Cli $exe @('--version')
$timings = foreach ($case in $cases) {
    $output = Join-Path $destination "$($case.Name).json"
    $arguments = @($case.Operation, '--mode', $case.Mode, '--a', (Join-Path $inputs $case.Input), '--format', 'json', '--output', $output, '--force')
    $run = Invoke-Cli $exe $arguments
    [pscustomobject]@{
        Case = $case.Name; Seconds = $run.Seconds; TargetSeconds = $case.Target; PeakWorkingSetMiB = $run.PeakWorkingSetMiB
        Status = $run.Status; MeetsTarget = if ($null -eq $case.Target) { $null } else { $run.Status -eq 'ok' -and $run.Seconds -le $case.Target }; Message = $run.Message
    }
}

[pscustomobject]@{
    Date = (Get-Date).ToString('s')
    Machine = (Get-CimInstance Win32_Processor | Select-Object -First 1).Name.Trim()
    LogicalProcessors = [Environment]::ProcessorCount
    Cli = $exe
    TimeoutSeconds = $TimeoutSeconds
    Timings = @($timings)
} | ConvertTo-Json -Depth 4 | Set-Content -LiteralPath (Join-Path $destination 'results.json') -Encoding utf8
$timings | Format-Table Case, Seconds, TargetSeconds, PeakWorkingSetMiB, Status, MeetsTarget -AutoSize | Out-String -Width 200
