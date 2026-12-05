[CmdletBinding()]
param(
    # The CLI to measure (a self-contained publish, as in the Portable ZIP).
    [Parameter(Mandatory)][string]$Cli,
    # A new, empty directory for the inputs, outputs and the JSON results.
    [Parameter(Mandatory)][string]$OutputDirectory,
    # Optional: an earlier CLI (e.g. the v0.3.0 Portable one). It is measured the same way, and every exact-mode
    # output of both is compared by SHA-256 (integers, fractions and Hilbert, 8 to 64, five operations).
    [string]$ReferenceCli,
    [int]$TimeoutSeconds = 120
)

# Inverse timings for v0.4.0 stage 1: exact 64 × 64 integers and Hilbert, floating point 500 and 1000. Each case
# runs once; the time includes process start-up, as a user sees it. Results go to results.json.
$ErrorActionPreference = 'Stop'
$destination = [IO.Path]::GetFullPath($OutputDirectory)
if (Test-Path -LiteralPath $destination) { throw "Use a new output directory." }
$null = New-Item -ItemType Directory $destination
$inputs = Join-Path $destination 'inputs'
$null = New-Item -ItemType Directory $inputs
$invariant = [Globalization.CultureInfo]::InvariantCulture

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
            ExitCode = if ($timedOut) { $null } else { $process.ExitCode }
            Status = if ($timedOut) { 'timeout' } elseif ($process.ExitCode -eq 0) { 'ok' } else { 'failed' }
            Message = $errorText.GetAwaiter().GetResult().Trim()
        }
    }
    finally { $process.Dispose() }
}

# Inputs: fixed seeds, so every run (and every CLI) gets the same matrices.
$rng = [Random]::new(20261205)
foreach ($order in 8, 16, 32, 64) {
    Write-Matrix (Join-Path $inputs "int-$order.csv") $order { param($r, $c) [string]$rng.Next(-99, 100) }
    Write-Matrix (Join-Path $inputs "fraction-$order.csv") $order { param($r, $c) "$($rng.Next(-99, 100))/$($rng.Next(1, 13))" }
    Write-Matrix (Join-Path $inputs "hilbert-$order.csv") $order { param($r, $c) "1/$($r + $c + 1)" }
}
foreach ($order in 500, 1000) {
    Write-Matrix (Join-Path $inputs "float-$order.csv") $order { param($r, $c) ($rng.NextDouble() * 2 - 1).ToString('R', $invariant) }
}

$cases = @(
    @{ Name = 'exact-int-64'; Mode = 'exact'; Input = 'int-64.csv' }
    @{ Name = 'exact-hilbert-64'; Mode = 'exact'; Input = 'hilbert-64.csv' }
    @{ Name = 'float-500'; Mode = 'float'; Input = 'float-500.csv' }
    @{ Name = 'float-1000'; Mode = 'float'; Input = 'float-1000.csv' }
)
$programs = [ordered]@{ current = (Resolve-Path -LiteralPath $Cli).Path }
if ($ReferenceCli) { $programs['reference'] = (Resolve-Path -LiteralPath $ReferenceCli).Path }

$timings = foreach ($label in $programs.Keys) {
    $exe = $programs[$label]
    # One untimed start first, so the first case does not pay for a cold disk cache.
    $null = Invoke-Cli $exe @('--version')
    foreach ($case in $cases) {
        $output = Join-Path $destination "$label-$($case.Name).csv"
        $run = Invoke-Cli $exe @('inverse', '--mode', $case.Mode, '--a', (Join-Path $inputs $case.Input), '--format', 'csv', '--output', $output, '--force')
        [pscustomobject]@{
            Cli = $label; Case = $case.Name; Seconds = $run.Seconds; PeakWorkingSetMiB = $run.PeakWorkingSetMiB
            Status = $run.Status; Message = $run.Message
        }
    }
}

$comparisons = @()
if ($ReferenceCli) {
    foreach ($kind in 'int', 'fraction', 'hilbert') {
        foreach ($order in 8, 16, 32, 64) {
            foreach ($operation in 'inverse', 'determinant', 'rank', 'ref', 'rref') {
                $source = Join-Path $inputs "$kind-$order.csv"
                $hashes = foreach ($label in $programs.Keys) {
                    $output = Join-Path $destination "compare-$label-$kind-$order-$operation.csv"
                    $run = Invoke-Cli $programs[$label] @($operation, '--mode', 'exact', '--a', $source, '--format', 'csv', '--output', $output, '--force')
                    if ($run.Status -ne 'ok') { "$($run.Status): $($run.Message)" }
                    else { (Get-FileHash -LiteralPath $output -Algorithm SHA256).Hash }
                }
                $comparisons += [pscustomobject]@{
                    Input = "$kind-$order"; Operation = $operation; Current = $hashes[0]; Reference = $hashes[1]
                    Identical = $hashes[0] -eq $hashes[1]
                }
            }
        }
    }
}

$summary = [pscustomobject]@{
    Date = (Get-Date).ToString('s')
    Machine = (Get-CimInstance Win32_Processor | Select-Object -First 1).Name.Trim()
    LogicalProcessors = [Environment]::ProcessorCount
    Programs = $programs
    TimeoutSeconds = $TimeoutSeconds
    Timings = @($timings)
    ExactOutputComparisons = @($comparisons)
    AllExactOutputsIdentical = if ($ReferenceCli) { -not ($comparisons | Where-Object { -not $_.Identical }) } else { $null }
}
$summary | ConvertTo-Json -Depth 5 | Set-Content -LiteralPath (Join-Path $destination 'results.json') -Encoding utf8
$timings | Format-Table -AutoSize | Out-String -Width 200
if ($ReferenceCli) {
    "Exact outputs compared: $($comparisons.Count); identical: $(@($comparisons | Where-Object Identical).Count)"
}
