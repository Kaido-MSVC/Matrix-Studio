[CmdletBinding()]
param(
    # The CLI to measure (a self-contained publish, as in the Portable ZIP).
    [Parameter(Mandatory)][string]$Cli,
    # A new, empty directory for the inputs, outputs and results.json.
    [Parameter(Mandatory)][string]$OutputDirectory,
    [int]$TimeoutSeconds = 120
)

# Timings of the v0.5.0 exact operations (stage 1: LU; stage 2: subspaces; stage 3: adjugate, cofactor expansion, Cramer's rule). Each case runs once; the time includes process start-up,
# as a user sees it, and the memory is the highest working set sampled. Later stages add their operations here.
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

# Inputs: fixed seed, −99 to 99 integers and the Hilbert matrix 1/(i+j+1).
$rng = [Random]::new(20261208)
Write-Matrix (Join-Path $inputs 'int-64.csv') 64 { param($r, $c) [string]$rng.Next(-99, 100) }
Write-Matrix (Join-Path $inputs 'hilbert-64.csv') 64 { param($r, $c) "1/$($r + $c + 1)" }
Write-Matrix (Join-Path $inputs 'fraction-64.csv') 64 { param($r, $c) "$($rng.Next(-99, 100))/$($rng.Next(1, 13))" }
$writer = [IO.StreamWriter]::new((Join-Path $inputs 'b-64.csv'))
try { for ($r = 0; $r -lt 64; $r++) { $writer.WriteLine([string]$rng.Next(-99, 100)) } } finally { $writer.Dispose() }

# Operation, input, target in seconds.
$cases = @(
    @{ Name = 'lu-exact-int-64'; Operation = 'lu'; Input = 'int-64.csv'; Target = 0.5 }
    # 0.8 s since 2026-12-11 (report section 5): the REF of the same Hilbert matrix alone takes 0.58–0.68 s.
    @{ Name = 'lu-exact-hilbert-64'; Operation = 'lu'; Input = 'hilbert-64.csv'; Target = 0.8 }
    @{ Name = 'subspaces-exact-int-64'; Operation = 'subspaces'; Input = 'int-64.csv'; Target = 0.8 }
    @{ Name = 'subspaces-exact-hilbert-64'; Operation = 'subspaces'; Input = 'hilbert-64.csv'; Target = 2.0 }
    @{ Name = 'adjugate-exact-int-64'; Operation = 'adjugate'; Input = 'int-64.csv'; Target = 0.6 }
    @{ Name = 'adjugate-exact-fraction-64'; Operation = 'adjugate'; Input = 'fraction-64.csv'; Target = 0.9 }
    # 1.2 s since 2026-12-11 (report section 5): about 9.4 MB of output, mostly large integers written as text.
    @{ Name = 'adjugate-exact-hilbert-64'; Operation = 'adjugate'; Input = 'hilbert-64.csv'; Target = 1.2 }
    @{ Name = 'cofactor-expansion-exact-int-64'; Operation = 'cofactor-expansion'; Input = 'int-64.csv'; Target = 2.0 }
    @{ Name = 'cofactor-expansion-exact-hilbert-64'; Operation = 'cofactor-expansion'; Input = 'hilbert-64.csv'; Target = 4.5 }
    @{ Name = 'cramer-exact-int-64'; Operation = 'cramer'; Input = 'int-64.csv'; B = 'b-64.csv'; Target = 0.8 }
)
$exe = (Resolve-Path -LiteralPath $Cli).Path
# One untimed start first, so the first case does not pay for a cold disk cache.
$null = Invoke-Cli $exe @('--version')
$timings = foreach ($case in $cases) {
    $output = Join-Path $destination "$($case.Name).json"
    $arguments = @($case.Operation, '--mode', 'exact', '--a', (Join-Path $inputs $case.Input), '--format', 'json', '--output', $output, '--force')
    if ($case.B) { $arguments += @('--b', (Join-Path $inputs $case.B)) }
    $run = Invoke-Cli $exe $arguments
    [pscustomobject]@{
        Case = $case.Name; Seconds = $run.Seconds; TargetSeconds = $case.Target; PeakWorkingSetMiB = $run.PeakWorkingSetMiB
        Status = $run.Status; MeetsTarget = $run.Status -eq 'ok' -and $run.Seconds -le $case.Target; Message = $run.Message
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
