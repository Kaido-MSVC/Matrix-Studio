[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$Cli,
    # A new directory for the inputs, the outputs and results.json / results.csv.
    [Parameter(Mandatory)][string]$OutputDirectory,
    [int[]]$Order = @(2000),
    [string[]]$Operation = @('determinant', 'lu', 'inverse'),
    [int]$TimeoutSeconds = 1800,
    # Run without --yes: the CLI counts the input and prints its estimate, and a large calculation stops with exit
    # code 2 before anything is loaded (a small one runs). For orders this computer should not try.
    [switch]$EstimateOnly
)

# Large floating-point calculations end to end through the CLI (v0.7.0 stage 1): time with process start, the
# highest working set, the size of the output, the relative residual the CLI reports, and its own estimate. With
# --yes a run larger than half of the available memory is not stopped: look at the estimate first (-EstimateOnly).
# Not part of the baseline.
$ErrorActionPreference = 'Stop'
$exe = (Resolve-Path -LiteralPath $Cli).Path
$destination = [IO.Path]::GetFullPath($OutputDirectory)
if (Test-Path -LiteralPath $destination) { throw "Use a new output directory." }
$null = New-Item -ItemType Directory $destination
$invariant = [Globalization.CultureInfo]::InvariantCulture

# Uniform in [-1, 1) / n, plus 1 on the diagonal: diagonally dominant, so every operation is well conditioned and
# the determinant stays finite (the feasibility input, with n on the diagonal, overflows from about 1000 on).
function Write-Input([string]$Path, [int]$Rows, [int]$Columns, [int]$Seed) {
    $rng = [Random]::new($Seed)
    $writer = [IO.StreamWriter]::new($Path)
    try {
        $row = [string[]]::new($Columns)
        for ($r = 0; $r -lt $Rows; $r++) {
            for ($c = 0; $c -lt $Columns; $c++) {
                $value = ($rng.NextDouble() * 2 - 1) / $Rows
                if ($r -eq $c) { $value += 1 }
                $row[$c] = $value.ToString('R', $invariant)
            }
            $writer.WriteLine([string]::Join(',', $row))
        }
    }
    finally { $writer.Dispose() }
}

function Invoke-Measured([string[]]$Arguments) {
    $info = [Diagnostics.ProcessStartInfo]::new($exe)
    $info.RedirectStandardError = $true
    $info.RedirectStandardOutput = $true
    $info.RedirectStandardInput = $true
    foreach ($argument in $Arguments) { $info.ArgumentList.Add($argument) }
    $watch = [Diagnostics.Stopwatch]::StartNew()
    $process = [Diagnostics.Process]::Start($info)
    try {
        $process.StandardInput.Close()
        $errorText = $process.StandardError.ReadToEndAsync()
        $outputText = $process.StandardOutput.ReadToEndAsync()
        $peak = 0L; $timedOut = $false
        while (-not $process.HasExited) {
            try { $process.Refresh(); $peak = [Math]::Max($peak, $process.PeakWorkingSet64) }
            catch [InvalidOperationException] { if (-not $process.HasExited) { throw } }
            if ($watch.Elapsed.TotalSeconds -gt $TimeoutSeconds) { $process.Kill($true); $timedOut = $true; break }
            $null = $process.WaitForExit(20)
        }
        $process.WaitForExit()
        $null = $outputText.GetAwaiter().GetResult()
        [pscustomobject]@{
            Seconds = [math]::Round($watch.Elapsed.TotalSeconds, 2)
            PeakMiB = [math]::Round($peak / 1MB, 0)
            Status = if ($timedOut) { 'timeout' } else { "exit $($process.ExitCode)" }
            Errors = $errorText.GetAwaiter().GetResult().Trim()
        }
    }
    finally { $process.Dispose() }
}

"Measuring $(& $exe --version)"
$results = [Collections.Generic.List[object]]::new()
foreach ($n in $Order) {
    $a = Join-Path $destination "a-$n.csv"
    Write-Input $a $n $n (20261215 + $n)
    $b = Join-Path $destination "b-$n.csv"
    Write-Input $b $n 1 (20261216 + $n)
    foreach ($name in $Operation) {
        # Several outputs need JSON, which also is the largest file; one output is written as CSV.
        $format = if ($name -in 'lu', 'qr', 'svd', 'eigen', 'quadratic-form', 'subspaces') { 'json' } else { 'csv' }
        # Every run overwrites the same file (hundreds of MiB each at 2000).
        $output = Join-Path $destination "output.$format"
        $arguments = @($name, '--mode', 'float', '--a', $a, '--format', $format, '--output', $output, '--force', '--max-dim', "$([Math]::Max($n, 2000))")
        if (-not $EstimateOnly) { $arguments += '--yes' }
        if ($name -eq 'multiply') { $arguments += @('--b', $a) }
        elseif ($name -in 'solve', 'least-squares', 'span', 'coordinates') { $arguments += @('--b', $b) }
        $run = Invoke-Measured $arguments
        $size = if ($run.Status -eq 'exit 0') { [math]::Round((Get-Item -LiteralPath $output).Length / 1MB, 1) } else { 0 }
        $residual = if ($run.Errors -match 'Relative residual = (\S+)') { $Matches[1] } else { '' }
        $estimate = if ($run.Errors -match 'Estimated: ([^\r\n]+)') { $Matches[1] } else { '' }
        $results.Add([pscustomobject]@{ Operation = $name; Order = $n; Seconds = $run.Seconds; PeakMiB = $run.PeakMiB
            InputMiB = [math]::Round((Get-Item -LiteralPath $a).Length / 1MB, 1); OutputMiB = $size
            Residual = $residual; Estimate = $estimate; Status = $run.Status; Errors = $run.Errors })
        $results | ConvertTo-Json -Depth 3 | Set-Content -LiteralPath (Join-Path $destination 'results.json') -Encoding utf8
        "$name $n : $($run.Seconds) s, $($run.PeakMiB) MiB, output $size MiB, residual $residual, $($run.Status); estimate: $estimate"
    }
}
$results | Select-Object Operation, Order, Seconds, PeakMiB, InputMiB, OutputMiB, Residual, Estimate, Status |
    Export-Csv -LiteralPath (Join-Path $destination 'results.csv') -Encoding utf8
