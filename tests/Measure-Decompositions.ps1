[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$Cli,
    [Parameter(Mandatory)][string]$OutputDirectory,
    [int[]]$Sizes = @(500, 1000),
    [string[]]$Operations = @('inverse', 'svd', 'eigen'),
    [int]$TimeoutSeconds = 120
)

# Times one CLI run per operation and size in floating-point mode, from process start to the
# written result file, and samples the peak working set. A run over the time limit is stopped
# and recorded as a timeout. Companion to Measure-Performance.ps1, which covers multiplication.

$ErrorActionPreference = 'Stop'
$exe = (Resolve-Path -LiteralPath $Cli).Path
$destination = [IO.Path]::GetFullPath($OutputDirectory)
if (Test-Path -LiteralPath $destination) { throw "Use a new output directory." }
$null = New-Item -ItemType Directory $destination
$culture = [Globalization.CultureInfo]::InvariantCulture

function Write-Matrix([int]$size, [string]$path) {
    # Deterministic, diagonally dominant and non-symmetric: invertible, with a general eigenproblem.
    $writer = [IO.StreamWriter]::new($path)
    try {
        $cells = [string[]]::new($size)
        for ($row = 0; $row -lt $size; $row++) {
            for ($col = 0; $col -lt $size; $col++) {
                $value = ((($row * 31 + $col * 17) % 23) - 11) / 10.0
                if ($row -eq $col) { $value += $size }
                $cells[$col] = $value.ToString('R', $culture)
            }
            $writer.WriteLine([string]::Join(',', $cells))
        }
    }
    finally { $writer.Dispose() }
}

function Test-InverseColumn([string]$matrixPath, [string]$resultPath, [int]$size) {
    # Independent spot check: row 1 of A times column 1 of the inverse must be 1.
    $reader = [IO.StreamReader]::new($matrixPath)
    try { $firstRow = $reader.ReadLine().Split(',') | ForEach-Object { [double]::Parse($_, $culture) } }
    finally { $reader.Dispose() }
    $column = foreach ($line in [IO.File]::ReadLines($resultPath)) {
        $text = $line.Trim()
        if ($text.Length -eq 0) { continue }
        [double]::Parse(($text -split '\s+')[0], $culture)
    }
    if ($column.Count -ne $size) { return $null }
    $sum = 0.0
    for ($k = 0; $k -lt $size; $k++) { $sum += $firstRow[$k] * $column[$k] }
    return $sum
}

$measurements = foreach ($size in $Sizes) {
    $inputFile = Join-Path $destination "A-$size.csv"
    Write-Matrix $size $inputFile
    foreach ($operation in $Operations) {
        $outputFile = Join-Path $destination "$operation-$size.txt"
        $info = [Diagnostics.ProcessStartInfo]::new($exe)
        $info.RedirectStandardError = $true
        $info.RedirectStandardOutput = $true
        foreach ($arg in @($operation, '--a', $inputFile, '--mode', 'float', '--output', $outputFile)) { $info.ArgumentList.Add($arg) }
        $watch = [Diagnostics.Stopwatch]::StartNew()
        $process = [Diagnostics.Process]::Start($info)
        $status = 'ok'
        $peak = 0L
        $check = $null
        try {
            $errorText = $process.StandardError.ReadToEndAsync()
            $null = $process.StandardOutput.ReadToEndAsync()
            while (-not $process.HasExited) {
                try {
                    $process.Refresh()
                    $peak = [Math]::Max($peak, $process.PeakWorkingSet64)
                }
                catch [InvalidOperationException] {
                    if (-not $process.HasExited) { throw }
                }
                if ($watch.Elapsed.TotalSeconds -gt $TimeoutSeconds) {
                    $process.Kill()
                    $null = $process.WaitForExit(5000)
                    $status = 'timeout'
                    break
                }
                $null = $process.WaitForExit(10)
            }
            $watch.Stop()
            if ($status -eq 'ok' -and $process.ExitCode -ne 0) {
                $status = "exit $($process.ExitCode): $($errorText.GetAwaiter().GetResult().Trim())"
            }
            if ($status -eq 'ok' -and $operation -eq 'inverse') {
                $check = Test-InverseColumn $inputFile $outputFile $size
                if ($null -eq $check -or [Math]::Abs($check - 1) -gt 1e-9) { $status = "spot check failed ($check)" }
            }
        }
        finally {
            $process.Dispose()
            # Results of a 1000 × 1000 SVD run to tens of megabytes; only the measurements are kept.
            if (Test-Path -LiteralPath $outputFile) { Remove-Item -LiteralPath $outputFile }
        }
        [pscustomobject]@{
            Operation = $operation
            MatrixOrder = $size
            Status = $status
            ElapsedMilliseconds = if ($status -eq 'timeout') { $null } else { [math]::Round($watch.Elapsed.TotalMilliseconds, 1) }
            PeakWorkingSetMiB = if ($peak -gt 0) { [math]::Round($peak / 1MB, 2) } else { $null }
            InverseRowColumnCheck = $check
        }
        Write-Host ("{0,-8} {1,5}  {2}  {3} ms" -f $operation, $size, $status, [math]::Round($watch.Elapsed.TotalMilliseconds))
    }
    Remove-Item -LiteralPath $inputFile
}
$environment = [pscustomobject]@{
    Measured = (Get-Date).ToString('yyyy-MM-dd HH:mm', $culture)
    Os = [Environment]::OSVersion.VersionString
    Processor = (Get-CimInstance Win32_Processor | Select-Object -First 1).Name.Trim()
    LogicalProcessors = [Environment]::ProcessorCount
    MemoryGiB = [math]::Round((Get-CimInstance Win32_ComputerSystem).TotalPhysicalMemory / 1GB, 1)
    CliVersion = (& $exe --version 2>&1 | Select-Object -First 1)
    TimeoutSeconds = $TimeoutSeconds
}
[pscustomobject]@{ Environment = $environment; Measurements = @($measurements) } |
    ConvertTo-Json -Depth 4 | Set-Content -LiteralPath (Join-Path $destination 'performance.json') -Encoding utf8
$measurements | Format-Table -AutoSize
