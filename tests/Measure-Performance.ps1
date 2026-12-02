[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$Cli,
    [Parameter(Mandatory)][string]$OutputDirectory
)

$ErrorActionPreference = 'Stop'
$exe = (Resolve-Path -LiteralPath $Cli).Path
$destination = [IO.Path]::GetFullPath($OutputDirectory)
if (Test-Path -LiteralPath $destination) { throw "Use a new output directory." }
$null = New-Item -ItemType Directory $destination
$measurements = foreach ($size in 10,100,500,1000) {
    $inputFile = Join-Path $destination "A-$size.csv"
    $outputFile = Join-Path $destination "A2-$size.txt"
    $source = [IO.StreamWriter]::new($inputFile)
    try {
        $cells = [string[]]::new($size)
        for ($row=0; $row -lt $size; $row++) {
            for ($col=0; $col -lt $size; $col++) { $cells[$col] = [string](($row + $col) % 7 - 3) }
            $source.WriteLine([string]::Join(',', $cells))
        }
    }
    finally { $source.Dispose() }
    $info = [Diagnostics.ProcessStartInfo]::new($exe)
    $info.RedirectStandardError = $true
    $info.RedirectStandardOutput = $true
    foreach ($arg in @('multiply','--a',$inputFile,'--b',$inputFile,'--output',$outputFile)) {
        $info.ArgumentList.Add($arg)
    }
    $watch = [Diagnostics.Stopwatch]::StartNew()
    $process = [Diagnostics.Process]::Start($info)
    try {
        $errorText = $process.StandardError.ReadToEndAsync()
        $stdout = $process.StandardOutput.ReadToEndAsync()
        $peak = 0L
        while (-not $process.HasExited) {
            try {
                $process.Refresh()
                $peak = [Math]::Max($peak, $process.PeakWorkingSet64)
            }
            catch [InvalidOperationException] {
                if (-not $process.HasExited) { throw }
            }
            if ($watch.ElapsedMilliseconds -gt 55000) { $process.Kill(); throw "Benchmark exceeded 55 seconds." }
            $null = $process.WaitForExit(10)
        }
        $watch.Stop()
        if ($process.ExitCode -ne 0) { throw "Benchmark failed with $($process.ExitCode): $($errorText.GetAwaiter().GetResult())" }
        if ($peak -le 0) { throw "No working-set sample was available for size $size." }
        $reader = [IO.StreamReader]::new($outputFile)
        try { $actual = [int]$reader.ReadLine().Split(' ')[0] }
        finally { $reader.Dispose() }
        $expected = 0
        for ($k=0; $k -lt $size; $k++) { $v = $k % 7 - 3; $expected += $v * $v }
        if ($actual -ne $expected) { throw "Independent spot check failed for $size" }
        [pscustomobject]@{
            MatrixOrder=$size
            ElapsedMilliseconds=[math]::Round($watch.Elapsed.TotalMilliseconds,1)
            PeakWorkingSetMiB=[math]::Round($peak / 1MB,2)
            VerifiedElementA2_11=$actual
        }
    }
    finally { $process.Dispose() }
}
$measurements | ConvertTo-Json | Set-Content -LiteralPath (Join-Path $destination 'performance.json')
$measurements | Format-Table -AutoSize
