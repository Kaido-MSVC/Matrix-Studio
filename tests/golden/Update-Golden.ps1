param(
    # A new, empty directory: the outputs of every case are written here, never into expected/.
    [Parameter(Mandatory)][string]$OutputDirectory,
    # The CLI to run; by default the Release build of this repository.
    [string]$Cli = (Join-Path $PSScriptRoot '..\..\src\MatrixStudio.CLI\bin\Release\net11.0\matrixstudio-cli.exe')
)
# Golden outputs (docs/COMPATIBILITY.md, section 9): runs every case of cases.txt and lists the files that differ from
# expected/ (the product version in "Matrix Studio X.Y.Z" ignored, as the test does). It changes nothing in this folder:
# to update a golden file, review the difference, copy the new file over the old one yourself and add a CHANGELOG entry.
$ErrorActionPreference = 'Stop'
$OutputDirectory = [IO.Path]::GetFullPath($OutputDirectory)
if ((Test-Path -LiteralPath $OutputDirectory) -and (Get-ChildItem -LiteralPath $OutputDirectory -Force)) {
    throw "Not empty: $OutputDirectory"
}
$null = New-Item -ItemType Directory -Force $OutputDirectory
$exe = (Resolve-Path -LiteralPath $Cli).Path
$inputs = Join-Path $PSScriptRoot 'inputs'
$expected = Join-Path $PSScriptRoot 'expected'
$latin1 = [Text.Encoding]::Latin1
function Read-Normalized([string]$Path) {
    $latin1.GetString([IO.File]::ReadAllBytes($Path)) -replace 'Matrix Studio \d+\.\d+\.\d+', 'Matrix Studio <version>'
}
$same = 0
$problems = [Collections.Generic.List[string]]::new()
foreach ($line in Get-Content -LiteralPath (Join-Path $PSScriptRoot 'cases.txt')) {
    if ($line -match '^\s*(#|$)') { continue }
    $name, $code, $arguments = $line -split '\s+'
    $output = Join-Path $OutputDirectory $name
    $all = @($arguments | ForEach-Object { $_.Replace('{in}', $inputs) }) + @('--output', $output, '--force')
    $null = & $exe @all 2>&1
    if ($LASTEXITCODE -ne [int]$code) { $problems.Add("EXIT ${LASTEXITCODE} (expected $code): $name"); continue }
    if ([int]$code -ne 0) { $same++; continue }
    $old = Join-Path $expected $name
    if (-not (Test-Path -LiteralPath $old)) { $problems.Add("NEW: $name"); continue }
    if ((Read-Normalized $old) -ceq (Read-Normalized $output)) { $same++ } else { $problems.Add("DIFFERENT: $name") }
}
"Same as expected/: $same; to review: $($problems.Count). New outputs in $OutputDirectory"
$problems
if ($problems.Count -gt 0) { exit 1 }
