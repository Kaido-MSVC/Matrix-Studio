[CmdletBinding()]
param([Parameter(Mandatory)][string]$OutputDirectory)
$ErrorActionPreference = 'Stop'
$names = 'MatrixStudio-CLI-v0.1.0-win-x64-Portable.zip',
    'MatrixStudio-v0.1.0-win-x64-Portable.zip', 'MatrixStudio-v0.1.0-win-x64.msi'
$manifest = foreach ($name in $names) {
    $path = Join-Path $OutputDirectory $name
    if (Test-Path -LiteralPath $path -PathType Leaf) {
        "$((Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash.ToLowerInvariant())  $name"
    }
}
$manifest | Set-Content -LiteralPath (Join-Path $OutputDirectory 'SHA256SUMS.txt') -Encoding utf8
