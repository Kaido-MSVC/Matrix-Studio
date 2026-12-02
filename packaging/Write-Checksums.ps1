[CmdletBinding()]
param([Parameter(Mandatory)][string]$OutputDirectory)
$ErrorActionPreference = 'Stop'
$version = & (Join-Path $PSScriptRoot 'Get-ProductVersion.ps1')
$names = "MatrixStudio-CLI-v$version-win-x64-Portable.zip",
    "MatrixStudio-v$version-win-x64-Portable.zip", "MatrixStudio-v$version-win-x64.msi"
$manifest = foreach ($name in $names) {
    $path = Join-Path $OutputDirectory $name
    if (Test-Path -LiteralPath $path -PathType Leaf) {
        "$((Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash.ToLowerInvariant())  $name"
    }
}
$manifest | Set-Content -LiteralPath (Join-Path $OutputDirectory 'SHA256SUMS.txt') -Encoding utf8
