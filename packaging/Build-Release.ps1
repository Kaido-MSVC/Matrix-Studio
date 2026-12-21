[CmdletBinding()]
param(
    [string]$OutputDirectory,
    [string]$ExistingPayloadDirectory
)

$ErrorActionPreference = 'Stop'
$root = Split-Path $PSScriptRoot -Parent
$version = & (Join-Path $PSScriptRoot 'Get-ProductVersion.ps1')
if (-not $OutputDirectory) { $OutputDirectory = Join-Path $root "artifacts/v$version" }
$output = [IO.Path]::GetFullPath($OutputDirectory)
if (Test-Path -LiteralPath $output) { throw "Output directory already exists: $output" }
if ($ExistingPayloadDirectory) {
    $existing = (Resolve-Path -LiteralPath $ExistingPayloadDirectory).Path
    foreach ($entry in 'GUI/MatrixStudio.exe', 'CLI/matrixstudio-cli.exe') {
        if (!(Test-Path -LiteralPath (Join-Path $existing $entry) -PathType Leaf)) {
            throw "Existing payload is missing $entry."
        }
    }
}
$null = New-Item -ItemType Directory -Path $output
$payload = Join-Path $output 'portable'
$null = New-Item -ItemType Directory -Path $payload
foreach ($project in 'GUI','CLI') {
    $destination = Join-Path $payload $project
    if ($ExistingPayloadDirectory) {
        Copy-Item -LiteralPath (Join-Path $existing $project) -Destination $destination -Recurse
        continue
    }
    dotnet publish (Join-Path $root "src/MatrixStudio.$project") -c Release -r win-x64 --self-contained true -p:Platform=x64 -p:DebugType=None -p:DebugSymbols=false -p:RestoreLockedMode=true -o $destination
    if ($LASTEXITCODE -ne 0) { throw "dotnet publish failed for $project" }
}
Copy-Item -LiteralPath (Join-Path $root 'LICENSE'), (Join-Path $root 'THIRD-PARTY-NOTICES.txt') -Destination $payload
Copy-Item -LiteralPath (Join-Path $root 'licenses') -Destination $payload -Recurse
Copy-Item -LiteralPath (Join-Path $root 'THIRD-PARTY-NOTICES.txt') -Destination (Join-Path $payload 'GUI') -Force
# Notices that do not match what was published stop the release here, before any ZIP is made.
& (Join-Path $PSScriptRoot 'Test-Notices.ps1') -PayloadDirectory $payload
$zip = Join-Path $output "MatrixStudio-v$version-win-x64-Portable.zip"
[IO.Compression.ZipFile]::CreateFromDirectory($payload, $zip, [IO.Compression.CompressionLevel]::Optimal, $false)
$cliZip = Join-Path $output "MatrixStudio-CLI-v$version-win-x64-Portable.zip"
$archive = [IO.Compression.ZipFile]::Open($cliZip, [IO.Compression.ZipArchiveMode]::Create)
try {
    foreach ($file in Get-ChildItem (Join-Path $payload 'CLI') -File -Recurse) {
        $relative = [IO.Path]::GetRelativePath((Join-Path $payload 'CLI'), $file.FullName).Replace('\', '/')
        $null = [IO.Compression.ZipFileExtensions]::CreateEntryFromFile($archive, $file.FullName, $relative)
    }
    $null = [IO.Compression.ZipFileExtensions]::CreateEntryFromFile($archive, (Join-Path $root 'LICENSE'), 'LICENSE')
    $null = [IO.Compression.ZipFileExtensions]::CreateEntryFromFile($archive, (Join-Path $PSScriptRoot 'CLI-NOTICES.txt'), 'THIRD-PARTY-NOTICES.txt')
    foreach ($file in Get-ChildItem (Join-Path $root 'licenses') -File | Where-Object Name -match '^(DotNet|FSharp|MathNet)') {
        $null = [IO.Compression.ZipFileExtensions]::CreateEntryFromFile($archive, $file.FullName, "licenses/$($file.Name)")
    }
}
finally { $archive.Dispose() }
& (Join-Path $PSScriptRoot 'Write-Checksums.ps1') -OutputDirectory $output
