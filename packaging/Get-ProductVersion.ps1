# Returns the product version (for example 0.2.0) from Directory.Build.props, the single source
# that the GUI, the CLI and the packaging scripts share.
$ErrorActionPreference = 'Stop'
$props = Join-Path (Split-Path $PSScriptRoot -Parent) 'Directory.Build.props'
$version = ([xml](Get-Content -Raw -LiteralPath $props)).Project.PropertyGroup.Version | Where-Object { $_ } | Select-Object -First 1
if ($version -notmatch '^\d+\.\d+\.\d+$') { throw "Directory.Build.props must set Version as MAJOR.MINOR.PATCH (found '$version')." }
$version
