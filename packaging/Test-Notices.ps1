[CmdletBinding()]
param(
    # The published payload with GUI/ and CLI/ (as Build-Release.ps1 makes it): its *.deps.json say which .NET runtime
    # and runtime packs are shipped.
    [Parameter(Mandatory)][string]$PayloadDirectory
)
# Checks that THIRD-PARTY-NOTICES.txt, packaging/CLI-NOTICES.txt and licenses/ describe what is built and shipped:
# - the product version in both titles (Directory.Build.props);
# - the .NET runtime of the payload, its three license files and their content (the runtime pack in the NuGet cache);
# - the .NET SDK that global.json resolves to;
# - every NuGet package of the three applications' lock files and MSTest, with its version and its license (the
#   .nuspec in the NuGet cache: an expression, or a file that must equal the copy in licenses/);
# - WiX and the WiX UI extension that Build-Msi.ps1 uses.
# Any difference fails, with the whole list. A package with no rule below fails too: add the rule and the notice.
# The wording of the notices and the open questions in them are not checked.
$ErrorActionPreference = 'Stop'
$root = Split-Path $PSScriptRoot -Parent
$version = & (Join-Path $PSScriptRoot 'Get-ProductVersion.ps1')
$payload = (Resolve-Path -LiteralPath $PayloadDirectory).Path
$mainPath = Join-Path $root 'THIRD-PARTY-NOTICES.txt'
$cliPath = Join-Path $PSScriptRoot 'CLI-NOTICES.txt'
$main = Get-Content -Raw -LiteralPath $mainPath
$cli = Get-Content -Raw -LiteralPath $cliPath
$licenses = Join-Path $root 'licenses'
$problems = [Collections.Generic.List[string]]::new()

function Need([string]$Text, [string]$Phrase, [string]$Where) {
    if (-not $Text.Contains($Phrase)) { $problems.Add("${Where}: expected `"$Phrase`".") }
}
function Same-File([string]$Expected, [string]$Actual, [string]$What) {
    if (-not (Test-Path -LiteralPath $Actual -PathType Leaf)) { $problems.Add("${What}: licenses/$(Split-Path $Actual -Leaf) is missing."); return }
    if ((Get-FileHash -LiteralPath $Expected).Hash -ne (Get-FileHash -LiteralPath $Actual).Hash) {
        $problems.Add("${What}: licenses/$(Split-Path $Actual -Leaf) differs from $Expected.")
    }
}

# The NuGet cache: without it nothing can be checked, so stop.
$cacheLine = dotnet nuget locals global-packages -l | Select-String 'global-packages:'
if (-not $cacheLine) { throw 'Cannot find the NuGet global packages folder. Run dotnet restore first.' }
$cache = ($cacheLine.Line -replace '^.*global-packages:\s*', '').Trim()
function Package-Folder([string]$Id, [string]$Version) {
    $folder = Join-Path $cache "$($Id.ToLowerInvariant())/$($Version.ToLowerInvariant())"
    $nuspec = Join-Path $folder "$($Id.ToLowerInvariant()).nuspec"
    if (-not (Test-Path -LiteralPath $nuspec -PathType Leaf)) {
        throw "$Id $Version is not in the NuGet cache ($nuspec). Run dotnet restore (and dotnet publish for the runtime pack) first."
    }
    $folder
}
function License-Of([string]$Folder, [string]$Id) {
    $xml = [xml](Get-Content -Raw -LiteralPath (Join-Path $Folder "$($Id.ToLowerInvariant()).nuspec"))
    $license = $xml.package.metadata.license
    if ($license) { return [pscustomobject]@{ Type = $license.type; Value = $license.'#text' } }
    [pscustomobject]@{ Type = 'url'; Value = $xml.package.metadata.licenseUrl }
}

# 1. Titles.
$first = { param($text) ($text -split "`r?`n")[0] }
if ((& $first $main) -ne "Matrix Studio v$version — Third-party notices / 第三方授權") { $problems.Add("THIRD-PARTY-NOTICES.txt: the title is not for v$version.") }
if ((& $first $cli) -ne "Matrix Studio CLI v$version") { $problems.Add("CLI-NOTICES.txt: the title is not for v$version.") }

# 2. The .NET runtime of the payload and the Windows SDK projection.
$runtimes = @{}
$sdkRefs = @{}
foreach ($deps in Get-ChildItem -LiteralPath $payload -Recurse -Filter '*.deps.json') {
    foreach ($library in (Get-Content -Raw -LiteralPath $deps.FullName | ConvertFrom-Json).libraries.PSObject.Properties) {
        $id, $libraryVersion = $library.Name -split '/', 2
        if ($id -eq 'runtimepack.Microsoft.NETCore.App.Runtime.win-x64') { $runtimes[$libraryVersion] = $true }
        elseif ($id -eq 'runtimepack.Microsoft.Windows.SDK.NET.Ref') { $sdkRefs[$libraryVersion] = $true }
        elseif ($library.Value.type -eq 'runtimepack') { $problems.Add("$($deps.Name): runtime pack $($library.Name) has no rule in Test-Notices.ps1.") }
    }
}
if ($runtimes.Count -ne 1) { throw "Expected one .NET runtime in $payload, found: $($runtimes.Keys -join ', ')." }
$runtime = @($runtimes.Keys)[0]
$pack = Package-Folder 'Microsoft.NETCore.App.Runtime.win-x64' $runtime
$packLicense = License-Of $pack 'Microsoft.NETCore.App.Runtime.win-x64'
if ($packLicense.Value -ne 'MIT') { $problems.Add(".NET runtime pack ${runtime}: the package license is now $($packLicense.Value), not MIT.") }
foreach ($phrase in ".NET Runtime $runtime x64", "runtime/tree/v$runtime", "Microsoft .NET $runtime Windows x64", "DotNet-$runtime-Library-License.txt") { Need $main $phrase 'THIRD-PARTY-NOTICES.txt' }
foreach ($phrase in "apphost $runtime x64", "runtime/tree/v$runtime") { Need $cli $phrase 'CLI-NOTICES.txt' }
Same-File (Join-Path $pack 'LICENSE.TXT') (Join-Path $licenses "DotNet-$runtime-LICENSE.txt") ".NET $runtime"
Same-File (Join-Path $pack 'THIRD-PARTY-NOTICES.TXT') (Join-Path $licenses "DotNet-$runtime-NOTICE.txt") ".NET $runtime"
if (-not (Test-Path -LiteralPath (Join-Path $licenses "DotNet-$runtime-Library-License.txt"))) { $problems.Add(".NET ${runtime}: licenses/DotNet-$runtime-Library-License.txt is missing.") }
foreach ($stale in Get-ChildItem -LiteralPath $licenses -Filter 'DotNet-*' | Where-Object { -not $_.Name.StartsWith("DotNet-$runtime-") }) {
    $problems.Add("licenses/$($stale.Name) is for another .NET version than the shipped $runtime.")
}
foreach ($reference in $sdkRefs.Keys) { Need $main "Microsoft.Windows.SDK.NET.Ref $reference" 'THIRD-PARTY-NOTICES.txt' }

# 3. The .NET SDK that global.json picks.
Push-Location $root
try { $sdk = (dotnet --version).Trim() } finally { Pop-Location }
Need $main ".NET SDK $sdk" 'THIRD-PARTY-NOTICES.txt'

# 4. NuGet packages: name in the notices, license, and the license file in licenses/.
# Text: the phrase before the version. Notices: main, or both (also in the CLI ZIP). License: the expected expression,
# 'file:<prefix>' (the package's license file equals licenses/<prefix>…), or 'url'.
$rules = @{
    'FSharp.Core'                                   = @{ Text = 'FSharp.Core'; Both = $true; License = 'MIT'; File = 'FSharp.Core-{v}-LICENSE.txt' }
    'MathNet.Numerics'                              = @{ Text = 'Math.NET Numerics'; Both = $true; License = 'MIT'; File = 'MathNet.Numerics-{v}-LICENSE.txt' }
    'Microsoft.WindowsAppSDK.Base'                  = @{ Text = 'Windows App SDK'; License = 'file'; File = 'WindowsAppSDK-base-LICENSE.txt' }
    'Microsoft.WindowsAppSDK.DWrite'                = @{ Text = 'Windows App SDK'; License = 'file'; File = 'WindowsAppSDK-dwrite-LICENSE.txt' }
    'Microsoft.WindowsAppSDK.Foundation'            = @{ Text = 'Windows App SDK'; License = 'file'; File = 'WindowsAppSDK-foundation-LICENSE.txt' }
    'Microsoft.WindowsAppSDK.InteractiveExperiences' = @{ Text = 'Windows App SDK'; License = 'file'; File = 'WindowsAppSDK-interactiveexperiences-LICENSE.txt' }
    'Microsoft.WindowsAppSDK.WinUI'                 = @{ Text = 'Windows App SDK'; License = 'file'; File = 'WindowsAppSDK-winui-LICENSE.txt' }
    'Microsoft.Web.WebView2'                        = @{ Text = 'Microsoft WebView2 SDK'; License = 'file'; File = 'WebView2-{v}-LICENSE.txt' }
    'Microsoft.Windows.SDK.BuildTools'              = @{ Text = 'Windows SDK BuildTools'; License = 'url' }
    'Microsoft.Windows.SDK.BuildTools.MSIX'         = @{ Text = 'BuildTools.MSIX'; License = 'file' }
    'MSTest'                                        = @{ Text = 'MSTest'; License = 'MIT' }
}
$packages = @{}
foreach ($lock in Get-ChildItem -LiteralPath (Join-Path $root 'src') -Recurse -Filter 'packages.lock.json') {
    foreach ($framework in (Get-Content -Raw -LiteralPath $lock.FullName | ConvertFrom-Json).dependencies.PSObject.Properties) {
        foreach ($dependency in $framework.Value.PSObject.Properties) {
            if ($dependency.Value.type -ne 'Project') { $packages["$($dependency.Name)/$($dependency.Value.resolved)"] = $dependency.Name }
        }
    }
}
# Tests: only the test framework is named; its own dependencies are not shipped or redistributed.
foreach ($lock in Get-ChildItem -LiteralPath (Join-Path $root 'tests') -Recurse -Filter 'packages.lock.json') {
    foreach ($framework in (Get-Content -Raw -LiteralPath $lock.FullName | ConvertFrom-Json).dependencies.PSObject.Properties) {
        $test = $framework.Value.PSObject.Properties['MSTest']
        if ($test) { $packages["MSTest/$($test.Value.resolved)"] = 'MSTest' }
    }
}
foreach ($key in $packages.Keys | Sort-Object) {
    $id = $packages[$key]
    $packageVersion = $key.Substring($id.Length + 1)
    $rule = $rules[$id]
    if (-not $rule) { $problems.Add("Package $id $packageVersion has no rule in Test-Notices.ps1 and no notice."); continue }
    Need $main "$($rule.Text) $packageVersion" 'THIRD-PARTY-NOTICES.txt'
    if ($rule.Both) { Need $cli "$($rule.Text) $packageVersion" 'CLI-NOTICES.txt' }
    $folder = Package-Folder $id $packageVersion
    $license = License-Of $folder $id
    switch ($rule.License) {
        'url' { if ($license.Type -ne 'url') { $problems.Add("$id ${packageVersion}: the package now declares a $($license.Type) license.") } }
        'file' {
            if ($license.Type -ne 'file') { $problems.Add("$id ${packageVersion}: the package now declares $($license.Type) $($license.Value), not a license file.") }
            elseif ($rule.File) { Same-File (Join-Path $folder $license.Value) (Join-Path $licenses ($rule.File -replace '\{v\}', $packageVersion)) "$id $packageVersion" }
        }
        default {
            if ($license.Type -ne 'expression' -or $license.Value -ne $rule.License) { $problems.Add("$id ${packageVersion}: the package license is $($license.Type) $($license.Value), not $($rule.License).") }
            elseif ($rule.File -and -not (Test-Path -LiteralPath (Join-Path $licenses ($rule.File -replace '\{v\}', $packageVersion)))) {
                $problems.Add("$id ${packageVersion}: licenses/$($rule.File -replace '\{v\}', $packageVersion) is missing.")
            }
        }
    }
}

# 5. WiX: the tool on this machine and the extension Build-Msi.ps1 names.
$wix = Get-Command wix -ErrorAction SilentlyContinue
if (-not $wix) { $problems.Add('wix is not installed; the notices name the WiX version that builds the MSI.') }
else { Need $main "WiX $(((& wix --version) -split '\+')[0])" 'THIRD-PARTY-NOTICES.txt' }
$extension = Select-String -LiteralPath (Join-Path $PSScriptRoot 'Build-Msi.ps1') -Pattern 'WixToolset\.UI\.wixext/([0-9.]+)'
if (-not $extension) { $problems.Add('Build-Msi.ps1 no longer names WixToolset.UI.wixext/<version>.') }
else { Need $main "WixToolset.UI.wixext $($extension.Matches[0].Groups[1].Value)" 'THIRD-PARTY-NOTICES.txt' }

if ($problems.Count) { throw "The third-party notices do not match the build ($($problems.Count)):`n  " + ($problems -join "`n  ") }
"Notices match: Matrix Studio $version, .NET $runtime, SDK $sdk, $($packages.Count) packages."
