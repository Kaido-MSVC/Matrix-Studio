[CmdletBinding()]
param([Parameter(Mandatory)][string]$OutputDirectory)

$ErrorActionPreference = 'Stop'
$output = [IO.Path]::GetFullPath($OutputDirectory)
$payload = Join-Path $output 'portable'
if (-not (Test-Path -LiteralPath (Join-Path $payload 'GUI/MatrixStudio.exe'))) { throw "Run Build-Release.ps1 first." }
$productVersion = & (Join-Path $PSScriptRoot 'Get-ProductVersion.ps1')
$destination = Join-Path $output "MatrixStudio-v$productVersion-win-x64.msi"
if (Test-Path -LiteralPath $destination) { throw "MSI already exists: $destination" }
$version = wix --version
if ($LASTEXITCODE -ne 0 -or $version -notmatch '^7\.0\.1\+') { throw "WiX 7.0.1 is required." }
$extensions = wix extension list -g
if ($LASTEXITCODE -ne 0 -or $extensions -notmatch 'WixToolset\.UI\.wixext 7\.0\.1') { throw "WixToolset.UI.wixext 7.0.1 is required." }
$root = Split-Path $PSScriptRoot -Parent
$work = Join-Path $output 'msi-build'
$null = New-Item -ItemType Directory -Path $work -Force
$terms = Join-Path $work 'terms.rtf'
Add-Type -AssemblyName System.Windows.Forms
$reader = [Windows.Forms.RichTextBox]::new()
try {
    $reader.LoadFile((Join-Path $root 'licenses/WindowsSDK-26100-LICENSE.rtf'))
    $windowsSdkTerms = $reader.Text
}
finally { $reader.Dispose() }
# The .NET Library License of the shipped runtime; Test-Notices.ps1 (run by Build-Release.ps1) checks its version.
$libraryLicense = @(Get-ChildItem -LiteralPath (Join-Path $root 'licenses') -Filter 'DotNet-*-Library-License.txt')
if ($libraryLicense.Count -ne 1) { throw "Expected one licenses/DotNet-*-Library-License.txt, found $($libraryLicense.Count)." }
$sections = @(
    "Matrix Studio v$productVersion",
    'The project license covers Matrix Studio source. By selecting the acceptance checkbox, you agree to the separate Microsoft terms shown below for the bundled components.',
    (Get-Content -Raw -LiteralPath (Join-Path $root 'LICENSE')),
    (Get-Content -Raw -LiteralPath (Join-Path $root 'licenses/WindowsAppSDK-winui-LICENSE.txt')),
    $windowsSdkTerms,
    (Get-Content -Raw -LiteralPath $libraryLicense[0].FullName)
)
$doc = [System.Text.StringBuilder]::new()
[void]$doc.Append('{\rtf1\ansi\ansicpg1252\deff0{\fonttbl{\f0 Segoe UI;}}\fs18 ')
foreach ($section in $sections) {
    $escaped = $section.Replace('\', '\\').Replace('{', '\{').Replace('}', '\}').Replace([string][char]9, '\tab ').Replace([string][char]13, '').Replace([string][char]10, "\par" + [Environment]::NewLine)
    foreach ($char in $escaped.ToCharArray()) {
        if ([int]$char -gt 127) { [void]$doc.Append("\u$([int][char]$char)?") }
        else { [void]$doc.Append($char) }
    }
    [void]$doc.Append('\par\par ')
}
[void]$doc.Append('}')
[IO.File]::WriteAllText($terms, $doc.ToString(), [Text.Encoding]::ASCII)
$cache = Join-Path $work 'cab-cache'
$null = New-Item -ItemType Directory -Path $cache -Force

function Set-WinUiFileLanguages([string]$Msi) {
    # Windows Installer rejects these specific WinUI language lists/IDs.
    # Normalize the File table metadata while keeping all payload files byte-identical.
    $installer = New-Object -ComObject WindowsInstaller.Installer
    $database = $installer.OpenDatabase($Msi, 1)
    $view = $database.OpenView('SELECT File,FileName,Language FROM File')
    $view.Execute()
    $ids = [Collections.Generic.List[string]]::new()
    while ($record = $view.Fetch()) {
        $name = ($record.StringData(2) -split '\|')[-1]
        $language = $record.StringData(3)
        if (($name -in 'Microsoft.ui.xaml.dll','Microsoft.UI.Xaml.Phone.dll' -and $language.Length -gt 20) -or
            ($name -in 'Microsoft.ui.xaml.dll.mui','Microsoft.UI.Xaml.Phone.dll.mui' -and $language -in '1152','1153','1169')) {
            $ids.Add($record.StringData(1))
        }
        $null = [Runtime.InteropServices.Marshal]::FinalReleaseComObject($record)
    }
    $view.Close()
    if ($ids.Count -ne 8) { throw "Unexpected WinUI File table language inventory: $($ids.Count)" }
    $change = $database.OpenView('UPDATE File SET Language = ? WHERE File = ?')
    $values = $installer.CreateRecord(2)
    foreach ($id in $ids) {
        $values.StringData(1) = '0'
        $values.StringData(2) = $id
        $change.Execute($values)
    }
    $change.Close()
    $database.Commit()
    foreach ($object in $values,$change,$view,$database,$installer) {
        $null = [Runtime.InteropServices.Marshal]::FinalReleaseComObject($object)
    }
}

$arguments = @('build', (Join-Path $PSScriptRoot 'MatrixStudio.wxs'), '-arch', 'x64',
    '-ext', 'WixToolset.UI.wixext/7.0.1', '-culture', 'en-US', '-loc', (Join-Path $PSScriptRoot 'en-us.wxl'),
    '-b', "payload=$payload", '-d', "LicenseRtf=$terms", '-d', "ProductVersion=$productVersion",
    '-intermediateFolder', $work, '-cc', $cache, '-o', $destination)
wix @arguments
if ($LASTEXITCODE -ne 0) { throw "WiX build failed." }
Set-WinUiFileLanguages $destination
$pdb = [IO.Path]::ChangeExtension($destination, 'wixpdb')
if (Test-Path -LiteralPath $pdb) { Move-Item -LiteralPath $pdb -Destination $work }
& (Join-Path $PSScriptRoot 'Write-Checksums.ps1') -OutputDirectory $output
