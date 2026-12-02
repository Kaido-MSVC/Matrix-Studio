[CmdletBinding()]
param([Parameter(Mandatory)][long]$Hwnd, [Parameter(Mandatory)][string]$EvidenceDirectory)
$ErrorActionPreference = 'Stop'
$null = New-Item -ItemType Directory -Force $EvidenceDirectory
function Invoke-Ui([string[]]$Command) {
    $result = & winapp ui @Command -w $Hwnd
    if ($LASTEXITCODE -ne 0) { throw "winapp ui $($Command -join ' ') failed: $result" }
    $result
}
function Select-Option([string]$Selector, [string]$Value) {
    Invoke-Ui @('invoke', $Selector, '--action', 'expand') | Out-Null
    Invoke-Ui @('wait-for', $Value, '--type', 'ListItem', '--timeout', '5000') | Out-Null
    Invoke-Ui @('invoke', $Value, '--type', 'ListItem', '--action', 'select') | Out-Null
}
function Expect-Value([string]$Selector, [string]$Part) {
    Invoke-Ui @('wait-for', $Selector, '--value', $Part, '--contains', '--timeout', '5000') | Out-Null
}
function Navigate([string]$Page) {
    Invoke-Ui @('invoke', "page-$Page", '--action', 'select') | Out-Null
}
function Expect-Matrix([string]$Selector, [string[]]$Expected) {
    Invoke-Ui @('wait-for', $Selector, '--timeout', '5000') | Out-Null
    $tree = Invoke-Ui @('inspect', $Selector, '--depth', '15', '--json') | ConvertFrom-Json
    function Read-Values($nodes) {
        foreach ($node in $nodes) {
            if ($node.type -eq 'Text' -and $node.name -match '^-?\d+$') { $node.name }
            if ($node.children) { Read-Values $node.children }
        }
    }
    $actual = @(Read-Values ($tree.windows | ForEach-Object elements))
    if (($actual -join ',') -ne ($Expected -join ',')) {
        throw "$Selector expected [$($Expected -join ',')] but found [$($actual -join ',')]"
    }
}
# Select a known language before testing localized control labels.
Navigate settings
Select-Option language English
Expect-Value Heading Settings
Navigate matrix
Expect-Value Heading Matrices
Invoke-Ui @('set-value', 'A-1-1', '5') | Out-Null
Expect-Value A-1-1 5
Invoke-Ui @('invoke', 'show-steps', '--action', 'toggle-on') | Out-Null
Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
Expect-Matrix result-values @('6','1','1','4')
Invoke-Ui @('invoke', 'calculation-steps', '--action', 'expand') | Out-Null
Expect-Matrix step-values @('5','1','1','3')
Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory 'matrix-result.png')) | Out-Null
Invoke-Ui @('invoke', 'MoreButton', '--root', 'result-tools-1', '--action', 'invoke') | Out-Null
Invoke-Ui @('invoke', 'Use as B', '--root', 'result-tools-1', '--action', 'invoke') | Out-Null
Expect-Value B-1-1 6
Navigate history
Expect-Value Heading History
Invoke-Ui @('wait-for', 'Add', '--timeout', '5000') | Out-Null
Navigate decomposition
Expect-Value Heading Decompositions
Invoke-Ui @('wait-for', 'PA = LU', '--timeout', '5000') | Out-Null
Navigate settings
Select-Option language 日本語
Expect-Value page-matrix 行列ワークスペース
Select-Option language 繁體中文
Expect-Value page-matrix 矩陣工作區
Select-Option language 跟隨系統
'PASS: cell edit, calculation, real step view, result reuse, history, decomposition, and English/Japanese/Traditional Chinese UI.'
