[CmdletBinding(DefaultParameterSetName = 'App')]
param(
    # The app to test: started with "csv" as the remembered export format, then stopped, and the preferences put back
    # byte for byte.
    [Parameter(Mandatory, ParameterSetName = 'App')][string]$App,
    # Or the window of an app that runs already; its remembered export format must be csv, and its preferences are left
    # as they are.
    [Parameter(Mandatory, ParameterSetName = 'Window')][long]$Hwnd,
    [Parameter(Mandatory)][string]$EvidenceDirectory,
    # Only these parts: export, outputs, notices, workspace, languages.
    [string[]]$Parts = @('export', 'outputs', 'notices', 'workspace', 'languages'),
    # A released workspace of format version 7, copied as version 8 to check that a newer version is refused.
    [string]$Version7Workspace = (Join-Path $PSScriptRoot 'workspaces\v0.9.0-inverse-parametric-exact.matrixstudio')
)
# v1.0 check of the GUI, for what v1.0 changed; run Invoke-V090Smoke.ps1 as well for everything else.
# - export (R5): the first file type "All supported formats", only the formats this export can write (no CSV or TSV for a
#   formula), the remembered format for a name without a supported extension, and a typed supported extension kept.
# - outputs: rounding noise written as 0 (R1), -0 written as 0, no "÷ (1)" step (R4), the least-squares title (R2), the
#   range of floating-point determinants and cofactors.
# - notices: the two underflow warnings and the reworded refusal for a matrix treated as singular at the tolerance.
# - workspace: a workspace of a newer format version (8) is refused, and the matrices stay as they were.
# - languages: the first file type and the two warnings in Chinese and Japanese.
# Uses send-input (real key events), so the app window must be able to take the foreground. The clipboard is restored.
$ErrorActionPreference = 'Stop'
$null = New-Item -ItemType Directory -Force $EvidenceDirectory
$EvidenceDirectory = [IO.Path]::GetFullPath($EvidenceDirectory)
$script:Log = [Collections.Generic.List[string]]::new()
$script:Retries = 0
$script:Step = 'start'
$savedClipboard = Get-Clipboard -Raw
# The helper functions are those of the v0.8.0 script.
$parsed = [Management.Automation.Language.Parser]::ParseFile((Join-Path $PSScriptRoot 'Invoke-V080Smoke.ps1'), [ref]$null, [ref]$null)
foreach ($function in $parsed.FindAll({ $args[0] -is [Management.Automation.Language.FunctionDefinitionAst] }, $false)) {
    . ([scriptblock]::Create($function.Extent.Text))
}
$script:Modes = @{ exact = 'Exact fractions'; float = 'Floating point' }
function Write-Results([string]$Outcome) {
    $lines = @("Invoke-V100Smoke $((Get-Date).ToString('s')) ($($Parts -join ', ')) $Outcome", "retries: $script:Retries", '') + $script:Log
    Set-Content -LiteralPath (Join-Path $EvidenceDirectory "results-$($Parts -join '-').txt") -Value $lines -Encoding utf8
}
$preferencesFile = Join-Path $env:LOCALAPPDATA 'Matrix Studio\preferences.json'
$script:Process = $null
$script:SavedPreferences = $null
function Restore-Session {
    if ($script:Process) {
        Stop-Process -Id $script:Process.Id -ErrorAction SilentlyContinue
        $null = $script:Process.WaitForExit(10000)
        $script:Process = $null
    }
    if ($null -ne $script:SavedPreferences) {
        [IO.File]::WriteAllBytes($preferencesFile, $script:SavedPreferences)
        $script:SavedPreferences = $null
    }
    if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard }
}
trap {
    Write-Results "FAIL in step '$script:Step': $_"
    Restore-Session
    break
}
if ($App) {
    if (Get-Process MatrixStudio -ErrorAction SilentlyContinue) { throw 'Close Matrix Studio first: it shares the preferences.' }
    # Without a preferences file the app starts with csv.
    if (Test-Path -LiteralPath $preferencesFile) {
        $script:SavedPreferences = [IO.File]::ReadAllBytes($preferencesFile)
        $preferences = Get-Content -LiteralPath $preferencesFile -Raw | ConvertFrom-Json
        $preferences | Add-Member -NotePropertyName ExportFormat -NotePropertyValue 'csv' -Force
        $preferences | ConvertTo-Json | Set-Content -LiteralPath $preferencesFile -Encoding utf8
    }
    $script:Process = Start-Process -FilePath $App -PassThru
    Start-Sleep -Seconds 5
    $main = winapp ui list-windows -a $script:Process.Id --json | ConvertFrom-Json | Where-Object { $_.title -match 'Matrix Studio' } | Select-Object -First 1
    if (-not $main) { throw 'The app window did not open.' }
    $Hwnd = [long]$main.hwnd
}

# Output k as copied by its Copy button: rows joined with ';', cells with ','.
function Copy-Output([int]$Index) {
    Set-Clipboard -Value 'none'
    Invoke-Ui @('invoke', "result-copy-$Index", '--action', 'invoke') | Out-Null
    $deadline = (Get-Date).AddSeconds(5)
    while (($text = "$(Get-Clipboard -Raw)").Trim() -in 'none', '') {
        if ((Get-Date) -gt $deadline) { throw "Output $Index copied nothing." }
        Start-Sleep -Milliseconds 200
    }
    (($text.Trim() -split '\r?\n') | ForEach-Object { ($_ -split "`t" | ForEach-Object { $_.Trim() }) -join ',' }) -join ';'
}
# Every output of the result, copied.
function Copy-Outputs {
    $outputs = @()
    for ($k = 1; $k -le 8; $k++) {
        & winapp ui wait-for "result-copy-$k" --timeout 500 -w $Hwnd 2>&1 | Out-Null
        if ($LASTEXITCODE -ne 0) { break }
        $outputs += Copy-Output $k
    }
    if (-not $outputs) { throw 'The result has no output to copy.' }
    Note "outputs: $($outputs -join ' | ')"
    , $outputs
}
# No value such as 1E-17 left where the entry is 0, and no -0.
function Expect-Clean([string[]]$Outputs) {
    foreach ($output in $Outputs) {
        if ($output -match 'E-1[0-9]\b|E-[2-9][0-9]\b') { throw "Rounding noise left: $output" }
        if ($output -match '(^|[,;])[-−]0(?=$|[,;])') { throw "-0 left: $output" }
    }
}
# Ctrl+E on output 1: the file types the dialog offers, then the name typed. Returns the first type and the list.
function Save-Output([string]$Name) {
    $path = Join-Path $EvidenceDirectory $Name
    Invoke-Ui @('focus', 'result-copy-1') | Out-Null
    Start-Sleep -Milliseconds 300
    Send ctrl+e
    $dialog = Wait-Dialog $true
    $first = ((& winapp ui get-value FileTypeControlHost -w $dialog --json) -join "`n" | ConvertFrom-Json).text
    & winapp ui invoke FileTypeControlHost --action expand -w $dialog | Out-Null
    Start-Sleep -Milliseconds 500
    # From the JSON: the text output wraps long names at the console width, which split the first type in two.
    $items = @(((& winapp ui search --type ListItem --max 50 -w $dialog --json) -join "`n" | ConvertFrom-Json).matches |
        ForEach-Object { "$($_.name)" } | Where-Object { $_ -match '\*\.' })
    & winapp ui invoke FileTypeControlHost --action collapse -w $dialog | Out-Null
    & winapp ui set-value 1001 $path -w $dialog | Out-Null
    & winapp ui send-keys enter --via send-input -w $dialog | Out-Null
    Wait-Dialog $false | Out-Null
    Start-Sleep -Milliseconds 500
    Note "save '$Name': first type '$first'; $($items.Count) types"
    [pscustomobject]@{ First = $first; Items = $items }
}
function Expect-File([string]$Name, [string]$Pattern) {
    $path = Join-Path $EvidenceDirectory $Name
    if (-not (Test-Path -LiteralPath $path -PathType Leaf)) {
        throw "$Name was not written; the folder has: $((Get-ChildItem -LiteralPath $EvidenceDirectory -File | ForEach-Object Name) -join ', ')"
    }
    $text = Get-Content -LiteralPath $path -Raw
    if ($text -notmatch $Pattern) { throw "${Name}: $text" }
    Note "$Name written"
}
# Every step of the shown result, by its explanation.
function Get-StepTexts {
    Invoke-Ui @('invoke', 'calculation-steps', '--action', 'expand') | Out-Null
    Invoke-Ui @('wait-for', 'step-explanation', '--timeout', '5000') | Out-Null
    Send home step-number
    $texts = @(Get-Text step-explanation)
    for ($k = 0; $k -lt 40; $k++) {
        Send right step-number
        $next = Get-Text step-explanation
        if ($next -eq $texts[-1]) { break }
        $texts += $next
    }
    Note "steps: $($texts -join ' | ')"
    , $texts
}
$underflow = 'The determinant is smaller than the floating-point range and is shown as 0 or with lost digits. Exact mode gives the exact value.'
$someUnderflow = 'Some values in this result are smaller than the floating-point range and are shown as 0 or with lost digits. Exact mode gives the exact values.'

Step 'language-english'
Set-Language 'English'
Send ctrl+1
Set-Mode float
Set-Check show-steps $false

if ('export' -in $Parts) {
    Step 'export, matrix'
    foreach ($name in 'e-b.csv', 'e-a.tex', 'e-c.tex', 'e-d.csv.tex', 'e-e.csv', 'e-g.tex', 'f-a.tex', 'f-b.csv.tex') {
        if (Test-Path -LiteralPath (Join-Path $EvidenceDirectory $name)) { throw "$name exists already: use an empty evidence folder." }
    }
    Select-Option operation 'Transpose'
    Set-Matrix '1,2;3,4'
    Calculate
    # Remembered: csv. A name without an extension gets it; the first type lists every matrix format, csv first.
    $saved = Save-Output 'e-b'
    if ($saved.First -notlike 'All supported formats*' -or $saved.First -notmatch '^[^(]*\(\*\.csv;') { throw "First file type: '$($saved.First)'" }
    foreach ($format in 'csv', 'tsv', 'json', 'txt', 'tex') { if ($saved.First -notmatch "\*\.$format\b") { throw "All supported formats lacks .${format}: '$($saved.First)'" } }
    if ($saved.Items[0] -notmatch 'All supported formats') { throw "The list does not start with All supported formats: $($saved.Items -join ' / ')" }
    Shot '01-save-dialog'
    Expect-File 'e-b.csv' '^1,3\r?\n2,4'
    # A typed supported extension is kept, and becomes the remembered format.
    Save-Output 'e-a.tex' | Out-Null
    Expect-File 'e-a.tex' 'documentclass'
    $saved = Save-Output 'e-c'
    if ($saved.First -notmatch '^[^(]*\(\*\.tex;') { throw "After a TEX save the first type should start with .tex: '$($saved.First)'" }
    Expect-File 'e-c.tex' 'documentclass'
    # A deliberate double extension stays as typed (up to v0.9.0 a CSV choice could make it e-d.csv.tex.csv).
    Save-Output 'e-d.csv.tex' | Out-Null
    Expect-File 'e-d.csv.tex' 'documentclass'
    if (Test-Path -LiteralPath (Join-Path $EvidenceDirectory 'e-d.csv.tex.tex')) { throw 'e-d.csv.tex.tex was written.' }
    # With tex remembered, a typed .csv is still CSV (up to v0.9.0: e-e.csv.tex).
    Save-Output 'e-e.csv' | Out-Null
    Expect-File 'e-e.csv' '^1,3\r?\n2,4'
    if (Test-Path -LiteralPath (Join-Path $EvidenceDirectory 'e-e.csv.tex')) { throw 'e-e.csv.tex was written.' }
    Save-Output 'e-g.tex' | Out-Null
    Expect-File 'e-g.tex' 'documentclass'

    Step 'export, formula'
    Send ctrl+4
    Set-Mode exact
    Select-Option operation 'Formula of Aᵏ'
    Set-Matrix '2,1;0,2'
    Calculate
    # A formula is not one matrix of numbers: no CSV or TSV, in the first type or alone.
    $saved = Save-Output 'f-a'
    if ($saved.First -notlike 'All supported formats*' -or $saved.First -notmatch '^[^(]*\(\*\.tex;') { throw "Formula, first file type: '$($saved.First)'" }
    if (($saved.Items -join ' ') -match '\*\.(csv|tsv)\b') { throw "The formula offers CSV or TSV: $($saved.Items -join ' / ')" }
    Shot '02-formula-save-dialog'
    Expect-File 'f-a.tex' 'documentclass'
    # .csv is not a format of this export, so the remembered one is added.
    Save-Output 'f-b.csv' | Out-Null
    Expect-File 'f-b.csv.tex' 'documentclass'
    Send ctrl+1
    Set-Mode float
}

if ('outputs' -in $Parts) {
    Step 'noise, eigen'
    Send ctrl+4
    Set-Mode float
    Select-Option operation 'Eigenvalues and eigenvectors'
    Set-Matrix '2,1;0,2'
    Calculate
    $outputs = Copy-Outputs
    Expect-Clean $outputs
    if ('1,-1;0,0' -notin $outputs) { throw "No eigenvector matrix 1,-1;0,0 in: $($outputs -join ' | ')" }
    Shot '10-eigen'
    Step 'noise, svd'
    Select-Option operation 'Singular value decomposition'
    Set-Matrix '1,0;2,1;0,1'
    Calculate
    Expect-Clean (Copy-Outputs)
    Step 'noise, qr'
    Select-Option operation 'QR decomposition'
    Set-Matrix '1,2,3;2,4,1;3,6,0'
    Calculate
    Expect-Clean (Copy-Outputs)
    Shot '11-qr'

    Step 'noise, rref with steps'
    Send ctrl+3
    Set-Mode float
    Set-Check show-steps $true
    Select-Option operation 'Reduced row echelon form'
    Set-Matrix '1,2,3;4,5,6;7,8,9'
    Calculate
    $outputs = Copy-Outputs
    Expect-Clean $outputs
    if ($outputs[0] -notmatch ';0,0,0$') { throw "RREF third row: $($outputs[0])" }
    Step 'no ÷ (1), exact'
    Set-Mode exact
    Set-Matrix '1,2;3,4'
    Calculate
    $steps = Get-StepTexts
    if (($steps -join "`n") -match '÷\s*\(1\)') { throw "A ÷ (1) step is listed: $($steps -join ' | ')" }
    if ($steps.Count -ne 4) { throw "Expected 4 steps (5 in v0.9.0), found $($steps.Count)." }
    Shot '12-rref-steps'
    Set-Check show-steps $false

    Step 'least-squares title'
    Set-Mode float
    Select-Option operation 'Least squares'
    Set-Matrix '1,0;0,1;1,1'
    Set-Matrix '1;1;0' B
    Calculate
    Expect-Text 'Least-squares solution x̂'
    Shot '13-least-squares'

    Step 'determinant, -0 and range'
    Send ctrl+1
    Set-Mode float
    Select-Option operation 'Determinant'
    Set-Matrix '1,2;2,4'
    Calculate
    $value = Get-Text result-values
    if ($value -match '[-−]0(?![.0-9])' -or $value -notmatch '0') { throw "det of [1 2; 2 4]: '$value'" }
    Note "det of [1 2; 2 4] = '$value'"
    # True value 1E100: refused with exit code 4 up to v0.9.0.
    Set-Matrix '1E200,0,0;0,1E200,0;0,0,1E-300'
    Calculate
    Expect-Like result-values '*1E+100*'
    Shot '14-determinant-range'
    Step 'cofactor matrix range'
    Select-Option operation 'Cofactor matrix'
    Set-Matrix '1E200,0,0,0;0,1E200,0,0;0,0,1E-300,0;0,0,0,1E-100'
    Calculate
    $outputs = Copy-Outputs
    if (($outputs -join ' ') -notmatch '1E\+100' -or ($outputs -join ' ') -notmatch '1E\+300') { throw "Cofactors: $($outputs -join ' | ')" }
}

if ('notices' -in $Parts) {
    Step 'determinant underflow warning'
    Send ctrl+1
    Set-Mode float
    Select-Option operation 'Determinant'
    Set-Matrix '1E-200,0,0;0,1E-200,0;0,0,1E-300'
    Calculate
    Expect-Text $underflow
    Shot '20-determinant-underflow'

    Step 'cofactor underflow warning'
    Select-Option operation 'Cofactor matrix'
    Set-Matrix '1E-200,0,0;0,1E-200,0;0,0,1E-200'
    Calculate
    Expect-Text $someUnderflow
    Shot '21-cofactor-underflow'

    Step 'singular at the tolerance'
    Select-Option operation 'Inverse'
    Set-Matrix '1,2;2,4'
    Expect-Refusal 'At the selected tolerance, the matrix is treated as singular' '22-singular'
}

if ('workspace' -in $Parts) {
    Step 'newer workspace refused'
    Send ctrl+1
    Set-Mode float
    Select-Option operation 'Transpose'
    Set-Matrix '5,6;7,8'
    $newer = Join-Path $EvidenceDirectory 'version-8.matrixstudio'
    if (Test-Path -LiteralPath $newer) { throw "$newer exists already." }
    $json = Get-Content -LiteralPath $Version7Workspace -Raw | ConvertFrom-Json
    if ($json.Version -ne 7) { throw "$Version7Workspace is version $($json.Version), not 7." }
    $json.Version = 8
    $json | ConvertTo-Json -Depth 6 | Set-Content -LiteralPath $newer -Encoding utf8
    Use-FileDialog ctrl+o $newer
    Expect-Text 'Unsupported workspace data'
    Expect-Exact A-1-1 '5'
    Expect-Exact A-2-2 '8'
    Shot '30-newer-workspace'
    Note 'version 8 refused; the matrices are unchanged'
}

if ('languages' -in $Parts) {
    foreach ($language in @(
            @('繁體中文', 'zh', '所有支援的格式', '轉置', '行列式', '餘因子矩陣', '浮點數',
                '行列式的值小於浮點數可表示的範圍', '結果中有部分數值小於浮點數可表示的範圍'),
            @('日本語', 'ja', '対応しているすべての形式', '転置', '行列式', '余因子を並べた行列', '浮動小数点',
                '行列式の値が浮動小数点で表せる範囲より小さい', '結果の一部の値が浮動小数点で表せる範囲より小さい'))) {
        $id = $language[1]
        Step "language-$id"
        Set-Language $language[0]
        $script:Modes = @{ float = $language[6] }
        Send ctrl+1
        Set-Mode float
        Select-Option operation $language[3]
        Set-Matrix '1,2;3,4'
        Calculate
        Invoke-Ui @('focus', 'result-copy-1') | Out-Null
        Start-Sleep -Milliseconds 300
        Send ctrl+e
        $dialog = Wait-Dialog $true
        $first = ((& winapp ui get-value FileTypeControlHost -w $dialog --json) -join "`n" | ConvertFrom-Json).text
        & winapp ui screenshot -w $dialog --capture-screen -o (Join-Path $EvidenceDirectory "40-$id-save-dialog.png") | Out-Null
        & winapp ui send-keys escape --via send-input -w $dialog | Out-Null
        Wait-Dialog $false | Out-Null
        if ($first -notlike "$($language[2])*") { throw "First file type in ${id}: '$first'" }
        Note "first file type: '$first'"
        Select-Option operation $language[4]
        Set-Matrix '1E-200,0,0;0,1E-200,0;0,0,1E-300'
        Calculate
        Expect-Text $language[7]
        Shot "41-$id-determinant-underflow"
        Select-Option operation $language[5]
        Set-Matrix '1E-200,0,0;0,1E-200,0;0,0,1E-200'
        Calculate
        Expect-Text $language[8]
        Shot "42-$id-cofactor-underflow"
    }
    $script:Modes = @{ exact = 'Exact fractions'; float = 'Floating point' }
    Set-Language 'English'
}

Write-Results 'PASS'
Restore-Session
"PASS: $($script:Log.Count) checks noted, $script:Retries retries"
