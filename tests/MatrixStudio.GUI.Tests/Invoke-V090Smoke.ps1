[CmdletBinding(DefaultParameterSetName = 'App')]
param(
    # The app to test: started with "csv" as the export type (up to v0.9.0 the save dialog's first type was the one used
    # last, so a person's own "tex" saved case-output.csv.tex; from v1.0 the first choice lists every format and the name
    # is kept, but the run starts the same way), then stopped, and the preferences put back byte for byte.
    [Parameter(Mandatory, ParameterSetName = 'App')][string]$App,
    # Or the window of an app that runs already; its export type must be csv, and its preferences are left as they are.
    [Parameter(Mandatory, ParameterSetName = 'Window')][long]$Hwnd,
    [Parameter(Mandatory)][string]$EvidenceDirectory,
    # Only these parts: fill, numbers, operations, notices, export, slow, workspace, languages, theme.
    [string[]]$Parts = @('fill', 'numbers','operations','notices', 'export', 'slow', 'workspace', 'languages', 'theme'),
    # Workspaces saved by released versions, named "v0.8.0-….matrixstudio": opened, calculated, and their bytes compared.
    [string]$ReleasedWorkspaces = (Join-Path $PSScriptRoot 'workspaces'),
    # Start at this part, or at language-zh or language-ja inside "languages", after a run that passed everything before
    # it with the same build: the parts skipped are noted as passed in that earlier run. Every part needs only the setup
    # that always runs (English, exact mode, steps shown), not the state an earlier part leaves.
    [ValidateSet('fill', 'numbers', 'operations', 'notices', 'export', 'slow', 'workspace', 'languages', 'language-zh', 'language-ja', 'theme')]
    [string]$From
)
# v0.9.0 stage 6 check of the GUI: the parameter hint, the results by cases (blocks and tables), the factored determinant,
# Use as A, Copy as LaTeX, the steps; notices and refusals; the heatmap and transform pages; version-7 workspaces and
# those of released versions; the three languages; light and dark.
# Uses send-input (real key events), so the app window must be able to take the foreground. The clipboard is restored.
$ErrorActionPreference = 'Stop'
$skipped = @()
if ($From) {
    $order = 'fill', 'numbers', 'operations', 'notices', 'export', 'slow', 'workspace', 'languages', 'theme'
    $first = [array]::IndexOf($order, $(if ($From -like 'language-*') { 'languages' } else { $From }))
    $skipped = @($Parts | Where-Object { [array]::IndexOf($order, $_) -lt $first })
    $Parts = @($Parts | Where-Object { [array]::IndexOf($order, $_) -ge $first })
}
$null = New-Item -ItemType Directory -Force $EvidenceDirectory
$EvidenceDirectory = [IO.Path]::GetFullPath($EvidenceDirectory)
$script:Log = [Collections.Generic.List[string]]::new()
$script:Retries = 0
$script:Step = 'start'
$script:Modes = @{ exact = 'Exact fractions'; float = 'Floating point' }
$savedClipboard = Get-Clipboard -Raw
# The helper functions are those of the v0.8.0 script.
$parsed = [Management.Automation.Language.Parser]::ParseFile((Join-Path $PSScriptRoot 'Invoke-V080Smoke.ps1'), [ref]$null, [ref]$null)
foreach ($function in $parsed.FindAll({ $args[0] -is [Management.Automation.Language.FunctionDefinitionAst] }, $false)) {
    . ([scriptblock]::Create($function.Extent.Text))
}
function Write-Results([string]$Outcome) {
    $lines = @("Invoke-V090Smoke $((Get-Date).ToString('s')) ($($Parts -join ', ')) $Outcome", "retries: $script:Retries", '') + $script:Log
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
# As Calculate, for results without an output of their own; the named element comes into view.
function Calculate-Cases([string]$Show = 'cases-tools') {
    Expect-Enabled calculate $true
    Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 1200
    Expect-Enabled calculate $true
    Invoke-Ui @('wait-for', 'cases-tools', '--timeout', '15000') | Out-Null
    Show-Element $Show
}
function Show-Element([string]$Selector) {
    Invoke-Ui @('scroll-into-view', $Selector) | Out-Null
    Start-Sleep -Milliseconds 500
}
$circulant = 'k,1,1;1,k,1;1,1,k'
function Click-Element([string]$Selector) {
    & winapp ui click $Selector -w $Hwnd 2>&1 | Out-Null
    if ($LASTEXITCODE -ne 0) {
        $script:Retries++
        Restore-Foreground
        Invoke-Ui @('click', $Selector) | Out-Null
    }
    Start-Sleep -Milliseconds 700
}
# Fills a matrix as a person does: the mouse opens the flyout, real keys type the value, the mouse presses Fill. Not
# with invoke and set-value: they work even when the box cannot take the keyboard focus (the fault up to v0.8.0).
function Fill-Matrix([string]$Value, [bool]$ClickBox, [string]$Mark = 'A') {
    Click-Element "$Mark-1-1"
    Click-Element "$Mark-fill-menu"
    if ($ClickBox) {
        Click-Element "$Mark-fill-value"
        Send ctrl+a
    }
    Invoke-Ui @('send-keys', $Value, '--verbatim', '--via', 'send-input') | Out-Null
    Start-Sleep -Milliseconds 400
    Expect-Exact "$Mark-fill-value" $Value
    Click-Element "$Mark-fill"
    foreach ($cell in '1-1', '1-2', '2-1', '2-2') { Expect-Exact "$Mark-$cell" $Value }
}

foreach ($part in $skipped) { $script:Log.Add("[$part] skipped: passed in an earlier run (已於前次通過)") }
if ($From -eq 'language-ja') { $script:Log.Add('[language-zh] skipped: passed in an earlier run (已於前次通過)') }
Step 'language-english'
Set-Language 'English'
Select-Option exact-display 'Fractions'
Send ctrl+1
Set-Mode exact
Set-Check show-steps $true

if ('fill' -in $Parts) {
    Step 'fill, floating point'
    Set-Mode float
    Resize-Matrix A 2 2
    Fill-Matrix '3' $true
    Fill-Matrix '-2' $true
    Fill-Matrix '1/2' $true
    Fill-Matrix '2pi' $true
    Step 'fill, exact'
    Set-Mode exact
    Fill-Matrix '1/2' $true
    Fill-Matrix 'k+1' $true
    Expect-Like operation-hint '*Parameter: k'
    Shot '00-fill'
    Step 'fill, typing as soon as the flyout is open'
    Fill-Matrix '7' $false
    Fill-Matrix '2k' $false
    Step 'fill, matrix B'
    Resize-Matrix B 2 2
    Fill-Matrix 'k+1' $true B
}

# Typing in a NumberBox and pressing the button next to it with the mouse at once, without Tab or Enter. The click is as
# short as it can be: the control takes the number over only some time after it loses the focus (the fault up to v0.8.0).
if ('numbers' -in $Parts) {
    function Type-Number([string]$Selector, [string]$Value) {
        Click-Element $Selector
        Send ctrl+a
        Invoke-Ui @('send-keys', $Value, '--verbatim', '--via', 'send-input') | Out-Null
        Start-Sleep -Milliseconds 400
    }
    Step 'resize with the mouse'
    Send ctrl+1
    foreach ($mark in 'A', 'B') {
        Resize-Matrix $mark 2 2
        Click-Element "$mark-dimensions"
        Type-Number "$mark-rows" '3'
        Click-Element "$mark-resize"
        Expect-Exact "$mark-3-2" '0'
        Click-Element "$mark-dimensions"
        Type-Number "$mark-columns" '4'
        Click-Element "$mark-resize"
        Expect-Exact "$mark-3-4" '0'
    }
    Step '2D transform preset'
    Send ctrl+5
    Type-Number preset-sx '7'
    Click-Element preset-scale
    Expect-Exact transform-cell-1-1 '7'
    Step '3D transform preset'
    Send ctrl+6
    Type-Number preset3d-sx '7'
    Click-Element preset3d-scale
    Expect-Exact transform3d-cell-1-1 '7'
    Send ctrl+1
}

if ('operations' -in $Parts) {
    Step 'determinant'
    Select-Option operation 'Determinant'
    Set-Matrix $circulant
    Send tab A-3-3
    Expect-Like operation-hint '*Parameter: k'
    Calculate
    Expect-Exact result-parameter 'Parameter: k'
    Expect-Exact result-values 'k³ − 3k + 2'
    Expect-Exact result-values-factored 'det(A) = (k − 1)²(k + 2)'
    Shot '01-determinant'
    Show-Steps '01b-determinant-steps'

    Step 'rank'
    Select-Option operation 'Rank'
    Calculate-Cases cases-table
    Expect-Exact case-1-condition 'k ≠ 1, k ≠ −2'
    Expect-Exact case-1-rank '3'
    Expect-Exact case-2-rank '1'
    Shot '02-rank'
    Alt-L '\\begin\{cases\}|k = 1'
    Show-Steps '02b-rank-steps'

    Step 'inverse'
    Select-Option operation 'Inverse'
    Calculate-Cases
    Expect-Exact case-1-condition 'k ≠ 1, k ≠ −2'
    Expect-Like case-2-status 'Singular*'
    Expect-Reuse 1 $false
    Shot '03-inverse'
    Show-Steps '03b-inverse-steps'

    Step 'solve'
    Send ctrl+3
    Select-Option operation 'Solve AX = B'
    Set-Matrix $circulant
    Set-Matrix '1;1;1' B
    Calculate-Cases
    Expect-Like case-2-status 'Infinitely many*'
    Shot '04-solve'
    Show-Element case-3-condition
    Shot '04b-solve-end'
    Show-Steps '04c-solve-steps'
    Select-Option operation 'Reduced row echelon form'
    Calculate-Cases case-3-condition
    Expect-Reuse 1 $true
    Shot '05-rref'
    # Alt+A: the first reusable output, the RREF in general.
    Send alt+a operation
    Expect-Exact A-1-1 '1'
    Expect-Exact A-1-2 '0'

    Step 'vectors'
    Send ctrl+2
    Select-Option operation 'Linear independence'
    Set-Matrix $circulant
    Calculate-Cases case-2-condition
    Expect-Like case-2-status 'Linearly dependent*; one of 2 independent relations is shown'
    Shot '06-independence'
    Select-Option operation 'Null space'
    Calculate-Cases case-2-condition
    Shot '07-null-space'

    Step 'characteristic polynomial'
    Send ctrl+4
    Select-Option operation 'Characteristic polynomial'
    Calculate
    Expect-Like result-values-factored '= (λ*'
    Shot '08-char-poly'
    Show-Steps '08b-char-poly-steps'

    Step 'quadratic form'
    Select-Option operation 'Quadratic form and definiteness'
    Set-Matrix '1,k;k,4'
    Calculate-Cases definite-1
    Expect-Exact case-3-condition 'k ∈ (−2, 2)'
    Expect-Exact case-3-status 'Positive definite'
    Expect-Exact definite-1 'Positive definite: k ∈ (−2, 2)'
    Expect-Exact definite-2 'Negative definite: no real k'
    Shot '09-quadratic-form'
    Show-Steps '09b-quadratic-form-steps'
    Send left step-number
    Show-Element step-values
    Shot '09c-sign-table'

    Step 'substitute'
    Send ctrl+1
    Select-Option operation 'Substitute a value'
    Set-Matrix $circulant
    Invoke-Ui @('set-value', 'scalar', '-2') | Out-Null
    Expect-Like operation-hint '*The value replaces it in A.'
    Calculate
    Expect-Reuse 1 $true
    Shot '10-substitute'
}

if ('notices' -in $Parts) {
    Step 'stops'
    Send ctrl+4
    Select-Option operation 'Eigenvalues and eigenvectors'
    Set-Matrix $circulant
    Send tab A-3-3
    Expect-Like operation-hint 'This operation does not take the parameter k*'
    Expect-Enabled calculate $false
    Shot '20-unsupported'
    # Typing a number in place of the parameter enables it again.
    Set-Matrix '2,1;1,2'
    Send tab A-2-2
    Expect-Enabled calculate $true
    Select-Option operation 'Quadratic form and definiteness'
    Set-Matrix 'k^3-k-1,0;0,1'
    Expect-Refusal 'Not supported:' '21-not-supported'
    Send ctrl+1
    Select-Option operation 'Multiply'
    Set-Matrix 'k,1;0,1'
    Set-Matrix 't,1;0,1' B
    Send tab B-2-2
    Expect-Exact operation-hint 'Only one parameter is allowed: found k and t.'
    Expect-Enabled calculate $false

    Step 'heatmap'
    Select-Option operation 'Rank'
    Calculate-Cases
    Send ctrl+7
    Start-Sleep -Milliseconds 800
    Expect-Text 'The matrix has the parameter k'
    Select-Option heatmap-source 'Latest result'
    Expect-Text 'The matrix has the parameter k'
    Shot '22-heatmap'
    Step 'transform'
    foreach ($page in @(@('ctrl+5', 'transform', '23-transform'), @('ctrl+6', 'transform3d', '24-transform3d'))) {
        Send $page[0]
        Invoke-Ui @('wait-for', "$($page[1])-cell-1-1", '--timeout', '5000') | Out-Null
        Invoke-Ui @('set-value', "$($page[1])-cell-1-1", 'k') | Out-Null
        Start-Sleep -Milliseconds 1200
        Shot $page[2]
        Invoke-Ui @('set-value', "$($page[1])-cell-1-1", '1') | Out-Null
    }
}

if ('export' -in $Parts) {
    Step 'export'
    Send ctrl+3
    Select-Option operation 'Solve AX = B'
    Set-Matrix $circulant
    Set-Matrix '1;1;1' B
    Calculate-Cases
    # Ctrl+E saves the selected output: the null space of the second case, once its frame has the focus.
    $csv = Join-Path $EvidenceDirectory 'case-output.csv'
    Invoke-Ui @('focus', 'result-copy-3') | Out-Null
    Send ctrl+e
    $dialog = Wait-Dialog $true
    & winapp ui set-value 1001 $csv -w $dialog | Out-Null
    & winapp ui send-keys enter --via send-input -w $dialog | Out-Null
    Wait-Dialog $false | Out-Null
    $rows = @(Get-Content -LiteralPath $csv | Where-Object { $_ })
    if (($rows -join ';') -ne '-1,-1;1,0;0,1') { throw "case-output.csv: $($rows -join ';')" }
    Note "Ctrl+E saved the null space of case 2: $($rows -join ';')"
    $report = Join-Path $EvidenceDirectory 'report.txt'
    Invoke-Ui @('invoke', 'MoreButton', '--root', 'cases-tools', '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 800
    # The menu is a window of its own.
    $popups = @((& winapp ui list-windows -a MatrixStudio --json) -join "`n" | ConvertFrom-Json | Where-Object { [long]$_.hwnd -ne $Hwnd } | ForEach-Object { $_.hwnd })
    $opened = $false
    foreach ($popup in $popups) {
        & winapp ui invoke cases-report --action invoke -w $popup 2>&1 | Out-Null
        if ($LASTEXITCODE -eq 0) { $opened = $true; break }
    }
    if (-not $opened) { throw "cases-report was not found in $($popups.Count) popup windows." }
    $dialog = Wait-Dialog $true
    & winapp ui set-value 1001 $report -w $dialog | Out-Null
    & winapp ui send-keys enter --via send-input -w $dialog | Out-Null
    Wait-Dialog $false | Out-Null
    $text = Get-Content -LiteralPath $report -Raw
    if ($text -notmatch 'k = -2' -or $text -notmatch '(?i)no solution|inconsistent') { throw "report.txt: $text" }
    Note "report saved: $($text.Length) characters"

    Step 'narrow'
    Add-Type -Namespace Smoke -Name Native -MemberDefinition '[DllImport("user32.dll")] public static extern bool MoveWindow(IntPtr h, int x, int y, int w, int ht, bool r); [DllImport("user32.dll")] public static extern bool ShowWindow(IntPtr h, int c);' -ErrorAction SilentlyContinue
    $null = [Smoke.Native]::ShowWindow([IntPtr]$Hwnd, 9)
    $null = [Smoke.Native]::MoveWindow([IntPtr]$Hwnd, 40, 20, 760, 980, $true)
    Start-Sleep -Milliseconds 1000
    Show-Element case-2-condition
    Shot '29-narrow-solve'
    Send ctrl+4
    Select-Option operation 'Quadratic form and definiteness'
    Set-Matrix '1,k;k,4'
    Calculate-Cases definite-1
    Shot '29b-narrow-quadratic-form'
    $null = [Smoke.Native]::MoveWindow([IntPtr]$Hwnd, 0, 0, 1600, 1000, $true)
}

if ('slow' -in $Parts) {
    Step 'estimate and cancel'
    Send ctrl+1
    Select-Option operation 'Inverse'
    $random = [Random]::new(9)
    $dense = (1..8 | ForEach-Object { (1..8 | ForEach-Object { "$($random.Next(1, 10))k^4+$($random.Next(1, 10))k^3+$($random.Next(1, 10))k^2+$($random.Next(1, 10))k+$($random.Next(1, 10))" }) -join "`t" }) -join "`r`n"
    # More rows than a page of the editor: pasted, which also sets the size.
    Resize-Matrix A 8 8
    Set-Clipboard -Value $dense
    Send ctrl+v A-1-1
    Start-Sleep -Milliseconds 500
    Expect-Enabled calculate $true
    Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 3200
    Expect-Like operation-hint 'Calculating… (estimated: about * s)'
    Shot '25-estimate'
    Invoke-Ui @('invoke', 'cancel', '--action', 'invoke') | Out-Null
    Expect-Enabled calculate $true
    Start-Sleep -Milliseconds 800
    Shot '26-cancelled'
    Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 1000
    Expect-Enabled calculate $false
    # Until the new result is there: an older one stays in view while the calculation runs.
    Invoke-Ui @('wait-for', 'calculate', '-p', 'IsEnabled', '--value', 'True', '--timeout', '120000') | Out-Null
    Start-Sleep -Milliseconds 1500
    Expect-Like case-1-condition '*≠ 0'
    Show-Element case-1-condition
    Shot '27-wide-inverse'
    Show-Steps '27b-wide-inverse-steps'
}

if ('workspace' -in $Parts) {
    Step 'workspace-v7'
    Send ctrl+1
    foreach ($case in @(@('rank-k', 'Rank', $circulant, 'rank', 7), @('substitute-numbers', 'Substitute a value', '1,2;3,4', 'substitute', 7), @('rank-numbers', 'Rank', '1,2;3,4', 'rank', 1))) {
        $file = Join-Path $EvidenceDirectory "$($case[0]).matrixstudio"
        if (Test-Path -LiteralPath $file) { throw "$file exists already." }
        Select-Option operation $case[1]
        Set-Matrix $case[2]
        Set-Matrix '1,0;0,1' B
        Invoke-Ui @('focus', 'calculate') | Out-Null
        Use-FileDialog ctrl+s $file
        $json = Get-Content -LiteralPath $file -Raw | ConvertFrom-Json
        if ($json.Version -ne $case[4] -or $json.Operation -ne $case[3]) { throw "$($case[0]): $(Get-Content -LiteralPath $file -Raw)" }
        Note "$($case[0]) saved as version $($json.Version)"
    }
    $file = Join-Path $EvidenceDirectory 'rank-k.matrixstudio'
    $hash = (Get-FileHash -LiteralPath $file).Hash
    Use-FileDialog ctrl+o $file
    Expect-Exact A-1-1 'k'
    Calculate-Cases cases-table
    Expect-Exact case-2-rank '1'
    if ((Get-FileHash -LiteralPath $file).Hash -ne $hash) { throw 'The workspace file changed.' }
    Note 'reloaded version 7 and calculated; the file is unchanged'

    if ($ReleasedWorkspaces) {
        Step 'released workspaces'
        foreach ($file in Get-ChildItem -LiteralPath $ReleasedWorkspaces -Filter '*.matrixstudio' | Sort-Object Name) {
            $hash = (Get-FileHash -LiteralPath $file.FullName).Hash
            $json = Get-Content -LiteralPath $file.FullName -Raw | ConvertFrom-Json
            Use-FileDialog ctrl+o $file.FullName
            Expect-Exact A-1-1 $json.A[0][0]
            # With a parameter these two give cases; everything else has an output of its own.
            if ($json.Version -eq 7 -and $json.Operation -in 'inverse', 'quadratic-form') { Calculate-Cases } else { Calculate }
            if ((Get-FileHash -LiteralPath $file.FullName).Hash -ne $hash) { throw "$($file.Name) changed." }
            Note "$($file.Name) (version $($json.Version), $($json.Operation)) opened and calculated; unchanged"
        }
    }
}

if ('languages' -in $Parts) {
    foreach ($language in @(
            @('繁體中文', 'zh', '精確分數', '矩陣秩', '反矩陣', '二次型與正定性', '特徵值與特徵向量'),
            @('日本語', 'ja', '厳密な分数', '階数', '逆行列', '二次形式と定値性', '固有値と固有ベクトル'))) {
        $id = $language[1]
        if ($From -eq 'language-ja' -and $id -eq 'zh') { continue }
        Step "language-$id"
        Set-Language $language[0]
        $script:Modes = @{ exact = $language[2] }
        Send ctrl+1
        Set-Mode exact
        # An opened workspace brings its own "Show steps" (the v0.9.0 samples have it off).
        Set-Check show-steps $true
        Select-Option operation $language[4]
        Set-Matrix $circulant
        Calculate-Cases
        Note "status: $(Get-Text case-2-status)"
        Shot "40-$id-inverse"
        Show-Steps "40b-$id-steps"
        Select-Option operation $language[3]
        Calculate-Cases cases-table
        Shot "41-$id-rank"
        Send ctrl+7
        Start-Sleep -Milliseconds 800
        Shot "42-$id-heatmap"
        Send ctrl+4
        Select-Option operation $language[6]
        Send tab A-1-1
        Note "hint: $(Get-Text operation-hint)"
        Shot "43-$id-unsupported"
        Select-Option operation $language[5]
        Set-Matrix '1,k;k,4'
        Calculate-Cases definite-1
        Shot "44-$id-quadratic-form"
        Show-Steps "44b-$id-steps"
        Send left step-number
        Show-Element step-values
        Shot "44c-$id-sign-table"
    }
    $script:Modes = @{ exact = 'Exact fractions'; float = 'Floating point' }
    Set-Language 'English'
}

if ('theme' -in $Parts) {
    foreach ($theme in 'Light', 'Dark') {
        Step "theme-$theme"
        Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
        # Each theme redraws the page, so the list needs the focus again before every key.
        Send home theme
        for ($k = 0; $k -lt 3 -and (Get-Text theme) -ne $theme; $k++) { Send down theme }
        Expect-Exact theme $theme
        Send ctrl+1
        Set-Mode exact
        Select-Option operation 'Rank'
        Set-Matrix $circulant
        Calculate-Cases cases-table
        Shot "50-$theme-rank"
        Select-Option operation 'Inverse'
        Calculate-Cases case-2-condition
        Shot "51-$theme-inverse"
    }
}

Write-Results 'PASS'
Restore-Session
"PASS: $($script:Log.Count) checks noted, $script:Retries retries"
