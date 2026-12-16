[CmdletBinding()]
param(
    [Parameter(Mandatory)][long]$Hwnd,
    [Parameter(Mandatory)][string]$EvidenceDirectory,
    # Seconds after Calculate at which the 1000 × 1000 floating-point matrix exponential is cancelled.
    [double[]]$CancelAfter = @(0.5, 1.5, 2.5, 3.5, 4.5),
    # Only these parts: operations, modes, formula, workspace, languages, cancel, layout.
    [string[]]$Parts = @('operations', 'modes', 'formula', 'workspace', 'languages', 'cancel', 'layout')
)
# v0.7.0 stage 6 check of quadratic-form, min-poly, jordan, power-formula and matrix-exp in the GUI: a representative
# example of each, the operations of exact mode only in floating-point mode, the 32 × 32 limit, formulas (no CSV, no
# Use as A/B, Alt+L), a version-5 workspace, the three languages, and cancelling a large matrix exponential. Stage 7
# adds layout, in Traditional Chinese: the labels of the rank tables, the order of a chain, the minus sign in titles
# and 0⁰ in warnings.
# Uses send-input (real key events), so the app window must be able to take the foreground. The clipboard is restored.
$ErrorActionPreference = 'Stop'
$null = New-Item -ItemType Directory -Force $EvidenceDirectory
$EvidenceDirectory = [IO.Path]::GetFullPath($EvidenceDirectory)
$script:Log = [Collections.Generic.List[string]]::new()
$script:Retries = 0
$script:Step = 'start'
function Step([string]$Name) { $script:Step = $Name }
function Note([string]$Line) { $script:Log.Add("[$script:Step] $Line") }
function Write-Results([string]$Outcome) {
    $lines = @("Invoke-V070Smoke $((Get-Date).ToString('s')) ($($Parts -join ', ')) $Outcome", "retries: $script:Retries", '') + $script:Log
    Set-Content -LiteralPath (Join-Path $EvidenceDirectory "results-$($Parts -join '-').txt") -Value $lines -Encoding utf8
}
$savedClipboard = Get-Clipboard -Raw
trap {
    Write-Results "FAIL in step '$script:Step': $_"
    if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard }
    break
}

function Invoke-Ui([string[]]$Command) {
    $result = & winapp ui @Command -w $Hwnd
    if ($LASTEXITCODE -ne 0) {
        $script:Retries++
        if ($Command[0] -in 'focus', 'set-value', 'get-value', 'invoke') { & winapp ui wait-for $Command[1] --timeout 5000 -w $Hwnd | Out-Null }
        if ($Command[0] -in 'send-keys', 'focus') { Restore-Foreground }
        $result = & winapp ui @Command -w $Hwnd
        if ($LASTEXITCODE -ne 0) { throw "winapp ui $($Command -join ' ') failed: $result" }
    }
    $result
}
function Restore-Foreground {
    & winapp ui screenshot -w $Hwnd --focus -o (Join-Path ([IO.Path]::GetTempPath()) 'matrix-studio-foreground.png') | Out-Null
    Start-Sleep -Milliseconds 300
}
function Send([string]$Keys, [string]$Target) {
    if ($Target) {
        Invoke-Ui @('focus', $Target) | Out-Null
        Start-Sleep -Milliseconds 250
    }
    Invoke-Ui @('send-keys', $Keys, '--via', 'send-input') | Out-Null
    Start-Sleep -Milliseconds 400
}
function Get-Text([string]$Selector) { ((Invoke-Ui @('get-value', $Selector, '--json')) -join "`n" | ConvertFrom-Json).text.Trim() }
function Select-Option([string]$Selector, [string]$Value) {
    # With the keyboard: open lists can lose their UI Automation items. From the first item down until it shows the value.
    if ((Get-Text $Selector) -eq $Value) { return }
    Invoke-Ui @('focus', $Selector) | Out-Null
    Start-Sleep -Milliseconds 250
    Invoke-Ui @('send-keys', 'home', '--via', 'send-input') | Out-Null
    Start-Sleep -Milliseconds 300
    for ($k = 0; $k -lt 40; $k++) {
        $shown = Get-Text $Selector
        if ($shown -eq $Value) { Start-Sleep -Milliseconds 300; return }
        if ($Selector -eq 'language') { Invoke-Ui @('focus', $Selector) | Out-Null }   # each language redraws the page
        Invoke-Ui @('send-keys', 'down', '--via', 'send-input') | Out-Null
        Start-Sleep -Milliseconds 250
    }
    throw "$Selector could not be set to '$Value': it shows '$shown'."
}
function Expect-Exact([string]$Selector, [string]$Value) {
    $actual = Get-Text $Selector
    if ($actual -ne $Value) { throw "$Selector expected '$Value' but found '$actual'" }
    Note "$Selector = '$actual'"
}
function Expect-Text([string]$Text) { Invoke-Ui @('wait-for', $Text, '--timeout', '5000') | Out-Null; Note "shown: '$Text'" }
function Expect-Enabled([string]$Selector, [bool]$Enabled) {
    Invoke-Ui @('wait-for', $Selector, '-p', 'IsEnabled', '--value', "$Enabled", '--timeout', '3000') | Out-Null
}
function Shot([string]$Name) { Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory "$Name.png")) | Out-Null }
function Resize-Matrix([string]$Mark, [int]$Rows, [int]$Columns) {
    Invoke-Ui @('invoke', "$Mark-dimensions", '--action', 'invoke') | Out-Null
    Invoke-Ui @('set-value', "$Mark-rows", "$Rows") | Out-Null
    Invoke-Ui @('set-value', "$Mark-columns", "$Columns") | Out-Null
    Invoke-Ui @('invoke', "$Mark-resize", '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 500
}
function Set-Matrix([string]$Text) {
    $rows = @($Text -split ';' | ForEach-Object { , @($_ -split ',') })
    Resize-Matrix A $rows.Count $rows[0].Count
    for ($r = 0; $r -lt $rows.Count; $r++) {
        for ($c = 0; $c -lt $rows[$r].Count; $c++) { Invoke-Ui @('set-value', "A-$($r + 1)-$($c + 1)", $rows[$r][$c]) | Out-Null }
    }
}
$script:Modes = @{ exact = 'Exact fractions'; float = 'Floating point' }
function Set-Mode([string]$Mode) { Select-Option arithmetic $script:Modes[$Mode] }
function Set-Check([string]$Selector, [bool]$On) {
    $state = (Invoke-Ui @('get-property', $Selector, '-p', 'ToggleState')) -join ' '
    if (($state -match 'ToggleState:\s*On') -ne $On) { Invoke-Ui @('invoke', $Selector, '--action', 'toggle') | Out-Null }
}
function Calculate {
    Expect-Enabled calculate $true
    Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 1200
    Expect-Enabled calculate $true
    Invoke-Ui @('wait-for', 'result-tools-1', '--timeout', '15000') | Out-Null
    Start-Sleep -Milliseconds 300
    # The end of the result into view, so a screenshot shows the outputs.
    & winapp ui scroll-into-view calculation-steps -w $Hwnd 2>&1 | Out-Null
    if ($LASTEXITCODE -ne 0) { & winapp ui scroll-into-view result-values -w $Hwnd 2>&1 | Out-Null }
    Start-Sleep -Milliseconds 400
}
# The first and last explanations and the third from the end in the log, and a screenshot of the last of these.
function Show-Steps([string]$Name) {
    Invoke-Ui @('invoke', 'calculation-steps', '--action', 'expand') | Out-Null
    Invoke-Ui @('wait-for', 'step-explanation', '--timeout', '5000') | Out-Null
    $first = Get-Text step-explanation
    Send end step-number
    Note "steps: first '$first', last '$(Get-Text step-explanation)'"
    Send left step-number
    Send left step-number
    Note "third from the end: '$(Get-Text step-explanation)'"
    Invoke-Ui @('scroll-into-view', 'step-explanation') | Out-Null
    Start-Sleep -Milliseconds 400
    Shot $Name
}
# The first step whose explanation matches, and a screenshot of it.
function Show-Step([string]$Pattern, [string]$Name) {
    Invoke-Ui @('invoke', 'calculation-steps', '--action', 'expand') | Out-Null
    Invoke-Ui @('wait-for', 'step-explanation', '--timeout', '5000') | Out-Null
    Send home step-number
    for ($k = 0; ($text = Get-Text step-explanation) -notmatch $Pattern; $k++) {
        if ($k -ge 60) { throw "No step matches '$Pattern'." }
        Send right step-number
    }
    Note "step: '$text'"
    # The end of the page shows the table or matrix of the step, when it has one.
    Invoke-Ui @('scroll', 'PageScroll', '--to', 'bottom') | Out-Null
    Start-Sleep -Milliseconds 400
    Shot $Name
}
function Get-Dialog {
    $line = & winapp ui list-windows -a MatrixStudio 2>&1 | ForEach-Object { "$_" -replace "`e\[[0-9;]*m", '' } |
        Where-Object { $_ -match '\(dialog,' } | Select-Object -First 1
    if ($line -match 'HWND (\d+)') { [long]$Matches[1] }
}
function Wait-Dialog([bool]$Open) {
    $deadline = (Get-Date).AddSeconds(8)
    while ([bool]($dialog = Get-Dialog) -ne $Open) {
        if ((Get-Date) -gt $deadline) { throw "The file dialog did not $(if ($Open) { 'open' } else { 'close' })." }
        Start-Sleep -Milliseconds 200
    }
    Start-Sleep -Milliseconds 800
    $dialog
}
function Use-FileDialog([string]$Keys, [string]$Path) {
    Send $Keys calculate
    $dialog = Wait-Dialog $true
    # The file name box: 1001 in the save dialog, the edit of combo box 1148 in the open dialog.
    if ($Keys -eq 'ctrl+o') { & winapp ui set-value 1148 $Path --type Edit -w $dialog | Out-Null }
    else { & winapp ui set-value 1001 $Path -w $dialog | Out-Null }
    & winapp ui send-keys enter --via send-input -w $dialog | Out-Null
    Wait-Dialog $false | Out-Null
}
function Alt-L([string]$Pattern) {
    Set-Clipboard -Value 'none'
    Send alt+l
    $deadline = (Get-Date).AddSeconds(5)
    while (($latex = "$(Get-Clipboard -Raw)").Trim() -in 'none', '') {
        if ((Get-Date) -gt $deadline) { throw 'Alt+L copied nothing.' }
        Start-Sleep -Milliseconds 200
    }
    if ($latex -notmatch $Pattern) { throw "Alt+L copied: $latex" }
    Note ('Alt+L: ' + (($latex -split '\r?\n' | Where-Object { $_ }) -join ' | '))
}
function Set-Language([string]$Language) {
    Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
    Select-Option language $Language
    Start-Sleep -Milliseconds 500
}

$blocks = '3,1,0,0;0,3,0,0;0,0,3,0;0,0,0,2'

try {
    Step 'language-english'
    Set-Language 'English'
    Select-Option exact-display 'Fractions'
    Send ctrl+4
    Set-Mode exact
    Set-Check show-steps $true

    if ('operations' -in $Parts) {
        Step 'jordan'
        Select-Option operation 'Jordan form'
        Expect-Exact operation-hint 'A = PJP⁻¹, with J in upper Jordan blocks.'
        Set-Matrix $blocks
        Calculate
        Expect-Text 'Eigenvalues and Jordan blocks'
        Expect-Exact result-values-λ-1 '3'
        Expect-Exact result-values-alg-1 '3'
        Expect-Exact result-values-geo-1 '2'
        Expect-Exact result-values-blocks-1 '2, 1'
        Expect-Exact result-values-blocks-2 '1'
        Shot '01-jordan'
        Alt-L '(?s)lambda.*begin\{bmatrix\}.*begin\{bmatrix\}.*begin\{bmatrix\}.*begin\{bmatrix\}'
        Show-Steps '02-jordan-steps'

        Step 'jordan-approximate'
        Set-Matrix '0,0,2;1,0,0;0,1,0'
        Calculate
        Expect-Text 'P is not shown: some eigenvalues have no exact form.'
        Expect-Exact result-reuse-note-5 'Approximations cannot be used as A or B.'
        Shot '03-jordan-approximate'

        Step 'min-poly'
        Select-Option operation 'Minimal polynomial'
        Set-Matrix $blocks
        Calculate
        Expect-Exact result-values 'λ³ − 8λ² + 21λ − 18'
        Expect-Exact result-values-factored '= (λ − 3)²(λ − 2)'
        Shot '04-min-poly'
        Show-Steps '04b-min-poly-steps'

        Step 'power-formula'
        Select-Option operation 'Formula of Aᵏ'
        Calculate
        Expect-Exact result-values 'Aᵏ = 3ᵏG₁ + C(k,1)·3ᵏ⁻¹N₁ + 2ᵏG₂'
        Expect-Text 'G₁ (λ = 3)   4 × 4'
        Shot '05-power-formula'
        Set-Matrix '1,1;1,0'
        Calculate
        Expect-Exact result-values 'Aᵏ = ((1+√5)/2)ᵏG₁ + ((1-√5)/2)ᵏG₂'
        Shot '06-power-formula-radicals'
        Show-Steps '06b-power-formula-steps'

        Step 'quadratic-form'
        Select-Option operation 'Quadratic form and definiteness'
        Set-Matrix '2,1;1,2'
        Calculate
        Expect-Exact result-status 'Positive definite'
        Expect-Exact standard-form 'q = 2y₁² + (3/2)y₂²'
        Shot '07-quadratic-form-exact'
        Show-Steps '07b-quadratic-form-steps'
        Set-Clipboard -Value 'none'
        Invoke-Ui @('invoke', 'standard-form-copy', '--action', 'invoke') | Out-Null
        Start-Sleep -Milliseconds 500
        if ((Get-Clipboard -Raw).Trim() -ne 'q = 2y₁² + (3/2)y₂²') { throw "Standard form copied: $(Get-Clipboard -Raw)" }
        Invoke-Ui @('invoke', 'standard-form-tools', '--action', 'expand') | Out-Null
        Start-Sleep -Milliseconds 500
        Invoke-Ui @('click', 'standard-form-latex') | Out-Null   # UI Automation lists an overflow command twice
        Start-Sleep -Milliseconds 700
        if ((Get-Clipboard -Raw) -notmatch 'q = 2 y_\{1\}\^\{2\} \+ \\frac\{3\}\{2\} y_\{2\}\^\{2\}') { throw "Standard form as LaTeX: $(Get-Clipboard -Raw)" }
        Note 'standard form copied as text and as LaTeX'
        Set-Mode float
        Calculate
        Expect-Exact result-status 'Positive definite'
        Shot '08-quadratic-form-float'
        Set-Mode exact

        Step 'matrix-exp'
        Send ctrl+1
        Select-Option operation 'Matrix exponential eᴬ'
        Set-Matrix '1,-2;2,1'
        Calculate
        Expect-Exact result-values 'eᴬ = e(cos(2) X₁ − sin(2) Y₁)'
        Expect-Text 'X₁ (λ₁ = 1+2i, λ₂ = 1−2i)   2 × 2'
        Shot '09-matrix-exp-exact'
        Show-Steps '09b-matrix-exp-steps'
        Set-Matrix '0,1,0;0,0,1;0,0,0'
        Calculate
        Expect-Text 'Matrix exponential eᴬ   3 × 3'
        Shot '10-matrix-exp-nilpotent'
        Set-Mode float
        Set-Matrix '1,-2;2,1'
        Calculate
        Expect-Text 'Matrix exponential eᴬ   2 × 2'
        Shot '11-matrix-exp-float'
        Set-Mode exact
    }

    if ('modes' -in $Parts) {
        Step 'modes'
        Send ctrl+4
        Set-Matrix '2,1;0,2'
        $note = 'This operation requires exact mode.'
        foreach ($name in 'Minimal polynomial', 'Jordan form', 'Formula of Aᵏ') {
            # Operation first, then the mode.
            Set-Mode exact
            Select-Option operation $name
            Expect-Enabled calculate $true
            Set-Mode float
            Expect-Exact operation-hint $note
            Expect-Enabled calculate $false
            # Another operation in floating point can run; back to this one (mode first, then the operation).
            Select-Option operation 'LU decomposition'
            Expect-Enabled calculate $true
            Select-Option operation $name
            Expect-Exact operation-hint $note
            Expect-Enabled calculate $false
            if ($name -eq 'Jordan form') { Shot '12-exact-only-disabled' }
            Set-Mode exact
            Expect-Enabled calculate $true
            Note "${name}: off in floating point in either order, on again in exact mode"
        }
        Step 'size-limit'
        Resize-Matrix A 33 33
        foreach ($case in @(@('Minimal polynomial', 'The minimal polynomial supports at most 32 × 32 matrices.'),
                            @('Jordan form', 'The Jordan form supports at most 32 × 32 matrices.'),
                            @('Formula of Aᵏ', 'The formula of a matrix power supports at most 32 × 32 matrices.'))) {
            Select-Option operation $case[0]
            Expect-Exact operation-hint $case[1]
            Expect-Enabled calculate $false
        }
        Shot '13-size-limit'
        Send ctrl+1
        Select-Option operation 'Matrix exponential eᴬ'
        Expect-Exact operation-hint 'The exact matrix exponential supports at most 32 × 32 matrices.'
        Expect-Enabled calculate $false
        Set-Mode float
        Expect-Enabled calculate $true
        Set-Mode exact
        Resize-Matrix A 2 2
    }

    if ('formula' -in $Parts) {
        Step 'formula-export'
        Send ctrl+4
        Select-Option operation 'Formula of Aᵏ'
        Set-Matrix '1,1;1,0'
        Calculate
        Expect-Exact result-reuse-note-1 'A formula cannot be used as A or B, or exported as CSV or TSV.'
        Expect-Exact result-reuse-note-3 'It has square roots or complex numbers, so it cannot be used as A or B (they take rational numbers only).'
        Alt-L 'A\^\{k\} = '
        Invoke-Ui @('invoke', 'result-tools-1', '--action', 'expand') | Out-Null
        Start-Sleep -Milliseconds 500
        Expect-Enabled result-use-a-1 $false
        Expect-Enabled result-use-b-1 $false
        Shot '14-formula-not-reused'
        Send esc
        Invoke-Ui @('focus', 'result-copy-1') | Out-Null
        Start-Sleep -Milliseconds 300
        Send ctrl+e
        $dialog = Wait-Dialog $true
        $types = ((& winapp ui get-value FileTypeControlHost -w $dialog --json) -join "`n" | ConvertFrom-Json).text
        Note "save dialog of the formula starts with '$types'"
        & winapp ui invoke FileTypeControlHost --action expand -w $dialog | Out-Null
        Start-Sleep -Milliseconds 500
        & winapp ui screenshot -w $dialog --capture-screen -o (Join-Path $EvidenceDirectory '15-formula-export-types.png') | Out-Null
        $items = & winapp ui search '*.' --type ListItem -w $dialog 2>&1 | ForEach-Object { "$_" -replace "`e\[[0-9;]*m", '' }
        Note "file types: $($items -join ' / ')"
        & winapp ui invoke FileTypeControlHost --action collapse -w $dialog | Out-Null
        $file = Join-Path $EvidenceDirectory 'formula.txt'
        & winapp ui set-value 1001 (Join-Path $EvidenceDirectory 'formula.json') -w $dialog | Out-Null
        & winapp ui send-keys enter --via send-input -w $dialog | Out-Null
        Wait-Dialog $false | Out-Null
        $saved = Get-ChildItem -LiteralPath $EvidenceDirectory -Filter 'formula.*' | Select-Object -First 1
        Note "saved $($saved.Name): $((Get-Content -LiteralPath $saved.FullName -Raw) -replace '\s+', ' ')"
    }

    if ('workspace' -in $Parts) {
        Step 'workspace-v5'
        Send ctrl+4
        Select-Option operation 'Jordan form'
        Set-Matrix '1,1;1,0'
        Set-Check integer-basis $true
        $file = Join-Path $EvidenceDirectory "jordan-v5.matrixstudio"
        if (Test-Path -LiteralPath $file) { throw "$file exists already." }
        Use-FileDialog ctrl+s $file
        $json = Get-Content -LiteralPath $file -Raw | ConvertFrom-Json
        if ($json.Version -ne 5 -or $json.Operation -ne 'jordan' -or $json.Mode -ne 'exact' -or -not $json.Options.IntegerBasis) { throw "Saved: $(Get-Content -LiteralPath $file -Raw)" }
        Set-Check integer-basis $false
        Select-Option operation 'LU decomposition'
        Set-Matrix '5,6;7,8'
        Use-FileDialog ctrl+o $file
        Expect-Exact operation 'Jordan form'
        Expect-Exact A-1-1 '1'
        $state = (Invoke-Ui @('get-property', 'integer-basis', '-p', 'ToggleState')) -join ' '
        if ($state -notmatch 'ToggleState:\s*On') { throw "integer-basis after loading: $state" }
        Calculate
        Note 'saved and reloaded version 5 (jordan, exact, integer basis)'
        Shot '16-workspace-v5'
    }

    if ('languages' -in $Parts) {
        # Names: jordan, min-poly, power-formula, quadratic-form, matrix-exp; modes; the status of quadratic-form; the note.
        foreach ($language in @(
                @('繁體中文', 'zh', 'Jordan 標準型', '最小多項式', 'Aᵏ 一般式', '二次型與正定性', '矩陣指數 eᴬ', '精確分數', '浮點數', '正定', '此運算須使用精確分數模式。'),
                @('日本語', 'ja', 'ジョルダン標準形', '最小多項式', 'Aᵏ の一般式', '二次形式と定値性', '行列指数関数 eᴬ', '厳密な分数', '浮動小数点', '正定値', 'この演算には厳密な分数モードが必要です。'),
                @('English', 'en', 'Jordan form', 'Minimal polynomial', 'Formula of Aᵏ', 'Quadratic form and definiteness', 'Matrix exponential eᴬ', 'Exact fractions', 'Floating point', 'Positive definite', 'This operation requires exact mode.'))) {
            $id = $language[1]
            Step "language-$id"
            Set-Language $language[0]
            $script:Modes = @{ exact = $language[7]; float = $language[8] }
            Send ctrl+4
            Set-Mode exact
            Set-Matrix $blocks
            $number = 20
            foreach ($case in @(@('jordan', $language[2]), @('min-poly', $language[3]), @('power-formula', $language[4]))) {
                Select-Option operation $case[1]
                Set-Mode exact
                Calculate
                Shot "$number-$id-$($case[0])"
                Show-Steps "$number-$id-$($case[0])-steps"
                $number++
                Set-Mode float
                Expect-Exact operation-hint $language[10]
                Expect-Enabled calculate $false
                if ($case[0] -eq 'jordan') {
                    Invoke-Ui @('scroll-into-view', 'operation') | Out-Null
                    Start-Sleep -Milliseconds 400
                    Shot "$number-$id-exact-only"
                }
                $number++
                Set-Mode exact
            }
            Select-Option operation $language[5]
            Set-Matrix '2,1;1,2'
            Calculate
            Expect-Exact result-status $language[9]
            Shot "$number-$id-quadratic-form"
            Show-Steps "$number-$id-quadratic-form-steps"
            $number++
            Send ctrl+1
            Select-Option operation $language[6]
            Set-Matrix '1,-2;2,1'
            Calculate
            Shot "$number-$id-matrix-exp-exact"
            Show-Steps "$number-$id-matrix-exp-exact-steps"
            $number++
            Set-Mode float
            Calculate
            Shot "$number-$id-matrix-exp-float"
            Set-Mode exact
        }
    }

    if ('layout' -in $Parts) {
        $english = $script:Modes
        Step 'layout-language'
        Set-Language '繁體中文'
        $script:Modes = @{ exact = '精確分數'; float = '浮點數' }
        Send ctrl+4
        Set-Mode exact
        Set-Check show-steps $true
        Step 'layout-min-poly'
        Select-Option operation '最小多項式'
        Set-Matrix $blocks
        Calculate
        Show-Step '的秩' '50-min-poly-ranks'
        Expect-Exact step-values-label-2 'f₁(A)ᵏ 的秩'
        Step 'layout-jordan'
        Select-Option operation 'Jordan 標準型'
        Calculate
        Show-Step '區塊數' '51-jordan-ranks'
        Expect-Exact step-values-label-2 'N₁ᵏ 的秩'
        Expect-Exact step-values-label-4 '大小 = k 的區塊數'
        Show-Step 'N₁v、v 放在 P 的第 1～2 行' '52-jordan-chain'
        Step 'layout-power-formula'
        Select-Option operation 'Aᵏ 一般式'
        Set-Matrix '0,1;0,0'
        Calculate
        Expect-Text '公式適用於 k ≥ 1，並約定 0⁰ = 1。'
        Shot '53-power-formula-warning'
        Set-Matrix '1,-2;2,1'
        Calculate
        Expect-Text 'G₂（λ = 1−2i）   2 × 2'
        Shot '54-power-formula-minus'
        Step 'layout-quadratic-form'
        Select-Option operation '二次型與正定性'
        Set-Matrix '2,1;1,2'
        Calculate
        Show-Step 'P 見結果' '55-quadratic-form-last-step'
        Step 'layout-matrix-exp'
        Send ctrl+1
        Select-Option operation '矩陣指數 eᴬ'
        Set-Matrix '1,-2;2,1'
        Calculate
        Expect-Text 'X₁（λ₁ = 1+2i、λ₂ = 1−2i）   2 × 2'
        Shot '56-matrix-exp-minus'
        Set-Matrix '0,1,0;0,0,1;0,0,0'
        Calculate
        Expect-Text '矩陣指數 eᴬ   3 × 3'
        Shot '57-matrix-exp-nilpotent'
        # A matrix, not a formula: it can go back to A.
        Send alt+a
        Expect-Exact A-1-3 '1/2'
        Set-Language 'English'
        $script:Modes = $english
    }

    if ('cancel' -in $Parts) {
        Step 'cancel'
        Send ctrl+1
        Set-Mode float
        Select-Option operation 'Random matrix'
        foreach ($field in 'Rows', 'Columns') { Invoke-Ui @('set-value', $field, '1000', '--type', 'Edit') | Out-Null }
        Calculate
        Start-Sleep -Seconds 1
        Send alt+a
        Start-Sleep -Seconds 1
        Select-Option operation 'Matrix exponential eᴬ'
        # UI Automation in this process: a winapp command takes about a second, too long to time a cancellation.
        Add-Type -AssemblyName UIAutomationClient, UIAutomationTypes
        $root = [Windows.Automation.AutomationElement]::FromHandle([IntPtr]$Hwnd)
        function Find-Id([string]$Id) {
            $root.FindFirst('Descendants', [Windows.Automation.PropertyCondition]::new([Windows.Automation.AutomationElement]::AutomationIdProperty, $Id))
        }
        function Press($Element) { $Element.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke() }
        function Wait-Until([scriptblock]$Condition, [int]$Seconds, [string]$What) {
            $limit = [Diagnostics.Stopwatch]::StartNew()
            while (-not (& $Condition)) {
                if ($limit.Elapsed.TotalSeconds -gt $Seconds) { throw "Timed out waiting for $What." }
                Start-Sleep -Milliseconds 15
            }
        }
        $calculate = Find-Id calculate
        # Once to the end first, for the time without cancelling.
        $watch = [Diagnostics.Stopwatch]::StartNew()
        Press $calculate
        Wait-Until { -not $calculate.Current.IsEnabled } 5 'the calculation to start'
        Wait-Until { $calculate.Current.IsEnabled } 120 'the calculation to end'
        $whole = $watch.Elapsed.TotalSeconds
        Note ('run to the end: {0:F2} s' -f $whole)
        Invoke-Ui @('scroll-into-view', 'result-values') | Out-Null
        Shot '41-matrix-exp-1000'
        foreach ($after in $CancelAfter) {
            if ($after -ge 0.85 * $whole) { continue }   # it could end just before Cancel is pressed
            $watch = [Diagnostics.Stopwatch]::StartNew()
            Press $calculate
            Wait-Until { $null -ne ($script:CancelButton = Find-Id cancel) } 5 'the Cancel button'
            while ($watch.Elapsed.TotalSeconds -lt $after) { Start-Sleep -Milliseconds 10 }
            $watch.Restart()
            Press $script:CancelButton
            # The window answers as soon as Cancel has gone; Calculate comes back when the work in the background ends.
            Wait-Until { $null -eq (Find-Id cancel) } 10 'the window after Cancel'
            $answered = $watch.Elapsed.TotalSeconds
            Wait-Until { $calculate.Current.IsEnabled } 60 'the cancelled calculation to end'
            Note ('cancelled {0:F2} s after Calculate: the window answered after {1:F2} s, the background work ended after {2:F2} s' -f $after, $answered, $watch.Elapsed.TotalSeconds)
            # The message, soon after: cancelled, or ended in the background after cancelling.
            if (-not (Test-Path -LiteralPath (Join-Path $EvidenceDirectory '40-cancelled.png'))) {
                Shot '40-cancelled'
                Expect-Text 'cancelled'
            }
            Start-Sleep -Milliseconds 1500
        }
    }
    Write-Results 'PASS'
}
finally {
    if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard }
}
