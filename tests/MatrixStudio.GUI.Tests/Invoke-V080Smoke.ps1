[CmdletBinding()]
param(
    [Parameter(Mandatory)][long]$Hwnd,
    [Parameter(Mandatory)][string]$EvidenceDirectory,
    # Only these parts: operations, refusals, workspace, languages, layout.
    [string[]]$Parts = @('operations', 'refusals', 'workspace', 'languages', 'layout')
)
# v0.8.0 stage 6 check of the GUI: orth-diag, ldlt, projection-matrix and the new exact modes (QR, Gram–Schmidt,
# vectors, least squares, pseudoinverse, Cholesky, SVD) with their titles, reuse notes and steps; the limits and
# refusals; version-6 workspaces (and floating point keeping its version); the three languages; and long radicals.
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
    $lines = @("Invoke-V080Smoke $((Get-Date).ToString('s')) ($($Parts -join ', ')) $Outcome", "retries: $script:Retries", '') + $script:Log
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
function Set-Matrix([string]$Text, [string]$Mark = 'A') {
    $rows = @($Text -split ';' | ForEach-Object { , @($_ -split ',') })
    Resize-Matrix $Mark $rows.Count $rows[0].Count
    for ($r = 0; $r -lt $rows.Count; $r++) {
        for ($c = 0; $c -lt $rows[$r].Count; $c++) { Invoke-Ui @('set-value', "$Mark-$($r + 1)-$($c + 1)", $rows[$r][$c]) | Out-Null }
    }
}
$script:Modes = @{ exact = 'Exact fractions'; float = 'Floating point' }
function Set-Mode([string]$Mode) { Select-Option arithmetic $script:Modes[$Mode] }
function Set-Check([string]$Selector, [bool]$On) {
    $state = ((Invoke-Ui @('get-property', $Selector, '-p', 'ToggleState', '--json')) -join "`n" | ConvertFrom-Json).properties.ToggleState
    if (($state -eq 'On') -ne $On) { Invoke-Ui @('invoke', $Selector, '--action', 'toggle') | Out-Null }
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
function Get-Dialog {
    # From the JSON, not the text lines, which wrap at the console width. The file dialogs are #32770 windows.
    $windows = (& winapp ui list-windows -a MatrixStudio --json 2>$null) -join "`n"
    if (-not $windows.Trim()) { return }
    $dialog = @($windows | ConvertFrom-Json) | Where-Object { $_.label -eq 'dialog' -or $_.className -eq '#32770' } | Select-Object -First 1
    if ($dialog) { [long]$dialog.hwnd }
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

function Expect-Like([string]$Selector, [string]$Pattern) {
    $actual = Get-Text $Selector
    if ($actual -notlike $Pattern) { throw "$Selector expected '$Pattern' but found '$actual'" }
    Note "$Selector = '$actual'"
}
# Calculate where Core refuses the input: the message, and the window stays usable.
function Expect-Refusal([string]$Text, [string]$Name) {
    Expect-Enabled calculate $true
    Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
    Expect-Text $Text
    Expect-Enabled calculate $true
    if ($Name) { Shot $Name }
}
# Outputs k offers Use as A (or shows it disabled with the reason).
function Expect-Reuse([int]$Output, [bool]$Offered) {
    $note = & winapp ui get-value "result-reuse-note-$Output" -w $Hwnd --json 2>$null
    $shown = $LASTEXITCODE -eq 0
    if ($shown -eq $Offered) { throw "Output ${Output}: reuse note shown = $shown, expected $(-not $Offered)" }
    Note "output $Output can go back to A/B: $Offered"
}
$radical = 'It has square roots or complex numbers, so it cannot be used as A or B (they take rational numbers only).'

try {
    Step 'language-english'
    Set-Language 'English'
    Select-Option exact-display 'Fractions'
    Send ctrl+4
    Set-Mode exact
    Set-Check show-steps $true

    if ('operations' -in $Parts) {
        Step 'qr'
        Select-Option operation 'QR decomposition'
        Expect-Like operation-hint 'A = QR in compact form*'
        Set-Matrix '1,1,0;1,0,1;0,1,1'
        Calculate
        foreach ($title in 'Q (orthonormal columns)   3 × 3', 'R (upper triangular or echelon)   3 × 3', 'V (orthogonal columns)   3 × 3', 'Squared lengths ‖vₖ‖²   3 × 1') { Expect-Text $title }
        Expect-Exact result-reuse-note-1 $radical
        Expect-Reuse 2 $false
        Expect-Reuse 3 $true
        Expect-Reuse 4 $true
        Shot '01-qr'
        Alt-L 'sqrt\{2\}'
        Show-Steps '01b-qr-steps'
        Send alt+a   # the first reusable output: V
        Expect-Exact A-1-2 '1/2'
        Set-Matrix '1,2,0;1,2,1;0,0,1'
        Calculate
        Expect-Text 'Column 2 depends on earlier columns and was skipped; Q has 2 columns.'
        Shot '02-qr-dependent'
        Set-Mode float
        Expect-Exact operation-hint 'A = QR'
        Set-Mode exact

        Step 'cholesky'
        Select-Option operation 'Cholesky decomposition'
        Set-Matrix '2,1;1,2'
        Calculate
        Expect-Text 'L (lower triangular)   2 × 2'
        Expect-Reuse 1 $false
        Show-Steps '03-cholesky-steps'
        Set-Matrix '4,2;2,5'
        Calculate
        Expect-Reuse 1 $true

        Step 'ldlt'
        Select-Option operation 'LDLᵀ decomposition'
        Set-Matrix '1,1,-1;1,1,-2;-1,-2,1'
        Calculate
        Expect-Text 'P (row and column order)   3 × 3'
        1..3 | ForEach-Object { Expect-Reuse $_ $true }
        Shot '04-ldlt'
        Show-Steps '04b-ldlt-steps'

        Step 'svd'
        Select-Option operation 'Singular value decomposition'
        Set-Matrix '1,1;0,1;1,0'
        Calculate
        Expect-Text 'U (left singular vectors)   3 × 3'
        Expect-Text 'Σ (singular values)   3 × 2'
        Shot '05-svd'
        Show-Steps '05b-svd-steps'
        Set-Matrix '1,1;0,1'
        Calculate
        Expect-Text 'Squared singular values σ²   2 × 1'
        Expect-Exact result-reuse-note-1 $radical
        Shot '06-svd-sigma2'
        Set-Matrix '1,1,0;0,1,1;0,0,1'
        Calculate
        Expect-Text 'Approximate σ²≈   3 × 1'
        Expect-Exact result-reuse-note-1 'Approximations cannot be used as A or B.'
        Shot '07-svd-approximate'

        Step 'orth-diag'
        Select-Option operation 'Orthogonal diagonalization'
        Set-Matrix '2,1,0;1,2,1;0,1,2'
        Calculate
        Expect-Text 'Q (orthonormal eigenvectors)   3 × 3'
        Shot '08-orth-diag-level1'
        Show-Steps '08b-orth-diag-steps'
        Set-Matrix '1,1;1,0'
        Calculate
        Expect-Text 'V (orthogonal columns)   2 × 2'
        Shot '09-orth-diag-level2'
        Set-Matrix '2,1,0;1,0,1;0,1,1'
        Calculate
        Expect-Text 'Approximate eigenvalues λ≈   3 × 1'
        Shot '10-orth-diag-level3'
        Set-Mode float
        Calculate
        Expect-Text 'Q (orthonormal eigenvectors)   3 × 3'
        Shot '11-orth-diag-float'
        Set-Mode exact

        Step 'equations'
        Send ctrl+3
        Select-Option operation 'Least squares'
        Set-Matrix '1,0;1,1;1,2'
        Set-Matrix '1;1;4' B
        Calculate
        Expect-Text 'Least-squares solution x̂   2 × 1'
        Expect-Text 'Squared error ‖e‖²'
        Expect-Exact result-values-4 '3/2'
        1..4 | ForEach-Object { Expect-Reuse $_ $true }
        Shot '12-least-squares'
        Show-Steps '12b-least-squares-steps'
        Select-Option operation 'Projection matrix'
        Calculate
        Expect-Text 'Projection matrix P   3 × 3'
        Expect-Reuse 1 $true
        Shot '13-projection'
        Set-Mode float
        Calculate
        Expect-Text 'Projection matrix P   3 × 3'
        Set-Mode exact

        Step 'pinv'
        Send ctrl+1
        Select-Option operation 'Pseudoinverse'
        Set-Matrix '1,2;2,4;3,6'
        Calculate
        Expect-Text 'Pseudoinverse A⁺   2 × 3'
        Expect-Reuse 1 $true
        Shot '14-pinv'

        Step 'vectors'
        Send ctrl+2
        Set-Matrix '1,2,3'
        Set-Matrix '4,5,6' B
        Select-Option operation 'Vector length'
        Calculate
        Expect-Exact result-values '√14'
        Expect-Reuse 1 $false
        Shot '15-length'
        Select-Option operation 'Normalize'
        Calculate
        Expect-Reuse 1 $false
        Select-Option operation 'Dot product'
        Calculate
        Expect-Exact result-values '32'
        foreach ($name in 'Vector addition', 'Vector subtraction', 'Vector scaling', 'Outer product', '3D cross product', 'Project A onto B') {
            Select-Option operation $name
            Calculate
            Expect-Reuse 1 $true
        }
        Select-Option operation 'Orthogonalize columns'
        Set-Matrix '1,1;1,0;0,1'
        Calculate
        Expect-Text 'Q (orthonormal columns)   3 × 2'
        Shot '16-orthogonalize'
        Select-Option operation 'Angle (rad)'
        Expect-Exact operation-hint 'This operation requires floating-point mode.'
    }

    if ('refusals' -in $Parts) {
        Step 'refusals'
        Send ctrl+4
        Select-Option operation 'LDLᵀ decomposition'
        Set-Matrix '0,1;1,0'
        Expect-Refusal 'A has no LDLᵀ factorization with symmetric row and column swaps' '20-ldlt-refused'
        Set-Matrix '1,2;3,4'
        Expect-Refusal 'LDLᵀ requires a symmetric matrix: A is not symmetric.'
        Set-Mode float
        Expect-Exact operation-hint 'This operation requires exact mode.'
        Expect-Enabled calculate $false
        Set-Mode exact
        Select-Option operation 'Orthogonal diagonalization'
        Expect-Refusal 'Orthogonal diagonalization requires a symmetric matrix'
        Select-Option operation 'Cholesky decomposition'
        Set-Matrix '1,2;2,1'
        Expect-Refusal 'A is indefinite (n₊ = 1, n₋ = 1, n₀ = 0)' '21-cholesky-refused'
        Set-Matrix '1,2,3;4,5,6'
        Expect-Exact operation-hint 'A must be square.'
        Resize-Matrix A 33 33
        foreach ($case in @(@('QR decomposition', 'QR'), @('Cholesky decomposition', 'Cholesky'), @('Singular value decomposition', 'SVD'), @('Orthogonal diagonalization', 'orthogonal diagonalization'))) {
            Select-Option operation $case[0]
            Expect-Exact operation-hint "Exact $($case[1]) supports at most 32 rows and 32 columns."
            Expect-Enabled calculate $false
        }
        Shot '22-size-limit'
        Select-Option operation 'QR decomposition'
        Set-Mode float
        Expect-Enabled calculate $true
        Set-Mode exact
        Resize-Matrix A 2 2
    }

    if ('workspace' -in $Parts) {
        Step 'workspace-v6'
        $count = 0
        foreach ($case in @(
                @('svd-exact', 'ctrl+4', 'Singular value decomposition', 'exact', 'svd', 6), @('svd-float', 'ctrl+4', 'Singular value decomposition', 'float', 'svd', 1),
                @('orth-diag-float', 'ctrl+4', 'Orthogonal diagonalization', 'float', 'orth-diag', 6), @('projection-exact', 'ctrl+3', 'Projection matrix', 'exact', 'projection-matrix', 6),
                @('length-exact', 'ctrl+2', 'Vector length', 'exact', 'length', 6), @('eigen-exact', 'ctrl+4', 'Eigenvalues and eigenvectors', 'exact', 'eigen', 4))) {
            $file = Join-Path $EvidenceDirectory "$($case[0]).matrixstudio"
            if (Test-Path -LiteralPath $file) { throw "$file exists already." }
            Send $case[1]
            Set-Mode $case[3]
            Select-Option operation $case[2]
            Set-Matrix $(if ($case[4] -eq 'length') { '2,1' } else { '2,1;1,2' })
            Use-FileDialog ctrl+s $file
            $json = Get-Content -LiteralPath $file -Raw | ConvertFrom-Json
            if ($json.Version -ne $case[5] -or $json.Operation -ne $case[4] -or $json.Mode -ne $case[3]) { throw "$($case[0]): $(Get-Content -LiteralPath $file -Raw)" }
            Note "$($case[0]) saved as version $($json.Version)"
        }
        $file = Join-Path $EvidenceDirectory 'svd-exact.matrixstudio'
        $hash = (Get-FileHash -LiteralPath $file).Hash
        Send ctrl+4
        Set-Mode float
        Select-Option operation 'LU decomposition'
        Set-Matrix '5,6;7,8'
        Use-FileDialog ctrl+o $file
        Expect-Exact operation 'Singular value decomposition'
        Expect-Exact arithmetic 'Exact fractions'
        Expect-Exact A-1-1 '2'
        Calculate
        if ((Get-FileHash -LiteralPath $file).Hash -ne $hash) { throw 'The workspace file changed.' }
        Note 'reloaded version 6 (svd, exact) and calculated; the file is unchanged'
        Shot '30-workspace-v6'
    }

    if ('languages' -in $Parts) {
        $english = $script:Modes
        foreach ($language in @(
                @('繁體中文', 'zh', '精確分數', '浮點數', 'QR 分解', 'LDLᵀ 分解', '正交對角化', '奇異值分解', 'Cholesky 分解', '最小平方法', '投影矩陣'),
                @('日本語', 'ja', '厳密な分数', '浮動小数点', 'QR 分解', 'LDLᵀ 分解', '直交対角化', '特異値分解', 'コレスキー分解', '最小二乗法', '射影行列'))) {
            $id = $language[1]
            Step "language-$id"
            Set-Language $language[0]
            $script:Modes = @{ exact = $language[2]; float = $language[3] }
            Send ctrl+4
            Set-Mode exact
            $number = 40
            foreach ($case in @(@('qr', $language[4], '1,2,0;1,2,1;0,0,1'), @('ldlt', $language[5], '1,1,-1;1,1,-2;-1,-2,1'), @('orth-diag', $language[6], '1,1;1,0'),
                                @('svd', $language[7], '1,1;0,1'), @('svd-full', $language[7], '1,1;0,1;1,0'))) {
                Select-Option operation $case[1]
                Set-Matrix $case[2]
                Calculate
                Shot "$number-$id-$($case[0])"
                Show-Steps "$number-$id-$($case[0])-steps"
                $number++
            }
            Select-Option operation $language[8]
            Set-Matrix '1,2;2,1'
            Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
            Start-Sleep -Milliseconds 1200
            Shot "$number-$id-cholesky-refused"
            $number++
            Send ctrl+3
            foreach ($case in @(@('least-squares', $language[9]), @('projection', $language[10]))) {
                Select-Option operation $case[1]
                Set-Matrix '1,0;1,1;1,2'
                Set-Matrix '1;1;4' B
                Calculate
                Shot "$number-$id-$($case[0])"
                Show-Steps "$number-$id-$($case[0])-steps"
                $number++
            }
        }
        Step 'language-back'
        Set-Language 'English'
        $script:Modes = $english
    }

    if ('layout' -in $Parts) {
        # Long radicals: the matrix scrolls sideways, and Copy gives every cell in full.
        Step 'layout'
        Send ctrl+4
        Set-Mode exact
        Select-Option operation 'QR decomposition'
        Set-Matrix '3,-7,2,9,4,-1;5,1,-8,6,2,7;-4,9,3,1,-6,5;8,2,7,-3,1,4;1,-5,6,2,9,-8;7,3,-2,8,5,6'
        Calculate
        $scroll = (Invoke-Ui @('get-property', 'result-values', '-p', 'HorizontallyScrollable')) -join ' '
        Note "Q 6 × 6: $scroll"
        Set-Clipboard -Value 'none'
        Invoke-Ui @('invoke', 'result-copy-1', '--action', 'invoke') | Out-Null
        Start-Sleep -Milliseconds 800
        $cells = (Get-Clipboard -Raw).Trim() -split '\r?\n' | ForEach-Object { , ($_ -split "`t") }
        if ($cells.Count -ne 6 -or $cells[0].Count -ne 6 -or (($cells | ForEach-Object { $_ }) -match '…').Count) { throw "Copied: $(Get-Clipboard -Raw)" }
        Note "copied in full; longest cell: $(($cells | ForEach-Object { $_ } | Sort-Object Length)[-1])"
        Shot '60-long-radicals'
    }
    Write-Results 'PASS'
}
finally {
    if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard }
}
