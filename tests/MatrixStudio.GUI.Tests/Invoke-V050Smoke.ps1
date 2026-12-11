[CmdletBinding()]
param(
    [Parameter(Mandatory)][long]$Hwnd,
    [Parameter(Mandatory)][string]$EvidenceDirectory,
    # Workspace files written by earlier versions (v0.2.0, v0.3.0, v0.4.0): each must open.
    [string[]]$OldWorkspaces = @()
)
# v0.5.0 stage 5 check of the new operations in the GUI: each once in exact mode with steps, three in floating point,
# scalar outputs, step explanations, Alt+L, input checks, version-3 workspaces and the three languages.
# Uses send-input (real key events), so the app window must be able to take the foreground. The clipboard is restored.
$ErrorActionPreference = 'Stop'
$null = New-Item -ItemType Directory -Force $EvidenceDirectory
$EvidenceDirectory = [IO.Path]::GetFullPath($EvidenceDirectory)
$script:Steps = [ordered]@{}
$script:Log = [Collections.Generic.List[string]]::new()
function Step([string]$Name) { $script:Step = $Name; $script:Steps[$Name] = [Collections.Generic.List[string]]::new() }
function Note-Retry([string]$What) { if ($script:Step) { $script:Steps[$script:Step].Add($What) } }
function Note([string]$Line) { $script:Log.Add("  [$script:Step] $Line") }
function Write-Results([string]$Outcome) {
    $lines = @("Invoke-V050Smoke $((Get-Date).ToString('s')) $Outcome", '')
    $total = 0
    foreach ($name in $script:Steps.Keys) {
        $retries = $script:Steps[$name]
        $total += $retries.Count
        $detail = if ($retries.Count) { '  ' + ($retries -join '; ') } else { '' }
        $lines += '{0,-30} retries {1}{2}' -f $name, $retries.Count, $detail
    }
    $lines += '', "total retries: $total", '', 'Observed:'
    $lines += $script:Log
    Set-Content -LiteralPath (Join-Path $EvidenceDirectory 'results.txt') -Value $lines -Encoding utf8
}
$savedClipboard = Get-Clipboard -Raw
trap { Write-Results "FAIL in step '$script:Step': $_"; if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard }; break }

function Invoke-Ui([string[]]$Command) {
    $result = & winapp ui @Command -w $Hwnd
    if ($LASTEXITCODE -ne 0) {
        Note-Retry "$($Command[0]) $($Command[1])"
        if ($Command[0] -in 'focus', 'set-value', 'get-value', 'invoke', 'hover') {
            & winapp ui wait-for $Command[1] --timeout 5000 -w $Hwnd | Out-Null
        }
        if ($Command[0] -in 'send-keys', 'hover', 'focus') { Restore-Foreground }
        $result = & winapp ui @Command -w $Hwnd
        if ($LASTEXITCODE -ne 0) { throw "winapp ui $($Command -join ' ') failed: $result" }
    }
    $result
}
function Restore-Foreground {
    $scratch = Join-Path ([IO.Path]::GetTempPath()) 'matrix-studio-foreground.png'
    & winapp ui screenshot -w $Hwnd --focus -o $scratch | Out-Null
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
function Select-Option([string]$Selector, [string]$Value) {
    for ($attempt = 1; ; $attempt++) {
        try {
            Invoke-Ui @('invoke', $Selector, '--action', 'expand') | Out-Null
            Invoke-Ui @('wait-for', $Value, '--type', 'ListItem', '--timeout', '5000') | Out-Null
            Start-Sleep -Milliseconds 200
            Invoke-Ui @('invoke', $Value, '--type', 'ListItem', '--action', 'select') | Out-Null
            Start-Sleep -Milliseconds 300
            # A drop-down that stays open after the selection has not committed it: Enter commits the focused item.
            if (((Invoke-Ui @('get-property', $Selector, '-p', 'ExpandCollapseState')) -join ' ') -match 'ExpandCollapseState:\s*Expanded') {
                Note-Retry "enter "
                Invoke-Ui @('send-keys', 'enter', '--via', 'send-input') | Out-Null
                Start-Sleep -Milliseconds 400
            }
            Invoke-Ui @('wait-for', $Selector, '--value', $Value, '--timeout', '3000') | Out-Null
            return
        }
        catch {
            if ($attempt -ge 2) { throw }
            Note-Retry "select $Value"
            & winapp ui invoke $Selector --action collapse -w $Hwnd | Out-Null
            Start-Sleep -Milliseconds 500
        }
    }
}
function Get-Text([string]$Selector) { ((Invoke-Ui @('get-value', $Selector, '--json')) -join "`n" | ConvertFrom-Json).text.Trim() }
function Expect-Exact([string]$Selector, [string]$Value) {
    $actual = Get-Text $Selector
    if ($actual -ne $Value) { throw "$Selector expected '$Value' but found '$actual'" }
}
function Expect-Value([string]$Selector, [string]$Part) {
    Invoke-Ui @('wait-for', $Selector, '--value', $Part, '--contains', '--timeout', '5000') | Out-Null
}
function Expect-Text([string]$Text) { Invoke-Ui @('wait-for', $Text, '--timeout', '5000') | Out-Null }
function Expect-Enabled([string]$Selector, [bool]$Enabled) {
    Invoke-Ui @('wait-for', $Selector, '-p', 'IsEnabled', '--value', "$Enabled", '--timeout', '3000') | Out-Null
}
function Shot([string]$Name) { Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory "$Name.png")) | Out-Null }

function Set-Matrix([string]$Mark, [string[][]]$Rows) {
    # Resize, then type every cell (set-value keeps the text as typed, like the shortcut smoke test).
    Invoke-Ui @('invoke', "$Mark-dimensions", '--action', 'invoke') | Out-Null
    Invoke-Ui @('set-value', "$Mark-rows", "$($Rows.Count)") | Out-Null
    Invoke-Ui @('set-value', "$Mark-columns", "$($Rows[0].Count)") | Out-Null
    Invoke-Ui @('invoke', "$Mark-resize", '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 300
    for ($r = 0; $r -lt $Rows.Count; $r++) {
        for ($c = 0; $c -lt $Rows[$r].Count; $c++) { Invoke-Ui @('set-value', "$Mark-$($r + 1)-$($c + 1)", $Rows[$r][$c]) | Out-Null }
    }
}
function Matrix([string]$Text) { , @($Text -split ';' | ForEach-Object { , @($_ -split ',') }) }
function Set-Mode([string]$Mode) { Select-Option arithmetic $(if ($Mode -eq 'exact') { 'Exact fractions' } else { 'Floating point' }) }
function Set-Steps([bool]$On) {
    $state = (Invoke-Ui @('get-property', 'show-steps', '-p', 'ToggleState')) -join ' '
    if (($state -match 'ToggleState:\s*On') -ne $On) { Invoke-Ui @('invoke', 'show-steps', '--action', 'toggle') | Out-Null }
}
function Calculate {
    # The previous result stays on screen until the new one replaces it (same ids), so wait a fixed time: every input
    # here calculates in milliseconds. Ctrl+Enter itself is covered by Invoke-ShortcutSmoke.
    Expect-Enabled calculate $true
    Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 1200
    Expect-Enabled calculate $true
    Invoke-Ui @('wait-for', 'result-tools-1', '--timeout', '15000') | Out-Null
    Start-Sleep -Milliseconds 300
}function Copied-Output([int]$Number) {
    Set-Clipboard -Value 'none'
    # The id can match the same button twice in UI Automation: invoke the selector search gives for it.
    $selector = ((Invoke-Ui @('search', "result-copy-$Number", '--json')) -join "`n" | ConvertFrom-Json).matches[0].selector
    Invoke-Ui @('invoke', $selector, '--action', 'invoke') | Out-Null
    $deadline = (Get-Date).AddSeconds(5)
    while (($text = "$(Get-Clipboard -Raw)".Trim()) -eq 'none') {
        if ((Get-Date) -gt $deadline) { throw "Copy of output $Number put nothing on the clipboard." }
        Start-Sleep -Milliseconds 200
    }
    ($text -split '\r?\n' | ForEach-Object { ($_.Trim() -split '\t') -join ',' }) -join ';'
}
function Expect-Output([int]$Number, [string]$Expected) {
    $actual = Copied-Output $Number
    if ($actual -ne $Expected) { throw "Output $Number expected [$Expected] but copied [$actual]" }
    Note "output $Number = [$actual]"
}
function Expect-Near([int]$Number, [string]$Expected) {
    # Floating point: the copied values within 1e-9 of the expected ones.
    $actual = Copied-Output $Number
    $a = @($actual -split '[,;]' | ForEach-Object { [double]$_ }); $e = @($Expected -split '[,;]' | ForEach-Object { [double]$_ })
    if ($a.Count -ne $e.Count -or @(0..($a.Count - 1) | Where-Object { [math]::Abs($a[$_] - $e[$_]) -gt 1e-9 }).Count) {
        throw "Output $Number expected about [$Expected] but copied [$actual]"
    }
    Note "output $Number = [$actual]"
}
function Expect-Scalar([int]$Number, [string]$Expected) {
    $id = if ($Number -eq 1) { 'result-values' } else { "result-values-$Number" }
    Expect-Exact $id $Expected
    Note "scalar $Number = $Expected"
}
function Step-Explanations {
    # Open the steps, record the first explanation and walk to the last with End on the slider.
    Invoke-Ui @('invoke', 'calculation-steps', '--action', 'expand') | Out-Null
    Invoke-Ui @('wait-for', 'step-explanation', '--timeout', '5000') | Out-Null
    $first = Get-Text step-explanation
    $last = $first
    & winapp ui wait-for step-number --timeout 1000 -w $Hwnd | Out-Null
    if ($LASTEXITCODE -eq 0) {
        Send end step-number
        $last = Get-Text step-explanation
    }
    Note "steps: first '$first', last '$last'"
    $first, $last
}
function Step-At([int]$Number) {
    Invoke-Ui @('focus', 'step-number') | Out-Null
    Send home
    for ($i = 1; $i -lt $Number; $i++) { Send right }
    Get-Text step-explanation
}
function Get-Dialog {
    $line = & winapp ui list-windows -a MatrixStudio 2>&1 | ForEach-Object { "$_" -replace "`e\[[0-9;]*m", '' } |
        Where-Object { $_ -match '\(dialog,' } | Select-Object -First 1
    if ($line -match 'HWND (\d+)') { [long]$Matches[1] }
}
function Use-FileDialog([string]$Keys, [string]$Path) {
    Send $Keys calculate
    $deadline = (Get-Date).AddSeconds(8)
    while (-not ($dialog = Get-Dialog)) {
        if ((Get-Date) -gt $deadline) { throw "$Keys opened no file dialog." }
        Start-Sleep -Milliseconds 200
    }
    Start-Sleep -Milliseconds 800
    # The file name box: 1001 in the save dialog, the edit of combo box 1148 in the open dialog.
    if ($Keys -eq 'ctrl+o') { & winapp ui set-value 1148 $Path --type Edit -w $dialog | Out-Null }
    else { & winapp ui set-value 1001 $Path -w $dialog | Out-Null }
    & winapp ui send-keys enter --via send-input -w $dialog | Out-Null
    $deadline = (Get-Date).AddSeconds(8)
    while (Get-Dialog) {
        if ((Get-Date) -gt $deadline) { throw "The file dialog for $Path did not close." }
        Start-Sleep -Milliseconds 200
    }
    Start-Sleep -Milliseconds 800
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
    Note ("Alt+L: " + (($latex -split '\r?\n' | Where-Object { $_ -notmatch '^%' -and $_ }) -join ' | '))
}

try {
    Step 'language-english'
    Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
    Select-Option language English
    Expect-Exact Heading 'Settings'

    # ---- Matrix page: minor, cofactor matrix, adjugate, cofactor expansion (E2, det = -1) ----
    $e2 = Matrix '2,1,1;1,3,2;1,0,0'
    Step 'matrix-menu-order'
    Send ctrl+1
    Expect-Exact Heading 'Matrices'
    Invoke-Ui @('invoke', 'operation', '--action', 'expand') | Out-Null
    Start-Sleep -Milliseconds 500
    Shot '01-matrix-menu'
    Send esc
    Set-Mode exact
    Set-Steps $true
    Set-Matrix A $e2

    Step 'minor-exact'
    Select-Option operation 'Minor and cofactor'
    Invoke-Ui @('set-value', 'minor-row', '4') | Out-Null
    Expect-Value operation-hint 'i and j must be whole numbers from 1 to 3.'
    Expect-Enabled calculate $false
    Shot '02-minor-out-of-range'
    Invoke-Ui @('set-value', 'minor-row', '1') | Out-Null
    Invoke-Ui @('set-value', 'minor-column', '2') | Out-Null
    Expect-Enabled calculate $true
    Calculate
    Expect-Scalar 1 '-2'
    Expect-Scalar 2 '2'
    Expect-Text 'Minor M[1,2]'
    Expect-Text 'Cofactor C[1,2]'
    $null = Step-Explanations
    Shot '03-minor-exact'
    Alt-L '-2'

    Step 'cofactor-matrix-exact'
    Select-Option operation 'Cofactor matrix'
    Calculate
    Expect-Output 1 '0,2,-3;0,-1,1;-1,-3,5'
    $first, $last = Step-Explanations
    $second = Step-At 2
    if ($second -notlike 'Minor M`[1,1`] = 0; cofactor C`[1,1`] = (−1)^(1+1) · M`[1,1`] = 0*') { throw "Unexpected step 2: $second" }
    Shot '04-cofactor-matrix-exact'

    Step 'adjugate-exact'
    Select-Option operation 'Adjugate'
    Calculate
    Expect-Output 1 '0,0,-1;2,-1,-3;-3,1,5'
    $first, $last = Step-Explanations
    if ($last -ne 'adj(A) = Cᵀ') { throw "The last adjugate step reads '$last'." }
    Shot '05-adjugate-exact'

    Step 'cofactor-expansion-exact'
    Select-Option operation 'Cofactor expansion'
    Select-Option expansion-direction 'Column'
    Invoke-Ui @('set-value', 'expansion-index', '0') | Out-Null
    Expect-Value operation-hint 'The row or column number must be a whole number from 1 to 3.'
    Expect-Enabled calculate $false
    Invoke-Ui @('set-value', 'expansion-index', '2') | Out-Null
    Calculate
    Expect-Scalar 1 '-1'
    Expect-Text 'Determinant det(A)'
    $first, $last = Step-Explanations
    Shot '06-cofactor-expansion-exact'
    Invoke-Ui @('focus', 'result-copy-1') | Out-Null   # select the det(A) output
    Start-Sleep -Milliseconds 300
    Alt-L 'det'

    Step 'cofactor-expansion-float'
    Set-Mode float
    Calculate
    Expect-Near 1 '-1'
    $null = Step-Explanations
    Shot '07-cofactor-expansion-float'

    # ---- Equations: Cramer's rule ----
    Step 'cramer-exact'
    Send ctrl+3 calculate
    Expect-Exact Heading 'Linear equations'
    Set-Mode exact
    Select-Option operation "Cramer's rule"
    Set-Matrix A $e2
    Set-Matrix B (Matrix '1,2;3,4;5,6')
    Expect-Value operation-hint 'b must be a single column.'
    Expect-Enabled calculate $false
    Shot '08-cramer-two-columns'
    Set-Matrix B (Matrix '1;2;3')
    Expect-Value operation-hint 'Only for a square A with det(A) ≠ 0'
    Calculate
    Expect-Scalar 1 '-1'
    Expect-Output 3 '3;9;-14'
    $first, $last = Step-Explanations
    $second = Step-At 2
    if ($second -ne 'A₁: column 1 replaced by b, det(A₁) = -3') { throw "Unexpected Cramer step 2: $second" }
    Shot '09-cramer-exact'

    Step 'cramer-float'
    Set-Mode float
    Calculate
    Expect-Near 3 '3;9;-14'
    Shot '10-cramer-float'

    # ---- Vectors and vector spaces ----
    Step 'vector-page'
    Send ctrl+2 calculate
    Expect-Exact Heading 'Vectors and vector spaces'
    Set-Mode exact
    Select-Option operation 'Four fundamental subspaces'
    Set-Matrix A (Matrix '1,2,0,1;2,4,1,4;3,6,1,5')

    Step 'subspaces-exact'
    Invoke-Ui @('wait-for', 'integer-basis', '--timeout', '3000') | Out-Null
    Invoke-Ui @('invoke', 'integer-basis', '--action', 'toggle') | Out-Null
    Calculate
    Expect-Scalar 1 '2'
    Expect-Scalar 2 '2'
    Expect-Text 'Column space C(A), one vector per column'
    Expect-Text 'Row space R(A), one vector per row'
    $null = Step-Explanations
    $read = Step-At 4
    Note "step 4 '$read'"
    Shot '11-subspaces-exact'

    Step 'subspaces-float'
    Set-Mode float
    & winapp ui wait-for integer-basis --gone --timeout 3000 -w $Hwnd | Out-Null
    if ($LASTEXITCODE -ne 0) { throw 'The integer-basis check box is shown in floating point.' }
    Set-Matrix A $e2
    Calculate
    Expect-Scalar 1 '3'
    Expect-Text 'N(A) = {0} (the basis is empty)'
    Expect-Text 'N(Aᵀ) = {0} (the basis is empty)'
    Shot '12-subspaces-float-empty'

    Step 'null-space-exact'
    Set-Mode exact
    Select-Option operation 'Null space'
    Set-Matrix A (Matrix '2,1')
    Calculate
    Expect-Output 1 '-1;2'
    $first, $last = Step-Explanations
    Shot '13-null-space-exact'

    Step 'independence-exact'
    Select-Option operation 'Linear independence'
    Set-Matrix A (Matrix '1,2;2,4')
    Calculate
    Invoke-Ui @('wait-for', 'result-status', '--value', 'Linearly dependent', '--timeout', '5000') | Out-Null
    Expect-Scalar 1 '1'
    $null = Step-Explanations
    Shot '14-independence-exact'

    Step 'span-exact'
    Select-Option operation 'Is v in the span?'
    Set-Matrix A (Matrix '1,0;0,1;0,0')
    Set-Matrix B (Matrix '1;2;0')
    Calculate
    Invoke-Ui @('wait-for', 'result-status', '--value', 'v is in the span', '--timeout', '5000') | Out-Null
    Expect-Output 1 '1;2'
    $null = Step-Explanations
    Shot '15-span-exact'

    Step 'basis-exact'
    Select-Option operation "Basis of the vectors' span"
    Set-Matrix A (Matrix '1,2,0,1;2,4,1,4;3,6,1,5')
    Calculate
    Expect-Output 1 '1,0;2,1;3,1'
    $null = Step-Explanations
    Shot '16-basis-exact'

    Step 'extend-basis-exact'
    Select-Option operation 'Extend to a basis of ℝⁿ'
    Set-Matrix A (Matrix '1;1;0')
    Calculate
    Expect-Output 1 '1,1,0;1,0,0;0,0,1'
    $first, $last = Step-Explanations
    Shot '17-extend-basis-exact'

    Step 'coordinates-exact'
    Select-Option operation 'Coordinates [v]_B'
    Set-Matrix A (Matrix '1,1;0,1')
    Set-Matrix B (Matrix '3;1')
    Calculate
    Expect-Output 1 '2;1'
    $null = Step-Explanations
    Shot '18-coordinates-exact'

    Step 'change-of-basis-exact'
    Select-Option operation 'Change of basis P(B→C)'
    Set-Matrix A (Matrix '1,0;0,1')
    Set-Matrix B (Matrix '1,1;0,1')
    Calculate
    Expect-Output 1 '1,-1;0,1'
    $null = Step-Explanations
    Shot '19-change-of-basis-exact'
    Alt-L 'P'

    # ---- Workspaces: a version-3 file keeps its parameters; earlier files still open ----
    Step 'workspace-v3'
    Send ctrl+1 calculate
    Set-Mode exact
    Select-Option operation 'Minor and cofactor'
    Set-Matrix A $e2
    Invoke-Ui @('set-value', 'minor-row', '3') | Out-Null
    Invoke-Ui @('set-value', 'minor-column', '2') | Out-Null
    $saved = Join-Path $EvidenceDirectory 'minor-v3.matrixstudio'
    Remove-Item -LiteralPath $saved -ErrorAction SilentlyContinue
    Use-FileDialog ctrl+s $saved
    $json = Get-Content -LiteralPath $saved -Raw | ConvertFrom-Json
    if ($json.Version -ne 3 -or $json.Options.MinorRow -ne '3' -or $json.Options.MinorColumn -ne '2') { throw "Saved: $(Get-Content -LiteralPath $saved -Raw)" }
    Select-Option operation 'Determinant'
    Use-FileDialog ctrl+o $saved
    Expect-Value operation 'Minor and cofactor'
    Expect-Exact minor-row '3'
    Expect-Exact minor-column '2'
    Note "saved and reloaded version $($json.Version), i = 3, j = 2"

    Step 'workspace-old-files'
    foreach ($old in $OldWorkspaces) {
        Use-FileDialog ctrl+o $old
        $json = Get-Content -LiteralPath $old -Raw | ConvertFrom-Json
        & winapp ui wait-for Status --value 'could not' --contains --timeout 1000 -w $Hwnd | Out-Null
        if ($LASTEXITCODE -eq 0) { throw "Opening $old reported an error." }
        Expect-Exact A-1-1 "$($json.A[0][0])"
        Note "opened $([IO.Path]::GetFileName($old)) (version $($json.Version), $($json.Operation)), A[1,1] = $($json.A[0][0])"
    }

    # ---- The three languages: new names and parameter fields ----
    foreach ($language in @(@('繁體中文', 'zh', '矩陣', '子行列式與餘因子', '四個基本子空間', '餘因子展開'),
                            @('日本語', 'ja', '行列', '小行列式と余因子', '四つの基本部分空間', '余因子展開'),
                            @('English', 'en', 'Matrices', 'Minor and cofactor', 'Four fundamental subspaces', 'Cofactor expansion'))) {
        Step "language-$($language[1])"
        Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
        Select-Option language $language[0]
        Start-Sleep -Milliseconds 500
        Send ctrl+1
        Select-Option operation $language[3]
        Shot "20-$($language[1])-minor"
        Select-Option operation $language[5]
        Shot "21-$($language[1])-expansion"
        Send ctrl+2 calculate
        Select-Option operation $language[4]
        Shot "22-$($language[1])-subspaces"
        Set-Steps $true   # the old workspaces opened above turn the steps off
        Calculate
        Invoke-Ui @('invoke', 'calculation-steps', '--action', 'expand') | Out-Null
        Send end step-number
        Shot "23-$($language[1])-subspaces-result"
        Note "$($language[1]): last step '$(Get-Text step-explanation)'"
    }
    Write-Results 'PASS'
}
finally { if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard } }
