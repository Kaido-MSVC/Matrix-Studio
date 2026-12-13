[CmdletBinding()]
param(
    [Parameter(Mandatory)][long]$Hwnd,
    [Parameter(Mandatory)][string]$EvidenceDirectory,
    # Workspace files written by earlier versions (v0.2.0 to v0.5.0): each must open.
    [string[]]$OldWorkspaces = @(),
    # Only open this workspace and record what the app says: run against v0.5.0 with a version-4 file.
    [string]$OpenOnly = '',
    # With OpenOnly: the message the app must show (v0.5.0 refuses version 4 with "Unsupported workspace data.").
    [string]$ExpectMessage = '',
    # Also switch the Windows contrast theme on for one result screenshot, then off again (system-wide while it lasts).
    [switch]$HighContrast
)
# v0.6.0 stage 5 check of char-poly and exact eigen in the GUI: the eight cases of the report's example table in exact
# mode (status, p(λ) as a polynomial, λ copied as written), steps, Alt+L, radicals under "Repeating decimals", Use as
# A/B, the 32 × 32 limit, version-4 workspaces, the three languages and a contrast theme.
# Uses send-input (real key events), so the app window must be able to take the foreground. The clipboard is restored.
$ErrorActionPreference = 'Stop'
$null = New-Item -ItemType Directory -Force $EvidenceDirectory
$EvidenceDirectory = [IO.Path]::GetFullPath($EvidenceDirectory)
$script:Steps = [ordered]@{}
$script:Log = [Collections.Generic.List[string]]::new()
$script:ResultsFile = if ($OpenOnly) { 'results-open-only.txt' } else { 'results.txt' }
function Step([string]$Name) { $script:Step = $Name; $script:Steps[$Name] = [Collections.Generic.List[string]]::new() }
function Note-Retry([string]$What) { if ($script:Step) { $script:Steps[$script:Step].Add($What) } }
function Note([string]$Line) { $script:Log.Add("  [$script:Step] $Line") }
function Write-Results([string]$Outcome) {
    $lines = @("Invoke-V060Smoke $((Get-Date).ToString('s')) $Outcome", '')
    $total = 0
    foreach ($name in $script:Steps.Keys) {
        $retries = $script:Steps[$name]
        $total += $retries.Count
        $detail = if ($retries.Count) { '  ' + ($retries -join '; ') } else { '' }
        $lines += '{0,-30} retries {1}{2}' -f $name, $retries.Count, $detail
    }
    $lines += '', "total retries: $total", '', 'Observed:'
    $lines += $script:Log
    Set-Content -LiteralPath (Join-Path $EvidenceDirectory $script:ResultsFile) -Value $lines -Encoding utf8
}

# The Windows contrast theme, through SystemParametersInfo (SPI_GETHIGHCONTRAST / SPI_SETHIGHCONTRAST).
Add-Type -Namespace Smoke -Name Contrast -MemberDefinition @'
[StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
public struct HIGHCONTRAST { public int cbSize; public int dwFlags; public IntPtr lpszDefaultScheme; }
[DllImport("user32.dll", SetLastError = true)]
public static extern bool SystemParametersInfo(int action, int size, ref HIGHCONTRAST value, int update);
public static bool IsOn() {
    var value = new HIGHCONTRAST { cbSize = Marshal.SizeOf<HIGHCONTRAST>() };
    SystemParametersInfo(0x0042, value.cbSize, ref value, 0);
    return (value.dwFlags & 1) != 0;
}
public static void Set(bool on) {
    var value = new HIGHCONTRAST { cbSize = Marshal.SizeOf<HIGHCONTRAST>(), dwFlags = on ? 1 : 0 };
    if (!SystemParametersInfo(0x0043, value.cbSize, ref value, 3)) throw new System.ComponentModel.Win32Exception();
}
'@
$contrastWasOn = [Smoke.Contrast]::IsOn()

$savedClipboard = Get-Clipboard -Raw
trap {
    Write-Results "FAIL in step '$script:Step': $_"
    if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard }
    if ([Smoke.Contrast]::IsOn() -ne $contrastWasOn) { [Smoke.Contrast]::Set($contrastWasOn) }
    break
}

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
# Fallback for Select-Option: UI Automation can lose the list items of an open drop-down ("element is no longer
# accessible", and the open one is listed twice). Close it; a closed, focused drop-down changes its selection with the
# arrow keys: from the first item down until it shows the value. Then confirm what was really chosen: the drop-down is
# closed and still shows the value a moment later; otherwise fail with what it shows.
function Select-OptionByKeys([string]$Selector, [string]$Value) {
    & winapp ui send-keys esc --via send-input -w $Hwnd 2>&1 | Out-Null
    Start-Sleep -Milliseconds 400
    Invoke-Ui @('focus', $Selector) | Out-Null
    Start-Sleep -Milliseconds 250
    Invoke-Ui @('send-keys', 'home', '--via', 'send-input') | Out-Null
    Start-Sleep -Milliseconds 400
    $shown = ''
    for ($k = 0; $k -lt 12; $k++) {
        $shown = Get-Text $Selector
        if ($shown -eq $Value) { break }
        Invoke-Ui @('send-keys', 'down', '--via', 'send-input') | Out-Null
        Start-Sleep -Milliseconds 400
    }
    if ($shown -ne $Value) { throw "$Selector could not be set to '$Value' with the keyboard: it shows '$shown'." }
    Start-Sleep -Milliseconds 500
    $state = (Invoke-Ui @('get-property', $Selector, '-p', 'ExpandCollapseState')) -join ' '
    $confirmed = Get-Text $Selector
    if ($state -match 'ExpandCollapseState:\s*Expanded') { throw "$Selector is still open after choosing '$Value'." }
    if ($confirmed -ne $Value) { throw "$Selector shows '$confirmed' instead of '$Value' after choosing it with the keyboard." }
    Note "$Selector set to '$confirmed' with the keyboard (confirmed closed)"
}
function Select-Option([string]$Selector, [string]$Value) {
    # Already chosen: selecting the selected item again can leave UI Automation with a stale list item.
    try { if ((Get-Text $Selector) -eq $Value) { return } } catch { }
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
            & winapp ui invoke $Selector --action collapse -w $Hwnd 2>&1 | Out-Null
            Start-Sleep -Milliseconds 500
            if ($attempt -ge 2) {
                Note-Retry "keys $Value"
                Select-OptionByKeys $Selector $Value
                return
            }
            Note-Retry "select $Value"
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
    Invoke-Ui @('invoke', "$Mark-dimensions", '--action', 'invoke') | Out-Null
    Invoke-Ui @('set-value', "$Mark-rows", "$($Rows.Count)") | Out-Null
    Invoke-Ui @('set-value', "$Mark-columns", "$($Rows[0].Count)") | Out-Null
    Invoke-Ui @('invoke', "$Mark-resize", '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 300
    for ($r = 0; $r -lt $Rows.Count; $r++) {
        for ($c = 0; $c -lt $Rows[$r].Count; $c++) { Invoke-Ui @('set-value', "$Mark-$($r + 1)-$($c + 1)", $Rows[$r][$c]) | Out-Null }
    }
}
function Resize-Matrix([string]$Mark, [int]$Rows, [int]$Columns) {
    Invoke-Ui @('invoke', "$Mark-dimensions", '--action', 'invoke') | Out-Null
    Invoke-Ui @('set-value', "$Mark-rows", "$Rows") | Out-Null
    Invoke-Ui @('set-value', "$Mark-columns", "$Columns") | Out-Null
    Invoke-Ui @('invoke', "$Mark-resize", '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 500
}
function Matrix([string]$Text) { , @($Text -split ';' | ForEach-Object { , @($_ -split ',') }) }
function Set-Mode([string]$Mode) { Select-Option arithmetic $(if ($Mode -eq 'exact') { 'Exact fractions' } else { 'Floating point' }) }
function Set-Steps([bool]$On) {
    $state = (Invoke-Ui @('get-property', 'show-steps', '-p', 'ToggleState')) -join ' '
    if (($state -match 'ToggleState:\s*On') -ne $On) { Invoke-Ui @('invoke', 'show-steps', '--action', 'toggle') | Out-Null }
}
function Calculate {
    # The previous result stays on screen until the new one replaces it (same ids), so wait a fixed time: every input
    # here calculates in milliseconds.
    Expect-Enabled calculate $true
    Invoke-Ui @('invoke', 'calculate', '--action', 'invoke') | Out-Null
    Start-Sleep -Milliseconds 1200
    Expect-Enabled calculate $true
    Invoke-Ui @('wait-for', 'result-tools-1', '--timeout', '15000') | Out-Null
    Start-Sleep -Milliseconds 300
}
function Copied-Output([int]$Number) {
    Set-Clipboard -Value 'none'
    $selector = ((Invoke-Ui @('search', "result-copy-$Number", '--json')) -join "`n" | ConvertFrom-Json).matches[0].selector
    Invoke-Ui @('invoke', $selector, '--action', 'invoke') | Out-Null
    $deadline = (Get-Date).AddSeconds(5)
    while (($text = "$(Get-Clipboard -Raw)".Trim()) -eq 'none') {
        if ((Get-Date) -gt $deadline) { throw "Copy of output $Number put nothing on the clipboard." }
        Start-Sleep -Milliseconds 200
    }
    $script:LastCopied = $text
    # Copy writes tab-separated values: a cell that is not a plain number is quoted with a leading ' (the CSV and TSV
    # rule since v0.4.0, against spreadsheet formulas). Compare the cells inside.
    ($text -split '\r?\n' | ForEach-Object { (($_.Trim() -split '\t') | ForEach-Object { $_ -replace '^"''(.*)"$', '$1' }) -join ',' }) -join ';'
}
function Expect-Output([int]$Number, [string]$Expected) {
    $actual = Copied-Output $Number
    if ($actual -ne $Expected) { throw "Output $Number expected [$Expected] but copied [$actual]" }
    Note "output $Number = [$actual]$(if ($script:LastCopied -match "'") { ' (copied as ' + ($script:LastCopied -replace '\r?\n', ' | ') + ')' })"
}
function Step-Explanations {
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
function Select-Output([int]$Number) {
    Invoke-Ui @('focus', "result-copy-$Number") | Out-Null
    Start-Sleep -Milliseconds 300
}

try {
    if ($OpenOnly) {
        # An older version opening a newer workspace: what it says, and that A is left as it was.
        Step 'open-only'
        $before = Get-Text A-1-1
        Use-FileDialog ctrl+o $OpenOnly
        Start-Sleep -Milliseconds 800
        if ($ExpectMessage) {
            Expect-Text $ExpectMessage
            Note "after opening $([IO.Path]::GetFileName($OpenOnly)) the app shows '$ExpectMessage'"
        }
        $after = Get-Text A-1-1
        Note "A[1,1] before '$before', after '$after'"
        if ($after -ne $before) { throw "Opening changed A[1,1] from '$before' to '$after'." }
        Shot 'open-only'
        Write-Results 'PASS'
        return
    }

    Step 'language-english'
    Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
    Select-Option language English
    Select-Option exact-display 'Fractions'
    Expect-Exact Heading 'Settings'

    Step 'decomposition-menu'
    Send ctrl+4
    Expect-Exact Heading 'Decompositions'
    Set-Mode exact
    Set-Steps $true
    Invoke-Ui @('invoke', 'operation', '--action', 'expand') | Out-Null
    Start-Sleep -Milliseconds 500
    Shot '01-decomposition-menu'
    Send esc

    # ---- The eight cases of the example table: status, p(λ), λ as copied ----
    $cases = @(
        @('r22', '2,1;1,2', 'Diagonalizable: A = PDP⁻¹', 'λ² − 4λ + 3', '3;1'),
        @('upper', '1,2,3;0,4,5;0,0,6', 'Diagonalizable: A = PDP⁻¹', 'λ³ − 11λ² + 34λ − 24', '6;4;1'),
        @('rank1', '3,1,1;1,3,1;1,1,3', 'Diagonalizable: A = PDP⁻¹', 'λ³ − 9λ² + 24λ − 20', '5;2'),
        @('jordan', '2,1;0,2', 'Not diagonalizable: a geometric multiplicity is less than the algebraic one', 'λ² − 4λ + 4', '2'),
        @('fib', '1,1;1,0', 'Diagonalizable: A = PDP⁻¹', 'λ² − λ − 1', '(1+√5)/2;(1-√5)/2'),
        @('rot', '0,-1;1,0', 'Diagonalizable over ℂ (not over ℝ: some eigenvalues are not real)', 'λ² + 1', 'i;-i'),
        @('sym3', '2,1,0;1,2,1;0,1,2', 'Diagonalizable: A = PDP⁻¹', 'λ³ − 6λ² + 10λ − 4', '2+√2;2;2-√2'),
        @('cubic', '0,0,1;1,0,1;0,1,0', 'Diagonalizable over ℂ (not over ℝ: some eigenvalues are not real)', 'λ³ − λ − 1', ''))
    Select-Option operation 'Eigenvalues and eigenvectors'
    Expect-Value operation-hint 'p(λ) = det(λI − A); when A is diagonalizable, A = PDP⁻¹.'
    Invoke-Ui @('wait-for', 'integer-basis', '--timeout', '3000') | Out-Null
    $n = 2
    foreach ($case in $cases) {
        Step "eigen-$($case[0])"
        Set-Matrix A (Matrix $case[1])
        Calculate
        Invoke-Ui @('wait-for', 'result-status', '--value', $case[2], '--timeout', '5000') | Out-Null
        Expect-Exact result-values $case[3]
        Expect-Text 'Characteristic polynomial p(λ) = det(λI − A)'
        if ($case[4]) { Expect-Output 2 $case[4] }
        else {
            Expect-Text 'Approximate eigenvalues λ≈   3 × 1'
            Expect-Text 'Unsplit factor q1(λ)'
            Expect-Text 'Some eigenvalues are roots of a factor of degree 3 or more; they are shown as decimal approximations, without eigenvectors.'
        }
        Note "$($case[0]): status '$($case[2])', p(λ) = $($case[3])"
        Shot ('{0:D2}-eigen-{1}' -f $n, $case[0])
        $n++
    }

    Step 'eigen-steps'
    Set-Matrix A (Matrix '2,1,0;1,2,1;0,1,2')
    Calculate
    $first, $last = Step-Explanations
    if ($first -ne 'λI − A: the characteristic polynomial is p(λ) = det(λI − A)') { throw "First step: $first" }
    if ($last -ne 'PD = AP (the matrix of the step before), so A = PDP⁻¹') { throw "Last step: $last" }
    # Step 2, the first term of det(λI − A), names its submatrix; step 5 (p(λ)) is text only, without a snapshot.
    Send home step-number
    Send right step-number
    Expect-Exact step-snapshot-name 'M[1,1] ='
    Note "step 2: '$(Get-Text step-explanation)' with 'M[1,1] ='"
    Send right step-number; Send right step-number; Send right step-number
    $fifth = Get-Text step-explanation
    if (-not $fifth.StartsWith('Sum of the terms: p(λ)')) { throw "Step 5: $fifth" }
    & winapp ui wait-for step-values --timeout 1500 -w $Hwnd 2>&1 | Out-Null
    if ($LASTEXITCODE -eq 0) { throw 'Step 5 should have no snapshot' }
    Note "step 5: '$fifth' without a snapshot"
    Shot '10b-eigen-step-5'
    Expect-Text 'Eigenspace E1, λ = 2+√2   3 × 1'
    Shot '10-eigen-steps'

    Step 'eigen-alt-l'
    Select-Output 2
    Alt-L '\\lambda = \\begin\{bmatrix\}\s*2 \+ \\sqrt\{2\}'
    Select-Output 1
    Alt-L 'p\(\\lambda\) = \\lambda\^\{3\} - 6\\lambda\^\{2\} \+ 10\\lambda - 4'

    Step 'use-as-a-or-b'
    # fib: E1 (output 5) has radicals: Use as A/B are there but off, with the reason under the output.
    Set-Matrix A (Matrix '1,1;1,0')
    Calculate
    Expect-Exact result-reuse-note-5 'It has square roots or complex numbers, so it cannot be used as A or B (they take rational numbers only).'
    Invoke-Ui @('invoke', 'result-tools-5', '--action', 'expand') | Out-Null   # the overflow menu holds Use as A/B
    Start-Sleep -Milliseconds 500
    Expect-Enabled result-use-a-5 $false
    Expect-Enabled result-use-b-5 $false
    Shot '11-use-disabled'
    Send esc
    # r22: E1 is rational and can be used.
    Set-Matrix A (Matrix '2,1;1,2')
    Calculate
    Invoke-Ui @('invoke', 'result-tools-5', '--action', 'expand') | Out-Null
    Start-Sleep -Milliseconds 500
    Expect-Enabled result-use-a-5 $true
    Send esc
    Expect-Output 5 '1;1'
    Note 'fib E1: Use as A off with the reason; r22 E1: Use as A on'

    Step 'repeating-decimals'
    Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
    Select-Option exact-display 'Repeating decimals'
    Send ctrl+4
    Set-Matrix A (Matrix '1,1;1,0')
    Calculate
    Expect-Text '(1+√5)/2'
    Expect-Output 2 '(1+√5)/2;(1-√5)/2'
    Select-Option operation 'Characteristic polynomial'
    Set-Matrix A (Matrix '1/2,0;0,1/3')
    Calculate
    Expect-Exact result-values 'λ² − 0.8(3)λ + 0.1(6)'
    Expect-Output 1 '1,-5/6,1/6'
    Shot '12-repeating'
    Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
    Select-Option exact-display 'Fractions'
    Send ctrl+4
    Note 'radicals shown as written under repeating decimals; p(λ) coefficients 0.8(3), 0.1(6); copy keeps fractions'

    Step 'char-poly'
    Set-Matrix A (Matrix '2,1,0;1,2,1;0,1,2')
    Expect-Value operation-hint 'p(λ) = det(λI − A)'
    Calculate
    Expect-Exact result-values 'λ³ − 6λ² + 10λ − 4'
    $first, $last = Step-Explanations
    if ($last -ne 'Check: det(A) = 4 = (−1)³c₃') { throw "Last char-poly step: $last" }
    Alt-L 'p\(\\lambda\) = \\lambda\^\{3\}'
    Shot '13-char-poly-exact'
    Set-Mode float
    Calculate
    Expect-Exact result-values 'λ³ − 6λ² + 10λ − 4'
    $null = Step-Explanations
    Shot '14-char-poly-float'
    Set-Mode exact

    Step 'size-limit'
    Select-Option operation 'Eigenvalues and eigenvectors'
    Resize-Matrix A 33 33
    Expect-Value operation-hint 'Exact eigenvalues support at most 32 × 32 matrices.'
    Expect-Enabled calculate $false
    Shot '15-eigen-33'
    Set-Mode float
    Expect-Enabled calculate $true
    Set-Mode exact
    Resize-Matrix A 2 2

    Step 'workspace-v4'
    Set-Matrix A (Matrix '1,1;1,0')
    $state = (Invoke-Ui @('get-property', 'integer-basis', '-p', 'ToggleState')) -join ' '
    if ($state -notmatch 'ToggleState:\s*On') { Invoke-Ui @('invoke', 'integer-basis', '--action', 'toggle') | Out-Null }
    $saved = Join-Path $EvidenceDirectory 'eigen-v4.matrixstudio'
    Remove-Item -LiteralPath $saved -ErrorAction SilentlyContinue
    Use-FileDialog ctrl+s $saved
    $json = Get-Content -LiteralPath $saved -Raw | ConvertFrom-Json
    if ($json.Version -ne 4 -or $json.Operation -ne 'eigen' -or $json.Mode -ne 'exact' -or -not $json.Options.IntegerBasis) { throw "Saved: $(Get-Content -LiteralPath $saved -Raw)" }
    Select-Option operation 'LU decomposition'
    Use-FileDialog ctrl+o $saved
    Expect-Value operation 'Eigenvalues and eigenvectors'
    Calculate
    Expect-Output 5 '1+√5;2'
    Note "saved and reloaded version $($json.Version) (eigen, exact, integer basis); E1 = (1+√5, 2)"
    Shot '16-workspace-v4'

    Step 'workspace-old-files'
    foreach ($old in $OldWorkspaces) {
        Use-FileDialog ctrl+o $old
        $json = Get-Content -LiteralPath $old -Raw | ConvertFrom-Json
        & winapp ui wait-for Status --value 'could not' --contains --timeout 1000 -w $Hwnd | Out-Null
        if ($LASTEXITCODE -eq 0) { throw "Opening $old reported an error." }
        Expect-Exact A-1-1 "$($json.A[0][0])"
        Note "opened $([IO.Path]::GetFileName($old)) (version $($json.Version), $($json.Operation)), A[1,1] = $($json.A[0][0])"
    }

    Step 'history'
    Invoke-Ui @('invoke', 'page-history', '--action', 'select') | Out-Null
    Expect-Exact Heading 'History'
    Shot '17-history'

    # ---- The three languages ----
    foreach ($language in @(@('繁體中文', 'zh', '特徵值與特徵向量', '可對角化：A = PDP⁻¹', '特徵多項式'),
                            @('日本語', 'ja', '固有値と固有ベクトル', '対角化可能：A = PDP⁻¹', '固有多項式'),
                            @('English', 'en', 'Eigenvalues and eigenvectors', 'Diagonalizable: A = PDP⁻¹', 'Characteristic polynomial'))) {
        Step "language-$($language[1])"
        Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
        Select-Option language $language[0]
        Start-Sleep -Milliseconds 500
        Send ctrl+4   # still exact mode with steps (the names of the modes are translated)
        Select-Option operation $language[2]
        Set-Matrix A (Matrix '2,1,0;1,2,1;0,1,2')
        Calculate
        Invoke-Ui @('wait-for', 'result-status', '--value', $language[3], '--timeout', '5000') | Out-Null
        Shot "18-$($language[1])-eigen"
        Invoke-Ui @('invoke', 'calculation-steps', '--action', 'expand') | Out-Null
        Invoke-Ui @('focus', 'step-number') | Out-Null
        Send home
        for ($i = 1; $i -lt 9; $i++) { Send right }
        $ninth = Get-Text step-explanation
        Shot "19-$($language[1])-eigen-step"
        Select-Option operation $language[4]
        Calculate
        Shot "20-$($language[1])-char-poly"
        Note "$($language[1]): status '$($language[3])', step 9 '$ninth'"
    }

    if ($HighContrast) {
        Step 'high-contrast'
        Send ctrl+4
        Select-Option operation 'Eigenvalues and eigenvectors'
        Set-Matrix A (Matrix '1,1;1,0')
        Calculate
        [Smoke.Contrast]::Set($true)
        Start-Sleep -Seconds 4
        Restore-Foreground
        Shot '21-high-contrast-eigen'
        Invoke-Ui @('invoke', 'calculation-steps', '--action', 'expand') | Out-Null
        Start-Sleep -Milliseconds 500
        Shot '22-high-contrast-steps'
        [Smoke.Contrast]::Set($contrastWasOn)
        Start-Sleep -Seconds 3
        Note "contrast theme on for two screenshots, then restored to $(if ($contrastWasOn) { 'on' } else { 'off' })"
    }
    Write-Results 'PASS'
}
finally {
    if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard }
    if ([Smoke.Contrast]::IsOn() -ne $contrastWasOn) { [Smoke.Contrast]::Set($contrastWasOn) }
}
