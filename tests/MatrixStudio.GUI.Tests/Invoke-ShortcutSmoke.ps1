[CmdletBinding()]
param([Parameter(Mandatory)][long]$Hwnd, [Parameter(Mandatory)][string]$EvidenceDirectory)
# Keyboard shortcut check for v0.3.0 stage 5 (Alt+L added in v0.4.0). Uses send-input (real key events), so the app window must be able
# to take the foreground. The clipboard text is saved and restored around the paste checks.
$ErrorActionPreference = 'Stop'
$null = New-Item -ItemType Directory -Force $EvidenceDirectory
# results.txt lists each step and the retries it needed; retries never change the outcome (only a failure does).
$script:Steps = [ordered]@{}
function Step([string]$Name) { $script:Step = $Name; $script:Steps[$Name] = [Collections.Generic.List[string]]::new() }
function Note-Retry([string]$What) { if ($script:Step) { $script:Steps[$script:Step].Add($What) } }
function Write-Results([string]$Outcome) {
    $lines = @("Invoke-ShortcutSmoke $((Get-Date).ToString('s')) $Outcome", '')
    $total = 0
    foreach ($name in $script:Steps.Keys) {
        $retries = $script:Steps[$name]
        $total += $retries.Count
        $detail = if ($retries.Count) { '  ' + ($retries -join '; ') } else { '' }
        $lines += '{0,-28} retries {1}{2}' -f $name, $retries.Count, $detail
    }
    $lines += '', "total retries: $total"
    Set-Content -LiteralPath (Join-Path $EvidenceDirectory 'results.txt') -Value $lines -Encoding utf8
}
trap { Write-Results "FAIL in step '$script:Step': $_"; break }
function Invoke-Ui([string[]]$Command) {
    $result = & winapp ui @Command -w $Hwnd
    if ($LASTEXITCODE -ne 0) {
        Note-Retry "$($Command[0]) $($Command[1])"
        # Two transient causes are retried once, after waiting for the condition the command needs:
        # - an element is rebuilt between lookup and action (page switch, matrix re-render): wait for it again;
        # - another window took the foreground, so winapp refuses real input: bring the app window back first.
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
        # Focus first and let GotFocus run (it moves the editor's current cell), then send the keys.
        Invoke-Ui @('focus', $Target) | Out-Null
        Start-Sleep -Milliseconds 250
    }
    Invoke-Ui @('send-keys', $Keys, '--via', 'send-input') | Out-Null
    Start-Sleep -Milliseconds 400
}
function Select-Option([string]$Selector, [string]$Value) {
    # The drop-down can still be opening (its items not ready) when the item is selected: close it and try again.
    for ($attempt = 1; ; $attempt++) {
        try {
            Invoke-Ui @('invoke', $Selector, '--action', 'expand') | Out-Null
            Invoke-Ui @('wait-for', $Value, '--type', 'ListItem', '--timeout', '5000') | Out-Null
            Start-Sleep -Milliseconds 200
            Invoke-Ui @('invoke', $Value, '--type', 'ListItem', '--action', 'select') | Out-Null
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
function Expect-Value([string]$Selector, [string]$Part) {
    Invoke-Ui @('wait-for', $Selector, '--value', $Part, '--contains', '--timeout', '5000') | Out-Null
}
function Expect-Exact([string]$Selector, [string]$Value) {
    $actual = (Invoke-Ui @('get-value', $Selector) | Select-Object -Last 1).Trim()
    if ($actual -ne $Value) { throw "$Selector expected '$Value' but found '$actual'" }
}
function Expect-Focus([string]$Part) {
    $focused = (Invoke-Ui @('get-focused')) -join ' '
    if ($focused -notlike "*$Part*") { throw "Expected focus on '$Part' but found: $focused" }
}
function Expect-ToolTip([string]$Selector, [string]$Text) {
    # A ToolTip opens only for a pointer that enters the element while the window is in the foreground;
    # if it does not appear, bring the window forward, move the pointer away and back, and look once more.
    for ($attempt = 1; ; $attempt++) {
        Invoke-Ui @('hover', 'Heading') | Out-Null
        Invoke-Ui @('hover', $Selector) | Out-Null
        & winapp ui wait-for $Text --type ToolTip --timeout 5000 -w $Hwnd | Out-Null
        if ($LASTEXITCODE -eq 0) { return }
        if ($attempt -ge 2) { throw "ToolTip '$Text' did not appear over $Selector." }
        Note-Retry "tooltip $Selector"
        Restore-Foreground
    }
}
function Expect-NoMessage {
    # The status InfoBar is closed on page change and only opens for a message (an error included).
    Invoke-Ui @('wait-for', 'Status', '--gone', '--timeout', '1000') | Out-Null
}
function Get-Dialog {
    # The file dialog's title follows the Windows language, so find it as the app's window of kind "dialog".
    $line = & winapp ui list-windows -a MatrixStudio 2>&1 | ForEach-Object { "$_" -replace "`e\[[0-9;]*m", '' } |
        Where-Object { $_ -match '\(dialog,' } | Select-Object -First 1
    if ($line -match 'HWND (\d+)') { [long]$Matches[1] }
}
function Close-FileDialog([string]$Evidence) {
    $deadline = (Get-Date).AddSeconds(8)
    while (-not ($dialog = Get-Dialog)) {
        if ((Get-Date) -gt $deadline) { throw "No file dialog opened for $Evidence." }
        Start-Sleep -Milliseconds 200
    }
    Start-Sleep -Milliseconds 800
    & winapp ui screenshot -w $dialog -o (Join-Path $EvidenceDirectory "dialog-$Evidence.png") | Out-Null
    & winapp ui send-keys esc --via send-input -w $dialog | Out-Null
    $deadline = (Get-Date).AddSeconds(5)
    while (Get-Dialog) {
        if ((Get-Date) -gt $deadline) { throw "The file dialog for $Evidence did not close." }
        Start-Sleep -Milliseconds 200
    }
    Start-Sleep -Milliseconds 400
}

Step 'language'
Invoke-Ui @('invoke', 'page-settings', '--action', 'select') | Out-Null
Select-Option language English
Expect-Value Heading Settings

Step 'ctrl-e-without-result'
# Ctrl+E without a result (expects a freshly started app): a short note, no file dialog.
Send ctrl+1
Send ctrl+e
Invoke-Ui @('wait-for', 'There is no result output to export.', '--timeout', '5000') | Out-Null
if (Get-Dialog) { throw 'Ctrl+E without a result opened a file dialog.' }
# Alt+L (v0.4.0) likewise only says there is nothing to copy.
Send alt+l
Invoke-Ui @('wait-for', 'There is no result output to copy.', '--timeout', '5000') | Out-Null

Step 'ctrl-1-to-9-and-0'
# Ctrl+1 to Ctrl+9, then Ctrl+0, in navigation order (v0.4.0: the 3D page follows the 2D page, About is Ctrl+0).
$headings = 'Matrices', 'Vectors and vector spaces', 'Linear equations', 'Decompositions', '2D transform', '3D transform', 'Heatmap', 'History', 'Settings', 'About & licenses'
for ($i = 10; $i -ge 1; $i--) {
    Send "ctrl+$($i % 10)"
    Expect-Exact Heading $headings[$i - 1]
}

Step 'tooltips'
# ToolTips show the shortcut (the first one when a command has two).
Expect-ToolTip calculate 'Ctrl+Enter'
Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory 'tooltip-calculate.png')) | Out-Null
Expect-ToolTip arithmetic 'Ctrl+M'
Expect-ToolTip workspace-load 'Load workspace (Ctrl+O)'
Expect-ToolTip workspace-save 'Save workspace (Ctrl+S)'
Expect-ToolTip workspace-swap 'Swap A / B (Alt+X)'
Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory 'tooltip-swap.png')) | Out-Null
Expect-ToolTip page-heatmap 'Ctrl+7'
Expect-ToolTip page-about 'Ctrl+0'
Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory 'tooltip-page.png')) | Out-Null

Step 'ctrl-enter-f5'
# Calculate from a cell with Ctrl+Enter (focus stays in the cell) and with F5; A + B with A = [[5,0],[0,3]].
Invoke-Ui @('set-value', 'A-1-1', '5') | Out-Null
Invoke-Ui @('set-value', 'A-2-2', '3') | Out-Null
Send ctrl+enter A-1-1
Expect-Focus 'Matrix A row 1, column 1'
Expect-Value A-1-1 5
Invoke-Ui @('wait-for', 'result-values', '--timeout', '5000') | Out-Null
Expect-ToolTip result-export-1 'Export (Ctrl+E)'
Invoke-Ui @('set-value', 'A-1-1', '7') | Out-Null
Send f5 A-1-1
Invoke-Ui @('wait-for', '8', '--root', 'result-values', '--type', 'Text', '--timeout', '5000') | Out-Null

Step 'ctrl-m'
# Ctrl+M toggles floating point / exact fractions.
Send ctrl+m A-1-1
Expect-Value arithmetic 'Exact fractions'
Send ctrl+m A-1-1
Expect-Value arithmetic 'Floating point'

Step 'alt-a-alt-b'
# Alt+A / Alt+B send the result back to A / B (result is [[8,1],[1,4]]), also from inside a cell;
# the overflow menu shows the keys.
Invoke-Ui @('invoke', 'MoreButton', '--root', 'result-tools-1', '--action', 'invoke') | Out-Null
Invoke-Ui @('wait-for', 'result-use-a-1', '--timeout', '5000') | Out-Null
Start-Sleep -Milliseconds 500
Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory 'overflow-use-ab.png')) | Out-Null
Send esc
Send alt+b A-1-1
Expect-Exact B-1-1 '8'
Invoke-Ui @('set-value', 'A-1-1', '0') | Out-Null
Send alt+a B-1-1
Expect-Exact A-1-1 '8'
Invoke-Ui @('set-value', 'A-1-1', '0') | Out-Null
Send alt+a A-1-1
Expect-Exact A-1-1 '8'

Step 'alt-x'
# Alt+X swaps A and B, from a cell of either matrix.
Invoke-Ui @('set-value', 'A-1-1', '2') | Out-Null
Send alt+x A-1-1
Expect-Exact A-1-1 '8'
Expect-Exact B-1-1 '2'
Send alt+x B-1-1
Expect-Exact A-1-1 '2'
Expect-Exact B-1-1 '8'

Step 'ctrl-digit-from-cell'
# Ctrl+digit page switching also works from inside a cell.
Send ctrl+2 A-1-1
Expect-Exact Heading 'Vectors and vector spaces'
Send ctrl+1
Expect-Exact Heading 'Matrices'

Step 'alt-1-2-3'
# Alt+1 / Alt+2 focus A and B (also from a cell); Alt+3 only with a scalar field.
Invoke-Ui @('focus', 'operation') | Out-Null
Send alt+2
Expect-Focus 'Matrix B row'
Send alt+1
Expect-Focus 'Matrix A row'
Send alt+2
Expect-Focus 'Matrix B row'
Send alt+1
Send alt+3
Expect-Focus 'Matrix A row'
Select-Option operation 'Scalar multiply'
Send alt+3
Expect-Focus 'Scalar'

Step 'ctrl-s-o-e-dialogs'
# Ctrl+S / Ctrl+O / Ctrl+E open their file dialogs (closed again with Esc).
Send ctrl+s A-1-1
Close-FileDialog 'ctrl-s'
Send ctrl+o A-1-1
Close-FileDialog 'ctrl-o'
Send ctrl+e A-1-1
Close-FileDialog 'ctrl-e'

Step 'ctrl-e-selected-output'
# Ctrl+E exports the selected output: LU gives P, L, U; select the second and third and compare each saved file
# with the values that output's own Copy button puts on the clipboard.
function Read-Numbers([string]$Text) { @($Text -split '[,\t\r\n]+' | Where-Object { $_ -ne '' } | ForEach-Object { [double]$_ }) }
$savedClipboard = Get-Clipboard -Raw
try {
    Send ctrl+4 A-1-1
    Select-Option operation 'LU decomposition'
    Invoke-Ui @('invoke', 'A-dimensions', '--action', 'invoke') | Out-Null
    Invoke-Ui @('set-value', 'A-rows', '3') | Out-Null
    Invoke-Ui @('set-value', 'A-columns', '3') | Out-Null
    Invoke-Ui @('invoke', 'A-resize', '--action', 'invoke') | Out-Null
    $values = '1', '2', '3', '4', '5', '6', '7', '8', '10'
    for ($i = 0; $i -lt 9; $i++) { Invoke-Ui @('set-value', "A-$([math]::Floor($i / 3) + 1)-$($i % 3 + 1)", $values[$i]) | Out-Null }
    Send ctrl+enter A-1-1
    Invoke-Ui @('wait-for', 'result-tools-3', '--timeout', '5000') | Out-Null
    foreach ($output in 2, 3) {
        Invoke-Ui @('focus', "result-copy-$output") | Out-Null   # moving into an output selects it
        Start-Sleep -Milliseconds 300
        Expect-ToolTip "result-export-$output" 'Export (Ctrl+E)'
        Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory "lu-output-$output-selected.png")) | Out-Null
        Invoke-Ui @('invoke', "result-copy-$output", '--action', 'invoke') | Out-Null
        Start-Sleep -Milliseconds 300
        $expected = Read-Numbers (Get-Clipboard -Raw)
        $file = Join-Path ([IO.Path]::GetFullPath($EvidenceDirectory)) "lu-output-$output.csv"
        Remove-Item -LiteralPath $file -ErrorAction SilentlyContinue
        Send ctrl+e
        $deadline = (Get-Date).AddSeconds(8)
        while (-not ($dialog = Get-Dialog)) {
            if ((Get-Date) -gt $deadline) { throw "Ctrl+E opened no file dialog for output $output." }
            Start-Sleep -Milliseconds 200
        }
        Start-Sleep -Milliseconds 800
        & winapp ui set-value 1001 $file -w $dialog | Out-Null
        & winapp ui send-keys enter --via send-input -w $dialog | Out-Null
        $deadline = (Get-Date).AddSeconds(8)
        while (-not (Test-Path -LiteralPath $file)) {
            if ((Get-Date) -gt $deadline) { throw "Export of output $output did not write $file." }
            Start-Sleep -Milliseconds 200
        }
        Start-Sleep -Milliseconds 300
        $actual = Read-Numbers (Get-Content -LiteralPath $file -Raw)
        if (($actual -join ',') -ne ($expected -join ',')) {
            throw "Output $output exported [$($actual -join ',')] but shows [$($expected -join ',')]"
        }
        "Output $output exported: $($actual -join ',')"
        # Alt+L copies the same selected output as a LaTeX snippet (and only that output), also from a cell.
        $name = @{ 2 = 'L'; 3 = 'U' }[$output]
        foreach ($target in '', 'A-1-1') {   # focusing a cell does not change the selected output
            Set-Clipboard -Value 'none'
            Send alt+l $target
            $deadline = (Get-Date).AddSeconds(5)
            while ("$($latex = Get-Clipboard -Raw; $latex)".Trim() -in 'none', '') {
                if ((Get-Date) -gt $deadline) { throw "Alt+L on output $output (from '$target') copied nothing." }
                Start-Sleep -Milliseconds 200
            }
            Invoke-Ui @('wait-for', 'Copied as LaTeX.', '--timeout', '5000') | Out-Null
            if ($latex -notmatch "(?m)^% Matrix Studio .*: lu, 3 x 3, float" -or $latex -notmatch "(?m)^$name = \\begin\{bmatrix\}" -or
                $latex -match '\\documentclass' -or ($latex -split "`n" | Where-Object { $_ -match '^[PLU] = ' }).Count -ne 1) {
                throw "Alt+L on output $output copied: $latex"
            }
            Invoke-Ui @('focus', "result-copy-$output") | Out-Null
            Start-Sleep -Milliseconds 300
        }
        "Output $output copied as LaTeX ($name)"
    }
    # The overflow menu shows Alt+L next to Copy as LaTeX of the selected output.
    Invoke-Ui @('invoke', 'MoreButton', '--root', 'result-tools-3', '--action', 'invoke') | Out-Null
    Invoke-Ui @('wait-for', 'result-latex-3', '--timeout', '5000') | Out-Null
    Start-Sleep -Milliseconds 500
    Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory 'overflow-latex.png')) | Out-Null
    Send esc
}
finally { if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard } }
Send ctrl+1

Step 'cell-text-editing'
# Text editing inside a cell is untouched: Ctrl+A, Ctrl+X, Ctrl+Z, Ctrl+C and the matrix paste of Ctrl+V.
$savedClipboard = Get-Clipboard -Raw
try {
    Invoke-Ui @('set-value', 'A-1-1', '12345') | Out-Null
    Send 'ctrl+a' A-1-1
    # Typed as a character message, so an active IME (Bopomofo turns 9 into a phonetic symbol) does not compose it.
    Invoke-Ui @('send-keys', 'text=9') | Out-Null
    Start-Sleep -Milliseconds 300
    Expect-Exact A-1-1 '9'
    Send 'ctrl+z'
    Expect-Exact A-1-1 '12345'
    Send 'ctrl+a'
    Send 'ctrl+x'
    Expect-Exact A-1-1 ''
    Send 'ctrl+z'
    Expect-Exact A-1-1 '12345'
    Send 'ctrl+a'
    Send 'ctrl+c'
    if ((Get-Clipboard -Raw).Trim() -ne '12345') { throw 'Ctrl+C in a cell did not copy the cell text.' }
    Send 'ctrl+v' A-2-1
    Expect-Exact A-2-1 '12345'
    Set-Clipboard -Value "1`t2`r`n3`t4"
    Send 'ctrl+v' A-1-1
    Expect-Exact A-1-1 '1'
    Expect-Exact A-1-2 '2'
    Expect-Exact A-2-1 '3'
    Expect-Exact A-2-2 '4'
}
finally { if ($null -ne $savedClipboard) { Set-Clipboard -Value $savedClipboard } }
Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory 'cell-editing.png')) | Out-Null

Step 'decomposition-alt-2'
# Decomposition: Alt+2 opens the collapsed B and focuses its cell.
Send ctrl+4 A-1-1
Expect-Exact Heading 'Decompositions'
Send alt+2
Start-Sleep -Milliseconds 500
Expect-Focus 'Second workspace matrix row'

Step 'heatmap-no-op'
# Shortcuts that do not apply on the heatmap page do nothing and raise no error.
Send ctrl+7
Expect-Exact Heading 'Heatmap'
foreach ($keys in 'ctrl+enter', 'f5', 'esc', 'ctrl+m', 'alt+x', 'alt+a', 'alt+b', 'ctrl+o', 'ctrl+s', 'ctrl+e', 'alt+l', 'alt+1', 'alt+2', 'alt+3') {
    Send $keys
    Expect-Exact Heading 'Heatmap'
}
Expect-NoMessage
Invoke-Ui @('screenshot', '-o', (Join-Path $EvidenceDirectory 'heatmap-no-op.png')) | Out-Null
Write-Results 'PASS'
'PASS: Ctrl+1..9 and Ctrl+0, ToolTips, Ctrl+Enter/F5, Ctrl+M, Alt+A/B/X, Alt+L, Alt+1/2/3, Ctrl+S/O/E, cell text editing and paste, no-op on heatmap.'
