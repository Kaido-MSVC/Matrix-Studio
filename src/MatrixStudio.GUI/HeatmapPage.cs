using MatrixStudio.Core;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;

namespace MatrixStudio.Gui;

internal enum HeatmapSource { A = 0, B = 1, Result = 2 }

/// <summary>What the heatmap page keeps while the user visits other pages.</summary>
internal sealed class HeatmapPageState
{
    public HeatmapSource Source = HeatmapSource.A;
    public int Output;
}

/// <summary>Heatmap of workspace matrix A, B, or an output of the latest result.</summary>
internal sealed class HeatmapPage : UserControl
{
    private readonly WorkspaceViewModel model;
    private readonly HeatmapPageState state;
    private readonly LocalText text;
    private readonly HeatmapView view;
    private readonly Func<string, string> outputName;
    private const int SynchronousCells = 16_384;   // up to this many cells are evaluated at once, without a blank frame
    private readonly ComboBox source;
    private readonly ComboBox outputPicker = new() { MinWidth = 180 };
    private readonly InfoBar notice = new() { IsClosable = false };
    private int loadVersion;
    private bool syncing;
    private MatrixStudio.Core.CalculationResult? listed;   // result whose outputs fill outputPicker
    // What is on the map: the source, and the result and output or a copy of the editor cells it was drawn from.
    private (HeatmapSource Source, MatrixStudio.Core.CalculationResult? Result, int Output, string[][]? Cells)? shown;

    public HeatmapPage(WorkspaceViewModel model, HeatmapPageState state, LocalText text, Func<string, string> outputName)
    {
        this.model = model;
        this.outputName = outputName;
        this.state = state;
        this.text = text;
        view = new HeatmapView(text) { MinHeight = 360 };

        source = new ComboBox { Header = T("Source", "資料來源", "データ元"), MinWidth = 200 };
        source.Items.Add(T("Workspace matrix A", "工作區矩陣 A", "作業用の行列 A"));
        source.Items.Add(T("Workspace matrix B", "工作區矩陣 B", "作業用の行列 B"));
        source.Items.Add(T("Latest result", "最近一次結果", "最新の計算結果"));
        source.SelectedIndex = (int)state.Source;
        AutomationProperties.SetAutomationId(source, "heatmap-source");
        source.SelectionChanged += (_, _) =>
        {
            if (syncing || source.SelectedIndex < 0) return;
            state.Source = (HeatmapSource)source.SelectedIndex;
            _ = LoadAsync();
        };
        outputPicker.Header = T("Output", "輸出", "出力");
        AutomationProperties.SetAutomationId(outputPicker, "heatmap-output");
        outputPicker.SelectionChanged += (_, _) =>
        {
            if (syncing || outputPicker.SelectedIndex < 0 || outputPicker.SelectedIndex == state.Output) return;
            state.Output = outputPicker.SelectedIndex;
            _ = LoadAsync();
        };
        AutomationProperties.SetAutomationId(notice, "heatmap-notice");

        var controls = new ControlRow();
        controls.Children.Add(source);
        controls.Children.Add(outputPicker);
        var panel = new StackPanel { Spacing = 10 };
        panel.Children.Add(controls);
        panel.Children.Add(notice);
        panel.Children.Add(view);
        panel.Children.Add(StudioVisuals.Caption(T("Hover a cell to read its value. Wheel: zoom · Drag: pan · Double-click or 0: reset",
            "游標移到格子上可看數值。滾輪縮放．拖曳平移．按兩下或 0 鍵重設",
            "セルにポインターを合わせると値を表示します。ホイール：拡大縮小・ドラッグ：移動・ダブルクリックまたは 0：リセット")));
        Content = StudioVisuals.Surface(panel);
        // The page is cached: on every return, follow the state (View as heatmap may have changed it) and reload
        // only when the data behind the map changed, so the view (zoom, pan) and the map stay as they were.
        Loaded += (_, _) =>
        {
            syncing = true;
            source.SelectedIndex = (int)state.Source;
            syncing = false;
            if (!IsCurrent()) _ = LoadAsync();
        };
    }

    /// <summary>True when the map already shows the selected source with the same data.</summary>
    private bool IsCurrent()
    {
        if (shown is not { } current || current.Source != state.Source) return false;
        if (state.Source == HeatmapSource.Result)
            return ReferenceEquals(current.Result, model.Result) && current.Output == state.Output;
        var cells = (state.Source == HeatmapSource.A ? model.A : model.B).Cells;
        return current.Cells is { } drawn && drawn.Length == cells.Length &&
               drawn.Zip(cells).All(pair => pair.First.AsSpan().SequenceEqual(pair.Second));
    }

    /// <summary>Height of the drawing area; MainWindow sizes it to the visible page.</summary>
    public double PlotHeight { set => view.Height = Math.Max(360, value); }

    private string T(string en, string zh, string ja) => text.Get(en, zh, ja);

    private async Task LoadAsync()
    {
        int version = ++loadVersion;
        string[][] cells;
        string[][] labels;
        var result = model.Result;
        shown = null;
        outputPicker.Visibility = state.Source == HeatmapSource.Result && result is { Outputs.Length: > 1 } ? Visibility.Visible : Visibility.Collapsed;
        if (state.Source == HeatmapSource.Result)
        {
            if (result is { Cases: not null, Outputs.Length: 0 })
            {
                ShowParameter(result.Parameters[0]);
                return;
            }
            if (result is null || result.Outputs.Length == 0)
            {
                view.Clear();
                Show(InfoBarSeverity.Informational, T("No result yet", "尚無運算結果", "計算結果がありません"),
                    T("Calculate something in a workspace first, then come back.", "請先到工作區執行一次計算，再回到這裡。", "先にワークスペースで計算してから戻ってください。"));
                return;
            }
            if (!ReferenceEquals(listed, result))
            {
                listed = result;
                outputPicker.Items.Clear();
                foreach (var output in result.Outputs)
                    outputPicker.Items.Add($"{outputName(output.Name)}   {output.Cells.Length} × {(output.Cells.Length > 0 ? output.Cells[0].Length : 0)}");
            }
            state.Output = Math.Clamp(state.Output, 0, result.Outputs.Length - 1);
            syncing = true;
            outputPicker.SelectedIndex = state.Output;
            syncing = false;
            cells = result.Outputs[state.Output].Cells;
            labels = result.Outputs[state.Output].Display;
        }
        else
        {
            var editor = state.Source == HeatmapSource.A ? model.A : model.B;
            cells = labels = editor.Cells.Select(row => (string[])row.Clone()).ToArray();
        }

        if (cells.Length == 0 || cells[0].Length == 0)
        {
            view.Clear();
            Show(InfoBarSeverity.Informational, T("Empty matrix", "空矩陣", "空の行列"),
                T("This output has no rows or columns, so there is nothing to draw.", "這個輸出沒有列或欄，沒有可繪製的內容。", "この出力には行または列がないため、描画するものがありません。"));
            return;
        }
        double[,] data;
        int missing;
        bool fromEditor = state.Source != HeatmapSource.Result;
        var drawing = (state.Source, fromEditor ? null : result, state.Output, fromEditor ? cells : null);
        (double[,], int) Evaluate()
        {
            // Workspace cells may hold expressions (2pi, 1/3): evaluate them as Calculate does in floating point.
            // Result cells are always plain numbers or fractions.
            var values = fromEditor ? MatrixExpression.EvaluateCells(cells, ArithmeticMode.Float) : HeatmapData.FromCells(cells);
            int count = 0;
            foreach (double v in values) if (double.IsNaN(v)) count++;
            return (values, count);
        }
        try
        {
            // A small matrix is evaluated here, so the map is drawn in the same frame the page appears in.
            (data, missing) = (long)cells.Length * cells[0].Length <= SynchronousCells ? Evaluate() : await Task.Run(Evaluate);
        }
        catch (ArgumentException)
        {
            // FromCells rejects ragged rows; the empty case was handled above.
            if (version != loadVersion) return;
            view.Clear();
            Show(InfoBarSeverity.Error, T("Cannot draw this matrix", "無法繪製這個矩陣", "この行列は描画できません"),
                T("The rows do not all have the same length.", "各列的長度不一致。", "行の長さがそろっていません。"));
            return;
        }
        if (version != loadVersion) return;   // a newer selection replaced this one
        // v0.9.0: a color needs a number, so a matrix with a parameter is not drawn at all.
        string? parameter = missing == 0 ? null
            : fromEditor ? OperationText.FirstParameter(cells)
            : result!.Parameters is [var name, ..] && cells.Any(row => row.Any(cell => cell.Contains(name, StringComparison.Ordinal))) ? name : null;
        if (parameter is not null)
        {
            ShowParameter(parameter);
            return;
        }
        view.SetData(data, labels);
        shown = drawing;
        if (missing == data.Length)
            Show(InfoBarSeverity.Warning, T("No numeric values", "沒有數值", "数値がありません"),
                T("None of the cells has a numeric value, so the whole map is gray.", "所有格子都無法求得數值，整張圖以灰色顯示。", "数値を求められるセルがないため、すべて灰色で表示しています。"));
        else if (missing > 0)
            Show(InfoBarSeverity.Warning, T("Non-numeric cells", "含非數值的格子", "数値以外のセル"),
                T($"{missing} cell(s) are empty or cannot be evaluated and are shown in gray.", $"有 {missing} 格是空白或無法求值，以灰色顯示。", $"{missing} 個のセルが空欄または値を求められないため、灰色で表示しています。"));
        else notice.IsOpen = false;
    }

    private void ShowParameter(string name)
    {
        view.Clear();
        Show(InfoBarSeverity.Informational, T($"The matrix has the parameter {name}", $"矩陣含有參數 {name}", $"行列にパラメーター {name} があります"),
            T("The heatmap draws numbers only. Give the parameter a value with Substitute a value first.", "熱力圖只能繪製數值，請先用「代入參數值」將參數換成數值。",
                "ヒートマップで描けるのは数値だけです。先に「パラメーターへの代入」で値を指定してください。"));
    }

    private void Show(InfoBarSeverity severity, string title, string message)
    {
        notice.Severity = severity;
        notice.Title = title;
        notice.Message = message;
        notice.IsOpen = true;
    }
}
