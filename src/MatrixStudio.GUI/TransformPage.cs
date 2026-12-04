using System.Globalization;
using MatrixStudio.Core;
using Microsoft.UI.Dispatching;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Shapes;
using MatrixTransform = MatrixStudio.Core.MatrixTransform;   // not Microsoft.UI.Xaml.Media.MatrixTransform

namespace MatrixStudio.Gui;

/// <summary>What the 2D transform page keeps while the user visits other pages.</summary>
internal sealed class TransformPageState
{
    public bool Homogeneous;
    public string[][] Cells = [["1", "0", "0"], ["0", "1", "0"], ["0", "0", "1"]];
    public PlotShape Shape = PlotShape.LShape;
    public double Angle = 90, ScaleX = 2, ScaleY = 1, ShearX = 1, ShearY = 0, MoveX = 1, MoveY = 0.5, MirrorAngle = 0;
}

/// <summary>2D transformation workspace: matrix input and presets on the left, the plot on the right.</summary>
internal sealed class TransformPage : UserControl
{
    private const double SideBySideWidth = 900;
    private readonly TransformPageState state;
    private readonly LocalText text;
    private readonly Func<string, string> localize;
    private readonly Func<Exception, string> describe;
    private readonly TextBox[,] cells = new TextBox[3, 3];
    private readonly Grid matrixGrid = new() { ColumnSpacing = 6, RowSpacing = 6 };
    private readonly InfoBar inputError = new() { Severity = InfoBarSeverity.Error, IsClosable = false };
    private readonly TransformPlot plot;
    private readonly TextBlock determinant = new() { IsTextSelectionEnabled = true };
    private readonly TextBlock area = new() { IsTextSelectionEnabled = true };
    private readonly StackPanel notices = new() { Spacing = 6 };
    private readonly DispatcherQueueTimer debounce;
    private bool suppress;

    /// <param name="localize">Translates Core warnings and messages.</param>
    /// <param name="describe">Translates an exception, including expression errors by code and cell.</param>
    public TransformPage(TransformPageState state, LocalText text, Func<string, string> localize, Func<Exception, string> describe)
    {
        this.state = state;
        this.text = text;
        this.localize = localize;
        this.describe = describe;
        plot = new TransformPlot(text) { MinHeight = 360 };
        debounce = DispatcherQueue.GetForCurrentThread().CreateTimer();
        debounce.Interval = TimeSpan.FromMilliseconds(150);
        debounce.IsRepeating = false;
        debounce.Tick += (_, _) => UpdatePlot();
        Unloaded += (_, _) => debounce.Stop();

        var left = new StackPanel { Spacing = 10 };
        left.Children.Add(StudioVisuals.Section(T("Transformation matrix", "變換矩陣", "変換行列")));
        var size = new RadioButtons { Header = T("Matrix size", "矩陣大小", "行列のサイズ"), MaxColumns = 2 };
        size.Items.Add(T("2 × 2 linear", "2 × 2 線性", "2 × 2 線形"));
        size.Items.Add(T("3 × 3 homogeneous", "3 × 3 齊次", "3 × 3 同次"));
        size.SelectedIndex = state.Homogeneous ? 1 : 0;
        AutomationProperties.SetAutomationId(size, "transform-size");
        size.SelectionChanged += (_, _) =>
        {
            if (size.SelectedIndex < 0 || state.Homogeneous == (size.SelectedIndex == 1)) return;
            state.Homogeneous = size.SelectedIndex == 1;
            LayoutCells();
            UpdatePlot();
        };
        left.Children.Add(size);
        for (int r = 0; r < 3; r++)
            for (int c = 0; c < 3; c++)
            {
                int row = r, column = c;
                var box = new TextBox { Style = StudioVisuals.Style("StudioCellStyle"), Width = 78, MaxLength = 260, Text = state.Cells[r][c] };
                AutomationProperties.SetAutomationId(box, $"transform-cell-{r + 1}-{c + 1}");
                AutomationProperties.SetName(box, T($"Row {r + 1}, column {c + 1}", $"第 {r + 1} 列第 {c + 1} 欄", $"{r + 1} 行 {c + 1} 列"));
                box.TextChanged += (_, _) =>
                {
                    state.Cells[row][column] = box.Text;
                    if (suppress) return;
                    debounce.Stop();
                    debounce.Start();
                };
                cells[r, c] = box;
            }
        left.Children.Add(StudioVisuals.Bracketed(matrixGrid));
        left.Children.Add(inputError);
        LayoutCells();

        left.Children.Add(StudioVisuals.Section(T("Presets", "預設變換", "プリセット")));
        left.Children.Add(Preset(T("Rotate", "旋轉", "回転"), "preset-rotate",
            [Number(T("Angle (°)", "角度（°）", "角度（°）"), state.Angle, v => state.Angle = v, "preset-angle")],
            () => MatrixTransform.Rotation2D(state.Angle * Math.PI / 180, state.Homogeneous)));
        left.Children.Add(Preset(T("Scale", "縮放", "拡大縮小"), "preset-scale",
            [Number("sx", state.ScaleX, v => state.ScaleX = v, "preset-sx"), Number("sy", state.ScaleY, v => state.ScaleY = v, "preset-sy")],
            () => MatrixTransform.Scale2D(state.ScaleX, state.ScaleY, state.Homogeneous)));
        left.Children.Add(Preset(T("Shear", "剪切", "せん断"), "preset-shear",
            [Number("kx", state.ShearX, v => state.ShearX = v, "preset-kx"), Number("ky", state.ShearY, v => state.ShearY = v, "preset-ky")],
            () => MatrixTransform.Shear2D(state.ShearX, state.ShearY, state.Homogeneous)));
        left.Children.Add(Preset(T("Reflect", "鏡射", "鏡映"), "preset-reflect",
            [Number(T("Axis angle (°)", "鏡射軸角度（°）", "軸の角度（°）"), state.MirrorAngle, v => state.MirrorAngle = v, "preset-axis")],
            () => MatrixTransform.Reflection2D(state.MirrorAngle * Math.PI / 180, state.Homogeneous)));
        var move = Preset(T("Translate", "平移", "平行移動"), "preset-translate",
            [Number("tx", state.MoveX, v => state.MoveX = v, "preset-tx"), Number("ty", state.MoveY, v => state.MoveY = v, "preset-ty")],
            () =>
            {
                state.Homogeneous = true;   // a translation is not linear; it needs the 3 × 3 form
                size.SelectedIndex = 1;
                return MatrixTransform.Translation2D(state.MoveX, state.MoveY);
            });
        ToolTipService.SetToolTip(move, T("Translation needs a 3 × 3 homogeneous matrix.", "平移須使用 3 × 3 齊次矩陣。", "平行移動には 3 × 3 の同次行列が必要です。"));
        left.Children.Add(move);
        var identity = new Button { Content = T("Identity", "單位矩陣", "単位行列") };
        AutomationProperties.SetAutomationId(identity, "preset-identity");
        identity.Click += (_, _) => ApplyPreset(() => MatrixTransform.Identity2D(state.Homogeneous));
        left.Children.Add(identity);

        var shapes = new ComboBox { Header = T("Shape", "圖形", "図形"), MinWidth = 180 };
        shapes.Items.Add(T("Unit square", "單位正方形", "単位正方形"));
        shapes.Items.Add(T("Triangle", "三角形", "三角形"));
        shapes.Items.Add(T("L shape (shows reflection)", "L 形（可看出鏡射）", "L 字形（鏡映がわかる）"));
        shapes.SelectedIndex = (int)state.Shape;
        AutomationProperties.SetAutomationId(shapes, "transform-shape");
        shapes.SelectionChanged += (_, _) =>
        {
            if (shapes.SelectedIndex < 0) return;
            state.Shape = (PlotShape)shapes.SelectedIndex;
            UpdatePlot();
        };
        left.Children.Add(shapes);

        var right = new StackPanel { Spacing = 8 };
        var facts = new StackPanel { Orientation = Orientation.Horizontal, Spacing = 24 };
        AutomationProperties.SetAutomationId(determinant, "transform-determinant");
        AutomationProperties.SetAutomationId(area, "transform-area");
        facts.Children.Add(determinant);
        facts.Children.Add(area);
        right.Children.Add(facts);
        right.Children.Add(notices);
        right.Children.Add(plot);
        var legend = new ContentControl { HorizontalContentAlignment = HorizontalAlignment.Stretch, IsTabStop = false };
        void RefreshLegend() => legend.Content = Legend();
        right.Children.Add(legend);
        ActualThemeChanged += (_, _) => RefreshLegend();
        PlotColors.WatchContrast(this, RefreshLegend);
        Loaded += (_, _) => RefreshLegend();

        var leftCard = StudioVisuals.Surface(left);
        var rightCard = StudioVisuals.Surface(right);
        var layout = new Grid { ColumnSpacing = 12, RowSpacing = 12 };
        layout.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(340) });
        layout.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        layout.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        layout.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        StudioVisuals.Place(layout, leftCard, 0, 0);
        StudioVisuals.Place(layout, rightCard, 0, 1);
        layout.SizeChanged += (_, args) =>
        {
            bool sideBySide = args.NewSize.Width >= SideBySideWidth;
            layout.ColumnDefinitions[0].Width = sideBySide ? new GridLength(340) : new GridLength(1, GridUnitType.Star);
            layout.ColumnDefinitions[1].Width = sideBySide ? new GridLength(1, GridUnitType.Star) : new GridLength(0);
            layout.ColumnSpacing = sideBySide ? 12 : 0;
            Grid.SetRow(rightCard, sideBySide ? 0 : 1);
            Grid.SetColumn(rightCard, sideBySide ? 1 : 0);
        };
        Content = layout;
        Loaded += (_, _) => UpdatePlot();
    }

    /// <summary>Height of the drawing area; MainWindow sizes it to the visible page.</summary>
    public double PlotHeight { set => plot.Height = Math.Max(360, value); }

    private string T(string en, string zh, string ja) => text.Get(en, zh, ja);

    private void LayoutCells()
    {
        int n = state.Homogeneous ? 3 : 2;
        matrixGrid.Children.Clear();
        matrixGrid.RowDefinitions.Clear();
        matrixGrid.ColumnDefinitions.Clear();
        for (int i = 0; i < n; i++)
        {
            matrixGrid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
            matrixGrid.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        }
        for (int r = 0; r < n; r++)
            for (int c = 0; c < n; c++)
                StudioVisuals.Place(matrixGrid, cells[r, c], r, c);
    }

    private NumberBox Number(string header, double value, Action<double> change, string id)
    {
        var box = new NumberBox { Header = header, Value = value, Width = 100, SmallChange = 1, LargeChange = 15,
            SpinButtonPlacementMode = NumberBoxSpinButtonPlacementMode.Compact, ValidationMode = NumberBoxValidationMode.InvalidInputOverwritten };
        AutomationProperties.SetAutomationId(box, id);
        box.ValueChanged += (_, args) => { if (double.IsFinite(args.NewValue)) change(args.NewValue); };
        return box;
    }

    private FrameworkElement Preset(string label, string id, NumberBox[] fields, Func<TransformMatrix> build)
    {
        var row = new ControlRow();
        foreach (var field in fields) row.Children.Add(field);
        var button = new Button { Content = label, VerticalAlignment = VerticalAlignment.Bottom, MinWidth = 72 };
        AutomationProperties.SetAutomationId(button, id);
        button.Click += (_, _) => ApplyPreset(build);
        row.Children.Add(button);
        return row;
    }

    /// <summary>Writes a Core preset into the cells and redraws at once (no debounce).</summary>
    private void ApplyPreset(Func<TransformMatrix> build)
    {
        TransformMatrix matrix;
        try { matrix = build(); }
        catch (ArgumentException error) { ShowInputError(localize(error.Message)); return; }
        LayoutCells();
        suppress = true;
        for (int r = 0; r < matrix.Size; r++)
            for (int c = 0; c < matrix.Size; c++)
                cells[r, c].Text = PlotGeometry.FormatCell(matrix[r, c]);
        suppress = false;
        debounce.Stop();
        UpdatePlot();
    }

    private void ShowInputError(string message)
    {
        inputError.Title = T("Input error", "輸入錯誤", "入力エラー");
        inputError.Message = message + T(" ", "", "") + T("The plot shows the last valid matrix.", "圖中保留上一次的有效矩陣。", "図には最後の有効な行列を表示しています。");
        inputError.IsOpen = true;
    }

    /// <summary>Parses the cells with Core; on failure marks the bad cells and keeps the previous drawing.</summary>
    private void UpdatePlot()
    {
        int n = state.Homogeneous ? 3 : 2;
        var input = Enumerable.Range(0, n).Select(r => Enumerable.Range(0, n).Select(c => state.Cells[r][c]).ToArray()).ToArray();
        TransformMatrix matrix;
        (int Row, int Column)? failed = null;
        string? message = null;
        try { matrix = MatrixTransform.Parse2D(input); }
        catch (ArgumentException error)
        {
            // Parse2D stops at the first cell it cannot evaluate (for example sqrt(-1)); mark that one as well.
            if (ExpressionText.Find(error) is { Row: > 0 } detail) failed = (detail.Row - 1, detail.Column - 1);
            message = describe(error);
            matrix = null!;
        }
        // Mark the cells with a syntax error, and the cell that failed to evaluate.
        for (int r = 0; r < 3; r++)
            for (int c = 0; c < 3; c++)
            {
                bool bad = r < n && c < n && (MatrixExpression.CheckSyntax(input[r][c]) is not null || failed == (r, c));
                if (bad && Application.Current.Resources.TryGetValue("SystemFillColorCriticalBrush", out var brush))
                {
                    cells[r, c].BorderBrush = (Microsoft.UI.Xaml.Media.Brush)brush;
                    cells[r, c].BorderThickness = new Thickness(0, 0, 0, 2);
                }
                else
                {
                    cells[r, c].ClearValue(Control.BorderBrushProperty);
                    cells[r, c].ClearValue(Control.BorderThicknessProperty);
                }
            }
        if (message is not null)
        {
            ShowInputError(message);
            return;
        }
        inputError.IsOpen = false;
        plot.SetTransform(matrix, state.Shape);
        ShowAnalysis(MatrixTransform.Analyze(matrix));
    }

    private void ShowAnalysis(TransformAnalysis analysis)
    {
        string Number(double value) => PlotGeometry.FormatCell(value) is var s && s.Length > 14 ? value.ToString("G6", CultureInfo.InvariantCulture) : s;
        determinant.Text = $"{T("Determinant", "行列式", "行列式")} = {Number(analysis.Determinant)}";
        area.Text = analysis.AreaScale is double scale
            ? $"{T("Area scale", "面積倍率", "面積倍率")} × {Number(Math.Abs(scale))}"
            : T("Area scale varies with position (projective)", "面積倍率隨位置變化（射影變換）", "面積倍率は位置によって変わります（射影変換）");
        notices.Children.Clear();
        if (analysis.ReversesOrientation)
            Notice(InfoBarSeverity.Informational, T("Orientation reversed", "方向翻轉", "向きが反転"),
                T("The determinant is negative: the shape is mirrored, and clockwise order becomes counter-clockwise.",
                  "行列式為負：圖形變成鏡像，順時針順序變成逆時針。", "行列式が負です。図形が鏡像になり、時計回りの順序が反時計回りになります。"), "transform-orientation");
        if (analysis.IsSingular)
            Notice(InfoBarSeverity.Warning, T("Singular matrix", "奇異矩陣", "特異行列"), analysis.ImageDimension switch
            {
                0 => T("The determinant is 0 and every point collapses to a single point. The transformation cannot be undone.",
                       "行列式為 0，所有點都塌縮到同一點，這個變換無法還原。", "行列式が 0 で、すべての点が 1 点に潰れます。逆変換はできません。"),
                _ => T("The determinant is 0: the columns are parallel, so the plane collapses onto a line. The transformation cannot be undone.",
                       "行列式為 0：兩個基底向量共線，整個平面被壓成一條直線，這個變換無法還原。", "行列式が 0 です。基底ベクトルが平行なため、平面が 1 本の直線に潰れます。逆変換はできません。")
            }, "transform-singular");
        foreach (string warning in plot.Warnings)
            Notice(InfoBarSeverity.Warning, T("Points at infinity", "無窮遠點", "無限遠点"),
                localize(warning) + T(" ", "", "") + T("Lines are split where they pass through infinity.", "線段在通過無窮遠處斷開。", "無限遠を通る線はそこで分割して描画します。"), "transform-infinity");
    }

    private void Notice(InfoBarSeverity severity, string title, string message, string id)
    {
        var bar = new InfoBar { Severity = severity, Title = title, Message = message, IsOpen = true, IsClosable = false };
        AutomationProperties.SetAutomationId(bar, id);
        notices.Children.Add(bar);
    }

    private ControlRow Legend()
    {
        var colors = PlotColors.For(this);
        var row = new ControlRow();
        void Item(Windows.UI.Color color, string label, bool dashed = false)
        {
            var item = new StackPanel { Orientation = Orientation.Horizontal, Spacing = 6 };
            item.Children.Add(new Line { X1 = 0, X2 = 20, Y1 = 8, Y2 = 8, StrokeThickness = 2.5, Stroke = PlotColors.Brush(color),
                StrokeDashArray = dashed ? [3, 2] : [], VerticalAlignment = VerticalAlignment.Center });
            item.Children.Add(StudioVisuals.Caption(label));
            row.Children.Add(item);
        }
        Item(colors.Grid, T("Original grid", "原始網格", "元のグリッド"));
        Item(colors.Transformed, T("Transformed grid", "變換後網格", "変換後のグリッド"));
        Item(colors.BasisI, T("i = image of (1, 0)", "i ＝ (1, 0) 的像", "i ＝ (1, 0) の像"));
        Item(colors.BasisJ, T("j = image of (0, 1)", "j ＝ (0, 1) 的像", "j ＝ (0, 1) の像"), colors.HighContrast);
        Item(colors.Axis, T("Shape before", "變換前圖形", "変換前の図形"), true);
        Item(colors.Shape, T("Shape after", "變換後圖形", "変換後の図形"));
        var hint = StudioVisuals.Caption(T("Wheel: zoom · Drag: pan · Double-click or 0: reset",
            "滾輪縮放．拖曳平移．按兩下或 0 鍵重設", "ホイール：拡大縮小・ドラッグ：移動・ダブルクリックまたは 0：リセット"));
        row.Children.Add(hint);
        return row;
    }
}
