using System.Globalization;
using MatrixStudio.Core;
using Microsoft.UI.Dispatching;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Shapes;
using MatrixTransform = MatrixStudio.Core.MatrixTransform;   // not Microsoft.UI.Xaml.Media.MatrixTransform

namespace MatrixStudio.Gui;

/// <summary>What the 3D transform page keeps while the user visits other pages.</summary>
internal sealed class Transform3DPageState
{
    public bool Homogeneous;
    public string[][] Cells = [["1", "0", "0", "0"], ["0", "1", "0", "0"], ["0", "0", "1", "0"], ["0", "0", "0", "1"]];
    public PlotSolid Solid = PlotSolid.LBlock;
    public bool Orthographic;
    public Axis3D Axis = Axis3D.Z;
    public double Angle = 90, AxisX = 1, AxisY = 1, AxisZ = 1;
    public double ScaleX = 2, ScaleY = 1, ScaleZ = 1;
    public double ShearXY = 1, ShearXZ = 0, ShearYX = 0, ShearYZ = 0, ShearZX = 0, ShearZY = 0;
    public double NormalX = 1, NormalY = 0, NormalZ = 0;
    public double MoveX = 1, MoveY = 0.5, MoveZ = 0.5;
    public double Distance = 2;
}

/// <summary>3D transformation workspace: matrix input and presets on the left, the plot on the right (as the 2D page).</summary>
internal sealed class Transform3DPage : UserControl
{
    private const double SideBySideWidth = 900;
    private readonly Transform3DPageState state;
    private readonly LocalText text;
    private readonly Func<string, string> localize;
    private readonly Func<Exception, string> describe;
    private readonly TextBox[,] cells = new TextBox[4, 4];
    private readonly Grid matrixGrid = new() { ColumnSpacing = 4, RowSpacing = 6 };
    private readonly InfoBar inputError = new() { Severity = InfoBarSeverity.Error, IsClosable = false };
    private readonly RadioButtons size;
    private readonly Transform3DPlot plot;
    private readonly TextBlock determinant = new() { IsTextSelectionEnabled = true };
    private readonly TextBlock volume = new() { IsTextSelectionEnabled = true };
    private readonly StackPanel notices = new() { Spacing = 6 };
    private readonly ContentControl legend = new() { HorizontalContentAlignment = HorizontalAlignment.Stretch, IsTabStop = false };
    private readonly DispatcherQueueTimer debounce;
    private bool suppress;

    /// <param name="localize">Translates Core warnings and messages.</param>
    /// <param name="describe">Translates an exception, including expression errors by code and cell.</param>
    public Transform3DPage(Transform3DPageState state, LocalText text, Func<string, string> localize, Func<Exception, string> describe)
    {
        this.state = state;
        this.text = text;
        this.localize = localize;
        this.describe = describe;
        plot = new Transform3DPlot(text) { MinHeight = 360, Orthographic = state.Orthographic };
        debounce = DispatcherQueue.GetForCurrentThread().CreateTimer();
        debounce.Interval = TimeSpan.FromMilliseconds(150);
        debounce.IsRepeating = false;
        debounce.Tick += (_, _) => UpdatePlot();
        Unloaded += (_, _) => debounce.Stop();

        var left = new StackPanel { Spacing = 10 };
        left.Children.Add(StudioVisuals.Section(T("Transformation matrix", "變換矩陣", "変換行列")));
        size = new RadioButtons { Header = T("Matrix size", "矩陣大小", "行列のサイズ"), MaxColumns = 2 };
        size.Items.Add(T("3 × 3 linear", "3 × 3 線性", "3 × 3 線形"));
        size.Items.Add(T("4 × 4 homogeneous", "4 × 4 齊次", "4 × 4 同次"));
        size.SelectedIndex = state.Homogeneous ? 1 : 0;
        AutomationProperties.SetAutomationId(size, "transform3d-size");
        size.SelectionChanged += (_, _) =>
        {
            if (size.SelectedIndex < 0 || state.Homogeneous == (size.SelectedIndex == 1)) return;
            state.Homogeneous = size.SelectedIndex == 1;
            LayoutCells();
            UpdatePlot();
        };
        left.Children.Add(size);
        for (int r = 0; r < 4; r++)
            for (int c = 0; c < 4; c++)
            {
                int row = r, column = c;
                // Narrower than the TextBox minimum (64), so four columns fit the 340-wide card.
                var box = new TextBox { Style = StudioVisuals.Style("StudioCellStyle"), MinWidth = 52, Width = 58, MaxLength = 260, Text = state.Cells[r][c] };
                AutomationProperties.SetAutomationId(box, $"transform3d-cell-{r + 1}-{c + 1}");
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
        var axis = new ComboBox { Header = T("Axis", "旋轉軸", "回転軸"), MinWidth = 72 };
        foreach (string name in new[] { "x", "y", "z" }) axis.Items.Add(name);
        axis.SelectedIndex = (int)state.Axis;
        AutomationProperties.SetAutomationId(axis, "preset3d-axis");
        axis.SelectionChanged += (_, _) => { if (axis.SelectedIndex >= 0) state.Axis = (Axis3D)axis.SelectedIndex; };
        var angle = Number(T("Angle (°)", "角度（°）", "角度（°）"), state.Angle, v => state.Angle = v, "preset3d-angle", 100);
        left.Children.Add(Preset(T("Rotate", "旋轉", "回転"), "preset3d-rotate", [axis, angle],
            () => MatrixTransform.Rotation3D(state.Axis, Radians(state.Angle), state.Homogeneous)));
        var about = Preset(T("Rotate about", "繞向量旋轉", "ベクトル周りに回転"), "preset3d-rotate-about",
            [Number("ax", state.AxisX, v => state.AxisX = v, "preset3d-ax"), Number("ay", state.AxisY, v => state.AxisY = v, "preset3d-ay"),
             Number("az", state.AxisZ, v => state.AxisZ = v, "preset3d-az")],
            () => MatrixTransform.RotationAbout3D(state.AxisX, state.AxisY, state.AxisZ, Radians(state.Angle), state.Homogeneous));
        ToolTipService.SetToolTip(about, T("Rotates by the angle above about the axis (ax, ay, az) through the origin.",
            "以上方的角度，繞通過原點的軸 (ax, ay, az) 旋轉。", "上の角度だけ、原点を通る軸 (ax, ay, az) の周りに回転します。"));
        left.Children.Add(about);
        left.Children.Add(Preset(T("Scale", "縮放", "拡大縮小"), "preset3d-scale",
            [Number("sx", state.ScaleX, v => state.ScaleX = v, "preset3d-sx"), Number("sy", state.ScaleY, v => state.ScaleY = v, "preset3d-sy"),
             Number("sz", state.ScaleZ, v => state.ScaleZ = v, "preset3d-sz")],
            () => MatrixTransform.Scale3D(state.ScaleX, state.ScaleY, state.ScaleZ, state.Homogeneous)));
        var shear = Preset(T("Shear", "剪切", "せん断"), "preset3d-shear",
            [Number("xy", state.ShearXY, v => state.ShearXY = v, "preset3d-xy"), Number("xz", state.ShearXZ, v => state.ShearXZ = v, "preset3d-xz"),
             Number("yx", state.ShearYX, v => state.ShearYX = v, "preset3d-yx"), Number("yz", state.ShearYZ, v => state.ShearYZ = v, "preset3d-yz"),
             Number("zx", state.ShearZX, v => state.ShearZX = v, "preset3d-zx"), Number("zy", state.ShearZY, v => state.ShearZY = v, "preset3d-zy")],
            () => MatrixTransform.Shear3D(state.ShearXY, state.ShearXZ, state.ShearYX, state.ShearYZ, state.ShearZX, state.ShearZY, state.Homogeneous));
        ToolTipService.SetToolTip(shear, T("x′ = x + xy·y + xz·z, y′ = yx·x + y + yz·z, z′ = zx·x + zy·y + z",
            "x′ = x + xy·y + xz·z，y′ = yx·x + y + yz·z，z′ = zx·x + zy·y + z", "x′ = x + xy·y + xz·z、y′ = yx·x + y + yz·z、z′ = zx·x + zy·y + z"));
        left.Children.Add(shear);
        var mirror = Preset(T("Reflect", "鏡射", "鏡映"), "preset3d-reflect",
            [Number("nx", state.NormalX, v => state.NormalX = v, "preset3d-nx"), Number("ny", state.NormalY, v => state.NormalY = v, "preset3d-ny"),
             Number("nz", state.NormalZ, v => state.NormalZ = v, "preset3d-nz")],
            () => MatrixTransform.Reflection3D(state.NormalX, state.NormalY, state.NormalZ, state.Homogeneous));
        ToolTipService.SetToolTip(mirror, T("Reflects across the plane through the origin with normal (nx, ny, nz).",
            "對通過原點、法向量為 (nx, ny, nz) 的平面鏡射。", "原点を通り法線が (nx, ny, nz) の平面について鏡映します。"));
        left.Children.Add(mirror);
        var move = Preset(T("Translate", "平移", "平行移動"), "preset3d-translate",
            [Number("tx", state.MoveX, v => state.MoveX = v, "preset3d-tx"), Number("ty", state.MoveY, v => state.MoveY = v, "preset3d-ty"),
             Number("tz", state.MoveZ, v => state.MoveZ = v, "preset3d-tz")],
            () => Homogeneous(MatrixTransform.Translation3D(state.MoveX, state.MoveY, state.MoveZ)));
        ToolTipService.SetToolTip(move, T("Translation needs a 4 × 4 homogeneous matrix.", "平移須使用 4 × 4 齊次矩陣。", "平行移動には 4 × 4 の同次行列が必要です。"));
        left.Children.Add(move);
        var perspective = Preset(T("Perspective", "透視", "透視"), "preset3d-perspective",
            [Number("d", state.Distance, v => state.Distance = v, "preset3d-d")],
            () => Homogeneous(MatrixTransform.Perspective3D(state.Distance)));
        ToolTipService.SetToolTip(perspective, T("Last row (0, 0, 1/d, 1): a projective map. The plane z = −d goes to infinity; beyond it w < 0.",
            "最後一列為 (0, 0, 1/d, 1) 的射影變換。平面 z = −d 被送到無窮遠，超過它的點 w < 0。",
            "最後の行が (0, 0, 1/d, 1) の射影変換です。平面 z = −d は無限遠に送られ、その先の点は w < 0 になります。"));
        left.Children.Add(perspective);
        var identity = new Button { Content = T("Identity", "單位矩陣", "単位行列") };
        AutomationProperties.SetAutomationId(identity, "preset3d-identity");
        identity.Click += (_, _) => ApplyPreset(() => MatrixTransform.Identity3D(state.Homogeneous));
        left.Children.Add(identity);

        left.Children.Add(StudioVisuals.Section(T("View", "檢視", "表示")));
        var solids = new ComboBox { Header = T("Solid", "立體", "立体"), MinWidth = 180 };
        solids.Items.Add(T("L block (shows reflection)", "L 形積木（可看出鏡射）", "L 字ブロック（鏡映がわかる）"));
        solids.Items.Add(T("Cube", "立方體", "立方体"));
        solids.SelectedIndex = (int)state.Solid;
        AutomationProperties.SetAutomationId(solids, "transform3d-solid");
        solids.SelectionChanged += (_, _) =>
        {
            if (solids.SelectedIndex < 0) return;
            state.Solid = (PlotSolid)solids.SelectedIndex;
            UpdatePlot();
        };
        left.Children.Add(solids);
        var projection = new RadioButtons { Header = T("Projection", "投影", "投影"), MaxColumns = 2 };
        projection.Items.Add(T("Perspective", "透視", "透視"));
        projection.Items.Add(T("Orthographic", "正交", "正投影"));
        projection.SelectedIndex = state.Orthographic ? 1 : 0;
        AutomationProperties.SetAutomationId(projection, "transform3d-projection");
        projection.SelectionChanged += (_, _) =>
        {
            if (projection.SelectedIndex < 0) return;
            state.Orthographic = projection.SelectedIndex == 1;
            plot.Orthographic = state.Orthographic;
        };
        left.Children.Add(projection);
        var reset = new Button { Content = T("Reset view", "重設視角", "視点をリセット") };
        AutomationProperties.SetAutomationId(reset, "transform3d-reset-view");
        reset.Click += (_, _) => plot.ResetView();
        left.Children.Add(reset);

        var right = new StackPanel { Spacing = 8 };
        var facts = new StackPanel { Orientation = Orientation.Horizontal, Spacing = 24 };
        AutomationProperties.SetAutomationId(determinant, "transform3d-determinant");
        AutomationProperties.SetAutomationId(volume, "transform3d-volume");
        facts.Children.Add(determinant);
        facts.Children.Add(volume);
        right.Children.Add(facts);
        right.Children.Add(notices);
        right.Children.Add(plot);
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

    private void RefreshLegend() => legend.Content = Legend();

    private static double Radians(double degrees) => degrees * Math.PI / 180;

    /// <summary>Switches to the 4 × 4 form for a preset that is not linear (translation, perspective).</summary>
    private TransformMatrix Homogeneous(TransformMatrix matrix)
    {
        state.Homogeneous = true;
        size.SelectedIndex = 1;
        return matrix;
    }

    private void LayoutCells()
    {
        int n = state.Homogeneous ? 4 : 3;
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

    private NumberBox Number(string header, double value, Action<double> change, string id, double width = 72)
    {
        var box = new NumberBox { Header = header, Value = value, Width = width, SmallChange = 1, LargeChange = 15,
            SpinButtonPlacementMode = NumberBoxSpinButtonPlacementMode.Compact, ValidationMode = NumberBoxValidationMode.InvalidInputOverwritten };
        AutomationProperties.SetAutomationId(box, id);
        box.ValueChanged += (_, args) => { if (double.IsFinite(args.NewValue)) change(args.NewValue); };
        return box;
    }

    private FrameworkElement Preset(string label, string id, FrameworkElement[] fields, Func<TransformMatrix> build)
    {
        var row = new ControlRow();
        foreach (var field in fields) row.Children.Add(field);
        var button = new Button { Content = label, VerticalAlignment = VerticalAlignment.Bottom, MinWidth = 72 };
        AutomationProperties.SetAutomationId(button, id);
        button.Click += (_, _) =>
        {
            foreach (var box in fields.OfType<NumberBox>()) StudioVisuals.Commit(box);
            ApplyPreset(build);
        };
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
        plot.FitOnNextTransform();   // a preset fits the view to its result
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
        int n = state.Homogeneous ? 4 : 3;
        var input = Enumerable.Range(0, n).Select(r => Enumerable.Range(0, n).Select(c => state.Cells[r][c]).ToArray()).ToArray();
        TransformMatrix matrix;
        (int Row, int Column)? failed = null;
        string? message = null;
        try { matrix = MatrixTransform.Parse3D(input); }
        catch (ArgumentException error)
        {
            // Parse3D stops at the first cell it cannot evaluate (for example sqrt(-1)); mark that one as well.
            if (ExpressionText.Find(error) is { Row: > 0 } detail) failed = (detail.Row - 1, detail.Column - 1);
            message = ExpressionText.PlotParameter(error, text) ?? describe(error);
            matrix = null!;
        }
        for (int r = 0; r < 4; r++)
            for (int c = 0; c < 4; c++)
            {
                bool bad = r < n && c < n && (MatrixExpression.CheckSyntax(input[r][c], ArithmeticMode.Float) is not null || failed == (r, c));
                var style = StudioVisuals.Style(bad ? "StudioInvalidCellStyle" : "StudioCellStyle");
                if (!ReferenceEquals(cells[r, c].Style, style)) cells[r, c].Style = style;
            }
        if (message is not null)
        {
            ShowInputError(message);
            return;
        }
        inputError.IsOpen = false;
        var analysis = MatrixTransform.Analyze(matrix);
        plot.SetTransform(matrix, analysis, state.Solid);
        ShowAnalysis(analysis);
    }

    private void ShowAnalysis(TransformAnalysis analysis)
    {
        string Number(double value) => PlotGeometry.FormatCell(value) is var s && s.Length > 14 ? value.ToString("G6", CultureInfo.InvariantCulture) : s;
        determinant.Text = $"{T("Determinant", "行列式", "行列式")} = {Number(analysis.Determinant)}";
        volume.Text = analysis.VolumeScale is double scale
            ? $"{T("Volume scale", "體積倍率", "体積倍率")} × {Number(Math.Abs(scale))}"
            : T("Volume scale varies with position (projective)", "體積倍率隨位置變化（射影變換）", "体積倍率は位置によって変わります（射影変換）");
        notices.Children.Clear();
        if (analysis.ReversesOrientation)
            Notice(InfoBarSeverity.Informational, T("Orientation reversed", "方向翻轉", "向きが反転"),
                T("The determinant is negative: a right-handed system becomes left-handed, and the solid is mirrored.",
                  "行列式為負：右手座標系變成左手座標系，立體變成鏡像。", "行列式が負です。右手系が左手系になり、立体が鏡像になります。"), "transform3d-orientation");
        if (analysis.IsSingular)
            Notice(InfoBarSeverity.Warning, T("Singular matrix", "奇異矩陣", "特異行列"), analysis.ImageDimension switch
            {
                0 => T("Every point collapses to a single point. The transformation cannot be undone.",
                       "所有點都塌縮到同一點，這個變換無法還原。", "すべての点が 1 点に潰れます。逆変換はできません。"),
                1 => T("Space collapses onto a line: the unit cube becomes a line segment. The transformation cannot be undone.",
                       "空間被壓成一條直線，單位立方體變成線段，這個變換無法還原。", "空間が 1 本の直線に潰れ、単位立方体は線分になります。逆変換はできません。"),
                _ => T("Space collapses onto a plane: the unit cube becomes a flat parallelogram. The transformation cannot be undone.",
                       "空間被壓成一個平面，單位立方體變成扁平的平行四邊形，這個變換無法還原。", "空間が平面に潰れ、単位立方体は平らな平行四辺形になります。逆変換はできません。")
            }, "transform3d-singular");
        foreach (string warning in plot.Warnings)
            Notice(InfoBarSeverity.Warning, T("Points at infinity", "無窮遠點", "無限遠点"),
                localize(warning) + T(" ", "", "") + T("Lines are split where they pass through infinity, and faces there are not filled.",
                    "線段在通過無窮遠處斷開，跨過無窮遠的面不填色。", "無限遠を通る線はそこで分割し、その面は塗りつぶしません。"), "transform3d-infinity");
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
        void Item(Windows.UI.Color color, string label, double[] dash)
        {
            var item = new StackPanel { Orientation = Orientation.Horizontal, Spacing = 6 };
            item.Children.Add(new Line { X1 = 0, X2 = 20, Y1 = 8, Y2 = 8, StrokeThickness = 2.5, Stroke = PlotColors.Brush(color),
                StrokeDashArray = [.. dash], VerticalAlignment = VerticalAlignment.Center });
            item.Children.Add(StudioVisuals.Caption(label));
            row.Children.Add(item);
        }
        Item(colors.Grid, T("Original grid (z = 0)", "原始網格（z = 0）", "元のグリッド（z = 0）"), []);
        Item(colors.Transformed, T("Transformed grid and unit cube", "變換後網格與單位立方體", "変換後のグリッドと単位立方体"), []);
        Item(colors.BasisI, T("i = image of (1, 0, 0)", "i ＝ (1, 0, 0) 的像", "i ＝ (1, 0, 0) の像"), []);
        Item(colors.BasisJ, T("j = image of (0, 1, 0)", "j ＝ (0, 1, 0) 的像", "j ＝ (0, 1, 0) の像"), colors.HighContrast ? [3, 2] : []);
        Item(colors.BasisK, T("k = image of (0, 0, 1)", "k ＝ (0, 0, 1) 的像", "k ＝ (0, 0, 1) の像"), colors.HighContrast ? [1, 2] : []);
        Item(colors.Axis, T("Unit cube and solid before", "變換前的單位立方體與立體", "変換前の単位立方体と立体"), [3, 2]);
        Item(colors.Shape, T("Solid after", "變換後立體", "変換後の立体"), []);
        row.Children.Add(StudioVisuals.Caption(T("Drag: orbit · Right-drag or Shift+drag: pan · Wheel: zoom · Double-click or 0: reset",
            "拖曳環繞．右鍵或 Shift＋拖曳平移．滾輪縮放．按兩下或 0 鍵重設",
            "ドラッグ：回転・右ドラッグまたは Shift＋ドラッグ：移動・ホイール：拡大縮小・ダブルクリックまたは 0：リセット")));
        return row;
    }
}
