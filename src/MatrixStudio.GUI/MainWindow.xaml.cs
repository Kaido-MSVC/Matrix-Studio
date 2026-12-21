using System.Globalization;
using MatrixStudio.Core;
using Microsoft.UI.Windowing;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using Microsoft.UI.Xaml.Media;
using Microsoft.UI.Xaml.Media.Animation;
using Microsoft.UI.Xaml.Media.Imaging;
using Microsoft.Windows.Storage.Pickers;
using Windows.ApplicationModel.DataTransfer;
using Windows.Graphics;
using Windows.System;

namespace MatrixStudio.Gui;

public sealed partial class MainWindow : Window
{
    private const double SideBySideWidth = 780;
    private readonly WorkspaceViewModel model = new();
    private readonly string preferencePath = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData),
        "Matrix Studio", "preferences.json");
    private Preferences preferences = new();
    private LocalText text = new("system");
    private MatrixEditor? editorA, editorB;
    private Expander? expanderB;       // B on the decomposition page
    private TextBox? scalarField;
    private ComboBox? operationPicker;
    private StackPanel? resultPanel;
    private ControlRow? parameters;
    private Button? run, cancel;
    private AppBarButton? loadTool;
    // Outputs of the workspace result (frame only with several outputs) and the selected one, for Ctrl+E.
    private readonly List<(ResultMatrix[] Items, Border? Frame, AppBarButton Export, AppBarButton Latex, CommandBar Tools)> outputViews = [];
    private int selectedOutput;
    // The operation and mode of the workspace result, for its LaTeX header.
    private string resultCode = "";
    private ArithmeticMode resultMode;
    private TextBlock? hint;
    private string estimate = "";   // after "Calculating…": how long a slow calculation with a parameter may take
    private string page = "matrix", operation = "add";
    private bool waitingForCancelled;   // the status bar says a cancelled calculation is still finishing
    private readonly Dictionary<string, string> remembered = new();
    private readonly TransformPageState transformState = new();
    private readonly Transform3DPageState transform3DState = new();
    private readonly HeatmapPageState heatmapState = new();
    // The plot pages are built once and reused, so returning to them keeps the drawing and the view;
    // ApplyPreferences drops them when their text or theme must be rebuilt.
    private TransformPage? transformPage;
    private Transform3DPage? transform3DPage;
    private HeatmapPage? heatmapPage;
    private string scalar = "1", exponent = "2", rows = "3", columns = "3", minimum = "0", maximum = "1", seed = "";
    private string tolerance = "1e-12";
    // v0.5.0 parameters: minor i, j; cofactor expansion direction and number; integer basis vectors (exact mode).
    private string entryRow = "1", entryColumn = "1", expansionIndex = "1";
    private bool expandAlongColumn, integerBasis;
    private ArithmeticMode mode;
    private bool steps, closed, fileDialogActive;

    public MainWindow()
    {
        InitializeComponent();
        string iconPath = Path.Combine(AppContext.BaseDirectory, "Assets", "MatrixStudio.ico");
        if (File.Exists(iconPath))
        {
            AppWindow.SetIcon(iconPath);
            TaskbarIcon.Apply(AppWindow, iconPath);
            TitleIcon.Source = new BitmapImage(new Uri(iconPath));
        }
        if (AppWindowTitleBar.IsCustomizationSupported())
        {
            ExtendsContentIntoTitleBar = true;
            SetTitleBar(TitleRegion);
            AppWindow.TitleBar.ButtonBackgroundColor = Microsoft.UI.Colors.Transparent;
            AppWindow.TitleBar.ButtonInactiveBackgroundColor = Microsoft.UI.Colors.Transparent;
            TitleRegion.Loaded += (_, _) => UpdateTitleInsets();
            TitleRegion.SizeChanged += (_, _) => UpdateTitleInsets();
            AppWindow.Changed += (_, args) => { if (args.DidSizeChange || args.DidPresenterChange) UpdateTitleInsets(); };
        }
        else TitleRegion.Visibility = Visibility.Collapsed;
        try
        {
            preferences = WorkspaceViewModel.ReadPreferences(preferencePath);
            if (preferences.Language is not ("system" or "en" or "zh" or "ja") || preferences.Theme is < 0 or > 2 ||
                preferences.Precision is < 1 or > 17 || preferences.ExactDisplay is < 0 or > 1 ||
                preferences.LatexEnvironment is < 0 or > 1)
                preferences = new();
        }
        catch (Exception exception) when (exception is IOException or UnauthorizedAccessException or ArgumentException or System.Text.Json.JsonException) { }
        var wanted = new RectInt32(preferences.X, preferences.Y, Math.Clamp(preferences.Width, 700, 3000), Math.Clamp(preferences.Height, 540, 2100));
        var available = DisplayArea.GetFromRect(wanted, DisplayAreaFallback.Nearest).WorkArea;
        wanted.Width = Math.Min(available.Width, wanted.Width);
        wanted.Height = Math.Min(available.Height, wanted.Height);
        wanted.X = Math.Clamp(wanted.X, available.X, available.X + available.Width - wanted.Width);
        wanted.Y = Math.Clamp(wanted.Y, available.Y, available.Y + available.Height - wanted.Height);
        AppWindow.MoveAndResize(wanted);

        model.PropertyChanged += (_, args) =>
        {
            UpdateControls();
            if (args.PropertyName == nameof(WorkspaceViewModel.IsFinishingCancelled) && !model.IsFinishingCancelled) CancelledFinished();
        };
        PageScroll.SizeChanged += (_, _) => ResizePlots();
        // Window-wide shortcuts that are not tied to one button. They live on an empty element of their own: the
        // placement mode that hides their ToolTip is inherited, so on a container it would hide every shortcut ToolTip.
        // Each does nothing where its target is absent.
        void Shortcut(VirtualKey key, VirtualKeyModifiers modifiers, Action action)
        {
            var accelerator = StudioVisuals.Shortcut(key, modifiers);
            accelerator.Invoked += (_, args) =>
            {
                args.Handled = true;
                try { action(); } catch (Exception error) { Fail(error); }
            };
            WindowShortcuts.KeyboardAccelerators.Add(accelerator);
        }
        // Alt+1 / Alt+2 / Alt+3 move focus to A, B and the scalar field.
        for (int target = 0; target < 3; target++)
        {
            int which = target;
            Shortcut(VirtualKey.Number1 + which, VirtualKeyModifiers.Menu, () => FocusInput(which));
        }
        // Result commands. The result toolbar is rebuilt with every result and its "Use as" buttons sit in an
        // overflow menu that is not loaded until opened, so these act on the current result here instead.
        Shortcut(VirtualKey.E, VirtualKeyModifiers.Control, ExportResult);
        // Not Ctrl+Shift+A / B: in a focused TextBox (every matrix cell) Ctrl+Shift+A is Select All, and the
        // Bopomofo IME takes Ctrl+Shift combinations (Ctrl+Shift+1 types a full-width "！"). Alt+letter has no
        // meaning in a TextBox and reaches the app through the IME.
        Shortcut(VirtualKey.A, VirtualKeyModifiers.Menu, () => UseResult(model.A));
        Shortcut(VirtualKey.B, VirtualKeyModifiers.Menu, () => UseResult(model.B));
        // Alt+L copies the selected output as LaTeX. No AccessKey in the app uses L (it has none at all), and like
        // Alt+A / B / X it means nothing in a TextBox and passes the Bopomofo and Japanese IMEs.
        Shortcut(VirtualKey.L, VirtualKeyModifiers.Menu, async () =>
        {
            try { await CopyResultLatex(); } catch (Exception error) { Fail(error); }
        });
        Closed += (_, _) =>
        {
            closed = true;
            model.Close();
            try
            {
                Directory.CreateDirectory(Path.GetDirectoryName(preferencePath)!);
                var position = AppWindow.Position;
                var size = AppWindow.Size;
                WorkspaceViewModel.SavePreferences(preferencePath, preferences with
                {
                    X = position.X, Y = position.Y, Width = size.Width, Height = size.Height
                });
            }
            catch (Exception exception) when (exception is IOException or UnauthorizedAccessException or ArgumentException) { }
        };
        ApplyPreferences();
    }

    private void UpdateTitleInsets()
    {
        if (TitleRegion.XamlRoot is not { } root) return;
        var bar = AppWindow.TitleBar;
        TitleIdentity.Margin = new Thickness(16 + bar.LeftInset / root.RasterizationScale, 0,
            16 + bar.RightInset / root.RasterizationScale, 0);
    }

    private string T(string en, string zh, string ja) => text.Get(en, zh, ja);

    private string PageName(string id) => id switch
    {
        "matrix" => T("Matrices", "矩陣工作區", "行列ワークスペース"),
        "vector" => T("Vectors and vector spaces", "向量與向量空間", "ベクトルとベクトル空間"),
        "equation" => T("Linear equations", "線性方程式", "連立一次方程式"),
        "decomposition" => T("Decompositions", "矩陣分解", "行列分解"),
        "transform" => T("2D transform", "2D 變換", "2D 変換"),
        "transform3d" => T("3D transform", "3D 變換", "3D 変換"),
        "heatmap" => T("Heatmap", "熱力圖", "ヒートマップ"),
        "history" => T("History", "計算歷程", "計算履歴"),
        "settings" => T("Settings", "設定", "設定"),
        _ => T("About & licenses", "關於及授權", "アプリとライセンス")
    };

    private void ApplyPreferences()
    {
        text = new(preferences.Language);
        Shell.RequestedTheme = preferences.Theme switch { 1 => ElementTheme.Light, 2 => ElementTheme.Dark, _ => ElementTheme.Default };
        if (ExtendsContentIntoTitleBar)
            AppWindow.TitleBar.PreferredTheme = preferences.Theme switch
            {
                1 => TitleBarTheme.Light,
                2 => TitleBarTheme.Dark,
                _ => TitleBarTheme.UseDefaultAppMode
            };
        transformPage = null;   // built again in the new language and theme
        transform3DPage = null;
        heatmapPage = null;
        Navigation.MenuItems.Clear();
        Navigation.FooterMenuItems.Clear();
        var pages = new (string Id, Symbol Icon)[]
        {
            ("matrix", Symbol.ViewAll), ("vector", Symbol.Directions), ("equation", Symbol.Calculator),
            ("decomposition", Symbol.FourBars), ("transform", Symbol.Rotate), ("transform3d", Symbol.Globe), ("heatmap", Symbol.Pictures),
            ("history", Symbol.Clock), ("settings", Symbol.Setting), ("about", Symbol.Help)
        };
        for (int index = 0; index < pages.Length; index++)
        {
            var (id, icon) = pages[index];
            var item = new NavigationViewItem { Tag = id, Content = PageName(id), Icon = new SymbolIcon(icon) };
            AutomationProperties.SetAutomationId(item, $"page-{id}");
            // Ctrl+1 … Ctrl+9 and Ctrl+0 (the tenth, About) in pane order. Handled here so the item is selected rather than invoked.
            var go = StudioVisuals.Shortcut(index < 9 ? VirtualKey.Number1 + index : VirtualKey.Number0, VirtualKeyModifiers.Control);
            go.Invoked += (_, args) => { args.Handled = true; Navigation.SelectedItem = item; };
            item.KeyboardAccelerators.Add(go);
            (id is "settings" or "about" ? Navigation.FooterMenuItems : Navigation.MenuItems).Add(item);
        }
        SelectCurrentPage();
        Render();
    }

    private void SelectCurrentPage() => Navigation.SelectedItem = Navigation.MenuItems.Concat(Navigation.FooterMenuItems)
        .OfType<NavigationViewItem>().Single(item => (string)item.Tag == page);

    private void ChangePage(NavigationView sender, NavigationViewSelectionChangedEventArgs args)
    {
        if (args.SelectedItem is not NavigationViewItem { Tag: string id } || id == page) return;
        if (Operations(page).Contains(operation)) remembered[page] = operation;
        page = id;
        operation = remembered.GetValueOrDefault(id) ?? Operations(id).FirstOrDefault() ?? operation;
        Status.IsOpen = false;
        Render();
        PageScroll.ChangeView(null, 0, null, disableAnimation: true);   // jump to the top, no scroll animation
    }

    private static string[] Operations(string id) => id switch
    {
        "matrix" => [.. MatrixEngine.BasicOperations, .. MatrixEngine.GeneratorOperations],
        "vector" => MatrixEngine.VectorOperations,
        "equation" => MatrixEngine.EquationOperations,
        "decomposition" => MatrixEngine.DecompositionOperations,
        _ => []
    };

    private Button Command(string label, Action action, string? id = null)
    {
        var button = new Button { Content = label };
        if (id is not null) AutomationProperties.SetAutomationId(button, id);
        button.Click += (_, _) => { try { action(); } catch (Exception e) { Fail(e); } };
        return button;
    }

    private Button AsyncCommand(string label, Func<Task> action, string? id = null)
    {
        var button = new Button { Content = label };
        if (id is not null) AutomationProperties.SetAutomationId(button, id);
        button.Click += async (_, _) => { try { await action(); } catch (Exception e) { Fail(e); } };
        return button;
    }

    private static ControlRow Row() => new();
    private static StackPanel Column() => new() { Spacing = 8 };
    private static TextBlock Label(string value) => new() { Text = value, TextWrapping = TextWrapping.Wrap };

    private AppBarButton Tool(string label, Symbol icon, Func<Task> action, string? id = null, KeyboardAccelerator? shortcut = null)
    {
        var button = StudioVisuals.Tool(label, icon, id, shortcut);
        button.Click += async (_, _) => { try { await action(); } catch (Exception error) { Fail(error); } };
        return button;
    }

    private string PageDescription() => page switch
    {
        "matrix" => T("Edit operands and evaluate matrix operations.", "編輯矩陣、選擇運算並檢視結果。", "行列を編集し、演算を選んで結果を確認します。"),
        "vector" => T("Compute with vectors, or study a set of vectors: subspaces, independence, bases and coordinates.",
            "計算向量，或分析一組向量的子空間、線性獨立、基底與座標。",
            "ベクトルの計算や、ベクトルの組の部分空間・一次独立・基底・座標を調べます。"),
        "equation" => T("Solve AX = B and inspect the solution and residual.", "求解 AX = B，檢視解與殘差。", "AX = B を解き、解と残差を確認します。"),
        "decomposition" => T("Factor a matrix and inspect its individual factors.", "分解矩陣，逐一檢視各個因子。", "行列を分解し、各因子を確認します。"),
        "transform" => T("See how a 2 × 2 or 3 × 3 matrix moves the plane, its basis vectors, and a shape.", "觀察 2 × 2 或 3 × 3 矩陣如何變換平面、基底向量與圖形。", "2 × 2 または 3 × 3 の行列が平面、基底ベクトル、図形をどう変換するかを確認します。"),
        "transform3d" => T("See how a 3 × 3 or 4 × 4 matrix moves space, its basis vectors, the unit cube, and a solid.",
            "觀察 3 × 3 或 4 × 4 矩陣如何變換空間、基底向量、單位立方體與立體。",
            "3 × 3 または 4 × 4 の行列が空間、基底ベクトル、単位立方体、立体をどう変換するかを確認します。"),
        "heatmap" => T("Color each entry of a workspace matrix or a result by its value.", "依數值為工作區矩陣或運算結果的每個元素上色。", "作業用の行列や計算結果の各要素を値で色分けします。"),
        "history" => T("Review calculations from this session.", "查看這次開啟程式後的運算結果。", "このセッションの計算結果を確認します。"),
        "settings" => T("Set the interface language, appearance, and numeric display.", "設定介面語言、主題與數值顯示。", "言語、外観、数値表示を設定します。"),
        _ => T("Version, components, and license notices.", "版本、使用元件與授權聲明。", "バージョン、コンポーネント、ライセンス情報。")
    };

    private void Render()
    {
        Heading.Text = PageName(page);
        Description.Text = PageDescription();
        // A page switch replaces the old page with the new one in a single frame, with no entrance transition:
        // any fade starts from a transparent page, which on the light canvas reads as a white flash. Every page,
        // the 2D plot and the heatmap included, is complete in its first frame, so there is nothing to hide.
        ContentPanel.Children.Clear();
        run = cancel = null;
        loadTool = null;
        hint = null;
        editorA = editorB = null;
        expanderB = null;
        scalarField = null;
        resultPanel = null;
        switch (page)
        {
            case "settings": RenderSettings(); return;
            case "about": RenderAbout(); return;
            case "history": RenderHistory(); return;
            case "transform":
                transformPage ??= new TransformPage(transformState, text, LocalizeMessage, ErrorText);
                transformPage.PlotHeight = PlotHeight();
                ContentPanel.Children.Add(transformPage);
                return;
            case "transform3d":
                transform3DPage ??= new Transform3DPage(transform3DState, text, LocalizeMessage, ErrorText);
                transform3DPage.PlotHeight = PlotHeight();
                ContentPanel.Children.Add(transform3DPage);
                return;
            case "heatmap":
                heatmapPage ??= new HeatmapPage(model, heatmapState, text, OutputName);
                heatmapPage.PlotHeight = PlotHeight();
                ContentPanel.Children.Add(heatmapPage);
                return;
        }
        var toolbar = StudioVisuals.Toolbar();
        toolbar.HorizontalAlignment = HorizontalAlignment.Right;
        loadTool = Tool(T("Load workspace", "載入工作區", "ワークスペースを開く"), Symbol.OpenFile, LoadWorkspace, "workspace-load",
            StudioVisuals.Shortcut(VirtualKey.O, VirtualKeyModifiers.Control));
        toolbar.PrimaryCommands.Add(loadTool);
        toolbar.PrimaryCommands.Add(Tool(T("Save workspace", "儲存工作區", "ワークスペースを保存"), Symbol.Save, SaveWorkspace, "workspace-save",
            StudioVisuals.Shortcut(VirtualKey.S, VirtualKeyModifiers.Control)));
        toolbar.PrimaryCommands.Add(Tool(T("Swap A / B", "交換 A／B", "A / B を交換"), Symbol.Switch, () =>
        {
            model.Swap();
            editorA?.Refresh();
            editorB?.Refresh();
            return Task.CompletedTask;
        }, "workspace-swap", StudioVisuals.Shortcut(VirtualKey.X, VirtualKeyModifiers.Menu)));   // not Ctrl+Shift+X: see the constructor

        var optionsCard = Column();
        var options = Row();
        var codes = Operations(page);
        if (!codes.Contains(operation)) operation = codes[0];
        operationPicker = new ComboBox { Header = T("Operation", "運算", "演算"), MinWidth = 188, ItemsSource = codes.Select(text.Operation).ToArray() };
        AutomationProperties.SetAutomationId(operationPicker, "operation");
        operationPicker.SelectedIndex = Array.IndexOf(codes, operation);
        operationPicker.SelectionChanged += (_, _) =>
        {
            if (operationPicker.SelectedIndex < 0) return;
            operation = codes[operationPicker.SelectedIndex];
            RenderParameters();
            UpdateControls();
        };
        options.Children.Add(operationPicker);
        var arithmetic = Choice(T("Arithmetic", "運算模式", "計算モード"),
            [T("Floating point", "浮點數", "浮動小数点"), T("Exact fractions", "精確分數", "厳密な分数")], (int)mode,
            index =>
            {
                mode = (ArithmeticMode)index;
                RenderParameters();   // the integer-basis check box is for exact mode only
                UpdateControls();
                editorA?.Reinterpret();   // pi is fine in floating point but not exact: re-mark the cells
                editorB?.Reinterpret();
            }, "arithmetic");
        // Ctrl+M toggles the mode; handled here so the accelerator does not open the drop-down.
        var toggleMode = StudioVisuals.Shortcut(VirtualKey.M, VirtualKeyModifiers.Control);
        toggleMode.Invoked += (_, args) =>
        {
            args.Handled = true;
            if (arithmetic.IsEnabled && !arithmetic.IsDropDownOpen) arithmetic.SelectedIndex = 1 - arithmetic.SelectedIndex;
        };
        arithmetic.KeyboardAccelerators.Add(toggleMode);
        options.Children.Add(arithmetic);
        var stepCheck = new CheckBox { Content = T("Show steps", "顯示步驟", "途中式を表示"), IsChecked = steps, VerticalAlignment = VerticalAlignment.Bottom };
        AutomationProperties.SetAutomationId(stepCheck, "show-steps");
        stepCheck.Click += (_, _) => steps = stepCheck.IsChecked == true;
        options.Children.Add(stepCheck);
        run = AsyncCommand(T("Calculate", "計算", "計算"), Calculate, "calculate");
        run.Style = (Style)Application.Current.Resources["AccentButtonStyle"];
        run.VerticalAlignment = VerticalAlignment.Bottom;
        // A disabled button disables its accelerators, so both keys follow the button's state.
        run.KeyboardAccelerators.Add(StudioVisuals.Shortcut(VirtualKey.Enter, VirtualKeyModifiers.Control));
        run.KeyboardAccelerators.Add(StudioVisuals.Shortcut(VirtualKey.F5));
        options.Children.Add(run);
        cancel = Command(T("Cancel", "取消", "キャンセル"), model.Cancel, "cancel");
        cancel.KeyboardAccelerators.Add(StudioVisuals.Shortcut(VirtualKey.Escape));   // only enabled while calculating
        cancel.VerticalAlignment = VerticalAlignment.Bottom;
        options.Children.Add(cancel);
        var operationBar = new Grid { ColumnSpacing = 12 };
        operationBar.ColumnDefinitions.Add(new ColumnDefinition());
        operationBar.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        operationBar.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        operationBar.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        StudioVisuals.Place(operationBar, toolbar, 0, 0);
        StudioVisuals.Place(operationBar, options, 1, 0);
        operationBar.SizeChanged += (_, args) =>
        {
            bool compact = args.NewSize.Width < 760;
            Grid.SetColumn(toolbar, compact ? 0 : 1);
            Grid.SetRow(options, compact ? 1 : 0);
            toolbar.VerticalAlignment = compact ? VerticalAlignment.Top : VerticalAlignment.Bottom;
        };
        optionsCard.Children.Add(operationBar);
        parameters = Row();
        optionsCard.Children.Add(parameters);
        hint = StudioVisuals.Caption("");
        AutomationProperties.SetAutomationId(hint, "operation-hint");
        optionsCard.Children.Add(hint);
        ContentPanel.Children.Add(StudioVisuals.Surface(optionsCard));

        var inputs = new Grid();
        inputs.ColumnDefinitions.Add(new ColumnDefinition());
        inputs.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(0) });
        inputs.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        inputs.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        // The titles follow the operation (RenderParameters updates them); the page decides the rest.
        var (inputA, inputB) = OperationText.EditorTitles(page, operation, text);
        editorA = new MatrixEditor(inputA, "A", model.A, text, Fail, UpdateControls,
            item => _ = Import(item), item => _ = ExportInput(item), item => _ = CopyInputLatex(item),
            () => mode, () => preferences.Precision, LocalizeMessage);
        editorB = new MatrixEditor(inputB, "B", model.B, text, Fail, UpdateControls,
            item => _ = Import(item), item => _ = ExportInput(item), item => _ = CopyInputLatex(item),
            () => mode, () => preferences.Precision, LocalizeMessage);
        var left = StudioVisuals.Surface(editorA);
        expanderB = page == "decomposition"
            ? new Expander
            {
                Header = inputB, Content = editorB,
                HorizontalAlignment = HorizontalAlignment.Stretch,
                HorizontalContentAlignment = HorizontalAlignment.Stretch
            }
            : null;
        FrameworkElement right = expanderB ?? (FrameworkElement)StudioVisuals.Surface(editorB);
        Grid.SetRow(right, 1);
        inputs.RowSpacing = 12;
        inputs.SizeChanged += (_, args) =>
        {
            bool sideBySide = page != "decomposition" && args.NewSize.Width >= SideBySideWidth;
            if (sideBySide == (Grid.GetColumn(right) == 1)) return;
            inputs.ColumnDefinitions[0].Width = new GridLength(sideBySide && page == "equation" ? 1.35 : 1, GridUnitType.Star);
            inputs.ColumnDefinitions[1].Width = sideBySide ? new GridLength(1, GridUnitType.Star) : new GridLength(0);
            inputs.ColumnSpacing = sideBySide ? 12 : 0;
            inputs.RowSpacing = sideBySide ? 0 : 12;
            Grid.SetColumn(right, sideBySide ? 1 : 0);
            Grid.SetRow(right, sideBySide ? 0 : 1);
        };
        inputs.Children.Add(left);
        inputs.Children.Add(right);
        ContentPanel.Children.Add(inputs);
        resultPanel = Column();
        ContentPanel.Children.Add(StudioVisuals.Surface(resultPanel));
        RenderParameters();
        UpdateControls();
        RenderResult();
    }

    /// <summary>Plot height that keeps a visualizer page within the visible area below the page heading.</summary>
    private double PlotHeight() => PageScroll.ActualHeight > 0 ? PageScroll.ActualHeight - 230 : 480;

    private void ResizePlots()
    {
        foreach (var child in ContentPanel.Children)
        {
            if (child is TransformPage transform) transform.PlotHeight = PlotHeight();
            else if (child is Transform3DPage transform3D) transform3D.PlotHeight = PlotHeight();
            else if (child is HeatmapPage heatmap) heatmap.PlotHeight = PlotHeight();
        }
    }

    private ComboBox Choice(string title, string[] choices, int selected, Action<int> action, string? id = null)
    {
        var box = new ComboBox { Header = title, ItemsSource = choices, SelectedIndex = selected, MinWidth = 140 };
        if (id is not null) AutomationProperties.SetAutomationId(box, id);
        box.SelectionChanged += (_, _) => { if (box.SelectedIndex >= 0) action(box.SelectedIndex); };
        return box;
    }

    private TextBox Field(string title, string value, Action<string> change)
    {
        var box = new TextBox { Header = title, Text = value, Width = 106, MaxLength = 260 };
        box.TextChanged += (_, _) => change(box.Text);
        return box;
    }

    private static TextBox Identified(TextBox box, string id)
    {
        AutomationProperties.SetAutomationId(box, id);
        return box;
    }

    private void RenderParameters()
    {
        if (parameters is null) return;
        parameters.Children.Clear();
        scalarField = null;
        if (OperationText.UsesScalar(operation))
        {
            scalarField = Field(operation == "substitute" ? T("Value", "代入值", "代入する値") : T("Scalar", "純量", "スカラー"), scalar, v => { scalar = v; UpdateControls(); });
            AutomationProperties.SetAutomationId(scalarField, "scalar");
            ToolTipService.SetToolTip(scalarField, T("A number or an expression such as 2pi or 1/3", "數值或運算式，例如 2pi、1/3", "数値または式（例：2pi、1/3）"));
            parameters.Children.Add(scalarField);
        }
        if (operation == "power")
            parameters.Children.Add(Field(T("Exponent", "指數", "指数"), exponent, v => exponent = v));
        if (MatrixEngine.GeneratorOperations.Contains(operation))
        {
            parameters.Children.Add(Field(T("Rows", "列數", "行数"), rows, v => rows = v));
            parameters.Children.Add(Field(T("Columns", "行數", "列数"), columns, v => columns = v));
        }
        if (operation is "random" or "symmetric" or "upper" or "lower")
        {
            parameters.Children.Add(Field(T("Minimum", "最小值", "最小値"), minimum, v => minimum = v));
            parameters.Children.Add(Field(T("Maximum", "最大值", "最大値"), maximum, v => maximum = v));
            parameters.Children.Add(Field(T("Seed", "亂數種子", "シード"), seed, v => seed = v));
        }
        if (OperationText.UsesEntry(operation))
        {
            // Japanese reads row as 行 and column as 列, the reverse of Traditional Chinese.
            parameters.Children.Add(Identified(Field(T("Row i", "第 i 列", "第 i 行"), entryRow, v => { entryRow = v; UpdateControls(); }), "minor-row"));
            parameters.Children.Add(Identified(Field(T("Column j", "第 j 行", "第 j 列"), entryColumn, v => { entryColumn = v; UpdateControls(); }), "minor-column"));
        }
        if (OperationText.UsesExpansion(operation))
        {
            parameters.Children.Add(Choice(T("Expand along", "展開方向", "展開する向き"),
                [T("Row", "列", "行"), T("Column", "行", "列")], expandAlongColumn ? 1 : 0,
                index => expandAlongColumn = index == 1, "expansion-direction"));
            parameters.Children.Add(Identified(Field(T("Number", "編號", "番号"), expansionIndex, v => { expansionIndex = v; UpdateControls(); }), "expansion-index"));
        }
        if (OperationText.ShowsIntegerBasis(operation, mode))
        {
            var integer = new CheckBox
            {
                Content = T("Integer basis vectors", "基底化為整數向量", "基底を整数ベクトルにする"), IsChecked = integerBasis,
                VerticalAlignment = VerticalAlignment.Bottom
            };
            ToolTipService.SetToolTip(integer, T("Scale each basis vector to integers with no common factor.",
                "將每個基底向量縮放成沒有公因數的整數向量。", "各基底ベクトルを公約数のない整数ベクトルに拡大・縮小します。"));
            AutomationProperties.SetAutomationId(integer, "integer-basis");
            integer.Click += (_, _) => integerBasis = integer.IsChecked == true;
            parameters.Children.Add(integer);
        }
        if (OperationText.UsesTolerance(operation))
            parameters.Children.Add(Identified(Field(T("Tolerance", "相對容差", "許容誤差"), tolerance, v => tolerance = v), "tolerance"));
        if (editorA is not null && editorB is not null)
        {
            var (titleA, titleB) = OperationText.EditorTitles(page, operation, text);
            editorA.Title = titleA;
            editorB.Title = titleB;
        }
        parameters.Visibility = parameters.Children.Count == 0 ? Visibility.Collapsed : Visibility.Visible;
    }

    private void UpdateControls()
    {
        if (run is null || cancel is null || hint is null) return;
        var a = model.A;
        var b = model.B;
        string? invalid = null;
        if (OperationText.ModeProblem(operation, mode, text) is { } wrongMode)
            invalid = wrongMode;
        else if (OperationText.UsesScalar(operation) && ExpressionText.ScalarProblem(scalar, mode, text, LocalizeMessage) is { } wrongScalar)
            invalid = wrongScalar;
        else if ((operation is "add" or "subtract" or "hadamard") && (a.Rows != b.Rows || a.Columns != b.Columns))
            invalid = T("A and B must have matching dimensions.", "A 和 B 的維度必須相同。", "A と B のサイズをそろえてください。");
        else if (operation == "multiply" && a.Columns != b.Rows)
            invalid = T("A columns must equal B rows.", "A 的行數必須等於 B 的列數。", "A の列数と B の行数をそろえてください。");
        else if (operation is "solve" or "least-squares" && a.Rows != b.Rows)
            invalid = T("A and B must have the same row count.", "A 和 B 的列數必須相同。", "A と B の行数をそろえてください。");
        // Exact LU (v0.5.0) takes any m × n matrix; floating-point LU stays square.
        else if ((operation is "inverse" or "power" or "eigen" or "char-poly" or "cholesky" or "ldlt" or "orth-diag" or "trace" or "determinant" ||
                  OperationText.NeedsV070(operation) || operation == "lu" && mode == ArithmeticMode.Float) && a.Rows != a.Columns)
            invalid = T("A must be square.", "A 必須為方陣。", "A は正方行列である必要があります。");
        else if (OperationText.Problem(operation, a.Rows, a.Columns, b.Rows, b.Columns, entryRow, entryColumn, expansionIndex, text) is { } problem)
            invalid = problem;
        else if (OperationText.SizeProblem(operation, mode, a.Rows, text, a.Columns) is { } tooLarge)
            invalid = tooLarge;
        else if (page == "vector" && operation != "orthogonalize" && !OperationText.IsNew(operation))
        {
            bool useB = MatrixEngine.RequiresB(operation);
            if (a.Rows > 1 && a.Columns > 1 || useB && b.Rows > 1 && b.Columns > 1)
                invalid = T("Use a single row or column for each vector.", "每個向量請使用單列或單行。", "各ベクトルは 1 行または 1 列で入力してください。");
            else if (operation == "cross" && (a.Rows * a.Columns != 3 || b.Rows * b.Columns != 3))
                invalid = T("Cross product requires two vectors of length 3.", "叉積需要兩個三維向量。", "外積には 3 次元のベクトルが二つ必要です。");
            else if (useB && operation != "outer" && a.Rows * a.Columns != b.Rows * b.Columns)
                invalid = T("Both vectors must have the same length.", "兩個向量長度必須相同。", "ベクトルの長さをそろえてください。");
        }
        string explanation = OperationText.OrthogonalHint(operation, mode, text) ?? operation switch
        {
            "cholesky" => T("A must be symmetric positive definite. A = LLᵀ.", "A 須為對稱正定矩陣。A = LLᵀ。", "A には対称正定値行列を指定してください。A = LLᵀ。"),
            "lu" => "PA = LU",
            "qr" => "A = QR",
            "svd" => "A = UΣVᵀ",
            "eigen" when mode == ArithmeticMode.Exact => T("p(λ) = det(λI − A); when A is diagonalizable, A = PDP⁻¹.",
                "p(λ) = det(λI − A)；可對角化時 A = PDP⁻¹。", "p(λ) = det(λI − A)。対角化可能なら A = PDP⁻¹。"),
            "eigen" => "AV = VΛ",
            "char-poly" => "p(λ) = det(λI − A)",
            "least-squares" => T("Returns the minimum-norm least-squares solution.", "傳回最小範數的最小平方解。", "最小ノルムの最小二乗解を返します。"),
            "cramer" => T("Only for a square A with det(A) ≠ 0; for teaching. Solve AX = B handles every case.",
                "僅適用於 det(A) ≠ 0 的方陣，教學用途；一般情況請用「求解 AX = B」。",
                "det(A) ≠ 0 の正方行列のみ。学習用です。一般には「AX = B を解く」を使ってください。"),
            _ => OperationText.Hint(operation, text) ?? ""
        };
        // v0.9.0: the parameter found in the inputs, or why it stops the calculation.
        if (invalid is null && OperationText.ParameterHint(operation, mode, a.Cells, b.Cells, scalar, text) is { } parameter)
        {
            if (parameter.Stops) invalid = parameter.Text;
            else explanation = explanation.Length == 0 ? parameter.Text : explanation + Environment.NewLine + parameter.Text;
        }
        hint.Text = model.IsBusy ? T("Calculating…", "運算中…", "計算中…") + estimate
            : model.IsFinishingCancelled ? FinishingText()
            : invalid ?? explanation;
        hint.Visibility = hint.Text.Length == 0 ? Visibility.Collapsed : Visibility.Visible;
        run.IsEnabled = model.CanCalculate && invalid is null;
        cancel.IsEnabled = model.IsBusy;
        cancel.Visibility = model.IsBusy ? Visibility.Visible : Visibility.Collapsed;
        // Loading replaces A, B and the result, which conflicts with a running calculation.
        if (loadTool is not null) loadTool.IsEnabled = !model.IsBusy;
    }

    private async Task Calculate()
    {
        bool usesTolerance = OperationText.UsesTolerance(operation);
        var request = new CalculationRequest
        {
            Operation = operation, Mode = mode,
            A = MatrixEngine.RequiresA(operation) ? Snapshot(model.A) : [],
            B = MatrixEngine.RequiresB(operation) ? Snapshot(model.B) : [],
            ShowSteps = steps,
            Precision = preferences.Precision,
            Tolerance = mode == ArithmeticMode.Float && usesTolerance ? ParseDouble(tolerance) : 1e-12
        };
        if (OperationText.UsesScalar(operation)) request.Scalar = scalar;
        if (operation == "power") request.Exponent = ParseInt(exponent);
        if (OperationText.UsesEntry(operation))
        {
            request.MinorRow = ParseInt(entryRow);
            request.MinorColumn = ParseInt(entryColumn);
        }
        if (OperationText.UsesExpansion(operation))
        {
            request.ExpandAlongColumn = expandAlongColumn;
            request.ExpansionIndex = ParseInt(expansionIndex);
        }
        request.IntegerBasis = OperationText.ShowsIntegerBasis(operation, mode) && integerBasis;
        if (MatrixEngine.GeneratorOperations.Contains(operation))
        {
            request.Rows = ParseInt(rows);
            request.Columns = ParseInt(columns);
            if (operation is "random" or "symmetric" or "upper" or "lower")
            {
                request.Minimum = ParseDouble(minimum);
                request.Maximum = ParseDouble(maximum);
                if (seed.Length != 0) request.Seed = ParseInt(seed);
            }
        }
        Status.IsOpen = false;
        try
        {
            var calculation = model.CalculateAsync(request);
            _ = EstimateAsync(request, calculation);
            await calculation;
            if (!closed)
            {
                if (page == "history") Render();
                else RenderResult(animate: true);
            }
        }
        catch (OperationCanceledException)
        {
            if (closed) return;
            waitingForCancelled = model.IsFinishingCancelled;
            Message(waitingForCancelled
                ? T("Calculation cancelled. ", "運算已取消。", "計算をキャンセルしました。") + FinishingText()
                : T("Calculation cancelled.", "運算已取消。", "計算をキャンセルしました。"), InfoBarSeverity.Informational);
        }
        catch (ArgumentException error) when (OperationText.IsNotice(error))
        {
            Message(LocalizeMessage(error.Message), InfoBarSeverity.Informational);
        }
    }

    /// <summary>
    /// Says how long a calculation with a parameter may take, as the CLI does: only when it is not done after two seconds
    /// and the estimate is three seconds or more.
    /// </summary>
    private async Task EstimateAsync(CalculationRequest request, Task calculation)
    {
        await Task.WhenAny(calculation, Task.Delay(2000));
        if (calculation.IsCompleted) return;
        double? seconds = await Task.Run(() => MatrixEngine.EstimateParameterSeconds(request));
        if (calculation.IsCompleted || closed || seconds is not >= 3) return;
        long rounded = (long)Math.Round(seconds.Value);
        estimate = T($" (estimated: about {rounded} s)", $"（預估約 {rounded} 秒）", $"（推定 約 {rounded} 秒）");
        UpdateControls();
        await Task.WhenAny(calculation);   // ends without throwing; Calculate reports the outcome
        estimate = "";
    }

    private string FinishingText() => T(
        "The previous calculation is still finishing in the background; Calculate is available again when it ends.",
        "上一個運算仍在背景結束中，結束後即可再次計算。",
        "前の計算がバックグラウンドで終了処理中です。終了すると再び計算できます。");

    /// <summary>Called when a cancelled calculation has finished in the background.</summary>
    private void CancelledFinished()
    {
        if (!waitingForCancelled || closed) return;
        waitingForCancelled = false;
        if (Status.IsOpen && Status.Severity == InfoBarSeverity.Informational)
            Message(T("The cancelled calculation has ended. You can calculate again.", "背景運算已結束，可以再次計算。", "キャンセルした計算が終了しました。再び計算できます。"), InfoBarSeverity.Informational);
    }

    private static string[][] Snapshot(MatrixEditorModel editor) => editor.Cells.Select(row => (string[])row.Clone()).ToArray();
    private static double ParseDouble(string value) => double.Parse(value, NumberStyles.Float, CultureInfo.InvariantCulture);
    private static int ParseInt(string value) => int.Parse(value, NumberStyles.Integer, CultureInfo.InvariantCulture);

    private void RenderResult(bool animate = false)
    {
        if (resultPanel is null) return;
        resultPanel.Children.Clear();
        resultPanel.Children.Add(StudioVisuals.Section(T("Result", "運算結果", "計算結果")));
        if (model.Result is not { } result)
        {
            resultPanel.Children.Add(StudioVisuals.Caption(T("Choose an operation and select Calculate.", "選擇運算後，按下「計算」。", "演算を選び、「計算」を押してください。")));
            return;
        }
        var details = Column();
        if (animate) details.Transitions = new TransitionCollection { new EntranceThemeTransition { FromVerticalOffset = 8 } };
        resultPanel.Children.Add(details);
        RenderResultInto(details, result, model.History[0].Operation, model.Statistics, true, model.History[0].Request);
    }

    private Grid StatisticsGrid(CalculationStatistics statistics)
    {
        var grid = new Grid { ColumnSpacing = 16, RowSpacing = 2 };
        AutomationProperties.SetAutomationId(grid, "result-statistics");
        AutomationProperties.SetName(grid, T("Calculation statistics", "運算統計", "計算の統計"));
        grid.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        grid.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        var lines = statistics.Describe(text);
        for (int row = 0; row < lines.Count; row++)
        {
            grid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
            var label = StudioVisuals.Caption(lines[row].Label);
            var value = StudioVisuals.Caption(lines[row].Value);
            value.IsTextSelectionEnabled = true;
            StudioVisuals.Place(grid, label, row, 0);
            StudioVisuals.Place(grid, value, row, 1);
        }
        return grid;
    }

    private void RenderResultInto(StackPanel panel, CalculationResult result, string resultOperation,
        CalculationStatistics? statistics, bool workspace, CalculationRequest request)
    {
        if (workspace) panel.Children.Add(StudioVisuals.Caption(text.Operation(resultOperation)));
        if (statistics is not null) panel.Children.Add(StatisticsGrid(statistics));
        if (result.Status != "")
        {
            var status = Label(OperationText.Status(result.Status, text));
            AutomationProperties.SetAutomationId(status, workspace ? "result-status" : "history-status");
            panel.Children.Add(status);
        }
        foreach (string note in OperationText.EmptyBases(resultOperation, result, text)) panel.Children.Add(Label(note));
        if (statistics is null && result.RelativeResidual is double residual)
            panel.Children.Add(Label($"{T("Relative residual", "相對殘差", "相対残差")} = {residual:G4}"));
        string? parameter = result.Parameters is [var found, ..] ? found : null;
        // The heading of the cases names the parameter too.
        if (parameter is not null && result.Cases is null && resultOperation != "substitute")
        {
            var note = StudioVisuals.Caption(T($"Parameter: {parameter}", $"參數：{parameter}", $"パラメーター：{parameter}"));
            AutomationProperties.SetAutomationId(note, "result-parameter");
            panel.Children.Add(note);
        }
        foreach (string warning in result.Warnings)
            panel.Children.Add(new InfoBar
            {
                IsOpen = true, Severity = OperationText.IsRemark(warning) ? InfoBarSeverity.Informational : InfoBarSeverity.Warning,
                Message = LocalizeMessage(warning)
            });
        if (workspace)
        {
            outputViews.Clear();
            selectedOutput = 0;
            resultCode = resultOperation;
            resultMode = statistics?.Mode ?? mode;
        }
        AddOutputs(panel, result.Outputs, 0, result, resultOperation, statistics, workspace, request);
        // v0.9.0: the outputs of the cases follow those that hold for every value, numbered on.
        if (OperationText.CaseTable(result, resultOperation, text) is { } cases) AddCaseTable(panel, cases, result, resultOperation, request);
        else if (result.Cases is not null)
        {
            panel.Children.Add(CasesHeading(result, resultOperation, request));
            int nextOutput = result.Outputs.Length;
            for (int index = 0; index < result.Cases.Length; index++)
            {
                var item = result.Cases[index];
                var block = CaseHeading(parameter!, item, index + 1);
                panel.Children.Add(new Border { Child = block, Style = StudioVisuals.Style("StudioCaseStyle") });
                AddOutputs(block, item.Outputs, nextOutput, result, resultOperation, statistics, workspace, request);
                nextOutput += item.Outputs.Length;
            }
        }
        if (workspace && outputViews.Count > 0) SelectOutput(0);
        AddSteps(panel, result, resultOperation);
        if (result.Outputs.Length == 0 && result.Cases is null)
            panel.Children.Add(AsyncCommand(T("Export report", "匯出報告", "レポートを保存"), () => SaveReport(result, request)));
    }

    /// <summary>The first output that can be used as A or B (Alt+A, Alt+B); v0.9.0: also one of a case, unless the cases are a table.</summary>
    private ResultMatrix? FirstReusable(CalculationResult result, string code)
    {
        var cases = OperationText.CaseTable(result, code, text) is null ? result.Cases ?? [] : [];
        return result.Outputs.Concat(cases.SelectMany(item => item.Outputs)).FirstOrDefault(output => output.CanReuse);
    }

    /// <summary>
    /// Some outputs of a result, side by side where they fit: all of them, or those of one case (v0.9.0).
    /// nextOutput is the number of outputs of the result shown before them.
    /// </summary>
    private void AddOutputs(StackPanel parent, ResultMatrix[] group, int nextOutput, CalculationResult result, string resultOperation,
        CalculationStatistics? statistics, bool workspace, CalculationRequest request)
    {
        if (group.Length == 0) return;
        var outputMode = statistics?.Mode ?? mode;
        string? parameter = result.Parameters?.FirstOrDefault();
        var firstReusable = FirstReusable(result, resultOperation);
        // v0.7.0: jordan shows λ, alg, geo and blocks as one table; a quadratic form its standard form before Δ. These
        // and the formulas of Aᵏ and eᴬ take the full width.
        ResultMatrix[] table = resultOperation == "jordan" ? OperationText.EigenvalueColumns(result) : [];
        var standardForm = OperationText.StandardFormSource(result);
        int outputCount = result.Outputs.Length + (result.Cases?.Sum(item => item.Outputs.Length) ?? 0);
        var outputs = new Grid { ColumnSpacing = 12, RowSpacing = 12 };
        parent.Children.Add(outputs);
        var wide = new HashSet<UIElement>();
        void AddOutput(FrameworkElement view, bool fullWidth)
        {
            if (fullWidth) wide.Add(view);
            outputs.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
            StudioVisuals.Place(outputs, view, outputs.Children.Count, 0);
        }
        foreach (var item in group)
        {
            int outputIndex = nextOutput++;
            bool eigenvalues = table.Contains(item);
            if (eigenvalues && item != table[0]) continue;   // a column of the table already shown
            if (standardForm is not null && item.Name == "Δ") AddOutput(StandardFormBlock(standardForm, outputMode), true);
            ResultMatrix[] items = eigenvalues ? table : [item];
            bool formula = MatrixFiles.IsFormulaOutput(item);
            var block = Column();
            // With several workspace outputs, the one last clicked or focused is the selected output (Ctrl+E exports
            // it); a frame marks it.
            Border? frame = null;
            if (workspace && outputCount > Math.Max(1, table.Length))
            {
                frame = new Border { Child = block, Style = StudioVisuals.Style("StudioOutputStyle") };
                int index = outputViews.Count;
                frame.AddHandler(UIElement.PointerPressedEvent, new PointerEventHandler((_, _) => SelectOutput(index)), true);
                frame.GotFocus += (_, _) => SelectOutput(index);
            }
            AddOutput((FrameworkElement?)frame ?? block, formula || eigenvalues);
            bool scalarResult = MatrixEngine.IsScalarOutput(resultOperation, item);
            // v0.6.0: p(λ) and qₖ(λ) are shown as polynomials, named without a size.
            bool polynomial = MatrixFiles.IsPolynomialOutput(item);
            // An eigenspace Eₖ is named with its λ (the k-th cell of the output λ); v0.7.0: so are Gₖ, Nₖ, Xₖ and Yₖ.
            string name = eigenvalues ? T("Eigenvalues and Jordan blocks", "特徵值與 Jordan 區塊", "固有値とジョルダン細胞")
                : OperationText.OutputTitle(item, resultOperation, text, OperationText.EigenvalueOf(result, item.Name, text), outputMode);
            // A named scalar (rank, det(A), M[i,j], …) shows its name; a plain scalar result says "Scalar".
            var caption = StudioVisuals.Caption(scalarResult
                ? item.Name == "result" ? T("Scalar", "純量", "スカラー") : name
                : polynomial || formula || eigenvalues ? name : name + $"   {item.Cells.Length} × {item.Cells[0].Length}");
            caption.VerticalAlignment = VerticalAlignment.Center;
            var toolbar = StudioVisuals.Toolbar();
            AutomationProperties.SetAutomationId(toolbar, $"result-tools-{outputIndex + 1}");
            toolbar.Content = caption;
            bool large = !scalarResult && ResultPresentation.IsLarge(item.Cells);
            toolbar.PrimaryCommands.Add(Tool(T("Copy", "複製", "コピー"), Symbol.Copy, async () =>
            {
                if (formula)
                {
                    CopyPlain(item.Cells[0][0]);
                    return;
                }
                if (eigenvalues)
                {
                    CopyPlain(MatrixFiles.Format(OperationText.EigenvalueRows(result, false), "tsv"));
                    return;
                }
                // A large output takes over 100 ms to format (156 ms at 1000 × 1000): keep it off the UI thread.
                string tsv = large ? await Task.Run(() => MatrixFiles.Format(item.Cells, "tsv")) : MatrixFiles.Format(item.Cells, "tsv");
                if (closed) return;
                CopyPlain(tsv);
                if (large) Message(T("Copied the full result as tab-separated values.", "已將完整結果以 Tab 分隔格式複製。", "結果全体をタブ区切りでコピーしました。"), InfoBarSeverity.Success);
            }, $"result-copy-{outputIndex + 1}"));
            // The keys themselves are window shortcuts (see the constructor) acting on the workspace result: Ctrl+E
            // exports the selected output, Alt+A / Alt+B reuse the first reusable output. Here they are only shown.
            var export = Tool(T("Export", "匯出", "エクスポート"), Symbol.Save,
                () => SaveOutput(items, result, resultOperation, outputMode), $"result-export-{outputIndex + 1}");
            toolbar.PrimaryCommands.Add(export);
            // Copy as LaTeX acts on this output; Alt+L (a window shortcut) on the selected one, shown in SelectOutput.
            var latex = Tool(CopyLatexLabel, Symbol.Copy, () => CopyLatex(items, resultOperation, outputMode), $"result-latex-{outputIndex + 1}");
            toolbar.SecondaryCommands.Add(latex);
            if (workspace) outputViews.Add((items, frame, export, latex, toolbar));
            if (workspace && item.CanReuse)
            {
                bool first = ReferenceEquals(item, firstReusable);
                var useA = Tool(T("Use as A", "送回 A", "A に設定"), Symbol.Add, () => { Use(model.A, item); return Task.CompletedTask; }, $"result-use-a-{outputIndex + 1}");
                var useB = Tool(T("Use as B", "送回 B", "B に設定"), Symbol.Add, () => { Use(model.B, item); return Task.CompletedTask; }, $"result-use-b-{outputIndex + 1}");
                if (first)
                {
                    useA.KeyboardAcceleratorTextOverride = "Alt+A";
                    useB.KeyboardAcceleratorTextOverride = "Alt+B";
                }
                toolbar.SecondaryCommands.Add(useA);
                toolbar.SecondaryCommands.Add(useB);
            }
            // Exact eigen: E, P and D with square roots, and λ≈, are shown but not offered, with the reason.
            string? reuseNote = workspace ? OperationText.ReuseNote(resultOperation, item, text, parameter) : null;
            if (reuseNote is not null)
            {
                foreach (var (label, target) in new[] { (T("Use as A", "送回 A", "A に設定"), "a"), (T("Use as B", "送回 B", "B に設定"), "b") })
                {
                    var unavailable = Tool(label, Symbol.Add, () => Task.CompletedTask, $"result-use-{target}-{outputIndex + 1}");
                    unavailable.IsEnabled = false;
                    ToolTipService.SetToolTip(unavailable, reuseNote);
                    toolbar.SecondaryCommands.Add(unavailable);
                }
            }
            if (outputIndex == 0 && result.Outputs.Length > 0)
                toolbar.SecondaryCommands.Add(Tool(T("Export report", "匯出報告", "レポートを保存"), Symbol.Document, () => SaveReport(result, request)));
            block.Children.Add(toolbar);
            string valuesId = outputIndex == 0 ? "result-values" : $"result-values-{outputIndex + 1}";
            if (scalarResult)
            {
                var shown = ExactText.Cell(item.Display[0][0], RepeatingDecimals, text);
                string? factored = OperationText.FactoredDeterminant(item);
                bool holdsParameter = parameter is not null && shown.Text.Contains(parameter, StringComparison.Ordinal);
                var number = NumericLabel(holdsParameter ? OperationText.Styled(shown.Text) : shown.Text);
                number.FontSize = holdsParameter ? 24 : 36;
                number.TextWrapping = TextWrapping.Wrap;
                AutomationProperties.SetAutomationId(number, valuesId);
                block.Children.Add(number);
                // v0.9.0: a determinant with a parameter also as a product.
                if (factored is not null)
                {
                    var product = NumericLabel(factored);
                    product.TextWrapping = TextWrapping.Wrap;
                    AutomationProperties.SetAutomationId(product, valuesId + "-factored");
                    block.Children.Add(product);
                }
                // The other form below; the too-long note only when decimals were asked for (fractions are the norm).
                if (shown.Detail is not null && (shown.Detail.StartsWith('=') || RepeatingDecimals))
                {
                    var other = StudioVisuals.Caption(shown.Detail);
                    other.TextWrapping = TextWrapping.Wrap;
                    other.IsTextSelectionEnabled = true;
                    AutomationProperties.SetAutomationId(other, valuesId + "-other");
                    block.Children.Add(other);
                }
            }
            else if (polynomial)
            {
                // Coefficients follow the "Exact results" setting (1/3 as 0.(3)); Copy and Export keep the cells.
                var coefficients = item.Display[0].Select(cell => ExactText.Cell(cell, RepeatingDecimals, text).Text).ToArray();
                var shown = NumericLabel(ExactFormat.Polynomial(coefficients, true));
                shown.FontSize = 24;
                shown.TextWrapping = TextWrapping.Wrap;
                AutomationProperties.SetAutomationId(shown, valuesId);
                block.Children.Add(shown);
                // v0.7.0: m(λ) also as a product of its factors; v0.9.0: so is p(λ) with a parameter.
                if ((item.Name == "m(λ)" || item.Name == "p(λ)") && item.Factors is { } factors)
                {
                    var product = NumericLabel("= " + ExactFormat.Factored(factors, true, RepeatingDecimals));
                    product.TextWrapping = TextWrapping.Wrap;
                    AutomationProperties.SetAutomationId(product, valuesId + "-factored");
                    block.Children.Add(product);
                }
                string leading = ExactFormat.Polynomial([.. coefficients.Select((_, k) => k == 0 ? "1" : "0")], true);
                var list = StudioVisuals.Caption(T($"Coefficients from {leading} down: {string.Join("  ", coefficients)}",
                    $"係數（由 {leading} 起）：{string.Join("  ", coefficients)}",
                    $"係数（{leading} から）：{string.Join("  ", coefficients)}"));
                list.TextWrapping = TextWrapping.Wrap;
                list.IsTextSelectionEnabled = true;
                AutomationProperties.SetAutomationId(list, valuesId + "-coefficients");
                block.Children.Add(list);
            }
            else if (formula)
                block.Children.Add(FormulaLabel($"{OperationText.FunctionName(item.Name)} = {OperationText.Formula(item.Name, item.Factors, RepeatingDecimals)}", valuesId));
            else if (eigenvalues) block.Children.Add(EigenvalueTable(result, valuesId));
            else if (large) AddSummary(block, item, outputIndex, valuesId, statistics,
                heatmap: workspace && ReferenceEquals(result, model.Result));
            else AddPreview(block, item.Display, valuesId);
            if (reuseNote is not null)
            {
                var note = StudioVisuals.Caption(reuseNote);
                note.TextWrapping = TextWrapping.Wrap;
                AutomationProperties.SetAutomationId(note, $"result-reuse-note-{outputIndex + 1}");
                block.Children.Add(note);
            }
        }
        if (outputs.Children.Count > 1)
        {
            outputs.ColumnDefinitions.Add(new ColumnDefinition());
            outputs.SizeChanged += (_, args) =>
            {
                int columns = Math.Min(outputs.Children.Count, args.NewSize.Width switch { >= 1050 => 3, >= 700 => 2, _ => 1 });
                if (outputs.ColumnDefinitions.Count == columns) return;
                outputs.ColumnDefinitions.Clear();
                for (int column = 0; column < columns; column++) outputs.ColumnDefinitions.Add(new ColumnDefinition());
                outputs.RowDefinitions.Clear();
                int next = columns;   // the next free column of the current row; a full row starts a new one
                foreach (var block in outputs.Children.OfType<FrameworkElement>())
                {
                    int span = wide.Contains(block) ? columns : 1;
                    if (next + span > columns)
                    {
                        outputs.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
                        next = 0;
                    }
                    Grid.SetRow(block, outputs.RowDefinitions.Count - 1);
                    Grid.SetColumn(block, next);
                    Grid.SetColumnSpan(block, span);
                    next += span;
                }
            };
        }
    }

    private void AddSteps(StackPanel panel, CalculationResult result, string resultOperation)
    {
        if (result.Steps.Length != 0)
        {
            var expander = new Expander
            {
                Header = $"{T("Calculation steps", "運算步驟", "途中式")} ({result.Steps.Length})",
                HorizontalAlignment = HorizontalAlignment.Stretch,
                HorizontalContentAlignment = HorizontalAlignment.Stretch
            };
            AutomationProperties.SetAutomationId(expander, "calculation-steps");
            var details = Column();
            var stepList = new Slider { Minimum = 1, Maximum = Math.Max(2, result.Steps.Length), Value = 1, StepFrequency = 1,
                IsEnabled = result.Steps.Length > 1, HorizontalAlignment = HorizontalAlignment.Stretch };
            AutomationProperties.SetName(stepList, T("Step number", "步驟編號", "ステップ番号"));
            AutomationProperties.SetAutomationId(stepList, "step-number");
            var snapshot = Column();
            // Number badge on the left, the explanation wrapping beside it (v0.5.0 explanations can be a sentence long).
            var stepHeading = new Grid { ColumnSpacing = 8 };
            stepHeading.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
            stepHeading.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
            var stepNumber = StudioVisuals.Mark("1");
            var explanation = StudioVisuals.Section("");
            explanation.VerticalAlignment = VerticalAlignment.Center;
            explanation.TextWrapping = TextWrapping.Wrap;
            Grid.SetColumn(explanation, 1);
            AutomationProperties.SetAutomationId(explanation, "step-explanation");
            stepHeading.Children.Add(stepNumber);
            stepHeading.Children.Add(explanation);
            void ShowStep(int index)
            {
                var item = result.Steps[index];
                snapshot.Children.Clear();
                ((TextBlock)stepNumber.Child).Text = $"{index + 1} / {result.Steps.Length}";
                explanation.Text = OperationText.Step(item, resultOperation, text);
                // v0.6.0 steps whose text says everything have no snapshot; a term of det(λI − A) names its submatrix.
                if (!MatrixFiles.ShowsSnapshot(item)) return;
                if (OperationText.SnapshotName(item) is { } name)
                {
                    var caption = StudioVisuals.Caption(name);
                    AutomationProperties.SetAutomationId(caption, "step-snapshot-name");
                    snapshot.Children.Add(caption);
                }
                if (OperationText.SignTable(item, text) is { } signs) AddPreview(snapshot, signs.Cells, "step-values", signs.Labels);
                else AddPreview(snapshot, item.Snapshot.Display, "step-values", OperationText.RowLabels(item, text));
            }
            stepList.ValueChanged += (_, a) => ShowStep((int)a.NewValue - 1);
            details.Children.Add(stepHeading);
            if (result.Steps.Length > 1) details.Children.Add(stepList);
            details.Children.Add(snapshot);
            expander.Expanding += (_, _) => { if (snapshot.Children.Count == 0) ShowStep(0); };
            expander.Content = details;
            panel.Children.Add(expander);
        }
    }

    /// <summary>The bar above the cases of a result with a parameter: all of them as LaTeX, and the report.</summary>
    private CommandBar CasesHeading(CalculationResult result, string code, CalculationRequest request)
    {
        var bar = StudioVisuals.Toolbar();
        AutomationProperties.SetAutomationId(bar, "cases-tools");
        string parameter = result.Parameters[0];
        var title = StudioVisuals.Section(T($"Cases by the value of {parameter}", $"依 {parameter} 的值分情況", $"{parameter} の値による場合分け"));
        title.VerticalAlignment = VerticalAlignment.Center;
        bar.Content = title;
        bar.SecondaryCommands.Add(Tool(T("Copy all cases as LaTeX", "將所有情況複製為 LaTeX", "すべての場合を LaTeX としてコピー"), Symbol.Copy,
            () => CopyCases(result, code), "cases-latex"));
        if (result.Outputs.Length == 0)
            bar.SecondaryCommands.Add(Tool(T("Export report", "匯出報告", "レポートを保存"), Symbol.Document, () => SaveReport(result, request), "cases-report"));
        return bar;
    }

    private async Task CopyCases(CalculationResult result, string code)
    {
        var options = LatexExport.Options(preferences, ArithmeticMode.Exact);
        CopyText(await Task.Run(() => LatexExport.Cases(result, code, options)));
    }

    /// <summary>When a case applies and what holds then; its outputs are added below.</summary>
    private StackPanel CaseHeading(string parameter, ParameterCase item, int number)
    {
        var block = Column();
        var condition = NumericLabel(OperationText.Condition(parameter, item, text));
        condition.FontSize = 18;
        condition.FontWeight = Microsoft.UI.Text.FontWeights.SemiBold;
        condition.TextWrapping = TextWrapping.Wrap;
        AutomationProperties.SetAutomationId(condition, $"case-{number}-condition");
        AutomationProperties.SetHeadingLevel(condition, Microsoft.UI.Xaml.Automation.Peers.AutomationHeadingLevel.Level3);
        block.Children.Add(condition);
        if (OperationText.CaseStatus(item, text) is { Length: > 0 } status)
        {
            var label = Label(status);
            AutomationProperties.SetAutomationId(label, $"case-{number}-status");
            block.Children.Add(label);
        }
        return block;
    }

    /// <summary>The cases with a number or a class each, one row a case; for quadratic-form also where it is definite.</summary>
    private void AddCaseTable(StackPanel panel, (string[] Header, string[][] Rows) cases, CalculationResult result, string code, CalculationRequest request)
    {
        var bar = CasesHeading(result, code, request);
        bar.PrimaryCommands.Add(Tool(T("Copy", "複製", "コピー"), Symbol.Copy, () =>
        {
            CopyPlain(string.Join(Environment.NewLine, cases.Rows.Select(row => string.Join('\t', row))));
            return Task.CompletedTask;
        }, "cases-copy"));
        panel.Children.Add(bar);
        var grid = new Grid { ColumnSpacing = 28, RowSpacing = 7, Margin = new Thickness(8, 6, 8, 6) };
        grid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        for (int column = 0; column < cases.Header.Length; column++)
        {
            grid.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
            var header = StudioVisuals.Caption(cases.Header[column]);
            header.TextWrapping = TextWrapping.NoWrap;
            StudioVisuals.Place(grid, header, 0, column);
        }
        for (int row = 0; row < cases.Rows.Length; row++)
        {
            grid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
            for (int column = 0; column < cases.Header.Length; column++)
            {
                string cell = cases.Rows[row][column];
                // Conditions and ranks are numbers; what holds then is a word.
                var value = column == 0 || cell.All(char.IsAsciiDigit) ? NumericLabel(cell) : new TextBlock { Text = cell, IsTextSelectionEnabled = true };
                value.VerticalAlignment = VerticalAlignment.Center;
                AutomationProperties.SetAutomationId(value, $"case-{row + 1}-{column switch { 0 => "condition", _ when column == cases.Header.Length - 1 && code != "rank" => "status", 1 => "rank", _ => "status" }}");
                StudioVisuals.Place(grid, value, row + 1, column);
            }
        }
        var scroll = new ScrollViewer
        {
            Content = grid, HorizontalScrollMode = ScrollMode.Auto, HorizontalScrollBarVisibility = ScrollBarVisibility.Auto,
            VerticalScrollMode = ScrollMode.Disabled, VerticalScrollBarVisibility = ScrollBarVisibility.Disabled
        };
        AutomationProperties.SetAutomationId(scroll, "cases-table");
        AutomationProperties.SetName(scroll, T("Cases", "各種情況", "場合分け"));
        panel.Children.Add(scroll);
        var summary = OperationText.DefiniteSummary(result, text);
        for (int line = 0; line < summary.Count; line++)
        {
            var label = Label(summary[line]);
            label.IsTextSelectionEnabled = true;
            AutomationProperties.SetAutomationId(label, $"definite-{line + 1}");
            panel.Children.Add(label);
        }
    }

    /// <summary>An output's name on the heatmap page; the operations and exact modes since v0.7.0 name theirs as the workspace does.</summary>
    private string OutputName(string name) =>
        model.Result is { } result && model.History.Count > 0 && model.History[0] is { Operation: var code, Request.Mode: var exactness } &&
        (OperationText.NeedsV070(code) || OperationText.NeedsV080(code, exactness))
            ? OperationText.OutputName(name, code, text, OperationText.EigenvalueOf(result, name, text), exactness)
            : OperationText.OutputName(name, null, text);

    private static void CopyPlain(string value)
    {
        var package = new DataPackage();
        package.SetText(value);
        Clipboard.SetContent(package);
    }

    /// <summary>A formula as selectable text that wraps between its terms.</summary>
    private static TextBlock FormulaLabel(string formula, string id)
    {
        var label = NumericLabel(formula);
        label.FontSize = 20;
        label.LineHeight = 32;   // room for the superscripts of the next line
        label.TextWrapping = TextWrapping.Wrap;
        AutomationProperties.SetAutomationId(label, id);
        return label;
    }

    /// <summary>The standard form of a quadratic form: text to select or copy, also as LaTeX. Not an output to export.</summary>
    private StackPanel StandardFormBlock(ResultMatrix d, ArithmeticMode outputMode)
    {
        var block = Column();
        string formula = OperationText.StandardForm(d, RepeatingDecimals);
        var caption = StudioVisuals.Caption(T("Standard form (x = Py)", "標準型（x = Py）", "標準形（x = Py）"));
        caption.VerticalAlignment = VerticalAlignment.Center;
        var toolbar = StudioVisuals.Toolbar();
        AutomationProperties.SetAutomationId(toolbar, "standard-form-tools");
        toolbar.Content = caption;
        toolbar.PrimaryCommands.Add(Tool(T("Copy", "複製", "コピー"), Symbol.Copy, () => { CopyPlain(formula); return Task.CompletedTask; }, "standard-form-copy"));
        toolbar.SecondaryCommands.Add(Tool(CopyLatexLabel, Symbol.Copy, () =>
        {
            CopyText(LatexExport.StandardForm(d, LatexExport.Options(preferences, outputMode)));
            return Task.CompletedTask;
        }, "standard-form-latex"));
        block.Children.Add(toolbar);
        block.Children.Add(FormulaLabel(formula, "standard-form"));
        // The inset of a framed output, so the text lines up with the outputs around it.
        block.Margin = new Thickness(10);
        return block;
    }

    /// <summary>The eigenvalues of jordan with their multiplicities and block sizes, one row each (at most 32).</summary>
    private ScrollViewer EigenvalueTable(CalculationResult result, string id)
    {
        var columns = OperationText.EigenvalueColumns(result);
        var rows = OperationText.EigenvalueRows(result, true);
        var grid = new Grid { ColumnSpacing = 28, RowSpacing = 7, Margin = new Thickness(8, 6, 8, 6) };
        grid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        for (int column = 0; column < columns.Length; column++)
        {
            grid.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
            var header = StudioVisuals.Caption(OperationText.EigenvalueHeader(columns[column].Name, text));
            header.TextWrapping = TextWrapping.NoWrap;
            StudioVisuals.Place(grid, header, 0, column);
        }
        for (int row = 0; row < rows.Length; row++)
        {
            grid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
            for (int column = 0; column < columns.Length; column++)
            {
                var shown = ExactText.Cell(rows[row][column], RepeatingDecimals, text);
                var value = NumericLabel(shown.Text);
                ToolTipService.SetToolTip(value, shown.ToolTip);
                AutomationProperties.SetAutomationId(value, $"{id}-{columns[column].Name}-{row + 1}");
                StudioVisuals.Place(grid, value, row + 1, column);
            }
        }
        var scroll = new ScrollViewer
        {
            Content = grid, HorizontalScrollMode = ScrollMode.Auto, HorizontalScrollBarVisibility = ScrollBarVisibility.Auto,
            VerticalScrollMode = ScrollMode.Disabled, VerticalScrollBarVisibility = ScrollBarVisibility.Disabled
        };
        AutomationProperties.SetAutomationId(scroll, id);
        AutomationProperties.SetName(scroll, T("Eigenvalues and Jordan blocks", "特徵值與 Jordan 區塊", "固有値とジョルダン細胞"));
        return scroll;
    }

    /// <summary>A matrix, page by page; with rowLabels a table whose first column says what each row is, without brackets.</summary>
    private void AddPreview(StackPanel parent, string[][] values, string id, string[]? rowLabels = null)
    {
        const int pageRows = 10, pageColumns = 8;
        int row = 0, column = 0;
        int labels = rowLabels is null ? 0 : 1;
        var grid = new Grid { ColumnSpacing = 17, RowSpacing = 7, Margin = new Thickness(8, 6, 8, 6) };
        FrameworkElement board = rowLabels is null ? StudioVisuals.Bracketed(grid) : grid;
        var scrollContent = new Border { Child = board };
        var output = new ScrollViewer
        {
            Content = scrollContent,
            HorizontalScrollMode = ScrollMode.Enabled,
            HorizontalScrollBarVisibility = ScrollBarVisibility.Auto,
            VerticalScrollMode = ScrollMode.Disabled,
            VerticalScrollBarVisibility = ScrollBarVisibility.Disabled
        };
        output.LayoutUpdated += (_, _) =>
        {
            double clearance = output.ScrollableWidth > 0 ? 18 : 0;
            if (scrollContent.Padding.Bottom != clearance)
                scrollContent.Padding = new Thickness(0, 0, 0, clearance);
        };
        AutomationProperties.SetAutomationId(output, id);
        AutomationProperties.SetName(output, T("Matrix values", "矩陣數值", "行列の値"));
        var paging = Row();
        var position = StudioVisuals.Caption("");
        position.VerticalAlignment = VerticalAlignment.Center;
        void Refresh()
        {
            grid.Children.Clear();
            grid.ColumnDefinitions.Clear();
            grid.RowDefinitions.Clear();
            int lastRow = Math.Min(values.Length, row + pageRows);
            int lastColumn = Math.Min(values[0].Length, column + pageColumns);
            if (rowLabels is not null) grid.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
            for (int c = column; c < lastColumn; c++)
                grid.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto, MinWidth = 32 });
            for (int r = row; r < lastRow; r++)
            {
                grid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
                if (rowLabels is not null)
                {
                    var label = StudioVisuals.Caption(rowLabels[r]);
                    label.VerticalAlignment = VerticalAlignment.Center;
                    AutomationProperties.SetAutomationId(label, $"{id}-label-{r + 1}");
                    StudioVisuals.Place(grid, label, r - row, 0);
                }
                for (int c = column; c < lastColumn; c++)
                {
                    // Only the visible page is converted, so a large exact result costs at most 80 cells per page.
                    var shown = ExactText.Cell(values[r][c], RepeatingDecimals, text);
                    var number = NumericLabel(shown.Text);
                    number.TextAlignment = TextAlignment.Right;
                    number.TextTrimming = TextTrimming.CharacterEllipsis;
                    number.MaxWidth = 320;
                    ToolTipService.SetToolTip(number, shown.ToolTip);
                    StudioVisuals.Place(grid, number, r - row, c - column + labels);
                }
            }
            position.Text = $"{row + 1}–{lastRow} / {values.Length}  ·  {column + 1}–{lastColumn} / {values[0].Length}";
            if (paging.Children.Count == 0) return;
            ((Button)paging.Children[0]).IsEnabled = row > 0;
            ((Button)paging.Children[1]).IsEnabled = lastRow < values.Length;
            ((Button)paging.Children[2]).IsEnabled = column > 0;
            ((Button)paging.Children[3]).IsEnabled = lastColumn < values[0].Length;
        }
        parent.Children.Add(output);
        if (values.Length > pageRows || values[0].Length > pageColumns)
        {
            foreach (var (icon, label, dy, dx) in new[]
            {
                ("\uE70E", T("Previous rows", "上一組列", "前の行"), -pageRows, 0),
                ("\uE70D", T("Next rows", "下一組列", "次の行"), pageRows, 0),
                ("\uE76B", T("Previous columns", "上一組行", "前の列"), 0, -pageColumns),
                ("\uE76C", T("Next columns", "下一組行", "次の列"), 0, pageColumns)
            })
            {
                var button = Command(label, () =>
                {
                    row = Math.Clamp(row + dy, 0, (values.Length - 1) / pageRows * pageRows);
                    column = Math.Clamp(column + dx, 0, (values[0].Length - 1) / pageColumns * pageColumns);
                    Refresh();
                    output.ChangeView(0, null, null, true);
                });
                button.Content = StudioVisuals.Chevron(icon);
                AutomationProperties.SetName(button, label);
                ToolTipService.SetToolTip(button, label);
                paging.Children.Add(button);
            }
            paging.Children.Add(position);
            parent.Children.Add(paging);
        }
        Refresh();
    }

    /// <summary>
    /// Summary of an output above <see cref="ResultPresentation.LargeCellThreshold"/> cells: size, extremes,
    /// Frobenius norm (floating point only) and time, with a route to the heatmap. Export and copy stay on the toolbar.
    /// </summary>
    private void AddSummary(StackPanel parent, ResultMatrix item, int outputIndex, string id,
        CalculationStatistics? statistics, bool heatmap)
    {
        int rows = item.Cells.Length, columns = item.Cells[0].Length;
        bool exact = statistics?.Mode == ArithmeticMode.Exact;
        parent.Children.Add(Label(T(
            $"This output has {(long)rows * columns:N0} values, more than {ResultPresentation.LargeCellThreshold:N0}, so it is summarized here. Use the heatmap to explore it, or export or copy the full values.",
            $"這個輸出有 {(long)rows * columns:N0} 個值，超過 {ResultPresentation.LargeCellThreshold:N0} 個，因此只顯示摘要。可以用熱力圖檢視，或匯出、複製完整數值。",
            $"この出力には {(long)rows * columns:N0} 個の値があり、{ResultPresentation.LargeCellThreshold:N0} 個を超えるため概要のみ表示します。ヒートマップで確認するか、すべての値をエクスポートまたはコピーしてください。")));
        var grid = new Grid { ColumnSpacing = 16, RowSpacing = 4 };
        AutomationProperties.SetAutomationId(grid, id);
        AutomationProperties.SetName(grid, T("Result summary", "結果摘要", "結果の概要"));
        grid.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        grid.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        TextBlock Line(string label, string value, string key)
        {
            int row = grid.RowDefinitions.Count;
            grid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
            var name = StudioVisuals.Caption(label);
            var number = NumericLabel(value);
            AutomationProperties.SetAutomationId(number, $"{id}-{key}");
            AutomationProperties.SetName(number, label);
            StudioVisuals.Place(grid, name, row, 0);
            StudioVisuals.Place(grid, number, row, 1);
            return number;
        }
        Line(T("Size", "尺寸", "サイズ"), $"{rows} × {columns}", "size");
        string pending = T("Calculating…", "計算中…", "計算中…");
        var maximum = Line(T("Maximum", "最大值", "最大値"), pending, "max");
        var minimum = Line(T("Minimum", "最小值", "最小値"), pending, "min");
        var norm = exact ? null : Line(T("Frobenius norm", "Frobenius 範數", "フロベニウスノルム"), pending, "frobenius");
        if (statistics is not null) Line(T("Time", "耗時", "所要時間"), CalculationStatistics.FormatElapsed(statistics.Elapsed), "time");
        parent.Children.Add(grid);
        if (heatmap)
        {
            var open = Command(T("View as heatmap", "以熱力圖檢視", "ヒートマップで表示"), () => ShowHeatmap(outputIndex), $"result-heatmap-{outputIndex + 1}");
            open.HorizontalAlignment = HorizontalAlignment.Left;
            parent.Children.Add(open);
        }
        // Parsing a million cells takes a noticeable moment; fill the values in when ready.
        string format = "G" + preferences.Precision.ToString(CultureInfo.InvariantCulture);
        string Show(double? value) => value is double v ? v.ToString(format, CultureInfo.InvariantCulture) : "—";
        _ = Fill();
        async Task Fill()
        {
            try
            {
                var summary = await Task.Run(() => MatrixSummary.From(item.Cells, withNorm: !exact));
                maximum.Text = Show(summary.Maximum);
                minimum.Text = Show(summary.Minimum);
                if (norm is not null) norm.Text = Show(summary.Frobenius);
                if (summary.NonNumeric > 0)
                    Line(T("Non-numeric", "非數值", "数値以外"), summary.NonNumeric.ToString("N0", CultureInfo.InvariantCulture), "non-numeric");
            }
            catch (Exception)   // fire-and-forget: never leave an unobserved task exception behind
            {
                maximum.Text = minimum.Text = "—";
                if (norm is not null) norm.Text = "—";
            }
        }
    }

    /// <summary>Opens the heatmap page on an output of the latest result.</summary>
    private void ShowHeatmap(int outputIndex)
    {
        heatmapState.Source = HeatmapSource.Result;
        heatmapState.Output = outputIndex;
        Navigation.SelectedItem = Navigation.MenuItems.OfType<NavigationViewItem>().Single(item => (string)item.Tag == "heatmap");
    }

    private bool RepeatingDecimals => preferences.ExactDisplay == 1;

    private static TextBlock NumericLabel(string value) => new()
    {
        Text = value, FontFamily = (FontFamily)Application.Current.Resources["StudioNumberFont"],
        FontSize = 16, IsTextSelectionEnabled = true
    };

    /// <summary>
    /// Makes an output of the workspace result the selected one: its frame is marked and its Export button's
    /// ToolTip carries "(Ctrl+E)", in the form WinUI gives buttons that own their accelerator.
    /// </summary>
    private void SelectOutput(int index)
    {
        if (index < 0 || index >= outputViews.Count) return;
        selectedOutput = index;
        for (int i = 0; i < outputViews.Count; i++)
        {
            var (_, frame, export, latex, tools) = outputViews[i];
            if (frame is not null) frame.Style = StudioVisuals.Style(i == index ? "StudioSelectedOutputStyle" : "StudioOutputStyle");
            ToolTipService.SetToolTip(export, i == index ? $"{export.Label} (Ctrl+E)" : export.Label);
            ToolTipService.SetToolTip(latex, i == index ? $"{latex.Label} (Alt+L)" : latex.Label);
            string keys = i == index ? "Alt+L" : "";
            if (latex.KeyboardAcceleratorTextOverride == keys) continue;
            latex.KeyboardAcceleratorTextOverride = keys;
            // The overflow menu sizes its key column when commands are added, not when the text changes: re-add it.
            int position = tools.SecondaryCommands.IndexOf(latex);
            if (position < 0) continue;
            tools.SecondaryCommands.RemoveAt(position);
            tools.SecondaryCommands.Insert(position, latex);
        }
    }

    private string CopyLatexLabel => T("Copy as LaTeX", "複製為 LaTeX", "LaTeX としてコピー");

    /// <summary>Alt+L: copies the selected output of the workspace result as a LaTeX snippet.</summary>
    private Task CopyResultLatex()
    {
        if (resultPanel is null) return Task.CompletedTask;   // not a calculation page
        // v0.9.0: the rank by cases is a table without outputs, copied as a whole.
        if (outputViews.Count == 0 && model.Result is { Cases: not null } byCases) return CopyCases(byCases, resultCode);
        if (model.Result is null || selectedOutput >= outputViews.Count)
        {
            Message(T("There is no result output to copy.", "沒有可複製的運算結果。", "コピーできる計算結果がありません。"), InfoBarSeverity.Informational);
            return Task.CompletedTask;
        }
        return CopyLatex(outputViews[selectedOutput].Items, resultCode, resultMode);
    }

    /// <summary>
    /// Copies a result output (or the outputs shown as one table) as a LaTeX snippet; formatted off the UI thread,
    /// like a large Copy.
    /// </summary>
    private async Task CopyLatex(ResultMatrix[] items, string code, ArithmeticMode outputMode)
    {
        var options = LatexExport.Options(preferences, outputMode);
        var latex = await Task.Run(() => LatexExport.Snippet(items, code, outputMode, options));
        CopyText(latex);
    }

    private void CopyText(LatexText latex)
    {
        if (closed) return;
        var package = new DataPackage();
        package.SetText(latex.Text);
        Clipboard.SetContent(package);
        string done = latex.Shortened
            ? T("Copied as LaTeX (large matrix shown with ⋯ and ⋮).", "已複製為 LaTeX（大矩陣以 ⋯ 與 ⋮ 省略）。", "LaTeX としてコピーしました（大きな行列は ⋯ と ⋮ で省略）。")
            : T("Copied as LaTeX.", "已複製為 LaTeX。", "LaTeX としてコピーしました。");
        Message(LatexNote(done, latex), latex.LongEntries ? InfoBarSeverity.Warning : InfoBarSeverity.Success);
    }

    /// <summary>A completion message, with the long-entry note when it applies.</summary>
    private string LatexNote(string done, LatexText latex) => latex.LongEntries
        ? done + " " + T("Some entries are long and may not fit the page width.", "部分元素很長，排版時可能超出頁寬。", "一部の要素が長く、ページ幅に収まらない場合があります。")
        : done;

    /// <summary>Copies an input matrix as LaTeX; any cell that cannot be evaluated stops it and is named.</summary>
    private Task CopyInputLatex(MatrixEditorModel target) => FileAction(async () =>
    {
        var cells = Snapshot(target);
        var copyMode = mode;
        string operand = target == model.A ? "A" : "B";
        var options = LatexExport.Options(preferences, copyMode);
        var latex = await Task.Run(() => LatexExport.Input(cells, operand, copyMode, options, false));
        CopyText(latex);
    });

    /// <summary>
    /// Ctrl+E: exports the selected output of the workspace result. Nothing to export (no result, or a result
    /// without outputs) only shows a short note; it never falls back to the report.
    /// </summary>
    private void ExportResult()
    {
        if (resultPanel is null) return;   // not a calculation page
        if (model.Result is not { } result || selectedOutput >= outputViews.Count)
        {
            Message(T("There is no result output to export.", "沒有可匯出的運算結果。", "エクスポートできる計算結果がありません。"), InfoBarSeverity.Informational);
            return;
        }
        _ = SaveOutput(outputViews[selectedOutput].Items, result, resultCode, resultMode);
    }

    /// <summary>Alt+A / Alt+B: the first reusable output of the workspace result into A or B.</summary>
    private void UseResult(MatrixEditorModel destination)
    {
        if (resultPanel is null || model.Result is not { } result || FirstReusable(result, resultCode) is not { } item) return;
        Use(destination, item);
    }

    private void Use(MatrixEditorModel destination, ResultMatrix item)
    {
        destination.Replace(item.Cells);
        (destination == model.A ? editorA : editorB)?.Refresh();
    }

    private void RenderHistory()
    {
        if (model.History.Count == 0)
            ContentPanel.Children.Add(StudioVisuals.Surface(StudioVisuals.Caption(T("No calculations yet.", "目前沒有計算紀錄。", "計算履歴はありません。"))));
        foreach (var (code, result, statistics, request) in model.History)
        {
            var details = Column();
            var expander = new Expander { Header = text.Operation(code), Content = details, HorizontalAlignment = HorizontalAlignment.Stretch,
                HorizontalContentAlignment = HorizontalAlignment.Stretch };
            expander.Expanding += (_, _) => { if (details.Children.Count == 0) RenderResultInto(details, result, code, statistics, false, request); };
            ContentPanel.Children.Add(expander);
        }
    }

    private void RenderSettings()
    {
        var fields = Column();
        fields.Children.Add(StudioVisuals.Section(T("Appearance", "外觀", "外観")));
        var appearance = Row();
        string[] languages = ["system", "zh", "en", "ja"];
        appearance.Children.Add(Choice(T("Language", "語言", "言語"),
            [T("System", "跟隨系統", "システム設定"), "繁體中文", "English", "日本語"],
            Array.IndexOf(languages, preferences.Language), i =>
            {
                preferences = preferences with { Language = languages[i] };
                DispatcherQueue.TryEnqueue(ApplyPreferences);
            }, "language"));
        appearance.Children.Add(Choice(T("Theme", "主題", "テーマ"),
            [T("System", "跟隨系統", "システム設定"), T("Light", "淺色", "ライト"), T("Dark", "深色", "ダーク")], preferences.Theme,
            i => { preferences = preferences with { Theme = i }; DispatcherQueue.TryEnqueue(ApplyPreferences); }, "theme"));
        fields.Children.Add(appearance);
        var numbers = Column();
        numbers.Children.Add(StudioVisuals.Section(T("Numeric display", "數值顯示", "数値表示")));
        numbers.Children.Add(StudioVisuals.Caption(T("Sets the significant digits shown in new results.",
            "設定新運算結果顯示的有效位數。", "新しい計算結果に表示する有効桁数を設定します。")));
        var precision = new NumberBox
        {
            Header = T("Significant digits", "顯示有效位數", "有効桁数"), Minimum = 1, Maximum = 17,
            Value = preferences.Precision, Width = 145, HorizontalAlignment = HorizontalAlignment.Left,
            SpinButtonPlacementMode = NumberBoxSpinButtonPlacementMode.Compact
        };
        precision.ValueChanged += (_, args) => { if (args.NewValue is >= 1 and <= 17 && args.NewValue % 1 == 0) preferences = preferences with { Precision = (int)args.NewValue }; };
        AutomationProperties.SetAutomationId(precision, "precision");
        numbers.Children.Add(precision);
        numbers.Children.Add(Choice(T("Exact results", "精確結果顯示", "厳密な結果の表示"),
            [T("Fractions", "分數", "分数"), T("Repeating decimals", "循環小數", "循環小数")], preferences.ExactDisplay,
            i => preferences = preferences with { ExactDisplay = i }, "exact-display"));
        numbers.Children.Add(StudioVisuals.Caption(T(
            "Repeating decimals show 7/3 as 2.(3), up to 100 digits after the point. Copy, export (except TEX) and Use as A/B keep fractions.",
            "循環小數會把 7/3 顯示為 2.(3)，小數點後最多 100 位。複製、匯出（TEX 除外）與送回 A／B 仍使用分數。",
            "循環小数では 7/3 を 2.(3) と表示します（小数点以下 100 桁まで）。コピー、エクスポート（TEX を除く）、A／B への設定は分数のままです。")));
        numbers.Children.Add(Choice(T("LaTeX matrix environment", "LaTeX 矩陣環境", "LaTeX の行列環境"),
            [T("Square brackets (bmatrix)", "方括號（bmatrix）", "角かっこ（bmatrix）"), T("Parentheses (pmatrix)", "圓括號（pmatrix）", "丸かっこ（pmatrix）")],
            preferences.LatexEnvironment, i => preferences = preferences with { LatexEnvironment = i }, "latex-environment"));
        numbers.Children.Add(StudioVisuals.Caption(T(
            "Copy as LaTeX (Alt+L) and TEX export write repeating decimals as \\overline when exact results show repeating decimals.",
            "複製為 LaTeX（Alt+L）與 TEX 匯出：精確結果顯示設為循環小數時，以 \\overline 表示循環節。",
            "LaTeX としてコピー（Alt+L）と TEX エクスポートでは、厳密な結果を循環小数で表示する設定のとき循環節を \\overline で表します。")));
        ContentPanel.Children.Add(StudioVisuals.Surface(fields));
        ContentPanel.Children.Add(StudioVisuals.Surface(numbers));
    }

    private void RenderAbout()
    {
        var panel = Column();
        var version = typeof(App).Assembly.GetName().Version!;   // from Directory.Build.props
        panel.Children.Add(StudioVisuals.Section($"Matrix Studio v{version.Major}.{version.Minor}.{version.Build}"));
        panel.Children.Add(StudioVisuals.Caption("Kaido-MSVC"));
        panel.Children.Add(Label(T("Offline matrix and linear algebra calculator. Project source is licensed under MIT.",
            "可離線使用的矩陣與線性代數運算工具。專案原始碼採 MIT 授權。",
            "オフライン対応の行列・線形代数計算ツールです。ソースコードは MIT ライセンスです。")));
        panel.Children.Add(StudioVisuals.Caption(".NET 11  ·  FSharp.Core 11.0.102  ·  Math.NET Numerics 5.0.0  ·  Windows App SDK / WinUI 3 2.7.2"));
        ContentPanel.Children.Add(StudioVisuals.Surface(panel));
        ContentPanel.Children.Add(StudioVisuals.Surface(ShortcutList()));
        var notices = Path.Combine(AppContext.BaseDirectory, "THIRD-PARTY-NOTICES.txt");
        if (File.Exists(notices))
        {
            var license = Column();
            license.Children.Add(StudioVisuals.Section(T("Third-party notices", "第三方授權聲明", "サードパーティ ライセンス")));
            var noticeText = Label(MatrixFiles.ReadText(notices));
            noticeText.IsTextSelectionEnabled = true;
            noticeText.MaxWidth = 850;
            noticeText.HorizontalAlignment = HorizontalAlignment.Left;
            license.Children.Add(noticeText);
            ContentPanel.Children.Add(StudioVisuals.Surface(license));
        }
    }

    /// <summary>The keyboard shortcuts, in the interface language, for the About page.</summary>
    private StackPanel ShortcutList()
    {
        var list = Column();
        AutomationProperties.SetAutomationId(list, "shortcut-list");
        void Group(string title, (string Keys, string Action)[] entries)
        {
            list.Children.Add(StudioVisuals.Section(title));
            var grid = new Grid { ColumnSpacing = 24, RowSpacing = 4 };
            grid.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(190) });
            grid.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
            foreach (var (keys, action) in entries)
            {
                int row = grid.RowDefinitions.Count;
                grid.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
                var key = NumericLabel(keys);
                key.FontSize = 14;
                var label = Label(action);
                AutomationProperties.SetName(label, $"{action}: {keys}");
                StudioVisuals.Place(grid, key, row, 0);
                StudioVisuals.Place(grid, label, row, 1);
            }
            list.Children.Add(grid);
        }
        Group(T("Keyboard shortcuts", "鍵盤快捷鍵", "キーボード ショートカット"),
        [
            ("Ctrl+Enter / F5", T("Calculate", "計算", "計算")),
            ("Esc", T("Cancel the running calculation", "取消進行中的運算", "実行中の計算をキャンセル")),
            ("Ctrl+M", T("Switch between floating point and exact fractions", "切換浮點數／精確分數模式", "浮動小数点と厳密な分数を切り替え")),
            ("Alt+X", T("Swap A / B", "交換 A／B", "A / B を交換")),
            ("Alt+A / Alt+B", T("Use the result as A / B", "結果送回 A／B", "結果を A / B に設定")),
            ("Ctrl+O / Ctrl+S", T("Load / save workspace", "載入／儲存工作區", "ワークスペースを開く / 保存")),
            ("Ctrl+E", T("Export the selected result output (framed; click or Tab into another output to select it)",
                "匯出目前選取的結果輸出（有外框者；點選或用 Tab 移到其他輸出即可切換）",
                "選択中の結果出力（枠付き）をエクスポート（別の出力をクリックするか Tab で移動すると切り替わります）")),
            ("Alt+L", T("Copy the selected result output as LaTeX", "將選取的運算結果複製為 LaTeX", "選択した計算結果を LaTeX としてコピー")),
            ("Ctrl+1 … Ctrl+9, Ctrl+0", T("Go to the pages in navigation order (Ctrl+0: About)", "依導覽列順序切換頁面（Ctrl+0：關於及授權）", "ナビゲーションの順にページを切り替え（Ctrl+0：アプリとライセンス）")),
            ("Alt+1 / Alt+2 / Alt+3", T("Focus matrix A / matrix B / the scalar field", "焦點移到矩陣 A／矩陣 B／純量欄", "行列 A / 行列 B / スカラー欄にフォーカス"))
        ]);
        Group(T("Matrix cells", "矩陣儲存格", "行列のセル"),
        [
            ("↑ ↓ ← → / Enter", T("Move between cells (← → at the start or end of the text)", "在儲存格間移動（← → 須在文字開頭或結尾）", "セル間を移動（← → は文字の先頭または末尾で）")),
            ("Tab / Shift+Tab", T("Next / previous cell, wrapping to the next row", "下一格／上一格，到列尾時換列", "次 / 前のセル（行末で折り返し）")),
            ("Shift+↑ ↓ ← →", T("Extend the selection for Copy", "延伸選取範圍以供複製", "コピー用に選択範囲を広げる")),
            ("Ctrl+V", T("Paste a table from the clipboard into the cells", "把剪貼簿中的表格貼入儲存格", "クリップボードの表をセルに貼り付け")),
            ("Ctrl+A / C / X / Z", T("Edit the text of the cell", "編輯儲存格文字", "セルの文字を編集"))
        ]);
        Group(T("2D transform and heatmap", "2D 變換與熱力圖", "2D 変換とヒートマップ"),
        [
            ("↑ ↓ ← →", T("Pan", "平移", "移動")),
            ("+ / −", T("Zoom in / out", "放大／縮小", "拡大 / 縮小")),
            ("0 / Home", T("Reset the view", "重設檢視", "表示をリセット"))
        ]);
        Group(T("3D transform", "3D 變換", "3D 変換"),
        [
            (T("Drag / ↑ ↓ ← →", "拖曳／↑ ↓ ← →", "ドラッグ / ↑ ↓ ← →"), T("Orbit", "環繞", "回転")),
            (T("Right-drag, Shift+drag / Shift+↑ ↓ ← →", "右鍵拖曳、Shift＋拖曳／Shift+↑ ↓ ← →", "右ドラッグ、Shift＋ドラッグ / Shift+↑ ↓ ← →"), T("Pan", "平移", "移動")),
            (T("Wheel / + / −", "滾輪／+／−", "ホイール / + / −"), T("Zoom in / out", "拉近／拉遠", "拡大 / 縮小")),
            (T("Double-click / 0 / Home", "按兩下／0／Home", "ダブルクリック / 0 / Home"), T("Reset the view", "重設視角", "視点をリセット"))
        ]);
        return list;
    }

    private async Task FileAction(Func<Task> action)
    {
        if (fileDialogActive) return;
        fileDialogActive = true;
        try { await action(); }
        catch (Exception e) { Fail(e); }
        finally { fileDialogActive = false; }
    }

    private async Task<string?> OpenPath(params string[] extensions)
    {
        var picker = new FileOpenPicker(AppWindow.Id);
        foreach (string extension in extensions) picker.FileTypeFilter.Add(extension);
        return (await picker.PickSingleFileAsync())?.Path;
    }

    /// <summary>
    /// The save dialog. formats: what this save can write, the remembered one first. With more than one, the first
    /// choice lists them all (v1.0, R5): a typed "x.csv" is then kept as it is, where a TEX choice made it "x.csv.tex";
    /// a name without one of these extensions gets the first. The single types follow as before.
    /// </summary>
    private async Task<string?> SavePath(string suggested, params string[] formats)
    {
        var picker = new FileSavePicker(AppWindow.Id) { SuggestedFileName = suggested };
        if (formats.Length > 1)
        {
            picker.DefaultFileExtension = "." + formats[0];
            picker.FileTypeChoices.Add(T("All supported formats", "所有支援的格式", "対応しているすべての形式"), [.. formats.Select(format => "." + format)]);
        }
        foreach (var format in formats) picker.FileTypeChoices.Add(format.ToUpperInvariant(), ["." + format]);
        return (await picker.PickSaveFileAsync())?.Path;
    }

    private Task Import(MatrixEditorModel target) => FileAction(async () =>
    {
        var path = await OpenPath(".csv", ".tsv", ".json", ".txt");
        if (path is null || closed) return;
        var importMode = mode;
        string[][] values;
        try
        {
            values = await Task.Run(() =>
            {
                var cells = MatrixFiles.Load(path);
                MatrixFiles.CheckParameters(cells, importMode);   // refused here, as when pasting
                return cells;
            });
        }
        catch (ArgumentException error) when (error.InnerException is ExpressionException detail)
        {
            throw new SourcedExpressionException(Path.GetFileName(path), true, detail);
        }
        if (closed) return;
        target.Replace(values);
        (target == model.A ? editorA : editorB)?.Refresh();
        Message(T("Matrix imported.", "已匯入矩陣。", "行列を読み込みました。"), InfoBarSeverity.Success);
    });

    /// <summary>
    /// Exports an input matrix as numbers in the current mode, so the file can be imported again (imports take
    /// numbers only). Every cell is evaluated on a background thread before the file dialog opens; if any cell
    /// fails nothing is written, and the error names and selects that cell.
    /// </summary>
    private Task ExportInput(MatrixEditorModel target) => FileAction(async () =>
    {
        var cells = Snapshot(target);
        var exportMode = mode;
        string operand = target == model.A ? "A" : "B";
        var (values, converted) = await Task.Run(() =>
        {
            var numbers = MatrixFiles.ToNumericCells(cells, exportMode, operand, CancellationToken.None);
            bool changed = false;
            for (int r = 0; r < cells.Length && !changed; r++)
                for (int c = 0; c < cells[r].Length && !changed; c++)
                    changed = numbers[r][c] != cells[r][c].Trim();
            return (numbers, changed);
        });
        if (closed) return;
        var options = LatexExport.Options(preferences, exportMode);
        await WriteMatrix(values, "matrix", converted
            ? T("Matrix exported (expressions converted to numbers).", "已匯出矩陣（運算式已換算為數值）。", "行列を保存しました（式は数値に変換しました）。")
            : T("Matrix exported.", "已匯出矩陣。", "行列を保存しました。"),
            () => LatexExport.InputDocument(values, operand, exportMode, options));
    });

    /// <summary>
    /// Exports one result output, or the eigenvalue table of jordan (several outputs, saved as the rows shown); a
    /// .tex file holds just that as a complete document.
    /// </summary>
    private Task SaveOutput(ResultMatrix[] items, CalculationResult result, string code, ArithmeticMode outputMode)
    {
        var options = LatexExport.Options(preferences, outputMode);
        var item = items[0];
        bool formula = MatrixFiles.IsFormulaOutput(item);
        return FileAction(() => WriteMatrix(items.Length > 1 ? OperationText.EigenvalueRows(result, false) : item.Cells,
            items.Length > 1 ? "eigenvalues" : item.Name,
            formula ? T("Formula exported.", "已匯出公式。", "式を保存しました。") : T("Matrix exported.", "已匯出矩陣。", "行列を保存しました。"),
            () => items.Length > 1 ? LatexExport.Document(items, code, outputMode, options) : LatexExport.Document(item, code, outputMode, options),
            item));
    }

    /// <summary>
    /// Writes a matrix in the format of the chosen extension. TEX takes the LaTeX document (formatted on a
    /// background thread from the shown values); the others the round-trip values. output: the result output being
    /// saved, if it is one; a formula is not offered as CSV or TSV.
    /// </summary>
    private async Task WriteMatrix(string[][] values, string name, string done, Func<LatexText> tex, ResultMatrix? output = null)
    {
        var path = await SavePath(name, output is null ? preferences.ExportFormats() : OperationText.ExportFormats(output, preferences));
        if (path is null || closed) return;
        string format = Path.GetExtension(path).TrimStart('.').ToLowerInvariant();
        if (output is not null && OperationText.ExportProblem(output, format) is { } problem) throw new InvalidOperationException(problem);
        LatexText? latex = null;
        await Task.Run(() =>
        {
            string content;
            if (format == "tex")
            {
                latex = tex();
                content = latex.Text;
            }
            else content = MatrixFiles.Format(values, format);
            MatrixFiles.WriteText(path, content, true);
        });
        // Results and A / B share one remembered type: the one just written comes first next time.
        if (Preferences.MatrixFormats.Contains(format)) preferences = preferences with { ExportFormat = format };
        Message(latex is null ? done : LatexNote(done, latex), latex is { LongEntries: true } ? InfoBarSeverity.Warning : InfoBarSeverity.Success);
    }

    /// <summary>
    /// Exports the report of a calculation as TXT, JSON or TEX (a LaTeX document with the inputs and steps, from
    /// the request that produced the result). Reports share the matrix exports' remembered file type.
    /// </summary>
    private Task SaveReport(CalculationResult result, CalculationRequest request) => FileAction(async () =>
    {
        var path = await SavePath("matrix-report", preferences.ReportFormatsOrdered());
        if (path is null || closed) return;
        string format = Path.GetExtension(path).TrimStart('.').ToLowerInvariant();
        var options = LatexExport.Options(preferences, request.Mode);
        LatexText? latex = null;
        await Task.Run(() =>
        {
            string content;
            if (format == "tex")
            {
                latex = LatexExport.Report(request, result, options);
                content = latex.Text;
            }
            else content = MatrixFiles.FormatReport(result, format);
            MatrixFiles.WriteText(path, content, true);
        });
        if (Preferences.ReportFormats.Contains(format)) preferences = preferences with { ExportFormat = format };
        string done = T("Report exported.", "已匯出報告。", "レポートを保存しました。");
        Message(latex is null ? done : LatexNote(done, latex), latex is { LongEntries: true } ? InfoBarSeverity.Warning : InfoBarSeverity.Success);
    });

    private Task SaveWorkspace() => FileAction(async () =>
    {
        var path = await SavePath("workspace", "matrixstudio");
        if (path is null || closed) return;
        var snapshot = new WorkspaceFile(1, Snapshot(model.A), Snapshot(model.B),
            mode == ArithmeticMode.Exact ? "exact" : "float", operation,
            new(scalar, exponent, rows, columns, minimum, maximum, seed, tolerance, steps,
                entryRow, entryColumn, expandAlongColumn, expansionIndex, integerBasis));
        // Version 7 with a parameter or substitute (v0.9.0), 6 for a v0.8.0 operation or exact mode, 5 for a v0.7.0 operation, 4 for char-poly and exact eigen (v0.6.0), 3 for a v0.5.0 operation; otherwise 1 only when v0.2.0
        // could calculate the content in this mode, so such workspaces still open there, and 2 when v0.3.0 is needed.
        var savedMode = mode;
        await Task.Run(() => WorkspaceViewModel.SaveWorkspace(path,
            snapshot with { Version = WorkspaceViewModel.VersionFor(snapshot.Operation, snapshot.A, snapshot.B, snapshot.Options!.Scalar, savedMode) }));
        Message(T("Workspace saved.", "已儲存工作區。", "ワークスペースを保存しました。"), InfoBarSeverity.Success);
    });

    private Task LoadWorkspace() => FileAction(async () =>
    {
        if (model.IsBusy) throw new InvalidOperationException("Wait for the current calculation before loading a workspace.");
        var path = await OpenPath(".matrixstudio");
        if (path is null || closed) return;
        var saved = await Task.Run(() => WorkspaceViewModel.ReadWorkspace(path));
        if (closed || model.IsBusy) return;
        model.A.Replace(saved.A);
        model.B.Replace(saved.B);
        model.Result = null;
        model.Statistics = null;
        mode = saved.Mode == "exact" ? ArithmeticMode.Exact : ArithmeticMode.Float;
        page = new[] { "matrix", "vector", "equation", "decomposition" }.First(id => Operations(id).Contains(saved.Operation));
        operation = saved.Operation;
        if (saved.Options is { } settings)
        {
            (scalar, exponent, rows, columns) = (settings.Scalar, settings.Exponent, settings.Rows, settings.Columns);
            (minimum, maximum, seed, tolerance, steps) = (settings.Minimum, settings.Maximum, settings.Seed, settings.Tolerance, settings.ShowSteps);
            (entryRow, entryColumn, expandAlongColumn, expansionIndex, integerBasis) =
                (settings.MinorRow, settings.MinorColumn, settings.ExpandAlongColumn, settings.ExpansionIndex, settings.IntegerBasis);
        }
        SelectCurrentPage();
        Render();
        Message(T("Workspace loaded.", "已載入工作區。", "ワークスペースを開きました。"), InfoBarSeverity.Success);
    });

    private string LocalizeMessage(string message) => message switch
    {
        "Relative residual exceeds the requested tolerance." =>
            T(message, "相對殘差超過指定容差。", "相対残差が指定された許容誤差を超えています。"),
        // v0.8.0 (D10): the least-squares warning follows the normal equations.
        "The least-squares solution does not satisfy Aᵀ(b − Ax) = 0 within the requested tolerance." =>
            T(message, "最小平方解在指定容差內不滿足 Aᵀ(b − Ax) = 0。", "最小二乗解が指定された許容誤差の範囲で Aᵀ(b − Ax) = 0 を満たしていません。"),
        // v1.0: a floating-point determinant below the range of normal doubles.
        "The determinant is smaller than the floating-point range and is shown as 0 or with lost digits. Exact mode gives the exact value." =>
            T(message, "行列式的值小於浮點數可表示的範圍，因此顯示為 0 或已失去有效位數。精確模式可得到精確值。",
                "行列式の値が浮動小数点で表せる範囲より小さいため、0 または有効桁数を失った値で表示されています。厳密モードで正確な値を求められます。"),
        // v1.0: cofactors and Cramer's rule, one warning per calculation.
        "Some values in this result are smaller than the floating-point range and are shown as 0 or with lost digits. Exact mode gives the exact values." =>
            T(message, "結果中有部分數值小於浮點數可表示的範圍，因此顯示為 0 或已失去有效位數。精確模式可得到精確值。",
                "結果の一部の値が浮動小数点で表せる範囲より小さいため、0 または有効桁数を失った値で表示されています。厳密モードで正確な値を求められます。"),
        "The matrix is ill-conditioned at the selected tolerance." =>
            T(message, "在指定容差下，矩陣的條件數偏高。", "選択した許容誤差に対して、行列の条件数が大きくなっています。"),
        // v1.0: floating point says "treated as singular at the tolerance"; exact mode, where it is a fact, keeps its text.
        "At the selected tolerance, the matrix is treated as singular, so it cannot be inverted." =>
            T(message, "在指定容差下，矩陣視為奇異矩陣，無法求反矩陣。", "指定された許容誤差では行列を特異行列とみなすため、逆行列を求められません。"),
        "At the selected tolerance, elimination found no usable pivot in a column, so the matrix is treated as singular." =>
            T(message, "在指定容差下，消去法在某一行找不到可用的主元，矩陣視為奇異矩陣。",
                "指定された許容誤差では、消去法である列に使えるピボットが見つからないため、行列を特異行列とみなします。"),
        "The matrix is singular." =>
            T(message, "矩陣為奇異矩陣，無法求反矩陣。", "行列が特異なため、逆行列を求められません。"),
        "The matrix is numerically rank deficient. Its condition number is unbounded at this tolerance." =>
            T(message, "矩陣在指定容差下秩不足，條件數視為無窮大。", "指定された許容誤差で行列の階数が不足しており、条件数は無限大です。"),
        "Expected a finite number in invariant format." =>
            T(message, "請輸入有限數值，小數點使用半形句點。", "有限の数値を入力してください。小数点にはピリオドを使用します。"),
        "A fraction cannot have a zero denominator." =>
            T(message, "分母不可為零。", "分母を 0 にすることはできません。"),
        "Some points map to infinity (w is near zero)." =>
            T(message, "部分點映射到無窮遠（w 接近 0）。", "一部の点が無限遠に写ります（w がほぼ 0）。"),
        "The last row of a homogeneous transformation cannot be all zero." =>
            T(message, "齊次矩陣的最後一列不可全為 0。", "同次行列の最終行をすべて 0 にすることはできません。"),
        "Transformation entries must be finite." =>
            T(message, "矩陣元素必須是有限數值。", "行列の要素は有限の数値にしてください。"),
        "A 3D transformation must be 3 × 3 (linear) or 4 × 4 (homogeneous)." =>
            T(message, "3D 變換矩陣必須是 3 × 3（線性）或 4 × 4（齊次）。", "3D 変換の行列は 3 × 3（線形）または 4 × 4（同次）にしてください。"),
        "The rotation axis cannot be the zero vector." =>
            T(message, "旋轉軸不可為零向量。", "回転軸をゼロベクトルにすることはできません。"),
        "The reflection normal cannot be the zero vector." =>
            T(message, "鏡射平面的法向量不可為零向量。", "鏡映面の法線をゼロベクトルにすることはできません。"),
        "The perspective distance d cannot be zero." =>
            T(message, "透視距離 d 不可為 0。", "透視の距離 d を 0 にすることはできません。"),
        "A floating-point cell exceeds 260 characters." =>
            T(message, "數值超過 260 個字元。", "数値が 260 文字を超えています。"),
        "A numeric cell exceeds the character limit." =>
            T(message, "數值超過 10,000 個字元。", "数値が 10,000 文字を超えています。"),
        "Expected an integer with at most 16,384 bits." =>
            T(message, "整數不可超過 16,384 位元。", "整数は 16,384 ビット以内にしてください。"),
        "Expected an integer, a fraction, or a finite decimal." =>
            T(message, "請輸入整數、分數或有限小數。", "整数、分数、または有限小数を入力してください。"),
        "Enter a single value to fill." =>
            T(message, "請只輸入一個填滿值。", "入力値は 1 つだけ指定してください。"),
        "A matrix can be exported as CSV, TSV, JSON, TXT or TEX." =>
            T(message, "矩陣只能匯出為 CSV、TSV、JSON、TXT 或 TEX。", "行列は CSV、TSV、JSON、TXT、TEX のいずれかで保存できます。"),
        "A report can be exported as TXT, JSON or TEX." =>
            T(message, "報告只能匯出為 TXT、JSON 或 TEX。", "レポートは TXT、JSON、TEX のいずれかで保存できます。"),
        "A cell is not a number Matrix Studio can write as LaTeX." =>
            T(message, "有儲存格不是 Matrix Studio 能寫成 LaTeX 的數值。", "LaTeX として書き出せない数値のセルがあります。"),
        "The output name has no LaTeX form." =>
            T(message, "這個輸出名稱沒有對應的 LaTeX 寫法。", "この出力名には LaTeX の表記がありません。"),
        "The text has characters LaTeX output does not allow." =>
            T(message, "文字含有 LaTeX 輸出不允許的字元。", "LaTeX 出力で使用できない文字が含まれています。"),
        _ => OperationText.Message(message, text) ?? message
    };

    /// <summary>The localized text of an error; expression errors are translated by their code, with the cell.</summary>
    private string ErrorText(Exception error) => error switch
    {
        SourcedExpressionException sourced =>
            ExpressionText.Describe(sourced.Detail, text, LocalizeMessage, sourced.Origin, sourced.WithCell),
        _ when ExpressionText.Find(error) is { } detail => ExpressionText.Describe(detail, text, LocalizeMessage),
        _ => LocalizeMessage(error.Message)
    };

    private void Fail(Exception error)
    {
        Message(ErrorText(error), InfoBarSeverity.Error);
        if (error is not SourcedExpressionException && ExpressionText.Find(error) is { } detail) Reveal(detail);
    }

    /// <summary>Takes the user to the cell or field an expression error came from and selects the faulty part.</summary>
    private void Reveal(ExpressionException detail)
    {
        int start = detail.Error.Position, length = Math.Max(1, detail.Error.Length);
        switch (detail.Operand)
        {
            case "A" when detail.Row > 0 && editorA is not null:
                var a = editorA;
                FocusWhenReady(a, () => ReferenceEquals(editorA, a) && a.Reveal(detail.Row - 1, detail.Column - 1, start, length));
                break;
            case "B" when detail.Row > 0 && editorB is not null:
                // On the decomposition page B sits in an expander that may be closed: open it and wait for its layout.
                var b = editorB;
                if (expanderB is { IsExpanded: false }) expanderB.IsExpanded = true;
                FocusWhenReady(b, () => ReferenceEquals(editorB, b) && b.Reveal(detail.Row - 1, detail.Column - 1, start, length));
                break;
            case "Scalar" when scalarField is not null:
                var field = scalarField;
                FocusWhenReady(field, () =>
                {
                    if (!ReferenceEquals(scalarField, field) || !field.Focus(FocusState.Programmatic)) return false;
                    int from = Math.Clamp(start, 0, field.Text.Length);
                    field.Select(from, Math.Clamp(length, 0, field.Text.Length - from));
                    return true;
                });
                break;
        }
    }
    /// <summary>Keyboard focus to matrix A (0), matrix B (1) or the scalar field (2), when the page has it.</summary>
    private void FocusInput(int target)
    {
        switch (target)
        {
            case 0 when editorA is not null:
                var a = editorA;
                FocusWhenReady(a, () => ReferenceEquals(editorA, a) && a.FocusCurrentCell());
                break;
            case 1 when editorB is not null:
                var b = editorB;
                if (expanderB is { IsExpanded: false }) expanderB.IsExpanded = true;
                FocusWhenReady(b, () => ReferenceEquals(editorB, b) && b.FocusCurrentCell());
                break;
            case 2 when scalarField is not null:
                var scalar = scalarField;
                FocusWhenReady(scalar, () =>
                {
                    if (!ReferenceEquals(scalarField, scalar) || !scalar.Focus(FocusState.Keyboard)) return false;
                    scalar.SelectAll();
                    return true;
                });
                break;
        }
    }

    /// <summary>
    /// Runs <paramref name="focus"/> once <paramref name="target"/> can take focus. An element that is in the tree
    /// and arranged is focused at once. Otherwise (a page built a moment ago and not loaded yet, or the content of
    /// an expander that has just been opened and still has no size) it waits for the element's Loaded or
    /// SizeChanged, both raised during the layout pass, and focuses from the dispatcher after that pass, when the
    /// element is arranged and visible. <paramref name="focus"/> returns false when the page changed meanwhile.
    /// </summary>
    private void FocusWhenReady(FrameworkElement target, Func<bool> focus)
    {
        if (target.IsLoaded && target.ActualHeight > 0)
        {
            focus();   // ready: no later event will come, so never wait (it could take focus at a random moment)
            return;
        }
        void Ready()
        {
            target.Loaded -= OnLoaded;
            target.SizeChanged -= OnSized;
            DispatcherQueue.TryEnqueue(() => focus());
        }
        void OnLoaded(object sender, RoutedEventArgs args) { if (target.ActualHeight > 0) Ready(); }
        void OnSized(object sender, SizeChangedEventArgs args) { if (args.NewSize.Height > 0) Ready(); }
        target.Loaded += OnLoaded;
        target.SizeChanged += OnSized;
    }

    private void Message(string message, InfoBarSeverity severity)
    {
        if (closed) return;
        Status.Message = message;
        Status.Severity = severity;
        Status.IsOpen = true;
    }
}
