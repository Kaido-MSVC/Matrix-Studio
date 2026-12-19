using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Automation.Peers;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using Microsoft.UI.Xaml.Media;
using Windows.ApplicationModel.DataTransfer;
using Windows.System;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

internal sealed class MatrixEditor : StackPanel
{
    private const int PageRows = 7;
    private const int PageColumns = 8;
    private const double CellWidth = 104;
    private const double CellHeight = 35;
    private const double ScrollBarClearance = 20;
    private readonly MatrixEditorModel model;
    private readonly LocalText text;
    private readonly Grid table = new();
    private readonly Grid columnHeaders = new();
    private readonly Grid rowHeaders = new();
    private readonly Border tableContent = new();
    private readonly Border board;
    private readonly ScrollViewer tableScroll;
    private readonly NumberBox rows;
    private readonly NumberBox columns;
    private readonly TextBlock pageInfo = new();
    private readonly Button dimensions;
    private readonly ControlRow paging = new();
    private readonly Action<Exception> reportError;
    private readonly Action changed;
    private string name;
    private readonly TextBlock heading;
    private readonly string mark;
    private readonly Dictionary<(int Row, int Column), TextBox> visible = [];
    private readonly HashSet<(int Row, int Column)> invalid = [];   // visible cells the current mode cannot evaluate
    private readonly Func<ArithmeticMode> mode;
    private readonly Func<int> precision;
    private readonly Func<string, string> localize;
    // A grid, not a horizontal StackPanel: the text column has the editor's width, so a long message wraps.
    // The gap is the icon's right margin, so text without the (collapsed) icon starts at the left edge.
    private readonly Grid interpretation = new()
    {
        ColumnDefinitions = { new ColumnDefinition { Width = GridLength.Auto }, new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) } }
    };
    private readonly FontIcon interpretationIcon = new() { Glyph = "", FontSize = 14, VerticalAlignment = VerticalAlignment.Top, Margin = new Thickness(0, 2, 6, 0) };
    private readonly TextBlock interpretationText = new() { TextWrapping = TextWrapping.Wrap, MaxLines = 3, TextTrimming = TextTrimming.CharacterEllipsis, IsTextSelectionEnabled = true };
    private readonly Microsoft.UI.Dispatching.DispatcherQueueTimer debounce;
    private int firstRow, firstColumn, currentRow, currentColumn, anchorRow, anchorColumn;
    private bool extending;

    /// <summary>The heading: "Matrix A" is shown as "Matrix" after the A mark.</summary>
    private string Shown(string title) => title.EndsWith($" {mark}", StringComparison.Ordinal) ? title[..^2] : title;

    /// <summary>The editor's title (by operation since v0.5.0); also names its cells for screen readers.</summary>
    public string Title
    {
        get => name;
        set
        {
            name = value;
            heading.Text = Shown(value);
        }
    }

    /// <param name="mode">Arithmetic mode the cells are interpreted in.</param>
    /// <param name="precision">Significant digits for interpreted values.</param>
    /// <param name="localize">Translates v0.2.0 plain-number messages.</param>
    public MatrixEditor(string name, string mark, MatrixEditorModel model, LocalText text, Action<Exception> reportError,
        Action changed, Action<MatrixEditorModel> import, Action<MatrixEditorModel> export, Action<MatrixEditorModel> copyLatex,
        Func<ArithmeticMode> mode, Func<int> precision, Func<string, string> localize)
    {
        this.name = name;
        this.model = model;
        this.text = text;
        this.reportError = reportError;
        this.changed = changed;
        this.mark = mark;
        this.mode = mode;
        this.precision = precision;
        this.localize = localize;
        debounce = Microsoft.UI.Dispatching.DispatcherQueue.GetForCurrentThread().CreateTimer();
        debounce.Interval = TimeSpan.FromMilliseconds(150);
        debounce.IsRepeating = false;
        debounce.Tick += (_, _) => Edited();
        Unloaded += (_, _) => debounce.Stop();
        Spacing = 10;
        Identify(this, "editor");
        var title = new StackPanel { Orientation = Orientation.Horizontal, Spacing = 9 };
        title.Children.Add(StudioVisuals.Mark(mark));
        heading = StudioVisuals.Section(Shown(name));
        heading.VerticalAlignment = VerticalAlignment.Center;
        title.Children.Add(heading);
        Children.Add(title);
        rows = Dimension(T("Rows", "列數", "行数"));
        columns = Dimension(T("Columns", "行數", "列数"));
        Identify(rows, "rows");
        Identify(columns, "columns");
        var sizing = new ControlRow();
        sizing.Children.Add(rows);
        sizing.Children.Add(columns);
        var sizeFlyout = new Flyout { Content = sizing };
        var resize = Button(T("Resize", "調整大小", "サイズ変更"), () =>
        {
            StudioVisuals.Commit(rows);
            StudioVisuals.Commit(columns);
            if (!double.IsFinite(rows.Value) || !double.IsFinite(columns.Value) ||
                rows.Value % 1 != 0 || columns.Value % 1 != 0)
                throw new ArgumentException("Expected whole number dimensions.");
            model.Resize((int)rows.Value, (int)columns.Value);
            Refresh();
            sizeFlyout.Hide();
        }, "resize");
        resize.VerticalAlignment = VerticalAlignment.Bottom;
        sizing.Children.Add(resize);
        dimensions = new Button { Flyout = sizeFlyout, FontFamily = (FontFamily)Application.Current.Resources["StudioNumberFont"] };
        Identify(dimensions, "dimensions");
        ToolTipService.SetToolTip(dimensions, T("Resize matrix", "調整矩陣大小", "行列のサイズを変更"));
        var tools = StudioVisuals.Toolbar();
        Identify(tools, "tools");
        tools.Content = dimensions;
        dimensions.VerticalAlignment = VerticalAlignment.Center;
        tools.PrimaryCommands.Add(Tool(T("Copy", "複製", "コピー"), Symbol.Copy, Copy, "copy"));
        var paste = StudioVisuals.Tool(T("Paste", "貼上", "貼り付け"), Symbol.Paste, $"{mark}-paste");
        paste.Click += async (_, _) => await PasteAsync();
        tools.PrimaryCommands.Add(paste);
        tools.SecondaryCommands.Add(Tool(T("Import", "匯入", "インポート"), Symbol.OpenFile, () => import(model), "import"));
        tools.SecondaryCommands.Add(Tool(T("Export", "匯出", "エクスポート"), Symbol.Save, () => export(model), "export"));
        tools.SecondaryCommands.Add(Tool(T("Copy as LaTeX", "複製為 LaTeX", "LaTeX としてコピー"), Symbol.Copy, () => copyLatex(model), "latex"));
        tools.SecondaryCommands.Add(Tool(T("Clear", "清空", "クリア"), Symbol.Clear, () => Fill(""), "clear"));
        tools.SecondaryCommands.Add(Tool(T("Reset", "重設", "リセット"), Symbol.Refresh, () =>
        {
            model.Replace([["0", "0"], ["0", "0"]]);
            Refresh();
        }, "reset"));
        var fillTools = new ControlRow();
        var fill = new TextBox { Header = T("Fill value", "填滿值", "入力値"), Text = "0", Width = 110, MaxLength = 260 };
        AutomationProperties.SetName(fill, T("Fill value", "填滿值", "入力値"));
        Identify(fill, "fill-value");
        fillTools.Children.Add(fill);
        var fillFlyout = new Flyout { Content = fillTools };
        var fillApply = Button(T("Fill", "填滿", "埋める"), () => { Fill(fill.Text); fillFlyout.Hide(); }, "fill");
        fillApply.VerticalAlignment = VerticalAlignment.Bottom;
        fillTools.Children.Add(fillApply);
        var fillTool = StudioVisuals.Tool(T("Fill", "填滿", "埋める"), Symbol.Edit, $"{mark}-fill-menu");
        // An AppBarButton does not take the focus from the pointer, and its flyout inherits that: without this, nothing can
        // be typed in the box when the flyout was opened with the mouse.
        fillTool.AllowFocusOnInteraction = true;
        fillFlyout.Opened += (_, _) => fill.SelectAll();   // typing replaces the value
        fillTool.Flyout = fillFlyout;
        tools.PrimaryCommands.Add(fillTool);
        Children.Add(tools);

        foreach (var (icon, direction, label, rowOffset, columnOffset) in new[]
        {
            ("\uE70E", "up", T("Previous rows", "上一組列", "前の行"), -PageRows, 0),
            ("\uE70D", "down", T("Next rows", "下一組列", "次の行"), PageRows, 0),
            ("\uE76B", "left", T("Previous columns", "上一組行", "前の列"), 0, -PageColumns),
            ("\uE76C", "right", T("Next columns", "下一組行", "次の列"), 0, PageColumns)
        })
        {
            var arrow = Button(label, () =>
            {
                firstRow = Math.Clamp(firstRow + rowOffset, 0, (model.Rows - 1) / PageRows * PageRows);
                firstColumn = Math.Clamp(firstColumn + columnOffset, 0, (model.Columns - 1) / PageColumns * PageColumns);
                Render();
            }, direction);
            arrow.Content = StudioVisuals.Chevron(icon);
            AutomationProperties.SetName(arrow, label);
            ToolTipService.SetToolTip(arrow, label);
            paging.Children.Add(arrow);
        }
        pageInfo.Style = StudioVisuals.Style("StudioCaptionStyle");
        pageInfo.VerticalAlignment = VerticalAlignment.Center;
        pageInfo.TextWrapping = TextWrapping.Wrap;
        paging.Children.Add(pageInfo);
        board = StudioVisuals.Bracketed(table, columnHeaders, rowHeaders);
        board.MinHeight = 120;
        tableContent.Child = board;
        tableScroll = new ScrollViewer
        {
            Content = tableContent,
            HorizontalScrollMode = ScrollMode.Enabled,
            HorizontalScrollBarVisibility = ScrollBarVisibility.Auto,
            VerticalScrollMode = ScrollMode.Disabled,
            VerticalScrollBarVisibility = ScrollBarVisibility.Disabled
        };
        Identify(tableScroll, "cells");
        tableScroll.SizeChanged += (_, _) => UpdateScrollBarClearance();
        Children.Add(tableScroll);
        // The interpretation of the focused cell: visible while typing with the keyboard, and announced by
        // screen readers as a live region (a ToolTip would show only for the pointer).
        interpretationText.Style = StudioVisuals.Style("StudioCaptionStyle");
        interpretationIcon.Style = StudioVisuals.Style("StudioErrorIconStyle");   // shown only for errors
        interpretationText.FontFamily = (FontFamily)Application.Current.Resources["StudioNumberFont"];
        interpretation.Children.Add(interpretationIcon);
        Grid.SetColumn(interpretationText, 1);
        interpretation.Children.Add(interpretationText);
        interpretation.Visibility = Visibility.Collapsed;
        Identify(interpretationText, "interpretation");
        AutomationProperties.SetLiveSetting(interpretationText, AutomationLiveSetting.Polite);
        Children.Add(interpretation);
        Children.Add(paging);
        Refresh();
    }

    private string T(string en, string zh, string ja) => text.Get(en, zh, ja);
    private static NumberBox Dimension(string label) => new()
    {
        Header = label, Minimum = 1, Maximum = 2000, SmallChange = 1,
        SpinButtonPlacementMode = NumberBoxSpinButtonPlacementMode.Compact, Width = 90
    };

    private void Identify(DependencyObject element, string id) =>
        AutomationProperties.SetAutomationId(element, $"{mark}-{id}");

    private AppBarButton Tool(string label, Symbol icon, Action action, string id)
    {
        var tool = StudioVisuals.Tool(label, icon, $"{mark}-{id}");
        tool.Click += (_, _) => { try { action(); } catch (Exception error) { reportError(error); } };
        return tool;
    }

    private Button Button(string label, Action action, string id)
    {
        var button = new Button { Content = label, VerticalAlignment = VerticalAlignment.Center };
        Identify(button, id);
        button.Click += (_, _) =>
        {
            try { action(); }
            catch (Exception error) { reportError(error); }
        };
        return button;
    }

    public void Refresh()
    {
        firstRow = Math.Min(firstRow, (model.Rows - 1) / PageRows * PageRows);
        firstColumn = Math.Min(firstColumn, (model.Columns - 1) / PageColumns * PageColumns);
        currentRow = Math.Clamp(currentRow, 0, model.Rows - 1);
        currentColumn = Math.Clamp(currentColumn, 0, model.Columns - 1);
        anchorRow = currentRow;
        anchorColumn = currentColumn;
        rows.Value = model.Rows;
        columns.Value = model.Columns;
        Render();
        changed();
    }

    private void Render()
    {
        visible.Clear();
        invalid.Clear();
        table.Children.Clear();
        table.RowDefinitions.Clear();
        table.ColumnDefinitions.Clear();
        columnHeaders.Children.Clear();
        columnHeaders.ColumnDefinitions.Clear();
        rowHeaders.Children.Clear();
        rowHeaders.RowDefinitions.Clear();
        int lastRow = Math.Min(model.Rows, firstRow + PageRows);
        int lastColumn = Math.Min(model.Columns, firstColumn + PageColumns);
        pageInfo.Text = $"{firstRow + 1}–{lastRow} / {model.Rows}  ·  {firstColumn + 1}–{lastColumn} / {model.Columns}";
        paging.Visibility = model.Rows > PageRows || model.Columns > PageColumns ? Visibility.Visible : Visibility.Collapsed;
        ((Button)paging.Children[0]).IsEnabled = firstRow > 0;
        ((Button)paging.Children[1]).IsEnabled = lastRow < model.Rows;
        ((Button)paging.Children[2]).IsEnabled = firstColumn > 0;
        ((Button)paging.Children[3]).IsEnabled = lastColumn < model.Columns;
        dimensions.Content = $"{model.Rows} × {model.Columns}";
        AutomationProperties.SetName(dimensions, $"{T("Resize matrix", "調整矩陣大小", "行列のサイズを変更")} {dimensions.Content}");
        for (int c = firstColumn; c < lastColumn; c++)
        {
            table.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(CellWidth) });
            columnHeaders.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(CellWidth) });
            var coordinate = Coordinate(c + 1);
            coordinate.HorizontalAlignment = HorizontalAlignment.Right;
            coordinate.MinWidth = 0;
            coordinate.Margin = new Thickness(0, 0, 8, 0);
            StudioVisuals.Place(columnHeaders, coordinate, 0, c - firstColumn);
        }
        for (int r = firstRow; r < lastRow; r++)
        {
            table.RowDefinitions.Add(new RowDefinition { Height = new GridLength(CellHeight) });
            rowHeaders.RowDefinitions.Add(new RowDefinition { Height = new GridLength(CellHeight) });
            StudioVisuals.Place(rowHeaders, Coordinate(r + 1), r - firstRow, 0);
            for (int c = firstColumn; c < lastColumn; c++)
            {
                int row = r, column = c;
                var box = new TextBox { Text = model.Cells[row][column], Style = StudioVisuals.Style("StudioCellStyle") };
                AutomationProperties.SetName(box, $"{name} {T("row", "第", "行")} {row + 1}, {T("column", "欄", "列")} {column + 1}");
                Identify(box, $"{row + 1}-{column + 1}");
                box.TextChanged += (_, _) =>
                {
                    model.Cells[row][column] = box.Text;
                    debounce.Stop();
                    debounce.Start();
                };
                box.GotFocus += (_, _) =>
                {
                    currentRow = row;
                    currentColumn = column;
                    if (!extending) (anchorRow, anchorColumn) = (row, column);
                    PaintSelection();
                    debounce.Stop();
                    Edited();
                };
                box.Paste += async (_, args) => { args.Handled = true; await PasteAsync(); };
                box.PreviewKeyDown += (_, args) => OnKey(box, args, row, column);
                visible[(row, column)] = box;
                StudioVisuals.Place(table, box, row - firstRow, column - firstColumn);
            }
        }
        UpdateScrollBarClearance();
        PaintSelection();
        Reinterpret();
    }

    /// <summary>After typing, or on the way to another cell: the cells are read again, and the window looks for a parameter (v0.9.0).</summary>
    private void Edited()
    {
        Reinterpret();
        changed();
    }

    /// <summary>
    /// Re-reads the visible cells in the current mode: a red frame on cells that cannot be evaluated, and the
    /// interpretation line for the current cell. Call it when the arithmetic mode changes.
    /// </summary>
    public void Reinterpret()
    {
        foreach (var (position, box) in visible)
            MarkCell(position, box, model.Cells[position.Row][position.Column]);
        var line = ExpressionText.Interpretation($"{mark}[{currentRow + 1},{currentColumn + 1}]",
            model.Cells[currentRow][currentColumn], mode(), precision(), text, localize);
        if (line is not { } shown)
        {
            interpretation.Visibility = Visibility.Collapsed;
            interpretationText.Text = "";
            return;
        }
        bool changedText = interpretationText.Text != shown.Text;
        interpretationText.Text = shown.Text;
        interpretationIcon.Visibility = shown.IsError ? Visibility.Visible : Visibility.Collapsed;
        interpretationText.Style = StudioVisuals.Style(shown.IsError ? "StudioErrorCaptionStyle" : "StudioCaptionStyle");
        interpretation.Visibility = Visibility.Visible;
        if (changedText)
            FrameworkElementAutomationPeer.FromElement(interpretationText)?.RaiseAutomationEvent(AutomationEvents.LiveRegionChanged);
    }

    /// <summary>Red frame and help text on a non-blank cell that the current mode cannot evaluate.</summary>
    private void MarkCell((int Row, int Column) position, TextBox box, string value)
    {
        var info = string.IsNullOrWhiteSpace(value) ? null : MatrixExpression.Interpret(value, mode());
        if (info is { IsValid: false })
        {
            invalid.Add(position);
            AutomationProperties.SetHelpText(box, ExpressionText.Describe(info.Error, text, localize));
        }
        else
        {
            invalid.Remove(position);
            box.ClearValue(AutomationProperties.HelpTextProperty);
        }
        ApplyStyle(position, box);
    }

    /// <summary>
    /// The cell style for its state: selected (part of a multi-cell selection) and/or invalid. The styles take their
    /// colors from {ThemeResource}, so the frame follows the element's theme.
    /// </summary>
    private void ApplyStyle((int Row, int Column) position, TextBox box)
    {
        var (top, left, bottom, right) = Selection();
        bool selected = (top != bottom || left != right) && position.Row >= top && position.Row <= bottom &&
                        position.Column >= left && position.Column <= right;
        bool bad = invalid.Contains(position);
        var style = StudioVisuals.Style((selected, bad) switch
        {
            (true, true) => "StudioSelectedInvalidCellStyle",
            (true, false) => "StudioSelectedCellStyle",
            (false, true) => "StudioInvalidCellStyle",
            _ => "StudioCellStyle"
        });
        if (!ReferenceEquals(box.Style, style)) box.Style = style;
    }

    /// <summary>
    /// Shows a cell (paging to it if needed), focuses it and selects the characters [start, start + length),
    /// for example the part of an expression that failed.
    /// </summary>
    public bool Reveal(int row, int column, int start, int length, FocusState how = FocusState.Programmatic)
    {
        if (row < 0 || row >= model.Rows || column < 0 || column >= model.Columns) return false;
        if (!visible.ContainsKey((row, column)))
        {
            firstRow = row / PageRows * PageRows;
            firstColumn = column / PageColumns * PageColumns;
            Render();
        }
        var box = visible[(row, column)];
        (currentRow, currentColumn, anchorRow, anchorColumn) = (row, column, row, column);
        bool focused = box.Focus(how);
        int from = Math.Clamp(start, 0, box.Text.Length);
        box.Select(from, Math.Clamp(length, 0, box.Text.Length - from));
        PaintSelection();
        Reinterpret();
        return focused;
    }

    private static TextBlock Coordinate(int number)
    {
        var label = StudioVisuals.Caption(number.ToString(System.Globalization.CultureInfo.InvariantCulture));
        label.FontSize = 11;
        label.HorizontalAlignment = HorizontalAlignment.Center;
        label.VerticalAlignment = VerticalAlignment.Center;
        label.MinWidth = 22;
        label.TextAlignment = TextAlignment.Center;
        return label;
    }

    private void UpdateScrollBarClearance()
    {
        double matrixWidth = table.ColumnDefinitions.Count * CellWidth + 80;
        double bottom = tableScroll.ActualWidth > 0 && matrixWidth > tableScroll.ActualWidth ? ScrollBarClearance : 0;
        if (tableContent.Padding.Bottom != bottom)
            tableContent.Padding = new Thickness(0, 0, 0, bottom);
    }

    private void OnKey(TextBox box, KeyRoutedEventArgs args, int row, int column)
    {
        bool shift = IsDown(VirtualKey.Shift);
        var target = args.Key switch
        {
            VirtualKey.Up => (row - 1, column),
            VirtualKey.Down => (row + 1, column),
            // Ctrl+Enter is the Calculate shortcut: leave it unhandled so the keyboard accelerator runs.
            VirtualKey.Enter when !IsDown(VirtualKey.Control) => (row + 1, column),
            VirtualKey.Left when shift || box.SelectionStart == 0 => (row, column - 1),
            VirtualKey.Right when shift || box.SelectionStart + box.SelectionLength == box.Text.Length => (row, column + 1),
            VirtualKey.Tab when shift && column > 0 => (row, column - 1),
            VirtualKey.Tab when shift && row > 0 => (row - 1, model.Columns - 1),
            VirtualKey.Tab when !shift && column < model.Columns - 1 => (row, column + 1),
            VirtualKey.Tab when !shift && row < model.Rows - 1 => (row + 1, 0),
            _ => (row, column)
        };
        if (target == (row, column) || target.Item1 < 0 || target.Item1 >= model.Rows ||
            target.Item2 < 0 || target.Item2 >= model.Columns) return;
        args.Handled = true;
        extending = shift && args.Key != VirtualKey.Tab;
        if (!visible.ContainsKey(target))
        {
            firstRow = target.Item1 / PageRows * PageRows;
            firstColumn = target.Item2 / PageColumns * PageColumns;
            Render();
        }
        visible[target].Focus(FocusState.Keyboard);
        if (!extending) visible[target].SelectAll();
        extending = false;
    }

    private static bool IsDown(VirtualKey key) =>
        (Microsoft.UI.Input.InputKeyboardSource.GetKeyStateForCurrentThread(key) & Windows.UI.Core.CoreVirtualKeyStates.Down) != 0;

    /// <summary>Moves keyboard focus to the current cell (paging to it if needed) and selects its text.</summary>
    public bool FocusCurrentCell() => Reveal(currentRow, currentColumn, 0, int.MaxValue, FocusState.Keyboard);

    private void PaintSelection()
    {
        foreach (var (position, box) in visible) ApplyStyle(position, box);
    }

    private (int, int, int, int) Selection() => (Math.Min(anchorRow, currentRow), Math.Min(anchorColumn, currentColumn),
        Math.Max(anchorRow, currentRow), Math.Max(anchorColumn, currentColumn));

    /// <summary>Fills every cell with one value (blank for Clear). The value may be an expression such as pi.</summary>
    private void Fill(string value)
    {
        if (value.Trim().Length != 0)
        {
            string[][] cells;
            try { cells = MatrixFiles.ParseCells(value, mode()); }
            catch (ArgumentException error) when (error.InnerException is ExpressionException detail)
            {
                throw new SourcedExpressionException(T("Fill value", "填滿值", "入力値"), false, detail);
            }
            if (cells is not [[var single]])
                throw new ArgumentException("Enter a single value to fill.");
            value = single;
        }
        foreach (var row in model.Cells) Array.Fill(row, value);
        Refresh();
    }

    private void Copy()
    {
        var (top, left, bottom, right) = Selection();
        var data = top == bottom && left == right ? model.Cells :
            model.Cells[top..(bottom + 1)].Select(row => row[left..(right + 1)]).ToArray();
        var package = new DataPackage();
        package.SetText(MatrixFiles.Format(data, "tsv"));
        Clipboard.SetContent(package);
    }

    private async Task PasteAsync()
    {
        try
        {
            var data = Clipboard.GetContent();
            if (!data.Contains(StandardDataFormats.Text)) return;
            var (row, column, _, _) = Selection();
            string pasted = await data.GetTextAsync();
            string[][] incoming;
            try { incoming = MatrixFiles.ParseCells(pasted, mode()); }
            catch (ArgumentException error) when (error.InnerException is ExpressionException detail)
            {
                throw new SourcedExpressionException(T("Clipboard", "剪貼簿", "クリップボード"), true, detail);
            }
            model.Paste(row, column, incoming);
            Refresh();
            if (visible.TryGetValue((row, column), out var box)) box.Focus(FocusState.Programmatic);
        }
        catch (Exception error) { reportError(error); }
    }
}
