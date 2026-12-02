using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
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
    private readonly string name;
    private readonly string mark;
    private readonly Dictionary<(int Row, int Column), TextBox> visible = [];
    private int firstRow, firstColumn, currentRow, currentColumn, anchorRow, anchorColumn;
    private bool extending;

    public MatrixEditor(string name, string mark, MatrixEditorModel model, LocalText text, Action<Exception> reportError,
        Action changed, Action<MatrixEditorModel> import, Action<MatrixEditorModel> export)
    {
        this.name = name;
        this.model = model;
        this.text = text;
        this.reportError = reportError;
        this.changed = changed;
        this.mark = mark;
        Spacing = 10;
        Identify(this, "editor");
        var title = new StackPanel { Orientation = Orientation.Horizontal, Spacing = 9 };
        title.Children.Add(StudioVisuals.Mark(mark));
        var heading = StudioVisuals.Section(name.EndsWith($" {mark}", StringComparison.Ordinal) ? name[..^2] : name);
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
                box.TextChanged += (_, _) => model.Cells[row][column] = box.Text;
                box.GotFocus += (_, _) =>
                {
                    currentRow = row;
                    currentColumn = column;
                    if (!extending) (anchorRow, anchorColumn) = (row, column);
                    PaintSelection();
                };
                box.Paste += async (_, args) => { args.Handled = true; await PasteAsync(); };
                box.PreviewKeyDown += (_, args) => OnKey(box, args, row, column);
                visible[(row, column)] = box;
                StudioVisuals.Place(table, box, row - firstRow, column - firstColumn);
            }
        }
        UpdateScrollBarClearance();
        PaintSelection();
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
        bool shift = (Microsoft.UI.Input.InputKeyboardSource.GetKeyStateForCurrentThread(VirtualKey.Shift) &
                      Windows.UI.Core.CoreVirtualKeyStates.Down) != 0;
        var target = args.Key switch
        {
            VirtualKey.Up => (row - 1, column),
            VirtualKey.Down or VirtualKey.Enter => (row + 1, column),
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

    private void PaintSelection()
    {
        var (top, left, bottom, right) = Selection();
        foreach (var (position, box) in visible)
        {
            var (r, c) = position;
            string style = (top != bottom || left != right) && r >= top && r <= bottom && c >= left && c <= right
                ? "StudioSelectedCellStyle" : "StudioCellStyle";
            var selectedStyle = StudioVisuals.Style(style);
            if (!ReferenceEquals(box.Style, selectedStyle)) box.Style = selectedStyle;
        }
    }

    private (int, int, int, int) Selection() => (Math.Min(anchorRow, currentRow), Math.Min(anchorColumn, currentColumn),
        Math.Max(anchorRow, currentRow), Math.Max(anchorColumn, currentColumn));

    private void Fill(string value)
    {
        if (value.Length != 0) MatrixFiles.Parse(value, "auto");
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
            var incoming = MatrixFiles.Parse(await data.GetTextAsync(), "auto");
            model.Paste(row, column, incoming);
            Refresh();
            if (visible.TryGetValue((row, column), out var box)) box.Focus(FocusState.Programmatic);
        }
        catch (Exception error) { reportError(error); }
    }
}
