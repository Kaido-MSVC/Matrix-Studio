using System.Collections.ObjectModel;
using System.ComponentModel;
using System.Diagnostics;
using System.Text.Json;
using MatrixStudio.Core;

namespace MatrixStudio.Gui;

public sealed class MatrixEditorModel(string[][] initial)
{
    public string[][] Cells { get; private set; } = initial;
    public int Rows => Cells.Length;
    public int Columns => Cells[0].Length;

    public void Replace(string[][] cells) => Cells = cells.Select(row => (string[])row.Clone()).ToArray();

    public void Resize(int rows, int columns)
    {
        if (rows is < 1 or > 2000 || columns is < 1 or > 2000 || (long)rows * columns > 1_000_000)
            throw new ArgumentException("Dimensions must be 1–2,000 per axis, at most 1,000,000 cells.");
        var resized = new string[rows][];
        for (int r = 0; r < rows; r++)
        {
            resized[r] = new string[columns];
            Array.Fill(resized[r], "0");
            if (r < Rows) Array.Copy(Cells[r], resized[r], Math.Min(columns, Columns));
        }
        Cells = resized;
    }

    public void Paste(int row, int column, string[][] incoming)
    {
        int rows = Math.Max(Rows, row + incoming.Length);
        int columns = Math.Max(Columns, column + incoming[0].Length);
        if (rows != Rows || columns != Columns) Resize(rows, columns);
        for (int r = 0; r < incoming.Length; r++)
            Array.Copy(incoming[r], 0, Cells[row + r], column, incoming[r].Length);
    }
}

/// <param name="MinorRow">minor: row i (v0.5.0; missing in older files, read as "1").</param>
/// <param name="MinorColumn">minor: column j (v0.5.0).</param>
/// <param name="ExpandAlongColumn">cofactor-expansion: along a column rather than a row (v0.5.0).</param>
/// <param name="ExpansionIndex">cofactor-expansion: the row or column number (v0.5.0).</param>
/// <param name="IntegerBasis">Exact subspaces, null space, independence, eigen and jordan: integer basis vectors (v0.5.0).</param>
public sealed record WorkspaceOptions(string Scalar, string Exponent, string Rows, string Columns,
    string Minimum, string Maximum, string Seed, string Tolerance, bool ShowSteps,
    string MinorRow = "1", string MinorColumn = "1", bool ExpandAlongColumn = false, string ExpansionIndex = "1",
    bool IntegerBasis = false);
public sealed record WorkspaceFile(int Version, string[][] A, string[][] B, string Mode, string Operation,
    WorkspaceOptions? Options = null);
/// <param name="Request">The request that produced Result: a LaTeX report writes its input matrices.</param>
public sealed record HistoryEntry(string Operation, CalculationResult Result, CalculationStatistics Statistics, CalculationRequest Request);
/// <param name="ExactDisplay">Exact results: 0 fractions (default), 1 repeating decimals. Missing in v0.2.0 files.</param>
/// <param name="LatexEnvironment">LaTeX matrices: 0 bmatrix (default), 1 pmatrix. Missing in v0.3.0 files.</param>
/// <param name="ExportFormat">The file type last used to export a matrix, listed first next time. Missing in v0.3.0 files.</param>
public sealed record Preferences(int Theme = 0, string Language = "system", int Precision = 10,
    int X = 0, int Y = 0, int Width = 1220, int Height = 850, int ExactDisplay = 0, int LatexEnvironment = 0,
    string ExportFormat = "csv")
{
    /// <summary>The matrix export file types, in their usual order.</summary>
    public static readonly string[] MatrixFormats = ["csv", "tsv", "json", "txt", "tex"];

    /// <summary>
    /// The export file types with the last used one first. The save dialog preselects the first type, and where an
    /// extension is not registered with Windows (.tex usually is not) a typed "x.tex" would otherwise get the
    /// preselected type's extension appended. An unknown or missing value keeps the usual order.
    /// </summary>
    public string[] ExportFormats() => Ordered(MatrixFormats);

    /// <summary>The report file types, in their usual order.</summary>
    public static readonly string[] ReportFormats = ["txt", "json", "tex"];

    /// <summary>
    /// The report file types, with the remembered type first when it is one of them. Reports and matrix exports
    /// share one remembered type (ExportFormat): a report saved as TEX lists TEX first for matrices too, and the
    /// other way round; a remembered CSV or TSV keeps the usual report order.
    /// </summary>
    public string[] ReportFormatsOrdered() => Ordered(ReportFormats);

    private string[] Ordered(string[] formats) =>
        formats.Contains(ExportFormat) ? [ExportFormat, .. formats.Where(format => format != ExportFormat)] : formats;
}

public sealed class WorkspaceViewModel : INotifyPropertyChanged
{
    private static readonly JsonSerializerOptions settings = new() { MaxDepth = 6, WriteIndented = true };
    private CancellationTokenSource? active;
    private Task? abandoned;   // a cancelled calculation whose library call is still finishing
    private bool closing;

    public MatrixEditorModel A { get; } = new([["2", "1"], ["1", "3"]]);
    public MatrixEditorModel B { get; } = new([["1", "0"], ["0", "1"]]);
    public ObservableCollection<HistoryEntry> History { get; } = [];
    public CalculationResult? Result { get; set; }
    public CalculationStatistics? Statistics { get; set; }
    public bool IsBusy => active is not null;
    /// <summary>
    /// True while a cancelled calculation is still running in the background. Math.NET calls such as SVD
    /// cannot be interrupted, so a new calculation waits until it ends rather than running two at once.
    /// </summary>
    public bool IsFinishingCancelled => abandoned is not null;
    public bool CanCalculate => !IsBusy && !IsFinishingCancelled && !closing;
    public event PropertyChangedEventHandler? PropertyChanged;

    public void Swap()
    {
        string[][] previous = A.Cells;
        A.Replace(B.Cells);
        B.Replace(previous);
    }

    public async Task<CalculationResult> CalculateAsync(CalculationRequest request)
    {
        if (!CanCalculate) throw new InvalidOperationException("A calculation is already running.");
        var source = new CancellationTokenSource();
        active = source;
        PropertyChanged?.Invoke(this, new(nameof(IsBusy)));
        var work = Task.Run(() =>
        {
            // Times the Core call only: no task scheduling, UI rendering or history bookkeeping.
            long start = Stopwatch.GetTimestamp();
            var value = MatrixEngine.Calculate(request, source.Token);
            return (value, Stopwatch.GetElapsedTime(start));
        }, source.Token);
        try
        {
            // Cancel ends this wait at once; the work itself only stops at Core's next check.
            var (result, elapsed) = await work.WaitAsync(source.Token);
            source.Token.ThrowIfCancellationRequested();   // cancelled just as it finished: discard
            Result = result;
            Statistics = CalculationStatistics.From(request, result, elapsed);
            History.Insert(0, new(request.Operation, result, Statistics, request));
            if (History.Count > 15) History.RemoveAt(History.Count - 1);
            while (History.Count > 1 && History.Sum(HistoryCells) > HistoryCellLimit)
                History.RemoveAt(History.Count - 1);
            return result;
        }
        finally
        {
            active = null;
            if (work.IsCompleted)
            {
                _ = work.Exception;   // marks a fault as observed when the cancelled wait won the race
                source.Dispose();
            }
            else abandoned = FinishAbandonedAsync(work, source);
            if (!closing) PropertyChanged?.Invoke(this, new(nameof(IsBusy)));
        }
    }

    /// <summary>Lets a cancelled calculation run out, observes its outcome, then allows new calculations.</summary>
    private async Task FinishAbandonedAsync(Task work, CancellationTokenSource source)
    {
        try { await work; }
        catch (Exception) { }   // the result was discarded; its failure or cancellation is expected and not reported
        finally
        {
            source.Dispose();
            abandoned = null;
            if (!closing) PropertyChanged?.Invoke(this, new(nameof(IsFinishingCancelled)));
        }
    }

    /// <summary>Completes when no cancelled calculation is still running (for tests and orderly shutdown).</summary>
    public Task WhenIdleAsync() => abandoned ?? Task.CompletedTask;

    /// <summary>The most cells the history keeps (results, steps and inputs together); the newest entry always stays.</summary>
    public const long HistoryCellLimit = 100_000;

    /// <summary>
    /// Cells an entry holds: its outputs and step snapshots, and the input matrices of its request (the editor's
    /// cells copied at calculation time, so a large input with a one-cell result still counts in full).
    /// </summary>
    public static long HistoryCells(HistoryEntry entry) =>
        CellCount(entry.Result) + CellCount(entry.Request.A) + CellCount(entry.Request.B);

    private static long CellCount(string[][]? cells) => cells is null ? 0 : cells.Sum(row => (long)(row?.Length ?? 0));

    private static long CellCount(CalculationResult result) =>
        result.Outputs.Sum(item => item.Cells.Sum(row => (long)row.Length)) +
        (result.Cases ?? []).Sum(item => item.Outputs.Sum(output => output.Cells.Sum(row => (long)row.Length))) +
        result.Steps.Sum(item => item.Snapshot.Cells.Sum(row => (long)row.Length));

    public void Cancel() => active?.Cancel();
    public void Close()
    {
        closing = true;
        Cancel();
    }

    public static WorkspaceFile ReadWorkspace(string path)
    {
        var data = JsonSerializer.Deserialize<WorkspaceFile>(MatrixFiles.ReadText(path), settings);
        if (data is null || data.Version is not (1 or 2 or 3 or 4 or 5 or 6 or 7) || data.Mode is not ("float" or "exact") ||
            !MatrixEngine.Operations.Contains(data.Operation))
            throw new InvalidDataException("Unsupported workspace data.");
        static void Check(string[][] cells)
        {
            if (cells is not { Length: > 0 and <= 2000 } || cells[0] is not { Length: > 0 and <= 2000 } ||
                (long)cells.Length * cells[0].Length > 1_000_000 ||
                cells.Any(row => row?.Length != cells[0].Length || row.Any(cell => cell is null || cell.Length > 10_000)))
                throw new InvalidDataException("Invalid workspace matrix dimensions or cell size.");
        }
        Check(data.A);
        Check(data.B);
        if (data.Options is { } option &&
            new[] { option.Scalar, option.Exponent, option.Rows, option.Columns, option.Minimum, option.Maximum,
                option.Seed, option.Tolerance, option.MinorRow, option.MinorColumn, option.ExpansionIndex }
                .Any(value => value is null || value.Length > 260))
            throw new InvalidDataException("Invalid workspace settings.");
        return data;
    }

    /// <summary>
    /// Workspace format version: 1 only when v0.2.0 could calculate every non-blank matrix cell and the scalar in the
    /// saved mode (a plain number its parser accepts: 1/3 in exact mode but not in floating point, 1e3 in floating
    /// point but not in exact mode); otherwise 2. v0.2.0 then refuses such a workspace when opening it, instead of
    /// failing later at Calculate. Blank cells stay version 1, as v0.2.0 saved them too. The text is saved as typed.
    /// </summary>
    public static int VersionFor(string[][] a, string[][] b, string? scalar, ArithmeticMode mode) => VersionFor("", a, b, scalar, mode);

    /// <summary>
    /// Workspace format version with the operation: 7 for what only v0.9.0 reads (a parameter in A, B or the scalar, in
    /// either mode, and substitute; v0.8.0 refuses version 7 when opening it, decision D13; its fields are those of
    /// version 6), 6 for what only v0.8.0 calculates (its new operations, and the new
    /// exact modes of older ones; v0.7.0 refuses version 6 when opening it, decision D13), 5 for a v0.7.0 operation in either mode (v0.6.0 refuses version 5
    /// when opening it, decision D15), 4 for what only v0.6.0 and later calculate (char-poly, exact eigen; v0.5.0
    /// refuses version 4 when opening it, decision D9), 3 for a v0.5.0 operation (v0.4.0 refuses it by name
    /// either way; the number says what the file needs), otherwise the version-1/2 rule above, so v0.4.0 still opens
    /// it. Floating-point eigen keeps that rule: v0.5.0 calculates it as before.
    /// </summary>
    public static int VersionFor(string operation, string[][] a, string[][] b, string? scalar, ArithmeticMode mode)
    {
        if (OperationText.NeedsV090(operation, a, b, scalar)) return 7;
        if (OperationText.NeedsV080(operation, mode)) return 6;
        if (OperationText.NeedsV070(operation)) return 5;
        if (OperationText.NeedsV060(operation, mode)) return 4;
        if (OperationText.IsNew(operation)) return 3;
        bool Plain(string? cell) => string.IsNullOrWhiteSpace(cell) ||
            MatrixExpression.Interpret(cell, mode) is { IsValid: true, IsPlainNumber: true };
        bool expressions = !Plain(scalar) || a.Concat(b).Any(row => !row.All(Plain));
        return expressions ? 2 : 1;
    }

    public static void SaveWorkspace(string path, WorkspaceFile snapshot) =>
        MatrixFiles.WriteText(path, JsonSerializer.Serialize(snapshot, settings), true);

    public static Preferences ReadPreferences(string path) =>
        JsonSerializer.Deserialize<Preferences>(MatrixFiles.ReadText(path), settings) ?? new();

    public static void SavePreferences(string path, Preferences value) =>
        MatrixFiles.WriteText(path, JsonSerializer.Serialize(value, settings), true);
}
