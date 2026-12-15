namespace MatrixStudio.Core

open System
open System.IO
open System.Text
open System.Text.Json
open System.Threading

/// The size of a matrix file as counted before parsing: the non-blank rows, the columns of the longest row and all
/// cells. A file with rows of different lengths is refused later, by the parser.
[<Struct>]
type internal ScannedSize = { Rows: int64; Columns: int64; Cells: int64 }

/// Counts the rows and columns of delimited text with the rules of MatrixFiles.readRows and splitCells, from
/// characters fed in any portions and without creating strings. The first non-blank line picks Tab, comma or white
/// space ("auto"); blank lines are skipped; like splitCells, a separator inside quotes still separates.
type internal TextScanner(format: string) =
    let mutable delimiter = match format with "csv" -> ',' | "tsv" -> '\t' | "auto" -> '\000' | _ -> ' '
    let mutable rows, columns, cells = 0L, 0L, 0L
    // The current line.
    let mutable tabs, commas, runs = 0L, 0L, 0L
    let mutable inRun, blank, afterReturn = false, true, false

    let endLine () =
        if not blank then
            if delimiter = '\000' then delimiter <- if tabs > 0L then '\t' elif commas > 0L then ',' else ' '
            let count = match delimiter with '\t' -> tabs + 1L | ',' -> commas + 1L | _ -> runs
            rows <- rows + 1L
            columns <- max columns count
            cells <- cells + count
        tabs <- 0L
        commas <- 0L
        runs <- 0L
        inRun <- false
        blank <- true

    member _.Feed(text: ReadOnlySpan<char>) =
        for i in 0 .. text.Length - 1 do
            let c = text[i]
            // Lines end with \n, \r or \r\n, as TextReader.ReadLine splits them.
            if c = '\n' then
                if not afterReturn then endLine ()
                afterReturn <- false
            elif c = '\r' then
                endLine ()
                afterReturn <- true
            else
                afterReturn <- false
                if c = '\t' || c = ' ' then
                    if c = '\t' then tabs <- tabs + 1L
                    inRun <- false
                else
                    if c = ',' then commas <- commas + 1L
                    if not inRun then
                        runs <- runs + 1L
                        inRun <- true
                    if blank && not (Char.IsWhiteSpace c) then blank <- false

    member _.Finish() =
        endLine ()
        { Rows = rows; Columns = columns; Cells = cells }

module internal Prescan =
    let private bufferSize = 64 * 1024
    /// A JSON token (or a gap between tokens) longer than this ends the scan; the parser then decides.
    let private longestToken = 1024 * 1024

    let text (reader: TextReader) format (token: CancellationToken) =
        let scanner = TextScanner format
        let buffer = Array.zeroCreate<char> bufferSize
        let mutable count = reader.Read(buffer, 0, buffer.Length)
        while count > 0 do
            token.ThrowIfCancellationRequested()
            scanner.Feed(ReadOnlySpan(buffer, 0, count))
            count <- reader.Read(buffer, 0, buffer.Length)
        scanner.Finish()

    /// Counts the elements of a JSON array and of the arrays in it, without reading a value. Malformed JSON ends the
    /// scan with what was counted so far: the parser reports the error.
    let json (stream: Stream) (token: CancellationToken) =
        let mutable buffer = Array.zeroCreate<byte> bufferSize
        let mutable filled = 0
        let mutable state = JsonReaderState(JsonReaderOptions(MaxDepth = 4))
        let mutable rows, columns, cells, rowCells = 0L, 0L, 0L, 0L
        let mutable inRow, stop = false, false
        try
            while not stop do
                token.ThrowIfCancellationRequested()
                let received = stream.Read(buffer, filled, buffer.Length - filled)
                let final = received = 0
                filled <- filled + received
                let mutable reader = Utf8JsonReader(ReadOnlySpan(buffer, 0, filled), final, state)
                while not stop && reader.Read() do
                    let kind = reader.TokenType
                    let closing = kind = JsonTokenType.EndArray || kind = JsonTokenType.EndObject
                    match reader.CurrentDepth with
                    | 0 -> if kind <> JsonTokenType.StartArray then stop <- true   // the end, or not an array
                    | 1 when not closing ->
                        rows <- rows + 1L
                        inRow <- kind = JsonTokenType.StartArray
                        rowCells <- 0L
                    | 2 when inRow && not closing ->
                        rowCells <- rowCells + 1L
                        cells <- cells + 1L
                        columns <- max columns rowCells
                    | _ -> ()
                state <- reader.CurrentState
                let consumed = int reader.BytesConsumed
                Buffer.BlockCopy(buffer, consumed, buffer, 0, filled - consumed)
                filled <- filled - consumed
                if final then stop <- true
                elif filled = buffer.Length then
                    if buffer.Length >= longestToken then stop <- true
                    else Array.Resize(&buffer, buffer.Length * 2)
        with :? JsonException -> ()
        { Rows = rows; Columns = columns; Cells = cells }

/// A matrix file that passed the size check of MatrixFiles.Open but is not parsed yet. It keeps the file open, so
/// what Read parses is what was counted.
[<Sealed; AllowNullLiteral>]
type MatrixSource internal (stream: FileStream, rows: int, columns: int, parse: CancellationToken -> string array array) =
    /// The non-blank rows.
    member _.Rows = rows
    /// The columns of the longest row.
    member _.Columns = columns
    /// Parses the file; like MatrixFiles.Load, it fails for cells that are not numbers and rows of different lengths.
    member _.Read(token: CancellationToken) = parse token
    member _.Dispose() = stream.Dispose()
    interface IDisposable with
        member this.Dispose() = this.Dispose()

/// Passes UTF-8 bytes on to a TextWriter, so JsonSerializer can write to one without building the whole text.
type internal TextWriterStream(writer: TextWriter) =
    inherit Stream()
    let decoder = Encoding.UTF8.GetDecoder()
    let mutable chars = Array.zeroCreate<char> 1024
    override _.CanRead = false
    override _.CanSeek = false
    override _.CanWrite = true
    override _.Length = raise (NotSupportedException())
    override _.Position with get () = raise (NotSupportedException()) and set _ = raise (NotSupportedException())
    override _.Read(_: byte array, _: int, _: int) : int = raise (NotSupportedException())
    override _.Seek(_, _) = raise (NotSupportedException())
    override _.SetLength _ = raise (NotSupportedException())
    override _.Flush() = ()
    override this.Write(buffer: byte array, offset: int, count: int) = this.Write(ReadOnlySpan<byte>(buffer, offset, count))
    override _.Write(bytes: ReadOnlySpan<byte>) =
        // The decoder keeps the first bytes of a character split between two writes.
        let needed = Encoding.UTF8.GetMaxCharCount bytes.Length
        if chars.Length < needed then chars <- Array.zeroCreate needed
        let count = decoder.GetChars(bytes, Span<char>(chars), false)
        writer.Write(chars, 0, count)

/// Passes bytes on to a stream and fails once more than the limit were written.
type internal LimitedStream(inner: Stream, maxBytes: int64) =
    inherit Stream()
    let mutable written = 0L
    override _.CanRead = false
    override _.CanSeek = false
    override _.CanWrite = true
    override _.Length = raise (NotSupportedException())
    override _.Position with get () = raise (NotSupportedException()) and set _ = raise (NotSupportedException())
    override _.Read(_: byte array, _: int, _: int) : int = raise (NotSupportedException())
    override _.Seek(_, _) = raise (NotSupportedException())
    override _.SetLength _ = raise (NotSupportedException())
    override _.Flush() = inner.Flush()
    override this.Write(buffer: byte array, offset: int, count: int) = this.Write(ReadOnlySpan<byte>(buffer, offset, count))
    override _.Write(bytes: ReadOnlySpan<byte>) =
        written <- written + int64 bytes.Length
        if written > maxBytes then Limits.fail $"Output exceeds {maxBytes / 1048576L} MiB."
        inner.Write bytes
