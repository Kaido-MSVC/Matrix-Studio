namespace MatrixStudio.Core.Tests

open System
open System.IO
open System.Text
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Random matrix files (fixed seed): counting before parsing (MatrixFiles.Open) must reach the conclusion of the parser
/// (risk R5 of v0.7.0): the same size, accepted or refused alike, no other exception and no large allocation.
[<TestClass>]
type PrescanFuzzTests() =
    let none = CancellationToken.None
    /// Small limits, so that random files are on both sides of them.
    let limits = SizeLimits(12, 60, 12, 1048576L)
    let wide = SizeLimits.Default

    let pick (random: Random) (items: 'a array) = items[random.Next items.Length]

    let cell (random: Random) =
        match random.Next 24 with
        | 0 -> "\"1\"" | 1 -> "\"'1/2\"" | 2 -> "\"1,2\"" | 3 -> "\"3\t4\"" | 4 -> "\"" | 5 -> "" | 6 -> "x" | 7 -> " 7 "
        | 8 -> "1e5" | 9 -> "-1/3" | 10 -> "1 2" | 11 -> "\u3000" | 12 -> "NaN" | 13 -> "\000" | 14 -> "💥"
        | _ -> string (random.Next 100)

    let delimited (random: Random) =
        let separator = pick random [| ","; ","; "\t"; " "; "  "; ";" |]
        let columns = 1 + random.Next 14
        let lineEnds = [| "\n"; "\r\n"; "\r" |]
        let lineEnd = pick random lineEnds
        let clean = random.Next 3 = 0
        let sb = StringBuilder()
        for _ in 1 .. random.Next 15 do
            if not clean && random.Next 8 = 0 then sb.Append(pick random [| ""; "  "; "\t"; "\u3000"; "\u00a0"; "\u0085" |]) |> ignore
            else
                let count = if not clean && random.Next 8 = 0 then random.Next 16 else columns
                sb.Append(String.Join(separator, Array.init count (fun _ -> if clean then string (random.Next 100) else cell random))) |> ignore
            sb.Append(if clean || random.Next 6 > 0 then lineEnd else pick random lineEnds) |> ignore
        // Longer than the 64 Ki characters the scan reads at a time.
        if random.Next 40 = 0 then sb.Insert(random.Next(sb.Length + 1), String(pick random [| ' '; '1'; ','; '\n' |], 65_530 + random.Next 12)) |> ignore
        sb.ToString()

    let json (random: Random) =
        let sb = StringBuilder()
        let clean = random.Next 3 = 0
        let space () = if random.Next 10 = 0 then sb.Append(pick random [| " "; "\n"; "\t"; "\r\n" |]) |> ignore
        let rec value depth =
            space ()
            match (if clean then 2 else random.Next(if depth > 6 then 8 else 12)) with
            | 0 -> sb.Append "\"1/2\"" |> ignore
            | 1 -> sb.Append(pick random [| "true"; "null"; "NaN"; "\"x\""; "\"\\u0031\""; "\"]\""; "01"; "\"\\ud800\"" |]) |> ignore
            | 8 when random.Next 4 = 0 -> array (depth + 1) (random.Next 4)
            | 9 when random.Next 4 = 0 ->
                sb.Append "{\"a\":" |> ignore
                value (depth + 1)
                sb.Append "}" |> ignore
            | _ -> sb.Append(random.Next 100) |> ignore
        and array depth count =
            sb.Append '[' |> ignore
            for i in 1 .. count do
                if i > 1 then sb.Append(if random.Next 200 = 0 then ",," else ",") |> ignore
                value depth
            sb.Append ']' |> ignore
        let columns = random.Next 14
        sb.Append '[' |> ignore
        for i in 1 .. random.Next 14 do
            if i > 1 then sb.Append ',' |> ignore
            if not clean && random.Next 30 = 0 then value 1 else array 2 (if not clean && random.Next 20 = 0 then random.Next 15 else columns)
        sb.Append ']' |> ignore
        if random.Next 40 = 0 then sb.Insert(random.Next(sb.Length + 1), String(' ', 65_530 + random.Next 12)) |> ignore
        if random.Next 40 = 0 then sb.Insert(0, String('[', 1 + random.Next 5000)) |> ignore
        let text = sb.ToString()
        match random.Next 8 with
        | 0 -> text.Substring(0, random.Next(text.Length + 1))   // cut off
        | 1 -> text + pick random [| "]"; "x"; "[1]"; ","; "\000" |]
        | _ -> text

    /// The cells or the failure; any exception that is not a refusal fails the test.
    let outcome (load: unit -> string array array) =
        try Ok (load ())
        with
        | :? ArgumentException as e -> Error e.Message     // also DecoderFallbackException (not UTF-8)
        | :? System.Text.Json.JsonException as e -> Error e.Message
        | :? InvalidOperationException as e when e.InnerException :? DecoderFallbackException || e.Message.Contains "UTF-16" -> Error e.Message

    [<TestMethod>]
    member _.ScanAndParserAgreeOnRandomFiles() =
        let random = Random 20261216
        let folder = Directory.CreateTempSubdirectory "matrix-prescan-"
        try
            let path extension = Path.Combine(folder.FullName, "a." + extension)
            let mutable accepted, refused, oversized = 0, 0, 0
            for number in 1 .. 6000 do
                let extension = pick random [| "csv"; "tsv"; "txt"; "json"; "json" |]
                let text = if extension = "json" then json random else delimited random
                let bytes =
                    let content = UTF8Encoding(false).GetBytes text
                    let content = if random.Next 5 = 0 then Array.append [| 239uy; 187uy; 191uy |] content else content
                    if content.Length > 0 && random.Next 50 = 0 then content[random.Next content.Length] <- byte (random.Next 256)
                    content
                let file = path extension
                File.WriteAllBytes(file, bytes)
                let name = $"case {number}, {extension}: {Convert.ToBase64String(bytes.AsSpan(0, min bytes.Length 600))}"
                // The parser alone, with the same small limits as rows and columns counted from its own result.
                let parsed = outcome (fun () -> MatrixFiles.Load file)
                let before = GC.GetAllocatedBytesForCurrentThread()
                let scanned =
                    outcome (fun () ->
                        use source = MatrixFiles.Open(file, wide, "", none)
                        let cells = source.Read none
                        Assert.AreEqual((cells.Length, cells[0].Length), (source.Rows, source.Columns), name)
                        cells)
                Assert.IsLessThan(8_000_000L + 40L * int64 bytes.Length, GC.GetAllocatedBytesForCurrentThread() - before, name)
                match parsed, scanned with
                | Ok a, Ok b ->
                    accepted <- accepted + 1
                    Assert.AreEqual(a.Length, b.Length, name)
                    Array.iter2 (fun (x: string array) (y: string array) -> Assert.AreSequenceEqual(x, y, name)) a b
                | Error a, Error b ->
                    refused <- refused + 1
                    // The scan names the file and the size it counted; everything else is the parser's own message,
                    // except for bytes that are not UTF-8: Load finds them before it parses, Open while it does.
                    if not (b.StartsWith("a." + extension, StringComparison.Ordinal)) && not (a.StartsWith "Unable to translate bytes") then Assert.AreEqual(a, b, name)
                | a, b -> Assert.Fail $"{name}\nparser: {a}\nscan: {b}"
                // Small limits: an accepted file is refused exactly when its size is over them, and then before parsing.
                match parsed with
                | Ok cells ->
                    let over = cells.Length > 12 || cells[0].Length > 12 || cells.Length * cells[0].Length > 60
                    let small = outcome (fun () -> use source = MatrixFiles.Open(file, limits, "", none) in source.Read none)
                    Assert.AreEqual(over, Result.isError small, name)
                    if over then
                        oversized <- oversized + 1
                        match small with
                        | Error m -> Assert.StartsWith($"a.{extension}: {cells.Length} × {cells[0].Length} exceeds the limit (12 per axis", m, name)
                        | Ok _ -> ()
                | Error _ -> ()
            // The generators reach every conclusion often enough to mean something.
            Assert.IsGreaterThan(800, accepted, $"{accepted} accepted, {refused} refused, {oversized} oversized")
            Assert.IsGreaterThan(800, refused, $"{accepted} accepted, {refused} refused, {oversized} oversized")
            Assert.IsGreaterThan(100, oversized, $"{accepted} accepted, {refused} refused, {oversized} oversized")
        finally folder.Delete true
