namespace MatrixStudio.Core.Tests

open System
open System.IO
open System.Text
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// v0.7.0 stage 1: the size limits come from SizeLimits. With the default ones every message keeps its v0.6.0 text
/// (the GUI translates them by their full text), and files read with other limits are counted before parsing.
[<TestClass>]
type SizeLimitsTests() =
    let message (action: unit -> unit) = Assert.ThrowsExactly<ArgumentException>(Action action).Message
    let inFolder (action: string -> unit) =
        let folder = Directory.CreateTempSubdirectory "matrix-limits-"
        try action folder.FullName
        finally folder.Delete true
    let joined separator count = String.Join((separator: string), Array.create count "1")

    /// A "static let" in a type and a value of a module in the same file give two static initializers that wait for each
    /// other. Entered from both sides by two threads at once, the first use of Core fails with InvalidOperationException
    /// (v0.7.0 to v0.8.0: SizeLimits.Default and Limits.invariant). So a file has one kind or the other.
    [<TestMethod>]
    member _.NoFileHasTwoWaysIntoItsStaticValues() =
        let flags = Reflection.BindingFlags.Static ||| Reflection.BindingFlags.Public ||| Reflection.BindingFlags.NonPublic ||| Reflection.BindingFlags.DeclaredOnly
        let statics (t: Type) = t.GetFields flags |> Array.map _.Name
        let types = typeof<SizeLimits>.Assembly.GetTypes()
        Assert.IsNull(typeof<SizeLimits>.TypeInitializer)
        // The types with a "static let" check it in a field init@<line>; the values of modules are in the class of the file.
        let checkedTypes =
            types |> Array.filter (fun t -> statics t |> Array.exists (fun name -> name.StartsWith "init@" && name <> "init@"))
            |> Array.map _.Name |> Array.sort
        CollectionAssert.AreEqual([| "LatexFormat"; "MatrixEngine"; "MatrixFiles" |], checkedTypes)
        for file in [ "LatexFormat"; "Engine"; "MatrixFiles" ] do
            let startup = types |> Array.find (fun t -> t.Name = "$" + file && t.FullName.StartsWith "<StartupCode$")
            CollectionAssert.AreEqual([| "init@" |], statics startup, file)

    [<TestMethod>]
    member _.DefaultMessagesAreThoseOfV060() =
        let limits = SizeLimits.Default
        Assert.AreEqual((2000, 1_000_000, 1000, 33_554_432L), (limits.FloatAxis, limits.FloatCells, limits.SubspaceAxis, limits.FileBytes))
        let run operation mode rows columns (a: string array array) =
            message (fun () -> MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = mode, Rows = rows, Columns = columns, A = a)) |> ignore)
        let tall count = Array.init count (fun _ -> [| "1" |])
        let floating = "Dimensions exceed bounds (2000 per axis, 1000000 cells)."
        Assert.AreEqual(floating, run "zeros" ArithmeticMode.Float 2001 1 [||])
        Assert.AreEqual(floating, run "zeros" ArithmeticMode.Float 1001 1000 [||])
        Assert.AreEqual(floating, run "transpose" ArithmeticMode.Float 3 3 (tall 2001))
        Assert.AreEqual("Dimensions exceed bounds (64 per axis, 4096 cells).", run "transpose" ArithmeticMode.Exact 3 3 (tall 65))
        Assert.AreEqual("Dimensions exceed bounds (64 per axis, 4096 cells).", run "adjugate" ArithmeticMode.Float 3 3 (Array.init 65 (fun _ -> Array.create 65 "1")))
        Assert.AreEqual("Dimensions exceed bounds (1000 per axis, 1000000 cells).", run "subspaces" ArithmeticMode.Float 3 3 (tall 1001))
        // Text, files and the clipboard.
        let parse text format = message (fun () -> MatrixFiles.Parse(text, format) |> ignore)
        Assert.AreEqual("Too many columns.", parse (joined "," 2001) "csv")
        Assert.AreEqual("Too many rows.", parse (joined "\n" 2001) "csv")
        Assert.AreEqual("Too many matrix cells.", parse (String.Join("\n", Array.create 1001 (joined "," 1000))) "csv")
        Assert.AreEqual("Expected a JSON array of matrix rows.", parse ("[" + joined "," 2001 + "]") "json")
        Assert.AreEqual("Expected a JSON array of numeric cells.", parse ("[[" + joined "," 2001 + "]]") "json")
        Assert.AreEqual("Too many columns.", message (fun () -> MatrixFiles.ParseCells(joined "\t" 2001) |> ignore))
        let large = String('1', 33_554_433)
        Assert.AreEqual("Input exceeds the text size limit.", parse large "csv")
        inFolder (fun folder ->
            let target = Path.Combine(folder, "out.txt")
            Assert.AreEqual("Output exceeds 32 MiB.", message (fun () -> MatrixFiles.WriteText(target, large, true)))
            Assert.IsFalse(File.Exists target)
            File.WriteAllText(target, large)
            Assert.AreEqual("The file exceeds 32 MiB.", message (fun () -> MatrixFiles.Load target |> ignore)))

    [<TestMethod>]
    member _.OtherLimitsApplyToTheRequest() =
        let limits = SizeLimits(3000, 9_000_000, 1200, 1024L)
        let calculate operation rows columns a =
            MatrixEngine.Calculate(CalculationRequest(Operation = operation, Rows = rows, Columns = columns, A = a, Limits = limits))
        Assert.HasCount(2500, (calculate "zeros" 2500 1 [||]).Outputs[0].Cells)
        Assert.AreEqual("Dimensions exceed bounds (3000 per axis, 9000000 cells).", message (fun () -> calculate "zeros" 3001 1 [||] |> ignore))
        let tall = Array.init 2500 (fun _ -> [| "1" |])
        Assert.HasCount(1, (calculate "transpose" 1 1 tall).Outputs[0].Cells)
        Assert.AreEqual("Dimensions exceed bounds (1200 per axis, 1440000 cells).", message (fun () -> calculate "subspaces" 1 1 tall |> ignore))
        // Exact mode keeps its own limits.
        let exact = CalculationRequest(Operation = "transpose", Mode = ArithmeticMode.Exact, A = tall, Limits = limits)
        Assert.AreEqual("Dimensions exceed bounds (64 per axis, 4096 cells).", message (fun () -> MatrixEngine.Calculate exact |> ignore))

    /// Counting before parsing must agree with the parser (risk R5): the same size, and the same cells or message as
    /// Load(path), which reads the whole text first.
    [<TestMethod>]
    member _.ScanAgreesWithTheParser() =
        inFolder (fun folder ->
            let outcome (load: unit -> string array array) =
                try load () |> Array.map (String.concat "|") |> String.concat "\n"
                with
                | :? ArgumentException as e -> "failed: " + e.Message
                | :? System.Text.Json.JsonException as e -> "failed: " + e.Message
            let check (name: string) (extension: string) (bytes: byte array) (rows: int) (columns: int) (accepted: bool) =
                let path = Path.Combine(folder, $"{name}.{extension}")
                File.WriteAllBytes(path, bytes)
                let expected = outcome (fun () -> MatrixFiles.Load path)
                Assert.AreEqual(accepted, not (expected.StartsWith("failed: ", StringComparison.Ordinal)), $"{name}: {expected}")
                Assert.AreEqual(expected, outcome (fun () -> MatrixFiles.Load(path, SizeLimits.Default)), name)
                use source = MatrixFiles.Open(path, SizeLimits.Default, "", CancellationToken.None)
                Assert.AreEqual($"{rows} × {columns}", $"{source.Rows} × {source.Columns}", name)
            let text (value: string) = UTF8Encoding(false).GetBytes value
            let bom (value: string) = Array.append [| 239uy; 187uy; 191uy |] (text value)
            // A separator inside quotes still separates, as in splitCells: three fields, refused as unequal rows.
            check "quoted-separator" "csv" (text "\"1,2\",3\n4,5\n") 2 3 false
            check "quoted" "csv" (text "\"1\",\"2\"\n\"'1/2\",4\n") 2 2 true
            check "bom" "csv" (bom "1,2\r\n3,4\r\n") 2 2 true
            check "bom" "json" (bom "[[1,2],[3,4]]") 2 2 true
            // Blank lines, also of white space outside ASCII (a full-width and a no-break space); old Mac line ends.
            check "blank-lines" "csv" (text "\n  \t \n1,2\n　 \n\r\n3,4\n\n") 2 2 true
            check "returns" "csv" (text "1,2\r3,4\r\r5,6") 3 2 true
            // "auto" (TXT): the first non-blank line picks the separator for all lines.
            check "tabs" "txt" (text "1\t2\n3\t4") 2 2 true
            check "commas" "txt" (text "\n1, 2\n3, 4") 2 2 true
            check "spaces" "txt" (text "  1   2  3\n4\t5 \t 6  \n") 2 3 true
            check "mixed" "txt" (text "1 2\n3,4\n") 2 2 false
            check "uneven" "csv" (text "1,2\n3\n4,5,6\n") 3 3 false
            check "empty" "csv" (text "\n \n") 0 0 false
            // A line longer than the scanner's buffer, and a line end that falls exactly between two portions.
            let wide = joined "," 2000 + String(' ', 70_000)
            check "long-line" "csv" (text (wide + "\r\n" + joined "," 2000)) 2 2000 true
            check "split-line-end" "csv" (text ("1," + String('0', 9_000) + String(' ', 65_535 - 9_002) + "\r\n3,4")) 2 2 true
            // JSON: nested too deeply, an object as a cell or a row, uneven rows, broken text; strings as cells.
            check "strings" "json" (text "[[\"1/2\", 2], [3, \"4\"]]") 2 2 true
            check "nested" "json" (text "[[1,[2,3]],[4,5]]") 2 2 false
            check "object-cell" "json" (text "[[1,{\"a\":2}]]") 1 2 false
            check "object-row" "json" (text "[{\"a\":1,\"b\":2,\"c\":3}]") 1 0 false
            check "flat" "json" (text "[1,2,3]") 3 0 false
            check "object" "json" (text "{\"a\":[1,2]}") 0 0 false
            check "broken" "json" (text "[[1,2],[3,") 2 2 false
            check "long-gap" "json" (text ("[[1," + String(' ', 200_000) + "2],[3,4]]")) 2 2 true
            check "many" "json" (text ("[" + String.Join(",\n", Array.create 300 ("[" + joined ", " 200 + "]")) + "]")) 300 200 true)

    [<TestMethod>]
    member _.OversizedFilesAreRefusedBeforeParsing() =
        inFolder (fun folder ->
            let limits = SizeLimits(4, 12, 4, 200L)
            let load (name: string) (text: string) hint =
                let path = Path.Combine(folder, name)
                File.WriteAllText(path, text)
                message (fun () -> MatrixFiles.Open(path, limits, hint, CancellationToken.None).Dispose())
            // "x" is not a number: the size is reported, so no cell was looked at.
            Assert.AreEqual("A.csv: 5 × 2 exceeds the limit (4 per axis); use --max-dim.", load "A.csv" "x,x\nx,x\nx,x\nx,x\nx,x" "; use --max-dim")
            Assert.AreEqual("A.csv: 2 × 5 exceeds the limit (4 per axis).", load "A.csv" "x\nx,x,x,x,x" "")
            Assert.AreEqual("A.csv: 4 × 4 exceeds the limit (4 per axis, 12 cells).", load "A.csv" (String.Join("\n", Array.create 4 "x,x,x,x")) "")
            Assert.AreEqual("A.json: 1 × 5 exceeds the limit (4 per axis).", load "A.json" "[[null,null,null,null,null]]" "")
            Assert.AreEqual("A.csv: the file exceeds 0 MiB.", load "A.csv" ("1," + String(' ', 300)) "")
            // The refused file is closed again.
            File.Delete(Path.Combine(folder, "A.csv")))

    [<TestMethod>]
    member _.StreamedOutputEqualsTheText() =
        inFolder (fun folder ->
            let result = MatrixEngine.Calculate(CalculationRequest(Operation = "lu", A = [| [| "4"; "3" |]; [| "6"; "3" |] |], ShowSteps = true))
            for format in [ "txt"; "json" ] do
                use writer = new StringWriter()
                MatrixFiles.FormatReportTo(writer, result, format, false)
                Assert.AreEqual(MatrixFiles.FormatReport(result, format), writer.ToString())
            Assert.AreEqual(System.Text.Json.JsonSerializer.Serialize(result, System.Text.Json.JsonSerializerOptions(WriteIndented = true)), MatrixFiles.FormatReport(result, "json"))
            let cells = [| [| "1/3"; "-2" |]; [| "=1+2"; "a\"b" |] |]
            Assert.AreEqual("\"'1/3\",-2" + Environment.NewLine + "\"'=1+2\",\"'a\"\"b\"", MatrixFiles.Format(cells, "csv"))
            Assert.AreEqual(System.Text.Json.JsonSerializer.Serialize(cells, System.Text.Json.JsonSerializerOptions(WriteIndented = true)), MatrixFiles.Format(cells, "json"))
            // Characters split between two writes of the stream JsonSerializer writes to.
            use text = new StringWriter()
            use stream = new TextWriterStream(text)
            for value in Encoding.UTF8.GetBytes "λ×𝑥" do stream.Write(ReadOnlySpan<byte>([| value |]))
            Assert.AreEqual("λ×𝑥", text.ToString())
            // Too much output, or a failure while writing: the old file stays and nothing else is left behind.
            let target = Path.Combine(folder, "out.csv")
            File.WriteAllText(target, "old")
            let error = message (fun () -> MatrixFiles.WriteTo(target, true, 3L * 1048576L, fun writer -> for _ in 1 .. 4 do writer.Write(String('1', 1048576))))
            Assert.AreEqual("Output exceeds 3 MiB.", error)
            Assert.ThrowsExactly<InvalidOperationException>(fun () ->
                MatrixFiles.WriteTo(target, true, 100L, fun writer -> writer.Write "new"; raise (InvalidOperationException()))) |> ignore
            Assert.AreEqual("old", File.ReadAllText target)
            Assert.HasCount(1, Directory.GetFiles folder)
            MatrixFiles.WriteTo(target, true, 100L, fun writer -> writer.Write "new λ")
            CollectionAssert.AreEqual(Encoding.UTF8.GetBytes "new λ", File.ReadAllBytes target))
