namespace MatrixStudio.Core.Tests

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// Fixed-seed fuzzing of the expression reader (lexer, parser, both evaluators, normalized form) and of
/// ExactFormat.ToRepeating. Every input runs in both modes on a thread with a 256 KB stack, a quarter of the
/// smallest stack the app uses (1 MB on the UI thread), so a recursion that came near overflowing would show here.
///
/// Checked for every input and mode:
/// - Interpret and CheckSyntax never throw; an error's span lies inside the text.
/// - One Interpret call stays under the time limit (TimeLimit, after a warm-up).
/// - A valid result's normalized form reads back to the same value, unless the added parentheses push it past
///   the length or nesting limit (TooLong / TooDeep).
/// - In exact mode the repeating-decimal form of the value reads back to the same fraction.
/// - Any valid input passes CheckSyntax.
///
/// The default run (Count inputs, Seed) takes a few seconds. MATRIXSTUDIO_FUZZ_COUNT and MATRIXSTUDIO_FUZZ_SEED
/// override them for a longer run; MATRIXSTUDIO_FUZZ_REPORT names a file for the statistics.
[<TestClass>]
type ExpressionFuzzTests() =
    static let Count = 20_000
    static let Seed = 20261204
    /// One Interpret call. It catches a parser that hangs or blows up in complexity, not millisecond differences:
    /// the slowest input takes about 32 ms alone, but up to 8 times as long while the other test projects run in
    /// parallel (255 ms once, against the earlier 250 ms limit; v1.0). Raised to 2 s, about 60 times the slowest.
    static let TimeLimit = TimeSpan.FromSeconds 2.0
    /// One file of FixedSeedFuzzFiles, parsed and calculated: 1 s as before v1.0.
    static let FileTimeLimit = TimeSpan.FromSeconds 1.0

    static let numbers =
        [| "0"; "1"; "2"; "7"; "10"; "123"; "1.5"; ".5"; "1."; "0.25"; "2e3"; "1E-5"; "1.e3"; "2e+3"; "3e"; "0.(3)"
           "0.1(6)"; "1.(142857)"; ".(9)"; "2.(3)"; "99999999999999999999"; "1e308"; "1e-320"; "4e5000"; "1e-5001"
           "0.()"; "1.(2"; "0.(3)e2"; "1.2.3"; "1/2"; "-3/4"; "007"; "1e99999" |]
    static let names =
        [| "pi"; "PI"; "Pi"; "e"; "E"; "deg"; "sin"; "cos"; "tan"; "asin"; "acos"; "atan"; "sinh"; "cosh"; "tanh"
           "sqrt"; "cbrt"; "exp"; "ln"; "log"; "abs"; "ABS"; "pie"; "sinpi"; "log10"; "x"
           "k"; "k"; "K"; "λ"; "kp"; "l" |]   // v0.9.0: parameters and names close to them
    static let functions = [| "sin"; "cos"; "tan"; "asin"; "acos"; "atan"; "sinh"; "cosh"; "tanh"; "sqrt"; "cbrt"; "exp"; "ln"; "log"; "abs" |]
    static let operators = [| "+"; "-"; "*"; "/"; "^"; "("; ")"; "×"; "·"; "÷"; "−"; "π" |]
    static let binary = [| "+"; "-"; "*"; "/"; "^"; "×"; "·"; "÷"; "−" |]
    // White space of several kinds, full-width forms, commas, combining marks, bidi marks, lone and paired surrogates.
    static let odd =
        [| " "; "\t"; "　"; " "; "\n"; "，"; ","; "（"; "）"; "＋"; "０"; "́"; "‏"; "😀"; "\uD800"
           "\uDC00"; "%"; "!"; "="; "i"; "'"; "\"" ; "\u0000" |]

    static let pick (rnd: Random) (items: string array) = items[rnd.Next items.Length]

    static let digits (rnd: Random) count =
        String(Array.init count (fun _ -> char (int '0' + rnd.Next 10)))

    /// Random token soup: mostly invalid, exercises the lexer and the parser's error paths.
    static let soup (rnd: Random) =
        let builder = StringBuilder()
        for _ in 1 .. 1 + rnd.Next 40 do
            let roll = rnd.Next 100
            builder.Append(
                if roll < 35 then pick rnd numbers
                elif roll < 70 then pick rnd operators
                elif roll < 90 then pick rnd names
                else pick rnd odd) |> ignore
            if rnd.Next 4 = 0 then builder.Append(' ') |> ignore
        builder.ToString()

    /// Grammar-shaped expressions, mostly valid, sometimes past the 64-level limit.
    static let grammar (rnd: Random) =
        let limit = 1 + rnd.Next 80
        let rec expression depth =
            match (if depth >= limit then 0 else rnd.Next 9) with
            | 0 -> if rnd.Next 3 = 0 then pick rnd [| "pi"; "e"; "deg"; "π"; "k"; "k"; "λ" |] else pick rnd numbers
            | 1 | 2 -> expression (depth + 1) + pick rnd binary + expression (depth + 1)
            | 3 -> "(" + expression (depth + 1) + ")"
            | 4 -> pick rnd functions + "(" + expression (depth + 1) + ")"
            | 5 -> pick rnd [| "-"; "+"; "−" |] + expression (depth + 1)
            | 6 -> pick rnd [| "2"; "3"; "1/2"; "0.5" |] + (if rnd.Next 2 = 0 then pick rnd [| "pi"; "e"; "deg" |] else "(" + expression (depth + 1) + ")")
            | 7 -> expression (depth + 1) + "^" + pick rnd [| ""; "-"; "+" |] + string (rnd.Next 40)
            | _ -> pick rnd numbers
        expression 0

    /// A grammar expression with a few random edits.
    static let mutate (rnd: Random) =
        let builder = StringBuilder(grammar rnd)
        for _ in 1 .. 1 + rnd.Next 3 do
            let at = rnd.Next(builder.Length + 1)
            match rnd.Next 4 with
            | 0 -> builder.Insert(at, pick rnd (Array.concat [ operators; odd; numbers ])) |> ignore
            | 1 when builder.Length > 0 -> builder.Remove(min at (builder.Length - 1), 1) |> ignore
            | 2 when builder.Length > 0 ->
                let from = rnd.Next builder.Length
                let length = rnd.Next(1, min 20 (builder.Length - from) + 1)
                builder.Insert(at, builder.ToString(from, length)) |> ignore
            | _ -> builder.Insert(at, char (rnd.Next(0x20, 0xD7FF))) |> ignore
        builder.ToString()

    /// Inputs aimed at the limits: length, nesting, exponent estimate, literal size, number size, plain numbers.
    static let adversarial (rnd: Random) =
        match rnd.Next 16 with
        // v0.9.0: polynomials in k near the degree limit, with large coefficients; nested powers.
        | 14 ->
            let builder = StringBuilder(pick rnd [| "k"; "(k+1)"; "(1/3)k" |])
            while builder.Length < 900 do
                builder.Append(pick rnd [| "+"; "-" |]).Append(pick rnd [| "(k+7^900)^4"; "(1/7)k^3"; "(k-1)^2(k+1)^2"; "k^4/3^900"; "2k"; "5" |]) |> ignore
            builder.ToString()
        | 15 ->
            "(" + pick rnd [| "k"; "k+1"; "k^2-1/3"; "0k"; "k-k" |] + ")^" + pick rnd [| ""; "-" |] + pick rnd [| "0"; "1"; "2"; "4"; "5"; "999999999"; "9^9^9"; "k" |]
        | 0 ->
            // A flat chain up to the 1,000-character limit: the deepest tree (about 500 nodes) for evaluation.
            let builder = StringBuilder(pick rnd [| "1"; "2"; "0.5"; "pi" |])
            let target = 950 + rnd.Next 60
            while builder.Length < target do
                builder.Append(pick rnd [| "+"; "-"; "*"; "/"; "" |]).Append(pick rnd [| "1"; "3"; "7"; "pi"; "(2)"; "0.(3)" |]) |> ignore
            builder.ToString()
        | 1 ->
            let k = 55 + rnd.Next 20
            let opening, closing = pick rnd [| "("; "-"; "+"; "2^"; "sin("; "abs("; "-("; "(-" |], ")"
            let close = if opening.EndsWith "(" then String.replicate k closing else ""
            String.replicate k opening + "1" + close
        | 2 -> String.replicate (rnd.Next 1200) "(" + "1"
        | 3 -> String.replicate (rnd.Next 1200) ")" + "1"
        | 4 ->
            // Power towers and large exponents.
            let term () = pick rnd [| "2"; "3"; "7"; "10"; "1/3"; "-2"; "0.5"; "(2/3)"; "1"; "-1"; "0"; digits rnd (1 + rnd.Next 30) |]
            let exponent () = pick rnd [| ""; "-"; "+" |] + digits rnd (1 + rnd.Next 12)
            String.Join("^", Array.init (2 + rnd.Next 4) (fun i -> if i = 0 then term () else exponent ()))
        | 5 -> digits rnd (900 + rnd.Next 99) + pick rnd [| ""; "*1"; "+0"; "pi" |]
        | 6 -> "0." + digits rnd (rnd.Next 500) + "(" + digits rnd (1 + rnd.Next 490) + ")"
        | 7 -> digits rnd (1 + rnd.Next 20) + "e" + pick rnd [| ""; "-"; "+" |] + digits rnd (1 + rnd.Next 900)
        | 8 ->
            // Exact arithmetic kept near the 16,384-bit limit for as many operations as fit in 1,000 characters.
            let builder = StringBuilder()
            while builder.Length < 960 do
                builder.Append(pick rnd [| "7^5800/7^5799"; "11^4700/11^4699"; "(3^10000+1)/(3^10000)"; "2^16000/2^15999" |])
                       .Append(pick rnd [| "+"; "*"; "-"; "/" |]) |> ignore
            builder.Append("1").ToString()
        | 9 -> String(' ', 9000 + rnd.Next 1100) + grammar rnd
        | 10 ->
            // Plain numbers on the v0.2.0 fast path, both inside and past its limits.
            let sign = pick rnd [| ""; "-"; "+" |]
            let n = digits rnd (1 + rnd.Next 5200)
            match rnd.Next 4 with
            | 0 -> sign + n
            | 1 -> sign + n + "/" + pick rnd [| ""; "-" |] + digits rnd (1 + rnd.Next 5200)
            | 2 -> sign + n.Substring(0, min n.Length 300) + "." + digits rnd (rnd.Next 300)
            | _ -> sign + n.Substring(0, min n.Length 250) + "e" + pick rnd [| ""; "-"; "+" |] + digits rnd (1 + rnd.Next 6)
        | 11 -> String.replicate (1 + rnd.Next 20) "sinpi" + pick rnd [| ""; "("; "(1)" |] + String('a', rnd.Next 900)
        | 12 -> String.replicate (1 + rnd.Next 300) (pick rnd [| "pi"; "π"; "e "; "deg"; "2(" ; ")(" |])
        | _ -> String(Array.init (1 + rnd.Next 300) (fun _ -> char (rnd.Next(0, 0x10000))))

    static let generate (rnd: Random) i =
        match i % 4 with
        | 0 -> soup rnd
        | 1 -> grammar rnd
        | 2 -> mutate rnd
        | _ -> adversarial rnd

    /// Readable, bounded rendering of an input for a failure message.
    static let show (text: string) =
        let builder = StringBuilder()
        for c in (if text.Length > 160 then text.Substring(0, 160) else text) do
            if c >= ' ' && c <= '~' then builder.Append c |> ignore
            else builder.Append($"\\u{int c:X4}") |> ignore
        if text.Length > 160 then builder.Append($"… ({text.Length} chars)") |> ignore
        builder.ToString()

    static member Run(count: int, seed: int) =
        let failures = ResizeArray<string>()
        let codes = SortedDictionary<string, int>()
        let mutable valid = 0
        let mutable checks = 0
        let mutable slowest = TimeSpan.Zero
        let mutable slowestInput = ""
        let total = Stopwatch.StartNew()
        let fail (text: string) (mode: ArithmeticMode) (what: string) =
            if failures.Count < 20 then failures.Add($"{mode} {show text}: {what}")
        let rnd = Random(seed)
        // Warm-up so JIT compilation does not count against the time limit.
        for mode in [ ArithmeticMode.Float; ArithmeticMode.Exact ] do
            MatrixExpression.Interpret("1/2pi+0.(3)^2-abs(-1)", mode) |> ignore
            ExactFormat.ToRepeating("1/7", ExactFormat.DefaultMaxDigits) |> ignore
        for i in 0 .. count - 1 do
            let text = generate rnd i
            let syntax =
                try MatrixExpression.CheckSyntax text
                with ex -> fail text ArithmeticMode.Float $"CheckSyntax threw {ex.GetType().Name}: {ex.Message}"; null
            for mode in [ ArithmeticMode.Float; ArithmeticMode.Exact ] do
                checks <- checks + 1
                try
                    let watch = Stopwatch.StartNew()
                    let info = MatrixExpression.Interpret(text, mode)
                    let elapsed = watch.Elapsed
                    if elapsed > slowest then
                        slowest <- elapsed
                        slowestInput <- $"{mode} {show text}"
                    if elapsed > TimeLimit then fail text mode $"took {elapsed.TotalMilliseconds:F1} ms"
                    if info.IsValid then
                        valid <- valid + 1
                        if isNull info.Value || isNull info.Normalized then fail text mode "valid result without value"
                        if not (isNull syntax) then fail text mode $"valid, but CheckSyntax reported {syntax.Code}"
                        if not info.IsPlainNumber then
                            let again = MatrixExpression.Interpret(info.Normalized, mode)
                            if again.IsValid then
                                if again.Value <> info.Value then
                                    fail text mode $"normalized form {show info.Normalized} reads as {again.Value}, not {info.Value}"
                            elif again.Error.Code <> ExpressionErrorCode.TooLong && again.Error.Code <> ExpressionErrorCode.TooDeep then
                                fail text mode $"normalized form {show info.Normalized} is rejected: {again.Error.Message}"
                        if not (isNull info.Parameter) then
                            // The standard text is an input again, unless it is longer than one may be.
                            let back = MatrixExpression.Interpret(info.Value, mode)
                            if back.IsValid then
                                if back.Value <> info.Value then fail text mode $"standard text {show info.Value} reads as {show back.Value}"
                            elif info.Value.Length <= 1000 then fail text mode $"standard text {show info.Value} is rejected: {back.Error.Message}"
                        elif mode = ArithmeticMode.Exact then
                            let decimal = ExactFormat.ToRepeating(info.Value, ExactFormat.DefaultMaxDigits)
                            if decimal <> info.Value && decimal.Length <= 1000 then
                                let back = MatrixExpression.Interpret(decimal, mode)
                                if not back.IsValid || back.Value <> info.Value then
                                    fail text mode $"repeating form {show decimal} does not read back as {info.Value}"
                    else
                        let error = info.Error
                        let key = string error.Code
                        codes[key] <- (match codes.TryGetValue key with | true, n -> n + 1 | _ -> 1)
                        if error.Position < 0 || error.Length < 0 || error.Position + error.Length > text.Length then
                            fail text mode $"error span {error.Position}+{error.Length} outside {text.Length} characters"
                with ex -> fail text mode $"threw {ex.GetType().Name}: {ex.Message}"
        let summary =
            [ $"seed {seed}, {count} inputs, {checks} interpretations ({valid} valid) in {total.Elapsed.TotalSeconds:F1} s"
              $"slowest {slowest.TotalMilliseconds:F2} ms: {slowestInput}"
              "errors: " + String.Join(", ", codes |> Seq.map (fun pair -> $"{pair.Key} {pair.Value}")) ]
        failures, summary

    /// v0.9.0: any text as a matrix file is read as cells or refused with an ArgumentException, quickly, and so
    /// is a calculation with what was read.
    [<TestMethod>]
    member _.FixedSeedFuzzFiles() =
        let rnd = Random(Seed)
        let failures = ResizeArray<string>()
        let mutable read = 0
        MatrixFiles.Parse("k,1", "csv") |> ignore
        for i in 0 .. 5_999 do
            let cell () = if rnd.Next 3 = 0 then generate rnd (rnd.Next 4) else pick rnd (Array.append numbers [| "k"; "k^2-1"; "-k"; "(1/2)k"; "2pi" |])
            let separator = pick rnd [| ","; "\t"; " " |]
            let text =
                Array.init (1 + rnd.Next 3) (fun _ -> Array.init (1 + rnd.Next 3) (fun _ -> cell ()) |> String.concat separator) |> String.concat "\n"
            let format = pick rnd [| "csv"; "tsv"; "auto" |]
            let watch = Stopwatch.StartNew()
            try
                let cells = MatrixFiles.Parse(text, format)
                read <- read + 1
                let request = CalculationRequest(Operation = "transpose", Mode = ArithmeticMode.Exact, A = cells)
                try MatrixEngine.Calculate request |> ignore with :? ArgumentException -> ()
            with
            | :? ArgumentException -> ()
            | ex -> failures.Add $"{format} {show text}: {ex.GetType().Name}: {ex.Message}"
            if watch.Elapsed > FileTimeLimit then failures.Add $"{format} {show text}: {watch.Elapsed.TotalMilliseconds:F0} ms"
        Assert.IsGreaterThan(500, read)
        Assert.AreEqual(0, failures.Count, String.Join(Environment.NewLine, failures))

    [<TestMethod>]
    member _.FixedSeedFuzzBothModes() =
        let setting name fallback =
            match Int32.TryParse(Environment.GetEnvironmentVariable name) with
            | true, value when value > 0 -> value
            | _ -> fallback
        let count = setting "MATRIXSTUDIO_FUZZ_COUNT" Count
        let seed = setting "MATRIXSTUDIO_FUZZ_SEED" Seed
        let mutable outcome = None
        let mutable crash: exn = null
        // A small stack: a recursion near the limit fails here first, long before it could on the UI thread.
        let worker = Thread((fun () -> try outcome <- Some(ExpressionFuzzTests.Run(count, seed)) with ex -> crash <- ex), 256 * 1024)
        worker.Start()
        worker.Join()
        if not (isNull crash) then raise crash
        let failures, summary = outcome.Value
        for line in summary do Console.WriteLine line
        match Environment.GetEnvironmentVariable "MATRIXSTUDIO_FUZZ_REPORT" with
        | null | "" -> ()
        | path -> File.AppendAllLines(path, summary @ List.ofSeq failures @ [ "" ])
        Assert.AreEqual(0, failures.Count, String.Join(Environment.NewLine, failures))
