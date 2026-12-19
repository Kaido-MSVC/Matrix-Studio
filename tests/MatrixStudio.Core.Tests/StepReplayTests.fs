namespace MatrixStudio.Core.Tests

open System
open System.Text.RegularExpressions
open System.Threading
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// Does every row operation as its heading is written, in text and in LaTeX, to the matrix before it: the result must be
/// the matrix of the step (v0.9.0).
[<TestClass>]
type StepReplayTests() =
    /// LaTeX of a number or of an expression with a parameter as text that Expression reads.
    let rec plain (latex: string) : string =
        let group start =
            let mutable depth, i = 1, start + 1
            while depth > 0 do
                (match latex[i] with '{' -> depth <- depth + 1 | '}' -> depth <- depth - 1 | _ -> ())
                i <- i + 1
            latex.Substring(start + 1, i - start - 2), i
        let rec go i =
            if i >= latex.Length then ""
            else
                let after (command: string) = String.CompareOrdinal(latex, i, command, 0, command.Length) = 0
                if after "\\frac" then
                    let top, next = group (i + 5)
                    let bottom, next = group next
                    $"(({plain top})/({plain bottom}))" + go next
                elif after "\\sqrt" then (let body, next = group (i + 5) in $"sqrt({plain body})" + go next)
                elif after "\\left" then go (i + 5)
                elif after "\\right" then go (i + 6)
                elif after "\\lambda" then "λ" + go (i + 7)
                elif latex[i] = ' ' || latex[i] = '{' || latex[i] = '}' then go (i + 1)
                else string latex[i] + go (i + 1)
        go 0

    let cell (parse: string -> 'T) (text: string) =
        try parse text with e -> raise (InvalidOperationException($"'{text}'", e))

    /// The operation a heading describes, as a function of the rows of the matrix before it. None: no row operation.
    let textOperation (field: Field<'T>) parse (heading: string) : ('T[][] -> 'T[][]) option =
        let change row (value: 'T[]) (m: 'T[][]) = m |> Array.mapi (fun i old -> if i = row then value else old)
        let m = Regex.Match(heading, @"^R(\d+) ↔ R(\d+)$")
        if m.Success then
            let i, j = int m.Groups[1].Value - 1, int m.Groups[2].Value - 1
            Some (fun a -> a |> change i a[j] |> change j a[i])
        else
            let m = Regex.Match(heading, @"^R(\d+) ÷ \((.+)\)$")
            if m.Success then
                let i, divisor = int m.Groups[1].Value - 1, cell parse m.Groups[2].Value
                Some (fun a -> a |> change i (a[i] |> Array.map (fun v -> field.Divide v divisor)))
            else
                let m = Regex.Match(heading, @"^R(\d+) ← R\1 ([−+]) \((.+)\) × R(\d+)$")
                if not m.Success then None
                else
                    let i, j, multiple = int m.Groups[1].Value - 1, int m.Groups[4].Value - 1, cell parse m.Groups[3].Value
                    let combine = if m.Groups[2].Value = "+" then field.Add else field.Subtract
                    Some (fun a -> a |> change i (Array.map2 (fun x y -> combine x (field.Multiply multiple y)) a[i] a[j]))

    /// The LaTeX heading in the form of the text heading.
    let latexHeading (latex: string) =
        let row (text: string) = text.Replace("{", "").Replace("}", "")
        let name = @"R_(?:\d|\{\d+\})"
        let m = Regex.Match(latex, $@"^({name}) \\leftrightarrow ({name})$")
        if m.Success then $"{row m.Groups[1].Value} ↔ {row m.Groups[2].Value}".Replace("_", "")
        else
            let m = Regex.Match(latex, $@"^({name}) \\div (.+)$")
            if m.Success then (row m.Groups[1].Value).Replace("_", "") + $" ÷ ({plain m.Groups[2].Value})"
            else
                let m = Regex.Match(latex, $@"^({name}) \\leftarrow ({name}) ([+-]) (.*?)({name})$")
                Assert.IsTrue(m.Success && m.Groups[1].Value = m.Groups[2].Value, latex)
                let target, source = (row m.Groups[1].Value).Replace("_", ""), (row m.Groups[5].Value).Replace("_", "")
                let multiple = match plain m.Groups[4].Value with "" -> "1" | text -> text
                let sign = if m.Groups[3].Value = "+" then "+" else "−"
                $"{target} ← {target} {sign} ({multiple}) × {source}"

    let isRowOperation (step: CalculationStep) =
        step.Kind = StepKind.SwapRows || step.Kind = StepKind.DivideRow || step.Kind = StepKind.SubtractRowMultiple

    /// Replays the steps that usable accepts; returns the number of row operations checked.
    let replay (field: Field<'T>) parse (same: 'T -> 'T -> bool) (usable: string -> bool) (steps: CalculationStep[]) =
        let mutable before : string[][] = null
        let mutable count = 0
        for step in steps do
            let after = step.Snapshot.Cells
            if isRowOperation step && not (isNull before) && Seq.concat (Seq.append before after) |> Seq.forall usable then
                let read = Array.map (Array.map (cell parse))
                let expected = read after
                for heading in [ step.Description; latexHeading (LatexFormat.Step(step, false)) ] do
                    let operation = textOperation field parse heading
                    Assert.IsTrue(operation.IsSome, heading)
                    let result = operation.Value (read before)
                    Assert.IsTrue(Array.forall2 (Array.forall2 same) expected result, $"{step.Description} | {LatexFormat.Step(step, false)} | {heading}")
                count <- count + 1
            if after.Length > 0 then before <- after
        count

    let exactField = { Parametric.field CancellationToken.None "k" with Add = Parametric.add; Subtract = Parametric.subtract; Multiply = Parametric.multiply; Divide = Parametric.divide }
    let parseExact (text: string) = Expression.parseWithin 20_000 text |> Expression.evaluateParametric "k" Parametric.maxResultDegree true
    let sameExact f g = Parametric.isZero (Parametric.subtract f g)
    let floatField : Field<float> =
        { Zero = 0.0; One = 1.0; Add = (+); Subtract = (-); Multiply = (*); Divide = (/); Score = abs; Format = string; Pretty = string }
    let parseFloat (text: string) =
        let text = Regex.Replace(text, @"√(\d+)", "sqrt($1)")
        Expression.evaluateFloat (Expression.parse text)
    let sameFloat (x: float) (y: float) = abs (x - y) <= 1e-8 * (1.0 + abs x + abs y)
    let isRational (text: string) = not (text.Contains '√')
    let isReal (text: string) = not (text.Contains 'i')

    let run operation (a: string[][]) (b: string[][]) =
        let request = CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = a, B = b, ShowSteps = true, Exponent = -1)
        // A random matrix can have determinant 0, which inverse refuses.
        try (MatrixEngine.Calculate request).Steps with :? ArgumentException as e when e.Message = "The matrix is singular." -> [||]

    let randomCell (rnd: Random) =
        let degree = if rnd.Next 3 = 0 then 0 else rnd.Next(1, 3)
        Array.init (degree + 1) (fun _ -> Rational.Create(Numerics.BigInteger(rnd.Next(-3, 4)), Numerics.BigInteger.One))
        |> Poly.add [| Rational.Zero |] |> Parametric.polynomialText "k"

    /// The bug of the first stage 2 samples: − (−k²+1) must become + (k²−1).
    [<TestMethod>]
    member _.AllSignsChange() =
        let steps = run "determinant" [| [| "k"; "1"; "1" |]; [| "1"; "k"; "0" |]; [| "0"; "1"; "k" |] |] null
        let headings = steps |> Array.filter isRowOperation |> Array.map (fun step -> LatexFormat.Step(step, false))
        Assert.Contains("R_3 \\leftarrow R_3 + \\left(k^{2} - 1\\right) R_2", String.Join("\n", headings))
        let heading factor = LatexFormat.Step(CalculationStep("", ResultMatrix("", [||], [||], false), StepKind.SubtractRowMultiple, 2, 1, 0, factor, 0), false)
        for factor, expected in
            [ "-k", "+ kR_1"; "-k^2+k-1", "+ \\left(k^{2} - k + 1\\right) R_1"; "k-1", "- \\left(k - 1\\right) R_1"; "-1-√2", "+ \\left(1 + \\sqrt{2}\\right) R_1"
              "-(k+1)/(k-2)", "+ \\left(\\frac{k + 1}{k - 2}\\right) R_1"; "-1/2", "+ \\frac{1}{2}R_1"; "-1", "+ R_1"; "(-1+√5)/2", "- \\left(\\frac{-1 + \\sqrt{5}}{2}\\right) R_1" ] do
            Assert.AreEqual("R_2 \\leftarrow R_2 " + expected, heading factor, factor)

    [<TestMethod>]
    member _.HeadingsGiveTheNextMatrix() =
        let rnd = Random 909
        let matrix rows columns = Array.init rows (fun _ -> Array.init columns (fun _ -> randomCell rnd))
        let mutable exact, radical = 0, 0
        /// det = (k² + bk + c)·…: irrational special values, with several operations each.
        let irrational () =
            let n () = string (rnd.Next(-3, 4))
            let u, v = rnd.Next(1, 4), rnd.Next(1, 4)
            [| [| "k"; string u; n () |]; [| string v; $"k+{rnd.Next 3}"; n () |]; [| $"{u}k"; string (u * u); $"{n ()}+0k" |] |]
        for round in 1 .. 250 do
            let rows, columns = rnd.Next(2, 5), rnd.Next(2, 5)
            for operation, a, b in [ "rank", matrix rows columns, null; "determinant", matrix rows rows, null; "rank", irrational (), null
                                     "rref", matrix rows columns, null; "ref", matrix rows columns, null; "solve", matrix rows columns, matrix rows 1
                                     "solve", irrational (), matrix 3 1; "inverse", irrational (), null
                                     "null-space", matrix rows columns, null; "independence", matrix rows columns, null ] do
                let steps = run operation a b
                exact <- exact + replay exactField parseExact sameExact isRational steps
                radical <- radical + replay floatField parseFloat sameFloat (fun text -> isReal text && not (text.Contains 'k')) steps
        // Released before v0.9.0 with the same bug: the eigenspaces in ℚ(√d).
        for round in 1 .. 60 do
            let n () = string (rnd.Next(-2, 3))
            let a = [| [| "2"; "1"; n () |]; [| "1"; "0"; n () |]; [| "0"; "0"; n () |] |]
            let order = [| 0; 1; 2 |]
            rnd.Shuffle order
            let steps = run "eigen" [| for i in order -> [| for j in order -> a[i][j] |] |] null
            radical <- radical + replay floatField parseFloat sameFloat (fun text -> isReal text && not (text.Contains 'λ')) steps
        Console.WriteLine $"{exact} row operations with exact values, {radical} with numbers and radicals"
        Assert.IsGreaterThan(1500, exact)
        Assert.IsGreaterThan(300, radical)
