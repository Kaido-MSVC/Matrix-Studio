namespace MatrixStudio.Core.Tests

open System
open System.Text.RegularExpressions
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// Floating-point outputs write a negative zero as 0 (v1.0): results, steps, reports and exports. Inputs and the
/// calculation keep −0.
[<TestClass>]
type NegativeZeroTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let calculate operation steps a =
        MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = ArithmeticMode.Float, A = parse a, ShowSteps = steps))
    /// "-0" as a whole number: not "-0.5" or "-0.1E-3".
    let negativeZero = Regex(@"(?<![0-9.E])-0(?![0-9.E])")

    [<TestMethod>]
    member _.ResultsAndStepsHaveNoNegativeZero() =
        // v0.9.0: det [1 2; 2 4] = -0; the steps of the 3 × 3 inverse had rows such as "-0 -0 1 3 -1 -5".
        let determinant = calculate "determinant" false "1 2;2 4"
        Assert.AreEqual("0", determinant.Outputs[0].Cells[0][0])
        Assert.AreEqual("0", determinant.Outputs[0].Display[0][0])
        let request = CalculationRequest(Operation = "inverse", Mode = ArithmeticMode.Float, A = parse "2 1 1;1 3 2;1 0 0", ShowSteps = true)
        let inverse = MatrixEngine.Calculate request
        for step in inverse.Steps do
            for row in Array.append step.Snapshot.Cells step.Snapshot.Display do
                for cell in row do Assert.AreNotEqual("-0", cell, step.Description)
        for format in [ "txt"; "json" ] do
            Assert.IsFalse(negativeZero.IsMatch(MatrixFiles.FormatReport(inverse, format)), format)
        Assert.IsFalse(negativeZero.IsMatch(LatexFormat.Report(request, inverse, LatexOptions(), Threading.CancellationToken.None)), "tex")
        // A matrix export (CSV, TSV) writes the cells.
        for format in [ "csv"; "tsv" ] do
            Assert.IsFalse(negativeZero.IsMatch(MatrixFiles.Format(determinant.Outputs[0].Cells, format)), format)

    [<TestMethod>]
    member _.InputsKeepNegativeZero() =
        // What a cell reads as is what was typed; only outputs change.
        Assert.AreEqual("-0", MatrixExpression.Interpret("-0", ArithmeticMode.Float).Value)
        Assert.AreEqual("-0", MatrixExpression.Interpret("0*(-1)", ArithmeticMode.Float).Value)
        // A −0 written by the user comes back as 0 in the result.
        Assert.AreEqual("0", (calculate "transpose" false "-0").Outputs[0].Cells[0][0])
