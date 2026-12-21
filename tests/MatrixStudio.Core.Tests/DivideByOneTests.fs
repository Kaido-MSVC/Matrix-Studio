namespace MatrixStudio.Core.Tests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// v1.0: elimination steps leave out "R1 ÷ (1)" when the pivot is exactly 1; every other step stays.
[<TestClass>]
type DivideByOneTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let steps operation mode a =
        MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = mode, A = parse a, ShowSteps = true)).Steps
    let descriptions (s: CalculationStep array) = s |> Array.map (fun step -> step.Description)

    [<TestMethod>]
    member _.PivotOneHasNoDivideStep() =
        for mode in [ ArithmeticMode.Exact; ArithmeticMode.Float ] do
            let s = steps "rref" mode "1 2;3 4"
            Assert.IsFalse(s |> Array.exists (fun step -> step.Kind = StepKind.DivideRow && step.Factor = "1"), $"{mode}")
            // Exact: R2 ← R2 − (3) × R1, R2 ÷ (-2), R1 ← R1 − (2) × R2; floating point swaps first (largest pivot).
            if mode = ArithmeticMode.Exact then
                Assert.AreEqual("Start|R2 ← R2 − (3) × R1|R2 ÷ (-2)|R1 ← R1 − (2) × R2", String.Join("|", descriptions s))

    [<TestMethod>]
    member _.OtherDivisorsStay() =
        // -1, 1/2 and 2 change the row: their steps stay, also for the parameter-free exact Gauss-Jordan.
        let s = steps "rref" ArithmeticMode.Exact "-1 2;0 1/2"
        Assert.AreEqual("Start|R1 ÷ (-1)|R2 ÷ (1/2)|R1 ← R1 − (-2) × R2", String.Join("|", descriptions s))
        let f = steps "rref" ArithmeticMode.Float "2 0;0 1"
        Assert.AreEqual("Start|R1 ÷ (2)", String.Join("|", descriptions f))

    [<TestMethod>]
    member _.TheOtherStepsAreUnchanged() =
        // The identity: only the Start snapshot is left; before v1.0 it had R1 ÷ (1), R2 ÷ (1) and R3 ÷ (1).
        Assert.AreEqual("Start", String.Join("|", descriptions (steps "rref" ArithmeticMode.Exact "1 0 0;0 1 0;0 0 1")))
        // Inverse keeps its augmented snapshots and split.
        let inverse = steps "inverse" ArithmeticMode.Exact "1 1;0 1"
        Assert.AreEqual("Start|R1 ← R1 − (1) × R2", String.Join("|", descriptions inverse))
        Assert.IsTrue(inverse |> Array.forall (fun step -> step.SplitColumn = 2))
