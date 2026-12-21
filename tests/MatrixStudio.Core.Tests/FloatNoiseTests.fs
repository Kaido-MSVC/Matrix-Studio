namespace MatrixStudio.Core.Tests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open MatrixStudio.Core

/// Floating-point rounding noise shown as 0 (v1.0, decision D8): the vectors of eigen, svd, qr and orthogonalize
/// (1e-8 of the vector's largest entry), and elimination (the pivot test, tolerance · max|A|).
[<TestClass>]
type FloatNoiseTests() =
    let parse (text: string) = text.Split(';') |> Array.map (fun row -> row.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let calculate operation mode steps a =
        MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = mode, A = parse a, ShowSteps = steps))
    let floating operation a = calculate operation ArithmeticMode.Float false a
    let cells name (result: CalculationResult) = (result.Outputs |> Array.find (fun o -> o.Name = name)).Cells
    let rows name result = cells name result |> Array.map (String.concat " ") |> String.concat ";"
    let cell name row column result =
        let grid = cells name result
        grid[row][column]
    /// A written number in scientific notation with an exponent of -11 or less: rounding noise.
    let noisy (text: string) = text.Contains "E-1" || text.Contains "E-2" || text.Contains "E-3"
    let anyNoise (grid: string array array) = grid |> Array.exists (Array.exists noisy)

    [<TestMethod>]
    member _.EigenvectorsShowZeroWhereTheyWereNoise() =
        // v0.9.0: 1.387778781E-17 in the second eigenvector of the symmetric matrix, 1.110223025E-15 in the
        // second (repeated) eigenvector of the Jordan block.
        let symmetric = floating "eigen" "2 1 0;1 2 1;0 1 2"
        Assert.IsFalse(anyNoise (cells "V" symmetric))
        Assert.IsTrue(cells "V" symmetric |> Array.exists (Array.contains "0"))
        let jordan = floating "eigen" "2 1;0 2"
        Assert.AreEqual("1 -1;0 0", rows "V" jordan)
        // The residual is still computed from the library's values, so it stays nonzero.
        Assert.IsGreaterThan(0.0, jordan.RelativeResidual.Value)

    [<TestMethod>]
    member _.SvdAndQrFactorsShowZeroWhereTheyWereNoise() =
        let tall = floating "svd" "1 0;2 1;0 1"
        Assert.AreEqual("0", cell "U" 1 1 tall)
        Assert.IsFalse(anyNoise (cells "Vᵀ" (floating "svd" "1 2 0;0 1 1")))
        Assert.IsFalse(anyNoise (cells "Vᵀ" (floating "svd" "1 2 3;2 4 1;3 6 0")))
        let qr = floating "qr" "1 2 3;2 4 1;3 6 0"
        Assert.AreEqual("0", cell "R" 1 1 qr)
        Assert.IsFalse(anyNoise (cells "Q" qr))
        Assert.IsFalse(anyNoise (cells "result" (floating "orthogonalize" "1 2 3;2 4 1;3 6 0")))

    [<TestMethod>]
    member _.SmallEntriesAboveTheThresholdStay() =
        // An eigenvector entry of about 1e-6 of the largest is a value, not noise.
        let v = cells "V" (floating "eigen" "1 0.000001;0.000001 2")
        Assert.IsTrue(v |> Array.exists (Array.exists (fun cell -> cell.Contains "E-")))
        // -5e-7 is far above the pivot test (1e-12 · 4.000001): the second row of ref keeps it.
        let kept = cell "result" 1 1 (floating "ref" "1 2;2 4.000001")
        Assert.AreEqual(-5e-7, Double.Parse(kept, Globalization.CultureInfo.InvariantCulture), 1e-12)

    [<TestMethod>]
    member _.EliminationShowsZeroForWhatItTakesAsZero() =
        // v0.9.0: rref [1 2 3; 4 5 6; 7 8 9] ended in "0 0 -7.771561172E-16" (ref in 1.110223025E-16).
        let shown name result =
            (result: CalculationResult).Outputs |> Array.find (fun o -> o.Name = name) |> fun o -> o.Display
                                                |> Array.map (String.concat " ") |> String.concat ";"
        let rref = floating "rref" "1 2 3;4 5 6;7 8 9"
        Assert.AreEqual("1 0 -1;0 1 2;0 0 0", shown "result" rref)
        Assert.AreEqual("0 0 0", (cells "result" rref)[2] |> String.concat " ")
        let reduced = floating "ref" "1 2 3;4 5 6;7 8 9"
        Assert.AreEqual("7 8 9;0 0.8571428571 1.714285714;0 0 0", shown "result" reduced)
        Assert.AreEqual("0 0 0", (cells "result" reduced)[2] |> String.concat " ")
        // v0.9.0: the last RREF snapshot of null-space ended in 1.110223025E-16.
        let steps = (calculate "null-space" ArithmeticMode.Float true "1 2 0 1;2 4 1 3;3 6 1 4").Steps
        Assert.IsFalse(steps |> Array.exists (fun step -> anyNoise step.Snapshot.Cells))

    [<TestMethod>]
    member _.EntriesWithinTheCutoffGetNoRowOperation() =
        // 1e-14 is below tolerance · max|A| = 1e-12: no pivot (as before) and now no row operation either.
        let result = calculate "rref" ArithmeticMode.Float true "1 0;0.00000000000001 1"
        Assert.IsFalse(result.Steps |> Array.exists (fun step -> step.Kind = StepKind.SubtractRowMultiple))
        Assert.AreEqual("0", result.Steps[0].Snapshot.Cells[1][0])
        Assert.AreEqual("1 0;0 1", rows "result" result)

    [<TestMethod>]
    member _.ExactModeIsUnchanged() =
        // Exact elimination passes cutoff 0: a tiny exact entry is a value and is eliminated with a step.
        let result = calculate "rref" ArithmeticMode.Exact true "1 0;1/100000000000000 1"
        Assert.IsTrue(result.Steps |> Array.exists (fun step -> step.Kind = StepKind.SubtractRowMultiple))
        Assert.AreEqual("1/100000000000000", result.Steps[0].Snapshot.Cells[1][0])

    [<TestMethod>]
    member _.ComplexEigenvectorsAreOneVector() =
        // The rotation by 90°: eigenvalues ±i; each complex eigenvector is cleaned as a whole.
        let result = floating "eigen" "0 -1;1 0"
        Assert.IsFalse(anyNoise (cells "V" result))
        Assert.IsTrue(cells "V" result |> Array.exists (Array.exists (fun cell -> cell.Contains "i")))
