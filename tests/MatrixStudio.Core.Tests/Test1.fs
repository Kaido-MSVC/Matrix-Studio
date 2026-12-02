namespace MatrixStudio.Core.Tests

open System
open System.Globalization
open System.IO
open System.Threading
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

[<assembly: Parallelize(Scope = ExecutionScope.MethodLevel)>]
do ()

[<TestClass>]
type CoreTests() =
    let run operation a b = MatrixEngine.Calculate(CalculationRequest(Operation = operation, A = a, B = b))
    let request operation a b = CalculationRequest(Operation = operation, A = a, B = b)
    let parse text = MatrixFiles.Parse(text, "auto")
    let number (text: string) = Double.Parse(text, CultureInfo.InvariantCulture)
    let value (result: CalculationResult) = result.Outputs[0].Cells[0][0]
    let assertCell n (result: CalculationResult) r c =
        Assert.AreEqual(n, number (result.Outputs[0].Cells.[r].[c]), 1e-10)
    let residual (result: CalculationResult) =
        Assert.IsTrue(result.RelativeResidual.HasValue)
        Assert.IsLessThan(1e-10, result.RelativeResidual.Value)

    [<TestMethod>]
    member _.RectangularMultiplicationTrace() =
        let input = request "multiply" (parse "1 2 3\n4 5 6") (parse "1 2\n3 4\n5 6")
        input.ShowSteps <- true
        let r = MatrixEngine.Calculate input
        assertCell 22.0 r 0 0
        assertCell 64.0 r 1 1
        Assert.AreEqual(4, r.Steps.Length)
        Assert.AreEqual("22", r.Steps[0].Snapshot.Cells[0][0])
        Assert.AreEqual("64", r.Steps[3].Snapshot.Cells[1][1])

    [<TestMethod>]
    member _.BasicOperationsAndGenerators() =
        let a, b = parse "1 2\n3 4", parse "2 1\n0 3"
        Assert.AreEqual("-2", run "determinant" a [||] |> value)
        Assert.AreEqual("5", run "trace" a [||] |> value)
        assertCell 6.0 (run "norm-1" a [||]) 0 0
        assertCell 7.0 (run "norm-inf" a [||]) 0 0
        assertCell 3.0 (run "add" a b) 0 0
        assertCell -1.0 (run "subtract" a b) 0 0
        assertCell 12.0 (run "hadamard" a b) 1 1
        assertCell 12.0 (run "kronecker" a b) 3 3
        assertCell 3.0 (run "transpose" a [||]) 0 1
        let generator = CalculationRequest(Operation="identity", Rows=2, Columns=2)
        assertCell 1.0 (MatrixEngine.Calculate generator) 1 1
        generator.Operation <- "zeros"
        Assert.AreEqual("0", run "rank" (MatrixEngine.Calculate(generator).Outputs[0].Cells) [||] |> value)
        generator.Operation <- "hilbert"
        assertCell (1.0 / 3.0) (MatrixEngine.Calculate generator) 1 1
        generator.Operation <- "random"
        generator.Seed <- Nullable 19
        let first = MatrixEngine.Calculate(generator).Outputs[0].Cells
        Assert.AreEqual(first[0][0], MatrixEngine.Calculate(generator).Outputs[0].Cells[0][0])
        generator.Operation <- "symmetric"
        let symmetric = MatrixEngine.Calculate(generator).Outputs[0].Cells
        Assert.AreEqual(symmetric[0][1], symmetric[1][0])
        generator.Operation <- "diagonal"
        generator.A <- parse "4 5"
        assertCell 5.0 (MatrixEngine.Calculate generator) 1 1
        let power = request "power" (parse "2 0\n0 4") [||]
        power.Exponent <- -2
        assertCell 0.0625 (MatrixEngine.Calculate power) 1 1

    [<TestMethod>]
    member _.InvalidInputsAndLimits() =
        for v in [ "NaN"; "Infinity"; "1e3000"; "=1" ] do
            Assert.ThrowsExactly<ArgumentException>(fun () -> run "trace" [|[|v|]|] [||] |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> run "add" (parse "1 2") (parse "1") |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> run "inverse" (parse "1 2\n2 4") [||] |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> run "inverse" (parse "1 0\n0 1e-15") [||] |> ignore) |> ignore
        let oversized = CalculationRequest(Operation="zeros", Rows=Int32.MaxValue, Columns=Int32.MaxValue)
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate oversized |> ignore) |> ignore
        let kron = MatrixEngine.Calculate(CalculationRequest(Operation="ones", Rows=2000, Columns=1)).Outputs[0].Cells
        Assert.ThrowsExactly<ArgumentException>(fun () -> run "kronecker" kron kron |> ignore) |> ignore
        use source = new CancellationTokenSource()
        source.Cancel()
        Assert.ThrowsExactly<OperationCanceledException>(fun () -> MatrixEngine.Calculate(oversized,source.Token) |> ignore) |> ignore

    [<TestMethod>]
    member _.ExactArithmeticAndSteps() =
        let exact = request "add" (parse "0.125 -2/-4") (parse "1/8 0.25")
        exact.Mode <- ArithmeticMode.Exact
        exact.ShowSteps <- true
        let answer = MatrixEngine.Calculate exact
        CollectionAssert.AreEqual([|"1/4";"3/4"|], answer.Outputs[0].Cells[0])
        Assert.AreEqual(3, answer.Steps.Length)
        exact.Operation <- "inverse"
        exact.A <- parse "2 1\n1 2"
        let inverse = MatrixEngine.Calculate exact
        CollectionAssert.AreEqual([|"2/3";"-1/3"|], inverse.Outputs[0].Cells[0])
        Assert.AreEqual("2/3", inverse.Steps[inverse.Steps.Length-1].Snapshot.Cells[0][2])
        exact.Operation <- "determinant"
        Assert.AreEqual("3", MatrixEngine.Calculate exact |> value)
        exact.A <- parse "2/0"
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate exact |> ignore) |> ignore
        exact.Operation <- "svd"
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixEngine.Calculate exact |> ignore) |> ignore

    [<TestMethod>]
    member _.LinearSystemClassesInBothModes() =
        for arithmetic in [ArithmeticMode.Float; ArithmeticMode.Exact] do
            for showSteps in [false; true] do
                let input = request "solve" (parse "2 0\n0 4") (parse "6\n8")
                input.Mode <- arithmetic
                input.ShowSteps <- showSteps
                let unique = MatrixEngine.Calculate input
                Assert.AreEqual("unique", unique.Status)
                assertCell 3.0 unique 0 0
                assertCell 2.0 unique 1 0
                input.A <- parse "1 2\n2 4"
                input.B <- parse "3\n6"
                let infinite = MatrixEngine.Calculate input
                Assert.AreEqual("infinite", infinite.Status)
                let basis = infinite.Outputs[1].Cells
                Assert.AreEqual(0.0, number (basis.[0].[0]) + 2.0 * number (basis.[1].[0]), 1e-10)
                input.B <- parse "3\n7"
                Assert.AreEqual("inconsistent", MatrixEngine.Calculate(input).Status)
        let wide = run "solve" (parse "1 0 0\n0 1 0") (parse "2\n3")
        Assert.AreEqual("infinite", wide.Status)
        assertCell 2.0 wide 0 0
        let least = run "least-squares" (parse "1\n1\n1") (parse "1\n2\n9")
        assertCell 4.0 least 0 0
        let mixed = run "solve" (parse "1\n0") (parse "1e50 0\n0 1e-50")
        Assert.AreEqual("inconsistent", mixed.Status)

    [<TestMethod>]
    member _.DecompositionsAndComplexEigenpair() =
        let a = parse "2 1\n1 3"
        for operation in ["lu";"qr";"svd";"cholesky";"inverse";"eigen"] do
            residual (run operation a [||])
        let wide = parse "1 2 3\n4 5 6"
        for operation in ["svd";"qr";"pinv"] do
            residual (run operation wide [||])
        residual (run "lu" (parse "0 1 2\n0 0 3\n4 5 6") [||])
        let eigen = run "eigen" (parse "0 -1\n1 0") [||]
        residual eigen
        let lambda = eigen.Outputs[0].Cells |> Array.map Array.head
        CollectionAssert.AreEquivalent([|"0+1i";"0-1i"|],lambda)
        let vector = eigen.Outputs[1].Cells
        Assert.IsTrue(vector |> Array.collect id |> Array.exists (fun v -> v.EndsWith("i")))
        let bad = run "condition" (parse "1 0\n0 1e-11") [||] |> value |> number
        Assert.IsGreaterThan(1e10, bad)

    [<TestMethod>]
    member _.VectorGeometry() =
        let a, b = parse "3 0 0", parse "0 4 0"
        assertCell 0.0 (run "dot" a b) 0 0
        assertCell 12.0 (run "cross" a b) 2 0
        assertCell 12.0 (run "outer" a b) 0 1
        assertCell (Math.PI/2.0) (run "angle" a b) 0 0
        assertCell 3.0 (run "length" a [||]) 0 0
        assertCell 1.0 (run "normalize" a [||]) 0 0
        assertCell 3.0 (run "project" (parse "3 4 0") a) 0 0

    [<TestMethod>]
    member _.ImportExportAndNoOverwrite() =
        let matrix = parse "1/3 -2/5\n0.12 7"
        for t in ["csv";"tsv";"json";"txt"] do
            let roundtrip = MatrixFiles.Parse(MatrixFiles.Format(matrix,t),t)
            CollectionAssert.AreEqual(matrix[0],roundtrip[0])
        Assert.ThrowsExactly<ArgumentException>(fun () -> MatrixFiles.Parse("=1+1,2","csv") |> ignore) |> ignore
        let options = CalculationRequest(Operation="divide", A = parse "1", Scalar="3", Precision=3)
        let answer = MatrixEngine.Calculate(options).Outputs[0]
        Assert.AreEqual("0.333", answer.Display[0][0])
        Assert.AreNotEqual(answer.Display[0][0], answer.Cells[0][0])
        let folder = Directory.CreateTempSubdirectory("matrix-files-").FullName
        try
            let target = Path.Combine(folder,"matrix.csv")
            MatrixFiles.WriteText(target,"1,2",false)
            Assert.ThrowsExactly<IOException>(fun () -> MatrixFiles.WriteText(target,"99",false)) |> ignore
            Assert.AreEqual("1,2", File.ReadAllText target)
            Assert.HasCount(1, Directory.GetFiles folder)
        finally Directory.Delete(folder,true)
