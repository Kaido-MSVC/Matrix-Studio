namespace MatrixStudio.Core.Tests

open System
open System.Numerics
open MatrixStudio.Core
open Microsoft.VisualStudio.TestTools.UnitTesting

/// The 16,384-bit limit inside parallel loops (checked in v0.6.0 stage 2): Bareiss updates its rows in parallel
/// from 8 rows on, and the exact inverse back-substitutes its columns in parallel. Going past the limit there must
/// fall back to the textbook elimination (or give the usual message), never surface as an AggregateException.
/// Elimination's limit is a private constant, so the inputs are made large instead: 40 × 40 entries of about
/// 1,000 bits pass 16,384 bits near step 16, with over 20 rows left to update in parallel.
[<TestClass>]
type ParallelLimitTests() =
    let large n bits seed =
        let random = Random(seed: int)
        Array.init n (fun _ -> Array.init n (fun _ ->
            let bytes = Array.zeroCreate<byte> (bits / 8)
            random.NextBytes bytes
            let value = BigInteger(bytes, isUnsigned = true)
            string (if random.Next 2 = 0 then -value else value)))

    let outcome operation (a: string array array) =
        try
            MatrixEngine.Calculate(CalculationRequest(Operation = operation, Mode = ArithmeticMode.Exact, A = a)) |> ignore
            "ok"
        with
        | :? ArgumentException as e -> e.Message
        | :? AggregateException as e -> $"AggregateException: {e.Message}"

    [<TestMethod>]
    member _.BareissPastTheLimitInParallelRows() =
        let a = large 40 1000 1
        // determinant (Bareiss), rref (fraction-free Gauss–Jordan), inverse ([A | I] and the parallel back substitution),
        // null-space (Spaces): each falls back to the textbook elimination, which then gives the usual message.
        for operation in [ "determinant"; "rref"; "inverse"; "null-space" ] do
            let result = outcome operation a
            Assert.IsFalse(result.StartsWith("AggregateException", StringComparison.Ordinal), $"{operation}: {result}")
            Assert.IsTrue(result = "ok" || result = "An intermediate fraction exceeds 16,384 bits.", $"{operation}: {result}")

    [<TestMethod>]
    member _.CharacteristicPolynomialPastTheLimitInParallelProducts() =
        // Berkowitz' and Faddeev–LeVerrier's matrix products run in parallel from 8 rows: both past the limit here.
        Assert.AreEqual("An intermediate fraction exceeds 16,384 bits.", outcome "char-poly" (large 40 1000 2))
