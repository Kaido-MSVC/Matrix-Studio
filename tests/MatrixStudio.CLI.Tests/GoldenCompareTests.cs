namespace MatrixStudio.Cli.Tests;

/// <summary>The rule that tells "only the last digits of floating-point numbers" from other differences.</summary>
[TestClass]
public sealed class GoldenCompareTests
{
    private static GoldenDifference Kind(string expected, string actual, bool exact = false) => GoldenCompare.Compare(expected, actual, exact).Kind;

    [TestMethod]
    public void OneUnitOfTheLastDigitIsLastDigits()
    {
        Assert.AreEqual(GoldenDifference.LastDigits, Kind("x = 1.234567891\n", "x = 1.234567892\n"));            // 10 digits
        Assert.AreEqual(GoldenDifference.LastDigits, Kind("[\"0.5000000000000002\"]", "[\"0.5000000000000003\"]"));   // 17 digits
        Assert.AreEqual(GoldenDifference.LastDigits, Kind("-2.5E-17", "-2.6E-17"));
        Assert.AreEqual(GoldenDifference.LastDigits, Kind("1.9999999999", "2.000000000"));                    // a carry
        Assert.AreEqual(GoldenDifference.LastDigits, Kind("1.2", "1.2000000001"));                            // the finer digit counts
    }

    [TestMethod]
    public void TwoUnitsOrMoreIsOther()
    {
        Assert.AreEqual(GoldenDifference.Other, Kind("x = 1.234567891\n", "x = 1.234567893\n"));
        Assert.AreEqual(GoldenDifference.Other, Kind("0.5000000000000002", "0.5000000000000004"));
        Assert.AreEqual(GoldenDifference.Other, Kind("1E+100", "1.9E+100"));                                   // the finer digit is 1E+99
        Assert.AreEqual(GoldenDifference.Other, Kind("1.2", "1.2000000002"));
    }

    [TestMethod]
    public void EverythingElseIsOther()
    {
        Assert.AreEqual(GoldenDifference.Same, Kind("% Matrix Studio 0.9.0\n1.5", "% Matrix Studio 1.0.0\n1.5"));
        Assert.AreEqual(GoldenDifference.Other, Kind("0", "1E-17"));                                           // 0 stays written as 0
        Assert.AreEqual(GoldenDifference.Other, Kind("0.0", "0.1"));
        Assert.AreEqual(GoldenDifference.Other, Kind("1.5", "-1.5"));
        Assert.AreEqual(GoldenDifference.Other, Kind("7", "8"));                                               // integers
        Assert.AreEqual(GoldenDifference.Other, Kind("1/3", "1/4"));                                           // fractions
        Assert.AreEqual(GoldenDifference.Other, Kind("1.234567891", "1.234567892", exact: true));             // exact mode
        Assert.AreEqual(GoldenDifference.Other, Kind("U = 1.5", "V = 1.5"));                                   // text
        Assert.AreEqual(GoldenDifference.Other, Kind("1.5,2.5", "1.5,2.5,3.5"));                               // a number more
        Assert.AreEqual(GoldenDifference.Other, Kind("R2 1.5", "R3 1.5"));                                     // R2 is text
        Assert.AreEqual(GoldenDifference.Other, Kind("1.5\n", "1.5\r\n"));                                     // line ends
    }

    [TestMethod]
    public void TheFirstDifferenceIsLocated()
    {
        var comparison = GoldenCompare.Compare("a\nb = 1.234567891\n", "a\nb = 1.234567892\n", false);
        Assert.AreEqual(2, comparison.Line);
        Assert.AreEqual(15, comparison.Column);
        StringAssert.Contains(comparison.Detail, "1.234567891");
    }
}
