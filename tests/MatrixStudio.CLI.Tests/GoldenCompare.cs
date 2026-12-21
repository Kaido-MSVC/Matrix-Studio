using System.Globalization;
using System.Numerics;
using System.Text.RegularExpressions;

namespace MatrixStudio.Cli.Tests;

/// <summary>How a golden output and a new one differ (docs/COMPATIBILITY.md, sections 2 and 9).</summary>
public enum GoldenDifference
{
    /// <summary>The same, the product version in "Matrix Studio X.Y.Z" aside.</summary>
    Same,
    /// <summary>
    /// Only the last digits of floating-point numbers: the text between the numbers is the same, there are as many
    /// numbers, and each pair that differs differs by at most one unit of the finer last written digit of the two
    /// (1.234567891 and 1.234567892; 0.5000000000000002 and 0.5000000000000003). Not a breaking change: the golden
    /// file may be updated with a CHANGELOG entry.
    /// </summary>
    LastDigits,
    /// <summary>Anything else: judged by section 2 of COMPATIBILITY.</summary>
    Other,
}

/// <param name="Line">Line of the first difference, from 1 (0 when the same).</param>
/// <param name="Column">Column of the first difference, from 1.</param>
/// <param name="Detail">What differs there.</param>
public sealed record GoldenComparison(GoldenDifference Kind, int Line, int Column, string Detail);

public static partial class GoldenCompare
{
    // A number not glued to a word or another number: "R2", "x1" and "0.9.0" are text. An integer has no point and no
    // exponent; only numbers with one of them are floating-point numbers that may differ in their last digit.
    [GeneratedRegex(@"(?<![\w.])[-+]?(?:\d+\.\d*|\.\d+|\d+)(?:[eE][-+]?\d+)?(?![\d.])")]
    private static partial Regex NumberPattern();

    [GeneratedRegex(@"Matrix Studio \d+\.\d+\.\d+")]
    private static partial Regex VersionPattern();

    public static string Normalize(string text) => VersionPattern().Replace(text, "Matrix Studio <version>");

    /// <summary>Compares a golden output with a new one. exact: no number may differ at all (exact mode).</summary>
    public static GoldenComparison Compare(string expected, string actual, bool exact)
    {
        expected = Normalize(expected);
        actual = Normalize(actual);
        if (expected == actual) return new(GoldenDifference.Same, 0, 0, "");
        var (line, column, detail) = FirstDifference(expected, actual);
        var oldNumbers = NumberPattern().Matches(expected);
        var newNumbers = NumberPattern().Matches(actual);
        bool lastDigits = !exact && oldNumbers.Count == newNumbers.Count
            && NumberPattern().Replace(expected, "#") == NumberPattern().Replace(actual, "#")
            && oldNumbers.Zip(newNumbers).All(pair => pair.First.Value == pair.Second.Value || WithinLastDigit(pair.First.Value, pair.Second.Value));
        return new(lastDigits ? GoldenDifference.LastDigits : GoldenDifference.Other, line, column, detail);
    }

    /// <summary>
    /// Two floating-point numbers that differ by at most one unit of the finer last digit written. Integers, zero
    /// on either side and different signs never do.
    /// </summary>
    public static bool WithinLastDigit(string a, string b)
    {
        if (!Parse(a, out var ma, out int ea) || !Parse(b, out var mb, out int eb)) return false;
        if (ma.IsZero || mb.IsZero || ma.Sign != mb.Sign) return false;
        int finer = Math.Min(ea, eb);
        var difference = BigInteger.Abs(ma * BigInteger.Pow(10, ea - finer) - mb * BigInteger.Pow(10, eb - finer));
        return difference <= BigInteger.One;
    }

    /// <summary>A floating-point number as mantissa × 10^exponent, the exponent that of its last written digit.</summary>
    private static bool Parse(string number, out BigInteger mantissa, out int exponent)
    {
        mantissa = BigInteger.Zero;
        exponent = 0;
        int e = number.IndexOfAny(['e', 'E']);
        string digits = e < 0 ? number : number[..e];
        int point = digits.IndexOf('.');
        if (point < 0 && e < 0) return false;   // an integer
        int power = e < 0 ? 0 : int.Parse(number[(e + 1)..], NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture);
        int fraction = point < 0 ? 0 : digits.Length - point - 1;
        mantissa = BigInteger.Parse(digits.Replace(".", ""), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture);
        exponent = power - fraction;
        return true;
    }

    private static (int Line, int Column, string Detail) FirstDifference(string expected, string actual)
    {
        int at = 0;
        while (at < expected.Length && at < actual.Length && expected[at] == actual[at]) at++;
        int line = 1, start = 0;
        for (int i = 0; i < at; i++)
            if (expected[i] == '\n') { line++; start = i + 1; }
        static string Near(string text, int at) =>
            text.Substring(Math.Max(0, at - 20), Math.Min(text.Length, at + 40) - Math.Max(0, at - 20)).Replace("\r", "\\r").Replace("\n", "\\n");
        return (line, at - start + 1, $"expected «{Near(expected, at)}», got «{Near(actual, at)}»");
    }
}
