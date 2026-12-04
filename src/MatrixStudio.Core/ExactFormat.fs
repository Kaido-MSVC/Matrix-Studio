namespace MatrixStudio.Core

open System
open System.Globalization
open System.Numerics
open System.Text

/// Display forms for exact (fraction) results. Shared by the GUI and the CLI; results themselves stay fractions.
[<AbstractClass; Sealed>]
type ExactFormat private () =
    /// Digits after the point (non-repeating part plus period) beyond which a fraction keeps its fraction form.
    static member DefaultMaxDigits = 100

    /// Writes an exact result cell ("7/3", "-1/3", "1/8", "5") as a decimal with the period in parentheses
    /// ("2.(3)", "-0.(3)", "0.125", "5"). Anything that is not an integer or a fraction comes back unchanged, and
    /// so does a fraction whose non-repeating part plus period would exceed maxDigits digits: compare the result
    /// with the input to tell. Long division only, never factorization, so the cost is at most maxDigits steps
    /// however large the denominator: 1/d = 0.(…) needs the remainder to come back to the one after the
    /// non-repeating part, which it must, as the part after the factors 2 and 5 is purely periodic.
    static member ToRepeating(cell: string, maxDigits: int) : string =
        ArgumentNullException.ThrowIfNull(cell)
        ArgumentOutOfRangeException.ThrowIfLessThan(maxDigits, 1)
        let slash = cell.IndexOf '/'
        let parse (text: string) =
            match BigInteger.TryParse(text.Trim(), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture) with
            | true, value -> ValueSome value
            | _ -> ValueNone
        if slash < 0 then cell
        else
            match parse (cell.Substring(0, slash)), parse (cell.Substring(slash + 1)) with
            | ValueSome n, ValueSome d when not d.IsZero ->
                let divisor = BigInteger.GreatestCommonDivisor(n, d) * BigInteger(d.Sign)
                let n, d = n / divisor, d / divisor
                if d.IsOne then n.ToString(CultureInfo.InvariantCulture)
                else
                    // Non-repeating length p = max(exponent of 2, exponent of 5) in d; stop counting past the limit.
                    let twos = BigInteger.TrailingZeroCount d
                    let mutable fives = 0
                    let mutable rest = d
                    while fives <= maxDigits && (rest % BigInteger(5)).IsZero do
                        rest <- rest / BigInteger(5)
                        fives <- fives + 1
                    if twos > BigInteger(maxDigits) || fives > maxDigits then cell
                    else
                        let p = max (int twos) fives
                        let mutable remainder = BigInteger.Zero
                        let whole = BigInteger.DivRem(BigInteger.Abs n, d, &remainder)
                        let digits = StringBuilder()
                        let next () =
                            let scaled = remainder * BigInteger(10)
                            let mutable left = BigInteger.Zero
                            let digit = BigInteger.DivRem(scaled, d, &left)
                            remainder <- left
                            digits.Append(char (int '0' + int digit)) |> ignore
                        for _ in 1 .. p do next ()
                        let sign = if n.Sign < 0 then "-" else ""
                        let head = sign + whole.ToString(CultureInfo.InvariantCulture) + "."
                        if remainder.IsZero then head + digits.ToString()
                        else
                            let start = remainder
                            let mutable period = 0
                            let mutable closed = false
                            while not closed && p + period < maxDigits do
                                next ()
                                period <- period + 1
                                closed <- remainder = start
                            if not closed then cell
                            else head + digits.ToString(0, p) + "(" + digits.ToString(p, period) + ")"
            | _ -> cell
