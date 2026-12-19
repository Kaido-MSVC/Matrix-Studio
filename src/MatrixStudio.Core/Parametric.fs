namespace MatrixStudio.Core

open System
open System.Numerics
open System.Text
open System.Threading

/// An element of ℚ(k), the rational functions of one parameter (v0.9.0). Polynomials are coefficients, highest power
/// first, as in Poly. Always reduced: no common factor, the denominator monic ([| 1 |] for a polynomial).
type internal RationalFunction = { Numerator: Rational[]; Denominator: Rational[] }

/// A non-zero rational function as ±(p·Πfᵢ^eᵢ)/(q·Πgⱼ^hⱼ): p/q in lowest terms, the factors primitive integer
/// polynomials with positive leading coefficients.
type internal FactoredFunction =
    { Negative: bool
      TopConstant: BigInteger; TopFactors: (BigInteger[] * int)[]
      BottomConstant: BigInteger; BottomFactors: (BigInteger[] * int)[] }

/// Arithmetic with one parameter: ℚ[k] and ℚ(k), and their standard text.
module internal Parametric =
    /// Decision D7: the degree of an input cell and of a result, and the size of a matrix with a parameter.
    let maxInputDegree = 4
    let maxResultDegree = 64
    let maxAxis = 8

    let private tooLarge () = Limits.fail "An intermediate fraction exceeds 16,384 bits."
    /// For the remainders inside a GCD: 2·64·16,384 bits bounds them; with room for one step.
    let private gcdLimit = 8_388_608L

    // ---- ℚ[k] ----

    let degree (p: Rational[]) = p.Length - 1
    let private isZeroPolynomial (p: Rational[]) = p.Length = 1 && p[0].IsZero

    /// L·p with integer coefficients, and L.
    let private integers (p: Rational[]) =
        let l = p |> Array.fold (fun (l: BigInteger) c -> l / BigInteger.GreatestCommonDivisor(l, c.Denominator) * c.Denominator) BigInteger.One
        p |> Array.map (fun c -> c.Numerator * (l / c.Denominator)), l

    /// As Poly.multiply, but with one reduction for each coefficient of the product instead of one for each term.
    let multiplyPolynomials (p: Rational[]) (q: Rational[]) =
        if isZeroPolynomial p || isZeroPolynomial q then [| Rational.Zero |]
        elif p.Length = 1 then Poly.scale p[0] q
        elif q.Length = 1 then Poly.scale q[0] p
        else
            let a, l = integers p
            let b, m = integers q
            // Denominators with little in common: one of their size would cost more than it saves.
            if l.GetBitLength() > Poly.bitLimit || m.GetBitLength() > Poly.bitLimit then Poly.multiply p q
            else Poly.multiplyInteger a b |> Array.map (fun c -> Rational.Create(c, l * m))

    /// p as c·P: c rational, P primitive with integer coefficients and a positive leading one. p is not zero.
    let private primitive (p: Rational[]) =
        let a, l = integers p
        let content = a |> Array.fold (fun g c -> BigInteger.GreatestCommonDivisor(g, c)) BigInteger.Zero
        let content = if a[0].Sign < 0 then -content else content
        Rational.Create(content, l), a |> Array.map (fun c -> c / content)

    /// p ÷ q for integer polynomials when q divides p; a remainder would be a bug.
    let private divideExactly (p: BigInteger[]) (q: BigInteger[]) =
        let r = Array.copy p
        let quotient = Array.zeroCreate<BigInteger> (p.Length - q.Length + 1)
        for i in 0 .. quotient.Length - 1 do
            let mutable remainder = BigInteger.Zero
            quotient[i] <- BigInteger.DivRem(r[i], q[0], &remainder)
            if not remainder.IsZero then invalidOp "Internal check failed: exact polynomial division."
            for j in 0 .. q.Length - 1 do r[i + j] <- r[i + j] - quotient[i] * q[j]
        if r |> Array.exists (fun v -> not v.IsZero) then invalidOp "Internal check failed: exact polynomial division."
        quotient

    /// The primitive integer polynomial of p (not zero): the same roots.
    let primitivePart p = snd (primitive p)

    /// p ÷ q in ℚ[k] when q divides p; a remainder would be a bug.
    let dividePolynomials (p: Rational[]) (q: Rational[]) =
        if isZeroPolynomial p then p
        elif q.Length = 1 then Poly.scale (Rational.Divide(Rational.One, q[0])) p
        else
            // By Gauss' lemma the quotient of the primitive parts has integer coefficients.
            let cp, p = primitive p
            let cq, q = primitive q
            let c = Rational.Divide(cp, cq)
            divideExactly p q |> Array.map (fun v -> Rational.Multiply(c, Rational.Create(v, BigInteger.One)))

    // ---- ℚ(k) ----

    let private one = [| Rational.One |]
    let polynomial (p: Rational[]) = { Numerator = p; Denominator = one }
    let constant (c: Rational) = polynomial [| c |]
    let zero = constant Rational.Zero
    let unit = constant Rational.One
    /// The parameter itself.
    let variable = polynomial [| Rational.One; Rational.Zero |]

    let isZero (f: RationalFunction) = isZeroPolynomial f.Numerator
    let isPolynomial (f: RationalFunction) = f.Denominator.Length = 1
    /// The value when the parameter does not occur, else None.
    let tryConstant (f: RationalFunction) = if isPolynomial f && f.Numerator.Length = 1 then Some f.Numerator[0] else None
    /// The larger degree of numerator and denominator.
    let degreeOf (f: RationalFunction) = max (degree f.Numerator) (degree f.Denominator)

    /// n/d reduced; d is not zero.
    let private reduced (n: Rational[]) (d: Rational[]) =
        if isZeroPolynomial n then zero
        elif d.Length = 1 then polynomial (Poly.scale (Rational.Divide(Rational.One, d[0])) n)
        else
            let cn, pn = primitive n
            let cd, pd = primitive d
            let g = try Poly.gcdInteger gcdLimit CancellationToken.None pn pd with Poly.TooLarge -> tooLarge ()
            let pn, pd = divideExactly pn g, divideExactly pd g
            let lead = Rational.Create(pd[0], BigInteger.One)
            let factor = Rational.Divide(cn, Rational.Multiply(cd, lead))
            let rational (p: BigInteger[]) = p |> Array.map (fun c -> Rational.Create(c, BigInteger.One))
            { Numerator = Poly.scale factor (rational pn); Denominator = Poly.scale (Rational.Divide(Rational.One, lead)) (rational pd) }

    let add (f: RationalFunction) (g: RationalFunction) =
        if isPolynomial f && isPolynomial g then polynomial (Poly.add f.Numerator g.Numerator)
        else
            reduced (Poly.add (multiplyPolynomials f.Numerator g.Denominator) (multiplyPolynomials g.Numerator f.Denominator))
                    (multiplyPolynomials f.Denominator g.Denominator)

    let negate (f: RationalFunction) = { f with Numerator = Poly.scale (Rational.Create(BigInteger.MinusOne, BigInteger.One)) f.Numerator }
    let subtract f g = add f (negate g)

    let multiply (f: RationalFunction) (g: RationalFunction) =
        if isPolynomial f && isPolynomial g then polynomial (multiplyPolynomials f.Numerator g.Numerator)
        else reduced (multiplyPolynomials f.Numerator g.Numerator) (multiplyPolynomials f.Denominator g.Denominator)

    /// f/g; g is not zero.
    let divide (f: RationalFunction) (g: RationalFunction) =
        if isZero g then Limits.fail "A fraction cannot have a zero denominator."
        reduced (multiplyPolynomials f.Numerator g.Denominator) (multiplyPolynomials f.Denominator g.Numerator)

    /// f^n for n ≥ 0. The caller has checked the degree of the result.
    let power (f: RationalFunction) n = (unit, seq { 1 .. n }) ||> Seq.fold (fun product _ -> multiply product f)

    /// The value at k = x; None when the denominator is zero there.
    let valueAt (x: Rational) (f: RationalFunction) =
        let value (p: Rational[]) = p |> Array.fold (fun acc c -> Rational.Add(Rational.Multiply(acc, x), c)) Rational.Zero
        let d = value f.Denominator
        if d.IsZero then None else Some (Rational.Divide(value f.Numerator, d))

    /// Refuses a result past the degree limit.
    let checkedResult (f: RationalFunction) =
        if degreeOf f > maxResultDegree then Limits.fail $"The result exceeds degree {maxResultDegree} in the parameter."
        f

    // ---- Factors ----

    /// The parameter itself, the only factor written without parentheses.
    let isVariable (p: BigInteger[]) = p.Length = 2 && p[0].IsOne && p[1].IsZero

    /// The GCD of primitive integer polynomials, without the 16,384-bit limit of the results: intermediate remainders
    /// of coefficients within it can be longer, but not past this limit for the degrees here.
    let gcd token (p: BigInteger[]) (q: BigInteger[]) =
        try Poly.gcdInteger gcdLimit token p q with Poly.TooLarge -> tooLarge ()

    /// p = Π sᵢ^i for a primitive p, as (sᵢ, i) with sᵢ square-free of degree ≥ 1 (Musser's algorithm).
    let private squareFreeParts token (p: BigInteger[]) =
        if p.Length = 2 || Poly.squareFreeQuickly p then [ p, 1 ]
        else
            let repeated = gcd token p (Poly.derivativeInteger p)
            let rec parts (w: BigInteger[]) (c: BigInteger[]) i =
                if w.Length = 1 then []
                else
                    let y = gcd token w c
                    let z = divideExactly w y
                    let rest = parts y (divideExactly c y) (i + 1)
                    if z.Length > 1 then (z, i) :: rest else rest
            parts (divideExactly p repeated) repeated 1

    /// The factors of a primitive p (positive leading coefficient, degree ≥ 1) over ℤ with their multiplicities: every
    /// linear and every quadratic factor, without exception, and what is left of each multiplicity in one piece
    /// (factors of degree 3 and more may stay together). Their product is p.
    /// Order: by degree, then linear factors by root from large to small (k, then k − 1, k + 2), others by coefficients.
    let factors (token: CancellationToken) (p: BigInteger[]) : (BigInteger[] * int)[] =
        let found =
            [| for part, multiplicity in squareFreeParts token p do
                   // By y = a·k with a the leading coefficient: aⁿ⁻¹·part(y/a) is monic, its roots are a times those of part.
                   let a = part[0]
                   let monic = part |> Array.mapi (fun i c -> if i = 0 then BigInteger.One else c * BigInteger.Pow(a, i - 1))
                   let bound = part |> Array.fold (fun m c -> BigInteger.Max(m, BigInteger.Abs c)) BigInteger.Zero |> (+) a
                   /// The primitive factor of part that belongs to the factor f(y) of the monic polynomial.
                   let back (f: BigInteger[]) =
                       let d = f.Length - 1
                       let c = f |> Array.mapi (fun i v -> v * BigInteger.Pow(a, d - i))
                       let content = c |> Array.fold (fun g v -> BigInteger.GreatestCommonDivisor(g, v)) BigInteger.Zero
                       c |> Array.map (fun v -> v / content)
                   let mutable rest = monic
                   for root in Poly.integerRoots token monic bound do
                       yield back [| BigInteger.One; -root |], multiplicity
                       rest <- fst (Poly.syntheticDivision rest root)
                   let quadratics, rest = Poly.allQuadraticFactors token rest bound
                   for q in quadratics do yield back q, multiplicity
                   if rest.Length > 1 then yield back rest, multiplicity |]
        let compare (x: BigInteger[], _) (y: BigInteger[], _) =
            if x.Length <> y.Length then compare x.Length y.Length
            elif isVariable x || isVariable y then compare (isVariable y) (isVariable x)
            // −x₁/x₀ > −y₁/y₀ comes first.
            elif x.Length = 2 then (x[1] * y[0]).CompareTo(y[1] * x[0])
            else Seq.map2 (fun (u: BigInteger) (v: BigInteger) -> u.CompareTo v) x y |> Seq.tryFind ((<>) 0) |> Option.defaultValue 0
        Array.sortWith compare found

    /// f (not zero) with numerator and denominator factored.
    let factored (token: CancellationToken) (f: RationalFunction) =
        let split (p: Rational[]) =
            let c, q = primitive p
            c, (if q.Length = 1 then [||] else factors token q)
        let cn, top = split f.Numerator
        let cd, bottom = split f.Denominator
        let c = Rational.Divide(cn, cd)
        { Negative = c.Numerator.Sign < 0
          TopConstant = BigInteger.Abs c.Numerator; TopFactors = top
          BottomConstant = c.Denominator; BottomFactors = bottom }

    // ---- Standard text ----
    // No white space, so a cell stays one field in text files and coefficient lists. It reads back to the same value.

    /// "3k^2-(1/2)k+1", highest power first; a fraction before the parameter in parentheses.
    let polynomialText (name: string) (p: Rational[]) =
        let text = StringBuilder()
        p |> Array.iteri (fun i c ->
            if not c.IsZero then
                let power = degree p - i
                let negative = c.Numerator.Sign < 0
                if negative then text.Append '-' |> ignore
                elif text.Length > 0 then text.Append '+' |> ignore
                let magnitude = Rational.Create(BigInteger.Abs c.Numerator, c.Denominator)
                if power = 0 then text.Append(string magnitude) |> ignore
                else
                    if not magnitude.Denominator.IsOne then text.Append('(').Append(string magnitude).Append(')') |> ignore
                    elif not magnitude.Numerator.IsOne then text.Append(string magnitude) |> ignore
                    text.Append name |> ignore
                    if power > 1 then text.Append('^').Append(power) |> ignore)
        if text.Length = 0 then "0" else text.ToString()

    let integerText name (p: BigInteger[]) = p |> Array.map (fun c -> Rational.Create(c, BigInteger.One)) |> polynomialText name

    /// "k(k-1)^2": the factors one after the other, "" for none.
    let private factorsText name (items: (BigInteger[] * int)[]) =
        items |> Array.map (fun (p, e) ->
            (if isVariable p then name else "(" + integerText name p + ")") + (if e = 1 then "" else $"^{e}"))
        |> String.concat ""

    /// Whether the factored form of a polynomial says more than the expanded one: more than one factor, a power, or a
    /// constant taken out ("2(k+1)"). Not for a constant, c·k and an unsplit polynomial up to its sign.
    let isFactorable (parts: FactoredFunction) =
        match parts.TopFactors with
        | [||] -> false
        | [| p, 1 |] -> not (isVariable p) && not (parts.TopConstant.IsOne && parts.BottomConstant.IsOne)
        | _ -> true

    /// A polynomial (not zero) as a product, "-2k(k-1)^2", "(1/2)(k+1)(k-3)"; its expanded text when that says as much.
    let factoredText (token: CancellationToken) (name: string) (p: Rational[]) =
        let parts = factored token (polynomial p)
        if not (isFactorable parts) then polynomialText name p
        else
            let constant =
                if parts.BottomConstant.IsOne then (if parts.TopConstant.IsOne then "" else string parts.TopConstant)
                else $"({parts.TopConstant}/{parts.BottomConstant})"
            (if parts.Negative then "-" else "") + constant + factorsText name parts.TopFactors

    /// A polynomial as its standard text; another function with factored numerator and denominator, the minus in front:
    /// "-(k+1)/(k+2)", "2k(k-1)^2/(3(k+2))", "1/k^2".
    let text (token: CancellationToken) (name: string) (f: RationalFunction) =
        if isPolynomial f then polynomialText name f.Numerator
        else
            let parts = factored token f
            let product (c: BigInteger) (items: (BigInteger[] * int)[]) =
                let body = factorsText name items
                if body = "" then string c elif c.IsOne then body else string c + body
            let bottom = product parts.BottomConstant parts.BottomFactors
            let single = parts.BottomConstant.IsOne && parts.BottomFactors.Length = 1
            (if parts.Negative then "-" else "") + product parts.TopConstant parts.TopFactors + "/" + (if single then bottom else "(" + bottom + ")")

    /// ℚ(k) for the generic matrix operations. Products are refused past the degree limit.
    let field (token: CancellationToken) (name: string) : Field<RationalFunction> =
        let format = text token name
        { Zero = zero; One = unit
          Add = fun a b -> checkedResult (add a b)
          Subtract = fun a b -> checkedResult (subtract a b)
          Multiply = fun a b -> checkedResult (multiply a b)
          Divide = fun a b -> checkedResult (divide a b)
          Score = fun a -> if isZero a then 0.0 else 1.0
          Format = format; Pretty = format }
