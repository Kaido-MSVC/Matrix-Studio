namespace MatrixStudio.Core

open System
open System.Numerics

/// a + b√d with a, b rational and d a square-free integer other than 0 and 1 (v0.6.0, report 2.3.3). For d < 0,
/// √d is i√|d|: the same formulas give the complex numbers a + b·i√|d|. Created through Radical.create.
type internal Quadratic = { A: Rational; B: Rational; D: BigInteger }

/// ℚ(√d): arithmetic, the Field for the eliminations, the canonical text and the order of eigenvalues (D11).
module internal Radical =
    let private negate (x: Rational) = Rational.Subtract(Rational.Zero, x)
    let private ofInteger (n: BigInteger) = Rational.Create(n, BigInteger.One)

    let create (d: BigInteger) (a: Rational) (b: Rational) =
        if d.IsZero || d.IsOne then raise (InvalidOperationException("Internal check failed: d is 0 or 1."))
        { A = a; B = b; D = d }

    let isZero (x: Quadratic) = x.A.IsZero && x.B.IsZero
    let isReal (x: Quadratic) = x.D.Sign > 0 || x.B.IsZero

    /// The d of a result of x and y: one field ℚ(√d) per d, and d is always square-free (Poly.squareFreeInteger),
    /// so two irrational values with different d belong to different fields: combining them is a bug. A rational
    /// value (b = 0) belongs to every field.
    let private common (x: Quadratic) (y: Quadratic) =
        if x.D = y.D || y.B.IsZero then x.D
        elif x.B.IsZero then y.D
        else raise (InvalidOperationException("Internal check failed: values of two different fields ℚ(√d)."))

    let add (x: Quadratic) (y: Quadratic) = { A = Rational.Add(x.A, y.A); B = Rational.Add(x.B, y.B); D = common x y }
    let subtract (x: Quadratic) (y: Quadratic) = { A = Rational.Subtract(x.A, y.A); B = Rational.Subtract(x.B, y.B); D = common x y }
    let multiply (x: Quadratic) (y: Quadratic) =
        let d = common x y
        { A = Rational.Add(Rational.Multiply(x.A, y.A), Rational.Multiply(Rational.Multiply(x.B, y.B), ofInteger d))
          B = Rational.Add(Rational.Multiply(x.A, y.B), Rational.Multiply(x.B, y.A))
          D = d }
    /// x / y through the conjugate: (a + b√d)⁻¹ = (a − b√d)/(a² − d·b²); the norm is 0 only for y = 0.
    let divide (x: Quadratic) (y: Quadratic) =
        let d = common x y
        let norm = Rational.Subtract(Rational.Multiply(y.A, y.A), Rational.Multiply(Rational.Multiply(y.B, y.B), ofInteger d))
        let t = multiply x { y with B = negate y.B; D = d }
        { A = Rational.Divide(t.A, norm); B = Rational.Divide(t.B, norm); D = d }
    /// The conjugate a − b√d (the complex conjugate when d < 0).
    let conjugate (x: Quadratic) = { x with B = negate x.B }
    let ofRational d (r: Rational) = create d r Rational.Zero

    /// The pieces of the canonical text: the integers P, Q and the denominator q of (P + Q√d)/q.
    let private parts (a: Rational) (b: Rational) =
        let q = a.Denominator / BigInteger.GreatestCommonDivisor(a.Denominator, b.Denominator) * b.Denominator
        a.Numerator * (q / a.Denominator), b.Numerator * (q / b.Denominator), q

    /// c√d for d > 0 ("√5", "3√5"), c·i√|d| for d < 0 ("i", "2i", "i√3", "2i√3"); c > 0.
    let private radical (c: BigInteger) (d: BigInteger) =
        let coefficient = if c.IsOne then "" else string c
        if d.Sign > 0 then $"{coefficient}√{d}"
        else
            let m = -d
            if m.IsOne then $"{coefficient}i" else $"{coefficient}i√{m}"

    /// The text with the sign between the terms given (sign "±" for a pair): P + Q√d over q, in lowest terms.
    let private text (p: BigInteger) (q: BigInteger) (denominator: BigInteger) (sign: string) (d: BigInteger) =
        let root = radical (BigInteger.Abs q) d
        let numerator = if p.IsZero then (if sign = "+" then "" else sign) + root else $"{p}{sign}{root}"
        if denominator.IsOne then numerator
        elif p.IsZero then $"{numerator}/{denominator}"
        else $"({numerator})/{denominator}"

    /// The canonical text: "(1+√5)/2", "2-√2", "-√3/3", "1+2i", "-i", "(1-i√3)/2"; a rational as Rational writes it.
    let format (x: Quadratic) =
        if x.B.IsZero then string x.A
        else
            let p, q, denominator = parts x.A x.B
            text p q denominator (if q.Sign < 0 then "-" else "+") x.D

    /// The two conjugates a ± b√d in one text: "(1±√5)/2", "1±2i", "±i", "±√3/3".
    let formatPair (x: Quadratic) =
        if x.B.IsZero then string x.A
        else
            let p, q, denominator = parts x.A x.B
            text p q denominator "±" x.D

    /// The field ℚ(√d) for Elimination: exact, so Score only tells zero from non-zero.
    let field (d: BigInteger) : Field<Quadratic> =
        let zero = ofRational d Rational.Zero
        { Zero = zero
          One = ofRational d Rational.One
          Add = add
          Subtract = subtract
          Multiply = multiply
          Divide = divide
          Score = fun x -> if isZero x then 0.0 else 1.0
          Format = format
          Pretty = format }

    // ---- Exact signs and the order of eigenvalues (D11) ----

    let private signOf (r: Rational) = r.Numerator.Sign

    /// The sign of a + b√d for d > 0, exactly: when a and b differ in sign, compare a² with b²d (never equal: d
    /// is not a square).
    let sign (a: Rational) (b: Rational) (d: BigInteger) =
        let sa, sb = signOf a, signOf b
        if sb = 0 then sa
        elif sa = 0 || sa = sb then sb
        else
            let a2 = Rational.Multiply(a, a)
            let b2d = Rational.Multiply(Rational.Multiply(b, b), ofInteger d)
            if signOf (Rational.Subtract(a2, b2d)) > 0 then sa else sb

    /// A real eigenvalue as r + s√d (s = 0 and d = 1 for a rational one).
    type Real = { R: Rational; S: Rational; Root: BigInteger }

    /// The sign of x − y for two real values, exactly. With different d: X + Y with X = (r₁ − r₂) + s₁√d₁ and
    /// Y = −s₂√d₂; their signs decide, or else the sign of X² − Y² = (u² + s₁²d₁ − s₂²d₂) + 2us₁√d₁.
    let compareReal (x: Real) (y: Real) =
        let u = Rational.Subtract(x.R, y.R)
        if x.S.IsZero && y.S.IsZero then signOf u
        elif x.S.IsZero then -(sign (Rational.Subtract(y.R, x.R)) y.S y.Root)
        elif y.S.IsZero || x.Root = y.Root then
            let s = if y.S.IsZero then x.S else Rational.Subtract(x.S, y.S)
            if s.IsZero then signOf u else sign u s x.Root
        else
            let sx = sign u x.S x.Root
            let sy = -(signOf y.S)
            if sx = 0 then sy
            elif sx = sy then sx
            else
                let constant =
                    Rational.Subtract(
                        Rational.Add(Rational.Multiply(u, u), Rational.Multiply(Rational.Multiply(x.S, x.S), ofInteger x.Root)),
                        Rational.Multiply(Rational.Multiply(y.S, y.S), ofInteger y.Root))
                let linear = Rational.Multiply(Rational.Multiply(ofInteger 2I, u), x.S)
                if sign constant linear x.Root > 0 then sx else sy

    /// A double approximation of a rational, also for numerators and denominators beyond the range of a double.
    let toDouble (r: Rational) =
        if r.Numerator.IsZero then 0.0
        elif r.Numerator.GetBitLength() < 1000L && r.Denominator.GetBitLength() < 1000L then double r.Numerator / double r.Denominator
        else double r.Numerator.Sign * Math.Exp(BigInteger.Log(BigInteger.Abs r.Numerator) - BigInteger.Log r.Denominator)

    /// The complex approximation of a + b√d.
    let toComplex (x: Quadratic) =
        let root = sqrt (double (BigInteger.Abs x.D))
        if x.D.Sign > 0 then Complex(toDouble x.A + toDouble x.B * root, 0.0)
        else Complex(toDouble x.A, toDouble x.B * root)

    /// The "integer basis vectors" option for vectors over ℚ(√d): each column times the LCM of the denominators of
    /// all its a and b, so every entry is P + Q√d with integers P, Q, then divided by the GCD of all those P and Q
    /// (sign kept): the entries are in ℤ[√d] with no common rational factor. Only rational factors are removed; a
    /// unit of ℤ[√d] such as 1 + √2 is not (that would change the look of the vector, not simplify it).
    let integerColumns (x: Quadratic[,]) =
        let rows = x.GetLength 0
        let result = Array2D.copy x
        for j in 0 .. x.GetLength 1 - 1 do
            let mutable lcm = BigInteger.One
            for r in 0 .. rows - 1 do
                for d in [ x[r,j].A.Denominator; x[r,j].B.Denominator ] do
                    if not d.IsOne then lcm <- lcm / BigInteger.GreatestCommonDivisor(lcm, d) * d
            let scale (v: Rational) = v.Numerator * (lcm / v.Denominator)
            let gcd =
                seq { for r in 0 .. rows - 1 do yield scale x[r,j].A; yield scale x[r,j].B }
                |> Seq.fold (fun g v -> BigInteger.GreatestCommonDivisor(g, v)) BigInteger.Zero
            if not gcd.IsZero then
                for r in 0 .. rows - 1 do
                    result[r,j] <- { x[r,j] with A = Rational.Create(scale x[r,j].A / gcd, BigInteger.One)
                                                 B = Rational.Create(scale x[r,j].B / gcd, BigInteger.One) }
        result
