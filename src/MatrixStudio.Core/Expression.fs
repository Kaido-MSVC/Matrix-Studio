namespace MatrixStudio.Core

open System
open System.Collections.Generic
open System.Globalization
open System.Numerics
open System.Threading

/// Why an expression cannot be read or evaluated. The GUI localizes messages by this code.
type ExpressionErrorCode =
    | Empty = 0
    | TooLong = 1
    | TooDeep = 2
    | UnexpectedCharacter = 3
    | FullWidthCharacter = 4
    | DecimalComma = 5
    | UnknownName = 6
    | FunctionNeedsParentheses = 7
    | MissingOperand = 8
    | MissingCloseParen = 9
    | UnexpectedCloseParen = 10
    | NumberNeedsOperator = 11
    | RepetendInvalid = 12
    | RepetendWithExponent = 13
    | RepetendNeedsOperator = 14
    | DivisionByZero = 15
    | ExponentNotInteger = 16
    | ResultTooLarge = 17
    | NotExact = 18
    | DomainError = 19
    | NotFinite = 20
    /// A plain number (no operators) outside the v0.2.0 limits; Message keeps the v0.2.0 wording.
    | NumberOutOfRange = 21
    // v0.9.0: one parameter in exact mode. The messages of these name the cell and the parameter, not the character;
    // Position still points at it.
    /// i, l and o, which read as the imaginary unit, 1 and 0.
    | ParameterName = 22
    | ParameterNeedsExact = 23
    /// Name is the second parameter, Other the first.
    | SecondParameter = 24
    /// Other is the limit.
    | DegreeTooHigh = 25
    | ParameterInDenominator = 26
    | ParameterInExponent = 27
    /// Name is the function.
    | ParameterInFunction = 28
    /// The operation takes numbers only.
    | ParameterUnsupported = 29
    /// The value for substitute holds a parameter itself.
    | ParameterInValue = 30

/// One error in an expression. Position and Length are UTF-16 offsets into the original, untrimmed text,
/// so a text box can select the span directly.
[<AllowNullLiteral>]
type ExpressionError internal (code: ExpressionErrorCode, position: int, length: int, name: string, suggestion: string, message: string, plainNumber: bool, other: string) =
    internal new(code, position, length, name, suggestion, message, plainNumber) =
        ExpressionError(code, position, length, name, suggestion, message, plainNumber, null)
    member _.Code = code
    /// SecondParameter: the parameter found first; DegreeTooHigh: the limit. Null otherwise (v0.9.0).
    member _.Other = other
    /// True when a plain number (v0.2.0 format) was rejected by the v0.2.0 parser; Message is then that parser's
    /// wording and carries no character position.
    member _.IsPlainNumberError = plainNumber
    member _.Position = position
    member _.Length = length
    /// The name or character involved (UnknownName, NotExact, DomainError, FunctionNeedsParentheses, UnexpectedCharacter…), else null.
    member _.Name = name
    /// For UnknownName: a likely intended spelling such as "sin(pi)", else null.
    member _.Suggestion = suggestion
    /// English description, including the character position.
    member _.Message = message

/// An expression error tied to where the text came from: Operand is "A", "B" or "Scalar" (null when unknown),
/// Row and Column are 1-based (0 when not a matrix cell). Engine calls raise it as the InnerException of an
/// ArgumentException, so callers that catch ArgumentException keep working.
type ExpressionException internal (error: ExpressionError, text: string, operand: string, row: int, column: int) =
    inherit Exception(
        (match operand with
         | null when row > 0 -> $"Row {row}, column {column}: "
         | null -> ""
         | _ when row > 0 -> $"{operand}[{row},{column}]: "
         | _ -> $"{operand}: ") + error.Message)
    member _.Error = error
    member _.Text = text
    member _.Operand = operand
    member _.Row = row
    member _.Column = column

/// The interpretation of one input: normalized form (e.g. "(1/2)·π"), value, or the error.
type ExpressionInfo internal (isPlainNumber: bool, normalized: string, value: string, error: ExpressionError, parameter: string) =
    internal new(isPlainNumber, normalized, value, error) = ExpressionInfo(isPlainNumber, normalized, value, error, null)
    /// The parameter of a valid exact expression ("k" or "λ"), else null (v0.9.0). Value is then a polynomial: "k^2-1".
    member _.Parameter = parameter
    /// True for a plain number in the v0.2.0 format, which needs no interpretation.
    member _.IsPlainNumber = isPlainNumber
    /// The expression rewritten with explicit · and parentheses; null on error.
    member _.Normalized = normalized
    /// Invariant round-trip double (floating point) or fraction (exact); null on error.
    member _.Value = value
    member _.Error = error
    member _.IsValid = isNull error

module internal Expression =
    exception ExpressionFailure of ExpressionError

    let maxLength = 1000
    let maxDepth = 64
    let maxExponent10 = 5000

    let private digitAt (text: string) i = i < text.Length && text[i] >= '0' && text[i] <= '9'

    /// Index after the digits starting at i.
    let private skipDigits (text: string) i =
        let mutable j = i
        while digitAt text j do j <- j + 1
        j

    /// Index after an optional sign.
    let private skipSign (text: string) i =
        if i < text.Length && (text[i] = '+' || text[i] = '-') then i + 1 else i

    /// Index after a decimal [0-9]+\.?[0-9]* | \.[0-9]+ starting at i, or -1.
    let private skipDecimal (text: string) i =
        let whole = skipDigits text i
        if whole > i then (if whole < text.Length && text[whole] = '.' then skipDigits text (whole + 1) else whole)
        elif i < text.Length && text[i] = '.' && digitAt text (i + 1) then skipDigits text (i + 1)
        else -1

    /// True for the plain numbers v0.2.0 accepted, which keep the v0.2.0 parsers so values stay bit-for-bit identical:
    /// floating point [+-]?decimal([eE][+-]?[0-9]+)?, exact [+-]?decimal or [+-]?[0-9]+/[+-]?[0-9]+.
    /// A hand-written scan: a regular expression made reading a million cells about 30 % slower.
    let isPlain exact (trimmed: string) =
        let start = skipSign trimmed 0
        let afterDecimal = skipDecimal trimmed start
        if afterDecimal < 0 then false
        elif afterDecimal = trimmed.Length then true
        elif exact then
            let afterInteger = skipDigits trimmed start
            afterInteger > start && afterInteger < trimmed.Length && trimmed[afterInteger] = '/'
            && (let denominator = skipSign trimmed (afterInteger + 1)
                let stop = skipDigits trimmed denominator
                stop > denominator && stop = trimmed.Length)
        else
            let marker = trimmed[afterDecimal]
            (marker = 'e' || marker = 'E')
            && (let digits = skipSign trimmed (afterDecimal + 1)
                let stop = skipDigits trimmed digits
                stop > digits && stop = trimmed.Length)

    let constants = dict [ "pi", Math.PI; "e", Math.E; "deg", Math.PI / 180.0 ]
    let functions: IDictionary<string, double -> double> =
        dict [ "sin", Math.Sin; "cos", Math.Cos; "tan", Math.Tan
               "asin", Math.Asin; "acos", Math.Acos; "atan", Math.Atan
               "sinh", Math.Sinh; "cosh", Math.Cosh; "tanh", Math.Tanh
               "sqrt", Math.Sqrt; "cbrt", Math.Cbrt; "exp", Math.Exp
               "ln", Math.Log; "log", Math.Log10; "abs", Math.Abs ]

    /// Whether a name (lower case) can be the parameter: one Latin letter, but not e (the constant), i, l or o; or λ.
    let isParameterName (name: string) =
        name = "λ" || (name.Length = 1 && name[0] >= 'a' && name[0] <= 'z' && not ("eilo".Contains(name[0])))

    let private describe code (name: string) (other: string) =
        match code with
        | ExpressionErrorCode.ParameterName ->
            let reads = match name.ToLowerInvariant() with "i" -> "the imaginary unit" | "l" -> "the digit 1" | _ -> "the digit 0"
            $"'{name}' cannot be a parameter because it is easily read as {reads}"
        | ExpressionErrorCode.ParameterNeedsExact -> $"The parameter '{name}' needs exact mode"
        | ExpressionErrorCode.SecondParameter -> $"Only one parameter is allowed: found '{other}' and '{name}'"
        | ExpressionErrorCode.DegreeTooHigh -> $"The degree in the parameter '{name}' exceeds {other}"
        | ExpressionErrorCode.ParameterInDenominator -> $"The parameter '{name}' cannot be in a denominator"
        | ExpressionErrorCode.ParameterInExponent -> $"The parameter '{name}' cannot be in an exponent"
        | ExpressionErrorCode.ParameterInFunction -> $"'{name}' cannot be used on the parameter"
        | ExpressionErrorCode.ParameterUnsupported -> $"This operation does not take the parameter '{name}'; use substitute to give it a value first"
        | ExpressionErrorCode.ParameterInValue -> $"The value to substitute must be a number, not the parameter '{name}'"
        | ExpressionErrorCode.Empty -> "The expression is empty"
        | ExpressionErrorCode.TooLong -> "The expression exceeds 1,000 characters"
        | ExpressionErrorCode.TooDeep -> "The expression is nested more than 64 levels deep"
        | ExpressionErrorCode.UnexpectedCharacter -> $"Unexpected character '{name}'"
        | ExpressionErrorCode.FullWidthCharacter -> $"Full-width character '{name}'; use the half-width form"
        | ExpressionErrorCode.DecimalComma -> "A comma is not allowed; use a period as the decimal point"
        | ExpressionErrorCode.UnknownName -> $"Unknown name '{name}'"
        | ExpressionErrorCode.FunctionNeedsParentheses -> $"The function '{name}' needs parentheses, as in {name}(x)"
        | ExpressionErrorCode.MissingOperand -> "A number or expression is missing"
        | ExpressionErrorCode.MissingCloseParen -> "This parenthesis is not closed"
        | ExpressionErrorCode.UnexpectedCloseParen -> "Unexpected closing parenthesis"
        | ExpressionErrorCode.NumberNeedsOperator -> "An operator is needed before this number"
        | ExpressionErrorCode.RepetendInvalid -> "A repeating part must be digits in parentheses right after the decimal point"
        | ExpressionErrorCode.RepetendWithExponent -> "A repeating decimal cannot have an exponent"
        | ExpressionErrorCode.RepetendNeedsOperator -> "Use * after a repeating decimal"
        | ExpressionErrorCode.DivisionByZero -> "Division by zero"
        | ExpressionErrorCode.ExponentNotInteger -> "In exact mode an exponent must be an integer"
        | ExpressionErrorCode.ResultTooLarge -> "The result exceeds 16,384 bits"
        | ExpressionErrorCode.NotExact -> $"'{name}' is unavailable in exact mode because its result may be irrational; use floating-point mode"
        | ExpressionErrorCode.DomainError -> $"'{name}' is undefined for this argument"
        | ExpressionErrorCode.NotFinite -> "The result is not a finite number"
        | _ -> "Invalid number"

    let error code position length (name: string) (suggestion: string) =
        let text = describe code name null
        let hint = if isNull suggestion then "" else $"; did you mean {suggestion}?"
        let message = if hint = "" then $"{text} at character {position + 1}." else $"{text} at character {position + 1}{hint}"
        ExpressionError(code, position, length, name, suggestion, message, false)

    let fail code position length name =
        raise (ExpressionFailure(error code position length name null))

    /// The v0.9.0 errors about the parameter: the message has no character position (see ExpressionErrorCode).
    let parameterError code position length (name: string) (other: string) =
        ExpressionError(code, position, length, name, null, describe code name other + ".", false, other)

    let private failParameter code position length name other =
        raise (ExpressionFailure(parameterError code position length name other))

    /// Error for a plain number rejected by the v0.2.0 parsers: their message is kept verbatim.
    let plainError (text: string) (message: string) =
        let code =
            if message = "A fraction cannot have a zero denominator." then ExpressionErrorCode.DivisionByZero
            elif message = "A numeric cell exceeds the character limit." then ExpressionErrorCode.TooLong
            else ExpressionErrorCode.NumberOutOfRange
        ExpressionError(code, 0, (if isNull text then 0 else text.Length), null, null, message, true)

    type Literal =
        { Text: string; Int: string; Frac: string; Rep: string; Exponent: string }
        member l.Repeating = l.Rep <> ""

    type Node =
        | Number of position: int * length: int * literal: Literal
        | Constant of position: int * length: int * name: string
        /// The parameter, its name in lower case (v0.9.0).
        | Parameter of position: int * length: int * name: string
        | Call of position: int * length: int * name: string * argument: Node
        | Negate of position: int * operand: Node
        | Plus of position: int * operand: Node
        /// op is '+', '-', '*', '/' or '^'; implicitMultiply marks '*' that was not written.
        | Binary of position: int * op: char * implicitMultiply: bool * left: Node * right: Node

    type private Token =
        | TNumber of int * int * Literal
        | TName of int * int * string
        | TOperator of int * char
        | TEnd of int

    let private isDigit c = c >= '0' && c <= '9'
    let private isLetter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

    /// Splits an unknown name into function + name when that reads as a call, e.g. "sinpi" → "sin(pi)", else into a
    /// product with a parameter, e.g. "kp" → "k*p", "kpi" → "k*pi" (v0.9.0).
    let private suggest (name: string) =
        let splits = seq { for i in 1 .. name.Length - 1 -> name.Substring(0, i), name.Substring i }
        let call =
            splits |> Seq.tryPick (fun (head, tail) ->
                if functions.ContainsKey head && (constants.ContainsKey tail || functions.ContainsKey tail) then Some $"{head}({tail})" else None)
        let product () =
            let factor part = isParameterName part || constants.ContainsKey part
            splits |> Seq.tryPick (fun (head, tail) ->
                if factor head && factor tail && (isParameterName head || isParameterName tail) then Some $"{head}*{tail}" else None)
        call |> Option.orElseWith product |> Option.toObj

    /// Bounds of the text without surrounding white space: (start, stop).
    let bounds (text: string) =
        let mutable start = 0
        let mutable stop = text.Length
        while start < stop && Char.IsWhiteSpace text[start] do start <- start + 1
        while stop > start && Char.IsWhiteSpace text[stop - 1] do stop <- stop - 1
        start, stop

    /// Recursive-descent parser over an on-demand lexer, so the leftmost error is reported first.
    let rec parse (text: string) : Node = parseWithin maxLength text

    /// As parse with another length limit: the cells of a result may be longer than an input.
    and parseWithin limit (text: string) : Node =
        let start, stop = bounds text
        if start = stop then fail ExpressionErrorCode.Empty start 0 null
        if stop - start > limit then fail ExpressionErrorCode.TooLong start (stop - start) null
        let mutable index = start
        let mutable peeked: Token option = None
        let mutable afterRepeating = false
        let mutable depth = 0

        let lexNumber () =
            let first = index
            let digits () =
                let s = index
                while index < stop && isDigit text[index] do index <- index + 1
                text.Substring(s, index - s)
            let whole = digits ()
            let mutable fraction = ""
            let mutable repetend = ""
            if index < stop && text[index] = '.' then
                index <- index + 1
                fraction <- digits ()
                if index < stop && text[index] = '(' then
                    let opening = index
                    index <- index + 1
                    repetend <- digits ()
                    if repetend = "" || index >= stop || text[index] <> ')' then
                        let closing = text.IndexOf(')', opening, stop - opening)
                        fail ExpressionErrorCode.RepetendInvalid opening (if closing < 0 then 1 else closing - opening + 1) null
                    index <- index + 1
            let mutable exponent = ""
            if index < stop && (text[index] = 'e' || text[index] = 'E') then
                let next = index + 1
                let signed = next + 1 < stop && (text[next] = '+' || text[next] = '-') && isDigit text[next + 1]
                if next < stop && (isDigit text[next] || signed) then
                    let marker = index
                    index <- next + (if signed then 1 else 0)
                    let value = digits ()
                    if repetend <> "" then fail ExpressionErrorCode.RepetendWithExponent marker (index - marker) null
                    exponent <- (if signed && text[next] = '-' then "-" else "") + value
            TNumber(first, index - first,
                    { Text = text.Substring(first, index - first); Int = whole; Frac = fraction; Rep = repetend; Exponent = exponent })

        let lex () =
            while index < stop && Char.IsWhiteSpace text[index] do index <- index + 1
            if index >= stop then TEnd stop
            else
                let c = text[index]
                if isDigit c || (c = '.' && index + 1 < stop && (isDigit text[index + 1] || text[index + 1] = '(')) then lexNumber ()
                elif isLetter c then
                    let first = index
                    while index < stop && isLetter text[index] do index <- index + 1
                    let written = text.Substring(first, index - first)
                    let name = written.ToLowerInvariant()
                    if name = "i" || name = "l" || name = "o" then failParameter ExpressionErrorCode.ParameterName first 1 written null
                    if not (constants.ContainsKey name || functions.ContainsKey name || isParameterName name) then
                        raise (ExpressionFailure(error ExpressionErrorCode.UnknownName first written.Length written (suggest name)))
                    TName(first, written.Length, name)
                else
                    let position = index
                    index <- index + 1
                    match c with
                    | 'π' -> TName(position, 1, "pi")
                    | 'λ' -> TName(position, 1, "λ")
                    | '+' | '-' | '*' | '/' | '^' | '(' | ')' -> TOperator(position, c)
                    | '×' | '·' -> TOperator(position, '*')
                    | '÷' -> TOperator(position, '/')
                    | '−' -> TOperator(position, '-')
                    | ',' -> fail ExpressionErrorCode.DecimalComma position 1 ","
                    | _ when c >= '！' && c <= '～' -> fail ExpressionErrorCode.FullWidthCharacter position 1 (string c)
                    | _ ->
                        let width = if Char.IsHighSurrogate c && index < stop && Char.IsLowSurrogate text[index] then 2 else 1
                        fail ExpressionErrorCode.UnexpectedCharacter position width (text.Substring(position, width))

        let peek () =
            match peeked with
            | Some token -> token
            | None ->
                let token = lex ()
                peeked <- Some token
                token
        let advance () =
            let token = peek ()
            peeked <- None
            afterRepeating <- (match token with TNumber(_, _, literal) -> literal.Repeating | _ -> false)
            token

        let rec expression () =
            let mutable left = term ()
            let mutable more = true
            while more do
                match peek () with
                | TOperator(p, ('+' | '-' as op)) ->
                    advance () |> ignore
                    left <- Binary(p, op, false, left, term ())
                | _ -> more <- false
            left
        and term () =
            let mutable left = unary ()
            let mutable more = true
            while more do
                match peek () with
                | TOperator(p, ('*' | '/' as op)) ->
                    advance () |> ignore
                    left <- Binary(p, op, false, left, unary ())
                | TName(p, _, _) | TOperator(p, '(') ->
                    if afterRepeating then fail ExpressionErrorCode.RepetendNeedsOperator p 1 null
                    left <- Binary(p, '*', true, left, unary ())
                | TNumber(p, length, _) -> fail ExpressionErrorCode.NumberNeedsOperator p length null
                | _ -> more <- false
            left
        and unary () =
            depth <- depth + 1
            if depth > maxDepth then
                // At the end of the text the span is empty, so it never reaches past the text.
                let p, length = match peek () with TNumber(p, _, _) | TName(p, _, _) | TOperator(p, _) -> p, 1 | TEnd p -> p, 0
                fail ExpressionErrorCode.TooDeep p length null
            let node =
                match peek () with
                | TOperator(p, '-') -> advance () |> ignore; Negate(p, unary ())
                | TOperator(p, '+') -> advance () |> ignore; Plus(p, unary ())
                | _ -> power ()
            depth <- depth - 1
            node
        and power () =
            let baseNode = primary ()
            match peek () with
            | TOperator(p, '^') ->
                advance () |> ignore
                Binary(p, '^', false, baseNode, unary ())
            | _ -> baseNode
        and primary () =
            match advance () with
            | TNumber(p, length, literal) -> Number(p, length, literal)
            | TName(p, length, name) when constants.ContainsKey name -> Constant(p, length, name)
            | TName(p, length, name) when isParameterName name -> Parameter(p, length, name)
            | TName(p, length, name) ->
                (match peek () with
                 | TOperator(opening, '(') ->
                     advance () |> ignore
                     Call(p, length, name, group opening)
                 | _ -> fail ExpressionErrorCode.FunctionNeedsParentheses p length name)
            | TOperator(p, '(') -> group p
            | TOperator(p, _) -> fail ExpressionErrorCode.MissingOperand p 1 null
            | TEnd p -> fail ExpressionErrorCode.MissingOperand p 0 null
        and group opening =
            let inner = expression ()
            match advance () with
            | TOperator(_, ')') -> inner
            | _ -> fail ExpressionErrorCode.MissingCloseParen opening 1 null

        let root = expression ()
        match advance () with
        | TEnd _ -> root
        | TOperator(p, _) -> fail ExpressionErrorCode.UnexpectedCloseParen p 1 null
        | TNumber(p, length, _) -> fail ExpressionErrorCode.NumberNeedsOperator p length null
        | TName(p, length, _) -> fail ExpressionErrorCode.MissingOperand p length null

    // ---- literal values -------------------------------------------------------------------------

    let private integer (digits: string) =
        if digits = "" then BigInteger.Zero else BigInteger.Parse(digits, NumberStyles.None, CultureInfo.InvariantCulture)

    /// Unreduced numerator and denominator of a literal: I.F(R)e±k = (I·10^a + F) / 10^a, or for a repeating part
    /// I + (FR − F) / (10^a · (10^b − 1)); the exponent scales by 10^k.
    let private fraction position length (literal: Literal) =
        let a = literal.Frac.Length
        let scaleA = BigInteger.Pow(10I, a)
        let n0, d0 =
            if literal.Repeating then
                let b = literal.Rep.Length
                let tail = integer (literal.Frac + literal.Rep) - integer literal.Frac
                let d = scaleA * (BigInteger.Pow(10I, b) - BigInteger.One)
                integer literal.Int * d + tail, d
            else integer (literal.Int + literal.Frac), scaleA
        let mutable numerator = n0
        let mutable denominator = d0
        if literal.Exponent <> "" then
            let k = BigInteger.Parse(literal.Exponent, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture)
            if BigInteger.Abs k > BigInteger(maxExponent10) then fail ExpressionErrorCode.ResultTooLarge position length null
            if k.Sign >= 0 then numerator <- numerator * BigInteger.Pow(10I, int k)
            else denominator <- denominator * BigInteger.Pow(10I, int -k)
        numerator, denominator

    /// Correctly rounded n / d (n ≥ 0, d > 0) as a double: round to nearest, ties to even.
    let toDouble (n: BigInteger) (d: BigInteger) =
        if n.IsZero then 0.0
        else
            let shift = 55 + int (d.GetBitLength()) - int (n.GetBitLength())
            let mutable remainder = BigInteger.Zero
            let quotient =
                if shift >= 0 then BigInteger.DivRem(n <<< shift, d, &remainder)
                else BigInteger.DivRem(n, d <<< -shift, &remainder)
            let drop = int (quotient.GetBitLength()) - 53
            let mantissa = quotient >>> drop
            let rest = quotient - (mantissa <<< drop)
            let half = BigInteger.One <<< (drop - 1)
            let roundUp = rest > half || (rest = half && (not remainder.IsZero || not mantissa.IsEven))
            let m = if roundUp then mantissa + BigInteger.One else mantissa
            Math.ScaleB(double m, drop - shift)

    let private finite position length (value: double) =
        if not (Double.IsFinite value) then fail ExpressionErrorCode.NotFinite position length null
        value

    let private literalFloat position length (literal: Literal) =
        if literal.Repeating then
            let n, d = fraction position length literal
            finite position length (toDouble n d)
        else
            // Normalized spelling so "1.", ".5" and "1.e3" all parse the same way as v0.2.0 plain numbers.
            let text = (if literal.Int = "" then "0" else literal.Int) + "." + (if literal.Frac = "" then "0" else literal.Frac)
                       + (if literal.Exponent = "" then "" else "e" + literal.Exponent)
            finite position length (Double.Parse(text, NumberStyles.Float, CultureInfo.InvariantCulture))

    let rec evaluateFloat node =
        match node with
        | Number(p, length, literal) -> literalFloat p length literal
        | Constant(_, _, name) -> constants[name]
        | Parameter(p, length, name) -> failParameter ExpressionErrorCode.ParameterNeedsExact p length name null
        | Call(p, length, name, argument) ->
            let result = functions[name] (evaluateFloat argument)
            if Double.IsNaN result || (Double.IsInfinity result && (name = "ln" || name = "log")) then
                fail ExpressionErrorCode.DomainError p length name
            finite p length result
        | Negate(_, operand) -> -(evaluateFloat operand)
        | Plus(_, operand) -> evaluateFloat operand
        | Binary(p, op, _, left, right) ->
            let x = evaluateFloat left
            let y = evaluateFloat right
            match op with
            | '+' -> finite p 1 (x + y)
            | '-' -> finite p 1 (x - y)
            | '*' -> finite p 1 (x * y)
            | '/' ->
                if y = 0.0 then fail ExpressionErrorCode.DivisionByZero p 1 null
                finite p 1 (x / y)
            | _ ->
                if x = 0.0 && y < 0.0 then fail ExpressionErrorCode.DivisionByZero p 1 null
                let result = Math.Pow(x, y)
                if Double.IsNaN result then fail ExpressionErrorCode.DomainError p 1 "^"
                finite p 1 result

    /// Runs a Rational operation, turning the 16,384-bit limit into a positioned error.
    let private bounded position length (operation: unit -> Rational) =
        try operation ()
        with :? ArgumentException -> fail ExpressionErrorCode.ResultTooLarge position length null

    let private power position (x: Rational) (y: Rational) =
        if not y.Denominator.IsOne then fail ExpressionErrorCode.ExponentNotInteger position 1 null
        let k = y.Numerator
        if x.IsZero then
            if k.Sign < 0 then fail ExpressionErrorCode.DivisionByZero position 1 null
            if k.IsZero then Rational.One else Rational.Zero
        elif x.Denominator.IsOne && BigInteger.Abs(x.Numerator).IsOne then
            if x.Numerator.Sign > 0 || k.IsEven then Rational.One else x
        else
            // Estimate before computing: the result has at least (bits − 1) · |k| bits in its numerator or denominator.
            let bits = max (BigInteger.Abs(x.Numerator).GetBitLength()) (x.Denominator.GetBitLength())
            let magnitude = BigInteger.Abs k
            if magnitude > 16384I || BigInteger(bits - 1L) * magnitude > 16384I then
                fail ExpressionErrorCode.ResultTooLarge position 1 null
            let e = int magnitude
            let n, d = BigInteger.Pow(x.Numerator, e), BigInteger.Pow(x.Denominator, e)
            bounded position 1 (fun () -> if k.Sign >= 0 then Rational.Create(n, d) else Rational.Create(d, n))

    let private exactOperation p op (x: Rational) (y: Rational) =
        match op with
        | '+' -> bounded p 1 (fun () -> Rational.Add(x, y))
        | '-' -> bounded p 1 (fun () -> Rational.Subtract(x, y))
        | '*' -> bounded p 1 (fun () -> Rational.Multiply(x, y))
        | '/' ->
            if y.IsZero then fail ExpressionErrorCode.DivisionByZero p 1 null
            bounded p 1 (fun () -> Rational.Divide(x, y))
        | _ -> power p x y

    let rec evaluateExact node =
        match node with
        | Number(p, length, literal) ->
            let n, d = fraction p length literal
            bounded p length (fun () -> Rational.Create(n, d))
        | Constant(p, length, name) -> fail ExpressionErrorCode.NotExact p length name
        | Parameter(p, length, name) -> failParameter ExpressionErrorCode.ParameterUnsupported p length name null
        | Call(p, length, name, argument) ->
            if name <> "abs" then fail ExpressionErrorCode.NotExact p length name
            let value = evaluateExact argument
            if value.Numerator.Sign < 0 then Rational.Create(-value.Numerator, value.Denominator) else value
        | Negate(_, operand) ->
            let value = evaluateExact operand
            Rational.Create(-value.Numerator, value.Denominator)
        | Plus(_, operand) -> evaluateExact operand
        | Binary(p, op, _, left, right) ->
            let x = evaluateExact left
            let y = evaluateExact right
            exactOperation p op x y

    // ---- with a parameter (v0.9.0) -------------------------------------------------------------------

    /// The parameters of a tree as (position, length, name), from left to right.
    let rec parametersOf node =
        match node with
        | Number _ | Constant _ -> Seq.empty
        | Parameter(p, length, name) -> Seq.singleton (p, length, name)
        | Call(_, _, _, operand) | Negate(_, operand) | Plus(_, operand) -> parametersOf operand
        | Binary(_, _, _, left, right) -> seq { yield! parametersOf left; yield! parametersOf right }

    /// The name of the tree's parameter, or null; a second name is an error.
    let parameterOf node =
        let mutable found = null
        for p, length, name in parametersOf node do
            if isNull found then found <- name
            elif name <> found then failParameter ExpressionErrorCode.SecondParameter p length name found
        found

    /// The value in ℚ(k) of a tree whose parameter is name. A power or product past the degree limit is refused before
    /// it is expanded. Inputs are polynomials (D2): only with fractions (reading a result back) may the parameter be
    /// in a denominator.
    let evaluateParametric (name: string) maxDegree fractions node =
        let checkDegree p (d: BigInteger) =
            if d > BigInteger(maxDegree: int) then failParameter ExpressionErrorCode.DegreeTooHigh p 1 name (string maxDegree)
        let checkDenominator p = if not fractions then failParameter ExpressionErrorCode.ParameterInDenominator p 1 name null
        let within p (f: RationalFunction) =
            checkDegree p (BigInteger(Parametric.degreeOf f))
            f
        let limited p (operation: unit -> RationalFunction) =
            within p (try operation () with :? ArgumentException -> fail ExpressionErrorCode.ResultTooLarge p 1 null)
        let rec evaluate node =
            match node with
            | Number _ | Constant _ -> Parametric.constant (evaluateExact node)
            | Parameter _ -> Parametric.variable
            | Call(p, length, called, argument) ->
                if called <> "abs" then fail ExpressionErrorCode.NotExact p length called
                match Parametric.tryConstant (evaluate argument) with
                | Some value -> Parametric.constant (Rational.Create(BigInteger.Abs value.Numerator, value.Denominator))
                | None -> failParameter ExpressionErrorCode.ParameterInFunction p length called null
            | Negate(_, operand) -> Parametric.negate (evaluate operand)
            | Plus(_, operand) -> evaluate operand
            | Binary(p, op, _, left, right) ->
                let x = evaluate left
                let y = evaluate right
                match Parametric.tryConstant x, Parametric.tryConstant y with
                | Some a, Some b -> Parametric.constant (exactOperation p op a b)
                | _, constant ->
                    match op with
                    | '+' -> limited p (fun () -> Parametric.add x y)
                    | '-' -> limited p (fun () -> Parametric.subtract x y)
                    | '*' ->
                        if not (Parametric.isZero x || Parametric.isZero y) && Parametric.isPolynomial x && Parametric.isPolynomial y then
                            checkDegree p (BigInteger(Parametric.degreeOf x + Parametric.degreeOf y))
                        limited p (fun () -> Parametric.multiply x y)
                    | '/' ->
                        match constant with
                        | Some b when b.IsZero -> fail ExpressionErrorCode.DivisionByZero p 1 null
                        | Some _ -> ()
                        | None -> checkDenominator p
                        limited p (fun () -> Parametric.divide x y)
                    | _ ->
                        match constant with
                        | None -> failParameter ExpressionErrorCode.ParameterInExponent p 1 name null
                        | Some n ->
                            if not n.Denominator.IsOne then fail ExpressionErrorCode.ExponentNotInteger p 1 null
                            if n.Numerator.Sign < 0 then checkDenominator p
                            checkDegree p (BigInteger.Abs n.Numerator * BigInteger(Parametric.degreeOf x))
                            let basis = if n.Numerator.Sign < 0 then Parametric.divide Parametric.unit x else x
                            limited p (fun () -> Parametric.power basis (int (BigInteger.Abs n.Numerator)))
        evaluate node

    // ---- normalized form ---------------------------------------------------------------------------

    let private level node =
        match node with
        | Binary(_, ('+' | '-'), _, _, _) -> 1
        | Binary(_, ('*' | '/'), _, _, _) -> 2
        | Negate _ | Plus _ -> 3
        | Binary _ -> 4
        | _ -> 5

    /// Rewrites the tree with every multiplication shown as · and parentheses wherever the reading could surprise:
    /// "1/2pi" → "(1/2)·π", "-2^2" → "-(2^2)", "2^3^2" → "2^(3^2)".
    let rec normalize node =
        let wrap condition child = if condition then "(" + normalize child + ")" else normalize child
        let signed child = match child with Negate _ | Plus _ -> true | _ -> false
        match node with
        | Number(_, _, literal) -> literal.Text
        | Constant(_, _, name) -> if name = "pi" then "π" else name
        | Parameter(_, _, name) -> name
        | Call(_, _, name, argument) -> name + "(" + normalize argument + ")"
        | Negate(_, operand) -> "-" + wrap (level operand < 5) operand
        | Plus(_, operand) -> "+" + wrap (level operand < 5) operand
        | Binary(_, op, _, left, right) ->
            match op with
            | '+' | '-' -> normalize left + string op + wrap (level right <= 1 || signed right) right
            | '*' | '/' ->
                let leftIsDivision = match left with Binary(_, '/', _, _, _) -> true | _ -> false
                wrap (level left < 2 || leftIsDivision) left + (if op = '*' then "·" else "/") + wrap (level right <= 2 || signed right) right
            | _ -> wrap (level left < 5) left + "^" + wrap (level right < 5) right

    // ---- entry points -----------------------------------------------------------------------------

    /// Floating-point value of one input. Plain numbers use the v0.2.0 parser (same value, same errors).
    let parseFloat (text: string) =
        let trimmed = Limits.token text
        if isPlain false trimmed then Limits.parseFloat text
        else evaluateFloat (parse text)

    /// Exact value of one input. Plain integers, fractions and decimals use the v0.2.0 parser.
    let parseExact (text: string) =
        let trimmed = Limits.token text
        if isPlain true trimmed then Rational.Parse text
        else evaluateExact (parse text)

    /// Whether the text can hold a parameter: a cheap test before parsing.
    let private hasLetter (text: string) = not (isNull text) && text |> Seq.exists (fun c -> isLetter c || c = 'λ')

    /// The tree of a text that holds a parameter, or None: for numbers and for text that does not parse.
    let tryParametric (text: string) =
        if not (hasLetter text) || text.Length > 10_000 then None
        else
            let trimmed = text.Trim()
            if isPlain false trimmed then None
            else
                try
                    let tree = parse text
                    if Seq.isEmpty (parametersOf tree) then None else Some tree
                with ExpressionFailure _ -> None

    /// The value in ℚ[k] of one input, a number or a polynomial in the parameter.
    let parseParametric (text: string) =
        let trimmed = Limits.token text
        if isPlain true trimmed then Parametric.constant (Rational.Parse text)
        else
            let tree = parse text
            match parameterOf tree with
            | null -> Parametric.constant (evaluateExact tree)
            | name -> evaluateParametric name Parametric.maxInputDegree false tree

    /// The standard text of one exact input: a fraction, or a polynomial in the parameter.
    let exactText (text: string) =
        match tryParametric text with
        | None -> string (parseExact text)
        | Some tree ->
            let name = parameterOf tree
            evaluateParametric name Parametric.maxInputDegree false tree |> Parametric.text CancellationToken.None name

    let private tryValue (text: string) =
        try
            let tree = parseWithin 20_000 text
            match parameterOf tree with
            | null -> None
            | name -> Some (name, evaluateParametric name Parametric.maxResultDegree true tree)
        with ExpressionFailure _ -> None

    /// A cell Matrix Studio wrote, read back: its parameter and value. None for anything else.
    let tryResult (text: string) =
        // Only the standard text: "λλ" reads as λ^2, but Matrix Studio never writes it.
        tryValue text |> Option.filter (fun (name, value) -> Parametric.text CancellationToken.None name value = text)

    /// As tryResult for a polynomial written as a product (Parametric.factoredText).
    let tryProduct (text: string) =
        tryValue text |> Option.filter (fun (name, value) ->
            Parametric.isPolynomial value && Parametric.factoredText CancellationToken.None name value.Numerator = text)

    /// Raises an error found at a cell (or the scalar) as the engine does.
    let raiseAt (operand: string) row column (text: string) (error: ExpressionError) =
        let detail = ExpressionException(error, text, operand, row, column)
        raise (ArgumentException((if isNull operand then error.Message else detail.Message), detail))

    /// Evaluates one input; any failure becomes an ArgumentException whose InnerException is an
    /// ExpressionException naming the operand and cell. With a null operand (the transform page, which marks
    /// the bad cell itself) the outer message has no location prefix, so v0.2.0 messages stay localizable.
    let locate (operand: string) row column (parse: string -> 'T) (text: string) =
        try parse text
        with
        | ExpressionFailure error -> raiseAt operand row column text error
        | :? ArgumentException as plain -> raiseAt operand row column text (plainError text plain.Message)

    /// Reads a rectangular matrix of inputs, checking for cancellation once per row.
    let read limits exact (operand: string) (parse: string -> 'T) (token: CancellationToken) (data: string array array) =
        let columns = Limits.rectangular limits exact data
        let result = Array2D.zeroCreate data.Length columns
        for r in 0 .. data.Length - 1 do
            token.ThrowIfCancellationRequested()
            for c in 0 .. columns - 1 do
                result[r, c] <- locate operand (r + 1) (c + 1) parse (data[r][c])
        result

    let readFloat limits operand token data = read limits false operand parseFloat token data
    /// The limits of exact mode are fixed (Limits.dimensions), so no SizeLimits are asked for.
    let readExact operand token data = read SizeLimits.Default true operand parseExact token data
    let scalarFloat text = locate "Scalar" 0 0 parseFloat text
    let scalarExact text = locate "Scalar" 0 0 parseExact text

    /// Syntax check of one cell (mode independent); on failure an ArgumentException whose InnerException is an
    /// ExpressionException for the given 1-based row and column without an operand name.
    let checkCell row column (text: string) =
        let check (value: string) =
            let trimmed = Limits.token value
            if not (isPlain false trimmed || isPlain true trimmed) then parse value |> ignore
        locate null row column check text

    /// The error of a text for a place that takes numbers only (floating point): its first parameter, or null.
    let needsExact (text: string) =
        match tryParametric text with
        | None -> null
        | Some tree ->
            let p, length, name = Seq.head (parametersOf tree)
            parameterError ExpressionErrorCode.ParameterNeedsExact p length name null

/// Reads arithmetic expressions such as "1/2pi", "sqrt(2)/2" or "0.(3)" the way the engine does.
[<AbstractClass; Sealed>]
type MatrixExpression private () =
    /// Interprets one input in the given mode. Never throws for bad input: see ExpressionInfo.Error.
    static member Interpret(text: string, mode: ArithmeticMode) =
        let exact =
            match mode with
            | ArithmeticMode.Exact -> true
            | ArithmeticMode.Float -> false
            | _ -> raise (ArgumentOutOfRangeException(nameof mode))
        try
            let trimmed = Limits.token text
            if Expression.isPlain exact trimmed then
                let value = if exact then string (Rational.Parse text) else Limits.roundTripInput (Limits.parseFloat text)
                ExpressionInfo(true, trimmed, value, null)
            else
                let tree = Expression.parse text
                if not exact then
                    ExpressionInfo(false, Expression.normalize tree, Limits.roundTripInput (Expression.evaluateFloat tree), null)
                else
                    match Expression.parameterOf tree with
                    | null -> ExpressionInfo(false, Expression.normalize tree, string (Expression.evaluateExact tree), null)
                    | name ->
                        let value = Expression.evaluateParametric name Parametric.maxInputDegree false tree
                        ExpressionInfo(false, Expression.normalize tree, Parametric.text CancellationToken.None name value, null, name)
        with
        | Expression.ExpressionFailure error -> ExpressionInfo(false, null, null, error)
        | :? ArgumentException as plain -> ExpressionInfo(false, null, null, Expression.plainError text plain.Message)

    /// True when the text is a plain number in the v0.2.0 format of either mode (integer, decimal, scientific
    /// notation or n/d), ignoring surrounding white space. Workspaces holding only plain numbers stay version 1.
    static member IsPlainNumber(text: string) =
        not (isNull text) && text.Length <= 10_000
        && (let trimmed = text.Trim() in Expression.isPlain false trimmed || Expression.isPlain true trimmed)

    /// Values of a rectangular grid of inputs as doubles; blank or unreadable cells become NaN.
    /// Exact mode evaluates exactly and rounds the fraction to the nearest double.
    static member EvaluateCells(cells: string array array, mode: ArithmeticMode) : double[,] =
        if isNull cells || cells.Length = 0 || isNull cells[0] || cells[0].Length = 0 then
            raise (ArgumentException("A non-empty matrix is required."))
        let columns = cells[0].Length
        if cells |> Array.exists (fun row -> isNull row || row.Length <> columns) then
            raise (ArgumentException("Matrix rows must have the same length."))
        let exact = mode = ArithmeticMode.Exact
        let value (text: string) =
            if String.IsNullOrWhiteSpace text then Double.NaN
            else
                try
                    if exact then
                        let r = Expression.parseExact text
                        let magnitude = Expression.toDouble (BigInteger.Abs r.Numerator) r.Denominator
                        if r.Numerator.Sign < 0 then -magnitude else magnitude
                    else Expression.parseFloat text
                with
                | Expression.ExpressionFailure _ | :? ArgumentException -> Double.NaN
        Array2D.init cells.Length columns (fun r c -> value (cells[r][c]))

    /// Checks only the syntax (names, parentheses, limits), independent of the arithmetic mode; null when valid.
    static member CheckSyntax(text: string) : ExpressionError =
        try
            let trimmed = Limits.token text
            if Expression.isPlain false trimmed || Expression.isPlain true trimmed then null
            else
                Expression.parse text |> ignore
                null
        with
        | Expression.ExpressionFailure error -> error
        | :? ArgumentException as plain -> Expression.plainError text plain.Message

    /// As CheckSyntax(text), and in floating point also that there is no parameter, which needs exact mode (v0.9.0).
    static member CheckSyntax(text: string, mode: ArithmeticMode) : ExpressionError =
        match MatrixExpression.CheckSyntax text with
        | null when mode = ArithmeticMode.Float -> Expression.needsExact text
        | error -> error
