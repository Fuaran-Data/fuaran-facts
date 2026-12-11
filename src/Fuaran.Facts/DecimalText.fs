namespace Fuaran.Facts

/// A quantity as **decimal text** (FACT_WIRE.md §3.3): `-?(0|[1-9][0-9]*)(\.[0-9]+)?`, at most 28
/// digits after the point, a coefficient of at most 2^96 - 1, and no negative zero.
///
/// **The text is the value, and its scale is significant.** `412000.0` and `412000.00` are two
/// values: they are unequal here, and a person's assertion of each mints a different fact id. Nothing
/// in this library normalises decimal text. Numeric comparison, where a law needs one, is
/// `DecimalText.compare`, under which `1.5` and `1.50` are equal.
///
/// Held as text rather than as a platform decimal so the value is exactly the same on every host
/// this library compiles to; `DecimalText.ofDecimal` and `DecimalText.toDecimal` convert on .NET.
[<StructuralEquality; NoComparison>]
type DecimalText =
    private
    | DecimalText of string

    /// The decimal text, exactly as carried.
    member d.Text =
        let (DecimalText t) = d
        t

    override d.ToString() = d.Text

[<RequireQualifiedAccess>]
module DecimalText =

    [<Literal>]
    let private MaxCoefficientDigits = "79228162514264337593543950335"

    /// 10^n for n >= 0, by repeated multiplication: the same answer on every host.
    let internal pow10 (n: int) : bigint =
        let mutable r = 1I

        for _ in 1..n do
            r <- r * 10I

        r

    /// The coefficient (the digits with the point removed, signed) and the scale (digits after the
    /// point) of text already known to be in the decimal grammar.
    let private split (text: string) : bigint * int =
        let negative = text.StartsWith "-"
        let body = if negative then text.Substring 1 else text
        let point = body.IndexOf '.'

        let whole, fraction =
            if point < 0 then
                body, ""
            else
                body.Substring(0, point), body.Substring(point + 1)

        let mutable c = 0I

        for ch in whole + fraction do
            c <- c * 10I + bigint (int ch - int '0')

        (if negative then -c else c), fraction.Length

    /// Validates `text` against §3.3 without allocating:
    /// 0 = valid, 1 = bad grammar, 2 = scale > 28, 3 = |coefficient| > 2^96 - 1, 4 = negative zero.
    let private validate (text: string) : int =
        let n = text.Length
        let negative = n > 0 && text[0] = '-'
        let mutable i = if negative then 1 else 0
        let wholeStart = i

        while i < n && TextRules.isDigit text[i] do
            i <- i + 1

        let wholeLen = i - wholeStart

        if wholeLen = 0 || (wholeLen > 1 && text[wholeStart] = '0') then
            1
        else
            let mutable scale = 0
            let mutable fracStart = n
            let mutable grammarOk = true

            if i < n then
                if text[i] <> '.' then
                    grammarOk <- false
                else
                    fracStart <- i + 1
                    let mutable j = fracStart

                    while j < n && TextRules.isDigit text[j] do
                        j <- j + 1

                    if j <> n || j = fracStart then
                        grammarOk <- false
                    else
                        scale <- j - fracStart

            if not grammarOk then
                1
            elif scale > 28 then
                2
            else
                let mutable sigCount = 0
                let mutable cmp = 0
                let mutable k = wholeStart

                while k < i do
                    let c = text[k]

                    if sigCount > 0 || c <> '0' then
                        if sigCount < 29 && cmp = 0 then
                            let mc = MaxCoefficientDigits[sigCount]

                            if c < mc then
                                cmp <- -1
                            elif c > mc then
                                cmp <- 1

                        sigCount <- sigCount + 1

                    k <- k + 1

                if scale > 0 then
                    k <- fracStart

                    while k < n do
                        let c = text[k]

                        if sigCount > 0 || c <> '0' then
                            if sigCount < 29 && cmp = 0 then
                                let mc = MaxCoefficientDigits[sigCount]

                                if c < mc then
                                    cmp <- -1
                                elif c > mc then
                                    cmp <- 1

                            sigCount <- sigCount + 1

                        k <- k + 1

                if sigCount > 29 || (sigCount = 29 && cmp > 0) then 3
                elif negative && sigCount = 0 then 4
                else 0

    /// Fast internal parse without `Result` wrapper allocation.
    let internal tryParseFast (text: string) : DecimalText voption =
        if not (isNull text) && validate text = 0 then
            ValueSome(DecimalText text)
        else
            ValueNone

    /// Reads `text` as decimal text, or refuses it (`decimal-invalid`) naming why. `at` names where
    /// the text came from.
    let tryParseAt (at: string) (text: string) : Result<DecimalText, Refusal> =
        if isNull text then
            Error(Refusal.make RefusalClass.ShapeInvalid at "a decimal is a string")
        else
            match validate text with
            | 0 -> Ok(DecimalText text)
            | 1 -> Error(Refusal.make RefusalClass.DecimalInvalid at (sprintf "'%s' is not decimal text" text))
            | 2 ->
                Error(
                    Refusal.make
                        RefusalClass.DecimalInvalid
                        at
                        (sprintf "'%s' has more than 28 digits after the point" text)
                )
            | 3 ->
                Error(
                    Refusal.make RefusalClass.DecimalInvalid at (sprintf "'%s' is beyond the 96-bit coefficient" text)
                )
            | _ -> Error(Refusal.make RefusalClass.DecimalInvalid at (sprintf "'%s' is a negative zero" text))

    /// Reads `text` as decimal text, or refuses it.
    let tryParse (text: string) : Result<DecimalText, Refusal> = tryParseAt "decimal" text

    /// Reads decimal text, throwing `System.ArgumentException` when it is not. For literals.
    let parse (text: string) : DecimalText =
        match tryParse text with
        | Ok d -> d
        | Error r -> invalidArg "text" (Refusal.describe r)

    /// The signed coefficient and the scale: `-12.50` is `(-1250, 2)`.
    let coefficientAndScale (d: DecimalText) : bigint * int = split d.Text

    /// Numeric comparison: negative, zero or positive. `1.5` and `1.50` compare equal.
    let compare (a: DecimalText) (b: DecimalText) : int =
        let ta = a.Text
        let tb = b.Text
        let negA = ta[0] = '-'
        let negB = tb[0] = '-'

        if negA <> negB then
            if negA then -1 else 1
        else
            let startA = if negA then 1 else 0
            let startB = if negB then 1 else 0
            let lenA = ta.Length
            let lenB = tb.Length

            let mutable dotA = startA

            while dotA < lenA && ta[dotA] <> '.' do
                dotA <- dotA + 1

            let mutable dotB = startB

            while dotB < lenB && tb[dotB] <> '.' do
                dotB <- dotB + 1

            let wholeLenA = dotA - startA
            let wholeLenB = dotB - startB

            let mutable mag =
                if wholeLenA < wholeLenB then -1
                elif wholeLenA > wholeLenB then 1
                else 0

            if mag = 0 then
                let mutable k = 0

                while mag = 0 && k < wholeLenA do
                    let ca = ta[startA + k]
                    let cb = tb[startB + k]

                    if ca < cb then
                        mag <- -1
                    elif ca > cb then
                        mag <- 1

                    k <- k + 1

            if mag = 0 then
                let fracStartA = dotA + 1
                let fracStartB = dotB + 1
                let fracLenA = if dotA < lenA then lenA - fracStartA else 0
                let fracLenB = if dotB < lenB then lenB - fracStartB else 0
                let maxFrac = if fracLenA > fracLenB then fracLenA else fracLenB
                let mutable k = 0

                while mag = 0 && k < maxFrac do
                    let ca = if k < fracLenA then ta[fracStartA + k] else '0'
                    let cb = if k < fracLenB then tb[fracStartB + k] else '0'

                    if ca < cb then
                        mag <- -1
                    elif ca > cb then
                        mag <- 1

                    k <- k + 1

            if negA then -mag else mag

    /// Whether the value is below zero.
    let isNegative (d: DecimalText) : bool = d.Text.StartsWith "-"

#if !FABLE_COMPILER
    /// The decimal text of a .NET decimal, scale kept: `412000.00m` is `412000.00`. Every .NET
    /// decimal is in range.
    let ofDecimal (d: decimal) : DecimalText =
        let text = d.ToString(System.Globalization.CultureInfo.InvariantCulture)
        // A .NET decimal can hold a negative zero (`-0.00m`), which the wire refuses; it is zero.
        let text =
            if text.StartsWith "-" && d = 0m then
                text.Substring 1
            else
                text

        DecimalText text

    /// The .NET decimal of decimal text, scale kept. Every decimal text is exact in one.
    let toDecimal (d: DecimalText) : decimal =
        System.Decimal.Parse(d.Text, System.Globalization.CultureInfo.InvariantCulture)
#endif
