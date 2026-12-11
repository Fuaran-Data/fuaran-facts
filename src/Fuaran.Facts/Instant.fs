namespace Fuaran.Facts

/// A UTC instant on the proleptic Gregorian calendar, at a resolution of 100 nanoseconds — a
/// **tick** (FACT_WIRE.md §3.4). Held as ticks since 0001-01-01T00:00:00Z, which is the count a
/// .NET `DateTime` holds, so the two convert without loss. Instants compare as points in time.
[<StructuralEquality; StructuralComparison>]
type Instant =
    private
    | Instant of int64

    /// Ticks (100 ns) since 0001-01-01T00:00:00Z.
    member i.Ticks =
        let (Instant t) = i
        t

[<RequireQualifiedAccess>]
module Instant =

    [<Literal>]
    let TicksPerSecond = 10000000L

    let private ticksPerDay = 86400L * TicksPerSecond

    let private isLeap (y: int) =
        (y % 4 = 0 && y % 100 <> 0) || y % 400 = 0

    let private monthDays = [| 31; 28; 31; 30; 31; 30; 31; 31; 30; 31; 30; 31 |]

    let private daysIn (y: int) (m: int) =
        monthDays[m - 1] + (if m = 2 && isLeap y then 1 else 0)

    /// Days from 0001-01-01 to y-m-d.
    let private dayNumber (y: int) (m: int) (d: int) : int64 =
        let py = int64 (y - 1)
        let mutable days = py * 365L + py / 4L - py / 100L + py / 400L

        for i in 1 .. m - 1 do
            days <- days + int64 (daysIn y i)

        days + int64 (d - 1)

    /// The latest instant the wire can write: 9999-12-31T23:59:59.9999999Z.
    let maxTicks = dayNumber 10000 1 1 * ticksPerDay - 1L

    /// The instant `ticks` after 0001-01-01T00:00:00Z, or `None` outside 0001–9999.
    let tryOfTicks (ticks: int64) : Instant option =
        if ticks < 0L || ticks > maxTicks then
            None
        else
            Some(Instant ticks)

    /// The instant `ticks` after 0001-01-01T00:00:00Z; throws outside 0001–9999.
    let ofTicks (ticks: int64) : Instant =
        match tryOfTicks ticks with
        | Some i -> i
        | None -> invalidArg "ticks" (sprintf "%d ticks is outside 0001-9999" ticks)

    let private parseDigits (s: string) (start: int) (count: int) : int =
        let mutable v = 0
        let mutable i = 0
        let mutable ok = true

        while ok && i < count do
            let c = s[start + i]

            if TextRules.isDigit c then
                v <- v * 10 + (int c - int '0')
                i <- i + 1
            else
                ok <- false

        if ok then v else -1

    let private parseSliceCore (text: string) (start: int) (len: int) : struct (int * int64) =
        let fixedOk =
            len >= 20
            && text[start + 4] = '-'
            && text[start + 7] = '-'
            && text[start + 10] = 'T'
            && text[start + 13] = ':'
            && text[start + 16] = ':'
            && text[start + len - 1] = 'Z'

        if not fixedOk then
            struct (1, 0L)
        else
            let y = parseDigits text start 4
            let mo = parseDigits text (start + 5) 2
            let d = parseDigits text (start + 8) 2
            let h = parseDigits text (start + 11) 2
            let mi = parseDigits text (start + 14) 2
            let s = parseDigits text (start + 17) 2

            if y < 0 || mo < 0 || d < 0 || h < 0 || mi < 0 || s < 0 then
                struct (1, 0L)
            else
                let mutable fracLen = 0
                let mutable fracOk = true

                if len = 20 then
                    fracLen <- 0
                elif text[start + 19] = '.' && len > 21 then
                    fracLen <- len - 21
                    let fracStart = start + 20
                    let mutable k = 0

                    while fracOk && k < fracLen do
                        if not (TextRules.isDigit text[fracStart + k]) then
                            fracOk <- false
                        else
                            k <- k + 1
                else
                    fracOk <- false

                if not fracOk then
                    struct (1, 0L)
                elif y < 1 then
                    struct (2, 0L)
                elif mo < 1 || mo > 12 then
                    struct (3, 0L)
                elif d < 1 || d > daysIn y mo then
                    struct (4, 0L)
                elif h > 23 || mi > 59 || s > 59 then
                    struct (5, 0L)
                elif fracLen > 7 then
                    struct (6, 0L)
                elif fracLen > 0 && text[start + len - 2] = '0' then
                    struct (7, 0L)
                else
                    let mutable sub = 0L

                    if fracLen > 0 then
                        let fracStart = start + 20
                        let mutable k = 0

                        while k < fracLen do
                            sub <- sub * 10L + int64 (int text[fracStart + k] - int '0')
                            k <- k + 1

                        while k < 7 do
                            sub <- sub * 10L
                            k <- k + 1

                    let ticks =
                        (dayNumber y mo d * 86400L + int64 (h * 3600 + mi * 60 + s)) * TicksPerSecond
                        + sub

                    struct (0, ticks)

    /// Fast internal slice parse with no intermediate substring or `Result` allocation.
    let internal tryParseSlice (text: string) (start: int) (len: int) : Instant voption =
        let struct (code, ticks) = parseSliceCore text start len
        if code = 0 then ValueSome(Instant ticks) else ValueNone

    /// Reads an instant's wire text — `YYYY-MM-DDTHH:MM:SS[.F]Z`, the fraction omitted when whole
    /// and otherwise one to seven digits with no trailing zero — or refuses it (`instant-invalid`).
    let tryParseAt (at: string) (text: string) : Result<Instant, Refusal> =
        if isNull text then
            Error(Refusal.make RefusalClass.ShapeInvalid at "an instant is a string")
        else
            let struct (code, ticks) = parseSliceCore text 0 text.Length

            match code with
            | 0 -> Ok(Instant ticks)
            | 2 -> Error(Refusal.make RefusalClass.InstantInvalid at (sprintf "'%s' is before year 0001" text))
            | 3 -> Error(Refusal.make RefusalClass.InstantInvalid at (sprintf "'%s' names no month" text))
            | 4 -> Error(Refusal.make RefusalClass.InstantInvalid at (sprintf "'%s' names no day of its month" text))
            | 5 ->
                Error(Refusal.make RefusalClass.InstantInvalid at (sprintf "'%s' has a time of day out of range" text))
            | 6 -> Error(Refusal.make RefusalClass.InstantInvalid at (sprintf "'%s' is finer than 100 ns" text))
            | 7 ->
                Error(
                    Refusal.make
                        RefusalClass.InstantInvalid
                        at
                        (sprintf "'%s' carries a trailing zero in its fraction" text)
                )
            | _ -> Error(Refusal.make RefusalClass.InstantInvalid at (sprintf "'%s' is not a UTC instant" text))

    /// Reads an instant's wire text, or refuses it.
    let tryParse (text: string) : Result<Instant, Refusal> = tryParseAt "instant" text

    /// Reads an instant's wire text, throwing `System.ArgumentException` when it is not one.
    let parse (text: string) : Instant =
        match tryParse text with
        | Ok i -> i
        | Error r -> invalidArg "text" (Refusal.describe r)

    /// (year, month, day, hour, minute, second, sub-second ticks).
    let private civil (Instant ticks) =
        let mutable days = ticks / ticksPerDay
        let rem = ticks % ticksPerDay
        let mutable y = 1
        // Whole 400-year cycles first, then year by year: bounded, exact and host-independent.
        let cycle = 146097L
        y <- y + int (days / cycle) * 400
        days <- days % cycle

        while days >= (if isLeap y then 366L else 365L) do
            days <- days - (if isLeap y then 366L else 365L)
            y <- y + 1

        let mutable m = 1

        while days >= int64 (daysIn y m) do
            days <- days - int64 (daysIn y m)
            m <- m + 1

        let secs = rem / TicksPerSecond

        struct (y,
                m,
                int days + 1,
                int (secs / 3600L),
                int (secs / 60L % 60L),
                int (secs % 60L),
                int (rem % TicksPerSecond))

    let private writeTwoChars (buf: char[]) (pos: int) (v: int) =
        buf[pos] <- char (int '0' + v / 10)
        buf[pos + 1] <- char (int '0' + v % 10)

    let private writeStemChars (buf: char[]) (y: int) (m: int) (d: int) (h: int) (mi: int) (s: int) =
        buf[0] <- char (int '0' + y / 1000)
        buf[1] <- char (int '0' + (y / 100) % 10)
        buf[2] <- char (int '0' + (y / 10) % 10)
        buf[3] <- char (int '0' + y % 10)
        buf[4] <- '-'
        writeTwoChars buf 5 m
        buf[7] <- '-'
        writeTwoChars buf 8 d
        buf[10] <- 'T'
        writeTwoChars buf 11 h
        buf[13] <- ':'
        writeTwoChars buf 14 mi
        buf[16] <- ':'
        writeTwoChars buf 17 s

    /// Writes the 28-byte ASCII identity rendering (`YYYY-MM-DDTHH:MM:SS.fffffffZ`) into `buf` at `offset`.
    let internal writeIdentityBytes (i: Instant) (buf: byte[]) (offset: int) : int =
        let struct (y, m, d, h, mi, s, sub) = civil i
        buf[offset + 0] <- byte (int '0' + y / 1000)
        buf[offset + 1] <- byte (int '0' + (y / 100) % 10)
        buf[offset + 2] <- byte (int '0' + (y / 10) % 10)
        buf[offset + 3] <- byte (int '0' + y % 10)
        buf[offset + 4] <- byte '-'
        buf[offset + 5] <- byte (int '0' + m / 10)
        buf[offset + 6] <- byte (int '0' + m % 10)
        buf[offset + 7] <- byte '-'
        buf[offset + 8] <- byte (int '0' + d / 10)
        buf[offset + 9] <- byte (int '0' + d % 10)
        buf[offset + 10] <- byte 'T'
        buf[offset + 11] <- byte (int '0' + h / 10)
        buf[offset + 12] <- byte (int '0' + h % 10)
        buf[offset + 13] <- byte ':'
        buf[offset + 14] <- byte (int '0' + mi / 10)
        buf[offset + 15] <- byte (int '0' + mi % 10)
        buf[offset + 16] <- byte ':'
        buf[offset + 17] <- byte (int '0' + s / 10)
        buf[offset + 18] <- byte (int '0' + s % 10)
        buf[offset + 19] <- byte '.'
        buf[offset + 20] <- byte (int '0' + (sub / 1000000) % 10)
        buf[offset + 21] <- byte (int '0' + (sub / 100000) % 10)
        buf[offset + 22] <- byte (int '0' + (sub / 10000) % 10)
        buf[offset + 23] <- byte (int '0' + (sub / 1000) % 10)
        buf[offset + 24] <- byte (int '0' + (sub / 100) % 10)
        buf[offset + 25] <- byte (int '0' + (sub / 10) % 10)
        buf[offset + 26] <- byte (int '0' + sub % 10)
        buf[offset + 27] <- byte 'Z'
        offset + 28

    /// The wire text (§3.4): the fraction omitted when whole, else with no trailing zero.
    let toWire (i: Instant) : string =
        let struct (y, m, d, h, mi, s, sub) = civil i

        if sub = 0 then
            let buf = Array.zeroCreate<char> 20
            writeStemChars buf y m d h mi s
            buf[19] <- 'Z'
            System.String(buf)
        else
            let buf = Array.zeroCreate<char> 28
            writeStemChars buf y m d h mi s
            buf[19] <- '.'
            buf[20] <- char (int '0' + (sub / 1000000) % 10)
            buf[21] <- char (int '0' + (sub / 100000) % 10)
            buf[22] <- char (int '0' + (sub / 10000) % 10)
            buf[23] <- char (int '0' + (sub / 1000) % 10)
            buf[24] <- char (int '0' + (sub / 100) % 10)
            buf[25] <- char (int '0' + (sub / 10) % 10)
            buf[26] <- char (int '0' + sub % 10)
            let mutable endIdx = 26

            while endIdx > 20 && buf[endIdx] = '0' do
                endIdx <- endIdx - 1

            buf[endIdx + 1] <- 'Z'
            System.String(buf, 0, endIdx + 2)

    /// The identity rendering (§4.3): always seven fractional digits, zero-padded.
    let toIdentity (i: Instant) : string =
        let struct (y, m, d, h, mi, s, sub) = civil i
        let buf = Array.zeroCreate<char> 28
        writeStemChars buf y m d h mi s
        buf[19] <- '.'
        buf[20] <- char (int '0' + (sub / 1000000) % 10)
        buf[21] <- char (int '0' + (sub / 100000) % 10)
        buf[22] <- char (int '0' + (sub / 10000) % 10)
        buf[23] <- char (int '0' + (sub / 1000) % 10)
        buf[24] <- char (int '0' + (sub / 100) % 10)
        buf[25] <- char (int '0' + (sub / 10) % 10)
        buf[26] <- char (int '0' + sub % 10)
        buf[27] <- 'Z'
        System.String(buf)

    /// `i` moved by `seconds` whole seconds, or `None` past either end of the calendar.
    let tryAddSeconds (seconds: int64) (i: Instant) : Instant option =
        tryOfTicks (i.Ticks + seconds * TicksPerSecond)

#if !FABLE_COMPILER
    /// The instant a .NET `DateTime` names. A `Utc` value is taken as it is, an `Unspecified` value
    /// is read AS UTC, and a `Local` value is converted — so the instant is a function of the value
    /// alone, never of the zone of the machine reading it.
    let ofDateTime (d: System.DateTime) : Instant =
        let utc =
            match d.Kind with
            | System.DateTimeKind.Utc -> d
            | System.DateTimeKind.Unspecified -> System.DateTime.SpecifyKind(d, System.DateTimeKind.Utc)
            | _ -> d.ToUniversalTime()

        Instant utc.Ticks

    /// The instant as a `Utc` .NET `DateTime`.
    let toDateTime (i: Instant) : System.DateTime =
        System.DateTime(i.Ticks, System.DateTimeKind.Utc)
#endif
