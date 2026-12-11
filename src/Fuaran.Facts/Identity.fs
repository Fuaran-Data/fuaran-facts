namespace Fuaran.Facts

/// Low-allocation UTF-8 and decimal-prefix helpers for identity frame hashing. Pure F#, Fable-clean.
module private FrameEncoding =

    let decimalDigitsLen (n: int) : int =
        if n < 10 then 1
        elif n < 100 then 2
        elif n < 1000 then 3
        elif n < 10000 then 4
        elif n < 100000 then 5
        elif n < 1000000 then 6
        elif n < 10000000 then 7
        elif n < 100000000 then 8
        elif n < 1000000000 then 9
        else 10

    let writeDecimalInt (buf: byte[]) (pos: int) (n: int) : int =
        let d = decimalDigitsLen n
        let mutable v = n
        let mutable i = pos + d - 1

        while i >= pos do
            buf[i] <- byte (int '0' + v % 10)
            v <- v / 10
            i <- i - 1

        pos + d

    let writeAscii (buf: byte[]) (pos: int) (s: string) : int =
        let n = s.Length
        let mutable i = 0

        while i < n do
            buf[pos + i] <- byte s[i]
            i <- i + 1

        pos + n

    let utf8Len (s: string) : int =
        let n = s.Length
        let mutable total = 0
        let mutable i = 0

        while i < n do
            let c = int s[i]

            if c < 0x80 then
                total <- total + 1
                i <- i + 1
            elif c < 0x800 then
                total <- total + 2
                i <- i + 1
            elif c >= 0xD800 && c <= 0xDBFF && i + 1 < n then
                let lo = int s[i + 1]

                if lo >= 0xDC00 && lo <= 0xDFFF then
                    total <- total + 4
                    i <- i + 2
                else
                    total <- total + 3
                    i <- i + 1
            else
                total <- total + 3
                i <- i + 1

        total

    let writeUtf8 (buf: byte[]) (pos: int) (s: string) : int =
        let n = s.Length
        let mutable p = pos
        let mutable i = 0

        while i < n do
            let c = int s[i]

            if c < 0x80 then
                buf[p] <- byte c
                p <- p + 1
                i <- i + 1
            elif c < 0x800 then
                buf[p] <- byte (0xC0 ||| (c >>> 6))
                buf[p + 1] <- byte (0x80 ||| (c &&& 0x3F))
                p <- p + 2
                i <- i + 1
            elif c >= 0xD800 && c <= 0xDBFF && i + 1 < n then
                let lo = int s[i + 1]

                if lo >= 0xDC00 && lo <= 0xDFFF then
                    let cp = 0x10000 + ((c - 0xD800) <<< 10) + (lo - 0xDC00)
                    buf[p] <- byte (0xF0 ||| (cp >>> 18))
                    buf[p + 1] <- byte (0x80 ||| ((cp >>> 12) &&& 0x3F))
                    buf[p + 2] <- byte (0x80 ||| ((cp >>> 6) &&& 0x3F))
                    buf[p + 3] <- byte (0x80 ||| (cp &&& 0x3F))
                    p <- p + 4
                    i <- i + 2
                else
                    // Lone high surrogate: U+FFFD, matching Fuaran.Core.Hash.utf8Bytes.
                    buf[p] <- 0xEFuy
                    buf[p + 1] <- 0xBFuy
                    buf[p + 2] <- 0xBDuy
                    p <- p + 3
                    i <- i + 1
            elif c >= 0xD800 && c <= 0xDFFF then
                buf[p] <- 0xEFuy
                buf[p + 1] <- 0xBFuy
                buf[p + 2] <- 0xBDuy
                p <- p + 3
                i <- i + 1
            else
                buf[p] <- byte (0xE0 ||| (c >>> 12))
                buf[p + 1] <- byte (0x80 ||| ((c >>> 6) &&& 0x3F))
                buf[p + 2] <- byte (0x80 ||| (c &&& 0x3F))
                p <- p + 3
                i <- i + 1

        p

    let writeFramedString (buf: byte[]) (pos: int) (s: string) : int =
        let p = writeDecimalInt buf pos s.Length
        buf[p] <- byte ':'
        writeUtf8 buf (p + 1) s

/// The identity frame (FACT_WIRE.md §4.1): each string written as `<length>:<string>`, the length
/// in UTF-16 code units, concatenated, encoded as UTF-8 and hashed with SHA-256 to 64 lower-case hex
/// digits. A length prefix cannot be imitated by a field's content, so two different lists never
/// share a frame. This is the Fact frame, distinct from `Fuaran.Core`'s content address (§4.8).
[<RequireQualifiedAccess>]
module Frame =

    /// The framed text of `fields`, in order: `text ["ab"; "c"]` is `2:ab1:c`.
    let text (fields: string list) : string =
        let mutable cap = 0

        for f in fields do
            cap <- cap + FrameEncoding.decimalDigitsLen f.Length + 1 + f.Length

        let builder = System.Text.StringBuilder(cap)

        for f in fields do
            // A .NET and a JavaScript string are both sequences of UTF-16 code units, so `Length`
            // is the count §4.1 asks for on every host this compiles to.
            builder.Append(f.Length).Append(':').Append(f) |> ignore

        builder.ToString()

    /// The digest of `fields`: lower-case hex SHA-256 over the UTF-8 bytes of the frame.
    let digest (fields: string list) : string =
        let mutable totalBytes = 0

        for f in fields do
            totalBytes <-
                totalBytes
                + FrameEncoding.decimalDigitsLen f.Length
                + 1
                + FrameEncoding.utf8Len f

        let buf = Array.zeroCreate<byte> totalBytes
        let mutable pos = 0

        for f in fields do
            pos <- FrameEncoding.writeFramedString buf pos f

        TextRules.sha256HexOfBytes buf

/// The content-hash form an input takes in a fact's evidence (§4.5): `<algorithm>:<hex>`, a
/// non-empty algorithm name of lower-case letters and digits, one colon, and an even number of
/// lower-case hex digits, at least 32. A reader tells the inputs that name data apart from other
/// entries in the list (a run token, a value hash) by this form alone.
[<RequireQualifiedAccess>]
module InputHash =

    /// The fewest hex digits an input hash carries: a 128-bit digest.
    [<Literal>]
    let MinimumDigits = 32

    /// Whether `value` is in the `<algorithm>:<hex>` form.
    let isContentHash (value: string) : bool =
        if isNull value then
            false
        else
            match value.IndexOf ':' with
            | colon when colon > 0 ->
                let algorithm = value.Substring(0, colon)
                let digest = value.Substring(colon + 1)

                TextRules.allChars (fun c -> (c >= 'a' && c <= 'z') || TextRules.isDigit c) algorithm
                && digest.Length >= MinimumDigits
                && digest.Length % 2 = 0
                && TextRules.allChars TextRules.isLowerHex digest
            | _ -> false

    /// The inputs an evidence names: its entries in the content-hash form, in the evidence's order.
    let named (evidence: Evidence) : string list =
        evidence.InputHashes |> List.filter isContentHash

/// Reading a series address (§5.3): a content address, a host key, or neither.
[<RequireQualifiedAccess; CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SeriesAddress =

    /// The address `text` is: `sha256:` and 64 lower-case hex digits is a `ContentAddress`; any other
    /// non-empty string that is not in the content-hash form and does not begin `sha256:` is a
    /// `HostKey`; and text in a content-hash form that is not a sha256 content address (`sha1:...`, a
    /// truncated digest) is `None`, so a malformed address is never read as a key.
    let tryParse (text: string) : SeriesAddress option =
        if TextRules.isContentAddress text then
            Some(ContentAddress text)
        elif
            isNull text
            || text.Length = 0
            || InputHash.isContentHash text
            || text.StartsWith "sha256:"
        then
            None
        else
            Some(HostKey text)

/// A fact's identity, its lineage key and its forecastness (§4, §6.1, §6.5).
[<RequireQualifiedAccess; CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Fact =

    /// The first field of every fact's frame: names the recipe, so a fact id never equals another
    /// kind of id over the same values.
    [<Literal>]
    let IdLabel = "fact"

    /// The subject rendering (§4.3): `hierarchy/` and the path joined by `>`.
    let subjectRendering (s: SubjectRef) : string =
        s.Hierarchy + "/" + String.concat ">" s.Path

    /// The period rendering (§4.3): each end's identity rendering, joined by `..`. The label is not
    /// in it.
    let periodRendering (p: TemporalExtent) : string =
        Instant.toIdentity p.From + ".." + Instant.toIdentity p.To

    /// The method identity (§4.3): `computed:op:version:paramHash`, `asserted:principal` or
    /// `imported:certificate`.
    let methodIdentity (m: MethodRef) : string =
        match m with
        | Computed(op, version, paramHash) -> "computed:" + op + ":" + version + ":" + paramHash
        | HumanAsserted principal -> "asserted:" + principal
        | Imported certificateRef -> "imported:" + certificateRef

    /// A value's value text (§4.4): what a person's assertion hashes.
    ///
    /// For `Distribution`, each bucket is formatted as `<key>=<decimal>` joined by `;` verbatim per
    /// FACT_WIRE.md §4.4 (`wireVersion` 1). `FactWire.read` and `FactWire.write` refuse `=` and `;`
    /// inside bucket keys (`token-invalid`, §3.5), making `valueText` injective over every wire-valid
    /// distribution; the unescaped form is intentionally retained so `LegacyFact.read` continues to
    /// verify pre-specification stored facts as indexed (`DECISIONS.md` D14). Callers constructing a
    /// `Distribution` directly without `FactWire` must ensure bucket keys contain neither `=` nor `;`.
    let valueText (v: FactValue) : string =
        match v with
        | Scalar d -> "scalar:" + d.Text
        | Interval(lo, hi) -> "interval:" + lo.Text + ":" + hi.Text
        | Series(address, _) -> "series:" + address.Text
        | Distribution buckets ->
            buckets
            |> Map.toList
            |> List.sortWith (fun (a, _) (b, _) -> Ordinal.compare a b)
            |> List.map (fun (k, d) -> k + "=" + d.Text)
            |> String.concat ";"
            |> fun body -> "dist:" + body
        | Categorical c -> "cat:" + c
        | Absent reason -> "absent:" + reason

    /// The value hash (§4.4): lower-case hex SHA-256 of the value text, no prefix.
    let valueHash (v: FactValue) : string =
        match v with
        | Scalar d ->
            let t = d.Text
            let buf = Array.zeroCreate<byte> (7 + t.Length)
            let p = FrameEncoding.writeAscii buf 0 "scalar:"
            FrameEncoding.writeAscii buf p t |> ignore
            TextRules.sha256HexOfBytes buf
        | Interval(lo, hi) ->
            let a = lo.Text
            let b = hi.Text
            let buf = Array.zeroCreate<byte> (9 + a.Length + 1 + b.Length)
            let mutable p = FrameEncoding.writeAscii buf 0 "interval:"
            p <- FrameEncoding.writeAscii buf p a
            buf[p] <- byte ':'
            FrameEncoding.writeAscii buf (p + 1) b |> ignore
            TextRules.sha256HexOfBytes buf
        | Series(address, _) ->
            let t = address.Text
            let buf = Array.zeroCreate<byte> (7 + FrameEncoding.utf8Len t)
            let p = FrameEncoding.writeAscii buf 0 "series:"
            FrameEncoding.writeUtf8 buf p t |> ignore
            TextRules.sha256HexOfBytes buf
        | Distribution buckets ->
            let items = Map.toArray buckets

            if items.Length > 1 then
                Array.sortInPlaceWith (fun (a, _) (b, _) -> Ordinal.compare a b) items

            let mutable total = 5 // "dist:"

            for i = 0 to items.Length - 1 do
                let k, d = items[i]

                if i > 0 then
                    total <- total + 1

                total <- total + FrameEncoding.utf8Len k + 1 + d.Text.Length

            let buf = Array.zeroCreate<byte> total
            let mutable p = FrameEncoding.writeAscii buf 0 "dist:"

            for i = 0 to items.Length - 1 do
                let k, d = items[i]

                if i > 0 then
                    buf[p] <- byte ';'
                    p <- p + 1

                p <- FrameEncoding.writeUtf8 buf p k
                buf[p] <- byte '='
                p <- FrameEncoding.writeAscii buf (p + 1) d.Text

            TextRules.sha256HexOfBytes buf
        | Categorical c ->
            let buf = Array.zeroCreate<byte> (4 + FrameEncoding.utf8Len c)
            let p = FrameEncoding.writeAscii buf 0 "cat:"
            FrameEncoding.writeUtf8 buf p c |> ignore
            TextRules.sha256HexOfBytes buf
        | Absent reason ->
            let buf = Array.zeroCreate<byte> (7 + FrameEncoding.utf8Len reason)
            let p = FrameEncoding.writeAscii buf 0 "absent:"
            FrameEncoding.writeUtf8 buf p reason |> ignore
            TextRules.sha256HexOfBytes buf

    /// The inputs that enter the id (§4.4): for a `HumanAsserted` fact, the value hash followed by
    /// the evidence's inputs; for every other method, the evidence's inputs as carried.
    let effectiveInputHashes (method: MethodRef) (evidence: Evidence) (value: FactValue) : string list =
        match method with
        | HumanAsserted _ -> valueHash value :: evidence.InputHashes
        | Computed _
        | Imported _ -> evidence.InputHashes

    /// The identity fields (§4.2), in frame order: the label, the subject, the metric, the period,
    /// the method, then the inputs sorted ordinally with duplicates kept.
    let identityFields
        (subject: SubjectRef)
        (metric: MetricRef)
        (period: TemporalExtent)
        (method: MethodRef)
        (inputHashes: string list)
        : string list =
        [
            IdLabel
            subjectRendering subject
            metric.Value
            periodRendering period
            methodIdentity method
            yield! Ordinal.sort inputHashes
        ]

    let private computeDirect
        (subject: SubjectRef)
        (metric: MetricRef)
        (period: TemporalExtent)
        (method: MethodRef)
        (extraInput: string voption)
        (inputHashes: string list)
        : string =
        // Field 1: subjectRendering = hierarchy + "/" + path joined by ">"
        let mutable subjChars = subject.Hierarchy.Length + 1
        let mutable subjUtf8 = FrameEncoding.utf8Len subject.Hierarchy + 1
        let mutable pathFirst = true

        for seg in subject.Path do
            if not pathFirst then
                subjChars <- subjChars + 1
                subjUtf8 <- subjUtf8 + 1

            pathFirst <- false
            subjChars <- subjChars + seg.Length
            subjUtf8 <- subjUtf8 + FrameEncoding.utf8Len seg

        // Field 2: metric.Value
        let metricChars = metric.Value.Length
        let metricUtf8 = FrameEncoding.utf8Len metric.Value

        // Field 3: periodRendering is always 58 ASCII bytes ("YYYY-MM-DDTHH:MM:SS.fffffffZ..YYYY-MM-DDTHH:MM:SS.fffffffZ")
        // Framed as "58:<58 bytes>" = 61 bytes.

        // Field 4: methodIdentity
        let struct (methodChars, methodUtf8) =
            match method with
            | Computed(op, version, paramHash) ->
                struct (11 + op.Length + version.Length + paramHash.Length,
                        11
                        + FrameEncoding.utf8Len op
                        + FrameEncoding.utf8Len version
                        + FrameEncoding.utf8Len paramHash)
            | HumanAsserted principal -> struct (9 + principal.Length, 9 + FrameEncoding.utf8Len principal)
            | Imported certificateRef -> struct (9 + certificateRef.Length, 9 + FrameEncoding.utf8Len certificateRef)

        // Fields 5..: inputs (sum of framed byte lengths is invariant under sorting)
        let mutable inputCount = 0
        let mutable inputsBytes = 0

        match extraInput with
        | ValueSome vh ->
            inputCount <- 1
            inputsBytes <- FrameEncoding.decimalDigitsLen vh.Length + 1 + FrameEncoding.utf8Len vh
        | ValueNone -> ()

        for h in inputHashes do
            inputCount <- inputCount + 1

            inputsBytes <-
                inputsBytes
                + FrameEncoding.decimalDigitsLen h.Length
                + 1
                + FrameEncoding.utf8Len h

        let totalBytes =
            6 // "4:fact"
            + (FrameEncoding.decimalDigitsLen subjChars + 1 + subjUtf8)
            + (FrameEncoding.decimalDigitsLen metricChars + 1 + metricUtf8)
            + 61 // "58:<from>..<to>"
            + (FrameEncoding.decimalDigitsLen methodChars + 1 + methodUtf8)
            + inputsBytes

        let buf = Array.zeroCreate<byte> totalBytes
        let mutable p = FrameEncoding.writeAscii buf 0 "4:fact"

        // Write field 1: subject
        p <- FrameEncoding.writeDecimalInt buf p subjChars
        buf[p] <- byte ':'
        p <- FrameEncoding.writeUtf8 buf (p + 1) subject.Hierarchy
        buf[p] <- byte '/'
        p <- p + 1
        let mutable firstSeg = true

        for seg in subject.Path do
            if not firstSeg then
                buf[p] <- byte '>'
                p <- p + 1

            firstSeg <- false
            p <- FrameEncoding.writeUtf8 buf p seg

        // Write field 2: metric
        p <- FrameEncoding.writeDecimalInt buf p metricChars
        buf[p] <- byte ':'
        p <- FrameEncoding.writeUtf8 buf (p + 1) metric.Value

        // Write field 3: period
        p <- FrameEncoding.writeAscii buf p "58:"
        p <- Instant.writeIdentityBytes period.From buf p
        buf[p] <- byte '.'
        buf[p + 1] <- byte '.'
        p <- Instant.writeIdentityBytes period.To buf (p + 2)

        // Write field 4: method
        p <- FrameEncoding.writeDecimalInt buf p methodChars
        buf[p] <- byte ':'
        p <- p + 1

        match method with
        | Computed(op, version, paramHash) ->
            p <- FrameEncoding.writeAscii buf p "computed:"
            p <- FrameEncoding.writeUtf8 buf p op
            buf[p] <- byte ':'
            p <- FrameEncoding.writeUtf8 buf (p + 1) version
            buf[p] <- byte ':'
            p <- FrameEncoding.writeUtf8 buf (p + 1) paramHash
        | HumanAsserted principal ->
            p <- FrameEncoding.writeAscii buf p "asserted:"
            p <- FrameEncoding.writeUtf8 buf p principal
        | Imported certificateRef ->
            p <- FrameEncoding.writeAscii buf p "imported:"
            p <- FrameEncoding.writeUtf8 buf p certificateRef

        // Write fields 5..: inputs sorted ordinally (0, 1, 2 inputs without allocating an array)
        match inputCount with
        | 0 -> ()
        | 1 ->
            let only =
                match extraInput with
                | ValueSome vh -> vh
                | ValueNone -> inputHashes.Head

            p <- FrameEncoding.writeFramedString buf p only
        | 2 ->
            let struct (a, b) =
                match extraInput with
                | ValueSome vh -> struct (vh, inputHashes.Head)
                | ValueNone -> struct (inputHashes.Head, inputHashes.Tail.Head)

            if Ordinal.compare a b <= 0 then
                p <- FrameEncoding.writeFramedString buf p a
                p <- FrameEncoding.writeFramedString buf p b
            else
                p <- FrameEncoding.writeFramedString buf p b
                p <- FrameEncoding.writeFramedString buf p a
        | _ ->
            let sorted = Array.zeroCreate<string> inputCount
            let mutable idx = 0

            match extraInput with
            | ValueSome vh ->
                sorted[0] <- vh
                idx <- 1
            | ValueNone -> ()

            for h in inputHashes do
                sorted[idx] <- h
                idx <- idx + 1

            Array.sortInPlaceWith Ordinal.compare sorted

            for i = 0 to inputCount - 1 do
                p <- FrameEncoding.writeFramedString buf p sorted[i]

        ignore p
        TextRules.sha256HexOfBytes buf

    /// The fact id of a (subject, metric, period, method, effective inputs) tuple — the digest of its
    /// frame. Asserting an identical tuple always yields the same id, so a store converges under
    /// replay and duplication.
    let compute
        (subject: SubjectRef)
        (metric: MetricRef)
        (period: TemporalExtent)
        (method: MethodRef)
        (inputHashes: string list)
        : string =
        computeDirect subject metric period method ValueNone inputHashes

    /// The id of a fully populated fact, recomputed from its own members — what a reader verifies
    /// an incoming fact's `FactId` against, rather than trusting it.
    let computeFor (f: Fact) : string =
        match f.Method with
        | HumanAsserted _ ->
            computeDirect f.Subject f.Metric f.Period f.Method (ValueSome(valueHash f.Value)) f.Evidence.InputHashes
        | Computed _
        | Imported _ -> computeDirect f.Subject f.Metric f.Period f.Method ValueNone f.Evidence.InputHashes

    /// The separator the lineage key joins its fields with. A reader refuses it inside a hierarchy, a
    /// path member and a metric id (§3.5), which is what makes the key unambiguous.
    [<Literal>]
    let LineageSeparator = "|"

    /// The lineage key (§6.1): the subject, metric, period and method renderings joined by `|`, the
    /// form a store indexes a lineage by. The inputs and the value are not in it: a new input or value
    /// supersedes within a lineage, while another method starts a competing one.
    let lineageKey (f: Fact) : string =
        String.concat LineageSeparator [
            subjectRendering f.Subject
            f.Metric.Value
            periodRendering f.Period
            methodIdentity f.Method
        ]

    /// The lineage digest (§6.1): lower-case hex SHA-256 over the lineage key's UTF-8 bytes, what a
    /// store holding one head per lineage indexes it by.
    let lineageDigest (f: Fact) : string = TextRules.sha256Hex (lineageKey f)

    /// Whether two facts are in one lineage.
    let sameLineage (a: Fact) (b: Fact) : bool = lineageKey a = lineageKey b

    /// Whether a fact is a forecast (§6.5): its valid time runs past the moment it was known.
    let isForecast (f: Fact) : bool = f.Period.To > f.AsOf
