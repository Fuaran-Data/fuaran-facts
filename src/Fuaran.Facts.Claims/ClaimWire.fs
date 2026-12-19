namespace Fuaran.Facts.Claims

open Fuaran.Facts

// Module abbreviations avoid opening `Fuaran.Core` in Fable-packed source.
module CoreHash = Fuaran.Core.Hash
module CoreJDoc = Fuaran.Core.JDoc
module CoreJsonLimits = Fuaran.Core.JsonLimits
module CoreDecodeError = Fuaran.Core.DecodeError

/// Top-level document kinds introduced in FACT_WIRE.md Revision 1.7 (§12).
[<NoComparison>]
type ClaimDocument =
    | ClaimTreeDocument of ClaimTree
    | ClaimCertificateDocument of ClaimCertificate

/// A Revision 1.7 claim document as read, together with any unknown extension members ignored under §3.2.
[<NoComparison>]
type ReadClaimDocument = {
    Document: ClaimDocument
    UnknownMembers: string list
}

/// Union of structural wire refusals (§3.6) and semantic claim verification refusals (§12.4).
[<RequireQualifiedAccess; NoComparison>]
type ClaimWireError =
    | Wire of Refusal
    | Claim of ClaimVerificationError

[<RequireQualifiedAccess>]
module ClaimWireError =

    /// Closed refusal code as written in `wire-fixtures/manifest.json` (`rejectClasses` or `claimRefusalCodes`).
    let code (err: ClaimWireError) : string =
        match err with
        | ClaimWireError.Wire r -> RefusalClass.code r.Class
        | ClaimWireError.Claim c -> ClaimRefusal.code c.Code

    /// Human-readable diagnostic line.
    let describe (err: ClaimWireError) : string =
        match err with
        | ClaimWireError.Wire r -> Refusal.describe r
        | ClaimWireError.Claim c -> ClaimVerificationError.describe c

module internal ClaimJson =

    let private limits = CoreJsonLimits.depthOnly 64

    /// Strict UTF-8 decoder (no BOM, no overlong sequences, no surrogates, nothing above U+10FFFF).
    let decodeUtf8 (bytes: byte[]) : Result<string, Refusal> =
        if bytes.Length >= 3 && bytes[0] = 0xEFuy && bytes[1] = 0xBBuy && bytes[2] = 0xBFuy then
            Error(Refusal.make RefusalClass.NotCanonical "$" "a byte-order mark")
        else
            let n = bytes.Length
            let sb = System.Text.StringBuilder(n)
            let mutable i = 0
            let mutable ok = true
            let cont (k: int) = k < n && (int bytes[k] &&& 0xC0) = 0x80

            while ok && i < n do
                let b0 = int bytes[i]

                if b0 < 0x80 then
                    sb.Append(char b0) |> ignore
                    i <- i + 1
                elif b0 >= 0xC2 && b0 <= 0xDF && cont (i + 1) then
                    sb.Append(char (((b0 &&& 0x1F) <<< 6) ||| (int bytes[i + 1] &&& 0x3F)))
                    |> ignore

                    i <- i + 2
                elif b0 >= 0xE0 && b0 <= 0xEF && cont (i + 1) && cont (i + 2) then
                    let cp =
                        ((b0 &&& 0x0F) <<< 12)
                        ||| ((int bytes[i + 1] &&& 0x3F) <<< 6)
                        ||| (int bytes[i + 2] &&& 0x3F)

                    if cp < 0x800 || (cp >= 0xD800 && cp <= 0xDFFF) then
                        ok <- false
                    else
                        sb.Append(char cp) |> ignore
                        i <- i + 3
                elif b0 >= 0xF0 && b0 <= 0xF4 && cont (i + 1) && cont (i + 2) && cont (i + 3) then
                    let cp =
                        ((b0 &&& 0x07) <<< 18)
                        ||| ((int bytes[i + 1] &&& 0x3F) <<< 12)
                        ||| ((int bytes[i + 2] &&& 0x3F) <<< 6)
                        ||| (int bytes[i + 3] &&& 0x3F)

                    if cp < 0x10000 || cp > 0x10FFFF then
                        ok <- false
                    else
                        let v = cp - 0x10000

                        sb.Append(char (0xD800 + (v >>> 10))).Append(char (0xDC00 + (v &&& 0x3FF)))
                        |> ignore

                        i <- i + 4
                else
                    ok <- false

            if ok then
                Ok(sb.ToString())
            else
                Error(Refusal.make RefusalClass.NotCanonical "$" "the bytes are not UTF-8")

    let isWellFormed (s: string) : bool =
        let mutable ok = true
        let mutable i = 0

        while ok && i < s.Length do
            let c = int s[i]

            if c >= 0xD800 && c <= 0xDBFF then
                if i + 1 < s.Length && int s[i + 1] >= 0xDC00 && int s[i + 1] <= 0xDFFF then
                    i <- i + 2
                else
                    ok <- false
            elif c >= 0xDC00 && c <= 0xDFFF then
                ok <- false
            else
                i <- i + 1

        ok

    /// Checks whether a valid JSON text satisfies FACT_WIRE.md §3.1 token-level canonical formatting:
    /// zero insignificant whitespace, canonical string escapes (`\"`, `\\`, `\b`, `\t`, `\n`, `\f`, `\r`,
    /// `\u00xx` lower-case hex for other `< 0x20`, and no unnecessary escapes), and canonical integer tokens.
    let isCanonicalTokenStream (text: string) : bool =
        let n = text.Length
        let mutable i = 0
        let mutable ok = n > 0

        let isLowerHex (c: char) =
            (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

        while ok && i < n do
            let c = text[i]

            if c = ' ' || c = '\t' || c = '\n' || c = '\r' then
                ok <- false
            elif c = '"' then
                i <- i + 1
                let mutable inStr = true

                while ok && inStr && i < n do
                    let sc = text[i]

                    if sc = '"' then
                        inStr <- false
                        i <- i + 1
                    elif sc = '\\' then
                        if i + 1 >= n then
                            ok <- false
                        else
                            let esc = text[i + 1]

                            match esc with
                            | '"'
                            | '\\'
                            | 'b'
                            | 't'
                            | 'n'
                            | 'f'
                            | 'r' -> i <- i + 2
                            | 'u' ->
                                if
                                    i + 5 < n
                                    && text[i + 2] = '0'
                                    && text[i + 3] = '0'
                                    && isLowerHex text[i + 4]
                                    && isLowerHex text[i + 5]
                                then
                                    let code =
                                        let hi =
                                            if text[i + 4] <= '9' then
                                                int text[i + 4] - int '0'
                                            else
                                                int text[i + 4] - int 'a' + 10

                                        let lo =
                                            if text[i + 5] <= '9' then
                                                int text[i + 5] - int '0'
                                            else
                                                int text[i + 5] - int 'a' + 10

                                        (hi <<< 4) ||| lo

                                    if
                                        code >= 0x20
                                        || code = 0x08
                                        || code = 0x09
                                        || code = 0x0A
                                        || code = 0x0C
                                        || code = 0x0D
                                    then
                                        ok <- false
                                    else
                                        i <- i + 6
                                else
                                    ok <- false
                            | _ -> ok <- false
                    elif int sc < 0x20 then
                        ok <- false
                    else
                        i <- i + 1
            else
                i <- i + 1

        ok

    let parse (text: string) : Result<Fuaran.Core.JDoc * bool, Refusal> =
        if isNull text then
            Error(Refusal.make RefusalClass.ShapeInvalid "$" "null input")
        else
            match CoreJDoc.read limits text with
            | Error err ->
                let detail = CoreDecodeError.describe err

                let msg =
                    if detail.Contains "Depth" || detail.Contains "depth" then
                        "maximum nesting depth (64) exceeded: " + detail
                    elif detail.Contains "duplicate" || detail.Contains "Duplicate" then
                        "duplicate member: " + detail
                    else
                        detail

                Error(Refusal.make RefusalClass.ShapeInvalid "$" msg)
            | Ok doc -> Ok(doc, isCanonicalTokenStream text)

    let private writeString (sb: System.Text.StringBuilder) (s: string) =
        sb.Append('"') |> ignore

        for c in s do
            match c with
            | '"' -> sb.Append("\\\"") |> ignore
            | '\\' -> sb.Append("\\\\") |> ignore
            | '\b' -> sb.Append("\\b") |> ignore
            | '\t' -> sb.Append("\\t") |> ignore
            | '\n' -> sb.Append("\\n") |> ignore
            | '\012' -> sb.Append("\\f") |> ignore
            | '\r' -> sb.Append("\\r") |> ignore
            | c when int c < 0x20 ->
                let hex = "0123456789abcdef"
                sb.Append("\\u00").Append(hex[int c >>> 4]).Append(hex[int c &&& 0xF]) |> ignore
            | c -> sb.Append(c) |> ignore

        sb.Append('"') |> ignore

    /// Writes `doc` under FACT_WIRE.md §3.1 canonical JSON encoding rules.
    let rec writeTo (sb: System.Text.StringBuilder) (doc: Fuaran.Core.JDoc) =
        match doc with
        | Fuaran.Core.DNull -> sb.Append("null") |> ignore
        | Fuaran.Core.DBool true -> sb.Append("true") |> ignore
        | Fuaran.Core.DBool false -> sb.Append("false") |> ignore
        | Fuaran.Core.DNum t -> sb.Append(t) |> ignore
        | Fuaran.Core.DStr s -> writeString sb s
        | Fuaran.Core.DArr items ->
            sb.Append('[') |> ignore
            let mutable first = true

            for item in items do
                if not first then
                    sb.Append(',') |> ignore

                first <- false
                writeTo sb item

            sb.Append(']') |> ignore
        | Fuaran.Core.DObj fields ->
            sb.Append('{') |> ignore
            let mutable first = true

            for (k, v) in fields do
                if not first then
                    sb.Append(',') |> ignore

                first <- false
                writeString sb k
                sb.Append(':') |> ignore
                writeTo sb v

            sb.Append('}') |> ignore

    let write (doc: Fuaran.Core.JDoc) : string =
        let sb = System.Text.StringBuilder(256)
        writeTo sb doc
        sb.ToString()

    /// UTF-16 code-unit length-prefixed framing (`FACT_WIRE.md` §4.1: `<utf16-len>:<field>`).
    let frameText (fields: string list) : string =
        let sb = System.Text.StringBuilder(256)

        for f in fields do
            sb.Append(f.Length).Append(':').Append(f) |> ignore

        sb.ToString()

    let sha256Hex (text: string) : string = CoreHash.sha256Hex text
    let utf8Bytes (text: string) : byte[] = CoreHash.utf8Bytes text

module internal ClaimTrees =

    let private subjectTree (s: SubjectRef) : Fuaran.Core.JDoc =
        Fuaran.Core.DObj [
            "hierarchy", Fuaran.Core.DStr s.Hierarchy
            "path", Fuaran.Core.DArr(s.Path |> List.map Fuaran.Core.DStr)
        ]

    let private periodTree (p: TemporalExtent) : Fuaran.Core.JDoc =
        Fuaran.Core.DObj [
            "from", Fuaran.Core.DStr(Instant.toWire p.From)
            "to", Fuaran.Core.DStr(Instant.toWire p.To)
            "label",
            (match p.Label with
             | None -> Fuaran.Core.DNull
             | Some l -> Fuaran.Core.DStr l)
        ]

    let private temporalWindowTree (w: TemporalWindow) : Fuaran.Core.JDoc =
        Fuaran.Core.DObj [
            "period", periodTree w.Period
            "completeness", Fuaran.Core.DStr(WindowCompleteness.toWire w.Completeness)
        ]

    let private rollUpAxisTree (a: RollUpAxisLaw option) : Fuaran.Core.JDoc =
        match a with
        | None -> Fuaran.Core.DNull
        | Some law -> Fuaran.Core.DStr(RollUpAxisLaw.toWire law)

    let private rollUpLawTree (r: ClaimRollUpLaw) : Fuaran.Core.JDoc =
        Fuaran.Core.DObj [
            "acrossSubjects", rollUpAxisTree r.AcrossSubjects
            "overTime", rollUpAxisTree r.OverTime
        ]

    let private bindingTree (b: ClaimBinding) : Fuaran.Core.JDoc =
        Fuaran.Core.DObj [
            "subject", subjectTree b.Subject
            "metric", Fuaran.Core.DStr b.Metric.Value
            "temporalWindow", temporalWindowTree b.TemporalWindow
            "unit", Fuaran.Core.DStr(MetricUnit.text b.Unit)
            "rollUpLaw", rollUpLawTree b.RollUpLaw
            "epistemicRung", Fuaran.Core.DStr(EpistemicRung.toWire b.EpistemicRung)
        ]

    let rec private nodeTree (n: ClaimNode) : Fuaran.Core.JDoc =
        let formDoc =
            match n.Form with
            | ClaimForm.Point(sourceFactId, statedValue, renderedSign) ->
                Fuaran.Core.DObj [
                    "kind", Fuaran.Core.DStr "point"
                    "sourceFactId", Fuaran.Core.DStr sourceFactId
                    "statedValue", Fuaran.Core.DStr statedValue.Text
                    "renderedSign", Fuaran.Core.DStr(RenderedSign.toWire renderedSign)
                ]
            | ClaimForm.Comparison(focalFactId,
                                   baselineFactId,
                                   baselineSubject,
                                   baselineWindow,
                                   comparisonScale,
                                   direction,
                                   statedDelta,
                                   renderedSign) ->
                Fuaran.Core.DObj [
                    "kind", Fuaran.Core.DStr "comparison"
                    "focalFactId", Fuaran.Core.DStr focalFactId
                    "baselineFactId", Fuaran.Core.DStr baselineFactId
                    "baselineSubject", subjectTree baselineSubject
                    "baselineWindow", temporalWindowTree baselineWindow
                    "comparisonScale", Fuaran.Core.DStr(ComparisonScale.toWire comparisonScale)
                    "direction", Fuaran.Core.DStr(ComparisonDirection.toWire direction)
                    "statedDelta", Fuaran.Core.DStr statedDelta.Text
                    "renderedSign", Fuaran.Core.DStr(RenderedSign.toWire renderedSign)
                ]
            | ClaimForm.Aggregation(axis, operator, operandFactIds, weights, statedValue, renderedSign) ->
                let weightsDoc =
                    match weights with
                    | None -> Fuaran.Core.DNull
                    | Some ws -> Fuaran.Core.DArr(ws |> List.map (fun w -> Fuaran.Core.DStr w.Text))

                Fuaran.Core.DObj [
                    "kind", Fuaran.Core.DStr "aggregation"
                    "axis", Fuaran.Core.DStr(AggregationAxis.toWire axis)
                    "operator", Fuaran.Core.DStr(AggregationOperator.toWire operator)
                    "operandFactIds", Fuaran.Core.DArr(operandFactIds |> List.map Fuaran.Core.DStr)
                    "weights", weightsDoc
                    "statedValue", Fuaran.Core.DStr statedValue.Text
                    "renderedSign", Fuaran.Core.DStr(RenderedSign.toWire renderedSign)
                ]
            | ClaimForm.Composite children ->
                Fuaran.Core.DObj [
                    "kind", Fuaran.Core.DStr "composite"
                    "children", Fuaran.Core.DArr(children |> List.map nodeTree)
                ]

        Fuaran.Core.DObj [
            "binding", bindingTree n.Binding
            "verbClass", Fuaran.Core.DStr(ClaimVerbClass.toWire n.VerbClass)
            "qualifiers", Fuaran.Core.DArr(n.Qualifiers |> List.map (ClaimQualifier.toWire >> Fuaran.Core.DStr))
            "form", formDoc
        ]

    let claimTreeDoc (c: ClaimTree) : Fuaran.Core.JDoc =
        Fuaran.Core.DObj [
            "kind", Fuaran.Core.DStr "claimTree"
            "wireVersion", Fuaran.Core.DNum "1"
            "claimId", Fuaran.Core.DStr c.ClaimId
            "root", nodeTree c.Root
        ]

    let sourceTree (s: ClaimSource) : Fuaran.Core.JDoc =
        Fuaran.Core.DObj [
            "factId", Fuaran.Core.DStr s.FactId
            "subject", subjectTree s.Subject
            "metric", Fuaran.Core.DStr s.Metric.Value
            "temporalWindow", temporalWindowTree s.TemporalWindow
            "unit", Fuaran.Core.DStr(MetricUnit.text s.Unit)
            "rollUpLaw", rollUpLawTree s.RollUpLaw
            "value", Fuaran.Core.DStr s.Value.Text
            "methodId", Fuaran.Core.DStr s.MethodId
            "sourceMethodRung",
            (match s.SourceMethodRung with
             | None -> Fuaran.Core.DNull
             | Some r -> Fuaran.Core.DStr(EpistemicRung.toWire r))
        ]

    let claimCertificateDoc (c: ClaimCertificate) : Fuaran.Core.JDoc =
        Fuaran.Core.DObj [
            "kind", Fuaran.Core.DStr "claimCertificate"
            "wireVersion", Fuaran.Core.DNum "1"
            "scheme", Fuaran.Core.DStr c.Scheme
            "certificateId", Fuaran.Core.DStr c.CertificateId
            "claim", claimTreeDoc c.Claim
            "sources", Fuaran.Core.DArr(c.Sources |> List.map sourceTree)
            "minSourceMethodRung", Fuaran.Core.DStr(EpistemicRung.toWire c.MinSourceMethodRung)
            "maxClaimRung", Fuaran.Core.DStr(EpistemicRung.toWire c.MaxClaimRung)
        ]

/// Content-addressed `ClaimCertificate` construction, `claim-certificate-sha256-v1` framing, offline
/// verification, and `Fuaran.Trust.DisclosedItem` projection (FACT_WIRE.md §12.5).
[<RequireQualifiedAccess; CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module ClaimCertificate =

    /// Domain-separation and digest scheme identifier (§12.5).
    [<Literal>]
    let Scheme = "claim-certificate-sha256-v1"

    /// Computes the `claim-certificate-sha256-v1` content address (`sha256:<64 hex>`) from `cert`'s members.
    let computeId (cert: ClaimCertificate) : string =
        let claimJson = ClaimJson.write (ClaimTrees.claimTreeDoc cert.Claim)

        let sourcesJson =
            ClaimJson.write (Fuaran.Core.DArr(cert.Sources |> List.map ClaimTrees.sourceTree))

        let fields = [
            Scheme
            claimJson
            sourcesJson
            EpistemicRung.toWire cert.MinSourceMethodRung
            EpistemicRung.toWire cert.MaxClaimRung
        ]

        "sha256:" + ClaimJson.sha256Hex (ClaimJson.frameText fields)

    /// Verifies `claim` against `sources`, sorts `sources` ascending ordinally by `FactId`, refuses
    /// duplicate `FactId`s as `E1`, and mints a content-addressed `ClaimCertificate`.
    let certify (claim: ClaimTree) (sources: ClaimSource list) : Result<ClaimCertificate, ClaimVerificationError> =
        if sources.IsEmpty then
            Error(ClaimVerificationError.make ClaimRefusal.E1 "$.sources" "sources must not be empty")
        else
            let sorted = sources |> List.sortWith (fun a b -> Ordinal.compare a.FactId b.FactId)

            let hasDuplicate =
                sorted |> List.pairwise |> List.exists (fun (a, b) -> a.FactId = b.FactId)

            if hasDuplicate then
                Error(ClaimVerificationError.make ClaimRefusal.E1 "$.sources" "duplicate source factId")
            else
                match ClaimVerifier.verify claim sorted with
                | Error e -> Error e
                | Ok(minSrc, maxClm) ->
                    let draft = {
                        Scheme = Scheme
                        CertificateId = ""
                        Claim = claim
                        Sources = sorted
                        MinSourceMethodRung = minSrc
                        MaxClaimRung = maxClm
                    }

                    Ok {
                        draft with
                            CertificateId = computeId draft
                    }

    /// Projects a verified `ClaimCertificate` onto a scope-bound `Fuaran.Trust.DisclosedItem`, carrying
    /// every cited `ClaimSource.FactId` as a `CitationRef.Fact` and suppressing `summaryText` whenever
    /// `verdict` is `NotDisclosable`.
    let toDisclosedItem
        (scope: Fuaran.Trust.ResolvedScope)
        (verdict: Fuaran.Trust.DisclosureVerdict)
        (summaryText: string)
        (cert: ClaimCertificate)
        : Fuaran.Trust.DisclosedItem =
        let safeSummary =
            match verdict with
            | Fuaran.Trust.DisclosureVerdict.Disclosable -> if isNull summaryText then "" else summaryText
            | Fuaran.Trust.DisclosureVerdict.NotDisclosable _ -> ""

        let citations =
            cert.Sources
            |> List.choose (fun s ->
                if isNull s.FactId || s.FactId.Length = 0 then
                    None
                else
                    Some(Fuaran.Trust.CitationRef.Fact s.FactId))

        Fuaran.Trust.DisclosedItem.create scope cert.CertificateId "claimCertificate" safeSummary None verdict citations []

/// Canonical wire reader and writer for `claimTree` and `claimCertificate` documents (FACT_WIRE.md §12).
[<RequireQualifiedAccess>]
module ClaimWire =

    [<Literal>]
    let WireVersion = 1

    exception private WireRefused of Refusal
    exception private SemanticRefused of ClaimVerificationError

    let private refuse c at msg =
        raise (WireRefused(Refusal.make c at msg))

    let private okWire (r: Result<'T, Refusal>) : 'T =
        match r with
        | Ok v -> v
        | Error e -> raise (WireRefused e)

    type private Ctx() =
        member val Unknown = ResizeArray<string>()
        member val NonCanonical: (string * string) option = None with get, set

        member this.NoteNonCanonical(at: string, msg: string) =
            if this.NonCanonical.IsNone then
                this.NonCanonical <- Some(at, msg)

    let private obj (v: Fuaran.Core.JDoc) (at: string) : (string * Fuaran.Core.JDoc) list =
        match v with
        | Fuaran.Core.DObj fields -> fields
        | _ -> refuse RefusalClass.ShapeInvalid at "expected an object"

    let private arr (v: Fuaran.Core.JDoc) (at: string) : Fuaran.Core.JDoc list =
        match v with
        | Fuaran.Core.DArr items -> items
        | _ -> refuse RefusalClass.ShapeInvalid at "expected an array"

    let rec private tryField (fields: (string * Fuaran.Core.JDoc) list) (name: string) : Fuaran.Core.JDoc option =
        match fields with
        | [] -> None
        | (k, v) :: tail -> if k = name then Some v else tryField tail name

    let private get (fields: (string * Fuaran.Core.JDoc) list) (name: string) : Fuaran.Core.JDoc =
        match tryField fields name with
        | Some v -> v
        | None -> failwith ("missing checked field " + name)

    let private members
        (ctx: Ctx)
        (v: Fuaran.Core.JDoc)
        (at: string)
        (declared: string list)
        : (string * Fuaran.Core.JDoc) list =
        let fields = obj v at
        let docKeys = fields |> List.map fst

        for k in docKeys do
            if not (List.contains k declared) then
                ctx.Unknown.Add(at + "." + k)

        for req in declared do
            if not (List.contains req docKeys) then
                refuse RefusalClass.ShapeInvalid at (sprintf "member '%s' is missing" req)

        let knownInDoc = docKeys |> List.filter (fun k -> List.contains k declared)

        if knownInDoc <> declared then
            ctx.NoteNonCanonical(at, "declared members are not in declaration order")

        fields

    let private str (v: Fuaran.Core.JDoc) (at: string) (nonEmpty: bool) : string =
        match v with
        | Fuaran.Core.DStr s ->
            if not (ClaimJson.isWellFormed s) then
                refuse RefusalClass.ShapeInvalid at "the string is not well-formed Unicode"
            elif nonEmpty && s.Length = 0 then
                refuse RefusalClass.ShapeInvalid at "must not be empty"
            else
                s
        | _ -> refuse RefusalClass.ShapeInvalid at "expected a string"

    let private optStr (v: Fuaran.Core.JDoc) (at: string) (nonEmpty: bool) : string option =
        match v with
        | Fuaran.Core.DNull -> None
        | _ -> Some(str v at nonEmpty)

    let private head (v: Fuaran.Core.JDoc) (at: string) (expectedKind: string) =
        let fields = obj v at

        match tryField fields "kind" with
        | Some(Fuaran.Core.DStr k) when k = expectedKind -> ()
        | _ -> refuse RefusalClass.KindUnknown (at + ".kind") (sprintf "expected '%s'" expectedKind)

        match tryField fields "wireVersion" with
        | None -> refuse RefusalClass.ShapeInvalid at "member 'wireVersion' is missing"
        | Some(Fuaran.Core.DNum "1") -> ()
        | Some(Fuaran.Core.DNum t) ->
            let isInt =
                t.Length > 0
                && (let start = if t[0] = '-' then 1 else 0

                    start < t.Length
                    && (t.Substring start |> Seq.forall (fun c -> c >= '0' && c <= '9')))

            if isInt then
                refuse RefusalClass.VersionUnsupported (at + ".wireVersion") t
            else
                refuse RefusalClass.ShapeInvalid (at + ".wireVersion") "expected an integer"
        | _ -> refuse RefusalClass.ShapeInvalid (at + ".wireVersion") "expected an integer"

    let private kindOf (v: Fuaran.Core.JDoc) (at: string) (allowed: string list) : string =
        let fields = obj v at

        match tryField fields "kind" with
        | Some(Fuaran.Core.DStr k) ->
            if List.contains k allowed then
                k
            else
                refuse
                    RefusalClass.KindUnknown
                    (at + ".kind")
                    (sprintf "'%s' is not one of %s" k (String.concat ", " allowed))
        | _ -> refuse RefusalClass.ShapeInvalid (at + ".kind") "expected a string"

    let private isLowerHex (c: char) =
        (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

    let private readFactId (v: Fuaran.Core.JDoc) (at: string) : string =
        let s = str v at false

        if s.Length = 64 && (s |> Seq.forall isLowerHex) then
            s
        else
            refuse RefusalClass.ShapeInvalid at (sprintf "'%s' is not 64 lower-case hex digits" s)

    let private readContentAddress (v: Fuaran.Core.JDoc) (at: string) : string =
        let s = str v at true

        if
            s.Length = 71
            && s.StartsWith "sha256:"
            && (s.Substring 7 |> Seq.forall isLowerHex)
        then
            s
        else
            refuse RefusalClass.ShapeInvalid at (sprintf "'%s' is not a sha256 content address" s)

    let private readDefinitionId (v: Fuaran.Core.JDoc) (at: string) : string =
        let s = str v at true

        let letterOrDigit (c: char) =
            (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

        if
            letterOrDigit s[0]
            && (s |> Seq.forall (fun c -> letterOrDigit c || c = '.' || c = '_' || c = '-'))
        then
            s
        else
            refuse RefusalClass.TokenInvalid at (sprintf "'%s' is not a definition id" s)

    let private readMetricId (v: Fuaran.Core.JDoc) (at: string) : MetricRef =
        let s = str v at true

        if s.Contains "|" then
            refuse RefusalClass.TokenInvalid at (sprintf "'%s' contains '|'" s)
        else
            MetricRef s

    let private readTokenNoPipe (v: Fuaran.Core.JDoc) (at: string) : string =
        let s = str v at true

        if s.Contains "|" then
            refuse RefusalClass.TokenInvalid at (sprintf "'%s' contains '|'" s)
        else
            s

    let private readSubject (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : SubjectRef =
        let m = members ctx v at [ "hierarchy"; "path" ]
        let hierarchy = str (get m "hierarchy") (at + ".hierarchy") true

        if hierarchy.Contains "/" || hierarchy.Contains "|" then
            refuse RefusalClass.TokenInvalid (at + ".hierarchy") "hierarchy contains '/' or '|'"

        let path =
            arr (get m "path") (at + ".path")
            |> List.mapi (fun i item ->
                let seg = str item (sprintf "%s.path[%d]" at i) true

                if seg.Contains ">" || seg.Contains "|" then
                    refuse RefusalClass.TokenInvalid (sprintf "%s.path[%d]" at i) "path segment contains '>' or '|'"

                seg)

        { Hierarchy = hierarchy; Path = path }

    let private readPeriod (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : TemporalExtent =
        let m = members ctx v at [ "from"; "to"; "label" ]
        let fromText = str (get m "from") (at + ".from") false
        let toText = str (get m "to") (at + ".to") false
        let fromInst = okWire (Instant.tryParseAt (at + ".from") fromText)
        let toInst = okWire (Instant.tryParseAt (at + ".to") toText)

        if fromInst.Ticks > toInst.Ticks then
            refuse RefusalClass.PeriodInverted at "from is after to"

        {
            From = fromInst
            To = toInst
            Label = optStr (get m "label") (at + ".label") true
        }

    let private readDecimal (v: Fuaran.Core.JDoc) (at: string) : DecimalText =
        let s = str v at false
        okWire (DecimalText.tryParseAt at s)

    let private readUnit (v: Fuaran.Core.JDoc) (at: string) : Fuaran.Core.UnitOfMeasure =
        let s = str v at false
        okWire (MetricUnit.tryParseAt at s)

    let private readClosed (parse: string -> 'T option) (v: Fuaran.Core.JDoc) (at: string) : 'T =
        let s = str v at false

        match parse s with
        | Some x -> x
        | None -> refuse RefusalClass.ShapeInvalid at (sprintf "'%s' is not an admitted token" s)

    let private readTemporalWindow (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : TemporalWindow =
        let m = members ctx v at [ "period"; "completeness" ]

        {
            Period = readPeriod ctx (get m "period") (at + ".period")
            Completeness = readClosed WindowCompleteness.tryParse (get m "completeness") (at + ".completeness")
        }

    let private readRollUpLaw (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : ClaimRollUpLaw =
        let m = members ctx v at [ "acrossSubjects"; "overTime" ]

        let readAxis fv fat =
            match fv with
            | Fuaran.Core.DNull -> None
            | _ -> Some(readClosed RollUpAxisLaw.tryParse fv fat)

        {
            AcrossSubjects = readAxis (get m "acrossSubjects") (at + ".acrossSubjects")
            OverTime = readAxis (get m "overTime") (at + ".overTime")
        }

    let private readBinding (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : ClaimBinding =
        let m =
            members ctx v at [ "subject"; "metric"; "temporalWindow"; "unit"; "rollUpLaw"; "epistemicRung" ]

        {
            Subject = readSubject ctx (get m "subject") (at + ".subject")
            Metric = readMetricId (get m "metric") (at + ".metric")
            TemporalWindow = readTemporalWindow ctx (get m "temporalWindow") (at + ".temporalWindow")
            Unit = readUnit (get m "unit") (at + ".unit")
            RollUpLaw = readRollUpLaw ctx (get m "rollUpLaw") (at + ".rollUpLaw")
            EpistemicRung = readClosed EpistemicRung.tryParse (get m "epistemicRung") (at + ".epistemicRung")
        }

    let rec private readNode (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : ClaimNode =
        let m = members ctx v at [ "binding"; "verbClass"; "qualifiers"; "form" ]
        let binding = readBinding ctx (get m "binding") (at + ".binding")

        let verbClass =
            readClosed ClaimVerbClass.tryParse (get m "verbClass") (at + ".verbClass")

        let qualifiers =
            arr (get m "qualifiers") (at + ".qualifiers")
            |> List.mapi (fun i q -> readClosed ClaimQualifier.tryParse q (sprintf "%s.qualifiers[%d]" at i))

        for (a, b) in List.pairwise qualifiers do
            if Ordinal.compare (ClaimQualifier.toWire a) (ClaimQualifier.toWire b) >= 0 then
                refuse
                    RefusalClass.RegistryUnordered
                    (at + ".qualifiers")
                    "qualifiers must be unique and ascend ordinally"

        let form = readForm ctx (get m "form") (at + ".form")

        {
            Binding = binding
            VerbClass = verbClass
            Qualifiers = qualifiers
            Form = form
        }

    and private readForm (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : ClaimForm =
        let k = kindOf v at [ "point"; "comparison"; "aggregation"; "composite" ]

        match k with
        | "point" ->
            let m = members ctx v at [ "kind"; "sourceFactId"; "statedValue"; "renderedSign" ]
            let srcId = readFactId (get m "sourceFactId") (at + ".sourceFactId")
            let stated = readDecimal (get m "statedValue") (at + ".statedValue")

            let sign =
                readClosed RenderedSign.tryParse (get m "renderedSign") (at + ".renderedSign")

            ClaimForm.Point(srcId, stated, sign)
        | "comparison" ->
            let m =
                members ctx v at [
                    "kind"
                    "focalFactId"
                    "baselineFactId"
                    "baselineSubject"
                    "baselineWindow"
                    "comparisonScale"
                    "direction"
                    "statedDelta"
                    "renderedSign"
                ]

            let focalId = readFactId (get m "focalFactId") (at + ".focalFactId")
            let baseId = readFactId (get m "baselineFactId") (at + ".baselineFactId")
            let baseSubj = readSubject ctx (get m "baselineSubject") (at + ".baselineSubject")

            let baseWin =
                readTemporalWindow ctx (get m "baselineWindow") (at + ".baselineWindow")

            let scale =
                readClosed ComparisonScale.tryParse (get m "comparisonScale") (at + ".comparisonScale")

            let dir =
                readClosed ComparisonDirection.tryParse (get m "direction") (at + ".direction")

            let delta = readDecimal (get m "statedDelta") (at + ".statedDelta")

            let sign =
                readClosed RenderedSign.tryParse (get m "renderedSign") (at + ".renderedSign")

            ClaimForm.Comparison(focalId, baseId, baseSubj, baseWin, scale, dir, delta, sign)
        | "aggregation" ->
            let m =
                members ctx v at [
                    "kind"
                    "axis"
                    "operator"
                    "operandFactIds"
                    "weights"
                    "statedValue"
                    "renderedSign"
                ]

            let axis = readClosed AggregationAxis.tryParse (get m "axis") (at + ".axis")

            let op =
                readClosed AggregationOperator.tryParse (get m "operator") (at + ".operator")

            let operands =
                arr (get m "operandFactIds") (at + ".operandFactIds")
                |> List.mapi (fun i x -> readFactId x (sprintf "%s.operandFactIds[%d]" at i))

            if operands.IsEmpty then
                refuse RefusalClass.ShapeInvalid (at + ".operandFactIds") "must contain at least one fact id"

            let weights =
                match op, get m "weights" with
                | AggregationOperator.DenominatorWeighted, Fuaran.Core.DNull ->
                    refuse RefusalClass.ShapeInvalid (at + ".weights") "denominatorWeighted requires weights"
                | AggregationOperator.DenominatorWeighted, wv ->
                    let ws =
                        arr wv (at + ".weights")
                        |> List.mapi (fun i x ->
                            let d = readDecimal x (sprintf "%s.weights[%d]" at i)
                            let coeff, _ = DecimalText.coefficientAndScale d

                            if coeff <= 0I then
                                refuse
                                    RefusalClass.DecimalInvalid
                                    (sprintf "%s.weights[%d]" at i)
                                    "weights must be strictly positive"

                            d)

                    if ws.Length <> operands.Length then
                        refuse
                            RefusalClass.ShapeInvalid
                            (at + ".weights")
                            "weights length must match operandFactIds length"

                    Some ws
                | _, Fuaran.Core.DNull -> None
                | _ -> refuse RefusalClass.ShapeInvalid (at + ".weights") "unweighted operator carries null weights"

            let stated = readDecimal (get m "statedValue") (at + ".statedValue")

            let sign =
                readClosed RenderedSign.tryParse (get m "renderedSign") (at + ".renderedSign")

            ClaimForm.Aggregation(axis, op, operands, weights, stated, sign)
        | _ ->
            let m = members ctx v at [ "kind"; "children" ]

            let children =
                arr (get m "children") (at + ".children")
                |> List.mapi (fun i c -> readNode ctx c (sprintf "%s.children[%d]" at i))

            if children.IsEmpty then
                refuse RefusalClass.ShapeInvalid (at + ".children") "composite node requires at least one child"

            ClaimForm.Composite children

    let private readClaimTreeRecord (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : ClaimTree =
        head v at "claimTree"
        let m = members ctx v at [ "kind"; "wireVersion"; "claimId"; "root" ]

        {
            ClaimId = readDefinitionId (get m "claimId") (at + ".claimId")
            Root = readNode ctx (get m "root") (at + ".root")
        }

    let private readSource (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : ClaimSource =
        let m =
            members ctx v at [
                "factId"
                "subject"
                "metric"
                "temporalWindow"
                "unit"
                "rollUpLaw"
                "value"
                "methodId"
                "sourceMethodRung"
            ]

        let factId = readFactId (get m "factId") (at + ".factId")
        let subject = readSubject ctx (get m "subject") (at + ".subject")
        let metric = readMetricId (get m "metric") (at + ".metric")
        let win = readTemporalWindow ctx (get m "temporalWindow") (at + ".temporalWindow")
        let unit = readUnit (get m "unit") (at + ".unit")
        let law = readRollUpLaw ctx (get m "rollUpLaw") (at + ".rollUpLaw")
        let value = readDecimal (get m "value") (at + ".value")
        let methodId = readTokenNoPipe (get m "methodId") (at + ".methodId")

        let srcRung =
            match get m "sourceMethodRung" with
            | Fuaran.Core.DNull -> None
            | rv -> Some(readClosed EpistemicRung.tryParse rv (at + ".sourceMethodRung"))

        {
            FactId = factId
            Subject = subject
            Metric = metric
            TemporalWindow = win
            Unit = unit
            RollUpLaw = law
            Value = value
            MethodId = methodId
            SourceMethodRung = srcRung
        }

    let private readClaimCertificateRecord (ctx: Ctx) (v: Fuaran.Core.JDoc) (at: string) : ClaimCertificate =
        head v at "claimCertificate"

        let m =
            members ctx v at [
                "kind"
                "wireVersion"
                "scheme"
                "certificateId"
                "claim"
                "sources"
                "minSourceMethodRung"
                "maxClaimRung"
            ]

        let scheme = str (get m "scheme") (at + ".scheme") false

        if scheme <> ClaimCertificate.Scheme then
            refuse RefusalClass.ShapeInvalid (at + ".scheme") (sprintf "expected '%s'" ClaimCertificate.Scheme)

        let certId = readContentAddress (get m "certificateId") (at + ".certificateId")
        let claim = readClaimTreeRecord ctx (get m "claim") (at + ".claim")

        let sources =
            arr (get m "sources") (at + ".sources")
            |> List.mapi (fun i s -> readSource ctx s (sprintf "%s.sources[%d]" at i))

        if sources.IsEmpty then
            refuse RefusalClass.ShapeInvalid (at + ".sources") "must contain at least one source"

        for (a, b) in List.pairwise sources do
            if Ordinal.compare a.FactId b.FactId >= 0 then
                refuse
                    RefusalClass.RegistryUnordered
                    (at + ".sources")
                    "source factIds must be unique and ascend ordinally"

        let minSrc =
            readClosed EpistemicRung.tryParse (get m "minSourceMethodRung") (at + ".minSourceMethodRung")

        let maxClm =
            readClosed EpistemicRung.tryParse (get m "maxClaimRung") (at + ".maxClaimRung")

        let derivedMin, derivedMax =
            match ClaimVerifier.verify claim sources with
            | Ok pair -> pair
            | Error semErr -> raise (SemanticRefused semErr)

        if minSrc <> derivedMin then
            refuse
                RefusalClass.ShapeInvalid
                (at + ".minSourceMethodRung")
                "does not match derived minimum source method rung"

        if maxClm <> derivedMax then
            refuse RefusalClass.ShapeInvalid (at + ".maxClaimRung") "does not match derived maximum claim rung"

        let cert = {
            Scheme = scheme
            CertificateId = certId
            Claim = claim
            Sources = sources
            MinSourceMethodRung = minSrc
            MaxClaimRung = maxClm
        }

        let computed = ClaimCertificate.computeId cert

        if computed <> certId then
            refuse
                RefusalClass.FactIdMismatch
                (at + ".certificateId")
                (sprintf "states %s, frame gives %s" certId computed)

        cert

    /// Encodes `doc` to canonical JSON text (`FACT_WIRE.md` §3.1, no trailing newline).
    let encode (doc: ClaimDocument) : string =
        match doc with
        | ClaimTreeDocument c -> ClaimJson.write (ClaimTrees.claimTreeDoc c)
        | ClaimCertificateDocument c -> ClaimJson.write (ClaimTrees.claimCertificateDoc c)

    /// UTF-8 bytes of `text`.
    let utf8 (text: string) : byte[] = ClaimJson.utf8Bytes text

    let private readTextAs (expectedKind: string option) (text: string) : Result<ReadClaimDocument, ClaimWireError> =
        match ClaimJson.parse text with
        | Error r -> Error(ClaimWireError.Wire r)
        | Ok(raw, tokenCanonical) ->
            try
                let ctx = Ctx()

                let allowed =
                    match expectedKind with
                    | Some k -> [ k ]
                    | None -> [ "claimTree"; "claimCertificate" ]

                let k = kindOf raw "$" allowed

                let doc =
                    match k with
                    | "claimTree" -> ClaimTreeDocument(readClaimTreeRecord ctx raw "$")
                    | _ -> ClaimCertificateDocument(readClaimCertificateRecord ctx raw "$")

                match ctx.NonCanonical with
                | Some(at, msg) -> refuse RefusalClass.NotCanonical at msg
                | None -> ()

                if not tokenCanonical then
                    refuse RefusalClass.NotCanonical "$" "JSON token stream is not canonical"

                let unknown = List.ofSeq ctx.Unknown

                if unknown.IsEmpty && encode doc <> text then
                    refuse
                        RefusalClass.NotCanonical
                        "$"
                        "the bytes are not the canonical encoding of the document they read as"

                Ok {
                    Document = doc
                    UnknownMembers = unknown
                }
            with
            | WireRefused r -> Error(ClaimWireError.Wire r)
            | SemanticRefused c -> Error(ClaimWireError.Claim c)

    /// Reads UTF-8 bytes as a `claimTree` or `claimCertificate` document, enforcing every structural,
    /// canonical, semantic (`E1`, `E2`, `E3`, `E6`, `E7`, `epistemicOverclaim`), and `claim-certificate-sha256-v1` law.
    let read (bytes: byte[]) : Result<ReadClaimDocument, ClaimWireError> =
        match ClaimJson.decodeUtf8 bytes with
        | Error r -> Error(ClaimWireError.Wire r)
        | Ok text -> readTextAs None text

    /// Reads JSON text as a `claimTree` or `claimCertificate` document.
    let readText (text: string) : Result<ReadClaimDocument, ClaimWireError> = readTextAs None text

    /// Typed reader for `claimTree` documents (`kind-unknown` on any other kind, §12.6).
    let readClaimTree (bytes: byte[]) : Result<ClaimTree, ClaimWireError> =
        match ClaimJson.decodeUtf8 bytes with
        | Error r -> Error(ClaimWireError.Wire r)
        | Ok text ->
            readTextAs (Some "claimTree") text
            |> Result.map (fun r ->
                match r.Document with
                | ClaimTreeDocument c -> c
                | ClaimCertificateDocument _ -> failwith "unreachable")

    /// Typed reader for `claimCertificate` documents (`kind-unknown` on any other kind, §12.6).
    let readClaimCertificate (bytes: byte[]) : Result<ClaimCertificate, ClaimWireError> =
        match ClaimJson.decodeUtf8 bytes with
        | Error r -> Error(ClaimWireError.Wire r)
        | Ok text ->
            readTextAs (Some "claimCertificate") text
            |> Result.map (fun r ->
                match r.Document with
                | ClaimCertificateDocument c -> c
                | ClaimTreeDocument _ -> failwith "unreachable")

    /// Writes and re-reads a `ClaimTree` to verify canonical round-trip before returning text.
    let writeClaimTree (c: ClaimTree) : Result<string, ClaimWireError> =
        let text = encode (ClaimTreeDocument c)
        readClaimTree (utf8 text) |> Result.map (fun _ -> text)

    /// Writes and re-reads a `ClaimCertificate` to verify canonical, semantic and digest round-trip before returning text.
    let writeClaimCertificate (c: ClaimCertificate) : Result<string, ClaimWireError> =
        let text = encode (ClaimCertificateDocument c)
        readClaimCertificate (utf8 text) |> Result.map (fun _ -> text)

    /// Offline full verification of an in-memory `ClaimCertificate` (round-trips through `writeClaimCertificate`).
    let verifyOffline (c: ClaimCertificate) : Result<unit, ClaimWireError> =
        writeClaimCertificate c |> Result.map ignore

    /// Structural-only extraction of `(ClaimTree, ClaimSource list)` from a `claimCertificate` JSON payload
    /// prior to semantic `ClaimVerifier` evaluation, used by the Custard oracle differential suite to feed
    /// positive and negative corpus fixtures identically into both `ClaimVerifier` and `ClaimSoundness`.
    let internal parseCertificateComponents (bytes: byte[]) : Result<ClaimTree * ClaimSource list, Refusal> =
        match ClaimJson.decodeUtf8 bytes with
        | Error r -> Error r
        | Ok text ->
            match ClaimJson.parse text with
            | Error r -> Error r
            | Ok(raw, _) ->
                try
                    let ctx = Ctx()
                    head raw "$" "claimCertificate"

                    let m =
                        members ctx raw "$" [
                            "kind"
                            "wireVersion"
                            "scheme"
                            "certificateId"
                            "claim"
                            "sources"
                            "minSourceMethodRung"
                            "maxClaimRung"
                        ]

                    let claim = readClaimTreeRecord ctx (get m "claim") "$.claim"

                    let sources =
                        arr (get m "sources") "$.sources"
                        |> List.mapi (fun i s -> readSource ctx s (sprintf "$.sources[%d]" i))

                    Ok(claim, sources)
                with WireRefused r ->
                    Error r
