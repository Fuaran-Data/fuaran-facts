namespace Fuaran.Facts

/// An as-of view (FACT_WIRE.md §6.4): the facts of `History` visible at `At`.
[<NoComparison>]
type AsOfView = {
    At: Instant
    History: Fact list
    /// The ids of `History.visibleAt History At`, ascending ordinally.
    Visible: string list
}

/// A fact's derived status (§6.6): forecastness and freshness under a staleness policy at an
/// instant, given whether the fact is current.
[<NoComparison>]
type FactStatus = {
    Fact: Fact
    Staleness: StalenessPolicy
    Current: bool
    At: Instant
    Forecast: bool
    Fresh: bool
}

/// One rendering, stated so that hosts can certify against it (§10.6): `Value` shown under `Metric` by
/// the rendering rule `Rule` is `Text`.
[<NoComparison>]
type RenderedValue = {
    Rule: int
    Metric: MetricDefinition option
    Value: FactValue
    Text: string
}

/// The ten document kinds (§9.6).
[<NoComparison>]
type FactDocument =
    | FactDocument of Fact
    | ModelledFactDocument of ModelledFact
    | MetricDefinitionDocument of MetricDefinition
    | SubjectDefinitionDocument of SubjectDefinition
    | MetricRegistryDocument of MetricDefinition list
    | SubjectRegistryDocument of SubjectDefinition list
    | FactHistoryDocument of Fact list
    | AsOfViewDocument of AsOfView
    | FactStatusDocument of FactStatus
    | RenderedValueDocument of RenderedValue

/// A document as read: what it reads as, and the members it carried that this version does not
/// define (§3.2) — read leniently, and dropped on re-encoding.
[<NoComparison>]
type ReadDocument = {
    Document: FactDocument
    UnknownMembers: string list
}

/// The canonical codec (§3): reads a document's bytes, applying every rule and law the
/// specification puts on a reader, and writes the one canonical encoding of a document.
[<RequireQualifiedAccess>]
module FactWire =

    /// The wire version this library reads and writes.
    [<Literal>]
    let WireVersion = 1

    exception private Refused of Refusal

    let private refuse c at msg = raise (Refused(Refusal.make c at msg))

    let private ok (r: Result<'T, Refusal>) : 'T =
        match r with
        | Ok v -> v
        | Error e -> raise (Refused e)

    // ── reading ──────────────────────────────────────────────────────────────────────────────────

    type private Ctx(storedTokens: bool) =
        member val Unknown = ResizeArray<string>()
        member val NonCanonical: (string * string) option = None with get, set

        /// Whether the token rules of §3.5 are waived: true only for a fact read from data at rest by
        /// `LegacyFact` (§3.5, the legacy reader's tolerance), never for a document.
        member _.StoredTokens = storedTokens

        member this.NoteNonCanonical(at: string, msg: string) =
            if this.NonCanonical.IsNone then
                this.NonCanonical <- Some(at, msg)

    let private obj (v: JsonValue) (at: string) : (string * JsonValue) list =
        match v with
        | JObject members -> members
        | _ -> refuse RefusalClass.ShapeInvalid at "expected an object"

    /// The member's value (`Json.parse` refuses duplicate keys unconditionally).
    let private tryMember (members: (string * JsonValue) list) (name: string) : JsonValue option =
        members |> List.tryFind (fun (k, _) -> k = name) |> Option.map snd

    let private get (members: (string * JsonValue) list) (name: string) : JsonValue =
        match tryMember members name with
        | Some v -> v
        | None -> JNull

    /// Takes the declared members of a record, noting any member it does not declare and verifying
    /// declared member order independently of unknown extension members (§3.1 rule 3, §3.2).
    let private members (ctx: Ctx) (v: JsonValue) (at: string) (names: string list) =
        let m = obj v at

        for k, _ in m do
            if not (List.contains k names) && not (ctx.Unknown.Contains(at + "." + k)) then
                ctx.Unknown.Add(at + "." + k)

        for name in names do
            if (tryMember m name).IsNone then
                refuse RefusalClass.ShapeInvalid at (sprintf "member '%s' is missing" name)

        let knownInDoc =
            m |> List.choose (fun (k, _) -> if List.contains k names then Some k else None)

        if knownInDoc <> names then
            ctx.NoteNonCanonical(at, "declared members are not in declaration order")

        m

    /// Verifies that a map's keys appear in strictly ascending UTF-16 ordinal order (§3.1 rule 4,
    /// §3.2), independently of unknown extension members.
    let private checkMapOrder (ctx: Ctx) (at: string) (entries: (string * JsonValue) list) =
        let rec go prev rest =
            match rest with
            | [] -> ()
            | (k, _) :: tail ->
                match prev with
                | Some p when Ordinal.compare p k >= 0 ->
                    ctx.NoteNonCanonical(at, sprintf "map keys '%s' then '%s' are not in ascending ordinal order" p k)
                | _ -> go (Some k) tail

        go None entries

    let private str (v: JsonValue) (at: string) (nonEmpty: bool) : string =
        match v with
        | JString s ->
            if not (TextRules.isWellFormed s) then
                refuse RefusalClass.ShapeInvalid at "the string is not well-formed Unicode"
            elif nonEmpty && s.Length = 0 then
                refuse RefusalClass.ShapeInvalid at "must not be empty"
            else
                s
        | _ -> refuse RefusalClass.ShapeInvalid at "expected a string"

    let private optStr (v: JsonValue) (at: string) (nonEmpty: bool) : string option =
        match v with
        | JNull -> None
        | _ -> Some(str v at nonEmpty)

    let private isIntegerToken (t: string) =
        let body = if t.StartsWith "-" then t.Substring 1 else t

        body.Length > 0
        && body.Length <= 18
        && TextRules.allChars TextRules.isDigit body
        && (body.Length = 1 || body[0] <> '0')

    let private int' (v: JsonValue) (at: string) (lo: int64) (hi: int64) : int64 =
        match v with
        | JNumber t when isIntegerToken t ->
            let n = int64 t

            if n < lo || n > hi then
                refuse RefusalClass.ShapeInvalid at (sprintf "%s is outside %d..%d" t lo hi)

            n
        | _ -> refuse RefusalClass.ShapeInvalid at "expected an integer"

    let private bool' (v: JsonValue) (at: string) : bool =
        match v with
        | JBool b -> b
        | _ -> refuse RefusalClass.ShapeInvalid at "expected a boolean"

    let private arr (v: JsonValue) (at: string) : JsonValue list =
        match v with
        | JArray items -> items
        | _ -> refuse RefusalClass.ShapeInvalid at "expected an array"

    let private kindOf (v: JsonValue) (at: string) (known: string list) : string =
        let m = obj v at

        match tryMember m "kind" with
        | Some(JString k) ->
            if List.contains k known then
                k
            else
                refuse
                    RefusalClass.KindUnknown
                    (at + ".kind")
                    (sprintf "'%s' is not one of %s" k (String.concat ", " known))
        | _ -> refuse RefusalClass.ShapeInvalid (at + ".kind") "expected a string"

    let private head (v: JsonValue) (at: string) (kind: string) =
        let m = obj v at

        if get m "kind" <> JString kind then
            refuse RefusalClass.KindUnknown (at + ".kind") (sprintf "expected '%s'" kind)

        match tryMember m "wireVersion" with
        | None -> refuse RefusalClass.ShapeInvalid at "member 'wireVersion' is missing"
        | Some(JNumber t) when isIntegerToken t ->
            if t <> string WireVersion then
                refuse RefusalClass.VersionUnsupported (at + ".wireVersion") t
        | Some _ -> refuse RefusalClass.ShapeInvalid (at + ".wireVersion") "expected an integer"

    let private decimal' (v: JsonValue) (at: string) : DecimalText =
        match v with
        | JString s -> ok (DecimalText.tryParseAt at s)
        | _ -> refuse RefusalClass.ShapeInvalid at "a decimal is a string"

    let private instant (v: JsonValue) (at: string) : Instant =
        match v with
        | JString s -> ok (Instant.tryParseAt at s)
        | _ -> refuse RefusalClass.ShapeInvalid at "an instant is a string"

    /// Refuses (`token-invalid`) a token that contains one of the separators joined around it (§3.5),
    /// unless the fact is being read from data at rest.
    let private noSeparator (ctx: Ctx) (separators: string list) (at: string) (s: string) =
        for sep in separators do
            if not ctx.StoredTokens && s.Contains sep then
                refuse RefusalClass.TokenInvalid at (sprintf "'%s' contains '%s'" s sep)

    let private readSubject (ctx: Ctx) (v: JsonValue) (at: string) : SubjectRef =
        let m = members ctx v at [ "hierarchy"; "path" ]
        let hierarchy = str (get m "hierarchy") (at + ".hierarchy") true
        noSeparator ctx [ "/"; Fact.LineageSeparator ] (at + ".hierarchy") hierarchy

        let path =
            arr (get m "path") (at + ".path")
            |> List.mapi (fun i p ->
                let where = sprintf "%s.path[%d]" at i
                let s = str p where (not ctx.StoredTokens)
                noSeparator ctx [ ">"; Fact.LineageSeparator ] where s
                s)

        { Hierarchy = hierarchy; Path = path }

    let private readValue (ctx: Ctx) (v: JsonValue) (at: string) : FactValue =
        match kindOf v at [ "scalar"; "interval"; "series"; "distribution"; "categorical"; "absent" ] with
        | "scalar" ->
            let m = members ctx v at [ "kind"; "value" ]
            Scalar(decimal' (get m "value") (at + ".value"))
        | "interval" ->
            let m = members ctx v at [ "kind"; "low"; "high" ]
            let lo = decimal' (get m "low") (at + ".low")
            let hi = decimal' (get m "high") (at + ".high")

            if DecimalText.compare lo hi > 0 then
                refuse RefusalClass.IntervalInverted at (sprintf "low %s exceeds high %s" lo.Text hi.Text)

            Interval(lo, hi)
        | "series" ->
            let m = members ctx v at [ "kind"; "address"; "locator" ]
            let text = str (get m "address") (at + ".address") true

            match SeriesAddress.tryParse text with
            | Some address -> Series(address, optStr (get m "locator") (at + ".locator") true)
            | None ->
                refuse
                    RefusalClass.ShapeInvalid
                    (at + ".address")
                    (sprintf "'%s' is in a content-hash form but is not a sha256 content address" text)
        | "distribution" ->
            let m = members ctx v at [ "kind"; "buckets" ]
            let buckets = obj (get m "buckets") (at + ".buckets")

            if List.isEmpty buckets then
                refuse RefusalClass.ShapeInvalid (at + ".buckets") "a distribution has at least one bucket"

            checkMapOrder ctx (at + ".buckets") buckets

            buckets
            |> List.map (fun (k, x) ->
                let key = str (JString k) (at + ".buckets key") true

                if not ctx.StoredTokens && (key.Contains "=" || key.Contains ";") then
                    refuse RefusalClass.TokenInvalid (at + ".buckets") (sprintf "key '%s' contains '=' or ';'" key)

                key, decimal' x (at + ".buckets." + key))
            |> Map.ofList
            |> Distribution
        | "categorical" ->
            let m = members ctx v at [ "kind"; "value" ]
            Categorical(str (get m "value") (at + ".value") true)
        | _ ->
            let m = members ctx v at [ "kind"; "reason" ]
            Absent(str (get m "reason") (at + ".reason") true)

    let private readPeriod (ctx: Ctx) (v: JsonValue) (at: string) : TemporalExtent =
        let m = members ctx v at [ "from"; "to"; "label" ]
        let from = instant (get m "from") (at + ".from")
        let to' = instant (get m "to") (at + ".to")

        if from > to' then
            refuse
                RefusalClass.PeriodInverted
                at
                (sprintf "from %s is after to %s" (Instant.toWire from) (Instant.toWire to'))

        {
            From = from
            To = to'
            Label = optStr (get m "label") (at + ".label") true
        }

    let private readMethod (ctx: Ctx) (v: JsonValue) (at: string) : MethodRef =
        match kindOf v at [ "computed"; "humanAsserted"; "imported" ] with
        | "computed" ->
            let m = members ctx v at [ "kind"; "operation"; "version"; "paramHash" ]
            let operation = str (get m "operation") (at + ".operation") true
            let version = str (get m "version") (at + ".version") true

            for name, s in [ "operation", operation; "version", version ] do
                if not ctx.StoredTokens && s.Contains ":" then
                    refuse RefusalClass.TokenInvalid (at + "." + name) (sprintf "'%s' contains ':'" s)

            Computed(operation, version, str (get m "paramHash") (at + ".paramHash") false)
        | "humanAsserted" ->
            let m = members ctx v at [ "kind"; "principal" ]
            HumanAsserted(str (get m "principal") (at + ".principal") true)
        | _ ->
            let m = members ctx v at [ "kind"; "certificate" ]
            Imported(str (get m "certificate") (at + ".certificate") true)

    let private readEvidence (ctx: Ctx) (v: JsonValue) (at: string) : Evidence =
        let m = members ctx v at [ "resultRef"; "inputHashes"; "triggerRef" ]

        {
            ResultRef = optStr (get m "resultRef") (at + ".resultRef") true
            InputHashes =
                arr (get m "inputHashes") (at + ".inputHashes")
                |> List.mapi (fun i h -> str h (sprintf "%s.inputHashes[%d]" at i) true)
            TriggerRef = optStr (get m "triggerRef") (at + ".triggerRef") true
        }

    let private readConfidence (ctx: Ctx) (v: JsonValue) (at: string) : Confidence option =
        match v with
        | JNull -> None
        | _ ->
            let m = members ctx v at [ "value"; "basis" ]

            Some {
                Value = decimal' (get m "value") (at + ".value")
                Basis = optStr (get m "basis") (at + ".basis") true
            }

    let private readDisclosure (ctx: Ctx) (v: JsonValue) (at: string) : Disclosure =
        match kindOf v at [ "surfaceable"; "internal"; "restricted" ] with
        | "restricted" ->
            let m = members ctx v at [ "kind"; "policy" ]
            Restricted(str (get m "policy") (at + ".policy") true)
        | k ->
            members ctx v at [ "kind" ] |> ignore
            if k = "internal" then Internal else Surfaceable

    let private factMembers = [
        "kind"
        "wireVersion"
        "id"
        "subject"
        "metric"
        "value"
        "period"
        "asOf"
        "method"
        "evidence"
        "confidence"
        "supersedes"
        "disclosure"
    ]

    let private readFactRecord (ctx: Ctx) (v: JsonValue) (at: string) : Fact =
        obj v at |> ignore
        head v at "fact"
        let m = members ctx v at factMembers
        let id = str (get m "id") (at + ".id") false

        if not (TextRules.isFactId id) then
            refuse RefusalClass.ShapeInvalid (at + ".id") (sprintf "'%s' is not 64 lower-case hex digits" id)

        let subject = readSubject ctx (get m "subject") (at + ".subject")
        let metric = str (get m "metric") (at + ".metric") true
        noSeparator ctx [ Fact.LineageSeparator ] (at + ".metric") metric
        let value = readValue ctx (get m "value") (at + ".value")
        let period = readPeriod ctx (get m "period") (at + ".period")
        let asOf = instant (get m "asOf") (at + ".asOf")
        let method = readMethod ctx (get m "method") (at + ".method")
        let evidence = readEvidence ctx (get m "evidence") (at + ".evidence")
        let confidence = readConfidence ctx (get m "confidence") (at + ".confidence")
        let supersedes = optStr (get m "supersedes") (at + ".supersedes") false
        let disclosure = readDisclosure ctx (get m "disclosure") (at + ".disclosure")

        match supersedes with
        | Some s when not (TextRules.isFactId s) ->
            refuse RefusalClass.ShapeInvalid (at + ".supersedes") (sprintf "'%s' is not a fact id" s)
        | _ -> ()

        let fact = {
            FactId = id
            Subject = subject
            Metric = MetricRef metric
            Value = value
            Period = period
            AsOf = asOf
            Method = method
            Evidence = evidence
            Confidence = confidence
            Supersedes = supersedes
            Disclosure = disclosure
        }

        let computed = Fact.computeFor fact

        if computed <> id then
            refuse RefusalClass.FactIdMismatch (at + ".id") (sprintf "states %s, the frame gives %s" id computed)

        fact

    // ── §11 modelled facts ───────────────────────────────────────────────────────────────────────

    let private decZero = DecimalText.parse "0"
    let private decOne = DecimalText.parse "1"

    let private readModelToken (v: JsonValue) (at: string) : string =
        let s = str v at true

        if s.Contains Fact.LineageSeparator then
            refuse RefusalClass.TokenInvalid at (sprintf "'%s' contains '%s'" s Fact.LineageSeparator)

        s

    let private readContentAddress (v: JsonValue) (at: string) : string =
        let s = str v at true

        if not (TextRules.isContentAddress s) then
            refuse RefusalClass.ShapeInvalid at (sprintf "'%s' is not a sha256 content address" s)

        s

    let private readModelProvenance (ctx: Ctx) (v: JsonValue) (at: string) : ModelProvenance =
        let m =
            members ctx v at [
                "modelId"
                "modelVersion"
                "specHash"
                "datasetVintageHash"
                "providerId"
                "runMode"
            ]

        let modelId = readModelToken (get m "modelId") (at + ".modelId")
        let modelVersion = readModelToken (get m "modelVersion") (at + ".modelVersion")
        let specHash = readContentAddress (get m "specHash") (at + ".specHash")

        let datasetVintageHash =
            readContentAddress (get m "datasetVintageHash") (at + ".datasetVintageHash")

        let providerId = readModelToken (get m "providerId") (at + ".providerId")
        let runModeText = str (get m "runMode") (at + ".runMode") false

        let runMode =
            match ModelRunMode.tryParse runModeText with
            | Some mode -> mode
            | None -> refuse RefusalClass.ShapeInvalid (at + ".runMode") (sprintf "'%s'" runModeText)

        {
            ModelId = modelId
            ModelVersion = modelVersion
            SpecHash = specHash
            DatasetVintageHash = datasetVintageHash
            ProviderId = providerId
            RunMode = runMode
        }

    let private readModelUncertainty (ctx: Ctx) (v: JsonValue) (at: string) : ModelUncertainty option =
        match v with
        | JNull -> None
        | _ ->
            let m =
                members ctx v at [
                    "standardError"
                    "lower"
                    "upper"
                    "confidenceLevel"
                    "distributionSummary"
                    "method"
                ]

            let standardError =
                match get m "standardError" with
                | JNull -> None
                | x ->
                    let se = decimal' x (at + ".standardError")

                    if DecimalText.isNegative se then
                        refuse RefusalClass.DecimalInvalid (at + ".standardError") "must not be negative"

                    Some se

            let lower =
                match get m "lower" with
                | JNull -> None
                | x -> Some(decimal' x (at + ".lower"))

            let upper =
                match get m "upper" with
                | JNull -> None
                | x -> Some(decimal' x (at + ".upper"))

            let confidenceLevel =
                match get m "confidenceLevel" with
                | JNull -> None
                | x ->
                    let cl = decimal' x (at + ".confidenceLevel")

                    if DecimalText.compare cl decZero <= 0 || DecimalText.compare cl decOne >= 0 then
                        refuse
                            RefusalClass.DecimalInvalid
                            (at + ".confidenceLevel")
                            (sprintf "'%s' must be strictly between 0 and 1" cl.Text)

                    Some cl

            let distributionSummary =
                match get m "distributionSummary" with
                | JNull -> None
                | x ->
                    let entries = obj x (at + ".distributionSummary")

                    if List.isEmpty entries then
                        refuse RefusalClass.ShapeInvalid (at + ".distributionSummary") "must have at least one entry"

                    checkMapOrder ctx (at + ".distributionSummary") entries

                    entries
                    |> List.map (fun (k, jv) ->
                        let key = str (JString k) (at + ".distributionSummary key") true

                        if key.Contains "=" || key.Contains ";" then
                            refuse
                                RefusalClass.TokenInvalid
                                (at + ".distributionSummary")
                                (sprintf "key '%s' contains '=' or ';'" key)

                        key, decimal' jv (at + ".distributionSummary." + key))
                    |> Map.ofList
                    |> Some

            let method = str (get m "method") (at + ".method") true

            match lower, upper with
            | Some _, None
            | None, Some _ ->
                refuse RefusalClass.ShapeInvalid at "lower and upper must either both be present or both be null"
            | Some lo, Some hi when DecimalText.compare lo hi > 0 ->
                refuse RefusalClass.IntervalInverted at (sprintf "lower %s exceeds upper %s" lo.Text hi.Text)
            | _ -> ()

            if confidenceLevel.IsSome && lower.IsNone then
                refuse RefusalClass.ShapeInvalid (at + ".confidenceLevel") "requires lower and upper bounds"

            Some {
                StandardError = standardError
                Lower = lower
                Upper = upper
                ConfidenceLevel = confidenceLevel
                DistributionSummary = distributionSummary
                Method = method
            }

    let private modelledFactMembers = [
        "kind"
        "wireVersion"
        "id"
        "subject"
        "metric"
        "value"
        "period"
        "asOf"
        "model"
        "uncertainty"
        "evidence"
        "disclosure"
    ]

    let private readModelledFact (ctx: Ctx) (v: JsonValue) (at: string) : ModelledFact =
        obj v at |> ignore
        head v at ModelledFact.IdLabel
        let m = members ctx v at modelledFactMembers
        let id = str (get m "id") (at + ".id") false

        if not (TextRules.isFactId id) then
            refuse RefusalClass.ShapeInvalid (at + ".id") (sprintf "'%s' is not 64 lower-case hex digits" id)

        let subject = readSubject ctx (get m "subject") (at + ".subject")
        let metric = str (get m "metric") (at + ".metric") true
        noSeparator ctx [ Fact.LineageSeparator ] (at + ".metric") metric
        let value = readValue ctx (get m "value") (at + ".value")
        let period = readPeriod ctx (get m "period") (at + ".period")
        let asOf = instant (get m "asOf") (at + ".asOf")
        let model = readModelProvenance ctx (get m "model") (at + ".model")

        let uncertainty =
            readModelUncertainty ctx (get m "uncertainty") (at + ".uncertainty")

        let evidence = readEvidence ctx (get m "evidence") (at + ".evidence")
        let disclosure = readDisclosure ctx (get m "disclosure") (at + ".disclosure")

        let mf = {
            ModelledFactId = id
            Subject = subject
            Metric = MetricRef metric
            Value = value
            Period = period
            AsOf = asOf
            Model = model
            Uncertainty = uncertainty
            Evidence = evidence
            Disclosure = disclosure
        }

        let computed = ModelledFact.computeFor mf

        if computed <> id then
            refuse RefusalClass.FactIdMismatch (at + ".id") (sprintf "states %s, the frame gives %s" id computed)

        mf

    let private readStaleness (ctx: Ctx) (v: JsonValue) (at: string) : StalenessPolicy =
        match kindOf v at [ "freshFor"; "untilSuperseded"; "untilUpstreamChange" ] with
        | "freshFor" ->
            let m = members ctx v at [ "kind"; "windowSeconds" ]
            FreshFor(int (int' (get m "windowSeconds") (at + ".windowSeconds") 1L 2147483647L))
        | k ->
            members ctx v at [ "kind" ] |> ignore

            if k = "untilSuperseded" then
                UntilSuperseded
            else
                UntilUpstreamChange

    let private readDefinitionId (v: JsonValue) (at: string) : string =
        let id = str v at true

        if not (TextRules.isDefinitionId id) then
            refuse RefusalClass.TokenInvalid at (sprintf "'%s' is not a definition id" id)

        id

    let private metricMembers = [
        "kind"
        "wireVersion"
        "id"
        "name"
        "unit"
        "dimensionality"
        "direction"
        "displayFormat"
        "staleness"
        "producingOperation"
        "canonicalMethod"
        "rollUp"
        "context"
    ]

    let private readMetricDefinition (ctx: Ctx) (v: JsonValue) (at: string) : MetricDefinition =
        obj v at |> ignore
        head v at "metricDefinition"
        let m = members ctx v at metricMembers
        let id = readDefinitionId (get m "id") (at + ".id")
        let name = str (get m "name") (at + ".name") true
        let unitText = str (get m "unit") (at + ".unit") false
        let dimensionality = str (get m "dimensionality") (at + ".dimensionality") true
        let directionText = str (get m "direction") (at + ".direction") false

        let producingOperation =
            optStr (get m "producingOperation") (at + ".producingOperation") true

        let canonicalMethod =
            optStr (get m "canonicalMethod") (at + ".canonicalMethod") true

        let context = optStr (get m "context") (at + ".context") true

        let direction =
            match directionText with
            | "higherIsBetter" -> HigherIsBetter
            | "lowerIsBetter" -> LowerIsBetter
            | "neutral" -> Neutral
            | d -> refuse RefusalClass.ShapeInvalid (at + ".direction") (sprintf "'%s'" d)

        let unit = ok (MetricUnit.tryParseAt (at + ".unit") unitText)
        let fmtAt = at + ".displayFormat"

        let fm =
            members ctx (get m "displayFormat") fmtAt [ "style"; "fractionDigits"; "grouping" ]

        let style =
            match str (get fm "style") (fmtAt + ".style") false with
            | "verbatim" -> Verbatim
            | "number" -> Number
            | "percent" -> Percent
            | "currency" -> Currency
            | s -> refuse RefusalClass.ShapeInvalid (fmtAt + ".style") (sprintf "'%s'" s)

        let fractionDigits =
            match get fm "fractionDigits" with
            | JNull -> None
            | x -> Some(int (int' x (fmtAt + ".fractionDigits") 0L 28L))

        let format = {
            Style = style
            FractionDigits = fractionDigits
            Grouping = bool' (get fm "grouping") (fmtAt + ".grouping")
        }

        ok (DisplayFormat.checkAt fmtAt unit format)
        let staleness = readStaleness ctx (get m "staleness") (at + ".staleness")

        let rollUp =
            match get m "rollUp" with
            | JNull -> None
            | r ->
                match kindOf r (at + ".rollUp") [ "additive"; "nonAdditive" ] with
                | "additive" ->
                    let rm = members ctx r (at + ".rollUp") [ "kind"; "tolerance" ]
                    let t = decimal' (get rm "tolerance") (at + ".rollUp.tolerance")

                    if DecimalText.isNegative t then
                        refuse RefusalClass.DecimalInvalid (at + ".rollUp.tolerance") "a tolerance is not negative"

                    Some(Additive t)
                | _ ->
                    members ctx r (at + ".rollUp") [ "kind" ] |> ignore
                    Some NonAdditive

        {
            Id = id
            Name = name
            Unit = unit
            Dimensionality = dimensionality
            Direction = direction
            DisplayFormat = format
            Staleness = staleness
            ProducingOperation = producingOperation
            CanonicalMethod = canonicalMethod
            RollUp = rollUp
            Context = context
            RecomputePolicy = None
        }

    let private readSubjectDefinition (ctx: Ctx) (v: JsonValue) (at: string) : SubjectDefinition =
        obj v at |> ignore
        head v at "subjectDefinition"

        let m =
            members ctx v at [ "kind"; "wireVersion"; "id"; "name"; "levels"; "calendar" ]

        let levels =
            arr (get m "levels") (at + ".levels")
            |> List.mapi (fun i l -> str l (sprintf "%s.levels[%d]" at i) true)

        if List.isEmpty levels then
            refuse RefusalClass.ShapeInvalid (at + ".levels") "a hierarchy has at least one level"

        {
            Id = readDefinitionId (get m "id") (at + ".id")
            Name = str (get m "name") (at + ".name") true
            Levels = levels
            Calendar = optStr (get m "calendar") (at + ".calendar") true
        }

    let private readRegistry
        (ctx: Ctx)
        (v: JsonValue)
        (at: string)
        (kind: string)
        (memberName: string)
        (readOne: Ctx -> JsonValue -> string -> 'T)
        (idOf: 'T -> string)
        : 'T list =
        obj v at |> ignore
        head v at kind
        let m = members ctx v at [ "kind"; "wireVersion"; memberName ]

        let items =
            arr (get m memberName) (at + "." + memberName)
            |> List.mapi (fun i x -> readOne ctx x (sprintf "%s.%s[%d]" at memberName i))

        items
        |> List.pairwise
        |> List.iter (fun (a, b) ->
            if Ordinal.compare (idOf a) (idOf b) >= 0 then
                refuse
                    RefusalClass.RegistryUnordered
                    (at + "." + memberName)
                    (sprintf "'%s' then '%s': ids are unique and ascend ordinally" (idOf a) (idOf b)))

        items

    let private readHistory (ctx: Ctx) (v: JsonValue) (at: string) : Fact list =
        obj v at |> ignore
        head v at "factHistory"
        let m = members ctx v at [ "kind"; "wireVersion"; "facts" ]

        let facts =
            arr (get m "facts") (at + ".facts")
            |> List.mapi (fun i f -> readFactRecord ctx f (sprintf "%s.facts[%d]" at i))

        ok (History.checkAt at facts)
        facts

    // ── writing ──────────────────────────────────────────────────────────────────────────────────

    let private optString (s: string option) =
        match s with
        | Some v -> JString v
        | None -> JNull

    let private valueTree (value: FactValue) : JsonValue =
        match value with
        | Scalar d -> JObject [ "kind", JString "scalar"; "value", JString d.Text ]
        | Interval(lo, hi) -> JObject [ "kind", JString "interval"; "low", JString lo.Text; "high", JString hi.Text ]
        | Series(address, locator) ->
            JObject [
                "kind", JString "series"
                "address", JString address.Text
                "locator", optString locator
            ]
        | Distribution buckets ->
            JObject [
                "kind", JString "distribution"
                "buckets", JMap(buckets |> Map.toList |> List.map (fun (k, d) -> k, JString d.Text))
            ]
        | Categorical c -> JObject [ "kind", JString "categorical"; "value", JString c ]
        | Absent reason -> JObject [ "kind", JString "absent"; "reason", JString reason ]

    let private subjectTree (s: SubjectRef) : JsonValue =
        JObject [ "hierarchy", JString s.Hierarchy; "path", JArray(s.Path |> List.map JString) ]

    let private periodTree (p: TemporalExtent) : JsonValue =
        JObject [
            "from", JString(Instant.toWire p.From)
            "to", JString(Instant.toWire p.To)
            "label", optString p.Label
        ]

    let private evidenceTree (e: Evidence) : JsonValue =
        JObject [
            "resultRef", optString e.ResultRef
            "inputHashes", JArray(e.InputHashes |> List.map JString)
            "triggerRef", optString e.TriggerRef
        ]

    let private disclosureTree (d: Disclosure) : JsonValue =
        match d with
        | Surfaceable -> JObject [ "kind", JString "surfaceable" ]
        | Internal -> JObject [ "kind", JString "internal" ]
        | Restricted policy -> JObject [ "kind", JString "restricted"; "policy", JString policy ]

    let private factTree (f: Fact) : JsonValue =
        let value = valueTree f.Value

        let method =
            match f.Method with
            | Computed(op, version, paramHash) ->
                JObject [
                    "kind", JString "computed"
                    "operation", JString op
                    "version", JString version
                    "paramHash", JString paramHash
                ]
            | HumanAsserted principal -> JObject [ "kind", JString "humanAsserted"; "principal", JString principal ]
            | Imported certificate -> JObject [ "kind", JString "imported"; "certificate", JString certificate ]

        JObject [
            "kind", JString "fact"
            "wireVersion", JNumber(string WireVersion)
            "id", JString f.FactId
            "subject", subjectTree f.Subject
            "metric", JString f.Metric.Value
            "value", value
            "period", periodTree f.Period
            "asOf", JString(Instant.toWire f.AsOf)
            "method", method
            "evidence", evidenceTree f.Evidence
            "confidence",
            (match f.Confidence with
             | None -> JNull
             | Some c -> JObject [ "value", JString c.Value.Text; "basis", optString c.Basis ])
            "supersedes", optString f.Supersedes
            "disclosure", disclosureTree f.Disclosure
        ]

    let private optDecimal (d: DecimalText option) : JsonValue =
        match d with
        | Some v -> JString v.Text
        | None -> JNull

    let private modelProvenanceTree (p: ModelProvenance) : JsonValue =
        JObject [
            "modelId", JString p.ModelId
            "modelVersion", JString p.ModelVersion
            "specHash", JString p.SpecHash
            "datasetVintageHash", JString p.DatasetVintageHash
            "providerId", JString p.ProviderId
            "runMode", JString(ModelRunMode.code p.RunMode)
        ]

    let private modelUncertaintyTree (u: ModelUncertainty option) : JsonValue =
        match u with
        | None -> JNull
        | Some u ->
            JObject [
                "standardError", optDecimal u.StandardError
                "lower", optDecimal u.Lower
                "upper", optDecimal u.Upper
                "confidenceLevel", optDecimal u.ConfidenceLevel
                "distributionSummary",
                (match u.DistributionSummary with
                 | None -> JNull
                 | Some m -> JMap(m |> Map.toList |> List.map (fun (k, d) -> k, JString d.Text)))
                "method", JString u.Method
            ]

    let private modelledFactTree (mf: ModelledFact) : JsonValue =
        JObject [
            "kind", JString ModelledFact.IdLabel
            "wireVersion", JNumber(string WireVersion)
            "id", JString mf.ModelledFactId
            "subject", subjectTree mf.Subject
            "metric", JString mf.Metric.Value
            "value", valueTree mf.Value
            "period", periodTree mf.Period
            "asOf", JString(Instant.toWire mf.AsOf)
            "model", modelProvenanceTree mf.Model
            "uncertainty", modelUncertaintyTree mf.Uncertainty
            "evidence", evidenceTree mf.Evidence
            "disclosure", disclosureTree mf.Disclosure
        ]

    let private stalenessTree (s: StalenessPolicy) : JsonValue =
        match s with
        | FreshFor w -> JObject [ "kind", JString "freshFor"; "windowSeconds", JNumber(string w) ]
        | UntilSuperseded -> JObject [ "kind", JString "untilSuperseded" ]
        | UntilUpstreamChange -> JObject [ "kind", JString "untilUpstreamChange" ]

    let private metricDefinitionTree (d: MetricDefinition) : JsonValue =
        JObject [
            "kind", JString "metricDefinition"
            "wireVersion", JNumber(string WireVersion)
            "id", JString d.Id
            "name", JString d.Name
            "unit", JString(MetricUnit.text d.Unit)
            "dimensionality", JString d.Dimensionality
            "direction",
            JString(
                match d.Direction with
                | HigherIsBetter -> "higherIsBetter"
                | LowerIsBetter -> "lowerIsBetter"
                | Neutral -> "neutral"
            )
            "displayFormat",
            JObject [
                "style",
                JString(
                    match d.DisplayFormat.Style with
                    | Verbatim -> "verbatim"
                    | Number -> "number"
                    | Percent -> "percent"
                    | Currency -> "currency"
                )
                "fractionDigits",
                (match d.DisplayFormat.FractionDigits with
                 | Some n -> JNumber(string n)
                 | None -> JNull)
                "grouping", JBool d.DisplayFormat.Grouping
            ]
            "staleness", stalenessTree d.Staleness
            "producingOperation", optString d.ProducingOperation
            "canonicalMethod", optString d.CanonicalMethod
            "rollUp",
            (match d.RollUp with
             | None -> JNull
             | Some(Additive t) -> JObject [ "kind", JString "additive"; "tolerance", JString t.Text ]
             | Some NonAdditive -> JObject [ "kind", JString "nonAdditive" ])
            "context", optString d.Context
        ]

    let private subjectDefinitionTree (d: SubjectDefinition) : JsonValue =
        JObject [
            "kind", JString "subjectDefinition"
            "wireVersion", JNumber(string WireVersion)
            "id", JString d.Id
            "name", JString d.Name
            "levels", JArray(d.Levels |> List.map JString)
            "calendar", optString d.Calendar
        ]

    let private historyTree (facts: Fact list) : JsonValue =
        JObject [
            "kind", JString "factHistory"
            "wireVersion", JNumber(string WireVersion)
            "facts", JArray(facts |> List.map factTree)
        ]

    let private documentTree (doc: FactDocument) : JsonValue =
        match doc with
        | FactDocument f -> factTree f
        | ModelledFactDocument mf -> modelledFactTree mf
        | MetricDefinitionDocument d -> metricDefinitionTree d
        | SubjectDefinitionDocument d -> subjectDefinitionTree d
        | MetricRegistryDocument ds ->
            JObject [
                "kind", JString "metricRegistry"
                "wireVersion", JNumber(string WireVersion)
                "metrics", JArray(ds |> List.map metricDefinitionTree)
            ]
        | SubjectRegistryDocument ds ->
            JObject [
                "kind", JString "subjectRegistry"
                "wireVersion", JNumber(string WireVersion)
                "subjects", JArray(ds |> List.map subjectDefinitionTree)
            ]
        | FactHistoryDocument facts -> historyTree facts
        | AsOfViewDocument v ->
            JObject [
                "kind", JString "asOfView"
                "wireVersion", JNumber(string WireVersion)
                "at", JString(Instant.toWire v.At)
                "history", historyTree v.History
                "visible", JArray(v.Visible |> List.map JString)
            ]
        | FactStatusDocument s ->
            JObject [
                "kind", JString "factStatus"
                "wireVersion", JNumber(string WireVersion)
                "fact", factTree s.Fact
                "staleness", stalenessTree s.Staleness
                "current", JBool s.Current
                "at", JString(Instant.toWire s.At)
                "forecast", JBool s.Forecast
                "fresh", JBool s.Fresh
            ]
        | RenderedValueDocument r ->
            JObject [
                "kind", JString "renderedValue"
                "wireVersion", JNumber(string WireVersion)
                "rule", JNumber(string r.Rule)
                "metric",
                (match r.Metric with
                 | Some m -> metricDefinitionTree m
                 | None -> JNull)
                "value", valueTree r.Value
                "text", JString r.Text
            ]

    /// The canonical encoding of `doc` (§3), unchecked: a document built in code is written as it
    /// is. `write` is the checked form.
    let encode (doc: FactDocument) : string = Json.write (documentTree doc)

    // ── the document reader ──────────────────────────────────────────────────────────────────────

    let private documentKinds = [
        "fact"
        "modelled-fact"
        "metricDefinition"
        "subjectDefinition"
        "metricRegistry"
        "subjectRegistry"
        "factHistory"
        "asOfView"
        "factStatus"
        "renderedValue"
    ]

    let private readParsed (expectedKind: string option) (text: string) (raw: JsonValue) : ReadDocument =
        let ctx = Ctx(false)

        let allowedKinds =
            match expectedKind with
            | Some k -> [ k ]
            | None -> documentKinds

        let doc =
            match kindOf raw "$" allowedKinds with
            | "fact" -> FactDocument(readFactRecord ctx raw "$")
            | "modelled-fact" -> ModelledFactDocument(readModelledFact ctx raw "$")
            | "metricDefinition" -> MetricDefinitionDocument(readMetricDefinition ctx raw "$")
            | "subjectDefinition" -> SubjectDefinitionDocument(readSubjectDefinition ctx raw "$")
            | "metricRegistry" ->
                MetricRegistryDocument(
                    readRegistry ctx raw "$" "metricRegistry" "metrics" readMetricDefinition (fun d -> d.Id)
                )
            | "subjectRegistry" ->
                SubjectRegistryDocument(
                    readRegistry ctx raw "$" "subjectRegistry" "subjects" readSubjectDefinition (fun d -> d.Id)
                )
            | "factHistory" -> FactHistoryDocument(readHistory ctx raw "$")
            | "asOfView" ->
                head raw "$" "asOfView"
                let m = members ctx raw "$" [ "kind"; "wireVersion"; "at"; "history"; "visible" ]
                let at = instant (get m "at") "$.at"
                let history = readHistory ctx (get m "history") "$.history"

                let visible =
                    arr (get m "visible") "$.visible"
                    |> List.mapi (fun i x -> str x (sprintf "$.visible[%d]" i) false)

                let derived = History.visibleAt history at

                if derived <> visible then
                    refuse
                        RefusalClass.ViewMismatch
                        "$.visible"
                        (sprintf
                            "states [%s], the history gives [%s] at %s"
                            (String.concat ", " visible)
                            (String.concat ", " derived)
                            (Instant.toWire at))

                AsOfViewDocument {
                    At = at
                    History = history
                    Visible = visible
                }
            | "renderedValue" ->
                head raw "$" "renderedValue"

                let m =
                    members ctx raw "$" [ "kind"; "wireVersion"; "rule"; "metric"; "value"; "text" ]

                let rule = int (int' (get m "rule") "$.rule" -2147483648L 2147483647L)

                if rule <> FactRendering.Rule then
                    refuse RefusalClass.VersionUnsupported "$.rule" (sprintf "rendering rule %d" rule)

                let metric =
                    match get m "metric" with
                    | JNull -> None
                    | x -> Some(readMetricDefinition ctx x "$.metric")

                let value = readValue ctx (get m "value") "$.value"
                let text' = str (get m "text") "$.text" false
                let derived = FactRendering.renderFor metric value

                if text' <> derived then
                    refuse
                        RefusalClass.RenderingMismatch
                        "$.text"
                        (sprintf "states '%s', rule %d gives '%s'" text' rule derived)

                RenderedValueDocument {
                    Rule = rule
                    Metric = metric
                    Value = value
                    Text = text'
                }
            | _ ->
                head raw "$" "factStatus"

                let m =
                    members ctx raw "$" [
                        "kind"
                        "wireVersion"
                        "fact"
                        "staleness"
                        "current"
                        "at"
                        "forecast"
                        "fresh"
                    ]

                let fact = readFactRecord ctx (get m "fact") "$.fact"
                let staleness = readStaleness ctx (get m "staleness") "$.staleness"
                let current = bool' (get m "current") "$.current"
                let at = instant (get m "at") "$.at"
                let forecast = bool' (get m "forecast") "$.forecast"
                let fresh = bool' (get m "fresh") "$.fresh"

                if forecast <> Fact.isForecast fact then
                    refuse
                        RefusalClass.StatusMismatch
                        "$.forecast"
                        (sprintf "states %b, the fact gives %b" forecast (Fact.isForecast fact))

                let derivedFresh = Freshness.isFresh staleness fact current at

                if fresh <> derivedFresh then
                    refuse
                        RefusalClass.StatusMismatch
                        "$.fresh"
                        (sprintf "states %b, the policy gives %b" fresh derivedFresh)

                FactStatusDocument {
                    Fact = fact
                    Staleness = staleness
                    Current = current
                    At = at
                    Forecast = forecast
                    Fresh = fresh
                }

        match ctx.NonCanonical with
        | Some(at, msg) -> refuse RefusalClass.NotCanonical at msg
        | None -> ()

        if ctx.Unknown.Count = 0 && encode doc <> text then
            refuse RefusalClass.NotCanonical "$" "the bytes are not the canonical encoding of the document they read as"

        {
            Document = doc
            UnknownMembers = List.ofSeq ctx.Unknown
        }

    let private readTextAs (expectedKind: string option) (text: string) : Result<ReadDocument, Refusal> =
        try
            if isNull text then
                refuse RefusalClass.ShapeInvalid "$" "expected a document"

            if text.Length > 0 && text[0] = '\uFEFF' then
                refuse RefusalClass.NotCanonical "$" "a byte-order mark"

            match Json.parse text with
            | Error why -> refuse RefusalClass.ShapeInvalid "$" ("not JSON: " + why)
            | Ok raw -> Ok(readParsed expectedKind text raw)
        with Refused r ->
            Error r

    let private readBytesAs (expectedKind: string option) (bytes: byte[]) : Result<ReadDocument, Refusal> =
        if isNull bytes then
            Error(Refusal.make RefusalClass.ShapeInvalid "$" "expected bytes")
        elif bytes.Length >= 3 && bytes[0] = 0xEFuy && bytes[1] = 0xBBuy && bytes[2] = 0xBFuy then
            Error(Refusal.make RefusalClass.NotCanonical "$" "a byte-order mark")
        else
            match Json.decodeUtf8 bytes with
            | None -> Error(Refusal.make RefusalClass.NotCanonical "$" "the bytes are not UTF-8")
            | Some text -> readTextAs expectedKind text

    /// Reads a document's text, applying every rule and law a reader applies, or refuses it for one
    /// named class.
    let readText (text: string) : Result<ReadDocument, Refusal> = readTextAs None text

    /// Reads a document's bytes (UTF-8, no byte-order mark), or refuses it.
    let read (bytes: byte[]) : Result<ReadDocument, Refusal> = readBytesAs None bytes

    /// The canonical text of `doc`, checked: the text is read back under every rule a reader
    /// applies, so what this writes is what a conformant reader accepts. A fact with a stale id, a
    /// history that breaks a law, or a definition outside its grammar is refused here, at the writer.
    let write (doc: FactDocument) : Result<string, Refusal> =
        let text = encode doc

        match readText text with
        | Ok _ -> Ok text
        | Error r -> Error r

    /// `write`, as UTF-8 bytes.
    let writeBytes (doc: FactDocument) : Result<byte[], Refusal> = write doc |> Result.map Json.utf8Bytes

    /// The UTF-8 bytes of document text.
    let utf8 (text: string) : byte[] = Json.utf8Bytes text

    /// The definition digest (§7.5) of a definition or registry document's canonical bytes:
    /// `sha256:` and 64 lower-case hex digits.
    let definitionDigest (bytes: byte[]) : string =
        "sha256:" + TextRules.sha256HexOfBytes bytes

    /// The definition digest of a metric definition: two hosts agree on a metric exactly when their
    /// definitions of its id have one digest.
    let metricDigest (d: MetricDefinition) : Result<string, Refusal> =
        writeBytes (MetricDefinitionDocument d) |> Result.map definitionDigest

    /// The definition digest of a subject definition.
    let subjectDigest (d: SubjectDefinition) : Result<string, Refusal> =
        writeBytes (SubjectDefinitionDocument d) |> Result.map definitionDigest

    /// Reads one observed fact document from text. Any other document kind (including
    /// `"modelled-fact"`) is refused with `RefusalClass.KindUnknown` (§11.6).
    let readFactText (text: string) : Result<Fact, Refusal> =
        match readTextAs (Some Fact.IdLabel) text with
        | Ok { Document = FactDocument f } -> Ok f
        | Ok _ -> Error(Refusal.make RefusalClass.KindUnknown "$.kind" "expected 'fact'")
        | Error r -> Error r

    /// Reads one observed fact document from UTF-8 bytes (no byte-order mark). Any other document
    /// kind (including `"modelled-fact"`) is refused with `RefusalClass.KindUnknown` (§11.6).
    let readFact (bytes: byte[]) : Result<Fact, Refusal> =
        match readBytesAs (Some Fact.IdLabel) bytes with
        | Ok { Document = FactDocument f } -> Ok f
        | Ok _ -> Error(Refusal.make RefusalClass.KindUnknown "$.kind" "expected 'fact'")
        | Error r -> Error r

    /// The canonical text of one fact, checked.
    let writeFact (f: Fact) : Result<string, Refusal> = write (FactDocument f)

    let internal readModelledFactText (text: string) : Result<ModelledFact, Refusal> =
        match readTextAs (Some ModelledFact.IdLabel) text with
        | Ok { Document = ModelledFactDocument mf } -> Ok mf
        | Ok _ -> Error(Refusal.make RefusalClass.KindUnknown "$.kind" "expected 'modelled-fact'")
        | Error r -> Error r

    let internal readModelledFactBytes (bytes: byte[]) : Result<ModelledFact, Refusal> =
        match readBytesAs (Some ModelledFact.IdLabel) bytes with
        | Ok { Document = ModelledFactDocument mf } -> Ok mf
        | Ok _ -> Error(Refusal.make RefusalClass.KindUnknown "$.kind" "expected 'modelled-fact'")
        | Error r -> Error r

    /// Checks a fact read from data at rest under every rule a reader applies to a fact, its id
    /// verified, except the token rules (§3.5, the legacy reader's tolerance): a hierarchy, path member,
    /// metric id, computed method or distribution key that a store already holds is read as it is.
    /// Writing such a fact is still refused, by `write`.
    let internal checkStored (f: Fact) : Result<Fact, Refusal> =
        try
            match Json.parse (encode (FactDocument f)) with
            | Error why -> refuse RefusalClass.ShapeInvalid "$" ("not JSON: " + why)
            | Ok raw -> Ok(readFactRecord (Ctx(true)) raw "$")
        with Refused r ->
            Error r

/// The canonical codec for `ModelledFact` documents (FACT_WIRE.md §11): reads only
/// `"modelled-fact"` documents (strictly refusing observed `"fact"` or any other document kind
/// with `RefusalClass.KindUnknown`) and writes canonical JSON verified against every specification
/// rule.
[<RequireQualifiedAccess>]
module ModelledFactWire =

    /// The document kind tag distinguishing a `ModelledFact` from an observed `Fact` (§11.1).
    [<Literal>]
    let DocumentKind = "modelled-fact"

    /// The wire version this codec reads and writes.
    [<Literal>]
    let WireVersion = 1

    /// The canonical encoding of `mf` (§3, §11), unchecked: a record built in code is written as it
    /// is. `write` is the checked form.
    let encode (mf: ModelledFact) : string =
        FactWire.encode (ModelledFactDocument mf)

    /// Reads one `ModelledFact` document from text, verifying every §11 rule and recomputing its
    /// id. Observed `Fact` documents and all other document kinds are refused with
    /// `RefusalClass.KindUnknown` (§11.6).
    let readText (text: string) : Result<ModelledFact, Refusal> = FactWire.readModelledFactText text

    /// Reads one `ModelledFact` document from UTF-8 bytes (no byte-order mark), verifying every §11
    /// rule and recomputing its id. Observed `Fact` documents and all other document kinds are
    /// refused with `RefusalClass.KindUnknown` (§11.6).
    let read (bytes: byte[]) : Result<ModelledFact, Refusal> = FactWire.readModelledFactBytes bytes

    /// The canonical JSON text of `mf`, checked: the text is read back under every rule a reader
    /// applies, so a mismatched id, invalid token, bad content address or invalid uncertainty is
    /// refused at the writer.
    let write (mf: ModelledFact) : Result<string, Refusal> =
        FactWire.write (ModelledFactDocument mf)

    /// `write`, as UTF-8 bytes.
    let writeBytes (mf: ModelledFact) : Result<byte[], Refusal> =
        FactWire.writeBytes (ModelledFactDocument mf)
