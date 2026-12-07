/// Shared pure-F# certification checks and .NET Expecto tests for `ModelledFact` (FACT_WIRE.md §11).
/// The check functions run on both .NET and Fable/Node; the Expecto `testList` runs on .NET.
module Fuaran.Facts.Tests.ModelledFactTests

open Fuaran.Facts
open Fuaran.Facts.Tests.Certify

let private d = DecimalText.parse
let private ts = Instant.parse

let private widget: SubjectRef = {
    Hierarchy = "product"
    Path = [ "acme"; "widget-x" ]
}

let private q2: TemporalExtent = {
    From = ts "2026-04-01T00:00:00Z"
    To = ts "2026-07-01T00:00:00Z"
    Label = Some "Q2-2026"
}

let private sampleInputs = [
    "sha256:1a682bcc89e6417f401d90a50051940f24f2d52cd06efd117ec522a9bbf0adaa"
    "sha256:24784b6201704fe16bf715429e781c2c6b0b8dfe138f68d3bd976eec0e72ad0c"
    "run:2026-07-02"
]

let private sampleModel: ModelProvenance = {
    ModelId = "elasticity-panel-v1"
    ModelVersion = "2026-q2-v1"
    SpecHash = "sha256:2819c99bbb8cea4dd3afb8006533f00a031407c3846a2efb41e13beeadf8ffbf"
    DatasetVintageHash = "sha256:8c55e2b2427d11ca6d9fc88f919739405e6ac8871ba3df89b70dbdf61095a10b"
    ProviderId = "ridge-ols"
    RunMode = Frozen
}

let private workedModelledFact: ModelledFact =
    ModelledFact.stamp {
        ModelledFactId = ""
        Subject = widget
        Metric = MetricRef "revenue"
        Value = Scalar(d "412000.00")
        Period = q2
        AsOf = ts "2026-07-02T06:00:00Z"
        Model = sampleModel
        Uncertainty = None
        Evidence = {
            ResultRef = None
            InputHashes = sampleInputs
            TriggerRef = None
        }
        Disclosure = Surfaceable
    }

let private observedCounterpart: Fact =
    let method =
        Computed("rollup", "2", "sha256:ffaf48da5032d34dffdd6cbd98f6190bfb534d309c233e434cfbf0c0b4314d51")

    let value = Scalar(d "412000.00")

    let evidence = {
        ResultRef = None
        InputHashes = sampleInputs
        TriggerRef = None
    }

    {
        FactId = Fact.compute widget (MetricRef "revenue") q2 method (Fact.effectiveInputHashes method evidence value)
        Subject = widget
        Metric = MetricRef "revenue"
        Value = value
        Period = q2
        AsOf = ts "2026-07-02T06:00:00Z"
        Method = method
        Evidence = evidence
        Confidence = None
        Supersedes = None
        Disclosure = Surfaceable
    }

let private checkRefused name (expected: RefusalClass) (r: Result<'T, Refusal>) : (string * string) option =
    match r with
    | Ok _ -> Some(name, sprintf "expected %s refusal, got Ok" (RefusalClass.code expected))
    | Error e when e.Class = expected -> None
    | Error e -> Some(name, sprintf "expected %s, got %s" (RefusalClass.code expected) (Refusal.describe e))

/// Pure F# checks run on both .NET and Fable/Node: worked example frame & id, round-trip
/// determinism, run modes, uncertainty validation, cross-type refusal, and JSON depth bound.
let unitFailures () : (string * string) list =
    let failures = ResizeArray<string * string>()

    let assertEqual name actual expected =
        if actual <> expected then
            failures.Add(name, sprintf "got %A, expected %A" actual expected)

    let addOpt = Option.iter failures.Add

    // §11.5 worked example: exact frame text and id, distinct from observed Fact over identical inputs.
    let expectedFrame =
        "13:modelled-fact21:product/acme>widget-x7:revenue58:2026-04-01T00:00:00.0000000Z..2026-07-01T00:00:00.0000000Z19:elasticity-panel-v110:2026-q2-v171:sha256:2819c99bbb8cea4dd3afb8006533f00a031407c3846a2efb41e13beeadf8ffbf71:sha256:8c55e2b2427d11ca6d9fc88f919739405e6ac8871ba3df89b70dbdf61095a10b9:ridge-ols6:frozen64:3cf77e4b262892289e7360569bd52f0552c753dffab76d7ce4e7797222bd3a5614:run:2026-07-0271:sha256:1a682bcc89e6417f401d90a50051940f24f2d52cd06efd117ec522a9bbf0adaa71:sha256:24784b6201704fe16bf715429e781c2c6b0b8dfe138f68d3bd976eec0e72ad0c"

    let fields =
        ModelledFact.identityFields
            workedModelledFact.Subject
            workedModelledFact.Metric
            workedModelledFact.Period
            workedModelledFact.Model
            workedModelledFact.Value
            workedModelledFact.Evidence.InputHashes

    assertEqual "worked-frame" (Frame.text fields) expectedFrame

    assertEqual
        "worked-id"
        workedModelledFact.ModelledFactId
        "97e4a6d4b4c6dd83cd764f9cc6642fe2432523b67020ca697e23c4e75bd0ac6a"

    assertEqual "id-label-distinct" (ModelledFact.IdLabel <> Fact.IdLabel) true

    assertEqual "cross-type-id-distinct" (workedModelledFact.ModelledFactId <> observedCounterpart.FactId) true

    // verifyId accepts matching id and refuses mismatched id with FactIdMismatch.
    match ModelledFact.verifyId workedModelledFact with
    | Ok _ -> ()
    | Error r -> failures.Add("verifyId-ok", Refusal.describe r)

    addOpt (
        checkRefused
            "verifyId-mismatch"
            RefusalClass.FactIdMismatch
            (ModelledFact.verifyId {
                workedModelledFact with
                    ModelledFactId = String.replicate 64 "0"
            })
    )

    // All four ModelRunMode cases round-trip deterministically and produce distinct ids.
    let modeIds =
        ModelRunMode.all
        |> List.map (fun mode ->
            let mf =
                ModelledFact.stamp {
                    workedModelledFact with
                        Model = { sampleModel with RunMode = mode }
                }

            assertEqual
                ("runMode-parse-" + ModelRunMode.code mode)
                (ModelRunMode.tryParse (ModelRunMode.code mode))
                (Some mode)

            match ModelledFactWire.writeBytes mf with
            | Error r ->
                failures.Add("roundtrip-write-" + ModelRunMode.code mode, Refusal.describe r)
                ""
            | Ok bytes ->
                match ModelledFactWire.read bytes with
                | Error r ->
                    failures.Add("roundtrip-read-" + ModelRunMode.code mode, Refusal.describe r)
                    ""
                | Ok roundTripped ->
                    assertEqual ("roundtrip-eq-" + ModelRunMode.code mode) roundTripped mf

                    match ModelledFactWire.writeBytes roundTripped with
                    | Ok bytes2 -> assertEqual ("roundtrip-bytes-" + ModelRunMode.code mode) bytes2 bytes
                    | Error r -> failures.Add("roundtrip-rewrite-" + ModelRunMode.code mode, Refusal.describe r)

                    mf.ModelledFactId)

    assertEqual "runMode-distinct-ids" (modeIds |> List.distinct |> List.length) 4

    // Outside-frame invariance: uncertainty, asOf, period label, evidence refs, disclosure leave id unchanged.
    let withUncertainty = {
        workedModelledFact with
            AsOf = ts "2026-07-05T12:30:00Z"
            Period = { q2 with Label = Some "FY26-Q2" }
            Uncertainty =
                Some {
                    StandardError = Some(d "1850.50")
                    Lower = Some(d "408373.02")
                    Upper = Some(d "415626.98")
                    ConfidenceLevel = Some(d "0.95")
                    DistributionSummary =
                        Some(Map.ofList [ "p95", d "415044.10"; "P05", d "408955.90"; "p50", d "412000.00" ])
                    Method = "bootstrap"
                }
            Evidence = {
                ResultRef = Some "run-result-42"
                InputHashes = List.rev sampleInputs
                TriggerRef = Some "schedule:quarterly"
            }
            Disclosure = Restricted "policy:internal-model"
    }

    assertEqual "outside-frame-id-same" (ModelledFact.computeFor withUncertainty) workedModelledFact.ModelledFactId

    match ModelledFactWire.write withUncertainty with
    | Error r -> failures.Add("uncertainty-write", Refusal.describe r)
    | Ok wire ->
        // Ordinal map order: "P05" (U+0050) before "p50" (U+0070) before "p95".
        let expectedSummary =
            "\"distributionSummary\":{\"P05\":\"408955.90\",\"p50\":\"412000.00\",\"p95\":\"415044.10\"}"

        if not (wire.Contains expectedSummary) then
            failures.Add("uncertainty-ordinal-order", "did not find ordinal distributionSummary in " + wire)

        match ModelledFactWire.readText wire with
        | Error r -> failures.Add("uncertainty-read", Refusal.describe r)
        | Ok readBack -> assertEqual "uncertainty-roundtrip" readBack withUncertainty

    // Decimal scale sensitivity inside ModelledFact valueHash (§3.3, §11.5).
    let scaleChanged =
        ModelledFact.stamp {
            workedModelledFact with
                Value = Scalar(d "412000.0")
        }

    assertEqual "scale-differs-id" (scaleChanged.ModelledFactId <> workedModelledFact.ModelledFactId) true

    // Cross-type refusal (§11.6): FactWire refuses ModelledFact; ModelledFactWire refuses Fact.
    match FactWire.writeFact observedCounterpart, ModelledFactWire.write workedModelledFact with
    | Ok factText, Ok mfText ->
        let factBytes = FactWire.utf8 factText
        let mfBytes = FactWire.utf8 mfText

        addOpt (checkRefused "mfWire-refuses-fact-text" RefusalClass.KindUnknown (ModelledFactWire.readText factText))
        addOpt (checkRefused "mfWire-refuses-fact-bytes" RefusalClass.KindUnknown (ModelledFactWire.read factBytes))
        addOpt (checkRefused "factWire-refuses-mf-text" RefusalClass.KindUnknown (FactWire.readFactText mfText))
        addOpt (checkRefused "factWire-refuses-mf-bytes" RefusalClass.KindUnknown (FactWire.readFact mfBytes))

        // Even a malformed document of the other kind is refused with KindUnknown (checked before body).
        let malformedFact = "{\"kind\":\"fact\",\"wireVersion\":1,\"id\":\"not-hex\"}"

        let malformedMf =
            "{\"kind\":\"modelled-fact\",\"wireVersion\":1,\"id\":\"not-hex\"}"

        addOpt (
            checkRefused
                "mfWire-refuses-malformed-fact"
                RefusalClass.KindUnknown
                (ModelledFactWire.readText malformedFact)
        )

        addOpt (
            checkRefused "factWire-refuses-malformed-mf" RefusalClass.KindUnknown (FactWire.readFactText malformedMf)
        )

        // Relabelled payloads fail structural member validation with ShapeInvalid.
        let relabelledAsMf =
            factText.Replace("\"kind\":\"fact\"", "\"kind\":\"modelled-fact\"")

        let relabelledAsFact =
            mfText.Replace("\"kind\":\"modelled-fact\"", "\"kind\":\"fact\"")

        addOpt (
            checkRefused "relabelled-fact-as-mf" RefusalClass.ShapeInvalid (ModelledFactWire.readText relabelledAsMf)
        )

        addOpt (checkRefused "relabelled-mf-as-fact" RefusalClass.ShapeInvalid (FactWire.readFactText relabelledAsFact))
    | Error r, _ -> failures.Add("fact-write", Refusal.describe r)
    | _, Error r -> failures.Add("mf-write", Refusal.describe r)

    // ModelProvenance & ModelUncertainty refusal rules.
    let badModel m =
        ModelledFact.stamp { workedModelledFact with Model = m }
        |> ModelledFactWire.write

    let badUnc u =
        {
            workedModelledFact with
                Uncertainty = Some u
        }
        |> ModelledFactWire.write

    let baseUnc: ModelUncertainty = {
        StandardError = None
        Lower = None
        Upper = None
        ConfidenceLevel = None
        DistributionSummary = None
        Method = "analytic"
    }

    addOpt (checkRefused "modelId-pipe" RefusalClass.TokenInvalid (badModel { sampleModel with ModelId = "a|b" }))

    addOpt (
        checkRefused
            "modelVersion-pipe"
            RefusalClass.TokenInvalid
            (badModel {
                sampleModel with
                    ModelVersion = "v|1"
            })
    )

    addOpt (checkRefused "providerId-pipe" RefusalClass.TokenInvalid (badModel { sampleModel with ProviderId = "p|1" }))

    addOpt (
        checkRefused
            "specHash-bad"
            RefusalClass.ShapeInvalid
            (badModel {
                sampleModel with
                    SpecHash = "sha1:abcd"
            })
    )

    addOpt (
        checkRefused
            "vintageHash-bad"
            RefusalClass.ShapeInvalid
            (badModel {
                sampleModel with
                    DatasetVintageHash = "sha256:ZZZZ"
            })
    )

    addOpt (
        checkRefused
            "unc-se-neg"
            RefusalClass.DecimalInvalid
            (badUnc {
                baseUnc with
                    StandardError = Some(d "-0.01")
            })
    )

    addOpt (checkRefused "unc-half-interval" RefusalClass.ShapeInvalid (badUnc { baseUnc with Lower = Some(d "1.0") }))

    addOpt (
        checkRefused
            "unc-interval-inverted"
            RefusalClass.IntervalInverted
            (badUnc {
                baseUnc with
                    Lower = Some(d "10.0")
                    Upper = Some(d "5.0")
            })
    )

    addOpt (
        checkRefused
            "unc-cl-zero"
            RefusalClass.DecimalInvalid
            (badUnc {
                baseUnc with
                    Lower = Some(d "1.0")
                    Upper = Some(d "2.0")
                    ConfidenceLevel = Some(d "0")
            })
    )

    addOpt (
        checkRefused
            "unc-cl-one"
            RefusalClass.DecimalInvalid
            (badUnc {
                baseUnc with
                    Lower = Some(d "1.0")
                    Upper = Some(d "2.0")
                    ConfidenceLevel = Some(d "1")
            })
    )

    addOpt (
        checkRefused
            "unc-cl-no-interval"
            RefusalClass.ShapeInvalid
            (badUnc {
                baseUnc with
                    ConfidenceLevel = Some(d "0.95")
            })
    )

    addOpt (
        checkRefused
            "unc-summary-empty"
            RefusalClass.ShapeInvalid
            (badUnc {
                baseUnc with
                    DistributionSummary = Some Map.empty
            })
    )

    addOpt (
        checkRefused
            "unc-summary-key-token"
            RefusalClass.TokenInvalid
            (badUnc {
                baseUnc with
                    DistributionSummary = Some(Map.ofList [ "p=50", d "1.0" ])
            })
    )

    addOpt (checkRefused "unc-method-empty" RefusalClass.ShapeInvalid (badUnc { baseUnc with Method = "" }))

    // JSON nesting depth bound also protects ModelledFactWire.
    let deep = String.replicate 100 "{\"a\":" + "1" + String.replicate 100 "}"
    addOpt (checkRefused "mfWire-depth-bound" RefusalClass.ShapeInvalid (ModelledFactWire.readText deep))

    // RefusalClass remains closed at 22 codes (§3.6, §11.6).
    assertEqual "refusal-class-closed-22" RefusalClass.all.Length 22

    List.ofSeq failures

/// Cross-type and typed-reader corpus certification over every `modelled-fact` and `identity`
/// vector in `manifest`: runs on both .NET and Fable/Node.
let corpusCrossTypeFailures (readFile: string -> byte[]) (manifest: Manifest) : (string * string) list =
    let failures = ResizeArray<string * string>()

    let modelledVectors =
        manifest.Vectors |> List.filter (fun v -> v.Family = "modelled-fact")

    if modelledVectors.Length = 0 then
        failures.Add("modelled-fact-corpus", "manifest contains zero modelled-fact vectors")

    for v in modelledVectors do
        let bytes = readFile v.File

        match v.Kind with
        | "hash" ->
            match ModelledFactWire.read bytes with
            | Error r -> failures.Add("mf-typed-read " + v.Id, Refusal.describe r)
            | Ok mf ->
                match v.Digest with
                | Some expected when ModelledFact.computeFor mf = expected -> ()
                | expected ->
                    failures.Add(
                        "mf-typed-digest " + v.Id,
                        sprintf "computed %s, manifest lists %A" (ModelledFact.computeFor mf) expected
                    )

                match ModelledFactWire.writeBytes mf with
                | Ok reEncoded when reEncoded = bytes -> ()
                | Ok _ -> failures.Add("mf-typed-bytes " + v.Id, "writeBytes did not reproduce corpus bytes")
                | Error r -> failures.Add("mf-typed-write " + v.Id, Refusal.describe r)

            match FactWire.readFact bytes with
            | Ok _ -> failures.Add("factWire-refuses " + v.Id, "FactWire.readFact accepted a modelled-fact")
            | Error r when r.Class = RefusalClass.KindUnknown -> ()
            | Error r ->
                failures.Add("factWire-refuses " + v.Id, sprintf "expected kind-unknown, got %s" (Refusal.describe r))
        | "accept" ->
            match ModelledFactWire.read bytes with
            | Ok _ -> ()
            | Error r -> failures.Add("mf-typed-accept " + v.Id, Refusal.describe r)

            match FactWire.readFact bytes with
            | Error r when r.Class = RefusalClass.KindUnknown -> ()
            | other -> failures.Add("factWire-refuses-accept " + v.Id, sprintf "%A" other)
        | "reject" ->
            // Reject vectors with kind "modelled-fact" must fail in ModelledFactWire with their manifest class.
            if
                v.Id <> "modelled-fact/reject-modelled-fact-as-fact"
                && v.Id <> "modelled-fact/reject-modelled-fact-in-fact-history"
                && v.Id <> "modelled-fact/reject-modelled-fact-in-fact-status"
            then
                match ModelledFactWire.read bytes, v.RejectClass with
                | Error r, Some expected when RefusalClass.code r.Class = expected -> ()
                | Error r, expected ->
                    failures.Add(
                        "mf-typed-reject " + v.Id,
                        sprintf "got %s, manifest names %A" (Refusal.describe r) expected
                    )
                | Ok _, _ -> failures.Add("mf-typed-reject " + v.Id, "accepted a reject vector")
        | _ -> ()

    let observedFactVectors =
        manifest.Vectors
        |> List.filter (fun v -> v.Family = "identity" && v.Kind = "hash")

    for v in observedFactVectors do
        let bytes = readFile v.File

        match ModelledFactWire.read bytes with
        | Ok _ -> failures.Add("mfWire-refuses-fact " + v.Id, "ModelledFactWire.read accepted an observed Fact")
        | Error r when r.Class = RefusalClass.KindUnknown -> ()
        | Error r ->
            failures.Add("mfWire-refuses-fact " + v.Id, sprintf "expected kind-unknown, got %s" (Refusal.describe r))

    List.ofSeq failures

/// All pure F# and corpus-backed `ModelledFact` checks for the Fable/Node leg.
let fableFailures (readFile: string -> byte[]) (manifest: Manifest) : (string * string) list =
    unitFailures () @ corpusCrossTypeFailures readFile manifest

#if !FABLE_COMPILER
open Expecto

let private corpusOrFail () =
    match Corpus.loadDefault () with
    | Ok loaded -> loaded
    | Error why -> failtest why

let tests =
    testList "ModelledFact (§11)" [
        test "unit checks: worked example, identity separation, run modes, uncertainty, cross-type refusal" {
            let failures = unitFailures ()

            for name, why in failures do
                printfn "  FAIL %s: %s" name why

            Expect.isEmpty failures "every ModelledFact unit check passes"
        }

        test "every Phase 59 modelled-fact corpus vector certifies via ModelledFactWire and cross-type readers refuse" {
            let manifest, readFile = corpusOrFail ()
            let failures = corpusCrossTypeFailures readFile manifest

            for name, why in failures do
                printfn "  FAIL %s: %s" name why

            Expect.isEmpty failures "every modelled-fact corpus and cross-type check passes"

            let mfCount =
                manifest.Vectors
                |> List.filter (fun v -> v.Family = "modelled-fact")
                |> List.length

            Expect.isGreaterThanOrEqual mfCount 35 "Phase 59 rev 1.4 modelled-fact vectors are present"
        }
    ]
#endif
