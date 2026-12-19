/// Shared pure-F# parity, Custard `ClaimSoundness` differential oracle (`Proofs.Oracle`), go-red
/// rung-perturbation checks (.NET 10 and Fable/Node), and .NET Expecto + `.nupkg` tests for `Fuaran.Facts.Claims`.
module Fuaran.Facts.Tests.ClaimTests

open Fuaran.Facts
open Fuaran.Facts.Claims
open Fuaran.Trust
open Fuaran.Facts.Tests.Certify

module UnitAlgebra = Fuaran.Core.Unit

let private ofText (s: string) : bigint list = [ for i in 0 .. s.Length - 1 -> bigint (int s[i]) ]

let private pow10 (n: int) : bigint =
    let mutable r = 1I

    for _ in 1..n do
        r <- r * 10I

    r

/// Equivalence-class isomorphism mapping all `Fuaran.Core.UnitOfMeasure` values in a scenario onto
/// `ClaimSoundness.unit_spec` with exact rational `conversionFactor` scales and disjoint dimension tags.
module private OracleBridge =

    open ClaimSoundness

    let toRung (r: EpistemicRung) : epistemic_rung =
        match r with
        | EpistemicRung.Observation -> RObservation
        | EpistemicRung.Comparison -> RComparison
        | EpistemicRung.Association -> RAssociation
        | EpistemicRung.QuasiExperimental -> RQuasiExperimental
        | EpistemicRung.Causal -> RCausal

    let ofRung (r: epistemic_rung) : EpistemicRung =
        match r with
        | RObservation -> EpistemicRung.Observation
        | RComparison -> EpistemicRung.Comparison
        | RAssociation -> EpistemicRung.Association
        | RQuasiExperimental -> EpistemicRung.QuasiExperimental
        | RCausal -> EpistemicRung.Causal

    let toVerb (v: ClaimVerbClass) : verb_class =
        match v with
        | ClaimVerbClass.Observed -> VObserved
        | ClaimVerbClass.Compared -> VCompared
        | ClaimVerbClass.Associated -> VAssociated
        | ClaimVerbClass.AttributedQuasiExperimental -> VAttributedQuasiExperimental
        | ClaimVerbClass.Caused -> VCaused
        | ClaimVerbClass.Drove -> VDrove
        | ClaimVerbClass.Lifted -> VLifted

    let toCompleteness (c: WindowCompleteness) : window_completeness =
        match c with
        | WindowCompleteness.Complete -> WComplete
        | WindowCompleteness.PartialWtd -> WPartialWtd
        | WindowCompleteness.PartialMtd -> WPartialMtd
        | WindowCompleteness.PartialQtd -> WPartialQtd
        | WindowCompleteness.PartialYtd -> WPartialYtd

    let toSubject (s: SubjectRef) : subject_ref = {
        sr_hierarchy = ofText s.Hierarchy
        sr_path = s.Path |> List.map ofText
    }

    let toWindow (w: TemporalWindow) : temporal_window = {
        tw_period = {
            pe_from = bigint w.Period.From.Ticks
            pe_to = bigint w.Period.To.Ticks
        }
        tw_completeness = toCompleteness w.Completeness
    }

    let toAxisLaw (optLaw: RollUpAxisLaw option) : opt<rollup_axis_law> =
        match optLaw with
        | None -> ONone
        | Some RollUpAxisLaw.Additive -> OSome LAdditive
        | Some RollUpAxisLaw.NonAdditive -> OSome LNonAdditive

    let toRollUpLaw (r: ClaimRollUpLaw) : claim_rollup_law = {
        rl_across_subjects = toAxisLaw r.AcrossSubjects
        rl_over_time = toAxisLaw r.OverTime
    }

    let toQualifier (q: ClaimQualifier) : claim_qualifier =
        match q with
        | ClaimQualifier.PartialWindow -> QPartialWindow
        | ClaimQualifier.FxConverted -> QFxConverted
        | ClaimQualifier.Weighted -> QWeighted

    let toRenderedSign (s: RenderedSign) : rendered_sign =
        match s with
        | RenderedSign.Unsigned -> SUnsigned
        | RenderedSign.ExplicitPlus -> SExplicitPlus
        | RenderedSign.Minus -> SMinus
        | RenderedSign.AccountingParens -> SAccountingParens

    let toComparisonScale (s: ComparisonScale) : comparison_scale =
        match s with
        | ComparisonScale.AbsoluteDifference -> CSAbsoluteDifference
        | ComparisonScale.RelativePercent -> CSRelativePercent
        | ComparisonScale.PercentagePoints -> CSPercentagePoints
        | ComparisonScale.BasisPoints -> CSBasisPoints

    let toDirection (d: ComparisonDirection) : comparison_direction =
        match d with
        | ComparisonDirection.Increase -> DIncrease
        | ComparisonDirection.Decrease -> DDecrease
        | ComparisonDirection.Unchanged -> DUnchanged

    let toAggAxis (a: AggregationAxis) : agg_axis =
        match a with
        | AggregationAxis.AcrossSubjects -> AAcrossSubjects
        | AggregationAxis.OverTime -> AOverTime

    let toAggOp (op: AggregationOperator) : agg_op =
        match op with
        | AggregationOperator.UnweightedSum -> OpUnweightedSum
        | AggregationOperator.UnweightedMean -> OpUnweightedMean
        | AggregationOperator.DenominatorWeighted -> OpDenominatorWeighted

    let toRat (d: DecimalText) : rat =
        let coeff, scale = DecimalText.coefficientAndScale d

        { r_num = coeff; r_den = pow10 scale }

    let rec collectNodeUnits (n: ClaimNode) : Fuaran.Core.UnitOfMeasure list =
        let childrenUnits =
            match n.Form with
            | ClaimForm.Composite cs -> cs |> List.collect collectNodeUnits
            | _ -> []

        n.Binding.Unit :: childrenUnits

    let buildUnitMapper (claim: ClaimTree) (sources: ClaimSource list) : (Fuaran.Core.UnitOfMeasure -> unit_spec) =
        let allUnits = collectNodeUnits claim.Root @ (sources |> List.map (fun s -> s.Unit))

        let mutable reps: (int * Fuaran.Core.UnitOfMeasure) list = []
        let mutable nextTag = 1

        for u in allUnits do
            if not (UnitAlgebra.compatible u UnitAlgebra.dimensionless) then
                let existsRep = reps |> List.exists (fun (_, rep) -> UnitAlgebra.compatible u rep)

                if not existsRep then
                    reps <- reps @ [ nextTag, u ]
                    nextTag <- nextTag + 1

        fun (u: Fuaran.Core.UnitOfMeasure) ->
            let isPct = UnitAlgebra.render u = "%"

            if UnitAlgebra.compatible u UnitAlgebra.dimensionless then
                match UnitAlgebra.conversionFactor u UnitAlgebra.dimensionless with
                | Ok ratio -> {
                    us_dim = []
                    us_scale_num = ratio.Numerator
                    us_scale_den = ratio.Denominator
                    us_is_percent = isPct
                  }
                | Error _ -> failwith "unreachable dimensionless conversion"
            else
                let tag, rep = reps |> List.find (fun (_, r) -> UnitAlgebra.compatible u r)

                match UnitAlgebra.conversionFactor u rep with
                | Ok ratio -> {
                    us_dim = [ bigint tag ]
                    us_scale_num = ratio.Numerator
                    us_scale_den = ratio.Denominator
                    us_is_percent = false
                  }
                | Error _ -> failwith "unreachable representative conversion"

    let toSource (mapUnit: Fuaran.Core.UnitOfMeasure -> unit_spec) (s: ClaimSource) : claim_source = {
        cs_fact_id = ofText s.FactId
        cs_subject = toSubject s.Subject
        cs_metric = ofText s.Metric.Value
        cs_window = toWindow s.TemporalWindow
        cs_unit = mapUnit s.Unit
        cs_rollup = toRollUpLaw s.RollUpLaw
        cs_value = toRat s.Value
        cs_method_rung =
            match s.SourceMethodRung with
            | None -> ONone
            | Some r -> OSome(toRung r)
    }

    let rec toNode (mapUnit: Fuaran.Core.UnitOfMeasure -> unit_spec) (n: ClaimNode) : claim_node =
        let b: claim_binding = {
            cb_subject = toSubject n.Binding.Subject
            cb_metric = ofText n.Binding.Metric.Value
            cb_window = toWindow n.Binding.TemporalWindow
            cb_unit = mapUnit n.Binding.Unit
            cb_rollup = toRollUpLaw n.Binding.RollUpLaw
            cb_rung = toRung n.Binding.EpistemicRung
        }

        let v = toVerb n.VerbClass
        let qs = n.Qualifiers |> List.map toQualifier

        match n.Form with
        | ClaimForm.Point(fid, stated, rs) -> CNPoint(b, v, qs, ofText fid, toRat stated, toRenderedSign rs)
        | ClaimForm.Comparison(focalId, baseId, baseSubj, baseWin, scale, dir, delta, rs) ->
            CNComparison(
                b,
                v,
                qs,
                ofText focalId,
                ofText baseId,
                toSubject baseSubj,
                toWindow baseWin,
                toComparisonScale scale,
                toDirection dir,
                toRat delta,
                toRenderedSign rs
            )
        | ClaimForm.Aggregation(ax, op, opIds, weights, stated, rs) ->
            let wOpt =
                match weights with
                | None -> ONone
                | Some ws -> OSome(ws |> List.map toRat)

            CNAggregation(
                b,
                v,
                qs,
                toAggAxis ax,
                toAggOp op,
                opIds |> List.map ofText,
                wOpt,
                toRat stated,
                toRenderedSign rs
            )
        | ClaimForm.Composite children -> CNComposite(b, v, qs, children |> List.map (toNode mapUnit))

    let ofOracleRefusal (r: claim_refusal) : ClaimRefusal =
        match r with
        | RE1 -> ClaimRefusal.E1
        | RE2 -> ClaimRefusal.E2
        | RE3 -> ClaimRefusal.E3
        | RE6 -> ClaimRefusal.E6
        | RE7 -> ClaimRefusal.E7
        | REpistemicOverclaim -> ClaimRefusal.EpistemicOverclaim

    let runOracle (claim: ClaimTree) (sources: ClaimSource list) : Result<EpistemicRung * EpistemicRung, ClaimRefusal> =
        let mapUnit = buildUnitMapper claim sources

        let oTree: claim_tree = {
            ct_id = ofText claim.ClaimId
            ct_root = toNode mapUnit claim.Root
        }

        let sortedSources =
            sources |> List.sortWith (fun a b -> Ordinal.compare a.FactId b.FactId)

        let oSources = sortedSources |> List.map (toSource mapUnit)

        match certify_claim oTree oSources with
        | COk cert -> Ok(ofRung cert.cc_min_source_rung, ofRung cert.cc_max_claim_rung)
        | CErr err -> Error(ofOracleRefusal err)

    let compareProductionAndOracle (label: string) (claim: ClaimTree) (sources: ClaimSource list) : string option =
        let prod =
            ClaimCertificate.certify claim sources
            |> Result.map (fun c -> c.MinSourceMethodRung, c.MaxClaimRung)
            |> Result.mapError (fun e -> e.Code)

        let oracle = runOracle claim sources

        if prod = oracle then
            None
        else
            Some(sprintf "%s: production returned %A, Custard oracle returned %A" label prod oracle)

/// Exact case names declared under `Proofs.Oracle` in `proofs.json` (checked by `Proofs.Ladder`).
let oracleCaseNames: string list = [
    "the extracted ClaimSoundness Custard oracle and Fuaran.Facts.Claims agree on every wire-fixtures/claims certificate vector"
    "the extracted ClaimSoundness Custard oracle and Fuaran.Facts.Claims agree across generated 6-tuple claim scenarios, seed 20261219"
    "the extracted ClaimSoundness Custard oracle and Fuaran.Facts.Claims agree across generated 6-tuple claim scenarios, seed 4099"
    "the extracted ClaimSoundness Custard oracle and Fuaran.Facts.Claims agree across generated 6-tuple claim scenarios, seed 73"
    "perturbing EpistemicRung comparison to allow Causal over Association fails both corpus certification and Custard oracle parity"
]

let private parseUnitOrFail (u: string) =
    match MetricUnit.tryParse u with
    | Ok parsed -> parsed
    | Error r -> failwith (Refusal.describe r)

/// Deterministic xorshift32 PRNG producing identical 6-tuple claim scenarios on .NET 10 and Fable/Node.
let private generatedFailuresForSeed (seed: uint32) : string list =
    let mutable state = if seed = 0u then 1u else seed

    let nextNat (bound: int) : int =
        state <- state ^^^ (state <<< 13)
        state <- state ^^^ (state >>> 17)
        state <- state ^^^ (state <<< 5)
        int (state % uint32 bound)

    let subjects: SubjectRef list = [
        {
            Hierarchy = "product"
            Path = [ "acme"; "widget-x" ]
        }
        {
            Hierarchy = "product"
            Path = [ "acme"; "gadget-y" ]
        }
        {
            Hierarchy = "store"
            Path = [ "north" ]
        }
    ]

    let windows: TemporalWindow list = [
        {
            Period = {
                From = Instant.parse "2026-01-01T00:00:00Z"
                To = Instant.parse "2026-04-01T00:00:00Z"
                Label = Some "Q1"
            }
            Completeness = WindowCompleteness.Complete
        }
        {
            Period = {
                From = Instant.parse "2026-04-01T00:00:00Z"
                To = Instant.parse "2026-07-01T00:00:00Z"
                Label = Some "Q2"
            }
            Completeness = WindowCompleteness.Complete
        }
        {
            Period = {
                From = Instant.parse "2026-07-01T00:00:00Z"
                To = Instant.parse "2026-07-15T00:00:00Z"
                Label = Some "Jul-MTD"
            }
            Completeness = WindowCompleteness.PartialMtd
        }
    ]

    let units = [ "[GBP]"; "k[GBP]"; "[USD]"; "%"; "1" ] |> List.map parseUnitOrFail

    let rungsOpt = [
        None
        Some EpistemicRung.Observation
        Some EpistemicRung.Comparison
        Some EpistemicRung.Association
        Some EpistemicRung.QuasiExperimental
        Some EpistemicRung.Causal
    ]

    let verbs = [
        ClaimVerbClass.Observed
        ClaimVerbClass.Compared
        ClaimVerbClass.Associated
        ClaimVerbClass.AttributedQuasiExperimental
        ClaimVerbClass.Caused
        ClaimVerbClass.Drove
        ClaimVerbClass.Lifted
    ]

    let signs = [
        RenderedSign.Unsigned
        RenderedSign.ExplicitPlus
        RenderedSign.Minus
        RenderedSign.AccountingParens
    ]

    let scales = [
        ComparisonScale.AbsoluteDifference
        ComparisonScale.RelativePercent
        ComparisonScale.PercentagePoints
        ComparisonScale.BasisPoints
    ]

    let directions = [
        ComparisonDirection.Increase
        ComparisonDirection.Decrease
        ComparisonDirection.Unchanged
    ]

    let laws = [
        {
            AcrossSubjects = Some RollUpAxisLaw.Additive
            OverTime = Some RollUpAxisLaw.Additive
        }
        {
            AcrossSubjects = Some RollUpAxisLaw.NonAdditive
            OverTime = Some RollUpAxisLaw.NonAdditive
        }
        {
            AcrossSubjects = None
            OverTime = Some RollUpAxisLaw.Additive
        }
    ]

    let values =
        [ "-200"; "-125.50"; "0"; "10"; "12"; "100"; "400"; "500"; "500000" ]
        |> List.map DecimalText.parse

    let fid1 = String.replicate 63 "a" + "1"
    let fid2 = String.replicate 63 "a" + "2"

    [
        for idx in 0..74 do
            let s1Subj = subjects[nextNat subjects.Length]
            let s2Subj = subjects[nextNat subjects.Length]
            let s1Win = windows[nextNat windows.Length]
            let s2Win = windows[nextNat windows.Length]
            let s1Unit = units[nextNat units.Length]

            let s2Unit =
                if nextNat 3 = 0 then
                    units[nextNat units.Length]
                else
                    s1Unit

            let law1 = laws[nextNat laws.Length]
            let law2 = if nextNat 4 = 0 then laws[nextNat laws.Length] else law1
            let v1 = values[nextNat values.Length]
            let v2 = values[nextNat values.Length]
            let sr1 = rungsOpt[nextNat rungsOpt.Length]
            let sr2 = rungsOpt[nextNat rungsOpt.Length]

            let src1: ClaimSource = {
                FactId = fid1
                Subject = s1Subj
                Metric = MetricRef "m1"
                TemporalWindow = s1Win
                Unit = s1Unit
                RollUpLaw = law1
                Value = v1
                MethodId = "gen.m1"
                SourceMethodRung = sr1
            }

            let src2: ClaimSource = {
                FactId = fid2
                Subject = s2Subj
                Metric = MetricRef(if nextNat 8 = 0 then "m2" else "m1")
                TemporalWindow = s2Win
                Unit = s2Unit
                RollUpLaw = law2
                Value = v2
                MethodId = "gen.m2"
                SourceMethodRung = sr2
            }

            let verb = verbs[nextNat verbs.Length]
            let bindRung = EpistemicRung.all[nextNat EpistemicRung.all.Length]

            let bindUnit =
                if nextNat 3 = 0 then
                    units[nextNat units.Length]
                else
                    s1Unit

            let bindLaw = if nextNat 4 = 0 then laws[nextNat laws.Length] else law1

            let quals =
                if nextNat 2 = 0 then
                    [ ClaimQualifier.PartialWindow ]
                else
                    []

            let rs = signs[nextNat signs.Length]

            let kindChoice = idx % 3

            let claim, usedSources =
                if kindChoice = 0 then
                    let stated = if nextNat 2 = 0 then v1 else values[nextNat values.Length]

                    let binding: ClaimBinding = {
                        Subject = if nextNat 6 = 0 then s2Subj else s1Subj
                        Metric = MetricRef "m1"
                        TemporalWindow = if nextNat 6 = 0 then s2Win else s1Win
                        Unit = bindUnit
                        RollUpLaw = bindLaw
                        EpistemicRung = bindRung
                    }

                    {
                        ClaimId = sprintf "gen.pt.%d" idx
                        Root = {
                            Binding = binding
                            VerbClass = verb
                            Qualifiers = quals
                            Form = ClaimForm.Point(fid1, stated, rs)
                        }
                    },
                    [ src1 ]
                elif kindChoice = 1 then
                    let sc = scales[nextNat scales.Length]
                    let dir = directions[nextNat directions.Length]
                    let stated = values[nextNat values.Length]

                    let binding: ClaimBinding = {
                        Subject = s1Subj
                        Metric = MetricRef "m1"
                        TemporalWindow = s1Win
                        Unit = bindUnit
                        RollUpLaw = bindLaw
                        EpistemicRung = bindRung
                    }

                    {
                        ClaimId = sprintf "gen.cmp.%d" idx
                        Root = {
                            Binding = binding
                            VerbClass = verb
                            Qualifiers = quals
                            Form = ClaimForm.Comparison(fid1, fid2, s2Subj, s2Win, sc, dir, stated, rs)
                        }
                    },
                    [ src1; src2 ]
                else
                    let ax =
                        if nextNat 2 = 0 then
                            AggregationAxis.AcrossSubjects
                        else
                            AggregationAxis.OverTime

                    let op =
                        match nextNat 3 with
                        | 0 -> AggregationOperator.UnweightedSum
                        | 1 -> AggregationOperator.UnweightedMean
                        | _ -> AggregationOperator.DenominatorWeighted

                    let ws =
                        match op with
                        | AggregationOperator.DenominatorWeighted ->
                            Some [ DecimalText.parse "3"; DecimalText.parse "1" ]
                        | _ -> None

                    let stated = values[nextNat values.Length]

                    let binding: ClaimBinding = {
                        Subject = s1Subj
                        Metric = MetricRef "m1"
                        TemporalWindow = s1Win
                        Unit = bindUnit
                        RollUpLaw = bindLaw
                        EpistemicRung = bindRung
                    }

                    {
                        ClaimId = sprintf "gen.agg.%d" idx
                        Root = {
                            Binding = binding
                            VerbClass = verb
                            Qualifiers = quals
                            Form = ClaimForm.Aggregation(ax, op, [ fid1; fid2 ], ws, stated, rs)
                        }
                    },
                    [ src1; src2 ]

            match OracleBridge.compareProductionAndOracle (sprintf "seed %u #%d" seed idx) claim usedSources with
            | Some err -> yield err
            | None -> ()
    ]

/// Checks Custard oracle parity across every `claimCertificate` vector (positive `hash` and semantic
/// `reject`) in `wire-fixtures/claims/`.
let corpusOracleFailures (readFile: string -> byte[]) (manifest: Manifest) : string list =
    let semanticCodes = ClaimRefusal.all |> List.map ClaimRefusal.code |> Set.ofList

    let certVectors =
        manifest.Vectors
        |> List.filter (fun v ->
            v.Family = "claims"
            && (v.Kind = "hash"
                || (v.Kind = "reject"
                    && (match v.RejectClass with
                        | Some c -> semanticCodes.Contains c
                        | None -> false))))

    if certVectors.Length < 20 then
        [
            sprintf "expected at least 20 certificate vectors in claims/, found %d" certVectors.Length
        ]
    else
        certVectors
        |> List.choose (fun v ->
            match ClaimWire.parseCertificateComponents (readFile v.File) with
            | Error r -> Some(sprintf "%s: failed structural extraction: %s" v.Id (Refusal.describe r))
            | Ok(claim, sources) ->
                match OracleBridge.compareProductionAndOracle v.Id claim sources with
                | Some mismatch -> Some mismatch
                | None ->
                    let oracle = OracleBridge.runOracle claim sources

                    match v.Kind, v.RejectClass, oracle with
                    | "hash", _, Ok _ -> None
                    | "reject", Some expectedCode, Error actualCode when ClaimRefusal.code actualCode = expectedCode ->
                        None
                    | _ ->
                        Some(
                            sprintf
                                "%s: Custard oracle verdict %A disagreed with manifest kind=%s reject=%A"
                                v.Id
                                oracle
                                v.Kind
                                v.RejectClass
                        ))

/// Go-red perturbation probe required by Phase 116 Acceptance: perturbing `EpistemicRung` comparison
/// to allow `Causal` over `Association` MUST fail BOTH corpus negative-vector certification and
/// Custard oracle differential parity.
let perturbationProbeFailures (readFile: string -> byte[]) (manifest: Manifest) : string list =
    let buggyAllows (claimRung: EpistemicRung) (sourceRung: EpistemicRung) : bool =
        if claimRung = EpistemicRung.Causal && sourceRung = EpistemicRung.Association then
            true
        else
            EpistemicRung.allows claimRung sourceRung

    match
        manifest.Vectors
        |> List.tryFind (fun v -> v.Id = "claims/reject-overclaim-causal-over-association")
    with
    | None -> [ "missing claims/reject-overclaim-causal-over-association vector in manifest" ]
    | Some vec ->
        match ClaimWire.parseCertificateComponents (readFile vec.File) with
        | Error r -> [ "perturbation fixture failed parse: " + Refusal.describe r ]
        | Ok(claim, sources) ->
            let buggyProd = ClaimVerifier.verifyWith buggyAllows claim sources
            let soundOracle = OracleBridge.runOracle claim sources

            let corpusCaughtPerturbation = Result.isOk buggyProd

            let oracleCaughtPerturbation =
                (buggyProd |> Result.mapError (fun e -> e.Code)) <> soundOracle

            [
                if not corpusCaughtPerturbation then
                    yield "perturbed comparator (Causal allowed over Association) did NOT fail corpus reject vector"
                if not oracleCaughtPerturbation then
                    yield "perturbed comparator (Causal allowed over Association) did NOT disagree with Custard oracle"
            ]

/// Cross-type isolation, `ClaimSource.tryOfFact`, and `ClaimCertificate.toDisclosedItem` checks shared across .NET and Fable.
let unitAndTrustBridgeFailures (readFile: string -> byte[]) (manifest: Manifest) : string list =
    let gbp = parseUnitOrFail "[GBP]"

    let metricDef: MetricDefinition = {
        Id = "revenue"
        Name = "Revenue"
        Unit = gbp
        Dimensionality = "currency"
        Direction = HigherIsBetter
        DisplayFormat = {
            Style = Currency
            FractionDigits = Some 2
            Grouping = true
        }
        Staleness = UntilSuperseded
        ProducingOperation = Some "ledger.close"
        CanonicalMethod = None
        RollUp = Some(Additive(DecimalText.parse "0"))
        Context = None
        TemporalRollUp = Some TemporalRollUp.Additive
        RecomputePolicy = None
    }

    let period: TemporalExtent = {
        From = Instant.parse "2026-04-01T00:00:00Z"
        To = Instant.parse "2026-07-01T00:00:00Z"
        Label = Some "Q2-2026"
    }

    let subject: SubjectRef = {
        Hierarchy = "product"
        Path = [ "acme"; "widget-x" ]
    }

    let draftFact: Fact = {
        FactId = ""
        Subject = subject
        Metric = MetricRef "revenue"
        Value = Scalar(DecimalText.parse "500000.00")
        Period = period
        AsOf = Instant.parse "2026-07-02T06:00:00Z"
        Method = Computed("ledger.close", "1", "sha256:" + String.replicate 64 "b")
        Evidence = {
            ResultRef = None
            InputHashes = []
            TriggerRef = None
        }
        Confidence = None
        Supersedes = None
        Disclosure = Surfaceable
    }

    let fact = {
        draftFact with
            FactId = Fact.computeFor draftFact
    }

    let failures = ResizeArray<string>()

    // 1. ClaimSource.tryOfFact + unannotated fail-safe default (Observation, never Causal) + Fuaran.Trust DisclosedItem
    match ClaimSource.tryOfFact WindowCompleteness.Complete None metricDef fact with
    | None -> failures.Add "ClaimSource.tryOfFact returned None for scalar revenue fact"
    | Some src ->
        let overclaimTree: ClaimTree = {
            ClaimId = "bridge.overclaim"
            Root = {
                Binding = {
                    Subject = subject
                    Metric = MetricRef "revenue"
                    TemporalWindow = src.TemporalWindow
                    Unit = gbp
                    RollUpLaw = src.RollUpLaw
                    EpistemicRung = EpistemicRung.Causal
                }
                VerbClass = ClaimVerbClass.Lifted
                Qualifiers = []
                Form = ClaimForm.Point(fact.FactId, DecimalText.parse "500000.00", RenderedSign.Unsigned)
            }
        }

        match ClaimCertificate.certify overclaimTree [ src ] with
        | Error {
                    Code = ClaimRefusal.EpistemicOverclaim
                } -> ()
        | other -> failures.Add(sprintf "expected EpistemicOverclaim on unannotated source, got %A" other)

        let validTree: ClaimTree = {
            ClaimId = "bridge.valid"
            Root = {
                overclaimTree.Root with
                    Binding = {
                        overclaimTree.Root.Binding with
                            EpistemicRung = EpistemicRung.Observation
                    }
                    VerbClass = ClaimVerbClass.Observed
            }
        }

        match ClaimCertificate.certify validTree [ src ] with
        | Error e -> failures.Add("valid bridge claim refused: " + ClaimVerificationError.describe e)
        | Ok cert ->
            match ClaimWire.verifyOffline cert with
            | Error e -> failures.Add("verifyOffline failed: " + ClaimWireError.describe e)
            | Ok() -> ()

            match ResolvedScope.tryCreate "tenant:acme" with
            | Error e -> failures.Add("ResolvedScope.tryCreate failed: " + e)
            | Ok scope ->
                let disclosed =
                    ClaimCertificate.toDisclosedItem
                        scope
                        DisclosureVerdict.Disclosable
                        "Widget-X Q2 revenue stood at £500,000.00."
                        cert

                if disclosed.Summary <> "Widget-X Q2 revenue stood at £500,000.00." then
                    failures.Add "Disclosable certificate summary was altered"

                if disclosed.Citations <> [ CitationRef.Fact fact.FactId ] then
                    failures.Add(sprintf "unexpected citations %A" disclosed.Citations)

                let withheld =
                    ClaimCertificate.toDisclosedItem
                        scope
                        (DisclosureVerdict.NotDisclosable "restricted-fin")
                        "Widget-X Q2 revenue stood at £500,000.00."
                        cert

                if withheld.Summary <> "" then
                    failures.Add "NotDisclosable certificate leaked non-empty summary"

    // 2. Cross-type isolation (§12.6): FactWire refuses claim documents, ClaimWire refuses fact documents
    let claimCertVec =
        manifest.Vectors |> List.find (fun v -> v.Id = "claims/cert-point-observation")

    let factVec =
        manifest.Vectors |> List.find (fun v -> v.Id = "identity/computed-scalar")

    match FactWire.read (readFile claimCertVec.File) with
    | Error r when r.Class = RefusalClass.KindUnknown -> ()
    | other -> failures.Add(sprintf "FactWire.read did not refuse claimCertificate with KindUnknown: %A" other)

    match ClaimWire.read (readFile factVec.File) with
    | Error(ClaimWireError.Wire r) when r.Class = RefusalClass.KindUnknown -> ()
    | other -> failures.Add(sprintf "ClaimWire.read did not refuse fact with KindUnknown: %A" other)

    List.ofSeq failures

/// Runs every shared `Fuaran.Facts.Claims` + `Proofs.Oracle` check for the Fable/Node leg.
let fableFailures (readFile: string -> byte[]) (manifest: Manifest) : (string * string) list = [
    for f in corpusOracleFailures readFile manifest -> "Proofs.Oracle corpus", f
    for s in [ 20261219u; 4099u; 73u ] do
        for f in generatedFailuresForSeed s -> sprintf "Proofs.Oracle seed %u" s, f
    for f in perturbationProbeFailures readFile manifest -> "Proofs.Oracle perturbation", f
    for f in unitAndTrustBridgeFailures readFile manifest -> "Fuaran.Facts.Claims bridge", f
]

#if !FABLE_COMPILER
open System
open System.Diagnostics
open System.IO
open System.IO.Compression
open System.Xml.Linq
open Expecto

let private loadCorpusOrFail () =
    match Corpus.loadDefault () with
    | Ok pair -> pair
    | Error why -> failtest why

let private repoRoot () =
    Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "..", ".."))

let oracleTests =
    testList "Proofs.Oracle" [
        test oracleCaseNames[0] {
            let manifest, readFile = loadCorpusOrFail ()
            let errs = corpusOracleFailures readFile manifest
            Expect.isEmpty errs (String.concat "\n" errs)
        }
        test oracleCaseNames[1] {
            let errs = generatedFailuresForSeed 20261219u
            Expect.isEmpty errs (String.concat "\n" errs)
        }
        test oracleCaseNames[2] {
            let errs = generatedFailuresForSeed 4099u
            Expect.isEmpty errs (String.concat "\n" errs)
        }
        test oracleCaseNames[3] {
            let errs = generatedFailuresForSeed 73u
            Expect.isEmpty errs (String.concat "\n" errs)
        }
        test oracleCaseNames[4] {
            let manifest, readFile = loadCorpusOrFail ()
            let errs = perturbationProbeFailures readFile manifest
            Expect.isEmpty errs (String.concat "\n" errs)
        }
    ]

let claimUnitAndPackTests =
    testList "Fuaran.Facts.Claims" [
        test
            "EpistemicRung lattice order, ClaimSource bridge, Fuaran.Trust DisclosedItem projection, and cross-type isolation" {
            let manifest, readFile = loadCorpusOrFail ()
            let errs = unitAndTrustBridgeFailures readFile manifest
            Expect.isEmpty errs (String.concat "\n" errs)

            Expect.isTrue
                (EpistemicRung.Observation < EpistemicRung.Comparison
                 && EpistemicRung.Comparison < EpistemicRung.Association
                 && EpistemicRung.Association < EpistemicRung.QuasiExperimental
                 && EpistemicRung.QuasiExperimental < EpistemicRung.Causal)
                "structural total order Observation < Comparison < Association < QuasiExperimental < Causal"

            Expect.equal
                (EpistemicRung.ofOption None)
                EpistemicRung.Observation
                "unannotated None defaults fail-safe to Observation"
        }

        test
            "Fuaran.Facts.Claims packs net10.0 and forward-slash fable/ sources with zero Fuaran.MethodCards dependency" {
            let root = repoRoot ()

            let fsprojPath =
                Path.Combine(root, "src", "Fuaran.Facts.Claims", "Fuaran.Facts.Claims.fsproj")

            let fsprojDoc = XDocument.Load fsprojPath

            let attr name (el: XElement) =
                let a = el.Attribute(XName.Get name)
                if isNull a then "" else a.Value

            let pkgRefs =
                fsprojDoc.Descendants(XName.Get "PackageReference")
                |> Seq.map (attr "Include")
                |> Set.ofSeq

            Expect.isFalse
                (pkgRefs.Contains "Fuaran.MethodCards")
                "Fuaran.Facts.Claims takes zero PackageReference on Fuaran.MethodCards (acyclic repo DAG)"

            let tempOut =
                Path.Combine(Path.GetTempPath(), "fuaran-facts-claims-pack-" + Guid.NewGuid().ToString("N"))

            Directory.CreateDirectory tempOut |> ignore

            try
                let psi =
                    ProcessStartInfo(
                        "dotnet",
                        sprintf "pack \"%s\" -c Release -o \"%s\" --nologo" fsprojPath tempOut,
                        WorkingDirectory = root,
                        RedirectStandardOutput = true,
                        RedirectStandardError = true,
                        UseShellExecute = false
                    )

                use proc = Process.Start psi
                let stdout = proc.StandardOutput.ReadToEnd()
                let stderr = proc.StandardError.ReadToEnd()
                proc.WaitForExit()

                Expect.equal proc.ExitCode 0 (sprintf "dotnet pack failed:\n%s\n%s" stdout stderr)

                let nupkg =
                    Directory.GetFiles(tempOut, "Fuaran.Facts.Claims.*.nupkg") |> Array.exactlyOne

                use zip = ZipFile.OpenRead nupkg
                let rawNames = zip.Entries |> Seq.map (fun e -> e.FullName) |> List.ofSeq

                Expect.isFalse
                    (rawNames |> List.exists (fun n -> n.Contains "\\"))
                    (sprintf "nupkg entries must use forward slashes only for Linux consumers: %A" rawNames)

                let entries = Set.ofList rawNames

                Expect.isTrue
                    (entries.Contains "lib/net10.0/Fuaran.Facts.Claims.dll")
                    "packs lib/net10.0/Fuaran.Facts.Claims.dll"

                Expect.isTrue
                    (entries.Contains "lib/net10.0/Fuaran.Facts.Claims.xml")
                    "packs lib/net10.0/Fuaran.Facts.Claims.xml"

                Expect.isTrue (entries.Contains "README.md") "packs README.md"

                Expect.isTrue
                    (entries.Contains "fable/Fuaran.Facts.Claims.fsproj")
                    "packs fable/Fuaran.Facts.Claims.fsproj"

                for srcFile in [ "ClaimTypes.fs"; "ClaimVerifier.fs"; "ClaimWire.fs" ] do
                    Expect.isTrue
                        (entries.Contains("fable/" + srcFile))
                        (sprintf "packs fable/%s for Fable consumers" srcFile)
            finally
                if Directory.Exists tempOut then
                    try
                        Directory.Delete(tempOut, true)
                    with _ ->
                        ()
        }
    ]
#endif
