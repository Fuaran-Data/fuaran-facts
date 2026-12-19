/// Standalone Fable oracle runner executed under Node by the proof leg: exercises the extracted Custard
/// `ClaimSoundness` module directly with zero production dependency (enforced by the proof leg's
/// oracle-independence guard).
module FableOracleMain

let private expect (what: string) (holds: bool) =
    if not holds then
        failwithf "extracted Fuaran.Facts.Claims Custard oracle disagreed under Fable: %s" what

let private ofText (s: string) : bigint list = [ for i in 0 .. s.Length - 1 -> bigint (int s[i]) ]

let private subjWidget: ClaimSoundness.subject_ref = {
    sr_hierarchy = ofText "product"
    sr_path = [ ofText "acme"; ofText "widget-x" ]
}

let private winQ1: ClaimSoundness.temporal_window = {
    tw_period = { pe_from = 100I; pe_to = 200I }
    tw_completeness = ClaimSoundness.WComplete
}

let private winQ2: ClaimSoundness.temporal_window = {
    tw_period = { pe_from = 200I; pe_to = 300I }
    tw_completeness = ClaimSoundness.WComplete
}

let private winMtd: ClaimSoundness.temporal_window = {
    tw_period = { pe_from = 300I; pe_to = 315I }
    tw_completeness = ClaimSoundness.WPartialMtd
}

let private lawAdd: ClaimSoundness.claim_rollup_law = {
    rl_across_subjects = ClaimSoundness.OSome ClaimSoundness.LAdditive
    rl_over_time = ClaimSoundness.OSome ClaimSoundness.LAdditive
}

let private lawNonAdd: ClaimSoundness.claim_rollup_law = {
    rl_across_subjects = ClaimSoundness.OSome ClaimSoundness.LNonAdditive
    rl_over_time = ClaimSoundness.OSome ClaimSoundness.LNonAdditive
}

let private unitGbp: ClaimSoundness.unit_spec = {
    us_dim = [ 826I ]
    us_scale_num = 1I
    us_scale_den = 1I
    us_is_percent = false
}

let private unitKGbp: ClaimSoundness.unit_spec = {
    us_dim = [ 826I ]
    us_scale_num = 1000I
    us_scale_den = 1I
    us_is_percent = false
}

let private unitPct: ClaimSoundness.unit_spec = {
    us_dim = []
    us_scale_num = 1I
    us_scale_den = 100I
    us_is_percent = true
}

let private srcQ2: ClaimSoundness.claim_source = {
    cs_fact_id = ofText "f-q2"
    cs_subject = subjWidget
    cs_metric = ofText "revenue"
    cs_window = winQ2
    cs_unit = unitKGbp
    cs_rollup = lawAdd
    cs_value = { r_num = 500I; r_den = 1I }
    cs_method_rung = ClaimSoundness.ONone
}

let private validPoint =
    ClaimSoundness.CNPoint(
        {
            cb_subject = subjWidget
            cb_metric = ofText "revenue"
            cb_window = winQ2
            cb_unit = unitGbp
            cb_rollup = lawAdd
            cb_rung = ClaimSoundness.RObservation
        },
        ClaimSoundness.VObserved,
        [],
        ofText "f-q2",
        { r_num = 500000I; r_den = 1I },
        ClaimSoundness.SUnsigned
    )

expect
    "unannotated source defaults fail-safe to RObservation and admits 500 k[GBP] = 500000 [GBP]"
    (match
        ClaimSoundness.certify_claim
            {
                ct_id = ofText "c1"
                ct_root = validPoint
            }
            [ srcQ2 ]
     with
     | ClaimSoundness.COk cert ->
         cert.cc_min_source_rung = ClaimSoundness.RObservation
         && cert.cc_max_claim_rung = ClaimSoundness.RObservation
     | ClaimSoundness.CErr _ -> false)

let private overclaimCausal =
    ClaimSoundness.CNPoint(
        {
            cb_subject = subjWidget
            cb_metric = ofText "revenue"
            cb_window = winQ2
            cb_unit = unitGbp
            cb_rollup = lawAdd
            cb_rung = ClaimSoundness.RCausal
        },
        ClaimSoundness.VCaused,
        [],
        ofText "f-q2",
        { r_num = 500000I; r_den = 1I },
        ClaimSoundness.SUnsigned
    )

expect
    "causal verb over association source refuses REpistemicOverclaim"
    (ClaimSoundness.certify_claim
        {
            ct_id = ofText "c2"
            ct_root = overclaimCausal
        }
        [
            {
                srcQ2 with
                    cs_method_rung = ClaimSoundness.OSome ClaimSoundness.RAssociation
            }
        ] = ClaimSoundness.CErr ClaimSoundness.REpistemicOverclaim)

let private currencyErased =
    ClaimSoundness.CNPoint(
        {
            cb_subject = subjWidget
            cb_metric = ofText "revenue"
            cb_window = winQ2
            cb_unit = ClaimSoundness.unit_one
            cb_rollup = lawAdd
            cb_rung = ClaimSoundness.RObservation
        },
        ClaimSoundness.VObserved,
        [],
        ofText "f-q2",
        { r_num = 500000I; r_den = 1I },
        ClaimSoundness.SUnsigned
    )

expect
    "currency erasure refuses RE3"
    (ClaimSoundness.certify_claim
        {
            ct_id = ofText "c3"
            ct_root = currencyErased
        }
        [ srcQ2 ] = ClaimSoundness.CErr ClaimSoundness.RE3)

let private unqualifiedPartial =
    ClaimSoundness.CNComparison(
        {
            cb_subject = subjWidget
            cb_metric = ofText "revenue"
            cb_window = winMtd
            cb_unit = unitGbp
            cb_rollup = lawAdd
            cb_rung = ClaimSoundness.RComparison
        },
        ClaimSoundness.VCompared,
        [],
        ofText "f-mtd",
        ofText "f-q1",
        subjWidget,
        winQ1,
        ClaimSoundness.CSAbsoluteDifference,
        ClaimSoundness.DDecrease,
        { r_num = -100000I; r_den = 1I },
        ClaimSoundness.SMinus
    )

expect
    "unqualified partial MTD comparison refuses RE7"
    (ClaimSoundness.certify_claim
        {
            ct_id = ofText "c4"
            ct_root = unqualifiedPartial
        }
        [
            {
                srcQ2 with
                    cs_fact_id = ofText "f-mtd"
                    cs_window = winMtd
                    cs_unit = unitGbp
                    cs_value = { r_num = 100000I; r_den = 1I }
                    cs_method_rung = ClaimSoundness.OSome ClaimSoundness.RComparison
            }
            {
                srcQ2 with
                    cs_fact_id = ofText "f-q1"
                    cs_window = winQ1
                    cs_unit = unitGbp
                    cs_value = { r_num = 200000I; r_den = 1I }
                    cs_method_rung = ClaimSoundness.OSome ClaimSoundness.RComparison
            }
        ] = ClaimSoundness.CErr ClaimSoundness.RE7)

let private nonAdditiveSum =
    ClaimSoundness.CNAggregation(
        {
            cb_subject = subjWidget
            cb_metric = ofText "share"
            cb_window = winQ2
            cb_unit = unitPct
            cb_rollup = lawNonAdd
            cb_rung = ClaimSoundness.RObservation
        },
        ClaimSoundness.VObserved,
        [],
        ClaimSoundness.AAcrossSubjects,
        ClaimSoundness.OpUnweightedSum,
        [ ofText "s1"; ofText "s2" ],
        ClaimSoundness.ONone,
        { r_num = 30I; r_den = 1I },
        ClaimSoundness.SUnsigned
    )

expect
    "unweighted sum over nonAdditive ratio refuses RE6"
    (ClaimSoundness.certify_claim
        {
            ct_id = ofText "c5"
            ct_root = nonAdditiveSum
        }
        [
            {
                srcQ2 with
                    cs_fact_id = ofText "s1"
                    cs_metric = ofText "share"
                    cs_unit = unitPct
                    cs_rollup = lawNonAdd
                    cs_value = { r_num = 10I; r_den = 1I }
            }
            {
                srcQ2 with
                    cs_fact_id = ofText "s2"
                    cs_metric = ofText "share"
                    cs_unit = unitPct
                    cs_rollup = lawNonAdd
                    cs_value = { r_num = 20I; r_den = 1I }
            }
        ] = ClaimSoundness.CErr ClaimSoundness.RE6)

printfn "Fable Custard ClaimSoundness oracle: 5/5 checks passed"
