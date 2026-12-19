/// Shared pure-F# parity checks (.NET and Fable/Node) and .NET Expecto + package tests for `Fuaran.Facts.Trust`.
module Fuaran.Facts.Tests.FactTrustTests

open Fuaran.Facts
open Fuaran.Facts.Trust
open Fuaran.Trust

let private d = DecimalText.parse
let private ts = Instant.parse

let private subject: SubjectRef = {
    Hierarchy = "product"
    Path = [ "acme"; "widget-x" ]
}

let private period: TemporalExtent = {
    From = ts "2026-04-01T00:00:00Z"
    To = ts "2026-07-01T00:00:00Z"
    Label = Some "Q2-2026"
}

let private asOf0 = ts "2026-07-02T06:00:00Z"
let private asOf1 = ts "2026-07-03T06:00:00Z"

let private paramHash =
    "sha256:ffaf48da5032d34dffdd6cbd98f6190bfb534d309c233e434cfbf0c0b4314d51"

let private seriesHashA =
    "sha256:1a682bcc89e6417f401d90a50051940f24f2d52cd06efd117ec522a9bbf0adaa"

let private orphanHash =
    "sha256:24784b6201704fe16bf715429e781c2c6b0b8dfe138f68d3bd976eec0e72ad0c"

let private mkFactWith
    (metricId: string)
    (asOf: Instant)
    (methodRef: MethodRef)
    (value: FactValue)
    (disclosure: Fuaran.Facts.Disclosure)
    (inputs: string list)
    (supersedes: string option)
    : Fact =
    let evidence: Evidence = {
        ResultRef = None
        InputHashes = inputs
        TriggerRef = None
    }

    let draft: Fact = {
        FactId = ""
        Subject = subject
        Metric = MetricRef metricId
        Value = value
        Period = period
        AsOf = asOf
        Method = methodRef
        Evidence = evidence
        Confidence = None
        Supersedes = supersedes
        Disclosure = disclosure
    }

    {
        draft with
            FactId = Fact.computeFor draft
    }

let private mkFact
    (metricId: string)
    (methodRef: MethodRef)
    (value: FactValue)
    (disclosure: Fuaran.Facts.Disclosure)
    (inputs: string list)
    : Fact =
    mkFactWith metricId asOf0 methodRef value disclosure inputs None

let private mapOfFacts (items: Fact list) : Map<string, Fact> =
    items |> List.map (fun f -> f.FactId, f) |> Map.ofList

let private samplePolicyDoc: TrustPolicyDocument = {
    FormatVersion = 1
    DocumentId = "facts-trust-companion-policy"
    EffectPolicy = None
    ViewerLevels = [ "member"; "lead"; "executive" ]
    Surfaces = [ "report"; "assistant"; "internal-audit" ]
    Purposes = [ "reporting"; "forecasting" ]
    AdHocPermittedSurfaces = Set.singleton "internal-audit"
    Policies =
        Map.ofList [
            "plain-hold",
            {
                PolicyRef = "plain-hold"
                Mode = TrustMode.Plain
                PermittedSurfaces = Set.singleton "internal-audit"
                PermittedPurposes = Some(Set.singleton "reporting")
                MinimumViewerLevel = Some "lead"
                ContributorScope = None
            }
            "partner-a",
            {
                PolicyRef = "partner-a"
                Mode = TrustMode.TaintPropagating
                PermittedSurfaces = Set.singleton "internal-audit"
                PermittedPurposes = None
                MinimumViewerLevel = Some "executive"
                ContributorScope = Some "party-a"
            }
            "partner-b",
            {
                PolicyRef = "partner-b"
                Mode = TrustMode.TaintPropagating
                PermittedSurfaces = Set.singleton "internal-audit"
                PermittedPurposes = None
                MinimumViewerLevel = None
                ContributorScope = Some "party-b"
            }
            "unscoped-taint",
            {
                PolicyRef = "unscoped-taint"
                Mode = TrustMode.TaintPropagating
                PermittedSurfaces = Set.singleton "internal-audit"
                PermittedPurposes = None
                MinimumViewerLevel = None
                ContributorScope = None
            }
        ]
    DeclassificationRoutines =
        Map.ofList [
            "aggregate-over-k",
            {
                OperationId = "aggregate-over-k"
                Versions = Set.singleton "2.0"
                AcceptedScopes = Set.ofList [ "party-a"; "party-b" ]
                Rationale = "k-anonymous rollup v2.0"
                BudgetKey = Some "daily-rollup"
            }
            "party-a-only-rollup",
            {
                OperationId = "party-a-only-rollup"
                Versions = Set.empty
                AcceptedScopes = Set.singleton "party-a"
                Rationale = "accepted only by party-a"
                BudgetKey = None
            }
        ]
    Budgets = Map.ofList [ "daily-rollup", 2L ]
}

let private reportCtx =
    EgressContext.create "report" (Some "reporting") (Some "member")

let private leadAuditCtx =
    EgressContext.create "internal-audit" (Some "reporting") (Some "lead")

let private checkEqual (label: string) (expected: 'a) (actual: 'a) : string option =
    if actual = expected then
        None
    else
        Some(sprintf "%s: expected %A, got %A" label expected actual)

let private checkTrue (label: string) (cond: bool) : string option =
    if cond then
        None
    else
        Some(sprintf "%s: expected true" label)

let private allSome (checks: string option list) : string option =
    match checks |> List.choose id with
    | [] -> None
    | errs -> Some(String.concat "; " errs)

/// Shared deterministic checks executed identically on .NET 10 and Fable / Node.
let parityCases: (string * (unit -> string option)) list = [
    "Disclosure <-> TrustClassification mapping and direct egress",
    (fun () ->
        let fSurf =
            mkFact "revenue" (HumanAsserted "analyst") (Scalar(d "100.00")) Fuaran.Facts.Disclosure.Surfaceable []

        let fInt =
            mkFact "cost" (HumanAsserted "analyst") (Scalar(d "42.00")) Fuaran.Facts.Disclosure.Internal []

        let fPlain =
            mkFact
                "margin"
                (HumanAsserted "analyst")
                (Scalar(d "58.00"))
                (Fuaran.Facts.Disclosure.Restricted "plain-hold")
                []

        let fUnknown =
            mkFact
                "secret"
                (HumanAsserted "analyst")
                (Scalar(d "99.00"))
                (Fuaran.Facts.Disclosure.Restricted "unregistered-policy")
                []

        allSome [
            checkEqual
                "Surfaceable"
                TrustClassification.Surfaceable
                (FactTrust.ofDisclosure Fuaran.Facts.Disclosure.Surfaceable)
            checkEqual
                "Internal"
                TrustClassification.Internal
                (FactTrust.ofDisclosure Fuaran.Facts.Disclosure.Internal)
            checkEqual
                "Restricted"
                (TrustClassification.Restricted "partner-a")
                (FactTrust.ofDisclosure (Fuaran.Facts.Disclosure.Restricted "partner-a"))
            checkEqual
                "roundtrip Surfaceable"
                Fuaran.Facts.Disclosure.Surfaceable
                (FactTrust.toDisclosure TrustClassification.Surfaceable)
            checkEqual
                "roundtrip Internal"
                Fuaran.Facts.Disclosure.Internal
                (FactTrust.toDisclosure TrustClassification.Internal)
            checkEqual
                "roundtrip Restricted"
                (Fuaran.Facts.Disclosure.Restricted "partner-a")
                (FactTrust.toDisclosure (TrustClassification.Restricted "partner-a"))
            checkEqual
                "direct Surfaceable"
                DisclosureVerdict.Disclosable
                (FactTrust.evaluateDirect samplePolicyDoc reportCtx fSurf)
            checkEqual
                "direct Internal"
                (DisclosureVerdict.NotDisclosable "Internal")
                (FactTrust.evaluateDirect samplePolicyDoc leadAuditCtx fInt)
            checkEqual
                "direct Restricted denied at report"
                (DisclosureVerdict.NotDisclosable "plain-hold")
                (FactTrust.evaluateDirect samplePolicyDoc reportCtx fPlain)
            checkEqual
                "direct Restricted permitted at internal-audit for lead with reporting purpose"
                DisclosureVerdict.Disclosable
                (FactTrust.evaluateDirect samplePolicyDoc leadAuditCtx fPlain)
            checkEqual
                "direct Restricted unknown fails closed"
                (DisclosureVerdict.NotDisclosable "unregistered-policy")
                (FactTrust.evaluateDirect samplePolicyDoc leadAuditCtx fUnknown)
        ])

    "Computed vs HumanAsserted and Imported declassifier projection and version narrowing",
    (fun () ->
        let upstream =
            mkFact "raw" (HumanAsserted "source") (Scalar(d "500.00")) (Fuaran.Facts.Disclosure.Restricted "partner-a") []

        let computedV2 =
            mkFact
                "rollup-v2"
                (Computed("aggregate-over-k", "2.0", paramHash))
                (Scalar(d "500.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId upstream.FactId ]

        let computedV1 =
            mkFact
                "rollup-v1"
                (Computed("aggregate-over-k", "1.0", paramHash))
                (Scalar(d "500.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId upstream.FactId ]

        let computedEmptyVer =
            mkFact
                "rollup-unversioned"
                (Computed("aggregate-over-k", "", paramHash))
                (Scalar(d "500.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId upstream.FactId ]

        // Attacker probes: HumanAsserted and Imported using the routine's exact name must NEVER declassify.
        let spoofedHuman =
            mkFact
                "spoof-human"
                (HumanAsserted "aggregate-over-k")
                (Scalar(d "500.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId upstream.FactId ]

        let spoofedImport =
            mkFact
                "spoof-import"
                (Imported "aggregate-over-k")
                (Scalar(d "500.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId upstream.FactId ]

        let facts =
            mapOfFacts [
                upstream
                computedV2
                computedV1
                computedEmptyVer
                spoofedHuman
                spoofedImport
            ]

        let nV2 = FactTrust.toNode computedV2
        let nEmpty = FactTrust.toNode computedEmptyVer
        let nHuman = FactTrust.toNode spoofedHuman
        let nImport = FactTrust.toNode spoofedImport

        let evalV2 =
            FactTrust.evaluateFact samplePolicyDoc reportCtx facts computedV2.FactId

        let evalV1 =
            FactTrust.evaluateFact samplePolicyDoc reportCtx facts computedV1.FactId

        let evalEmpty =
            FactTrust.evaluateFact samplePolicyDoc reportCtx facts computedEmptyVer.FactId

        let evalHuman =
            FactTrust.evaluateFact samplePolicyDoc reportCtx facts spoofedHuman.FactId

        let evalImport =
            FactTrust.evaluateFact samplePolicyDoc reportCtx facts spoofedImport.FactId

        allSome [
            checkEqual "Computed(op, 2.0) Operation" (Some("aggregate-over-k", Some "2.0")) nV2.Operation
            checkEqual "Computed(op, '') Operation" (Some("aggregate-over-k", None)) nEmpty.Operation
            checkEqual "HumanAsserted Operation" None nHuman.Operation
            checkEqual "Imported Operation" None nImport.Operation
            checkEqual "v2.0 clears taint" DisclosureVerdict.Disclosable evalV2.Verdict
            checkEqual
                "v2.0 records crossing version"
                [ computedV2.FactId, Some "2.0" ]
                (evalV2.Taint
                 |> Option.map (fun t -> t.Crossings |> List.map (fun c -> c.NodeId, c.OperationVersion))
                 |> Option.defaultValue [])
            checkEqual
                "v1.0 refused under version-narrowed routine"
                (DisclosureVerdict.NotDisclosable "multi-party-unsatisfied:party-a")
                evalV1.Verdict
            checkEqual
                "empty version refused under version-narrowed routine"
                (DisclosureVerdict.NotDisclosable "multi-party-unsatisfied:party-a")
                evalEmpty.Verdict
            checkEqual
                "HumanAsserted never declassifies"
                (DisclosureVerdict.NotDisclosable "multi-party-unsatisfied:party-a")
                evalHuman.Verdict
            checkEqual
                "Imported never declassifies"
                (DisclosureVerdict.NotDisclosable "multi-party-unsatisfied:party-a")
                evalImport.Verdict
        ])

    "Supersedes within-lineage correction is never a derivation taint conduit",
    (fun () ->
        let initialTainted =
            mkFactWith
                "series-metric"
                asOf0
                (HumanAsserted "analyst")
                (Series(ContentAddress seriesHashA, None))
                (Fuaran.Facts.Disclosure.Restricted "unscoped-taint")
                []
                None

        let supersedingClean =
            mkFactWith
                "series-metric"
                asOf1
                (HumanAsserted "analyst")
                (Scalar(d "125.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                []
                (Some initialTainted.FactId)

        let derivedFromOldSeries =
            mkFactWith
                "derived-from-superseded"
                asOf1
                (Computed("sum", "1.0", paramHash))
                (Scalar(d "125.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ seriesHashA ]
                None

        let facts = mapOfFacts [ initialTainted; supersedingClean; derivedFromOldSeries ]
        let nodeClean = FactTrust.toNode supersedingClean
        let graph = FactTrust.buildGraph facts

        let taintClean =
            FactTrust.analyzeGraph samplePolicyDoc facts supersedingClean.FactId

        let evalClean =
            FactTrust.evaluateFact samplePolicyDoc reportCtx facts supersedingClean.FactId

        let evalDerived =
            FactTrust.evaluateFact samplePolicyDoc reportCtx facts derivedFromOldSeries.FactId

        allSome [
            checkEqual "Supersedes set on fact" (Some initialTainted.FactId) supersedingClean.Supersedes
            checkEqual "toNode UpstreamIds excludes Supersedes" [] nodeClean.UpstreamIds
            checkEqual "buildGraph UpstreamIds excludes Supersedes" [] graph[supersedingClean.FactId].UpstreamIds
            checkEqual "Supersedes carries zero inherited taint" [] taintClean.InheritedPolicyRefs
            checkEqual "Supersedes raises zero findings" [] taintClean.Findings
            checkEqual "Superseding clean fact discloses" DisclosureVerdict.Disclosable evalClean.Verdict
            checkEqual
                "Fact derived from superseded fact's Series output still inherits taint"
                (DisclosureVerdict.NotDisclosable "unscoped-taint")
                evalDerived.Verdict
        ])

    "FactInput computed lineage vs SeriesAddress inferred lineage findings and multi-party conjunction",
    (fun () ->
        let leafA =
            mkFact
                "raw-a"
                (Computed("load", "1.0", paramHash))
                (Scalar(d "10.00"))
                (Fuaran.Facts.Disclosure.Restricted "partner-a")
                []

        let leafB =
            mkFact
                "raw-b"
                (Computed("load", "1.0", paramHash))
                (Scalar(d "20.00"))
                (Fuaran.Facts.Disclosure.Restricted "partner-b")
                []

        let leafPlain =
            mkFact
                "raw-plain"
                (Computed("load", "1.0", paramHash))
                (Scalar(d "30.00"))
                (Fuaran.Facts.Disclosure.Restricted "plain-hold")
                []

        let derivedFactInputs =
            mkFact
                "total-named"
                (Computed("combine", "1.0", paramHash))
                (Scalar(d "60.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [
                    FactInput.ofFactId leafA.FactId
                    FactInput.ofFactId leafB.FactId
                    FactInput.ofFactId leafPlain.FactId
                ]

        let partialDeclass =
            mkFact
                "partial-rollup"
                (Computed("party-a-only-rollup", "1.0", paramHash))
                (Scalar(d "60.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId derivedFactInputs.FactId ]

        let seriesA =
            mkFact
                "series-a"
                (Computed("extract", "1.0", paramHash))
                (Series(ContentAddress seriesHashA, None))
                (Fuaran.Facts.Disclosure.Restricted "partner-a")
                []

        let seriesB =
            mkFact
                "series-b"
                (Computed("extract", "1.0", paramHash))
                (Series(HostKey "objects/panel@v4", Some "blob://panel-v4"))
                (Fuaran.Facts.Disclosure.Restricted "partner-b")
                []

        let seriesJoin =
            mkFact
                "series-join"
                (Computed("join-series", "1.0", paramHash))
                (Scalar(d "30.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ seriesHashA; "objects/panel@v4" ]

        let topOverSeriesJoin =
            mkFact
                "top-over-join"
                (Computed("top-metric", "1.0", paramHash))
                (Scalar(d "30.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId seriesJoin.FactId ]

        let orphanDerived =
            mkFact
                "orphan-derived"
                (Computed("ad-hoc-calc", "1.0", paramHash))
                (Scalar(d "7.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ orphanHash ]

        let facts =
            mapOfFacts [
                leafA
                leafB
                leafPlain
                derivedFactInputs
                partialDeclass
                seriesA
                seriesB
                seriesJoin
                topOverSeriesJoin
                orphanDerived
            ]

        let namedOutcome =
            FactTrust.analyzeGraph samplePolicyDoc facts derivedFactInputs.FactId

        let partialOutcome =
            FactTrust.analyzeGraph samplePolicyDoc facts partialDeclass.FactId

        let seriesOutcome = FactTrust.analyzeGraph samplePolicyDoc facts seriesJoin.FactId

        let chainedOutcome =
            FactTrust.analyzeGraph samplePolicyDoc facts topOverSeriesJoin.FactId

        let orphanOutcome =
            FactTrust.analyzeGraph samplePolicyDoc facts orphanDerived.FactId

        let orphanComputed =
            FactTrust.analyzeGraphWithLineage
                samplePolicyDoc
                (Map.ofList [ orphanDerived.FactId, TaintLabel.ofPolicyRefs [ "partner-a"; "partner-b" ] ])
                facts
                orphanDerived.FactId

        allSome [
            checkEqual
                "FactInput joins TaintPropagating policies and excludes Plain"
                (TaintLabel.ofPolicyRefs [ "partner-a"; "partner-b" ])
                namedOutcome.InheritedLabel
            checkEqual "FactInput preserves nearest-first PolicyRef" (Some "partner-a") namedOutcome.InheritedPolicyRef
            checkEqual "FactInput computed lineage emits zero Findings" [] namedOutcome.Findings
            checkEqual
                "Partial party-a routine leaves party-b unsatisfied"
                [ "party-b" ]
                partialOutcome.UnsatisfiedScopes
            checkEqual
                "Partial party-a routine retains ContributorScopes for both parties"
                [ "party-a"; "party-b" ]
                partialOutcome.ContributorScopes
            checkEqual "Chained FactInput emits zero Findings" [] partialOutcome.Findings
            checkEqual
                "SeriesAddress (ContentAddress + HostKey) propagates both taints"
                [ "party-a"; "party-b" ]
                seriesOutcome.UnsatisfiedScopes
            checkEqual
                "SeriesAddress derivation emits LineageInferred for seriesJoin"
                [ TrustFinding.LineageInferred [ seriesJoin.FactId ] ]
                seriesOutcome.Findings
            checkEqual
                "FactInput -> SeriesAddress chain attributes LineageInferred solely to seriesJoin"
                [ TrustFinding.LineageInferred [ seriesJoin.FactId ] ]
                chainedOutcome.Findings
            checkEqual
                "Orphan non-FactInput evidence emits LineageInferred"
                [ TrustFinding.LineageInferred [ orphanDerived.FactId ] ]
                orphanOutcome.Findings
            checkEqual "ComputedLineage override clears LineageInferred on orphan fact" [] orphanComputed.Findings
            checkEqual
                "ComputedLineage override enforces computed multi-party taint"
                [ "party-a"; "party-b" ]
                orphanComputed.UnsatisfiedScopes
        ])

    "Pure crossing budgets, toDisclosedFact -> DisclosedItem, ModelInput admission, and withheld value suppression",
    (fun () ->
        let secretScalar = "987654.32"

        let taintedLeaf =
            mkFact
                "secret-revenue"
                (HumanAsserted "source")
                (Scalar(d secretScalar))
                (Fuaran.Facts.Disclosure.Restricted "partner-a")
                []

        let internalFact =
            mkFact
                "internal-note"
                (HumanAsserted "source")
                (Categorical "CONFIDENTIAL-TOKEN-77")
                Fuaran.Facts.Disclosure.Internal
                []

        let leakedChild =
            mkFact
                "tainted-surfaceable"
                (Computed("passthrough", "1.0", paramHash))
                (Scalar(d secretScalar))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId taintedLeaf.FactId ]

        let declassifiedRollup =
            mkFact
                "approved-rollup"
                (Computed("aggregate-over-k", "2.0", paramHash))
                (Scalar(d "21240.00"))
                Fuaran.Facts.Disclosure.Surfaceable
                [ FactInput.ofFactId taintedLeaf.FactId ]

        let gbpUnit =
            match MetricUnit.tryParse "[GBP]" with
            | Ok u -> u
            | Error r -> failwith (Refusal.describe r)

        let revenueMetric: MetricDefinition = {
            Id = "approved-rollup"
            Name = "Approved Rollup"
            Unit = gbpUnit
            Dimensionality = "currency"
            Direction = HigherIsBetter
            DisplayFormat = {
                Style = Currency
                FractionDigits = Some 0
                Grouping = true
            }
            Staleness = UntilSuperseded
            ProducingOperation = Some "aggregate-over-k"
            CanonicalMethod = None
            RollUp = None
            Context = None
            TemporalRollUp = None
            RecomputePolicy = None
        }

        let scopeA =
            match ResolvedScope.tryCreate "tenant-alpha" with
            | Ok s -> s
            | Error e -> failwith e

        let scopeB =
            match ResolvedScope.tryCreate "tenant-beta" with
            | Ok s -> s
            | Error e -> failwith e

        let facts =
            mapOfFacts [ taintedLeaf; internalFact; leakedChild; declassifiedRollup ]

        let itemRollup, evalBudgetOk =
            FactTrust.toDisclosedFactWith
                samplePolicyDoc
                reportCtx
                scopeA
                (Some revenueMetric)
                Map.empty
                (Map.ofList [ "daily-rollup", 1L ])
                facts
                declassifiedRollup.FactId

        let itemBudgetExhausted, evalBudgetExhausted =
            FactTrust.toDisclosedFactWith
                samplePolicyDoc
                reportCtx
                scopeA
                (Some revenueMetric)
                Map.empty
                (Map.ofList [ "daily-rollup", 2L ])
                facts
                declassifiedRollup.FactId

        let itemVerbatim =
            FactTrust.toDisclosedFact samplePolicyDoc reportCtx scopeA facts declassifiedRollup.FactId

        let itemInternal =
            FactTrust.toDisclosedFact samplePolicyDoc leadAuditCtx scopeA facts internalFact.FactId

        let itemRestricted =
            FactTrust.toDisclosedFact samplePolicyDoc reportCtx scopeA facts taintedLeaf.FactId

        let itemTainted =
            FactTrust.toDisclosedFact samplePolicyDoc reportCtx scopeA facts leakedChild.FactId

        let itemUnknown =
            FactTrust.toDisclosedFact samplePolicyDoc reportCtx scopeA facts "missing-fact-id"

        let admittedModel = ModelInput.empty scopeA |> ModelInput.tryAddItem itemRollup
        let wrongScopeModel = ModelInput.empty scopeB |> ModelInput.tryAddItem itemRollup
        let deniedModel = ModelInput.empty scopeA |> ModelInput.tryAddItem itemTainted

        allSome [
            checkEqual "budget 1 -> 2 Disclosable" DisclosureVerdict.Disclosable evalBudgetOk.Verdict
            checkEqual "budget 1 -> 2 UpdatedBudgets" (Map.ofList [ "daily-rollup", 2L ]) evalBudgetOk.UpdatedBudgets
            checkEqual "budget 1 -> 2 ConsumedBudgets" [ "daily-rollup", 1L ] evalBudgetOk.ConsumedBudgets
            checkEqual "rendered currency summary" "£21,240" itemRollup.Summary
            checkEqual "verbatim summary" "21240.00" itemVerbatim.Summary
            checkEqual "DisclosedItem Kind" "fact" itemRollup.Kind
            checkEqual "DisclosedItem Scope" "tenant-alpha" itemRollup.Scope
            checkEqual "DisclosedItem Citations" [ CitationRef.Fact declassifiedRollup.FactId ] itemRollup.Citations
            checkEqual
                "budget ceiling refuses"
                (DisclosureVerdict.NotDisclosable "budget-exhausted:daily-rollup")
                evalBudgetExhausted.Verdict
            checkEqual
                "budget ceiling leaves UpdatedBudgets unchanged"
                (Map.ofList [ "daily-rollup", 2L ])
                evalBudgetExhausted.UpdatedBudgets
            checkEqual "budget-exhausted Summary suppressed" "" itemBudgetExhausted.Summary
            checkEqual "Internal Summary suppressed" "" itemInternal.Summary
            checkEqual "Restricted Summary suppressed" "" itemRestricted.Summary
            checkEqual "Tainted Summary suppressed" "" itemTainted.Summary
            checkEqual "Unknown Summary suppressed" "" itemUnknown.Summary
            checkTrue
                "Secret categorical token absent from denied Internal DisclosedItem"
                (not (itemInternal.Summary.Contains "CONFIDENTIAL-TOKEN-77"))
            checkTrue
                "Secret scalar digits absent from denied Tainted DisclosedItem"
                (not (itemTainted.Summary.Contains secretScalar))
            checkTrue "ModelInput admits disclosable item in matching scope" (Result.isOk admittedModel)
            checkTrue "ModelInput refuses disclosable item in mismatched scope" (Result.isError wrongScopeModel)
            checkTrue "ModelInput refuses withheld item" (Result.isError deniedModel)
        ])
]

/// Execute all shared `FactTrust` parity checks for the Fable / Node leg.
let fableFailures () : (string * string) list =
    parityCases
    |> List.choose (fun (name, run) ->
        match run () with
        | None -> None
        | Some err -> Some(name, err))

#if !FABLE_COMPILER
open System
open System.Diagnostics
open System.IO
open System.IO.Compression
open System.Xml.Linq
open Expecto

let private repoRoot () : string =
    let rec ascend (dir: DirectoryInfo) =
        if isNull dir then
            failwith "Could not locate Fuaran.Facts.slnx above test assembly directory"
        elif File.Exists(Path.Combine(dir.FullName, "Fuaran.Facts.slnx")) then
            dir.FullName
        else
            ascend dir.Parent

    ascend (DirectoryInfo AppContext.BaseDirectory)

let private xmlAttr (name: string) (el: XElement) : string =
    match el.Attribute(XName.Get name) with
    | null -> failwithf "<%s> missing attribute '%s'" el.Name.LocalName name
    | a -> a.Value

let private readBuildProp (root: string) (fileName: string) (propName: string) : string =
    let doc = XDocument.Load(Path.Combine(root, fileName))

    doc.Descendants(XName.Get propName)
    |> Seq.map (fun e -> e.Value.Trim())
    |> Seq.tryHead
    |> Option.defaultWith (fun () -> failwithf "%s declares no <%s>" fileName propName)

let private readPackagePin (root: string) (pkgId: string) : string =
    let coreVer = readBuildProp root "Directory.Packages.props" "FuaranCoreVersion"
    let doc = XDocument.Load(Path.Combine(root, "Directory.Packages.props"))

    doc.Descendants(XName.Get "PackageVersion")
    |> Seq.tryFind (fun el -> xmlAttr "Include" el = pkgId)
    |> Option.map (fun el -> (xmlAttr "Version" el).Replace("$(FuaranCoreVersion)", coreVer))
    |> Option.defaultWith (fun () -> failwithf "Directory.Packages.props declares no PackageVersion for %s" pkgId)

let private packProjectTo (root: string) (relProject: string) (outDir: string) : unit =
    let psi =
        ProcessStartInfo("dotnet", sprintf "pack \"%s\" -c Release -o \"%s\" --nologo" relProject outDir)

    psi.WorkingDirectory <- root
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    psi.UseShellExecute <- false

    use proc = Process.Start psi
    let stdout = proc.StandardOutput.ReadToEnd()
    let stderr = proc.StandardError.ReadToEnd()
    proc.WaitForExit()

    if proc.ExitCode <> 0 then
        failtestf "dotnet pack %s exited %d:\n%s\n%s" relProject proc.ExitCode stdout stderr

let private nuspecDependencies (nupkgPath: string) (packageId: string) : Set<string * string> =
    use zip = ZipFile.OpenRead nupkgPath
    let entry = zip.Entries |> Seq.find (fun e -> e.FullName = packageId + ".nuspec")
    use stream = entry.Open()
    let doc = XDocument.Load stream

    doc.Descendants()
    |> Seq.filter (fun e -> e.Name.LocalName = "dependency")
    |> Seq.map (fun e -> xmlAttr "id" e, xmlAttr "version" e)
    |> Set.ofSeq

let tests =
    testList "Fuaran.Facts.Trust" [
        for name, run in parityCases do
            test name {
                match run () with
                | None -> ()
                | Some err -> failtest err
            }

        test
            "packed Fuaran.Facts.Trust.nupkg carries exact dependencies, net10.0 assembly, README.md, and fable/ sources while Fuaran.Facts stays Trust-free" {
            let root = repoRoot ()
            let ver = readBuildProp root "Directory.Build.props" "Version"

            let tempOut =
                Path.Combine(Path.GetTempPath(), "fuaran-facts-trust-pack-" + Guid.NewGuid().ToString("N"))

            Directory.CreateDirectory tempOut |> ignore

            try
                packProjectTo root "src/Fuaran.Facts/Fuaran.Facts.fsproj" tempOut
                packProjectTo root "src/Fuaran.Facts.Trust/Fuaran.Facts.Trust.fsproj" tempOut

                let factsNupkg = Path.Combine(tempOut, sprintf "Fuaran.Facts.%s.nupkg" ver)
                let trustNupkg = Path.Combine(tempOut, sprintf "Fuaran.Facts.Trust.%s.nupkg" ver)

                Expect.isTrue (File.Exists factsNupkg) "Fuaran.Facts.nupkg emitted"
                Expect.isTrue (File.Exists trustNupkg) "Fuaran.Facts.Trust.nupkg emitted"

                let expectedFactsDeps =
                    set [
                        "FSharp.Core", readPackagePin root "FSharp.Core"
                        "Fuaran.Core.Text", readPackagePin root "Fuaran.Core.Text"
                        "Fuaran.Core.Unit", readPackagePin root "Fuaran.Core.Unit"
                    ]

                Expect.equal
                    (nuspecDependencies factsNupkg "Fuaran.Facts")
                    expectedFactsDeps
                    "Fuaran.Facts keeps its Core-only dependency floor with zero Fuaran.Trust dependency"

                let expectedCompanionDeps =
                    set [
                        "FSharp.Core", readPackagePin root "FSharp.Core"
                        "Fuaran.Facts", ver
                        "Fuaran.Trust", readPackagePin root "Fuaran.Trust"
                    ]

                Expect.equal
                    (nuspecDependencies trustNupkg "Fuaran.Facts.Trust")
                    expectedCompanionDeps
                    "Fuaran.Facts.Trust depends strictly on FSharp.Core, Fuaran.Facts, and Fuaran.Trust"

                use zip = ZipFile.OpenRead trustNupkg

                let entries =
                    zip.Entries |> Seq.map (fun e -> e.FullName.Replace('\\', '/')) |> Set.ofSeq

                Expect.isTrue
                    (entries.Contains "lib/net10.0/Fuaran.Facts.Trust.dll")
                    "packs lib/net10.0/Fuaran.Facts.Trust.dll"

                Expect.isTrue
                    (entries.Contains "lib/net10.0/Fuaran.Facts.Trust.xml")
                    "packs lib/net10.0/Fuaran.Facts.Trust.xml"

                Expect.isTrue (entries.Contains "README.md") "packs README.md"

                Expect.isTrue
                    (entries.Contains "fable/Fuaran.Facts.Trust.fsproj")
                    "packs fable/Fuaran.Facts.Trust.fsproj"

                let fsprojDoc =
                    XDocument.Load(Path.Combine(root, "src", "Fuaran.Facts.Trust", "Fuaran.Facts.Trust.fsproj"))

                let compiledFiles =
                    fsprojDoc.Descendants(XName.Get "Compile")
                    |> Seq.map (xmlAttr "Include")
                    |> List.ofSeq

                Expect.isNonEmpty compiledFiles "Fuaran.Facts.Trust.fsproj declares compiled F# sources"

                for srcFile in compiledFiles do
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
