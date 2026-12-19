// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.Facts.Trust

open Fuaran.Facts
open Fuaran.Trust

/// Helpers for explicit fact-to-fact lineage references (`fact:<factId>`) carried in `Evidence.InputHashes`.
[<RequireQualifiedAccess>]
module FactInput =

    /// Prefix carried by every explicit fact-to-fact evidence entry.
    [<Literal>]
    let Prefix = "fact:"

    /// Format an explicit fact-to-fact evidence entry for `factId`.
    let ofFactId (factId: string) : string =
        Prefix + (if isNull factId then "" else factId)

    /// Extract the referenced fact identifier when `entry` begins with `fact:` and names a non-empty identifier.
    let tryFactId (entry: string) : string option =
        if
            not (isNull entry)
            && entry.Length > 5
            && entry[0] = 'f'
            && entry[1] = 'a'
            && entry[2] = 'c'
            && entry[3] = 't'
            && entry[4] = ':'
        then
            Some(entry.Substring 5)
        else
            None

    /// Extract all explicit fact identifiers named in `inputs`, preserving their declared order.
    let factIdsOf (inputs: string list) : string list = inputs |> List.choose tryFactId

    /// Extract all non-`fact:` evidence entries in `inputs` (data-object hashes or series addresses whose producers are inferred).
    let inferredInputsOf (inputs: string list) : string list =
        inputs |> List.filter (tryFactId >> Option.isNone)

/// Pure, Fable-clean companion projection from `Fuaran.Facts` onto Fact-free `Fuaran.Trust`.
[<RequireQualifiedAccess>]
module FactTrust =

    /// Locale-independent UTF-16 code-unit ordinal comparison matching .NET `String.CompareOrdinal` and JavaScript string ordering.
    let private compareOrdinal (left: string) (right: string) : int =
        let a = if isNull left then "" else left
        let b = if isNull right then "" else right
        let minLen = min a.Length b.Length
        let mutable i = 0
        let mutable diff = 0

        while i < minLen && diff = 0 do
            diff <- compare (int a[i]) (int b[i])
            i <- i + 1

        if diff <> 0 then diff else compare a.Length b.Length

    /// Project `Fuaran.Facts.Disclosure` onto `Fuaran.Trust.TrustClassification`.
    let ofDisclosure (disclosure: Fuaran.Facts.Disclosure) : TrustClassification =
        match disclosure with
        | Fuaran.Facts.Disclosure.Surfaceable -> TrustClassification.Surfaceable
        | Fuaran.Facts.Disclosure.Internal -> TrustClassification.Internal
        | Fuaran.Facts.Disclosure.Restricted policyRef -> TrustClassification.Restricted policyRef

    /// Project `Fuaran.Trust.TrustClassification` back onto `Fuaran.Facts.Disclosure`.
    let toDisclosure (classification: TrustClassification) : Fuaran.Facts.Disclosure =
        match classification with
        | TrustClassification.Surfaceable -> Fuaran.Facts.Disclosure.Surfaceable
        | TrustClassification.Internal -> Fuaran.Facts.Disclosure.Internal
        | TrustClassification.Restricted policyRef -> Fuaran.Facts.Disclosure.Restricted policyRef

    /// Extract deterministic `(operationId, version option)` declassifier metadata from `MethodRef`.
    /// `HumanAsserted` and `Imported` facts are never deterministic operations and yield `None`.
    let operationOf (methodRef: MethodRef) : (string * string option) option =
        match methodRef with
        | Computed(operationId, version, _) ->
            if isNull operationId || operationId.Length = 0 then
                None
            else
                let verOpt =
                    if isNull version || version.Length = 0 then
                        None
                    else
                        Some version

                Some(operationId, verOpt)
        | HumanAsserted _
        | Imported _ -> None

    /// Return the produced `SeriesAddress.Text` when `fact.Value` is `FactValue.Series`, or `None` for all other value shapes.
    let seriesAddressOf (fact: Fact) : string option =
        match fact.Value with
        | Series(address, _) -> Some address.Text
        | Scalar _
        | Interval _
        | Distribution _
        | Categorical _
        | Absent _ -> None

    /// Build the reverse lookup from `SeriesAddress.Text` to the ordered producing fact identifiers in `facts`.
    let seriesProducers (facts: Map<string, Fact>) : Map<string, string list> =
        facts
        |> Map.toList
        |> List.choose (fun (factId, fact) -> seriesAddressOf fact |> Option.map (fun addr -> addr, factId))
        |> List.groupBy fst
        |> List.map (fun (addr, pairs) -> addr, pairs |> List.map snd)
        |> Map.ofList

    /// Project a `Fact` onto a `TrustNode` using a precomputed `SeriesAddress.Text -> factId list` producer index.
    /// Preserves `MethodRef.Computed(operationId, version, _)` metadata, explicit `FactInput` (`fact:<id>`) computed
    /// lineage edges, and `SeriesAddress` inferred derivation edges, while never treating `Fact.Supersedes`
    /// within-lineage corrections as derivation taint conduits.
    let toNodeWithProducers (producers: Map<string, string list>) (fact: Fact) : TrustNode =
        let named = FactInput.factIdsOf fact.Evidence.InputHashes

        let inferred =
            FactInput.inferredInputsOf fact.Evidence.InputHashes
            |> List.collect (fun input -> producers.TryFind input |> Option.defaultValue [])

        {
            NodeId = fact.FactId
            Classification = ofDisclosure fact.Disclosure
            Operation = operationOf fact.Method
            UpstreamIds = (named @ inferred) |> List.distinct
            IsAdHocScratch = false
        }

    /// Project a single `Fact` onto a `TrustNode` (carrying explicit `FactInput` edges from `fact.Evidence.InputHashes`;
    /// `Fact.Supersedes` is never included in `UpstreamIds`).
    let toNode (fact: Fact) : TrustNode = toNodeWithProducers Map.empty fact

    /// Project a `Map<string, Fact>` scope onto a `Map<string, TrustNode>` derivation graph,
    /// linking both explicit `FactInput` (`fact:<id>`) edges and `SeriesAddress` producer edges while excluding `Supersedes`.
    let buildGraph (facts: Map<string, Fact>) : Map<string, TrustNode> =
        let producers = seriesProducers facts

        facts
        |> Map.map (fun factId fact ->
            let node = toNodeWithProducers producers fact

            if node.NodeId = factId then
                node
            else
                { node with NodeId = factId })

    /// Compute Fact-accurate `TrustFinding` qualifications over the walked derivation subgraph from `targetId`:
    /// explicit `FactInput` (`fact:<id>`) edges are computed fact-to-fact lineage and raise no `LineageInferred`
    /// finding, whereas any reached node lacking a `computedLineage` override that carries non-`FactInput`
    /// `Evidence.InputHashes` (`SeriesAddress`-linked or orphan data-object hashes) is reported in `LineageInferred`.
    let private computeFactFindings
        (computedLineage: Map<string, TaintLabel>)
        (facts: Map<string, Fact>)
        (graph: Map<string, TrustNode>)
        (targetId: string)
        : TrustFinding list =
        let mutable memoVisited: Set<string> = Set.empty
        let mutable inferredIds: Set<string> = Set.empty

        let rec inspectInputs (visiting: Set<string>) (nodeId: string) =
            if not (computedLineage.ContainsKey nodeId) then
                match facts.TryFind nodeId with
                | Some fact ->
                    if not (FactInput.inferredInputsOf fact.Evidence.InputHashes).IsEmpty then
                        inferredIds <- inferredIds.Add nodeId
                | None -> ()

                match graph.TryFind nodeId with
                | None -> ()
                | Some node ->
                    for upId in node.UpstreamIds do
                        visitNode visiting upId

        and visitNode (visiting: Set<string>) (nodeId: string) =
            if not (memoVisited.Contains nodeId) && not (visiting.Contains nodeId) then
                match graph.TryFind nodeId with
                | None -> ()
                | Some _ ->
                    inspectInputs (visiting.Add nodeId) nodeId
                    memoVisited <- memoVisited.Add nodeId

        if not (isNull targetId) && targetId.Length > 0 && facts.ContainsKey targetId then
            inspectInputs (Set.singleton targetId) targetId

        if Set.isEmpty inferredIds then
            []
        else
            [
                TrustFinding.LineageInferred(inferredIds |> Set.toList |> List.sortWith compareOrdinal)
            ]

    /// Evaluate a single `Fact`'s own `Disclosure` classification directly against `doc` and `context` without derivation taint.
    let evaluateDirect (doc: TrustPolicyDocument) (context: EgressContext) (fact: Fact) : DisclosureVerdict =
        DisclosureEgress.evaluate doc context (ofDisclosure fact.Disclosure)

    /// Analyse derivation taint reaching `targetId` across `facts` under `doc` and optional precomputed `computedLineage`,
    /// preserving exact `FactInput` (computed) vs `SeriesAddress` / non-`FactInput` (`LineageInferred`) lineage findings.
    let analyzeGraphWithLineage
        (doc: TrustPolicyDocument)
        (computedLineage: Map<string, TaintLabel>)
        (facts: Map<string, Fact>)
        (targetId: string)
        : TaintOutcome =
        let graph = buildGraph facts
        let outcome = TrustTaint.analyze doc computedLineage graph targetId

        {
            outcome with
                Findings = computeFactFindings computedLineage facts graph targetId
        }

    /// Analyse derivation taint reaching `targetId` across `facts` under `doc` with no external transform `computedLineage`.
    let analyzeGraph (doc: TrustPolicyDocument) (facts: Map<string, Fact>) (targetId: string) : TaintOutcome =
        analyzeGraphWithLineage doc Map.empty facts targetId

    /// Evaluate `targetId` across `facts` through `TrustGate.evaluateNode` (own classification, derivation taint,
    /// `AdHocDerived` surface check, and pure crossing budgets) with explicit `computedLineage` and `budgetSnapshot`.
    let evaluateFactWith
        (doc: TrustPolicyDocument)
        (context: EgressContext)
        (computedLineage: Map<string, TaintLabel>)
        (budgetSnapshot: Map<string, int64>)
        (facts: Map<string, Fact>)
        (targetId: string)
        : DisclosureEvaluation =
        let graph = buildGraph facts

        let eval =
            TrustGate.evaluateNode doc context computedLineage graph budgetSnapshot targetId

        match eval.Taint with
        | None -> eval
        | Some taint ->
            let adjusted = {
                taint with
                    Findings = computeFactFindings computedLineage facts graph targetId
            }

            { eval with Taint = Some adjusted }

    /// Evaluate `targetId` across `facts` through `TrustGate.evaluateNode` with empty `computedLineage` and `budgetSnapshot`.
    let evaluateFact
        (doc: TrustPolicyDocument)
        (context: EgressContext)
        (facts: Map<string, Fact>)
        (targetId: string)
        : DisclosureEvaluation =
        evaluateFactWith doc context Map.empty Map.empty facts targetId

    /// Construct a scope-bound `Fuaran.Trust.DisclosedItem` (`Kind = "fact"`, `CitationRef.Fact fact.FactId`)
    /// from an explicit rendered summary and `verdict`, suppressing `Summary` to `""` whenever `verdict` is `NotDisclosable`.
    let discloseFact
        (scope: ResolvedScope)
        (renderedSummary: string)
        (verdict: DisclosureVerdict)
        (fact: Fact)
        : DisclosedItem =
        let safeId = if isNull fact.FactId then "" else fact.FactId

        let summary =
            match verdict with
            | DisclosureVerdict.Disclosable -> if isNull renderedSummary then "" else renderedSummary
            | DisclosureVerdict.NotDisclosable _ -> ""

        let citations =
            if safeId.Length = 0 then
                []
            else
                [ CitationRef.Fact safeId ]

        DisclosedItem.create scope safeId "fact" summary None verdict citations []

    /// Evaluate `targetId` across `facts` (with optional `MetricDefinition` for `FactRendering.renderFor`,
    /// `computedLineage`, and `budgetSnapshot`) and project it to a scope-bound `Fuaran.Trust.DisclosedItem`
    /// paired with its `DisclosureEvaluation`. Withheld or unknown facts carry an empty `Summary`.
    let toDisclosedFactWith
        (doc: TrustPolicyDocument)
        (context: EgressContext)
        (scope: ResolvedScope)
        (metric: MetricDefinition option)
        (computedLineage: Map<string, TaintLabel>)
        (budgetSnapshot: Map<string, int64>)
        (facts: Map<string, Fact>)
        (targetId: string)
        : DisclosedItem * DisclosureEvaluation =
        let eval =
            evaluateFactWith doc context computedLineage budgetSnapshot facts targetId

        let safeId = if isNull targetId then "" else targetId

        let item =
            match facts.TryFind safeId with
            | Some fact ->
                let rendered =
                    match eval.Verdict with
                    | DisclosureVerdict.Disclosable -> FactRendering.renderFor metric fact.Value
                    | DisclosureVerdict.NotDisclosable _ -> ""

                discloseFact scope rendered eval.Verdict fact
            | None ->
                let citations =
                    if safeId.Length = 0 then
                        []
                    else
                        [ CitationRef.Fact safeId ]

                DisclosedItem.create scope safeId "fact" "" None eval.Verdict citations []

        item, eval

    /// Evaluate `targetId` across `facts` against `doc` and `context` and project it directly to a scope-bound
    /// `Fuaran.Trust.DisclosedItem` ready for `ModelInput.tryAddItem` (verbatim `FactRendering.renderFor None` when
    /// `Disclosable`, empty `Summary` when `NotDisclosable`).
    let toDisclosedFact
        (doc: TrustPolicyDocument)
        (context: EgressContext)
        (scope: ResolvedScope)
        (facts: Map<string, Fact>)
        (targetId: string)
        : DisclosedItem =
        fst (toDisclosedFactWith doc context scope None Map.empty Map.empty facts targetId)
