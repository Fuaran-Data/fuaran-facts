namespace Fuaran.Facts.Claims

open Fuaran.Facts

/// Totally ordered 5-rung epistemic inference lattice (FACT_WIRE.md §12.1):
/// `Observation < Comparison < Association < QuasiExperimental < Causal`.
[<RequireQualifiedAccess>]
type EpistemicRung =
    /// Rank 0: direct single-value or series observation / descriptive readout.
    | Observation
    /// Rank 1: deterministic entity-over-entity or period-over-period difference or ratio.
    | Comparison
    /// Rank 2: statistical correlation, trend, regression or clustering association.
    | Association
    /// Rank 3: quasi-experimental identification design (such as DiD, synthetic control, RDD, IV).
    | QuasiExperimental
    /// Rank 4: randomised experiment or structurally identified causal intervention.
    | Causal

[<RequireQualifiedAccess>]
module EpistemicRung =

    /// Fail-safe default rung for an unannotated method: `Observation` (rank 0), never `Causal`.
    let defaultRung = EpistemicRung.Observation

    /// Integer rank 0..4 preserving the total lattice order.
    let rank (r: EpistemicRung) : int =
        match r with
        | EpistemicRung.Observation -> 0
        | EpistemicRung.Comparison -> 1
        | EpistemicRung.Association -> 2
        | EpistemicRung.QuasiExperimental -> 3
        | EpistemicRung.Causal -> 4

    /// Canonical wire token (`"observation" | "comparison" | "association" | "quasiExperimental" | "causal"`).
    let toWire (r: EpistemicRung) : string =
        match r with
        | EpistemicRung.Observation -> "observation"
        | EpistemicRung.Comparison -> "comparison"
        | EpistemicRung.Association -> "association"
        | EpistemicRung.QuasiExperimental -> "quasiExperimental"
        | EpistemicRung.Causal -> "causal"

    /// All five rungs in ascending lattice order.
    let all: EpistemicRung list = [
        EpistemicRung.Observation
        EpistemicRung.Comparison
        EpistemicRung.Association
        EpistemicRung.QuasiExperimental
        EpistemicRung.Causal
    ]

    /// Parses a wire token into its `EpistemicRung`, or `None` outside the closed vocabulary.
    let tryParse (token: string) : EpistemicRung option =
        match token with
        | "observation" -> Some EpistemicRung.Observation
        | "comparison" -> Some EpistemicRung.Comparison
        | "association" -> Some EpistemicRung.Association
        | "quasiExperimental" -> Some EpistemicRung.QuasiExperimental
        | "causal" -> Some EpistemicRung.Causal
        | _ -> None

    /// Resolves an optional method rung fail-safe to `Observation` when `None`.
    let ofOption (opt: EpistemicRung option) : EpistemicRung = Option.defaultValue defaultRung opt

    /// Lattice meet (`min` of two rungs).
    let meet (a: EpistemicRung) (b: EpistemicRung) : EpistemicRung = if rank a <= rank b then a else b

    /// Lattice join (`max` of two rungs).
    let join (a: EpistemicRung) (b: EpistemicRung) : EpistemicRung = if rank a >= rank b then a else b

    /// Minimum rung across a sequence of source rungs; fail-safe `Observation` when empty.
    let minOf (rungs: EpistemicRung list) : EpistemicRung =
        match rungs with
        | [] -> defaultRung
        | head :: tail -> List.fold meet head tail

    /// Whether `sourceMethodRung` licenses `claimRung` (`claimRung <= sourceMethodRung`).
    let allows (claimRung: EpistemicRung) (sourceMethodRung: EpistemicRung) : bool =
        rank claimRung <= rank sourceMethodRung

/// Claim verb class mapping inferential verbs to their required minimum `EpistemicRung` (FACT_WIRE.md §12.2).
[<RequireQualifiedAccess>]
type ClaimVerbClass =
    | Observed
    | Compared
    | Associated
    | AttributedQuasiExperimental
    | Caused
    | Drove
    | Lifted

[<RequireQualifiedAccess>]
module ClaimVerbClass =

    /// Minimum `EpistemicRung` required by `verb`.
    let requiredRung (verb: ClaimVerbClass) : EpistemicRung =
        match verb with
        | ClaimVerbClass.Observed -> EpistemicRung.Observation
        | ClaimVerbClass.Compared -> EpistemicRung.Comparison
        | ClaimVerbClass.Associated -> EpistemicRung.Association
        | ClaimVerbClass.AttributedQuasiExperimental -> EpistemicRung.QuasiExperimental
        | ClaimVerbClass.Caused
        | ClaimVerbClass.Drove
        | ClaimVerbClass.Lifted -> EpistemicRung.Causal

    /// Canonical wire spelling (§12.2).
    let toWire (verb: ClaimVerbClass) : string =
        match verb with
        | ClaimVerbClass.Observed -> "observed"
        | ClaimVerbClass.Compared -> "compared"
        | ClaimVerbClass.Associated -> "associated"
        | ClaimVerbClass.AttributedQuasiExperimental -> "attributedQuasiExperimental"
        | ClaimVerbClass.Caused -> "caused"
        | ClaimVerbClass.Drove -> "drove"
        | ClaimVerbClass.Lifted -> "lifted"

    /// Parses a wire spelling into `ClaimVerbClass`, or `None`.
    let tryParse (token: string) : ClaimVerbClass option =
        match token with
        | "observed" -> Some ClaimVerbClass.Observed
        | "compared" -> Some ClaimVerbClass.Compared
        | "associated" -> Some ClaimVerbClass.Associated
        | "attributedQuasiExperimental" -> Some ClaimVerbClass.AttributedQuasiExperimental
        | "caused" -> Some ClaimVerbClass.Caused
        | "drove" -> Some ClaimVerbClass.Drove
        | "lifted" -> Some ClaimVerbClass.Lifted
        | _ -> None

/// Completeness of a temporal window (§12.3).
[<RequireQualifiedAccess>]
type WindowCompleteness =
    | Complete
    | PartialWtd
    | PartialMtd
    | PartialQtd
    | PartialYtd

[<RequireQualifiedAccess>]
module WindowCompleteness =

    /// Whether the window is an incomplete to-date period requiring explicit `PartialWindow` qualification on comparison.
    let isPartial (c: WindowCompleteness) : bool =
        match c with
        | WindowCompleteness.Complete -> false
        | WindowCompleteness.PartialWtd
        | WindowCompleteness.PartialMtd
        | WindowCompleteness.PartialQtd
        | WindowCompleteness.PartialYtd -> true

    let toWire (c: WindowCompleteness) : string =
        match c with
        | WindowCompleteness.Complete -> "complete"
        | WindowCompleteness.PartialWtd -> "partialWtd"
        | WindowCompleteness.PartialMtd -> "partialMtd"
        | WindowCompleteness.PartialQtd -> "partialQtd"
        | WindowCompleteness.PartialYtd -> "partialYtd"

    let tryParse (token: string) : WindowCompleteness option =
        match token with
        | "complete" -> Some WindowCompleteness.Complete
        | "partialWtd" -> Some WindowCompleteness.PartialWtd
        | "partialMtd" -> Some WindowCompleteness.PartialMtd
        | "partialQtd" -> Some WindowCompleteness.PartialQtd
        | "partialYtd" -> Some WindowCompleteness.PartialYtd
        | _ -> None

/// A temporal extent paired with its completeness state (§12.3).
type TemporalWindow = {
    Period: TemporalExtent
    Completeness: WindowCompleteness
}

/// Additivity declaration on one aggregation axis (`acrossSubjects` or `overTime`, §12.3).
[<RequireQualifiedAccess>]
type RollUpAxisLaw =
    | Additive
    | NonAdditive

[<RequireQualifiedAccess>]
module RollUpAxisLaw =

    let toWire (law: RollUpAxisLaw) : string =
        match law with
        | RollUpAxisLaw.Additive -> "additive"
        | RollUpAxisLaw.NonAdditive -> "nonAdditive"

    let tryParse (token: string) : RollUpAxisLaw option =
        match token with
        | "additive" -> Some RollUpAxisLaw.Additive
        | "nonAdditive" -> Some RollUpAxisLaw.NonAdditive
        | _ -> None

/// Two-axis roll-up law carried in a 6-tuple `ClaimBinding` and `ClaimSource` (§12.3).
type ClaimRollUpLaw = {
    AcrossSubjects: RollUpAxisLaw option
    OverTime: RollUpAxisLaw option
}

[<RequireQualifiedAccess>]
module ClaimRollUpLaw =

    /// Projects a `MetricDefinition`'s independent subject `RollUp` and temporal `TemporalRollUp` onto `ClaimRollUpLaw`.
    let ofMetricDefinition (d: MetricDefinition) : ClaimRollUpLaw =
        let across =
            match d.RollUp with
            | None -> None
            | Some(Additive _) -> Some RollUpAxisLaw.Additive
            | Some NonAdditive -> Some RollUpAxisLaw.NonAdditive

        let overTime =
            match d.TemporalRollUp with
            | None -> None
            | Some TemporalRollUp.Additive -> Some RollUpAxisLaw.Additive
            | Some TemporalRollUp.NonAdditive -> Some RollUpAxisLaw.NonAdditive

        {
            AcrossSubjects = across
            OverTime = overTime
        }

/// The typed 6-tuple binding `(Subject, Metric, TemporalWindow, Unit, RollUpLaw, EpistemicRung)` (§12.3).
[<NoComparison>]
type ClaimBinding = {
    Subject: SubjectRef
    Metric: MetricRef
    TemporalWindow: TemporalWindow
    Unit: Fuaran.Core.UnitOfMeasure
    RollUpLaw: ClaimRollUpLaw
    EpistemicRung: EpistemicRung
}

/// Closed qualifier tags carried on a `ClaimNode` (§12.3).
[<RequireQualifiedAccess>]
type ClaimQualifier =
    | PartialWindow
    | FxConverted
    | Weighted

[<RequireQualifiedAccess>]
module ClaimQualifier =

    let toWire (q: ClaimQualifier) : string =
        match q with
        | ClaimQualifier.PartialWindow -> "partialWindow"
        | ClaimQualifier.FxConverted -> "fxConverted"
        | ClaimQualifier.Weighted -> "weighted"

    let tryParse (token: string) : ClaimQualifier option =
        match token with
        | "partialWindow" -> Some ClaimQualifier.PartialWindow
        | "fxConverted" -> Some ClaimQualifier.FxConverted
        | "weighted" -> Some ClaimQualifier.Weighted
        | _ -> None

/// Surface sign notation declared for a stated value or delta (§12.3, §12.4 `E2`).
[<RequireQualifiedAccess>]
type RenderedSign =
    | Unsigned
    | ExplicitPlus
    | Minus
    | AccountingParens

[<RequireQualifiedAccess>]
module RenderedSign =

    let toWire (s: RenderedSign) : string =
        match s with
        | RenderedSign.Unsigned -> "unsigned"
        | RenderedSign.ExplicitPlus -> "explicitPlus"
        | RenderedSign.Minus -> "minus"
        | RenderedSign.AccountingParens -> "accountingParens"

    let tryParse (token: string) : RenderedSign option =
        match token with
        | "unsigned" -> Some RenderedSign.Unsigned
        | "explicitPlus" -> Some RenderedSign.ExplicitPlus
        | "minus" -> Some RenderedSign.Minus
        | "accountingParens" -> Some RenderedSign.AccountingParens
        | _ -> None

/// Scale of a comparative delta (§12.3, §12.4 `E3`).
[<RequireQualifiedAccess>]
type ComparisonScale =
    | AbsoluteDifference
    | RelativePercent
    | PercentagePoints
    | BasisPoints

[<RequireQualifiedAccess>]
module ComparisonScale =

    let toWire (s: ComparisonScale) : string =
        match s with
        | ComparisonScale.AbsoluteDifference -> "absoluteDifference"
        | ComparisonScale.RelativePercent -> "relativePercent"
        | ComparisonScale.PercentagePoints -> "percentagePoints"
        | ComparisonScale.BasisPoints -> "basisPoints"

    let tryParse (token: string) : ComparisonScale option =
        match token with
        | "absoluteDifference" -> Some ComparisonScale.AbsoluteDifference
        | "relativePercent" -> Some ComparisonScale.RelativePercent
        | "percentagePoints" -> Some ComparisonScale.PercentagePoints
        | "basisPoints" -> Some ComparisonScale.BasisPoints
        | _ -> None

/// Movement direction of a comparative delta (§12.3, §12.4 `E2`).
[<RequireQualifiedAccess>]
type ComparisonDirection =
    | Increase
    | Decrease
    | Unchanged

[<RequireQualifiedAccess>]
module ComparisonDirection =

    let toWire (d: ComparisonDirection) : string =
        match d with
        | ComparisonDirection.Increase -> "increase"
        | ComparisonDirection.Decrease -> "decrease"
        | ComparisonDirection.Unchanged -> "unchanged"

    let tryParse (token: string) : ComparisonDirection option =
        match token with
        | "increase" -> Some ComparisonDirection.Increase
        | "decrease" -> Some ComparisonDirection.Decrease
        | "unchanged" -> Some ComparisonDirection.Unchanged
        | _ -> None

/// Axis of an aggregation claim (§12.3).
[<RequireQualifiedAccess>]
type AggregationAxis =
    | AcrossSubjects
    | OverTime

[<RequireQualifiedAccess>]
module AggregationAxis =

    let toWire (a: AggregationAxis) : string =
        match a with
        | AggregationAxis.AcrossSubjects -> "acrossSubjects"
        | AggregationAxis.OverTime -> "overTime"

    let tryParse (token: string) : AggregationAxis option =
        match token with
        | "acrossSubjects" -> Some AggregationAxis.AcrossSubjects
        | "overTime" -> Some AggregationAxis.OverTime
        | _ -> None

/// Reduction operator of an aggregation claim (§12.3, §12.4 `E6`).
[<RequireQualifiedAccess>]
type AggregationOperator =
    | UnweightedSum
    | UnweightedMean
    | DenominatorWeighted

[<RequireQualifiedAccess>]
module AggregationOperator =

    let toWire (op: AggregationOperator) : string =
        match op with
        | AggregationOperator.UnweightedSum -> "unweightedSum"
        | AggregationOperator.UnweightedMean -> "unweightedMean"
        | AggregationOperator.DenominatorWeighted -> "denominatorWeighted"

    let tryParse (token: string) : AggregationOperator option =
        match token with
        | "unweightedSum" -> Some AggregationOperator.UnweightedSum
        | "unweightedMean" -> Some AggregationOperator.UnweightedMean
        | "denominatorWeighted" -> Some AggregationOperator.DenominatorWeighted
        | _ -> None

/// Tagged structural form of a `ClaimNode` (§12.3).
[<RequireQualifiedAccess; NoComparison>]
type ClaimForm =
    | Point of sourceFactId: string * statedValue: DecimalText * renderedSign: RenderedSign
    | Comparison of
        focalFactId: string *
        baselineFactId: string *
        baselineSubject: SubjectRef *
        baselineWindow: TemporalWindow *
        comparisonScale: ComparisonScale *
        direction: ComparisonDirection *
        statedDelta: DecimalText *
        renderedSign: RenderedSign
    | Aggregation of
        axis: AggregationAxis *
        operator: AggregationOperator *
        operandFactIds: string list *
        weights: DecimalText list option *
        statedValue: DecimalText *
        renderedSign: RenderedSign
    | Composite of children: ClaimNode list

/// One node of a `ClaimTree`, carrying its 6-tuple `ClaimBinding`, `ClaimVerbClass`, sorted `Qualifiers`, and `ClaimForm`.
and [<NoComparison>] ClaimNode = {
    Binding: ClaimBinding
    VerbClass: ClaimVerbClass
    Qualifiers: ClaimQualifier list
    Form: ClaimForm
}

/// Top-level `claimTree` record (§12.3).
[<NoComparison>]
type ClaimTree = { ClaimId: string; Root: ClaimNode }

/// Ground-truth fact/modelled-fact observation cited by a `ClaimCertificate` (§12.5).
[<NoComparison>]
type ClaimSource = {
    FactId: string
    Subject: SubjectRef
    Metric: MetricRef
    TemporalWindow: TemporalWindow
    Unit: Fuaran.Core.UnitOfMeasure
    RollUpLaw: ClaimRollUpLaw
    Value: DecimalText
    MethodId: string
    /// Maximum inferential rung licensed by the producing method; `None` resolves fail-safe to `Observation`.
    SourceMethodRung: EpistemicRung option
}

[<RequireQualifiedAccess>]
module ClaimSource =

    /// Projects a scalar observed `Fact` and its `MetricDefinition` onto a `ClaimSource`, or `None` when the fact is non-scalar or metric ids disagree.
    let tryOfFact
        (completeness: WindowCompleteness)
        (sourceMethodRung: EpistemicRung option)
        (metricDef: MetricDefinition)
        (fact: Fact)
        : ClaimSource option =
        match fact.Value with
        | Scalar value when fact.Metric.Value = metricDef.Id ->
            let methodId =
                match fact.Method with
                | Computed(op, ver, _) -> op + ":" + ver
                | HumanAsserted principal -> "asserted:" + principal
                | Imported certRef -> "imported:" + certRef

            Some {
                FactId = fact.FactId
                Subject = fact.Subject
                Metric = fact.Metric
                TemporalWindow = {
                    Period = fact.Period
                    Completeness = completeness
                }
                Unit = metricDef.Unit
                RollUpLaw = ClaimRollUpLaw.ofMetricDefinition metricDef
                Value = value
                MethodId = methodId
                SourceMethodRung = sourceMethodRung
            }
        | _ -> None

    /// Projects a scalar `ModelledFact` and its `MetricDefinition` onto a `ClaimSource`, or `None` when non-scalar or metric ids disagree.
    let tryOfModelledFact
        (completeness: WindowCompleteness)
        (sourceMethodRung: EpistemicRung option)
        (metricDef: MetricDefinition)
        (mf: ModelledFact)
        : ClaimSource option =
        match mf.Value with
        | Scalar value when mf.Metric.Value = metricDef.Id ->
            Some {
                FactId = mf.ModelledFactId
                Subject = mf.Subject
                Metric = mf.Metric
                TemporalWindow = {
                    Period = mf.Period
                    Completeness = completeness
                }
                Unit = metricDef.Unit
                RollUpLaw = ClaimRollUpLaw.ofMetricDefinition metricDef
                Value = value
                MethodId = mf.Model.ModelId + ":" + mf.Model.ModelVersion
                SourceMethodRung = sourceMethodRung
            }
        | _ -> None

/// Closed semantic claim refusal codes (FACT_WIRE.md §12.4).
[<RequireQualifiedAccess>]
type ClaimRefusal =
    /// Entity, metric, or temporal-window swap / unresolved or uncited source.
    | E1
    /// Accounting sign inversion (`(1,234)` vs `+1,234`) or chronological direction reversal.
    | E2
    /// Currency erasure, `Fuaran.Core.Unit` incompatibility, or relative `%` vs absolute `pp`/`bps` dimensional mismatch.
    | E3
    /// Unweighted summation or averaging across `NonAdditive` (or undeclared) ratios, rates, shares or stocks.
    | E6
    /// Incomplete WTD/MTD/QTD/YTD window compared without `PartialWindow` qualifier, or completeness erasure.
    | E7
    /// Claim verb or declared rung exceeds `min_i SourceMethodRung_i`.
    | EpistemicOverclaim

[<RequireQualifiedAccess>]
module ClaimRefusal =

    /// Wire code as written in `FACT_WIRE.md` §12.4 and `wire-fixtures/manifest.json`.
    let code (r: ClaimRefusal) : string =
        match r with
        | ClaimRefusal.E1 -> "E1"
        | ClaimRefusal.E2 -> "E2"
        | ClaimRefusal.E3 -> "E3"
        | ClaimRefusal.E6 -> "E6"
        | ClaimRefusal.E7 -> "E7"
        | ClaimRefusal.EpistemicOverclaim -> "epistemicOverclaim"

    let all: ClaimRefusal list = [
        ClaimRefusal.E1
        ClaimRefusal.E2
        ClaimRefusal.E3
        ClaimRefusal.E6
        ClaimRefusal.E7
        ClaimRefusal.EpistemicOverclaim
    ]

    let tryParse (token: string) : ClaimRefusal option =
        match token with
        | "E1" -> Some ClaimRefusal.E1
        | "E2" -> Some ClaimRefusal.E2
        | "E3" -> Some ClaimRefusal.E3
        | "E6" -> Some ClaimRefusal.E6
        | "E7" -> Some ClaimRefusal.E7
        | "epistemicOverclaim" -> Some ClaimRefusal.EpistemicOverclaim
        | _ -> None

/// Detailed semantic refusal produced by `ClaimVerifier` (§12.4).
type ClaimVerificationError = {
    Code: ClaimRefusal
    At: string
    Message: string
}

[<RequireQualifiedAccess>]
module ClaimVerificationError =

    let make (code: ClaimRefusal) (at: string) (message: string) : ClaimVerificationError = {
        Code = code
        At = at
        Message = message
    }

    let describe (e: ClaimVerificationError) : string =
        ClaimRefusal.code e.Code + ": " + e.At + ": " + e.Message

/// Content-addressed epistemic and dimensional claim certificate (`claim-certificate-sha256-v1`, §12.5).
[<NoComparison>]
type ClaimCertificate = {
    Scheme: string
    CertificateId: string
    Claim: ClaimTree
    Sources: ClaimSource list
    MinSourceMethodRung: EpistemicRung
    MaxClaimRung: EpistemicRung
}
