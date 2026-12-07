namespace Fuaran.Facts

// ─── Modelled facts (FACT_WIRE.md §11) ──────────────────────────────────────────────────────────
//
// A **ModelledFact** (`kind` `"modelled-fact"`) is a published output or approved quantity
// produced by a statistical or analytical model — never an observed data `Fact` (§5). It is a
// distinct type and distinct document kind with mandatory model provenance, optional statistical
// uncertainty, and a domain-separated identity frame (`IdLabel = "modelled-fact"`) so that a
// model output can never be parsed as an observed `Fact`, can never enter a `factHistory` or
// `factStatus`, and can never hash-collide with an observed `Fact` id.

/// How a model produced a `ModelledFact` (FACT_WIRE.md §11.3).
type ModelRunMode =
    /// Estimated from a stored, frozen model fit (`"frozen"`).
    | Frozen
    /// Preview produced by evaluating a frozen model's parameters on an extended window without
    /// refitting (`"extendedPreview"`).
    | ExtendedPreview
    /// Preview produced by refitting the model on updated or alternate data prior to promotion
    /// (`"refitPreview"`).
    | RefitPreview
    /// Approved, promoted model output published for downstream consumption (`"promoted"`).
    | Promoted

/// Wire spellings and parsing for `ModelRunMode` (§11.3).
[<RequireQualifiedAccess; CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module ModelRunMode =

    /// The wire spelling of `mode` (§11.3).
    let code (mode: ModelRunMode) : string =
        match mode with
        | Frozen -> "frozen"
        | ExtendedPreview -> "extendedPreview"
        | RefitPreview -> "refitPreview"
        | Promoted -> "promoted"

    /// Every run mode, in §11.3's order.
    let all: ModelRunMode list = [ Frozen; ExtendedPreview; RefitPreview; Promoted ]

    /// The run mode named by `text`, or `None`.
    let tryParse (text: string) : ModelRunMode option =
        all |> List.tryFind (fun m -> code m = text)

/// Mandatory provenance of the model run that produced a `ModelledFact` (FACT_WIRE.md §11.2).
type ModelProvenance = {
    /// Stable identifier of the model (non-empty, without `|`).
    ModelId: string
    /// Vintage or version identifier of the model fit (non-empty, without `|`).
    ModelVersion: string
    /// Content address (`sha256:` + 64 lower-case hex digits) of the canonical model specification.
    SpecHash: string
    /// Content address (`sha256:` + 64 lower-case hex digits) of the dataset vintage the model
    /// evaluated against.
    DatasetVintageHash: string
    /// Identifier of the method or provider that executed the model (non-empty, without `|`).
    ProviderId: string
    /// How the model produced the output (§11.3).
    RunMode: ModelRunMode
}

/// Optional statistical uncertainty carried on a `ModelledFact` (FACT_WIRE.md §11.4). Outside
/// identity: changing uncertainty leaves `ModelledFactId` unchanged.
[<NoComparison>]
type ModelUncertainty = {
    /// Standard error of the estimate, when present; must not be negative.
    StandardError: DecimalText option
    /// Lower bound of a point interval; must be present iff `Upper` is present, and must not
    /// exceed `Upper` numerically.
    Lower: DecimalText option
    /// Upper bound of a point interval; must be present iff `Lower` is present.
    Upper: DecimalText option
    /// Nominal interval coverage (for example `0.95`); when present, must lie strictly between 0
    /// and 1 numerically and requires both `Lower` and `Upper`.
    ConfidenceLevel: DecimalText option
    /// Named quantiles or summary statistics, when present; must contain at least one entry, with
    /// non-empty keys containing neither `=` nor `;`, written in ascending ordinal key order.
    DistributionSummary: Map<string, DecimalText> option
    /// How uncertainty was computed (non-empty, for example `"analytic"`, `"bootstrap"`, or
    /// `"posterior-draws"`).
    Method: string
}

/// A published output or approved quantity produced by a statistical or analytical model
/// (FACT_WIRE.md §11.1). Structurally distinct from an observed `Fact`: carries mandatory
/// `ModelProvenance`, optional `ModelUncertainty`, and a domain-separated identity frame
/// (`ModelledFact.IdLabel = "modelled-fact"`). See `ModelledFactWire` for the canonical JSON codec.
[<NoComparison>]
type ModelledFact = {
    /// The id: `ModelledFact.computeFor` of the modelled fact's own members. Verified on read,
    /// never trusted.
    ModelledFactId: string
    Subject: SubjectRef
    Metric: MetricRef
    Value: FactValue
    /// Valid time: the period the modelled value describes.
    Period: TemporalExtent
    /// Transaction time: when the model output was produced.
    AsOf: Instant
    /// Mandatory provenance of the model run (§11.2).
    Model: ModelProvenance
    /// Optional statistical uncertainty about `Value` (§11.4).
    Uncertainty: ModelUncertainty option
    /// Provenance linking to input content hashes or observed fact ids, result and trigger refs.
    Evidence: Evidence
    /// Disclosure label carried as data, never enforced by a reader (§5.8).
    Disclosure: Disclosure
}

/// Identity computation and verification for `ModelledFact` (FACT_WIRE.md §11.5).
[<RequireQualifiedAccess; CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module ModelledFact =

    /// The first field of every modelled fact's identity frame (§11.5): distinct from
    /// `Fact.IdLabel` (`"fact"`), so a `ModelledFactId` can never collide with a `FactId`.
    [<Literal>]
    let IdLabel = "modelled-fact"

    /// The identity fields (§11.5), in frame order: the literal `"modelled-fact"`, subject
    /// rendering, metric id, period rendering, the six `ModelProvenance` members each in its own
    /// frame field, the value hash (§4.4), and `inputHashes` sorted ascending ordinally with
    /// duplicates kept.
    let identityFields
        (subject: SubjectRef)
        (metric: MetricRef)
        (period: TemporalExtent)
        (model: ModelProvenance)
        (value: FactValue)
        (inputHashes: string list)
        : string list =
        [
            IdLabel
            Fact.subjectRendering subject
            metric.Value
            Fact.periodRendering period
            model.ModelId
            model.ModelVersion
            model.SpecHash
            model.DatasetVintageHash
            model.ProviderId
            ModelRunMode.code model.RunMode
            Fact.valueHash value
            yield! Ordinal.sort inputHashes
        ]

    /// The modelled-fact id of a `(subject, metric, period, model, value, inputHashes)` tuple —
    /// the lower-case hex SHA-256 digest of its length-prefixed frame (§4.1, §11.5).
    let compute
        (subject: SubjectRef)
        (metric: MetricRef)
        (period: TemporalExtent)
        (model: ModelProvenance)
        (value: FactValue)
        (inputHashes: string list)
        : string =
        Frame.digest (identityFields subject metric period model value inputHashes)

    /// The id of a populated modelled fact, recomputed from its own members — what a reader
    /// verifies an incoming modelled fact's `ModelledFactId` against, rather than trusting it.
    let computeFor (mf: ModelledFact) : string =
        compute mf.Subject mf.Metric mf.Period mf.Model mf.Value mf.Evidence.InputHashes

    /// Stamps `mf` with the `ModelledFactId` derived from its own members.
    let stamp (mf: ModelledFact) : ModelledFact = {
        mf with
            ModelledFactId = computeFor mf
    }

    /// Verifies that `mf.ModelledFactId` equals `computeFor mf`, or refuses it with
    /// `RefusalClass.FactIdMismatch`.
    let verifyId (mf: ModelledFact) : Result<ModelledFact, Refusal> =
        let computed = computeFor mf

        if mf.ModelledFactId = computed then
            Ok mf
        else
            Error(
                Refusal.make
                    RefusalClass.FactIdMismatch
                    "$.id"
                    (sprintf "states %s, the frame gives %s" mf.ModelledFactId computed)
            )
