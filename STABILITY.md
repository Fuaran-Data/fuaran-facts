# Fuaran.Facts — API stability

**Status:** pre-1.0. The version is single-sourced from `<Version>` in `Directory.Build.props`; this document
records what each version changed, by class.

## Versioning policy

Every package this repository produces ships at the one `<Version>`. A change to the public contract ships on a
version AHEAD of every version that has been tagged. The standing `<Version>` is a **draft slot** while it is
untagged: an additive change rides it (its entry grows here, the number does not move), and a change of a higher
class than the draft already carries advances it, because the number is what tells a consumer what adopting it
costs. Once a version is tagged, the next change to the public surface advances it in the same commit.

A release is a `v*` tag, which runs `.github/workflows/publish-packages.yml` (`DECISIONS.md` D11).

The wire format is versioned separately, by the Fact wire specification's `wireVersion` (1). A change to the wire
is the specification's to make first; this package follows it, and a package version that reads or writes a new
wire version is a breaking change here.

## 0.7.0 — draft slot, untagged

Draft slot opened ahead of `v0.6.0` for the new `Fuaran.Facts.Claims` companion package and its mechanised F\* soundness
proof `proofs/ClaimSoundness.fst` (Phase 116; `DECISIONS.md` D23). Certified against the Fact wire specification version 1,
revision 1.7 (corpus of 249 vectors across 11 families and 23 relations, on .NET 10 and under Fable / Node), with all 217
pre-1.7 vectors encoding and digesting byte for byte identically and zero changes to `Fuaran.Facts` or `Fuaran.Facts.Trust`.

**Additive — companion package (`Fuaran.Facts.Claims`; `DECISIONS.md` D23):**

- **`Fuaran.Facts.Claims` (`src/Fuaran.Facts.Claims/`):** new Fable-clean companion package (`lib/net10.0` assembly and
  `fable/` sources, forward-slash `PackagePath` entries) implementing `FACT_WIRE.md` version 1, revision 1.7 (§12) over
  `Fuaran.Facts`, `Fuaran.Core.Text`, `Fuaran.Core.Unit`, `Fuaran.Core.Wire` (`0.48.0`), and `Fuaran.Trust` (`0.2.0`), with
  zero `Fuaran.MethodCards` dependency:
  - `EpistemicRung` (`Observation < Comparison < Association < QuasiExperimental < Causal`, fail-safe `Observation` default
    for unannotated methods) and `ClaimVerbClass` (`Observed`, `Compared`, `Associated`, `AttributedQuasiExperimental`,
    `Caused`, `Drove`, `Lifted`);
  - 6-tuple `ClaimBinding` (`Subject`, `Metric`, `TemporalWindow` with `WindowCompleteness`, `Unit: UnitOfMeasure`,
    `ClaimRollUpLaw`, `EpistemicRung`), `ClaimNode`, `ClaimForm` (`Point`, `Comparison`, `Aggregation`, `Composite`),
    `ClaimTree`, and `ClaimSource` (`tryOfFact`, `tryOfModelledFact`);
  - Exact-rational `ClaimVerifier.verify` statically refusing `ClaimRefusal` `E1` (entity/metric/window swap), `E2`
    (accounting `(1,234)` sign inversion and chronological direction reversal), `E3` (currency erasure, `Fuaran.Core.Unit`
    incompatibility, and relative `%` vs absolute `pp`/`bps` mismatch), `E6` (unweighted summation or averaging across
    `NonAdditive` or undeclared roll-up laws), `E7` (unqualified partial WTD/MTD/QTD/YTD window comparisons and completeness
    erasure), and `EpistemicOverclaim` (`claimVerbRung > minSourceMethodRung`);
  - Content-addressed `ClaimCertificate` (`claim-certificate-sha256-v1` framing, `computeId`, `certify`,
    `toDisclosedItem` projecting verified certificates onto `Fuaran.Trust.DisclosedItem` with withheld-summary suppression)
    and canonical `ClaimWire` codec (`read`, `readText`, `readClaimTree`, `readClaimCertificate`, `encode`,
    `writeClaimTree`, `writeClaimCertificate`, `verifyOffline`).
- **Mechanised F\* soundness proof (`proofs/ClaimSoundness.fst`, `proofs/modules.json`, `proofs.json`):** verified on Core's
  pinned Custard proof kit (`proofs-kit-0.48.0.tar`, `--quake 3 --report_assumes error`, zero `admit`/`assume`) with
  extracted Custard differential oracle parity (`proofs/oracle/ClaimSoundness.fs`) across `.NET 10` and `Fable / Node`.

## 0.6.0 — released 2026-12-19 as `v0.6.0`

Draft slot opened ahead of `v0.5.0` for temporal aggregation declarations on `MetricDefinition` (Phase 63; `DECISIONS.md`
D22) and the `Fuaran.Facts.Trust` companion package (`DECISIONS.md` D21). Certified against the Fact wire specification
version 1, revision 1.6 (corpus of 217 vectors and 23 relations, on .NET and under Fable), with all 204 pre-1.6 vectors
encoding and digesting byte for byte identically. Tagged `v0.6.0` and published on nuget.org.

**Breaking — what a consumer of 0.5.0 must change (migration note):**

- **`MetricDefinition` gains `TemporalRollUp: TemporalRollUp option` (`Types.fs`):** every full `MetricDefinition` record
  literal must assign `TemporalRollUp` (`FS0764`). Set `TemporalRollUp = None` when temporal aggregation is undeclared,
  `Some TemporalRollUp.Additive` for a flow metric whose disjoint finer periods sum to a coarser period (for example,
  revenue or completed orders), or `Some TemporalRollUp.NonAdditive` for a stock, balance, rate, ratio, quantile or
  period average whose finer periods must never be summed (for example, inventory level or headcount).
- **A metric a consumer wants summed over time must now say so:** `Definition.sumsOverTime` answers `true` solely when
  `TemporalRollUp = Some TemporalRollUp.Additive`. An undeclared metric (`TemporalRollUp = None`) answers `false`, and
  `RollUp` (which states parent-to-children aggregation across subjects only) is never consulted. Any consumer that
  previously inferred temporal summability from `RollUp` must declare `TemporalRollUp = Some TemporalRollUp.Additive` on
  each flow metric it sums across periods and call `Definition.sumsOverTime`.
- **Unchanged closed unions and stored definitions:** `RollUp` and `RefusalClass` (22 codes) are unchanged, and
  `TemporalRollUp` carries `[<RequireQualifiedAccess>]` so `RollUp`'s unqualified `Additive` and `NonAdditive` cases are
  not shadowed. Every stored `metricDefinition` and `metricRegistry` document without `temporalRollUp` reads, writes and
  digests (`FactWire.metricDigest`, `FactWire.definitionDigest`) byte for byte as in `0.5.0`.

**Additive — Fact wire specification revision 1.6 (`Types.fs`, `Definitions.fs`, `FactWire.fs`; `DECISIONS.md` D22):**

- **`TemporalRollUp` (`Types.fs`):** `[<RequireQualifiedAccess>]` union with `TemporalRollUp.Additive` and
  `TemporalRollUp.NonAdditive`, documented distinctly from subject `RollUp`.
- **`Definition.sumsOverTime` (`Definitions.fs`):** `MetricDefinition -> bool`, the single predicate answering whether a
  metric's finer periods may be summed into a coarser period (`true` solely for `Some TemporalRollUp.Additive`).
- **`FactWire` revision 1.6 support (`FactWire.fs`):** writes and reads optional omitted-when-undeclared tail member 14
  `temporalRollUp` (`{"kind":"additive"}` | `{"kind":"nonAdditive"}`) after `context` on `metricDefinition` (standalone,
  inside `metricRegistry`, and inside `renderedValue.metric`). When `TemporalRollUp = None`, the member is omitted (never
  `null`) so pre-1.6 bytes and digests do not move; when present, `FactWire.metricDigest` and `FactWire.definitionDigest`
  cover it as part of the canonical bytes (§7.5). Refuses unknown `temporalRollUp.kind` with `RefusalClass.KindUnknown`,
  `"temporalRollUp": null` / non-object / missing string `kind` with `RefusalClass.ShapeInvalid`, and out-of-order
  `temporalRollUp` (before `context`, with or without unknown extension members) with `RefusalClass.NotCanonical`.

**Additive — companion package (`Fuaran.Facts.Trust`; `DECISIONS.md` D21):**

- **`Fuaran.Facts.Trust` (`src/Fuaran.Facts.Trust/`):** new Fable-clean companion package (`lib/net10.0` assembly and
  `fable/` sources) projecting `Fuaran.Facts` onto Fact-free `Fuaran.Trust` (`0.2.0`), while keeping `Fuaran.Facts`
  itself free of any `Fuaran.Trust` dependency:
  - `FactInput` (`Prefix`, `ofFactId`, `tryFactId`, `factIdsOf`, `inferredInputsOf`) for explicit `fact:<factId>`
    evidence entries;
  - `FactTrust.ofDisclosure`, `FactTrust.toDisclosure`, and `FactTrust.evaluateDirect` bridging
    `Fuaran.Facts.Disclosure` and `Fuaran.Trust.TrustClassification`;
  - `FactTrust.operationOf`, `FactTrust.seriesAddressOf`, `FactTrust.seriesProducers`, `FactTrust.toNodeWithProducers`,
    `FactTrust.toNode`, and `FactTrust.buildGraph` preserving `MethodRef.Computed(operationId, version, _)`
    declassifier metadata, `FactInput` computed lineage edges, and `SeriesAddress` inferred derivation edges while
    excluding `Fact.Supersedes` within-lineage corrections from derivation taint conduits;
  - `FactTrust.analyzeGraph`, `FactTrust.analyzeGraphWithLineage`, `FactTrust.evaluateFact`,
    `FactTrust.evaluateFactWith`, `FactTrust.discloseFact`, `FactTrust.toDisclosedFact`, and
    `FactTrust.toDisclosedFactWith` over `Map<string, Fact>`, preserving `FactInput` vs `SeriesAddress` lineage
    findings and projecting onto `Fuaran.Trust.DisclosedItem` with withheld summaries suppressed.

## 0.5.0 — released 2026-12-19 as `v0.5.0`

Draft slot opened ahead of `v0.4.2` for the raise to `Fuaran.Core` 0.48.0 (`DECISIONS.md` D20). Certified against the
Fact wire specification version 1, revision 1.5 (corpus of 204 vectors and 23 relations, on .NET and under Fable),
with no byte of the corpus moved. Tagged `v0.5.0` and published on nuget.org.

**Breaking, by its dependency floor alone — what a consumer of 0.4.2 must change:**

- **The floor.** Every `Fuaran.Core.*` pin is raised from 0.47.1 to 0.48.0: the nuspec declares `Fuaran.Core.Text`
  and `Fuaran.Core.Unit` `>= 0.48.0`. A consumer that pins either below 0.48.0 is refused at restore (`NU1605`, a
  downgrade) until it raises that pin. Core 0.48.0 is a breaking minor, so a consumer holding one Core version per
  graph moves its other Core packages with it; what that costs it is Core's record (`docs/releases/0.48.0.md`). The
  entry most likely to reach a consumer is Core's Phase 893: `ColumnType`, `Cell` and `ColumnData` gain an `Int64`
  case, so an exhaustive match over any of them needs an `Int64` arm.
- **Nothing else in `Fuaran.Facts`.** No public type, member or signature of `Fuaran.Facts` moves. `Fuaran.Core.Text`'s and
  `Fuaran.Core.Unit`'s public surfaces and sources are identical at 0.47.1 and 0.48.0. `Fuaran.Facts` matches over no
  Core column type, cell or column data, carries no Core 64-bit value, and every fact id, lineage key, definition
  digest and rendering is the one 0.4.2 computed. The Fable source compiles and certifies beside
  `Fuaran.Core.Column` 0.48.0.

## 0.4.2 — released 2026-12-13 as `v0.4.2`

Draft slot opened ahead of `v0.4.1` for the history checks' cost and the raise to `Fuaran.Core` 0.47.1 (Phase 78). Tagged `v0.4.2` and published on nuget.org.

- **History checks in proportional time (`Laws.fs`):** `History.checkAt` looks an accepted id up in a map, and `History.visibleAt` builds the superseded set once; each walked the accepted list per fact before, which cost quadratic time on a long history. Every law still runs, in the same order, and each refusal names the same class and site. No public type or signature changes.
- **Dependency floor:** every `Fuaran.Core.*` pin is raised from 0.46.0 to 0.47.1, so a consumer of this version resolves Core at 0.47.1 or later.

## 0.4.1 — released 2026-12-11 as `v0.4.1`

Draft slot opened ahead of `v0.4.0` for unconditional duplicate-key and canonical ordering enforcement (Phase 71) and proportional-allocation fact reading (Phase 93). Tagged `v0.4.1` and published on nuget.org.

**Hardening / conformance (Phase 71 — Fact wire specification version 1, revision 1.5; `DECISIONS.md` D18):**

- **Unconditional duplicate-key refusal (`Json.fs`):** `Json.parse` refuses duplicate member names in any JSON object at any nesting depth (records, maps, unknown extension objects, and `LegacyFact.read`) with `RefusalClass.ShapeInvalid`, closing the bypass when an unknown extension member is present.
- **Canonical ordering independent of unknown extension members (`FactWire.fs`):** declared record member order (`FACT_WIRE.md` §3.1 rule 3) and ascending UTF-16 ordinal map-key order on `Distribution.buckets` and `ModelUncertainty.distributionSummary` (§3.1 rule 4) are enforced unconditionally (`RefusalClass.NotCanonical`), even when a document carries unknown extension members (§3.2).
- **Normative nesting depth bound:** `Json.MaxDepth = 64` (introduced defensively in `0.4.0`) is now certified against revision 1.5's conformance corpus (`204` vectors and `23` relations on .NET and Fable). No public type, signature, or valid document reading changes.

**Reader allocation (Phase 93; `DECISIONS.md` D19):**

- **Proportional allocation in the fact reader (`FactWire.fs`):** `FactWire.readFactText` reads a canonical `fact` document in a single pass and falls back to the general parser on any deviation. One read allocated about 48 to 63 times the document's size before; it now allocates 3.4 to 5.9 times (mean 4.6 across the 33 valid `fact` vectors of the revision 1.5 corpus; 2,944 B against 41,488 B on an 867-byte fact), on .NET and Fable. No rule is relaxed: every id is still verified and every canonical check still runs. No public type or signature changes.

## 0.4.0 — released 2026-12-07 as `v0.4.0`

**A breaking release.** Adds the `ModelledFact` document kind (Fact wire specification version 1, revision 1.4, §11)
for published model outputs and approved model quantities, alongside defensive JSON parser nesting-depth bounding
(`DECISIONS.md` D17). Certified against the Fact wire specification version 1, revision 1.4 (corpus of 196 vectors
and 23 relations, on .NET and under Fable).

**Breaking — what a consumer of 0.3.0 must change:**

- `FactDocument` gains a tenth union case, `ModelledFactDocument of ModelledFact` (`FACT_WIRE.md` §9.6). Because
  `FactDocument` is closed by the specification (`FS0025` is an error here), an exhaustive pattern match on
  `FactDocument` must handle `ModelledFactDocument`.
- **Behaviour (tightened kind check on typed readers):** `FactWire.readFactText` checks `kind = "fact"` before
  validating the record body, matching `FACT_WIRE.md` §11.6. A malformed document carrying another kind (such as
  `"modelled-fact"`) is now refused as `RefusalClass.KindUnknown` rather than a body-level refusal class.
- **Unchanged closed vocabulary:** `RefusalClass` stays closed at its 22 codes (`FACT_WIRE.md` §3.6, §11.6).
  `ModelledFact` reuses `kind-unknown`, `shape-invalid`, `fact-id-mismatch`, `token-invalid`, `decimal-invalid`,
  `interval-inverted`, `instant-invalid` and `not-canonical`, so no exhaustive match on `RefusalClass` breaks.

**Additive:**

- **ModelledFact kernel types (`ModelledFact.fs`):** `ModelRunMode` (`Frozen`, `ExtendedPreview`, `RefitPreview`,
  `Promoted`, with `ModelRunMode.code`, `all`, `tryParse`), `ModelProvenance`, `ModelUncertainty`, `ModelledFact`,
  and `ModelledFact` identity functions (`IdLabel = "modelled-fact"`, `identityFields`, `compute`, `computeFor`,
  `stamp`, `verifyId`). Field 1 of the identity frame is `"modelled-fact"` (where `Fact` carries `"fact"`), each of
  the six `ModelProvenance` members occupies its own length-prefixed frame field, `Fact.valueHash` enters the frame
  unconditionally, and `ModelUncertainty` stays outside identity.
- **Typed wire codecs (`FactWire.fs`):** `ModelledFactWire` (`DocumentKind`, `WireVersion`, `encode`, `read`,
  `readText`, `write`, `writeBytes`) reads only `"modelled-fact"` documents and refuses observed `"fact"` (or any
  other document kind) with `RefusalClass.KindUnknown`; `FactWire.readFact` reads observed `"fact"` UTF-8 bytes
  symmetrically with `FactWire.readFactText` and refuses `"modelled-fact"` with `RefusalClass.KindUnknown`.

**Non-breaking defensive hardening (folded from the untagged 0.3.1 draft):**

- The internal JSON reader (`Json.parse`, reached through `FactWire.read`, `FactWire.readText`, `FactWire.readFact`,
  `FactWire.readFactText`, `ModelledFactWire.read`, `ModelledFactWire.readText` and `LegacyFact.read`) bounds
  container nesting depth to `64` levels, refusing deeper documents cleanly with `RefusalClass.ShapeInvalid` rather
  than overflowing the call stack on .NET or JavaScript hosts.
- **Distribution `valueText` (`FACT_WIRE.md` §4.4):** intentionally unchanged (`dist:<key>=<decimal>;...`). `FactWire`
  and `ModelledFactWire` refuse `=` and `;` in distribution bucket keys and uncertainty `distributionSummary` keys
  (`token-invalid`, §3.5), while `LegacyFact.read` retains the unescaped form for stored pre-specification facts
  (`DECISIONS.md` D14).
- **Existing facts unchanged:** every observed `Fact` type, id, lineage key, definition digest, rendering, and legacy
  read is identical to 0.3.0.

## 0.3.0 — released 2026-12-01 as `v0.3.0`

**A breaking release, by its dependency floor alone.** The package depends on `Fuaran.Core.Text` and
`Fuaran.Core.Unit` at 0.46.0, where 0.2.2 depended on them at 0.40.3, so a consumer's restore graph holds one
`Fuaran.Core` version beside this package rather than two (`DECISIONS.md` D16). Certified against the Fact wire
specification version 1, revision 1.3 (corpus of 161 vectors and 14 relations, on .NET and under Fable), with no
byte of the corpus moved.

**Breaking — what a consumer of 0.2.2 must change:**

- **The floor.** The nuspec declares `Fuaran.Core.Text` and `Fuaran.Core.Unit` `>= 0.46.0`. A consumer that pins
  either below 0.46.0 (directly, or through a `Fuaran.Core` version property of its own) is refused at restore
  (`NU1605`, a downgrade) until it raises that pin to 0.46.0 or later. The public surface names
  `Fuaran.Core.UnitOfMeasure` (`MetricDefinition.Unit`, and the functions that take or return one), so taking
  this version moves the consumer's own `Fuaran.Core` across six pre-1.0 minors; what that costs it is Core's
  record (its `STABILITY.md` and `docs/releases/` for 0.41.0 through 0.46.0), not this package's.
- **Nothing else.** No public type, member or signature of this package moves. `Fuaran.Core.Text`'s and
  `Fuaran.Core.Unit`'s public surfaces are identical at 0.40.3 and 0.46.0 (Core's `api/` baselines for both are
  unchanged between the two tags); the two changes Core made inside `Fuaran.Core.Text` in that range (a digest
  copies its input once, 0.44.1; a JSON parse copies no number or literal token, 0.44.1) are internal by Core's own
  class, and the corpus confirms them here: every vector re-encodes to its bytes and every digest recomputes to its
  value on both legs. Every fact id, lineage key, definition digest and rendering is the one 0.2.2 computed, every
  token and definition id a host stored still reads (`LegacyShape`, `SameInputs`), and the Fable source compiles
  beside `Fuaran.Core.Column` at 0.46.0.

**None — the gate:** the JavaScript leg compiles the package beside `Fuaran.Core.Column` at the repository's own
`Fuaran.Core` pin, where it compiled beside Column 0.42.0 and the pin was 0.40.3 (D14); the leg and the package now
see one Core version.

## 0.2.2 — released 2026-11-27 as `v0.2.2`

**An additive release.** A definition id admits ASCII upper-case letters, so a host's metric and subject ids
declared in camelCase before the kernel existed (`minOrderValue`, `revenuePerShopper`) are checked, read and written
as they stand (`DECISIONS.md` D15). Certified against the Fact wire specification version 1, revision 1.3 (corpus of
161 vectors and 14 relations, on .NET and under Fable).

**Additive — the widened acceptance:**

- `Definition.checkMetric`, `Definition.checkSubject` and the wire's definition reader (`FactWire.read` /
  `readText`, and through it `write`, `writeBytes`, `metricDigest`, `subjectDigest`, both registries and the
  rendered-value document) admit a definition id `[A-Za-z0-9][A-Za-z0-9._-]*`, where 0.2.1 admitted
  `[a-z0-9][a-z0-9._-]*`. The id is case-sensitive and never folded; registries order it ordinally (upper case
  before lower), and two ids that differ only by case are two ids. A definition 0.2.1 refused for upper case now
  passes; everything else it refused it still refuses, with the same class (`token-invalid`, or `shape-invalid` for
  an empty id).
- **Unchanged:** every fact id, lineage key, definition digest and rendering over any id. A fact never was held to
  the definition-id grammar, and its id over a camelCase metric is the id 0.2.1 minted (`SameInputs` pins three,
  minted by the released 0.2.1). No public member, signature or type changes, so an assembly compiled against
  0.2.1 runs against 0.2.2 unchanged.
- **An older reader:** 0.2.1 refuses a definition, registry or rendered-value document carrying a newly admitted id
  (`token-invalid`); it never misreads one.

## 0.2.1 — released 2026-11-16 as `v0.2.1`

**An additive release.** A host's facts at rest that carry a token the specification refuses read back as stored,
and the package's Fable source compiles in a consumer that also compiles `Fuaran.Core.Column` (`DECISIONS.md` D14).
Certified against the Fact wire specification version 1, revision 1.2 (corpus of 150 vectors, on .NET and under
Fable).

**Release record.** Released from the Phase 37 tree (`0297465`), whose gate (`pwsh ./verify.ps1`, full lane) ran
green: 90 tests passed and 0 failed, and 150 of 150 specification vectors were certified on .NET and under Fable,
the Fable leg compiled beside `Fuaran.Core.Column` 0.42.0.

**Additive — the reader's widened acceptance:**

- `LegacyFact.read` accepts, on data at rest only, the tokens FACT_WIRE.md §3.5 refuses: a path member containing
  `>` or `|`, or empty; a hierarchy containing `/` or `|`; a metric id containing `|`; a computed method's operation
  or version containing `:`; a distribution key containing `=` or `;`. Each such fact reads with its stored id
  (still verified) and its lineage key unchanged. Where a tolerated token makes two stored facts render alike, both
  read as stored (§3.5 names which tokens can, and what a host does). A legacy fact 0.2.0 refused for one of these
  tokens now reads; everything else it refused it still refuses.
- **Unchanged:** `FactWire` refuses every one of these tokens on read and on write, so no new fact carries one.

**None — the Fable fix:**

- `Definitions.fs`, `Text.fs` and `Json.fs` reach `Fuaran.Core.Unit` and `Fuaran.Core.Hash` through file-private
  module abbreviations, not by a qualified path in an expression, which a consumer compiling `Fuaran.Core.Column`'s
  source beside this package resolved to the union case `FieldChange.Unit` (18 errors). No public member changes.
  The JavaScript leg now compiles and runs the package beside `Fuaran.Core.Column` 0.42.0, the version consumers
  take; it does not also compile it beside the repository's own pin, 0.40.3 (`DECISIONS.md` D14).

## 0.2.0 — released 2026-11-16 as `v0.2.0`

**A breaking release.** A host whose stores already hold facts adopts the kernel without rewriting them, and the
package's rendering is the specification's rendering standard (`DECISIONS.md` D13). Certified against the Fact wire
specification version 1, revision 1.1 (corpus of 148 vectors and 13 relations, on .NET and under Fable).

**Release record.** Released from the Phase 35 tree (`62f7960`), whose gate (`pwsh ./verify.ps1`, full lane) ran
green: 71 tests passed and 0 failed, and 148 of 148 specification vectors were certified on .NET and under Fable.

**Breaking — what a consumer of 0.1.0 must change:**

- `FactValue.Series` carries a `SeriesAddress` (`ContentAddress` or `HostKey`) where it carried a string. Wrap an
  existing content address in `ContentAddress`; read one with `SeriesAddress.tryParse`.
- `MetricDefinition` gains `RecomputePolicy: RecomputePolicy option`, so every record expression that builds one
  names it (`None` keeps 0.1.0's meaning).
- `Fact.lineageKey` returns the specification's `|`-joined key (§6.1), not the length-prefixed frame. A caller that
  stored 0.1.0's keys holds different bytes.
- `FactDocument` gains `RenderedValueDocument`, and `RefusalClass` gains `RenderingMismatch`: an exhaustive match on
  either names the new case.
- `RenderGlyphs` and `FactRendering.renderWith` are removed, and `FactRendering.formatDecimal` takes no glyphs: the
  rendering's glyphs are fixed by the standard (§10). A host showing a localised form does so on top of the rendering,
  and never compares against it.
- **Behaviour.** The reader refuses `|` in a hierarchy, a path member and a metric id (`token-invalid`). A figure in a
  prefixed currency unit renders with the prefix after it (`£12.50k` for `12.5` in `k[GBP]`, where 0.1.0 wrote
  `£12.50`).

**Additive:**

- `SeriesAddress` and `SeriesAddress.tryParse`; a series named by an opaque host key reads and writes (§5.3).
- `Fact.lineageDigest` and `Fact.LineageSeparator`.
- `RecomputePolicy` (`Eager`, `OnQuery`, `Manual`), the host's policy, carried beside the wire members.
- `FactRendering.Rule` (1) and `FactRendering.renderUnder`; `RenderedValue` and the `renderedValue` document kind;
  `MetricUnit.currencyParts`.
- `LegacyFact.read`: a fact in the legacy saved shape, read and held to every rule the wire applies; never written.
- `Legacy.unitOf` converts `bytes` to `1`; `Legacy.displayFormatOf` converts the four plain custom patterns (`0`,
  `0.00`, `#,##0`, `#,##0.00`, each optionally followed by `%`), and a refused pattern's refusal names the standard
  format to write instead.

## 0.1.0 — released 2026-11-05 as `v0.1.0`

**Release record.** Released from the Phase 8 tree (`35df489`), whose gate (`pwsh ./verify.ps1`, full lane) ran
green: 75 tests passed and 0 failed, and 104 of 104 specification vectors were certified on .NET and under Fable. The
release commit changes only this record and the publish workflow's nuget.org login.

The first version: the Fact kernel, certified against the Fact wire specification version 1 (corpus of 104
vectors and 12 relations, on .NET and under Fable).

- **Kernel types:** `Fact`, `FactValue`, `MethodRef`, `Disclosure`, `SubjectRef`, `MetricRef`,
  `TemporalExtent`, `Evidence`, `Confidence`; `DecimalText` and `Instant` for the specification's decimal text
  and instants.
- **Definitions as data:** `MetricDefinition` (its unit a `Fuaran.Core.UnitOfMeasure`), `SubjectDefinition`,
  `DisplayFormat`, `StalenessPolicy`, `RollUp`, `DirectionOfBetter`; `MetricUnit`, `CanonicalMethod`,
  `Definition` checks; `Legacy` conversions from free-text units and .NET format strings.
- **Identity:** `Frame`, `Fact.compute` / `computeFor`, the value hash, the effective inputs, the lineage key,
  forecastness; `InputHash`.
- **Laws:** `History.check` / `accept` / `extends` / `visibleAt` / `headOf` / `isHead`; `Freshness`.
- **Codec:** `FactWire.read` / `readText` / `write` / `encode`, the eight document kinds, the definition digest;
  `Refusal` and the closed `RefusalClass` vocabulary.
- **Rendering:** `FactRendering`, `RenderGlyphs`, `CurrencySymbols`.
