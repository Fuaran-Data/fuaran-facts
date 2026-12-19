# Decisions

The record of why this package is the way it is. Each entry is numbered once and never renumbered; a later
decision that changes an earlier one says so and cites it.

---

## D1 — The repository: public at the cut, Apache-2.0 (Phase 8, 2026-11-04)

The repository is public from its first commit (operator, 2026-11-03), under Apache-2.0 with a `NOTICE`, on
`main`. It carries a `README.md` and this record and no private working instructions. The gate's last stage
(`run.ps1`, "boundary") sweeps every tracked file and every commit message for the names a public repository of
this family must never carry, holding the list as SHA-256 digests so that the gate does not publish what it
protects; the list is the Fact wire specification's, which guards the same boundary.

## D2 — A lift, not a rewrite (Phase 8, 2026-11-04)

`Fuaran.Facts` is the Fact kernel lifted from the implementation whose stores already hold fact ids, not written
afresh: the code that minted every stored id is the code that keeps minting it. What came across is the kernel the
specification describes — the record and its value, method, extent, evidence, confidence and disclosure label;
the identity frame, the value hash and the effective inputs; the input-hash form; the lineage key, forecastness and
freshness; the canonical-method selector; the currency-symbol table; and metric and subject definitions as data.
What stayed with that implementation is everything about storing, guarding and showing facts: stores and their
queries, disclosure enforcement (a viewer, an ordering of labels, a taint index, egress mapping), population,
aggregate and plan queries, publication, pipeline tools, and the recompute policy a host runs when an input
changes (the specification's D15).

Three things changed on the way across, each because the specification now says so:

1. **A quantity is decimal text and an instant is ticks** (D6), not a platform decimal and a platform date.
2. **A series names a content address, with an optional locator** (`Series of address * locator`), where the
   value used to be a host's own version key. A `humanAsserted` series fact therefore hashes `series:` + the
   address (the specification's D1 ruling 3); computed and imported series facts are unaffected.
3. **A metric definition's unit is a `Fuaran.Core.Unit` value and its display format a neutral record** (D5),
   where both were free strings.

**Premise checked: the ids agree.** Before anything was written, the published build of the original
implementation was run over the specification's 21 identity vectors and reproduced every id; the test suite
pins 14 further same-input ids it minted (`tests/Fuaran.Facts.Tests/SameInputs.fs`), two of which its own suite
had pinned against an independent computation. Both legs of this repository's gate recompute all of them.

## D3 — Restore path: public, from nuget.org only (Phase 8, 2026-11-04)

Every dependency is published on nuget.org, so `nuget.config` clears every source and names nuget.org alone, and
`Directory.Build.props` declares `<FuaranRestorePath>public</FuaranRestorePath>`. An outside clone restores
exactly what the gate restores. The `Fuaran.Core` packages are pinned through ONE property,
`FuaranCoreVersion` (0.40.3), because they are produced by one repository at one version.

The library takes `FSharp.Core`, `Fuaran.Core.Text` (the pure SHA-256 and the UTF-8 encoder) and
`Fuaran.Core.Unit` (the unit algebra), and nothing else. Both are `FSharp.Core`-only and Fable-clean, which is
what lets this package be both.

*Alternative.* A local folder feed for the development loop, as some siblings carry: rejected, because a
checkout's depth below a shared folder differs between a primary clone and a worktree, so no relative path is
right for both, and because nothing this package needs is unpublished.

## D4 — Not a cohort member (operator, 2026-11-03)

`Fuaran.Facts` is not a member of the coordinated release cohort of the central build packages, on the
reasoning `Fuaran.Eval.Core` recorded for itself: its consumers release on their own rhythm, and the version that
matters to each is the one whose types it compiles against. A cohort obligation would move this package for
reasons none of its consumers can see in its tree. It pins `Fuaran.Core` like any consumer, by one property,
raised when a reason to raise it exists. The producer-side rule is unaffected: a change to the public surface
advances `<Version>` by the draft-slot rule (`STABILITY.md`).

## D5 — Units and display formats: converted by table, refused rather than guessed (Phase 8, 2026-11-04)

The specification makes a metric's unit `Fuaran.Core.Unit`'s canonical text and its display format a neutral
record (its D5 and D6). Stored definitions written before it carry a free-text unit and a .NET numeric format
string, so `Legacy.unitOf` and `Legacy.displayFormatOf` convert them. Each conversion is a table, and anything the
table does not hold, and that is not already the thing it converts to, is refused, never guessed.

**Units.** A census of every metric definition stored in the source implementation and its consumers found these
units, and they convert as follows:

| Stored unit | Converts to | Why |
|---|---|---|
| `GBP` (and any three capitals) | `[GBP]` | an ISO 4217 code is a currency unit of its own dimension in Core |
| `count`, `items`, `units` | `1` | a dimensionless count is `1` (specification §7.2) |
| `ratio` | `1` | a dimensionless ratio |
| `1` | `1` | already canonical |
| `%` | `%` | already canonical unit text |

Anything else is read as unit text by `Fuaran.Core.Unit` (so `ms` and `[GBP]` pass), and refused (`unit-invalid`)
when it does not parse: the empty string, a lower-case code (`gbp`), and words outside the table such as
`bytes`, `tokens` or `B` (which Core reads as the bel, a logarithmic unit it refuses). The census also met such
strings in records that are not metric definitions (telemetry signals and unrelated fields); they are not
converted, and are listed only so the refusal is a known outcome rather than a surprise.

**Display formats.** `""` is `verbatim`. `N<d>` is a grouped `number`, `F<d>` an ungrouped one, `P<d>` a grouped
`percent` and `C<d>` a grouped `currency`, each with `d` fraction digits (two when omitted, the invariant
culture's default). A custom pattern (`#,##0.00`, `£#,##0`) is refused: its meaning belongs to a formatting
library, and a currency glyph written into a pattern is a second statement of the currency the unit already makes.
A `C` format over a unit that is not one currency (stored definitions carry `C0` over `count`) converts, and is
then refused by the definition's own check (`display-format-invalid`), because the specification refuses it.

**Rendering.** A value renders as its metric's format declares (`FactRendering.renderFor`), rounding half away
from zero on exact integer arithmetic, so the rendering is the same on every host. Two deliberate departures from
the .NET formats the stored strings named: a negative currency figure is written `-£1,235` rather than
`(£1,235)`, and a percent as `12.3%` rather than `12.3 %`. The specification fixes the number and leaves the
glyphs to the reader, and `RenderGlyphs` is where a reader states its own. *Superseded by D13:* the
rendering is now the specification's standard, glyphs included, and `RenderGlyphs` is gone.

## D6 — Decimal text and ticks, not platform types (Phase 8, 2026-11-04)

A quantity is `DecimalText`: the text, validated against §3.3, compared numerically by `DecimalText.compare` and
never normalised. An instant is `Instant`: ticks since 0001-01-01T00:00:00Z, the count a .NET `DateTime` holds.
Both are what the specification's bytes are, held exactly on every host: a JavaScript date has millisecond
resolution and a JavaScript number is not a decimal, so a platform type would have made the Fable build hash and
render differently from the .NET one. `DecimalText.ofDecimal` / `toDecimal` and `Instant.ofDateTime` /
`toDateTime` convert on .NET (the scale of a decimal, and the ticks of a date, are kept); an `Unspecified` date is
read as UTC, so an id is a function of the fact alone and never of the zone of the machine computing it.

## D7 — The frame is the specification's, hashed by Core's pure SHA-256 (Phase 8, 2026-11-04)

The identity frame is the length-prefixed `<utf16-length>:<field>` frame the specification states in full, not
`Fuaran.Core`'s content address (the specification's D1 ruling 2). The digest is `Fuaran.Core.Hash.sha256Hex`,
Core's FIPS 180-4 implementation in plain F#, rather than the platform's cryptography, because the platform's does
not compile under Fable and Core's is certified to give the same value on both pipelines. The fact id is bare
hex; a series address and a definition digest carry `sha256:`.

## D8 — Disclosure is labels only (Phase 8, 2026-11-04)

`Disclosure` is the three labels and nothing else. Any ordering of labels, any meet of two of them, and any
string form a host prints them in for its own audit trail is enforcement or presentation, which the
specification leaves to the host (§1, §5.8), so none of it is here.

## D9 — The writer reads back what it writes (Phase 8, 2026-11-04)

`FactWire.write` encodes a document and reads the text back under every rule a reader applies, returning the
refusal if there is one. A fact whose members moved without its id, a history that breaks a law, or a definition
outside its grammar is therefore refused where it is written, not where it is received. `FactWire.encode` is the
unchecked form. There is one reader, and the writer's check is that reader, so the two cannot disagree.

## D10 — The JavaScript leg is a gate stage that runs the corpus, not only a compile (Phase 8, 2026-11-04)

"It compiles under Fable" and "it gives the same answers under Fable" are different claims, and only the second
matters to a browser host. So the certification code (`Certify.fs`), the same-input ids and the rendering vectors
are written once, without a test framework, and run on both legs: by Expecto on .NET, and compiled by Fable and
run under node against the same corpus. The legs differ only in reading a file and parsing the manifest. Both
fail, never skip, when the corpus is absent, and the gate fails when node is. The leg installs no package, so
`run.ps1` resolves the node application directly and shells no `npm`, `npx` or `pnpm`.

Under Fable, `Fuaran.Core` is compiled from source and its internal names come into scope with it, so no file
here opens the `Fuaran.Core` namespace: one of its internal union cases would shadow this library's `Currency`.

## D11 — 0.1.0, a draft, published by tag through Trusted Publishing (Phase 8, 2026-11-04)

The first version is 0.1.0, a DRAFT slot until it is tagged (`STABILITY.md`). `.github/workflows/publish-packages.yml`
packs on a `v*` tag only, logs in to nuget.org through Trusted Publishing (OIDC, no stored key), refuses any
package id outside `Fuaran.Facts.*`, and pushes with `--skip-duplicate`; a branch push reaches no publish job. The
nuget.org policy (owner `Fuaran-Data`, repository `fuaran-facts`, workflow `publish-packages.yml`) is registered
by the operator before the first tag, and the tag is the operator's act. The `Fuaran.*` id prefix on nuget.org is
reserved to the operator's profile (checked 2026-11-04: `Fuaran.Core.*` and `Fuaran.Eval.*` are listed as
verified), and `Fuaran.Facts` was unclaimed.

## D12 — Supersession is derived at acceptance (Phase 8, 2026-11-04)

`History.accept` is the one place `Supersedes` is set: it verifies the incoming fact's id, makes it supersede its
lineage's current head (or nothing, for a lineage's first fact), and refuses a fact whose `AsOf` does not exceed
that head's, since a history with it would break L3. Accepting an id the history already holds changes nothing
(L2). Whatever `Supersedes` a caller set on a draft is ignored, because the specification derives it and never
takes it from a producer.

## D13 — 0.2.0: a host with stored facts adopts without migrating them, and one rendering is the standard (Phase 35, 2026-11-16)

0.1.0 was to be the kernel of the implementation whose stores already hold fact ids, lifted (D2). A probe run there
against 0.1.0 found its ids equal on every case and four differences that reach data at rest or text a reader sees:
the lineage key (0.1.0 framed it; that implementation's stores index a digest of the `|`-joined form), the saved
shape of a fact (a quantity as a JSON number, an instant as an ISO date, where 0.1.0's types serialise otherwise), a
series address (the store's own data version key, which 0.1.0's grammar refused), and the rendering of numbers. Three
operator rulings (2026-11-15) settled them, and the Fact wire specification moved first, in its revision 1.1 (its
D2). This entry records what the package did. **Premise checked at take:** each of the four differences reproduced
against the published 0.1.0, and the same probe run against this tree's build shows none.

**(1) The lineage key is the specification's `|`-joined form.** `Fact.lineageKey` joins the subject, metric, period
and method renderings with `|` (`Fact.LineageSeparator`), and `Fact.lineageDigest` is the SHA-256 of its UTF-8 bytes,
what a store indexes a lineage by. The reader refuses `|` inside a hierarchy, a path member and a metric id
(`token-invalid`), so no two lineages share a key; a method's members keep `|`. This supersedes D2's framed key.

**(2) A series address is typed: `ContentAddress` or `HostKey`.** `FactValue.Series` carries a `SeriesAddress`, and
`SeriesAddress.tryParse` tells the two forms apart by text alone, refusing text in a content-hash form that is not a
sha256 content address. A consumer can therefore tell an address it can verify from a key only its host resolves.
This supersedes D2's change 2 for stores that keyed their series by version.

**(3) The legacy saved shape is read, never written (`LegacyFact.read`).** The shape is what the earlier kernel's
general-purpose serialiser wrote: PascalCase members, a quantity as a JSON number whose token text is kept as the
decimal text, an instant with seven fractional digits and with or without `Z` (UTC either way; an offset is refused,
because that serialiser never wrote one), a union case as an object named for it. What is read is held to every
rule the specification's reader applies, through `FactWire.write`, so there is still one reader (D9): a legacy fact
whose id is not the digest of its own members is refused. `FactWire` is the only writer; nothing writes the legacy
shape, so a store converts to the specification's encoding whenever it next writes a fact, and never has to.
`tests/Fuaran.Facts.Tests/LegacyShape.fs` pins eight facts as that serialiser wrote them, one of each value kind, a
date with no zone and every disclosure label, each with the id and lineage key that implementation minted; both legs
read them back.
*Alternative.* Serialiser converters on the package's types keeping the legacy shape: it would make the legacy shape
a second wire, written as well as read, and tie the package to one serialiser.

**(4) The rendering is the specification's standard, rule 1 (its §10).** `FactRendering.renderFor` is the standard;
`FactRendering.Rule` is its number and `FactRendering.renderUnder` refuses a rule this version does not implement.
`RenderGlyphs` and `renderWith` are removed: the standard fixes the glyphs, and a hook for swapping them would be a
second renderer, which ruling 2 removes. A prefixed currency unit now shows its prefix after the number (`£12.50k`),
because 0.1.0's `£12.50` for `12.5` in `k[GBP]` misstated the amount. The rendering vectors that were this
repository's own (`RenderingVectors.fs`) are now the specification's `rendering` corpus family, certified on both
legs, so the file is gone. **Two renderings a deployed host shows change** from the format strings stored
definitions name: a negative currency figure is `-£1,235` where the platform's format gave `(£1,235)`, and a percent
is `12.3%` where it gave `12.3 %` (D5 already chose both for this package; the standard now makes them every host's).

**(5) Conversions from stored definitions (extends D5).**

| Stored | Converts to | Why |
|---|---|---|
| unit `bytes` | `1` | Core admits no unit of information; a byte count is a count (specification §7.2) |
| format `0`, `0.00`, … | `number`, ungrouped, as many digits as zeros | the one display format the pattern names |
| format `#,##0`, `#,##0.00`, … | `number`, grouped | likewise |
| either of the above followed by `%` | `percent`, grouped as the pattern is | likewise |
| any other custom pattern | refused, naming the standard format to write | its meaning is a formatting library's |

A refused pattern names its replacement: `£#,##0.00` is "write the currency as the metric's unit and use `C2`",
`#,###` is `N0`, `0.##` is `F2`. A `C` format over a unit that is not one currency (stored definitions carry `C0`
over `count`, which the platform's format rendered as `¤10`) converts and is then refused by the definition check, as
D5 said; the replacement is `N0`.

**(6) The recompute policy is the host's, carried beside the wire members.** `MetricDefinition.RecomputePolicy`
(`Eager`, `OnQuery`, `Manual`; `None` undeclared, which a host treats as `Manual`) lets a host use this package's
definition type alone (ruling 3). `FactWire` neither writes nor reads it, so a definition's bytes and digest do not
depend on it and two deployments that schedule recomputation differently still agree on what a metric means; a
definition read from the wire declares none, and its host sets its own (specification D2, ruling 5). Staleness stays
in whole seconds, and the unit and display format stay typed. **The mapping from a time span** is
`Legacy.windowSecondsOf`: a `System.TimeSpan` that is a whole number of seconds from 1 to 2147483647 converts to that
many seconds, and any other span is refused (`shape-invalid`) rather than rounded.

## D14 — 0.2.1: facts at rest read with every token they were stored with, and the Fable source compiles beside Core (Phase 37, 2026-11-16)

The first host to build on 0.2.0 found two faults its probe had not reached. **Premise checked at take:** both
reproduced in this repository before any change, and neither reproduces after it.

**(1) The legacy reader tolerates the refused tokens at rest, and nowhere else.** 0.2.0's `LegacyFact.read` held a
stored fact to every rule the wire applies, through `FactWire.write`, so a fact a store kept before the
specification refused a separator inside a token no longer read: a path member containing `>` or `|`, or empty; a
hierarchy containing `/` or `|`; a metric id containing `|`; a computed method's operation or version containing
`:`; a distribution key containing `=` or `;`. A host with such facts at rest could not adopt without rewriting
them, which D13 exists to prevent. The specification now states the tolerance (its §3.5 and D3, revision 1.2).

`LegacyFact.read` now checks what it read through `FactWire.checkStored`: `FactWire`'s own fact reader with the token
rules waived and nothing else, so the id is verified exactly as before and there is still one reader. The fact is
returned as stored, its id and lineage key unchanged; their bytes are not touched. `FactWire.read` and
`FactWire.write` are unchanged: every document and every writer still refuses each token, so a fact read with one
cannot be written, and a new fact cannot carry one. *Read, never write* now holds at the token level as well as at
the shape level.

**The ambiguity, per token** (§3.5 states it normatively; `LegacyShape.ambiguities` pins one pair per row on both
legs). The renderings are joined, not framed, so a tolerated token can make two different facts render alike:

| Token at rest | Two facts can share | And the other fact can be one a writer accepts |
|---|---|---|
| `>` in a path member | the id and the lineage key (`["a>b"]`, `["a";"b"]`) | yes |
| an empty path member | the id and the lineage key (`[""]`, `[]`; `["a";""]`, `["a>"]`) | yes (the empty path) |
| `/` in a hierarchy | the id and the lineage key (hierarchy `a/b` path `["c"]`; hierarchy `a` path `["b/c"]`) | yes |
| `\|` in a path member, hierarchy or metric id | the lineage key only, never the id | no |
| `:` in an operation or version | the id and the lineage key (`("a:b","c","d")`, `("a","b","c:d")`) | yes |
| `=` or `;` in a bucket key | the id of a `humanAsserted` fact, never the key | yes |

The reader returns each fact as stored and never merges two because they render alike: a reader that merges loses
data. What a host does is the specification's to say (§3.5): compare members before treating an id or key hit as
the same fact when either carries a tolerated token, and keep two facts as two; a host that wants the ambiguity
gone asserts its stored facts again under admitted tokens, as new lineages, by a migration of its own.

*Alternatives.* (a) A separate reader entry point for tolerant reads: two legacy readers, one of which a host would
call by mistake, for no gain; the legacy shape only ever holds data at rest. (b) Escape or re-frame the tokens:
changes the bytes of exactly the keys and ids a store already indexes. (c) A flag on `FactWire.read`: puts the
tolerance on the wire's own entry point, where a document reader could switch it on.

**(2) No qualified path into `Fuaran.Core` is written in an expression.** `Definitions.fs` wrote
`Fuaran.Core.Unit.render`, `.parse` and `.dimensionless`. A Fable consumer compiles this package's source and
`Fuaran.Core.Column`'s source into one project, and there `Fuaran.Core.Unit` in an expression resolves to the union
case `FieldChange.Unit` (declared with `RequireQualifiedAccess` in the same namespace) before the Unit module: 18
errors, at Column 0.42.0 and at 0.40.3 alike. Writing the namespace out does not help, and no expression can say
"the module". A module abbreviation's right-hand side resolves among modules and namespaces only, so each file that
calls into Core declares one (`UnitAlgebra` for `Fuaran.Core.Unit`; `CoreHash` for `Fuaran.Core.Hash` in `Text.fs`
and `Json.fs`, which no Core source shadows today but could) and calls through it. An abbreviation is always
private, so the public surface does not move. **The sweep:** every other reference into `Fuaran.Core` is in a type
position (`Fuaran.Core.UnitOfMeasure`), where a union case cannot resolve; `Fuaran.Core` is opened nowhere; and the
bare names this package uses resolve in `Fuaran.Facts` before any parent namespace.

**The gate holds it.** The existing JavaScript leg is now consumer-shaped: its Fable project
(`tests/Fuaran.Facts.Tests/Fable/`) references the published `Fuaran.Core.Column`, at the version a current consumer
takes (0.42.0, the project's `FuaranCoreColumnConsumerVersion`), so the package's source and Column's source are
compiled in one Fable project. Before this it compiled no Core source beside the package, which is why it could not
see the fault. Besides certifying the corpus, it now runs the unit functions it compiled and a value of Column's own
union. One project compiles one Column version, so the leg does not also compile the package beside Column at this
repository's own `FuaranCoreVersion` (0.40.3). The fault reproduced identically at both versions before the fix, and
the leg covers the version consumers take. `FuaranCoreVersion` stays 0.40.3: the fix needs nothing newer.

*Alternatives.* (a) Ask Core to rename the case or the module: a fix in another repository's public surface, for a
resolution rule any consumer source can trigger. (b) `open Fuaran.Core` and bare `Unit.render`: opens Core's
internal names under Fable, one of which (`Currency`) shadows this package's own, which is why nothing opens it.

## D15 — 0.2.2: a definition id admits upper case, so a host's declared ids are ids as they stand (Phase 46, 2026-11-27)

A host on a platform that checks every declared definition through `Definition.checkMetric` / `checkSubject`
declares its metric and subject ids in camelCase, as it did before this package existed, and 0.2.1 refused every one
(`token-invalid`), so its registry was refused and it did not start. A definition id is an input to every fact id
that names it, so the host cannot rename them without re-keying everything it has stored. **Premise checked at
take:** reproduced against the released 0.2.1 from nuget.org (`minOrderValue` and `revenuePerShopper` refused by
`checkMetric`, a camelCase subject id by `checkSubject`, and a definition document carrying one by `FactWire.read`
and `write`), while a FACT naming `minOrderValue` was always read and written: a fact's metric and hierarchy are held
to §3.5's separators alone. D14's tolerance waives §3.5's fact tokens on data at rest and never reached a
definition.

**(1) The package follows the specification's revision 1.3 (its D4): `[A-Za-z0-9][A-Za-z0-9._-]*`, case-sensitive,
never folded.** The rule is stated once, in `TextRules.isDefinitionId`, and both its callers follow it: `Definition`'s
id check (for `checkMetric` and `checkSubject`) and `FactWire`'s definition reader (for every definition and registry
document, and so for every writer and digest, which read their own text back). Nothing is rewritten: an id is
checked as declared and written as declared, and every fact id, lineage key and definition digest computed over it
is the bytes it was. `SameInputs` pins three fact ids over camelCase ids, minted by the released 0.2.1 before the
change, on both legs; the corpus pins the same through `identity/*-camel-case-ids`, which 0.2.1 also verifies.
**What is still refused:** a leading `.`, `_` or `-`, a space, a non-ASCII letter or any other character
(`token-invalid`); the empty id (`shape-invalid`, as before, now stated by the text).

**(2) Two ids that differ only by case are two ids.** Both are admitted, in one registry or two; a registry orders
them ordinally, upper case first, as it always ordered ids. Refusing the pair would add a second notion of id
equality, and would reach only a registry document: a host's own registry checks one definition at a time through
`checkMetric`, which cannot see the other id. The specification says a registrant SHOULD NOT declare such a pair,
and refusing one is the host's.

**(3) Additive, and binary-compatible with 0.2.1.** The change is the body of one internal predicate: no public
type, member or signature moves, so an assembly compiled against 0.2.1 (a platform's metric registry among them)
runs against 0.2.2 and gets the widened acceptance by raising only this package's version. Every definition valid
under 0.2.1 is valid under 0.2.2 and reads the same. 0.2.1 refuses a document carrying a newly admitted id
(`token-invalid`) and never misreads it.

*Alternatives.* (a) A lenient check behind a new entry point, or a flag a host sets: a platform compiled against
0.2.1 calls `checkMetric` and nothing else, so it would have to change and release before any host on it could
start, and two hosts would then disagree on which definitions are valid. (b) Fold or normalise ids on the way in:
moves every fact id over them. (c) Leave the package and have the host rename: re-keys its stored facts.

## D16 — 0.3.0: the package moves to Core 0.46.0, and a raised floor on a type the surface names is breaking (Phase 49, 2026-12-01)

A downstream consumer that pins `Fuaran.Core` 0.46.0 found its restore graphs holding a second Core version, pulled
by this package's floor of 0.40.3 on `Fuaran.Core.Text` and `Fuaran.Core.Unit`. One Core version per graph is the
consumer's condition for its own release, so this package moves. **Premises checked at take:** `<Version>` was 0.2.2
and `v0.2.2` was tagged and served by nuget.org, so 0.2.2 named a released contract and the move needs a new slot;
`FuaranCoreVersion` was 0.40.3, one property for both packages; `nuget.config` names nuget.org alone, and nuget.org
serves both packages at 0.46.0. All three held.

**(1) Measured before any change: the raise costs nothing in this package.** With the pin at 0.46.0 and nothing
else changed, the restore resolved both packages at 0.46.0, the build had no error and no warning, the suite passed
96 of 96, and both legs certified 161 of 161 vectors and 14 relations. Core's record agrees: its `api/` baselines for
`Fuaran.Core.Text` and `Fuaran.Core.Unit` are byte-identical at `v0.40.3` and `v0.46.0`, `Fuaran.Core.Unit`'s
sources did not change in the range, and `Fuaran.Core.Text`'s two changes (Core Phases 609 and 616, both in 0.44.1)
are classed internal by Core, with no vector moving. The specification's corpus, re-emitted by its own emitter,
moved no byte, so the specification takes no commit; the kernel re-encodes every vector to its bytes and recomputes
every digest on both legs, and a fixture mutated by one byte turns the certification red. No source changes.

**(2) The class is breaking, and the version is 0.3.0.** The public surface names `Fuaran.Core.UnitOfMeasure`
(`MetricDefinition.Unit`, `MetricUnit.text` / `tryParse` / `currencyParts`, `Legacy.unitOf`,
`FactRendering.formatDecimal`), and `Fuaran.Core` is pre-1.0, where a minor is allowed to break. A consumer that takes
this version is made to take Core 0.46.0 too (a lower pin of its own is a restore-time downgrade, `NU1605`), so it
moves across six Core minors whose cost is Core's to state and may not be nothing for it. What a version tells a
consumer is what adopting it costs, so the slot is the next minor, not a patch on 0.2.2, though no member of this
package moved.

**(3) The JavaScript leg compiles beside Column at the repository's own pin.** D14 made the leg consumer-shaped at
the Column version consumers took (0.42.0) while the pin stayed 0.40.3, so the leg and the package saw two Core
versions. `FuaranCoreColumnConsumerVersion` now defaults to `$(FuaranCoreVersion)`: the leg compiles the package
beside `Fuaran.Core.Column` 0.46.0, as a consumer holding one Core version does, and the next raise moves both
in one edit.

*Alternatives.* (a) 0.2.3, on the ground that no member moved: tells a consumer the update is free when it moves
their Core by six minors. (b) Leave the floor at 0.40.3 and let a consumer lift it: keeps the second version in
every graph that does not itself pin `Fuaran.Core.Text` and `Fuaran.Core.Unit`, which is the defect. (c) Keep the leg at a separate consumer
version: two versions to raise, and a leg that compiles a graph no consumer holds.

## D17 — 0.4.0: `ModelledFact` is a distinct type and tenth document kind, `RefusalClass` stays closed, and one codec serves both readers (Phase 60, 2026-12-07)

The Fact wire specification revision 1.4 (Phase 59) defines `ModelledFact` (`kind` `"modelled-fact"`, §11) for
published model outputs and approved model quantities, keeping observed data `Fact` records (including forecast
facts whose forecastness is derived from `period.to > asOf`) separate and unchanged. **Premises checked at take:**
the specification clone is at revision 1.4 with 196 conformance vectors (35 in family `modelled-fact`) and 23
relations, keeping `RefusalClass` closed at 22 codes (held); Phase 58 landed bounded JSON nesting depth
(`Json.MaxDepth = 64`) in `0.3.1` DRAFT while keeping `Distribution` `valueText` unescaped per `FACT_WIRE.md` §4.4
and D14 (sharpened: Phase 60 advances the untagged `0.3.1` draft to `0.4.0` DRAFT per `STABILITY.md`).

**(1) Separate kernel types and a tenth `FactDocument` case make `0.4.0` a breaking release.** `ModelledFact`,
`ModelProvenance`, `ModelRunMode` (`Frozen | ExtendedPreview | RefitPreview | Promoted`) and `ModelUncertainty` live
in `ModelledFact.fs` as distinct F# types, so a caller cannot pass a modelled output where an observed `Fact` is
required. Adding `ModelledFactDocument of ModelledFact` to `FactDocument` follows D13 (when `RenderedValueDocument`
was added in `0.2.0`): every document kind in `FACT_WIRE.md` §9.6 is a case of `FactDocument`, so the corpus harness
certifies all ten kinds uniformly on .NET and Fable. Because `FactDocument` is closed under `FS0025`, adding a case
is breaking and advances the untagged `0.3.1` draft slot to `0.4.0` (`STABILITY.md`).

**(2) `RefusalClass` remains closed at 22 codes.** Per `FACT_WIRE.md` §3.6 and §11.6, `ModelledFact` validation
reuses existing refusal classes (`kind-unknown` for cross-type reads and `modelled-fact` inside `factHistory` or
`factStatus`; `shape-invalid` for relabelled payloads, malformed `sha256:` content addresses, unknown `runMode`,
half-intervals, `confidenceLevel` without an interval, or empty `distributionSummary`; `token-invalid` for `|` in
model tokens or `=` / `;` in `distributionSummary` keys; `decimal-invalid` for negative `standardError` or
`confidenceLevel` outside `(0, 1)`; `interval-inverted` for `lower > upper`; `fact-id-mismatch` for a mismatched
id). No consumer matching on `RefusalClass` breaks.

**(3) One canonical JSON codec backs both `FactWire` and `ModelledFactWire`, failing closed on `kind` first.**
`ModelledFactWire` (`read`, `readText`, `write`, `writeBytes`, `encode`) delegates directly to `FactWire`'s single
reader/writer with `expectedKind = Some "modelled-fact"`, and `FactWire.readFact` / `readFactText` pass
`expectedKind = Some "fact"`. Checking `kind` before the body matches the specification's resident reader: even a
malformed document of the other kind is refused with `RefusalClass.KindUnknown`, while a relabelled payload whose
`kind` matches the reader fails required-member validation with `RefusalClass.ShapeInvalid`. Sharing `subjectTree`,
`periodTree`, `evidenceTree`, `disclosureTree`, `valueTree` and the JSON primitives in `FactWire.fs` eliminates
duplicate codec logic between observed and modelled facts.

*Alternatives.* (a) Implement a standalone duplicate JSON codec inside `ModelledFact.fs`: duplicates `readSubject`,
`readValue`, `readPeriod`, `readEvidence`, `readDisclosure` and `valueTree`, creating drift risk between `Fact` and
`ModelledFact` validation. (b) Omit `ModelledFactDocument` from `FactDocument` to avoid a breaking version bump:
splits top-level document dispatch in two and breaks whole-corpus certification through `FactWire.read`. (c) Reuse
`Fact` with a `MethodRef` case for models: collapses the compile-time and wire-level separation between observed data
and model outputs.

## D18 — 0.4.1: unconditional duplicate-key refusal and canonical ordering alongside unknown extension members (Phase 71, 2026-12-11)

The Fact wire specification revision 1.5 (Phase 71, `DECISIONS.md` D6 in `Fuaran-Fact-Specification`)
closes the bypass where appending any unknown extension member (`"_ext":1`) skipped the whole-document
re-encoding check and thereby silently disabled duplicate-key refusal, record member ordering, and map
key ordering, and makes `Json.MaxDepth = 64` (landed defensively in Phase 58 / `0.4.0`) normative.
**Premises checked at take:** `Json.MaxDepth = 64` and its .NET and Fable tests were already present
from Phase 58/60 (sharpened); `Json.parse` still accepted duplicate keys and `FactWire.tryMember` used
`List.tryFindBack`, while `FactWire.members`, `Distribution.buckets`, and
`ModelUncertainty.distributionSummary` relied solely on `ctx.Unknown.Count = 0 && encode doc <> text`
for ordering (held).

**(1) Unconditional duplicate-key refusal in `Json.parse` (`RefusalClass.ShapeInvalid`).** `Json.parse`
tracks seen keys per JSON object with a pure F# `Set<string>` (Fable-portable and immune to JavaScript
prototype-chain names) and fails immediately on any repeated member name at any nesting depth — top-level
records, nested records, maps, unknown extension objects, and `LegacyFact.read` alike. `FactWire.tryMember`
simplifies from `List.tryFindBack` to `List.tryFind`. `RefusalClass` stays closed at 22 codes.

**(2) Record known-member order and map-key order enforced independently of `ctx.Unknown.Count`
(`RefusalClass.NotCanonical`).** `FactWire.members` verifies that the declared members appear in
declaration order (unknown members may be appended or interleaved without disturbing declared order),
and `checkMapOrder` verifies strictly ascending UTF-16 ordinal key order (`Ordinal.compare`) on
`Distribution.buckets` and `ModelUncertainty.distributionSummary`. Violations are recorded on `Ctx` and
refused as `RefusalClass.NotCanonical` at the end of `readParsed`, preserving `FACT_WIRE.md` §3.6's
check-ordering rule (member shape, token, decimal, instant, interval, and id checks run first, identical
to documents without unknown members).

**(3) Certified against revision 1.5 (204 vectors, 23 relations) on .NET and Fable.** No public type or
signature changes; every document valid under `0.4.0` remains valid and hashes identically, riding the
existing `0.4.1` draft slot (`STABILITY.md`).

*Alternative.* Re-encoding unknown members back into the byte-equality check: requires preserving raw
JSON formatting and arbitrary member placement of unknown extensions, which contradicts `FACT_WIRE.md`
§3.2's rule that readers ignore unknown members and drop them on re-encoding.

## D19 — 0.4.1: proportional allocation in the fact reader without relaxing any rule (Phase 93, 2026-12-11)

**Premise check and baseline profile (commit `7f801cf`, .NET 10, Release, warmed up, inputs constructed outside the measured loop).**
Reading a table-cell-shaped canonical `fact` document (867 UTF-8 bytes: scalar value, computed method,
two input hashes, `resultRef`, three-segment subject path, period with label, `Surfaceable` disclosure)
through `FactWire.readFactText` allocated **41,488 B (47.9x)** per read (mean ~13–22 µs; Debug:
50,088 B, 57.8x). Across all 33 valid `fact` vectors in the revision 1.5 conformance corpus (mean 667 B),
one read averaged **37,105 B (55.7x)** — ranging from 39.7x (`record/accept-unknown-member`, 846 B, which
skips canonical re-encoding because of its unknown member) to 63.4x (`identity/asserted-interval`, 561 B).
The premise held: allocation was roughly 48x–63x the document's byte size, far above 4x.

Per-phase breakdown on the 867-byte table-cell fact (Release):

1. **`Json.parse` (JSON tree): 18,232 B (43.9%).** Allocated a fresh `StringBuilder` + `char[]` for every
   JSON string (both keys and values), a `ResizeArray`, a `Set<string>` red-black tree, and a `List.ofSeq`
   copy for every object, plus `JsonValue` AST wrappers and `(string * JsonValue)` tuples.
2. **Field readers and checks (residual): 9,176 B (22.1%).** Included the irreducible returned `Fact`
   graph (~1,696 B, 1.96x: UTF-16 field strings, F# records, list cons cells, `Ok` wrapper),
   `DecimalText.tryParseAt` (240 B, 0.6%: `bigint` and substring slices), `Instant.tryParseAt` (3x = 280 B,
   0.7%: option/tuple intermediates), and ~6,960 B of temporary path concatenations (`at + ".field"`,
   `sprintf`), `FactWire.members` (`List.choose`, `List.contains`, `tryMember` closures), and `Ctx` buffers.
3. **`Fact.computeFor` (id verification): 5,416 B (13.1%).** `Fact.identityFields` took 2,112 B (including
   two `Instant.toIdentity` calls at 1,104 B via `pad` and string concatenations), `Frame.text` took
   2,192 B (growing `StringBuilder` + `string f.Length`), and `TextRules.sha256Hex` took 1,112 B
   (`CoreHash.utf8Bytes` 384 B + `CoreHash.sha256HexOfBytes` 728 B).
4. **`FactWire.encode` (canonical byte-equality check): 8,664 B (20.9%).** Rebuilt the entire `JsonValue`
   tree (`factTree` 2,936 B + 3x `Instant.toWire` 1,416 B) and serialized it with `Json.write` (4,312 B)
   solely to check `encode doc <> text`.

**Target (stated from the profile before implementation).**

- **Table-cell fact (867 UTF-8 bytes):** at most **4.0x** the document's UTF-8 byte size in Release
  (<= 3,468 B per read).
- **Fixed set (table-cell fact + 8 representative corpus facts, and mean across all 33 valid corpus
  facts):** mean at most **5.5x** of UTF-8 document size in Release, with every individual computed/imported
  canonical fact at most **5.0x** and every `humanAsserted` fact (which computes two SHA-256 digests:
  `valueHash` and frame digest) at most **6.5x**.
- **Suite regression guard (`Tests.fs`, .NET leg):** holds the fixed set under the stated target plus
  explicit headroom for Debug builds (where `run.ps1` executes the test suite).
- **What stays as it is and why:**
  1. The returned `Fact` object graph (~2.0x UTF-8 size because .NET strings are UTF-16 with object
     headers, plus public F# records and lists) — public types and signatures do not change.
  2. Unconditional id verification using `Fuaran.Core.Hash.sha256HexOfBytes` (~728 B per digest; one
     digest for `Computed`/`Imported`, two for `HumanAsserted`) — a fact's id is never trusted, and
     keeping the pure F# digest keeps the .NET and Fable implementations identical with zero
     platform-conditional cryptography.
  3. Every specification and Phase 71 rule — `MaxDepth = 64`, unconditional duplicate-key refusal,
     canonical record member order and ascending ordinal map key order even alongside unknown members,
     and every refusal class and path unchanged.

**Design and implementation (pure F#, Fable-clean).**

1. **Single-pass canonical `Fact` reader (`FactWire.FastFactReader` / `tryFastReadFact`) with
   general-path fallback.** `FactWire.readFactText`, `FactWire.readFact`, and `FactWire.readText` read
   canonical `"fact"` documents (no whitespace, canonical string escapes, exact declaration order, no
   unknown members) in one pass directly from `text` without building a `JsonValue` AST, allocating key
   strings, concatenating error paths, or re-encoding the document. Every §3.1–§3.6 rule (UTF-16
   surrogate well-formedness, canonical escaping, token separators, decimal/instant/interval/period
   invariants, strictly ascending ordinal map keys, and `Fact.computeFor fact = id`) is enforced inline.
   On any deviation — whitespace, non-canonical escape, unknown extension member, out-of-order member,
   duplicate key, depth violation, or any semantic refusal — it returns `ValueNone` and falls back to
   `Json.parseChecked` + `readParsed`, preserving every refusal class, path, and message identically.
2. **Direct UTF-8 identity framing (`Identity.fs`, `Instant.fs`).** `Fact.compute` / `Fact.computeFor`,
   `Fact.valueHash`, and `Frame.digest` compute the exact UTF-8 byte length of the identity frame and
   write it directly into a single `byte[]` (with `Instant.writeIdentityBytes` writing the 28-byte ASCII
   identity timestamp in place and 0–2 inputs ordered without allocating an array), then hash once via
   `Fuaran.Core.Hash.sha256HexOfBytes`. `Instant.tryParseSlice` parses wire timestamps directly from a
   `(text, start, len)` slice without intermediate substrings, options, or tuples, and `Instant.toWire`
   / `toIdentity` format into a single fixed `char[]`.
3. **Allocation-free decimal validation and comparison (`DecimalText.fs`).** `DecimalText.tryParseAt`
   and `DecimalText.compare` validate the §3.3 grammar, 28-digit scale cap, negative-zero rule, and
   2⁹⁶ − 1 coefficient bound (`79228162514264337593543950335`) directly over string characters without
   constructing `bigint` or intermediate substrings.
4. **Optimized general JSON parser and canonical-format tracking (`Json.fs`, `FactWire.fs`).**
   `Json.parseChecked` avoids `StringBuilder` on unescaped strings, uses a linear duplicate-key scan for
   objects up to 16 members before promoting to `Set<string>`, and tracks whitespace and canonical
   string/integer formatting inline so `FactDocument` and `ModelledFactDocument` no longer rebuild and
   re-encode the whole document when `ctx.Unknown.Count = 0`. `FactWire.tryMember` and `FactWire.members`
   avoid closures and intermediate `List.choose` allocations.

**Measured result (.NET 10, Release and Debug, warmed up, inputs constructed outside the loop; both .NET
and Fable certified against all 204 corpus vectors and 23 relations).**

| Document | UTF-8 B | Before (Rel) | After (Rel) | Ratio (Rel) | After (Dbg) | Time before → after (Rel mean / p95) |
|---|---:|---:|---:|---:|---:|---|
| Table-cell fact (scalar, computed, 2 inputs) | 867 | 41,488 B (47.9x) | 2,944 B | **3.4x** (target <= 4.0x) | 2,976 B (3.4x) | 21.7 / 33.9 µs → 2.3–12.3 µs |
| `identity/computed-scalar` | 797 | 40,576 B (50.9x) | 2,888 B | **3.6x** (target <= 5.0x) | 2,888 B (3.6x) | 17.8 / 22.3 µs → 2.7 / 3.7 µs |
| `identity/computed-fractional-instants` | 799 | 40,200 B (50.3x) | 2,664 B | **3.3x** (target <= 5.0x) | 2,696 B (3.4x) | 12.6 / 22.0 µs → 2.3 / 2.5 µs |
| `lineage/computed-scalar` | 643 | 37,320 B (58.0x) | 2,248 B | **3.5x** (target <= 5.0x) | 2,280 B (3.5x) | 13.1 / 17.6 µs → 1.8 / 2.2 µs |
| `identity/computed-non-ascii` | 642 | 36,528 B (56.9x) | 2,176 B | **3.4x** (target <= 5.0x) | 2,176 B (3.4x) | 14.3 / 22.4 µs → 1.9 / 2.6 µs |
| `identity/asserted-scalar` (2 digests) | 544 | 34,176 B (62.8x) | 2,728 B | **5.0x** (target <= 6.5x) | 2,728 B (5.0x) | 15.0 / 21.3 µs → 2.1 / 2.8 µs |
| `identity/asserted-interval` (2 digests) | 561 | 35,552 B (63.4x) | 2,752 B | **4.9x** (target <= 6.5x) | 2,752 B (4.9x) | 15.1 / 20.6 µs → 2.1 / 2.9 µs |
| `identity/asserted-distribution` (2 digests) | 669 | 41,280 B (61.7x) | 3,952 B | **5.9x** (target <= 6.5x) | 3,984 B (6.0x) | 18.4 / 24.5 µs → 3.2 / 3.9 µs |
| `record/accept-unknown-member` (lenient) | 846 | 33,568 B (39.7x) | 14,712 B | **17.4x** (general path) | 15,480 B (18.3x) | 9.9 / 15.6 µs → 5.9 / 7.4 µs |
| **All 33 valid corpus facts (mean)** | **667** | **37,105 B (55.7x)** | **3,093 B** | **4.6x** (target <= 5.5x) | **3,127 B (4.7x)** | — |

On the 867-byte table-cell fact, `Fact.computeFor` dropped from 5,416 B to 1,112 B (384 B UTF-8 frame
buffer + 728 B `Fuaran.Core.Hash.sha256HexOfBytes`), `DecimalText.tryParseAt` dropped from 240 B to
24 B, and total temporary overhead above the irreducible retained `Fact` (~1,720 B) and SHA-256
(1,112 B) dropped from ~34 KB to ~112 B (14.1x overall reduction). `Tests.fs` enforces these bounds
on the .NET leg (verified red against a 2.0x probe before setting the stated target). No public
signature, wire format, or fact id changed.

*Alternatives.* (a) Skip id verification or canonical checking on stored facts: rejected — violates the
specification's rule that a reader verifies every id and never trusts stored bytes. (b) Replace
`Fuaran.Core.Hash` with `#if !FABLE_COMPILER` `System.Security.Cryptography.SHA256` and `stackalloc`:
would save a further ~1.1 KB on .NET only, at the cost of diverging the .NET and Fable implementations
when pure F# already meets <= 4.0x (3.4x measured) on both targets. (c) Optimize `Json.parse` alone
without a single-pass fact reader: `Json.parse` + AST + field readers still allocates ~12–15 KB
(~15x–18x) on an 867-byte fact, far short of proportional allocation.

## D20 — 0.5.0: the package moves to Core 0.48.0, and the slot is a minor by D16 (2026-12-15)

A consumer holds one `Fuaran.Core` version per restore graph, and another package in such a graph is already on Core
0.48.0, so this package's floor of 0.47.1 kept a second Core version beside it. **Premises checked at take:**
`<Version>` was 0.4.2 and `v0.4.2` was tagged and served by nuget.org, so the move needs a new slot;
`FuaranCoreVersion` was 0.47.1, one property for every Core package; nuget.org serves `Fuaran.Core.Text`,
`Fuaran.Core.Unit` and `Fuaran.Core.Column` at 0.48.0.

**(1) Measured: the raise costs nothing in this package.** With the pin at 0.48.0 and nothing else changed, the
restore resolved both packages at 0.48.0, the build had no error and no warning, the suite passed 105 of 105, and
both legs certified 204 of 204 vectors and 23 relations, the JavaScript leg compiling beside `Fuaran.Core.Column`
0.48.0. Core's record agrees: none of the nine `api/` baselines that moved between `v0.47.1` and `v0.48.0` is
`Fuaran.Core.Text` or `Fuaran.Core.Unit`, and neither package's sources changed in the range. Core 0.48.0's Phase 893
adds `Int64` cases to the closed `ColumnType`, `Cell` and `ColumnData` unions; no source here (library, suite or
JavaScript leg) matches over any of them, by compiler (`FS0025` is an error here, and none fired) and by text search,
and the library carries no Core 64-bit value, so there is no arm to name and no value to carry or refuse. The leg's
one match over a Column union is over `FieldChange.Unit`, which 0.48.0 did not move. No source changes.

**(2) The class is breaking, and the version is 0.5.0.** D16 rules that a raised floor on a type the surface names
(`Fuaran.Core.UnitOfMeasure`) is breaking when the Core range it moves a consumer across is not free, because the
number is what tells a consumer what adopting it costs. Core 0.48.0 is a breaking minor whose closed-union additions
reach any consumer that matches over a column type or a cell. So the slot is the next minor, not 0.4.3. The 0.4.2
slot raised the floor from 0.46.0 to 0.47.1 as a patch, across Core's breaking 0.47.0; it recorded no decision
departing from D16, and this slot follows D16 rather than that precedent.

*Alternatives.* (a) 0.4.3, after 0.4.2: tells a consumer the update is free when it moves their Core across a
breaking minor. (b) Leave the floor at 0.47.1: keeps the second Core version in the graph, which is the defect.

## D21 — `Fuaran.Facts.Trust`: a companion package projects the Fact kernel onto Fact-free `Fuaran.Trust` (2026-12-19)

`Fuaran.Facts` carries disclosure labels as data and attaches no enforcement rule to them (D8), while `Fuaran.Trust`
provides pure, formally verified governance evaluators for disclosure egress, derivation taint, version-narrowed and
contributor-scoped declassification, crossing budgets, and `ModelInput` admission over abstract `TrustClassification`,
`TrustNode`, and `DisclosedItem` values with zero dependency on `Fuaran.Facts`. Consumers that hold `Fact` records need
one canonical, Fable-clean projection between the two without coupling either kernel to the other's dependency graph.

**(1) A second package in this repository, leaving `Fuaran.Facts` Core-only.** `src/Fuaran.Facts.Trust` ships
`Fuaran.Facts.Trust` (`net10.0` assembly plus `fable/` sources, packed and published alongside `Fuaran.Facts` at the
repository's single `<Version>`), depending on `FSharp.Core`, `Fuaran.Facts`, and `Fuaran.Trust` (`0.2.0`, over the
same `Fuaran.Core` `0.48.0` floor). `Fuaran.Facts` itself gains no dependency on `Fuaran.Trust`, `Fuaran.Policy`,
`Fuaran.AI`, or `Fuaran.Core.Wire`.

**(2) Exact derivation, supersession, and lineage-honesty projection (`FactInput` and `FactTrust`).**

- **Classification (`FactTrust.ofDisclosure`, `toDisclosure`, `evaluateDirect`):** total isomorphism between
  `Fuaran.Facts.Disclosure` (`Surfaceable`, `Internal`, `Restricted policyRef`) and `Fuaran.Trust.TrustClassification`.
- **Declassifier operation and version (`FactTrust.operationOf`, `toNode`):** `MethodRef.Computed(operationId, version, _)`
  maps to `Operation = Some(operationId, Some version)` (or `Some(operationId, None)` when `version` is empty), so
  version-narrowed `DeclassificationRoutine` rules clear taint solely at named versions; `HumanAsserted` and `Imported`
  map to `None` and can never act as declassifiers even if their principal or certificate identifier collides with a
  routine identifier.
- **Supersession non-conduit invariant:** `Fact.Supersedes` records within-lineage replacement, never derivation.
  Neither `FactTrust.toNode` nor `FactTrust.buildGraph` ever places `Supersedes` into `TrustNode.UpstreamIds`, while
  any downstream fact whose `Evidence.InputHashes` cites a superseded fact's `Series` address continues to inherit that
  producer's taint.
- **`FactInput` computed lineage vs `SeriesAddress` inferred lineage:** `FactInput` (`fact:<factId>` entries in
  `Evidence.InputHashes`) names upstream facts explicitly and raises no `TrustFinding.LineageInferred` finding.
  Non-`FactInput` entries in `Evidence.InputHashes` resolve across `Map<string, Fact>` to every fact whose
  `FactValue.Series(address, _)` matches `address.Text` (`ContentAddress` or `HostKey`), and any walked node without a
  `computedLineage` override that carries non-`FactInput` evidence entries (whether resolved to a `Series` producer or
  orphan) is reported in `TrustFinding.LineageInferred`.
- **Value-blind `DisclosedItem` projection (`FactTrust.discloseFact`, `toDisclosedFact`, `toDisclosedFactWith`):**
  Fact-free `Fuaran.Trust` models disclosed structured records as `DisclosedItem`. `FactTrust.toDisclosedFact` stamps
  `Kind = "fact"`, `ItemId = fact.FactId`, `Scope = scope.Value`, and `Citations = [ CitationRef.Fact fact.FactId ]`,
  rendering `Summary` via `FactRendering.renderFor` solely when `Verdict = DisclosureVerdict.Disclosable` and
  suppressing `Summary` to `""` whenever denied so withheld magnitudes never enter `DisclosedItem` even prior to
  `ModelInput.tryAddItem`.

*Alternatives.* (a) Reference `Fuaran.Facts` from `Fuaran.Trust`: inverts the dependency direction between the
foundation trust kernel and the data layer. (b) Add `Fuaran.Trust` directly to `Fuaran.Facts`: widens the Fact wire
reference package's dependency floor and blurs D8's boundary between wire data and governance evaluation. (c) Delegate
`Findings` unadjusted to raw `TrustTaint.analyze`: `TrustNode` carries a single `UpstreamIds` list, so unadjusted graph
analysis would misreport explicit `FactInput` derivations as `LineageInferred` and omit orphan non-`FactInput`
derivations that matched no stored `Series` producer.

## D22 — 0.6.0: `MetricDefinition` carries how a metric aggregates over time (`TemporalRollUp`), and `Definition.sumsOverTime` answers solely from it (Phase 63, 2026-12-19)

The Fact wire specification version 1, revision 1.6 (Phase 62, `DECISIONS.md` D7 in `Fuaran-Fact-Specification`) adds
optional omitted-when-undeclared tail member 14, `temporalRollUp` (`{"kind":"additive"}` | `{"kind":"nonAdditive"}`), to
`metricDefinition` (`FACT_WIRE.md` §3.1 rule 5, §7.1, §8) so a metric states how its values over finer periods relate to
a coarser period independently of subject `rollUp` (member 12). Before this phase, `MetricDefinition.RollUp` (`Additive
of tolerance | NonAdditive`, speaking solely about a parent subject versus its children over the same period) was the
only aggregation statement on `MetricDefinition`, leaving a host that derives a coarser period from finer periods nothing
else to consult and risking summing a stock metric (such as inventory level or headcount) over time. **Premises checked
at take:** `Types.fs` held `RollUp` (L171–176) and `MetricDefinition.RollUp: RollUp option` (L220) with no temporal
field (held); the complete set of `RollUp` readers and `MetricDefinition` builders in the repository was `Types.fs`,
`Definitions.fs` (`Definition.checkMetric` L161–164), `FactWire.fs` (`readMetricDefinition` L740–767 and
`metricDefinitionTree` L1002–1006, moved from the shard's pre-Phase-60/71/93 line estimates), `Tests.fs` (`revenue`
L456–473), and `FactTrustTests.fs` (`revenueMetric` L610–627, added by Phase 90) (sharpened); the specification clone at
`56fd1bd` holds revision 1.6 with 217 vectors and 23 relations (held and sharpened); and `v0.5.0` was already tagged at
`3da3e57` for D20's Core `0.48.0` raise before Phase 90 (`555e6f7`, D21) landed, so this breaking record-field addition
advances `<Version>` to `0.6.0` (`STABILITY.md` marks `0.5.0` released and opens the `0.6.0` draft slot carrying D21 and
D22) (sharpened).

**(1) `[<RequireQualifiedAccess>] type TemporalRollUp` and `MetricDefinition.TemporalRollUp: TemporalRollUp option`
(`Types.fs`).** `TemporalRollUp` has two cases matching revision 1.6's tagged vocabulary — `TemporalRollUp.Additive` (no
tolerance parameter, as §7.1 defines no parent-vs-children reconciliation tolerance over time) and
`TemporalRollUp.NonAdditive` — and `MetricDefinition` gains `TemporalRollUp: TemporalRollUp option` immediately after
`Context` (matching §7.1 member 14's position, ahead of off-wire `RecomputePolicy`), with `None` meaning undeclared.
Marking `TemporalRollUp` `[<RequireQualifiedAccess>]` keeps `RollUp`'s unqualified `Additive` and `NonAdditive` union
cases unshadowed in `namespace Fuaran.Facts` and makes the axis (`RollUp` across subjects versus `TemporalRollUp` over
time) explicit at every call site. Adding a field to `MetricDefinition` is breaking at compile time (`FS0764` on full
record literals), advancing `<Version>` from tagged `0.5.0` to `0.6.0`.

**(2) Omitted-when-undeclared wire encoding and canonical ordering (`FactWire.fs`).** `metricDefinitionTree` emits
`"temporalRollUp", JObject [ "kind", JString ... ]` after `"context"` when `d.TemporalRollUp` is `Some ...`, and omits
the member completely when `None` (never emitting `null`), so every pre-1.6 `metricDefinition`, `metricRegistry`, and
`renderedValue` encodes and digests (`FactWire.metricDigest`, `FactWire.definitionDigest`) byte for byte identically,
while declared `TemporalRollUp` enters the canonical bytes and moves the definition digest (§7.5). On read,
`membersWithOptional` extends `members` with omitted-when-undeclared tail members (`["temporalRollUp"]`), verifying
declaration order across all present declared members independently of unknown extension members (§3.1 rules 3 and 5,
§3.2) without counting `temporalRollUp` in `UnknownMembers`. `readMetricDefinition` inspects
`tryMember m "temporalRollUp"`: absence yields `None`; `JNull`, a non-object, or an object without a string `kind`
refuses with `RefusalClass.ShapeInvalid`; an unrecognised `kind` refuses with `RefusalClass.KindUnknown`; and
`temporalRollUp` appearing before `context` (with or without unknown extension members) refuses with
`RefusalClass.NotCanonical`. `RefusalClass` stays closed at 22 codes.

**(3) One predicate: `Definition.sumsOverTime : MetricDefinition -> bool` (`Definitions.fs`).** Answers `true` solely
when `d.TemporalRollUp` is `Some TemporalRollUp.Additive`, and `false` for both `Some TemporalRollUp.NonAdditive` and
`None` (exhaustively matched without a wildcard arm under `FS0025`). `d.RollUp` is never consulted: an undeclared metric
is not leave to sum over time, and all nine combinations of `RollUp` and `TemporalRollUp` pass `Definition.checkMetric`
and certify across all 217 corpus vectors and 23 relations on .NET 10 and Fable / Node.

*Alternatives.* (a) Fall back to `d.RollUp` when `d.TemporalRollUp` is `None`: violates `FACT_WIRE.md` §7.1 ("Undeclared
is not leave to sum... MUST NOT consult `rollUp` to answer whether a metric sums over time") and silently sums any stock
metric whose author declared subject `RollUp = Some(Additive ...)` without yet declaring `TemporalRollUp`. (b) Leave
`TemporalRollUp` unqualified in `namespace Fuaran.Facts`: shadows `RollUp.NonAdditive` whenever `open Fuaran.Facts` is in
scope and blurs the two axes at call sites. (c) Write `"temporalRollUp": null` when `None`: violates §3.1 rule 5 and §7.1
and changes the canonical bytes and `sha256:` definition digest of every existing metric definition and registry.

## D23 — 0.7.0: `Fuaran.Facts.Claims` implements the Revision 1.7 `EpistemicRung` 6-tuple `ClaimTree` and `claim-certificate-sha256-v1` verifier with Custard-extracted `ClaimSoundness.fst` parity and zero `Fuaran.MethodCards` dependency (Phase 116, 2026-12-19)

The Fact wire specification version 1, revision 1.7 (`Fuaran-Fact-Specification/DECISIONS.md` D8, `FACT_WIRE.md` §12)
specifies the 5-rung `EpistemicRung` lattice (`"observation"` < `"comparison"` < `"association"` <
`"quasiExperimental"` < `"causal"`), the typed 6-tuple `ClaimTree` binding quantitative, comparative, aggregate and
composite statements to `(Subject, Metric, TemporalWindow, Unit, RollUpLaw, EpistemicRung)`, the closed 6-code
`ClaimRefusal` semantic verifier vocabulary (`E1`, `E2`, `E3`, `E6`, `E7`, `epistemicOverclaim`), and the
content-addressed `ClaimCertificate` (`claim-certificate-sha256-v1`). **Premises checked at take:** `v0.6.0` is already
tagged and published on `nuget.org` carrying `Fuaran.Facts` and `Fuaran.Facts.Trust` over `Fuaran.Core` `0.48.0` and
`Fuaran.Trust` `0.2.0`, so adding `Fuaran.Facts.Claims` cuts `<Version>0.7.0</Version>`; `Fuaran-Method-Cards` already
depends on `Fuaran.Facts`, so `Fuaran.Facts.Claims` takes zero `Fuaran.MethodCards` dependency to preserve a strictly
acyclic repository DAG; and `Fuaran.Facts.Claims.fsproj` uses forward-slash `PackagePath` entries (`/` and `fable/`) for
Linux `.nupkg` extraction parity (`fcbfa8f`).

**(1) Acyclic third package `Fuaran.Facts.Claims` (`src/Fuaran.Facts.Claims/`), leaving `Fuaran.Facts` and
`Fuaran.Facts.Trust` unchanged.** `Fuaran.Facts.Claims` ships `lib/net10.0` and `fable/` sources over `Fuaran.Facts`,
`Fuaran.Core.Text`, `Fuaran.Core.Unit`, `Fuaran.Core.Wire` (`0.48.0`), and `Fuaran.Trust` (`0.2.0`). `Fuaran.Facts`'s closed
`FactDocument` (10 kinds) and `RefusalClass` (22 codes) remain untouched: `ClaimWire` defines `ClaimDocument`
(`ClaimTreeDocument`, `ClaimCertificateDocument`) and `ClaimWireError` (`Wire of Refusal | Claim of
ClaimVerificationError`), reading losslessly via `Fuaran.Core.JDoc.read (JsonLimits.depthOnly 64)` and enforcing
`FACT_WIRE.md` §3.1 canonical UTF-8 and member-order rules. `ClaimCertificate.toDisclosedItem` projects verified
certificates onto `Fuaran.Trust.DisclosedItem` with every cited `ClaimSource.FactId` carried as `CitationRef.Fact` and
withheld summaries suppressed to `""`.

**(2) Exact-rational `ClaimVerifier` and `claim-certificate-sha256-v1` framing (`ClaimVerifier.fs`, `ClaimWire.fs`).**
`ClaimVerifier.verify` converts `DecimalText` quantities and `Fuaran.Core.Unit.conversionFactor` ratios into reduced
arbitrary-precision rationals (`bigint` numerator and positive `bigint` denominator) so `.NET 10` and Fable/JavaScript
agree without IEEE-754 rounding. In deterministic §12.4 stage order, it refuses entity/metric/period swaps and uncited
sources (`E1`), partial-window completeness erasure and comparisons over `PartialWtd`/`PartialMtd`/`PartialQtd`/`PartialYtd`
without `ClaimQualifier.PartialWindow` (`E7`), `RollUp` upgrades and unweighted summation/averaging across `NonAdditive` or
undeclared metrics (`E6`), `Fuaran.Core.Unit` incompatibility, currency erasure, and relative `%` vs `percentagePoints` /
`basisPoints` magnitude mismatches (`E3`), accounting `(1,234)` parentheses sign inversions and chronological direction
reversals (`E2`), and causal or elevated verbs whose required rung exceeds $\min_i \text{effectiveSourceRung}_i$ with
unannotated `None` defaulting fail-safe to `EpistemicRung.Observation` (`EpistemicOverclaim`). `ClaimCertificate.computeId`
frames `["claim-certificate-sha256-v1"; canonicalClaimJson; canonicalSourcesJson; minSourceMethodRung; maxClaimRung]` under
§4.1's `<utf16-len>:<field>` rule and prefixes `"sha256:"`, domain-separated from `4:fact` and `13:modelled-fact`.

**(3) Mechanised F\* soundness proof and Custard differential oracle (`proofs/ClaimSoundness.fst`, `proofs.json`).**
`proofs/ClaimSoundness.fst` models the 5-rung epistemic lattice, 6-tuple bindings, and exact-rational verifier on Core's
pinned Custard proof kit (`proofs-kit-0.48.0.tar`), proving `unannotated_source_defaults_fail_safe`,
`epistemic_rung_total_order_laws`, `accepted_node_epistemic_monotonicity`, `causal_over_association_always_refused`,
`accepted_node_dimensional_homogeneity`, `accepted_node_chronological_and_sign_sound`, `accepted_node_rollup_admissibility`,
`accepted_node_completeness_qualifier_sound`, and `accepted_certificate_all_laws_sound` with zero `admit` and zero
`assume` under `--quake 3 --report_assumes error`. Extracted `proofs/oracle/ClaimSoundness.fs` runs in differential parity
(`Proofs.Oracle`) against `Fuaran.Facts.Claims` across all `wire-fixtures/claims/` certificate vectors, seeded generated
scenarios, and go-red rung-perturbation probes on both `.NET 10` and `Fable / Node`, while `Proofs.Ladder` holds
`proofs.json` to the repository tree.

*Alternatives.* (a) Reference `Fuaran.MethodCards` from `Fuaran.Facts.Claims`: creates a circular repository dependency
because `Fuaran-Method-Cards` already depends on `Fuaran.Facts`. (b) Widen `Fuaran.Facts.FactDocument` and `RefusalClass`
directly: breaks exhaustive matches in every existing `0.6.0` consumer of `Fuaran.Facts`. (c) Evaluate deltas in
floating-point: introduces cross-host rounding drift on `1/3` and basis-point conversions and breaks exact equivalence with
`ClaimSoundness.fst`.
