namespace Fuaran.Facts.Claims

open Fuaran.Facts

// Reached via a module abbreviation so compiling from source under Fable beside
// `Fuaran.Core.Column` never resolves `Fuaran.Core.Unit` to `FieldChange.Unit`.
module UnitAlgebra = Fuaran.Core.Unit

/// Exact arbitrary-precision rational arithmetic (`Num / Den`, `Den > 0`, reduced by `gcd`) so claim
/// verification is identical across `.NET 10` and Fable/JavaScript without floating-point rounding.
module internal ExactRat =

    type Rat = { Num: bigint; Den: bigint }

    let rec private gcd (a: bigint) (b: bigint) : bigint = if b = 0I then a else gcd b (a % b)

    let private pow10 (n: int) : bigint =
        let mutable r = 1I

        for _ in 1..n do
            r <- r * 10I

        r

    let make (num: bigint) (den: bigint) : Rat =
        let n, d = if den < 0I then -num, -den else num, den

        if n = 0I then
            { Num = 0I; Den = 1I }
        else
            let absN = if n < 0I then -n else n
            let g = gcd absN d
            { Num = n / g; Den = d / g }

    let zero: Rat = { Num = 0I; Den = 1I }
    let ofInt (n: int) : Rat = { Num = bigint n; Den = 1I }

    let ofDecimal (d: DecimalText) : Rat =
        let coeff, scale = DecimalText.coefficientAndScale d
        make coeff (pow10 scale)

    let ofRatio (r: Fuaran.Core.Ratio) : Rat = make r.Numerator r.Denominator

    let add (a: Rat) (b: Rat) : Rat =
        make (a.Num * b.Den + b.Num * a.Den) (a.Den * b.Den)

    let sub (a: Rat) (b: Rat) : Rat =
        make (a.Num * b.Den - b.Num * a.Den) (a.Den * b.Den)

    let mul (a: Rat) (b: Rat) : Rat = make (a.Num * b.Num) (a.Den * b.Den)

    let div (a: Rat) (b: Rat) : Rat = make (a.Num * b.Den) (a.Den * b.Num)

    let abs (a: Rat) : Rat = {
        Num = if a.Num < 0I then -a.Num else a.Num
        Den = a.Den
    }

    let sign (a: Rat) : int =
        if a.Num < 0I then -1
        elif a.Num > 0I then 1
        else 0

    let eq (a: Rat) (b: Rat) : bool = a.Num = b.Num && a.Den = b.Den

/// Deterministic semantic verifier for 6-tuple `ClaimTree` statements against `ClaimSource` facts
/// (FACT_WIRE.md §12.4). Evaluates `E1`, `E7`, `E6`, `E3` / `E2`, and `EpistemicOverclaim` in exact
/// specification order.
[<RequireQualifiedAccess>]
module ClaimVerifier =

    open ExactRat

    let private samePeriod (a: TemporalExtent) (b: TemporalExtent) : bool =
        a.From.Ticks = b.From.Ticks && a.To.Ticks = b.To.Ticks

    let private tryConversion (source: Fuaran.Core.UnitOfMeasure) (target: Fuaran.Core.UnitOfMeasure) : Rat option =
        match UnitAlgebra.conversionFactor source target with
        | Ok ratio -> Some(ofRatio ratio)
        | Error _ -> None

    let private renderedSignConsistent (renderedSign: RenderedSign) (stated: Rat) : bool =
        let s = sign stated

        match renderedSign with
        | RenderedSign.AccountingParens
        | RenderedSign.Minus -> s < 0
        | RenderedSign.ExplicitPlus -> s > 0
        | RenderedSign.Unsigned -> s >= 0

    let private checkSignAndMagnitude
        (at: string)
        (renderedSign: RenderedSign)
        (stated: Rat)
        (truth: Rat)
        : Result<unit, ClaimVerificationError> =
        if not (renderedSignConsistent renderedSign stated) then
            Error(
                ClaimVerificationError.make
                    ClaimRefusal.E2
                    at
                    (sprintf
                        "renderedSign '%s' contradicts numeric sign of stated figure"
                        (RenderedSign.toWire renderedSign))
            )
        else
            let stSign = sign stated
            let trSign = sign truth

            if (trSign < 0 && stSign >= 0) || (trSign > 0 && stSign <= 0) then
                Error(ClaimVerificationError.make ClaimRefusal.E2 at "stated sign inverts ground-truth sign")
            elif not (eq stated truth) then
                Error(
                    ClaimVerificationError.make
                        ClaimRefusal.E3
                        at
                        "stated magnitude differs from unit-converted ground-truth quantity"
                )
            else
                Ok()

    let private checkRollUpConsistency
        (at: string)
        (bindingLaw: ClaimRollUpLaw)
        (citedSources: ClaimSource list)
        : Result<unit, ClaimVerificationError> =
        let rec loop (xs: ClaimSource list) =
            match xs with
            | [] -> Ok()
            | s :: rest ->
                if
                    bindingLaw.AcrossSubjects = Some RollUpAxisLaw.Additive
                    && s.RollUpLaw.AcrossSubjects <> Some RollUpAxisLaw.Additive
                then
                    Error(
                        ClaimVerificationError.make
                            ClaimRefusal.E6
                            at
                            (sprintf
                                "binding claims additive subject roll-up over non-additive or undeclared source %s"
                                s.FactId)
                    )
                elif
                    bindingLaw.OverTime = Some RollUpAxisLaw.Additive
                    && s.RollUpLaw.OverTime <> Some RollUpAxisLaw.Additive
                then
                    Error(
                        ClaimVerificationError.make
                            ClaimRefusal.E6
                            at
                            (sprintf
                                "binding claims additive temporal roll-up over non-additive or undeclared source %s"
                                s.FactId)
                    )
                else
                    loop rest

        loop citedSources

    let private checkEpistemicMonotonicity
        (at: string)
        (allowRung: EpistemicRung -> EpistemicRung -> bool)
        (node: ClaimNode)
        (citedSources: ClaimSource list)
        : Result<EpistemicRung, ClaimVerificationError> =
        let reqRung = ClaimVerbClass.requiredRung node.VerbClass

        if not (allowRung reqRung node.Binding.EpistemicRung) then
            Error(
                ClaimVerificationError.make
                    ClaimRefusal.EpistemicOverclaim
                    at
                    (sprintf
                        "verbClass '%s' requires rung '%s', above declared '%s'"
                        (ClaimVerbClass.toWire node.VerbClass)
                        (EpistemicRung.toWire reqRung)
                        (EpistemicRung.toWire node.Binding.EpistemicRung))
            )
        else
            let minSrc =
                citedSources
                |> List.map (fun s -> EpistemicRung.ofOption s.SourceMethodRung)
                |> EpistemicRung.minOf

            let effClaim = EpistemicRung.join reqRung node.Binding.EpistemicRung

            if not (allowRung effClaim minSrc) then
                Error(
                    ClaimVerificationError.make
                        ClaimRefusal.EpistemicOverclaim
                        at
                        (sprintf
                            "claim rung '%s' exceeds min source method rung '%s'"
                            (EpistemicRung.toWire effClaim)
                            (EpistemicRung.toWire minSrc))
                )
            else
                Ok effClaim

    /// Internal parameterised verifier used by both production `verify` (`EpistemicRung.allows`) and
    /// negative perturbation tests proving the suite goes red when the rung ordering is weakened.
    let internal verifyWith
        (allowRung: EpistemicRung -> EpistemicRung -> bool)
        (claim: ClaimTree)
        (sources: ClaimSource list)
        : Result<EpistemicRung * EpistemicRung, ClaimVerificationError> =
        let byId = sources |> List.map (fun s -> s.FactId, s) |> Map.ofList
        let mutable citedIds = Set.empty<string>

        let resolveSource (at: string) (factId: string) : Result<ClaimSource, ClaimVerificationError> =
            match Map.tryFind factId byId with
            | None ->
                Error(
                    ClaimVerificationError.make ClaimRefusal.E1 at (sprintf "source fact '%s' is not in sources" factId)
                )
            | Some s ->
                citedIds <- Set.add factId citedIds
                Ok s

        let rec resolveAll
            (at: string)
            (idx: int)
            (ids: string list)
            : Result<ClaimSource list, ClaimVerificationError> =
            match ids with
            | [] -> Ok []
            | head :: tail ->
                match resolveSource (sprintf "%s[%d]" at idx) head with
                | Error e -> Error e
                | Ok s ->
                    match resolveAll at (idx + 1) tail with
                    | Error e -> Error e
                    | Ok rest -> Ok(s :: rest)

        let rec verifyNode
            (at: string)
            (node: ClaimNode)
            : Result<ClaimSource list * EpistemicRung, ClaimVerificationError> =
            let binding = node.Binding

            let initMax =
                EpistemicRung.join (ClaimVerbClass.requiredRung node.VerbClass) binding.EpistemicRung

            let formResult =
                match node.Form with
                | ClaimForm.Point(sourceFactId, statedValue, renderedSign) ->
                    match resolveSource (at + ".form.sourceFactId") sourceFactId with
                    | Error e -> Error e
                    | Ok src ->
                        if src.Subject <> binding.Subject then
                            Error(ClaimVerificationError.make ClaimRefusal.E1 at "subject does not match cited source")
                        elif src.Metric <> binding.Metric then
                            Error(ClaimVerificationError.make ClaimRefusal.E1 at "metric does not match cited source")
                        elif not (samePeriod src.TemporalWindow.Period binding.TemporalWindow.Period) then
                            Error(
                                ClaimVerificationError.make
                                    ClaimRefusal.E1
                                    at
                                    "temporalWindow.period does not match cited source"
                            )
                        elif src.TemporalWindow.Completeness <> binding.TemporalWindow.Completeness then
                            Error(
                                ClaimVerificationError.make
                                    ClaimRefusal.E7
                                    at
                                    "window completeness mismatches cited source"
                            )
                        else
                            match checkRollUpConsistency at binding.RollUpLaw [ src ] with
                            | Error e -> Error e
                            | Ok() ->
                                match tryConversion src.Unit binding.Unit with
                                | None ->
                                    Error(
                                        ClaimVerificationError.make
                                            ClaimRefusal.E3
                                            at
                                            "source unit is incompatible with claim unit"
                                    )
                                | Some conv ->
                                    let trueRat = mul (ofDecimal src.Value) conv
                                    let statedRat = ofDecimal statedValue

                                    checkSignAndMagnitude at renderedSign statedRat trueRat
                                    |> Result.map (fun () -> [ src ], initMax)

                | ClaimForm.Comparison(focalFactId,
                                       baselineFactId,
                                       baselineSubject,
                                       baselineWindow,
                                       comparisonScale,
                                       direction,
                                       statedDelta,
                                       renderedSign) ->
                    match resolveSource (at + ".form.focalFactId") focalFactId with
                    | Error e -> Error e
                    | Ok focal ->
                        match resolveSource (at + ".form.baselineFactId") baselineFactId with
                        | Error e -> Error e
                        | Ok baseSrc ->
                            let cited = [ focal; baseSrc ]

                            if
                                focal.Subject <> binding.Subject
                                || focal.Metric <> binding.Metric
                                || not (samePeriod focal.TemporalWindow.Period binding.TemporalWindow.Period)
                            then
                                Error(
                                    ClaimVerificationError.make
                                        ClaimRefusal.E1
                                        at
                                        "focal source does not match claim focal binding"
                                )
                            elif
                                baseSrc.Subject <> baselineSubject
                                || baseSrc.Metric <> binding.Metric
                                || not (samePeriod baseSrc.TemporalWindow.Period baselineWindow.Period)
                            then
                                Error(
                                    ClaimVerificationError.make
                                        ClaimRefusal.E1
                                        at
                                        "baseline source does not match claim baseline binding"
                                )
                            elif
                                focal.TemporalWindow.Completeness <> binding.TemporalWindow.Completeness
                                || baseSrc.TemporalWindow.Completeness <> baselineWindow.Completeness
                            then
                                Error(
                                    ClaimVerificationError.make
                                        ClaimRefusal.E7
                                        at
                                        "window completeness disagrees with cited focal or baseline source"
                                )
                            elif
                                (WindowCompleteness.isPartial binding.TemporalWindow.Completeness
                                 || WindowCompleteness.isPartial baselineWindow.Completeness)
                                && not (List.contains ClaimQualifier.PartialWindow node.Qualifiers)
                            then
                                Error(
                                    ClaimVerificationError.make
                                        ClaimRefusal.E7
                                        at
                                        "partial window comparison requires 'partialWindow' qualifier"
                                )
                            else
                                match checkRollUpConsistency at binding.RollUpLaw cited with
                                | Error e -> Error e
                                | Ok() ->
                                    if not (UnitAlgebra.compatible focal.Unit baseSrc.Unit) then
                                        Error(
                                            ClaimVerificationError.make
                                                ClaimRefusal.E3
                                                at
                                                "focal unit and baseline unit are incompatible"
                                        )
                                    else
                                        let focalRat = ofDecimal focal.Value
                                        let baseRat = ofDecimal baseSrc.Value

                                        let deltaResult =
                                            match comparisonScale with
                                            | ComparisonScale.AbsoluteDifference ->
                                                if
                                                    UnitAlgebra.render focal.Unit = "%"
                                                    || UnitAlgebra.render baseSrc.Unit = "%"
                                                then
                                                    Error(
                                                        ClaimVerificationError.make
                                                            ClaimRefusal.E3
                                                            at
                                                            "comparisons over '%' metrics must declare percentagePoints, basisPoints, or relativePercent"
                                                    )
                                                else
                                                    match
                                                        tryConversion focal.Unit binding.Unit,
                                                        tryConversion baseSrc.Unit binding.Unit
                                                    with
                                                    | Some fConv, Some bConv ->
                                                        Ok(sub (mul focalRat fConv) (mul baseRat bConv))
                                                    | _ ->
                                                        Error(
                                                            ClaimVerificationError.make
                                                                ClaimRefusal.E3
                                                                at
                                                                "claim unit is incompatible with source unit"
                                                        )
                                            | ComparisonScale.RelativePercent ->
                                                if UnitAlgebra.render binding.Unit <> "%" then
                                                    Error(
                                                        ClaimVerificationError.make
                                                            ClaimRefusal.E3
                                                            at
                                                            "relativePercent requires binding.unit '%'"
                                                    )
                                                else
                                                    match tryConversion baseSrc.Unit focal.Unit with
                                                    | None ->
                                                        Error(
                                                            ClaimVerificationError.make
                                                                ClaimRefusal.E3
                                                                at
                                                                "incompatible units"
                                                        )
                                                    | Some bToFocal ->
                                                        let bInFocal = mul baseRat bToFocal

                                                        if sign bInFocal = 0 then
                                                            Error(
                                                                ClaimVerificationError.make
                                                                    ClaimRefusal.E3
                                                                    at
                                                                    "relativePercent over a zero baseline is undefined"
                                                            )
                                                        else
                                                            Ok(
                                                                div
                                                                    (mul (sub focalRat bInFocal) (ofInt 100))
                                                                    (abs bInFocal)
                                                            )
                                            | ComparisonScale.PercentagePoints
                                            | ComparisonScale.BasisPoints ->
                                                match
                                                    tryConversion focal.Unit UnitAlgebra.dimensionless,
                                                    tryConversion baseSrc.Unit UnitAlgebra.dimensionless,
                                                    tryConversion binding.Unit UnitAlgebra.dimensionless
                                                with
                                                | Some fToOne, Some bToOne, Some _ ->
                                                    let diffOne = sub (mul focalRat fToOne) (mul baseRat bToOne)

                                                    let mult =
                                                        match comparisonScale with
                                                        | ComparisonScale.PercentagePoints -> ofInt 100
                                                        | _ -> ofInt 10000

                                                    Ok(mul diffOne mult)
                                                | _ ->
                                                    Error(
                                                        ClaimVerificationError.make
                                                            ClaimRefusal.E3
                                                            at
                                                            "percentagePoints and basisPoints require dimensionless ratio/percent units"
                                                    )

                                        match deltaResult with
                                        | Error e -> Error e
                                        | Ok trueDelta ->
                                            let chronoOrdered =
                                                (baselineWindow.Period.From.Ticks < binding.TemporalWindow.Period.From.Ticks)
                                                && (baselineWindow.Period.To.Ticks
                                                    <= binding.TemporalWindow.Period.To.Ticks)

                                            let chronoInvalid =
                                                baselineSubject = binding.Subject
                                                && not (samePeriod baselineWindow.Period binding.TemporalWindow.Period)
                                                && not chronoOrdered

                                            if chronoInvalid then
                                                Error(
                                                    ClaimVerificationError.make
                                                        ClaimRefusal.E2
                                                        at
                                                        "chronological direction reversal — focal period does not follow baseline period"
                                                )
                                            else
                                                let statedRat = ofDecimal statedDelta

                                                if not (renderedSignConsistent renderedSign statedRat) then
                                                    Error(
                                                        ClaimVerificationError.make
                                                            ClaimRefusal.E2
                                                            at
                                                            "renderedSign contradicts numeric sign of statedDelta"
                                                    )
                                                else
                                                    let trSign = sign trueDelta
                                                    let stSign = sign statedRat

                                                    let dirMismatch =
                                                        (trSign > 0
                                                         && (direction <> ComparisonDirection.Increase || stSign <= 0))
                                                        || (trSign < 0
                                                            && (direction <> ComparisonDirection.Decrease || stSign >= 0))
                                                        || (trSign = 0
                                                            && (direction <> ComparisonDirection.Unchanged
                                                                || stSign <> 0))

                                                    if dirMismatch then
                                                        Error(
                                                            ClaimVerificationError.make
                                                                ClaimRefusal.E2
                                                                at
                                                                "direction or statedDelta sign disagrees with focal - baseline"
                                                        )
                                                    elif not (eq statedRat trueDelta) then
                                                        Error(
                                                            ClaimVerificationError.make
                                                                ClaimRefusal.E3
                                                                at
                                                                "statedDelta differs in magnitude from unit-converted delta"
                                                        )
                                                    else
                                                        Ok(cited, initMax)

                | ClaimForm.Aggregation(axis, operator, operandFactIds, weights, statedValue, renderedSign) ->
                    match resolveAll (at + ".form.operandFactIds") 0 operandFactIds with
                    | Error e -> Error e
                    | Ok operands ->
                        let e1Fault =
                            operands
                            |> List.tryPick (fun op ->
                                if op.Metric <> binding.Metric then
                                    Some "operand metric mismatches binding metric"
                                else
                                    match axis with
                                    | AggregationAxis.AcrossSubjects ->
                                        if not (samePeriod op.TemporalWindow.Period binding.TemporalWindow.Period) then
                                            Some "operand period mismatches acrossSubjects binding period"
                                        else
                                            None
                                    | AggregationAxis.OverTime ->
                                        if op.Subject <> binding.Subject then
                                            Some "operand subject mismatches overTime binding subject"
                                        elif
                                            (op.TemporalWindow.Period.From.Ticks < binding.TemporalWindow.Period.From.Ticks)
                                            || (op.TemporalWindow.Period.To.Ticks > binding.TemporalWindow.Period.To.Ticks)
                                        then
                                            Some "operand period lies outside overTime binding period"
                                        else
                                            None)

                        match e1Fault with
                        | Some msg -> Error(ClaimVerificationError.make ClaimRefusal.E1 at msg)
                        | None ->
                            let e7Fault =
                                operands
                                |> List.tryPick (fun op ->
                                    if
                                        axis = AggregationAxis.AcrossSubjects
                                        && op.TemporalWindow.Completeness <> binding.TemporalWindow.Completeness
                                    then
                                        Some "operand completeness mismatches acrossSubjects binding completeness"
                                    elif
                                        WindowCompleteness.isPartial op.TemporalWindow.Completeness
                                        && not (WindowCompleteness.isPartial binding.TemporalWindow.Completeness)
                                    then
                                        Some "partial operand cannot roll up into a 'complete' window"
                                    else
                                        None)

                            match e7Fault with
                            | Some msg -> Error(ClaimVerificationError.make ClaimRefusal.E7 at msg)
                            | None ->
                                match checkRollUpConsistency at binding.RollUpLaw operands with
                                | Error e -> Error e
                                | Ok() ->
                                    let axisLaw =
                                        match axis with
                                        | AggregationAxis.AcrossSubjects -> binding.RollUpLaw.AcrossSubjects
                                        | AggregationAxis.OverTime -> binding.RollUpLaw.OverTime

                                    let allSourcesAdditive =
                                        operands
                                        |> List.forall (fun op ->
                                            let srcAxis =
                                                match axis with
                                                | AggregationAxis.AcrossSubjects -> op.RollUpLaw.AcrossSubjects
                                                | AggregationAxis.OverTime -> op.RollUpLaw.OverTime

                                            srcAxis = Some RollUpAxisLaw.Additive)

                                    let unweightedInadmissible =
                                        (operator = AggregationOperator.UnweightedSum
                                         || operator = AggregationOperator.UnweightedMean)
                                        && (axisLaw <> Some RollUpAxisLaw.Additive || not allSourcesAdditive)

                                    if unweightedInadmissible then
                                        Error(
                                            ClaimVerificationError.make
                                                ClaimRefusal.E6
                                                at
                                                "unweighted sum or mean is inadmissible across non-additive or undeclared roll-up"
                                        )
                                    else
                                        let rec convertAll
                                            (ops: ClaimSource list)
                                            : Result<Rat list, ClaimVerificationError> =
                                            match ops with
                                            | [] -> Ok []
                                            | op :: rest ->
                                                match tryConversion op.Unit binding.Unit with
                                                | None ->
                                                    Error(
                                                        ClaimVerificationError.make
                                                            ClaimRefusal.E3
                                                            at
                                                            "operand unit is incompatible with binding unit"
                                                    )
                                                | Some conv ->
                                                    convertAll rest
                                                    |> Result.map (fun tail -> mul (ofDecimal op.Value) conv :: tail)

                                        match convertAll operands with
                                        | Error e -> Error e
                                        | Ok converted ->
                                            let trueValResult =
                                                match operator, weights with
                                                | AggregationOperator.UnweightedSum, _ ->
                                                    Ok(List.fold add zero converted)
                                                | AggregationOperator.UnweightedMean, _ ->
                                                    Ok(div (List.fold add zero converted) (ofInt converted.Length))
                                                | AggregationOperator.DenominatorWeighted, Some ws when
                                                    ws.Length = converted.Length
                                                    ->
                                                    let wRats = ws |> List.map ofDecimal

                                                    let numSum = List.map2 mul wRats converted |> List.fold add zero

                                                    let denSum = List.fold add zero wRats
                                                    Ok(div numSum denSum)
                                                | _ ->
                                                    Error(
                                                        ClaimVerificationError.make
                                                            ClaimRefusal.E3
                                                            at
                                                            "denominatorWeighted requires matching positive weights"
                                                    )

                                            match trueValResult with
                                            | Error e -> Error e
                                            | Ok trueVal ->
                                                let statedRat = ofDecimal statedValue

                                                checkSignAndMagnitude at renderedSign statedRat trueVal
                                                |> Result.map (fun () -> operands, initMax)

                | ClaimForm.Composite children ->
                    let rec checkChildren
                        (idx: int)
                        (cs: ClaimNode list)
                        (accCited: ClaimSource list)
                        (accMax: EpistemicRung)
                        : Result<ClaimSource list * EpistemicRung, ClaimVerificationError> =
                        match cs with
                        | [] -> Ok(List.rev accCited, accMax)
                        | child :: tail ->
                            match verifyNode (sprintf "%s.form.children[%d]" at idx) child with
                            | Error e -> Error e
                            | Ok(childCited, childMax) ->
                                checkChildren
                                    (idx + 1)
                                    tail
                                    (List.rev childCited @ accCited)
                                    (EpistemicRung.join accMax childMax)

                    match checkChildren 0 children [] initMax with
                    | Error e -> Error e
                    | Ok(allCited, subMax) ->
                        let erasedPartial =
                            children
                            |> List.exists (fun c ->
                                samePeriod c.Binding.TemporalWindow.Period binding.TemporalWindow.Period
                                && WindowCompleteness.isPartial c.Binding.TemporalWindow.Completeness
                                && not (WindowCompleteness.isPartial binding.TemporalWindow.Completeness))

                        if erasedPartial then
                            Error(
                                ClaimVerificationError.make
                                    ClaimRefusal.E7
                                    at
                                    "composite binding erases child partial window completeness"
                            )
                        else
                            checkRollUpConsistency at binding.RollUpLaw allCited
                            |> Result.map (fun () -> allCited, subMax)

            match formResult with
            | Error e -> Error e
            | Ok(citedSources, subMax) ->
                checkEpistemicMonotonicity at allowRung node citedSources
                |> Result.map (fun effClaim -> citedSources, EpistemicRung.join subMax effClaim)

        match verifyNode "$.claim.root" claim.Root with
        | Error e -> Error e
        | Ok(_, maxClaimRung) ->
            match sources |> List.tryFind (fun s -> not (Set.contains s.FactId citedIds)) with
            | Some uncited ->
                Error(
                    ClaimVerificationError.make
                        ClaimRefusal.E1
                        "$.sources"
                        (sprintf "source '%s' is not cited by claim '%s'" uncited.FactId claim.ClaimId)
                )
            | None ->
                let minSourceMethodRung =
                    sources
                    |> List.map (fun s -> EpistemicRung.ofOption s.SourceMethodRung)
                    |> EpistemicRung.minOf

                Ok(minSourceMethodRung, maxClaimRung)

    /// Verifies `claim` against `sources`, returning `(minSourceMethodRung, maxClaimRung)` when sound or
    /// the deterministic `ClaimVerificationError` (`E1`, `E2`, `E3`, `E6`, `E7`, `EpistemicOverclaim`).
    let verify
        (claim: ClaimTree)
        (sources: ClaimSource list)
        : Result<EpistemicRung * EpistemicRung, ClaimVerificationError> =
        verifyWith EpistemicRung.allows claim sources
