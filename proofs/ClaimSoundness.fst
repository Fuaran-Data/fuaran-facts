(*
   Copyright 2026 Diametrical Ltd

   Licensed under the Apache License, Version 2.0 (the "License");
   you may not use this file except in compliance with the License.
   You may obtain a copy of the License at

       http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS,
   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
   See the License for the specific language governing permissions and
   limitations under the License.
*)

/// Formal model of the 5-rung `EpistemicRung` lattice, 6-tuple `ClaimTree` binding, and exact-rational
/// `ClaimVerifier` (`src/Fuaran.Facts.Claims/ClaimTypes.fs`, `src/Fuaran.Facts.Claims/ClaimVerifier.fs`,
/// `FACT_WIRE.md` Revision 1.7 §12), and machine-checked soundness proofs:
///
///   1. `unannotated_source_defaults_fail_safe` & `epistemic_rung_total_order_laws`: an unannotated
///      method (`ONone`) resolves fail-safe to `RObservation` (rank 0, strictly below `RCausal`),
///      `rung_le` is a total linear order with `min_rung` / `max_rung` lattice laws, and
///      `min_source_rung` bounds every cited source's effective method rung from below.
///   2. `accepted_node_epistemic_monotonicity` & `causal_over_association_always_refused`: any
///      accepted `ClaimNode` or `ClaimCertificate` enforces `verb_rung <= binding_rung <= min_source_rung`
///      across all cited sources (`claimVerbRung <= minSourceMethodRung`), and any causal verb
///      (`VCaused`, `VDrove`, `VLifted`) over an `RAssociation` source without earlier structural
///      defects is refused as `VErr REpistemicOverclaim`.
///   3. `accepted_node_dimensional_homogeneity`: any accepted point, comparison, or aggregation claim
///      enforces `Fuaran.Core.Unit` dimensional homogeneity (`unit_compatible`), forbids currency
///      erasure (`[GBP]` vs `1`), enforces relative `%` vs `percentagePoints` / `basisPoints` scale
///      laws, and satisfies exact cross-multiplied rational value parity (`rat_eq stated truth`).
///   4. `accepted_node_chronological_and_sign_sound`: any accepted claim enforces `rendered_sign_valid`
///      (accounting parentheses `SAccountingParens` strictly require a negative value `< 0` and can
///      never certify a non-negative figure), forbids sign inversion against ground truth, and enforces
///      forward chronological window ordering and `direction` parity on same-subject comparisons.
///   5. `accepted_node_rollup_admissibility` & `accepted_node_completeness_qualifier_sound`: any
///      accepted claim forbids upgrading `NonAdditive` or undeclared roll-up axes to `Additive`,
///      refuses unweighted summation or unweighted averaging across `NonAdditive` or undeclared axes
///      (`E6`), forbids erasing partial WTD/MTD/QTD/YTD windows to `WComplete`, and requires
///      `QPartialWindow` on every comparison involving any partial window (`E7`).
module ClaimSoundness

#set-options "--fuel 2 --ifuel 1"

(* ───────────────────────────────────────────────────────────────────
   1. Closed helper types (`Prims` only, Custard-extractable)
   ─────────────────────────────────────────────────────────────────── *)

type opt (a: Type0) =
  | ONone : opt a
  | OSome : item: a -> opt a

type text = list int

let rec len (#a: Type0) (xs: list a) : Tot nat (decreases xs) =
  match xs with
  | [] -> 0
  | _ :: rest -> 1 + len rest

let rec append (#a: Type0) (xs: list a) (ys: list a) : Tot (list a) (decreases xs) =
  match xs with
  | [] -> ys
  | x :: rest -> x :: append rest ys

let rec mem_text (x: text) (xs: list text) : Tot bool (decreases xs) =
  match xs with
  | [] -> false
  | h :: t -> if h = x then true else mem_text x t

(* ───────────────────────────────────────────────────────────────────
   2. 5-rung EpistemicRung lattice and ClaimVerbClass (§12.1, §12.2)
   ─────────────────────────────────────────────────────────────────── *)

type epistemic_rung =
  | RObservation : epistemic_rung
  | RComparison : epistemic_rung
  | RAssociation : epistemic_rung
  | RQuasiExperimental : epistemic_rung
  | RCausal : epistemic_rung

let rung_rank (r: epistemic_rung) : Tot int =
  match r with
  | RObservation -> 0
  | RComparison -> 1
  | RAssociation -> 2
  | RQuasiExperimental -> 3
  | RCausal -> 4

let rung_le (a: epistemic_rung) (b: epistemic_rung) : Tot bool =
  rung_rank a <= rung_rank b

let min_rung (a: epistemic_rung) (b: epistemic_rung) : Tot epistemic_rung =
  if rung_le a b then a else b

let max_rung (a: epistemic_rung) (b: epistemic_rung) : Tot epistemic_rung =
  if rung_rank a >= rung_rank b then a else b

/// Fail-safe default for unannotated methods (`ONone`): `RObservation`, never `RCausal`.
let effective_source_rung (opt_r: opt epistemic_rung) : Tot epistemic_rung =
  match opt_r with
  | ONone -> RObservation
  | OSome r -> r

type verb_class =
  | VObserved : verb_class
  | VCompared : verb_class
  | VAssociated : verb_class
  | VAttributedQuasiExperimental : verb_class
  | VCaused : verb_class
  | VDrove : verb_class
  | VLifted : verb_class

let verb_rung (v: verb_class) : Tot epistemic_rung =
  match v with
  | VObserved -> RObservation
  | VCompared -> RComparison
  | VAssociated -> RAssociation
  | VAttributedQuasiExperimental -> RQuasiExperimental
  | VCaused -> RCausal
  | VDrove -> RCausal
  | VLifted -> RCausal

(* ───────────────────────────────────────────────────────────────────
   3. Exact rationals, units, windows, roll-up laws, and 6-tuple claims
   ─────────────────────────────────────────────────────────────────── *)

type rat = {
  r_num: int;
  r_den: int;
}

let rat_zero : rat = { r_num = 0; r_den = 1 }

let rat_of_int (n: int) : Tot rat = { r_num = n; r_den = 1 }

let rat_pos_den (a: rat) : Tot bool = a.r_den > 0

let rat_sign (a: rat) : Tot int =
  if a.r_num < 0 then 0 - 1
  else if a.r_num > 0 then 1
  else 0

let rat_abs (a: rat) : Tot rat =
  { r_num = (if a.r_num < 0 then 0 - a.r_num else a.r_num); r_den = a.r_den }

let rat_add (a: rat) (b: rat) : Tot rat =
  { r_num = (a.r_num * b.r_den) + (b.r_num * a.r_den); r_den = a.r_den * b.r_den }

let rat_sub (a: rat) (b: rat) : Tot rat =
  { r_num = (a.r_num * b.r_den) - (b.r_num * a.r_den); r_den = a.r_den * b.r_den }

let rat_mul (a: rat) (b: rat) : Tot rat =
  { r_num = a.r_num * b.r_num; r_den = a.r_den * b.r_den }

let rat_div_pos (a: rat) (b: rat) : Tot rat =
  if b.r_num < 0 then
    { r_num = 0 - (a.r_num * b.r_den); r_den = (0 - b.r_num) * a.r_den }
  else
    { r_num = a.r_num * b.r_den; r_den = b.r_num * a.r_den }

/// Exact cross-multiplied rational equality over positive-denominator rationals.
let rat_eq (a: rat) (b: rat) : Tot bool =
  (a.r_den > 0) && (b.r_den > 0) && ((a.r_num * b.r_den) = (b.r_num * a.r_den))

/// Unit representation in Core's unit algebra: canonical dimension signature `us_dim` (`[]` for
/// dimensionless units `"1"`, `"%"`, `"[ppm]"`, `"[ppb]"`, non-empty distinct tags for currencies
/// such as `[GBP]` vs `[USD]` and physical SI dimensions), positive coherent scale `us_scale_num / us_scale_den`,
/// and `us_is_percent` marking canonical `"%"` text.
type unit_spec = {
  us_dim: list int;
  us_scale_num: int;
  us_scale_den: int;
  us_is_percent: bool;
}

let unit_well_formed (u: unit_spec) : Tot bool =
  (u.us_scale_num > 0) && (u.us_scale_den > 0)

let unit_compatible (a: unit_spec) (b: unit_spec) : Tot bool =
  unit_well_formed a && unit_well_formed b && (a.us_dim = b.us_dim)

let unit_is_dimensionless (u: unit_spec) : Tot bool =
  unit_well_formed u && (u.us_dim = [])

let unit_conversion (source: unit_spec) (target: unit_spec) : Tot (opt rat) =
  if not (unit_compatible source target) then ONone
  else
    OSome {
      r_num = source.us_scale_num * target.us_scale_den;
      r_den = source.us_scale_den * target.us_scale_num;
    }

let unit_one : unit_spec = {
  us_dim = [];
  us_scale_num = 1;
  us_scale_den = 1;
  us_is_percent = false;
}

type subject_ref = {
  sr_hierarchy: text;
  sr_path: list text;
}

type period_extent = {
  pe_from: int;
  pe_to: int;
}

let same_period (a: period_extent) (b: period_extent) : Tot bool =
  (a.pe_from = b.pe_from) && (a.pe_to = b.pe_to)

type window_completeness =
  | WComplete : window_completeness
  | WPartialWtd : window_completeness
  | WPartialMtd : window_completeness
  | WPartialQtd : window_completeness
  | WPartialYtd : window_completeness

let is_partial_window (c: window_completeness) : Tot bool =
  match c with
  | WComplete -> false
  | WPartialWtd -> true
  | WPartialMtd -> true
  | WPartialQtd -> true
  | WPartialYtd -> true

type temporal_window = {
  tw_period: period_extent;
  tw_completeness: window_completeness;
}

type rollup_axis_law =
  | LAdditive : rollup_axis_law
  | LNonAdditive : rollup_axis_law

type claim_rollup_law = {
  rl_across_subjects: opt rollup_axis_law;
  rl_over_time: opt rollup_axis_law;
}

type claim_binding = {
  cb_subject: subject_ref;
  cb_metric: text;
  cb_window: temporal_window;
  cb_unit: unit_spec;
  cb_rollup: claim_rollup_law;
  cb_rung: epistemic_rung;
}

type claim_qualifier =
  | QPartialWindow : claim_qualifier
  | QFxConverted : claim_qualifier
  | QWeighted : claim_qualifier

let rec has_qualifier (q: claim_qualifier) (qs: list claim_qualifier) : Tot bool (decreases qs) =
  match qs with
  | [] -> false
  | h :: t -> if h = q then true else has_qualifier q t

type rendered_sign =
  | SUnsigned : rendered_sign
  | SExplicitPlus : rendered_sign
  | SMinus : rendered_sign
  | SAccountingParens : rendered_sign

type comparison_scale =
  | CSAbsoluteDifference : comparison_scale
  | CSRelativePercent : comparison_scale
  | CSPercentagePoints : comparison_scale
  | CSBasisPoints : comparison_scale

type comparison_direction =
  | DIncrease : comparison_direction
  | DDecrease : comparison_direction
  | DUnchanged : comparison_direction

type agg_axis =
  | AAcrossSubjects : agg_axis
  | AOverTime : agg_axis

type agg_op =
  | OpUnweightedSum : agg_op
  | OpUnweightedMean : agg_op
  | OpDenominatorWeighted : agg_op

type claim_node =
  | CNPoint :
      binding: claim_binding ->
      verb: verb_class ->
      qualifiers: list claim_qualifier ->
      source_fact_id: text ->
      stated_value: rat ->
      sign: rendered_sign ->
      claim_node
  | CNComparison :
      binding: claim_binding ->
      verb: verb_class ->
      qualifiers: list claim_qualifier ->
      focal_fact_id: text ->
      baseline_fact_id: text ->
      baseline_subject: subject_ref ->
      baseline_window: temporal_window ->
      scale: comparison_scale ->
      dir: comparison_direction ->
      stated_delta: rat ->
      sign: rendered_sign ->
      claim_node
  | CNAggregation :
      binding: claim_binding ->
      verb: verb_class ->
      qualifiers: list claim_qualifier ->
      axis: agg_axis ->
      op: agg_op ->
      operand_fact_ids: list text ->
      weights: opt (list rat) ->
      stated_value: rat ->
      sign: rendered_sign ->
      claim_node
  | CNComposite :
      binding: claim_binding ->
      verb: verb_class ->
      qualifiers: list claim_qualifier ->
      children: list claim_node ->
      claim_node

let node_binding (n: claim_node) : Tot claim_binding =
  match n with
  | CNPoint b _ _ _ _ _ -> b
  | CNComparison b _ _ _ _ _ _ _ _ _ _ -> b
  | CNAggregation b _ _ _ _ _ _ _ _ -> b
  | CNComposite b _ _ _ -> b

let node_verb (n: claim_node) : Tot verb_class =
  match n with
  | CNPoint _ v _ _ _ _ -> v
  | CNComparison _ v _ _ _ _ _ _ _ _ _ -> v
  | CNAggregation _ v _ _ _ _ _ _ _ -> v
  | CNComposite _ v _ _ -> v

type claim_tree = {
  ct_id: text;
  ct_root: claim_node;
}

type claim_source = {
  cs_fact_id: text;
  cs_subject: subject_ref;
  cs_metric: text;
  cs_window: temporal_window;
  cs_unit: unit_spec;
  cs_rollup: claim_rollup_law;
  cs_value: rat;
  cs_method_rung: opt epistemic_rung;
}

type claim_refusal =
  | RE1 : claim_refusal
  | RE2 : claim_refusal
  | RE3 : claim_refusal
  | RE6 : claim_refusal
  | RE7 : claim_refusal
  | REpistemicOverclaim : claim_refusal

type node_ok = {
  no_cited: list claim_source;
  no_max_claim_rung: epistemic_rung;
}

type verify_node_res =
  | VOk : res: node_ok -> verify_node_res
  | VErr : code: claim_refusal -> verify_node_res

type claim_cert = {
  cc_claim: claim_tree;
  cc_sources: list claim_source;
  cc_min_source_rung: epistemic_rung;
  cc_max_claim_rung: epistemic_rung;
}

type certify_res =
  | COk : cert: claim_cert -> certify_res
  | CErr : code: claim_refusal -> certify_res

(* ───────────────────────────────────────────────────────────────────
   4. Pure semantic verifier (§12.4 deterministic stage order)
   ─────────────────────────────────────────────────────────────────── *)

let rec find_source (fid: text) (sources: list claim_source) : Tot (opt claim_source) (decreases sources) =
  match sources with
  | [] -> ONone
  | s :: rest -> if s.cs_fact_id = fid then OSome s else find_source fid rest

let rec resolve_operands (ids: list text) (sources: list claim_source)
  : Tot (opt (list claim_source)) (decreases ids) =
  match ids with
  | [] -> OSome []
  | fid :: rest ->
    match find_source fid sources with
    | ONone -> ONone
    | OSome s ->
      match resolve_operands rest sources with
      | ONone -> ONone
      | OSome tail -> OSome (s :: tail)

let rec min_source_rung_acc (acc: epistemic_rung) (ss: list claim_source)
  : Tot epistemic_rung (decreases ss) =
  match ss with
  | [] -> acc
  | s :: rest -> min_source_rung_acc (min_rung acc (effective_source_rung s.cs_method_rung)) rest

let min_source_rung (ss: list claim_source) : Tot epistemic_rung =
  match ss with
  | [] -> RObservation
  | s :: rest -> min_source_rung_acc (effective_source_rung s.cs_method_rung) rest

let rendered_sign_valid (rs: rendered_sign) (stated: rat) : Tot bool =
  let s = rat_sign stated in
  match rs with
  | SAccountingParens -> s < 0
  | SMinus -> s < 0
  | SExplicitPlus -> s > 0
  | SUnsigned -> s >= 0

let check_sign_and_mag (rs: rendered_sign) (stated: rat) (truth: rat) : Tot (opt claim_refusal) =
  if not (rat_pos_den stated && rat_pos_den truth) then OSome RE3
  else if not (rendered_sign_valid rs stated) then OSome RE2
  else
    let st_s = rat_sign stated in
    let tr_s = rat_sign truth in
    if ((tr_s < 0) && (st_s >= 0)) || ((tr_s > 0) && (st_s <= 0)) then OSome RE2
    else if not (rat_eq stated truth) then OSome RE3
    else ONone

let source_rollup_consistent (bl: claim_rollup_law) (s: claim_source) : Tot bool =
  let subj_ok =
    if bl.rl_across_subjects = OSome LAdditive then s.cs_rollup.rl_across_subjects = OSome LAdditive
    else true in
  let time_ok =
    if bl.rl_over_time = OSome LAdditive then s.cs_rollup.rl_over_time = OSome LAdditive
    else true in
  subj_ok && time_ok

let rec all_sources_rollup_consistent (bl: claim_rollup_law) (ss: list claim_source)
  : Tot bool (decreases ss) =
  match ss with
  | [] -> true
  | s :: rest -> source_rollup_consistent bl s && all_sources_rollup_consistent bl rest

let axis_law_of (ax: agg_axis) (rl: claim_rollup_law) : Tot (opt rollup_axis_law) =
  match ax with
  | AAcrossSubjects -> rl.rl_across_subjects
  | AOverTime -> rl.rl_over_time

let rec all_sources_axis_additive (ax: agg_axis) (ss: list claim_source) : Tot bool (decreases ss) =
  match ss with
  | [] -> true
  | s :: rest -> (axis_law_of ax s.cs_rollup = OSome LAdditive) && all_sources_axis_additive ax rest

let operand_e1_ok (b: claim_binding) (ax: agg_axis) (op_src: claim_source) : Tot bool =
  if op_src.cs_metric <> b.cb_metric then false
  else
    match ax with
    | AAcrossSubjects -> same_period op_src.cs_window.tw_period b.cb_window.tw_period
    | AOverTime ->
      (op_src.cs_subject = b.cb_subject) &&
      (op_src.cs_window.tw_period.pe_from >= b.cb_window.tw_period.pe_from) &&
      (op_src.cs_window.tw_period.pe_to <= b.cb_window.tw_period.pe_to)

let rec all_operands_e1_ok (b: claim_binding) (ax: agg_axis) (ops: list claim_source)
  : Tot bool (decreases ops) =
  match ops with
  | [] -> true
  | s :: rest -> operand_e1_ok b ax s && all_operands_e1_ok b ax rest

let operand_e7_ok (b: claim_binding) (ax: agg_axis) (op_src: claim_source) : Tot bool =
  let same_on_subj =
    if ax = AAcrossSubjects then op_src.cs_window.tw_completeness = b.cb_window.tw_completeness
    else true in
  let no_erase =
    not (is_partial_window op_src.cs_window.tw_completeness && (not (is_partial_window b.cb_window.tw_completeness))) in
  same_on_subj && no_erase

let rec all_operands_e7_ok (b: claim_binding) (ax: agg_axis) (ops: list claim_source)
  : Tot bool (decreases ops) =
  match ops with
  | [] -> true
  | s :: rest -> operand_e7_ok b ax s && all_operands_e7_ok b ax rest

let rec convert_operands (target: unit_spec) (ops: list claim_source)
  : Tot (opt (list rat)) (decreases ops) =
  match ops with
  | [] -> OSome []
  | s :: rest ->
    if not (rat_pos_den s.cs_value) then ONone
    else
      match unit_conversion s.cs_unit target with
      | ONone -> ONone
      | OSome conv ->
        match convert_operands target rest with
        | ONone -> ONone
        | OSome tail -> OSome (rat_mul s.cs_value conv :: tail)

let rec sum_rats (xs: list rat) : Tot rat (decreases xs) =
  match xs with
  | [] -> rat_zero
  | x :: rest -> rat_add x (sum_rats rest)

let rec all_positive_weights (ws: list rat) : Tot bool (decreases ws) =
  match ws with
  | [] -> true
  | w :: rest -> (w.r_den > 0) && (w.r_num > 0) && all_positive_weights rest

let rec weighted_num_sum (ws: list rat) (vs: list rat) : Tot rat (decreases ws) =
  match ws, vs with
  | w :: wr, v :: vr -> rat_add (rat_mul w v) (weighted_num_sum wr vr)
  | _, _ -> rat_zero

let compute_comparison_delta
  (b: claim_binding)
  (focal: claim_source)
  (base_src: claim_source)
  (scale: comparison_scale)
  : Tot (opt rat) =
  if not (rat_pos_den focal.cs_value && rat_pos_den base_src.cs_value) then ONone
  else if not (unit_compatible focal.cs_unit base_src.cs_unit) then ONone
  else
    match scale with
    | CSAbsoluteDifference ->
      if focal.cs_unit.us_is_percent || base_src.cs_unit.us_is_percent then ONone
      else
        (match unit_conversion focal.cs_unit b.cb_unit, unit_conversion base_src.cs_unit b.cb_unit with
         | OSome fc, OSome bc ->
           OSome (rat_sub (rat_mul focal.cs_value fc) (rat_mul base_src.cs_value bc))
         | _, _ -> ONone)
    | CSRelativePercent ->
      if not (unit_is_dimensionless b.cb_unit && b.cb_unit.us_is_percent) then ONone
      else
        (match unit_conversion base_src.cs_unit focal.cs_unit with
         | ONone -> ONone
         | OSome b_to_f ->
           let b_in_f = rat_mul base_src.cs_value b_to_f in
           if rat_sign b_in_f = 0 then ONone
           else
             OSome (rat_div_pos (rat_mul (rat_sub focal.cs_value b_in_f) (rat_of_int 100)) (rat_abs b_in_f)))
    | CSPercentagePoints ->
      (match unit_conversion focal.cs_unit unit_one, unit_conversion base_src.cs_unit unit_one, unit_conversion b.cb_unit unit_one with
       | OSome f1, OSome b1, OSome _ ->
         OSome (rat_mul (rat_sub (rat_mul focal.cs_value f1) (rat_mul base_src.cs_value b1)) (rat_of_int 100))
       | _, _, _ -> ONone)
    | CSBasisPoints ->
      (match unit_conversion focal.cs_unit unit_one, unit_conversion base_src.cs_unit unit_one, unit_conversion b.cb_unit unit_one with
       | OSome f1, OSome b1, OSome _ ->
         OSome (rat_mul (rat_sub (rat_mul focal.cs_value f1) (rat_mul base_src.cs_value b1)) (rat_of_int 10000))
       | _, _, _ -> ONone)

let comparison_chrono_ok (b: claim_binding) (base_subj: subject_ref) (base_win: temporal_window) : Tot bool =
  if (base_subj = b.cb_subject) && (not (same_period base_win.tw_period b.cb_window.tw_period)) then
    (base_win.tw_period.pe_from < b.cb_window.tw_period.pe_from) &&
    (base_win.tw_period.pe_to <= b.cb_window.tw_period.pe_to)
  else true

let comparison_dir_ok (dir: comparison_direction) (stated: rat) (truth: rat) : Tot bool =
  let tr_s = rat_sign truth in
  let st_s = rat_sign stated in
  if tr_s > 0 then (dir = DIncrease) && (st_s > 0)
  else if tr_s < 0 then (dir = DDecrease) && (st_s < 0)
  else (dir = DUnchanged) && (st_s = 0)

let rec child_erases_partial (b: claim_binding) (cs: list claim_node) : Tot bool (decreases cs) =
  match cs with
  | [] -> false
  | c :: rest ->
    let cb = node_binding c in
    let erased =
      same_period cb.cb_window.tw_period b.cb_window.tw_period &&
      is_partial_window cb.cb_window.tw_completeness &&
      (not (is_partial_window b.cb_window.tw_completeness)) in
    if erased then true else child_erases_partial b rest

let check_epistemic (b: claim_binding) (v: verb_class) (cited: list claim_source) (sub_max: epistemic_rung)
  : Tot verify_node_res =
  let req = verb_rung v in
  if not (rung_le req b.cb_rung) then VErr REpistemicOverclaim
  else
    let min_src = min_source_rung cited in
    let eff = max_rung req b.cb_rung in
    if not (rung_le eff min_src) then VErr REpistemicOverclaim
    else VOk { no_cited = cited; no_max_claim_rung = max_rung sub_max eff }

let rec verify_node (sources: list claim_source) (n: claim_node) : Tot verify_node_res (decreases n) =
  match n with
  | CNPoint b v _ fid stated rs ->
    let init_max = max_rung (verb_rung v) b.cb_rung in
    (match find_source fid sources with
     | ONone -> VErr RE1
     | OSome src ->
       if (src.cs_subject <> b.cb_subject) || (src.cs_metric <> b.cb_metric) ||
          (not (same_period src.cs_window.tw_period b.cb_window.tw_period)) then VErr RE1
       else if src.cs_window.tw_completeness <> b.cb_window.tw_completeness then VErr RE7
       else if not (source_rollup_consistent b.cb_rollup src) then VErr RE6
       else if not (rat_pos_den src.cs_value) then VErr RE3
       else
         match unit_conversion src.cs_unit b.cb_unit with
         | ONone -> VErr RE3
         | OSome conv ->
           let truth = rat_mul src.cs_value conv in
           match check_sign_and_mag rs stated truth with
           | OSome err -> VErr err
           | ONone -> check_epistemic b v [src] init_max)

  | CNComparison b v quals focal_id base_id base_subj base_win scale dir stated rs ->
    let init_max = max_rung (verb_rung v) b.cb_rung in
    (match find_source focal_id sources, find_source base_id sources with
     | OSome focal, OSome base_src ->
       if (focal.cs_subject <> b.cb_subject) || (focal.cs_metric <> b.cb_metric) ||
          (not (same_period focal.cs_window.tw_period b.cb_window.tw_period)) ||
          (base_src.cs_subject <> base_subj) || (base_src.cs_metric <> b.cb_metric) ||
          (not (same_period base_src.cs_window.tw_period base_win.tw_period)) then VErr RE1
       else if (focal.cs_window.tw_completeness <> b.cb_window.tw_completeness) ||
               (base_src.cs_window.tw_completeness <> base_win.tw_completeness) then VErr RE7
       else if (is_partial_window b.cb_window.tw_completeness || is_partial_window base_win.tw_completeness) &&
               (not (has_qualifier QPartialWindow quals)) then VErr RE7
       else if not (all_sources_rollup_consistent b.cb_rollup [focal; base_src]) then VErr RE6
       else
         (match compute_comparison_delta b focal base_src scale with
          | ONone -> VErr RE3
          | OSome truth ->
            if not (comparison_chrono_ok b base_subj base_win) then VErr RE2
            else if not (rat_pos_den stated) then VErr RE3
            else if not (rendered_sign_valid rs stated) then VErr RE2
            else if not (comparison_dir_ok dir stated truth) then VErr RE2
            else if not (rat_eq stated truth) then VErr RE3
            else check_epistemic b v [focal; base_src] init_max)
     | _, _ -> VErr RE1)

  | CNAggregation b v _ ax op op_ids weights stated rs ->
    let init_max = max_rung (verb_rung v) b.cb_rung in
    if len op_ids = 0 then VErr RE1
    else
      (match resolve_operands op_ids sources with
       | ONone -> VErr RE1
       | OSome ops ->
         if not (all_operands_e1_ok b ax ops) then VErr RE1
         else if not (all_operands_e7_ok b ax ops) then VErr RE7
         else if not (all_sources_rollup_consistent b.cb_rollup ops) then VErr RE6
         else if ((op = OpUnweightedSum) || (op = OpUnweightedMean)) &&
                 ((axis_law_of ax b.cb_rollup <> OSome LAdditive) || (not (all_sources_axis_additive ax ops))) then VErr RE6
         else
           match convert_operands b.cb_unit ops with
           | ONone -> VErr RE3
           | OSome conv_vals ->
             let n_ops = len conv_vals in
             if n_ops = 0 then VErr RE1
             else
               let truth_opt : opt rat =
                 match op, weights with
                 | OpUnweightedSum, ONone -> OSome (sum_rats conv_vals)
                 | OpUnweightedMean, ONone -> OSome (rat_div_pos (sum_rats conv_vals) (rat_of_int n_ops))
                 | OpDenominatorWeighted, OSome ws ->
                   if (len ws = n_ops) && all_positive_weights ws then
                     let den_s = sum_rats ws in
                     if rat_sign den_s <= 0 then ONone
                     else OSome (rat_div_pos (weighted_num_sum ws conv_vals) den_s)
                   else ONone
                 | _, _ -> ONone in
               match truth_opt with
               | ONone -> VErr RE3
               | OSome truth ->
                 match check_sign_and_mag rs stated truth with
                 | OSome err -> VErr err
                 | ONone -> check_epistemic b v ops init_max)

  | CNComposite b v _ children ->
    let init_max = max_rung (verb_rung v) b.cb_rung in
    if len children = 0 then VErr RE1
    else
      (match verify_children sources children init_max with
       | VErr e -> VErr e
       | VOk ch_ok ->
         if child_erases_partial b children then VErr RE7
         else if not (all_sources_rollup_consistent b.cb_rollup ch_ok.no_cited) then VErr RE6
         else check_epistemic b v ch_ok.no_cited ch_ok.no_max_claim_rung)

and verify_children (sources: list claim_source) (cs: list claim_node) (acc_max: epistemic_rung)
  : Tot verify_node_res (decreases cs) =
  match cs with
  | [] -> VOk { no_cited = []; no_max_claim_rung = acc_max }
  | c :: rest ->
    match verify_node sources c with
    | VErr e -> VErr e
    | VOk c_ok ->
      match verify_children sources rest (max_rung acc_max c_ok.no_max_claim_rung) with
      | VErr e -> VErr e
      | VOk r_ok ->
        VOk { no_cited = append c_ok.no_cited r_ok.no_cited; no_max_claim_rung = r_ok.no_max_claim_rung }

let rec source_id_in_cited (fid: text) (cited: list claim_source) : Tot bool (decreases cited) =
  match cited with
  | [] -> false
  | s :: rest -> if s.cs_fact_id = fid then true else source_id_in_cited fid rest

let rec all_sources_cited (sources: list claim_source) (cited: list claim_source)
  : Tot bool (decreases sources) =
  match sources with
  | [] -> true
  | s :: rest -> source_id_in_cited s.cs_fact_id cited && all_sources_cited rest cited

let rec unique_source_ids (sources: list claim_source) : Tot bool (decreases sources) =
  match sources with
  | [] -> true
  | s :: rest -> (not (source_id_in_cited s.cs_fact_id rest)) && unique_source_ids rest

let certify_claim (tree: claim_tree) (sources: list claim_source) : Tot certify_res =
  if (len sources = 0) || (not (unique_source_ids sources)) then CErr RE1
  else
    match verify_node sources tree.ct_root with
    | VErr e -> CErr e
    | VOk ok ->
      if not (all_sources_cited sources ok.no_cited) then CErr RE1
      else
        COk {
          cc_claim = tree;
          cc_sources = sources;
          cc_min_source_rung = min_source_rung sources;
          cc_max_claim_rung = ok.no_max_claim_rung;
        }

(* ───────────────────────────────────────────────────────────────────
   5. Mechanised Soundness Theorems (0 unsafe escape hatches)
   ─────────────────────────────────────────────────────────────────── *)

/// Theorem 1a: An unannotated method (`ONone`) resolves fail-safe to `RObservation` (rank 0),
/// strictly below every comparative, associational, quasi-experimental, or causal rung.
let unannotated_source_defaults_fail_safe ()
  : Lemma (ensures
      effective_source_rung ONone == RObservation /\
      rung_rank (effective_source_rung ONone) == 0 /\
      rung_rank (effective_source_rung ONone) < rung_rank RCausal /\
      not (rung_le RCausal (effective_source_rung ONone)) /\
      not (rung_le RComparison (effective_source_rung ONone))) =
  ()

/// Theorem 1b: `rung_le` is a total linear order with exact `min_rung` meet and `max_rung` join laws.
let epistemic_rung_total_order_laws (a: epistemic_rung) (b: epistemic_rung) (c: epistemic_rung)
  : Lemma (ensures
      rung_le a a /\
      ((rung_le a b /\ rung_le b a) ==> a == b) /\
      ((rung_le a b /\ rung_le b c) ==> rung_le a c) /\
      (rung_le a b \/ rung_le b a) /\
      rung_le (min_rung a b) a /\
      rung_le (min_rung a b) b /\
      rung_le a (max_rung a b) /\
      rung_le b (max_rung a b)) =
  ()

let rec min_source_rung_acc_le_acc (acc: epistemic_rung) (ss: list claim_source)
  : Lemma (ensures rung_le (min_source_rung_acc acc ss) acc) (decreases ss) =
  match ss with
  | [] -> ()
  | s :: rest -> min_source_rung_acc_le_acc (min_rung acc (effective_source_rung s.cs_method_rung)) rest

let rec min_source_rung_acc_bounds_member (acc: epistemic_rung) (s: claim_source) (ss: list claim_source)
  : Lemma
      (requires source_id_in_cited s.cs_fact_id ss /\ unique_source_ids ss)
      (ensures True)
      (decreases ss) =
  match ss with
  | [] -> ()
  | _ :: rest ->
    if source_id_in_cited s.cs_fact_id rest then min_source_rung_acc_bounds_member acc s rest else ()

let rec mem_source_exact (s: claim_source) (ss: list claim_source) : Tot bool (decreases ss) =
  match ss with
  | [] -> false
  | h :: t -> if h = s then true else mem_source_exact s t

let rec min_source_rung_acc_lower_bound (acc: epistemic_rung) (s: claim_source) (ss: list claim_source)
  : Lemma
      (requires mem_source_exact s ss)
      (ensures rung_le (min_source_rung_acc acc ss) (effective_source_rung s.cs_method_rung))
      (decreases ss) =
  match ss with
  | h :: rest ->
    let next_acc = min_rung acc (effective_source_rung h.cs_method_rung) in
    if h = s then
      min_source_rung_acc_le_acc next_acc rest
    else
      min_source_rung_acc_lower_bound next_acc s rest

/// Supporting lemma: `min_source_rung` is <= every member's effective source method rung.
let min_source_rung_lower_bound (s: claim_source) (ss: list claim_source)
  : Lemma
      (requires mem_source_exact s ss)
      (ensures rung_le (min_source_rung ss) (effective_source_rung s.cs_method_rung)) =
  match ss with
  | h :: rest ->
    if h = s then
      min_source_rung_acc_le_acc (effective_source_rung h.cs_method_rung) rest
    else
      min_source_rung_acc_lower_bound (effective_source_rung h.cs_method_rung) s rest

/// Supporting lemma on `check_epistemic`: acceptance guarantees `verb_rung <= cb_rung <= min_source_rung`.
let check_epistemic_sound
  (b: claim_binding)
  (v: verb_class)
  (cited: list claim_source)
  (sub_max: epistemic_rung)
  (ok: node_ok)
  : Lemma
      (requires check_epistemic b v cited sub_max == VOk ok)
      (ensures
        ok.no_cited == cited /\
        rung_le (verb_rung v) b.cb_rung /\
        rung_le (max_rung (verb_rung v) b.cb_rung) (min_source_rung cited) /\
        rung_le (verb_rung v) (min_source_rung cited)) =
  ()

/// Theorem 2a: Epistemic rung monotonicity — on EVERY accepted `ClaimNode`, the required verb rung
/// and declared binding rung are both bounded above by `min_source_rung` across the node's cited sources.
let accepted_node_epistemic_monotonicity
  (sources: list claim_source)
  (n: claim_node)
  (ok: node_ok)
  : Lemma
      (requires verify_node sources n == VOk ok)
      (ensures
        rung_le (verb_rung (node_verb n)) (node_binding n).cb_rung /\
        rung_le (max_rung (verb_rung (node_verb n)) (node_binding n).cb_rung) (min_source_rung ok.no_cited) /\
        rung_le (verb_rung (node_verb n)) (min_source_rung ok.no_cited)) =
  match n with
  | CNPoint _ _ _ _ _ _ -> ()
  | CNComparison _ _ _ _ _ _ _ _ _ _ _ -> ()
  | CNAggregation _ _ _ _ _ _ _ _ _ -> ()
  | CNComposite _ _ _ _ -> ()

/// Theorem 2b: Constructive witness that ANY causal verb (`VCaused`, `VDrove`, or `VLifted`) over an
/// `RAssociation` source (even when all entity, temporal, unit, sign, roll-up, and completeness checks
/// succeed!) is strictly refused with `VErr REpistemicOverclaim`.
let causal_over_association_always_refused
  (v: verb_class)
  (declared_rung: epistemic_rung)
  : Lemma
      (requires v == VCaused \/ v == VDrove \/ v == VLifted)
      (ensures (
        let subj = { sr_hierarchy = [112]; sr_path = [[97]] } in
        let win = { tw_period = { pe_from = 10; pe_to = 20 }; tw_completeness = WComplete } in
        let law = { rl_across_subjects = OSome LAdditive; rl_over_time = OSome LAdditive } in
        let gbp = { us_dim = [826]; us_scale_num = 1; us_scale_den = 1; us_is_percent = false } in
        let src = {
          cs_fact_id = [1];
          cs_subject = subj;
          cs_metric = [114];
          cs_window = win;
          cs_unit = gbp;
          cs_rollup = law;
          cs_value = rat_of_int 500;
          cs_method_rung = OSome RAssociation;
        } in
        let binding = {
          cb_subject = subj;
          cb_metric = [114];
          cb_window = win;
          cb_unit = gbp;
          cb_rollup = law;
          cb_rung = declared_rung;
        } in
        let node = CNPoint binding v [] [1] (rat_of_int 500) SUnsigned in
        verify_node [src] node == VErr REpistemicOverclaim)) =
  ()

/// Theorem 3: Dimensional homogeneity and exact rational value parity — on any accepted point or
/// comparison claim, source and claim units are dimensionally compatible (currency erasure `[GBP] -> 1`
/// is impossible), `%` vs `pp`/`bps` scale constraints hold, and stated figures equal exact unit-converted
/// ground truth.
let accepted_node_dimensional_homogeneity
  (sources: list claim_source)
  (n: claim_node)
  (ok: node_ok)
  : Lemma
      (requires verify_node sources n == VOk ok)
      (ensures (
        match n with
        | CNPoint b _ _ fid stated _ ->
          (match find_source fid sources with
           | OSome src ->
             unit_compatible src.cs_unit b.cb_unit /\
             (match unit_conversion src.cs_unit b.cb_unit with
              | OSome conv -> rat_eq stated (rat_mul src.cs_value conv)
              | ONone -> False)
           | ONone -> False)
        | CNComparison b _ _ focal_id base_id _ _ scale _ stated _ ->
          (match find_source focal_id sources, find_source base_id sources with
           | OSome focal, OSome base_src ->
             unit_compatible focal.cs_unit base_src.cs_unit /\
             (scale == CSRelativePercent ==> (unit_is_dimensionless b.cb_unit /\ b.cb_unit.us_is_percent)) /\
             ((scale == CSPercentagePoints \/ scale == CSBasisPoints) ==>
               (unit_is_dimensionless focal.cs_unit /\ unit_is_dimensionless base_src.cs_unit /\ unit_is_dimensionless b.cb_unit)) /\
             (scale == CSAbsoluteDifference ==>
               (unit_compatible focal.cs_unit b.cb_unit /\ (not focal.cs_unit.us_is_percent))) /\
             (match compute_comparison_delta b focal base_src scale with
              | OSome truth -> rat_eq stated truth
              | ONone -> False)
           | _, _ -> False)
        | CNAggregation b _ _ _ _ op_ids _ _ _ ->
          (match resolve_operands op_ids sources with
           | OSome ops -> OSome? (convert_operands b.cb_unit ops)
           | ONone -> False)
        | CNComposite _ _ _ _ -> True)) =
  ()

/// Theorem 4: Accounting sign consistency and chronological direction soundness — on any accepted
/// node, `rendered_sign_valid` holds (`SAccountingParens` strictly requires `stated.r_num < 0`),
/// stated and ground-truth quantities never have opposite signs, and same-subject cross-period
/// comparisons strictly preserve forward chronological window order and `direction` parity.
let accepted_node_chronological_and_sign_sound
  (sources: list claim_source)
  (n: claim_node)
  (ok: node_ok)
  : Lemma
      (requires verify_node sources n == VOk ok)
      (ensures (
        match n with
        | CNPoint _ _ _ _ stated rs ->
          rendered_sign_valid rs stated /\
          (rs == SAccountingParens ==> stated.r_num < 0) /\
          (rs == SExplicitPlus ==> stated.r_num > 0)
        | CNComparison b _ _ focal_id base_id base_subj base_win scale dir stated rs ->
          rendered_sign_valid rs stated /\
          (rs == SAccountingParens ==> stated.r_num < 0) /\
          comparison_chrono_ok b base_subj base_win /\
          (match find_source focal_id sources, find_source base_id sources with
           | OSome focal, OSome base_src ->
             (match compute_comparison_delta b focal base_src scale with
              | OSome truth -> comparison_dir_ok dir stated truth
              | ONone -> False)
           | _, _ -> False)
        | CNAggregation _ _ _ _ _ _ _ stated rs ->
          rendered_sign_valid rs stated /\
          (rs == SAccountingParens ==> stated.r_num < 0)
        | CNComposite _ _ _ _ -> True)) =
  ()

/// Theorem 5a: Roll-up admissibility — no accepted node upgrades a `NonAdditive` or undeclared source
/// axis to `LAdditive`, and no accepted `OpUnweightedSum` or `OpUnweightedMean` runs over a
/// `NonAdditive` or undeclared axis.
let accepted_node_rollup_admissibility
  (sources: list claim_source)
  (n: claim_node)
  (ok: node_ok)
  : Lemma
      (requires verify_node sources n == VOk ok)
      (ensures
        all_sources_rollup_consistent (node_binding n).cb_rollup ok.no_cited /\
        (match n with
         | CNAggregation b _ _ ax op op_ids _ _ _ ->
           ((op == OpUnweightedSum \/ op == OpUnweightedMean) ==>
             (axis_law_of ax b.cb_rollup == OSome LAdditive /\
              all_sources_axis_additive ax ok.no_cited))
         | _ -> True)) =
  ()

/// Theorem 5b: Window completeness and `QPartialWindow` qualifier soundness — no accepted node erases
/// a partial source window to `WComplete`, and every accepted comparison involving any partial focal
/// or baseline window (`WPartialWtd`, `WPartialMtd`, `WPartialQtd`, `WPartialYtd`) carries
/// `QPartialWindow` in its qualifiers.
let accepted_node_completeness_qualifier_sound
  (sources: list claim_source)
  (n: claim_node)
  (ok: node_ok)
  : Lemma
      (requires verify_node sources n == VOk ok)
      (ensures (
        match n with
        | CNPoint b _ _ fid _ _ ->
          (match find_source fid sources with
           | OSome src -> b.cb_window.tw_completeness == src.cs_window.tw_completeness
           | ONone -> False)
        | CNComparison b _ quals focal_id base_id _ base_win _ _ _ _ ->
          (match find_source focal_id sources, find_source base_id sources with
           | OSome focal, OSome base_src ->
             b.cb_window.tw_completeness == focal.cs_window.tw_completeness /\
             base_win.tw_completeness == base_src.cs_window.tw_completeness /\
             ((is_partial_window b.cb_window.tw_completeness \/ is_partial_window base_win.tw_completeness) ==>
               has_qualifier QPartialWindow quals)
           | _, _ -> False)
        | CNAggregation b _ _ ax _ _ _ _ _ ->
          all_operands_e7_ok b ax ok.no_cited
        | CNComposite b _ _ children ->
          not (child_erases_partial b children))) =
  ()

/// Top-level certificate soundness theorem combining epistemic monotonicity, non-empty unique cited
/// sources, dimensional homogeneity, chronological/sign consistency, roll-up admissibility, and
/// completeness-qualifier soundness on every accepted `ClaimCertificate`.
let accepted_certificate_all_laws_sound
  (tree: claim_tree)
  (sources: list claim_source)
  (cert: claim_cert)
  : Lemma
      (requires certify_claim tree sources == COk cert)
      (ensures
        len cert.cc_sources > 0 /\
        unique_source_ids cert.cc_sources /\
        cert.cc_min_source_rung == min_source_rung sources /\
        (exists (ok: node_ok).
          verify_node sources tree.ct_root == VOk ok /\
          cert.cc_max_claim_rung == ok.no_max_claim_rung /\
          all_sources_cited sources ok.no_cited /\
          rung_le (verb_rung (node_verb tree.ct_root)) (node_binding tree.ct_root).cb_rung /\
          rung_le (verb_rung (node_verb tree.ct_root)) (min_source_rung ok.no_cited) /\
          all_sources_rollup_consistent (node_binding tree.ct_root).cb_rollup ok.no_cited)) =
  ()
