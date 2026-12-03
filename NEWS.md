# selectionfragility 1.0.0 (2026-12-03)

First stable release. Zenodo (this version): <https://doi.org/10.5281/zenodo.24769932> · concept DOI (always the latest version): <https://doi.org/10.5281/zenodo.24769931>

* Bootstrap functions now pin the RNG kind (`RNGkind("Mersenne-Twister", "Inversion", "Rejection")`)
  before reseeding and restore the caller's `RNGkind` on exit, alongside the existing `.Random.seed`
  save/restore. This covers `winner_stability()`, `mcs()`, `exchangeable_benchmark()`,
  `pivot_agreement()`, and the bootstrap helpers behind `compare()`, `mcs_size()`/`identified()`
  (`.churn_base_rate()`, `.run_mcs_arch()`). Previously only the seed was reseeded, so a session with a non-default `sample.kind`
  (e.g. R < 3.6's "Rounding" algorithm, or an explicit `RNGkind(sample.kind = "Rounding")`) silently
  produced different bootstrap values from the documented ones. Pinning makes a given `seed=` reproduce
  the same numbers across R versions and sessions. No change to results under R's modern default
  (Mersenne-Twister / Inversion / Rejection).

* Requires R 4.2 or later (was R 4.1), on a 64-bit build. Exact summation relies on IEEE double
  arithmetic without x87 extended precision, which 64-bit builds provide; R 4.2 also dropped the 32-bit
  Windows builds. R 4.1 users (including Ubuntu 22.04's packaged R 4.1.2) can install the 0.1.0 code with
  `remotes::install_github("sudhanshurai360/selectionfragility@v0.1.0")`.

* Proposition 2.2 certificate on the equal-weights decision (parity contract item H1, `parity/PARITY.md`
  section 8.6): `certified_tied_subset()` replaces weights that pass the uniformity test by equal
  weights, so on near-uniform weighted panels with discrete losses the subset can change (for example,
  losses a = c(4,4,3,2,3,1,1,2,4,3,2,2), b = c(2,2,4,0,1,2,3,2,1,0,1,0), c = c(3,2,1,2,2,2,2,3,0,0,3,4)
  with weights `rep(c(1, 1 + 1e-6, 1 - 1e-6), 4)` gave `"b"` and now give `c("b", "c")`). Exactly equal
  weights are replaced too, for example: `a = rep(1e-20, 10)`,
  `b = rep(3e-20, 10)` with `w = rep(1e-310, 10)` gave `c("a", "b")` and now give `"a"`, the same as
  without weights. The champion is chosen with equal weights too, so where only the weights break an
  equal-weights tie the subset can change: `a = c(0,3,1,0,3,4,1,1)`, `b = c(3,1,4,1,1,3,0,0)`,
  `c = c(4,3,4,2,2,1,0,3)` with `w = rep(c(1 - 1e-6, 1, 1 + 1e-6), length.out = 8)` gave `c("a", "b")` and
  now give `c("a", "b", "c")`. `report()`'s PIVOT certificate is computed on
  the equal-weights decision for the printed champion and names that decision when it differs from the
  printed k* and rival.
* Known limitation (H15): k* treats a margin below about 1e-12 of the loss level as a tie, so when
  per-period loss differences are that small relative to the losses themselves, a consistent lead can get a
  small k* (or k* = 0, when the whole margin is below that tolerance, including when the pooled winner's own
  tie rule names the other model) and a false certificate; check the raw differences in that regime. A fix
  is planned.

* Uniform magnitude caps (R/Python parity contract item E21, `parity/PARITY.md` section 8.4):
  every entry point now refuses losses above 1e100 in magnitude (including `pooled_winner()`, the
  resolution functions, `surprise_concentration()` and `breakdown_number()`), every weight check
  goes through one helper (weights finite, non-negative, not all zero, at most 1e100), the
  effective-sample-size check refuses only weights that are ALL below 1e-100, and the "weights are
  uniform" test is scale-free. The refusal messages are the same in R and Python. The weight-cap
  difference from Python v1.0.4 noted below is closed.
* Behaviour changes that follow from it: `breakdown_number()` now validates its weights before
  coercing them, so logical, factor and character weights are refused (they used to be coerced;
  Python still accepts boolean weights until contract item E6 aligns weight types); the Model
  Confidence Set functions (`identified()`, `mcs_size()`) now refuse negative or wrong-length weights
  even when they are uniform, weights above 1e100 even when uniform (the only R functions that used to
  accept those), and logical, factor and character weights (they used to accept such weights when
  uniform; non-uniform ones were already refused as non-uniform).
* `decision_breakdown()` given an NA or NaN loss now refuses with a worded message; it used to crash
  with R's raw "missing value where TRUE/FALSE needed" (contract item E20). An infinite loss there now
  gets the non-finite-loss message instead of the magnitude message. A list of weights that cannot
  be converted to numbers is reported as such ("could not be converted to numeric") rather than as
  missing values. `compare()`'s churn base rate clamps the weight of its added period to the largest
  weight, the same rule as Python (whose `np.mean` can round equal weights one ulp above the cap).
  The MCS scale floor's 1e-300 is now written as an exact hex literal (R read it four ulps off; the
  effect was negligible).
* The caps are the exact doubles nearest 1e100 and 1e-100, written as hex literals because R's
  decimal parser reads `1e100` one unit in the last place high and `1e-100` two units low. So a loss
  or weight typed as the literal `1e100` in R is just past the cap and now refused (it was accepted
  before), exactly as Python refuses that double; and weights typed as `rep(1e-100, T)` are refused by the resolution functions
  as below the floor (they were accepted before; Python accepts its own `1e-100`).
* The Model Confidence Set functions check weights after the panel is built and after the reps, block
  and seed checks, so an input with both an invalid seed and invalid weights now reports the seed.
* Because the "weights are uniform" test is now scale-free, non-uniform weights far below 1 in scale
  (e.g. `c(rep(1e-9, 11), 5e-9)`) no longer count as uniform. They now get what any non-uniform weights
  get: `identified()`, `mcs_size()` and `certified_tied_subset()` refuse them, and every MCS-based output
  is unavailable for them (`report()`'s verdict reads "not available for this panel",
  `resolution_report()`'s `identified` and `compare()`'s `old_champion_still_in_mcs` are `NULL`), where
  before they reported an MCS result. `resolution_report()` and `report()` therefore no longer run the MCS
  (nor give its small-sample warning) for them; `resolution_report()`'s weight-volatility check now
  applies to them.

# selectionfragility 0.1.0

Initial release: a native R port of the Python package
[`selection-fragility`](https://github.com/sudhanshurai360/selection-fragility) v1.0.4.

* 9 modules ported: `loss_panel`/panel validation, `fragility` (pooled winner, decision breakdown
  point k*, winner stability, exchangeable benchmark, surprise concentration, selection-as-election
  diagnostics), `mcs`/`model_confidence_set` (native Model Confidence Set engine), `identify`
  (independent cross-check engine delegating to `MCS::MCSprocedure()`), `resolution` (minimum
  detectable edge, significance boundary, MCB bound, selection regret, resolution report with R1/R2
  refusal rules), `prop22` (zero-simulation Proposition 2.2 certificate), `pivot` (concentration
  share, pivot agreement), `report` (one-screen summary), `compare` (run-over-run champion-change
  diagnostic).
* 2971 tests (`testthat`, edition 3; grew from an initial 187 across several hardening rounds --
  this count will keep moving as hardening continues; check `devtools::test()`'s own output rather
  than treating this number as authoritative), including a dedicated cross-language
  oracle-comparison suite verified against the Python package's live behavior, not just its
  documented contract.
* `R CMD check --as-cran`: 0 errors, 0 warnings given a complete LaTeX toolchain and a current
  HTML Tidy on the checking machine (both independently confirmed); a machine missing either
  reports environment-only PDF/HTML-manual ERROR/WARNING/NOTE lines that are not package defects.
  Passes R-hub's cross-platform check (Linux, macOS, Windows, R-devel).
* Known, documented differences from the Python original: `loss_panel()` does not yet port
  `from_forecasts()` (build a wide loss matrix/data.frame/list yourself); RNG draws are not
  bit-for-bit identical across languages (statistically equivalent, not byte-identical);
  `resolution_report()` in the R port can `warning()` when weights are non-uniform and positively
  correlate with the per-period differential's volatility while reporting `resolved=TRUE` -- the
  Python original documents the identical understatement risk in comments but never raises a
  warning for it, so this is an R-only, currently undisclosed-until-now behavioral difference.
  Confirmed by direct live-behavioral diffing against Python v1.0.4 (2026-11-18): the R port is
  currently STRICTER than Python on three input-validation points added in this round's hardening
  and never mirrored upstream -- (a) `loss_panel()`'s weight-magnitude cap (R rejects a weight
  above 1e100; Python's `_validate_weights()` has no such cap, and the identical silent-corruption
  failure this R guard was built to prevent -- `sum(weights)` overflowing to `Inf`, producing a
  `NaN` mean, then a misleading unrelated crash elsewhere -- was reproduced directly in live
  Python); (b) `loss_panel()` rejecting a logical (`TRUE`/`FALSE`) weights vector, where Python
  silently coerces it to 0/1; (c) `loss_panel()` rejecting an empty-string model/column name,
  where Python's `LossPanel.from_losses()` accepts it and it flows cleanly through `report()`.
  These are currently one-directional (R stricter, not wrong): a caller relying on Python's more
  permissive behavior for any of these three inputs will get an R-side error instead.
  A second round of live-behavioral diffing (2026-11-18) found five more, in both directions:
  `identify()`/`mcs_size()`'s `block_size=0` (iid resampling) is accepted by R but rejected by
  Python's equivalent entry point; conversely R enforces a `reps>=2` floor Python's equivalent
  lacks (Python silently accepts `reps=1`). `winner_stability()`'s degenerate-pair `warning()`
  (added this round) and its seed validation (also added this round, which now fires even on a
  degenerate pair and rejects `seed=NULL`) are both R-only -- Python's equivalent stays silent on
  the degenerate case and accepts `seed=None`/any seed value on that path without validation.
  `.fsum()` (R, this package's permutation-invariant summation for opponent tie-breaking) is NOT
  provably exact the way Python's `math.fsum()` is -- confirmed to return a catastrophically
  wrong answer (0 instead of 10) on a contrived mixed-sign input at this package's own 1e100
  magnitude cap, while still remaining permutation-invariant (the one guarantee the tie-break
  logic actually depends on); not fixed, since this needs near-cap-magnitude near-exact
  cancellation unlikely on realistic forecast-loss data, and reimplementing Shewchuk's algorithm
  correctly is a nontrivial separate undertaking. `compare()`'s reversed-argument detection guard
  was independently re-confirmed (by execution, not just reading R's own code comment) to be
  R-only; Python's `compare()` silently returns a plausible-looking but causally backwards result
  on swapped arguments.
* Pre-release hardening (multiple rounds of independent adversarial/CRAN-reviewer/adopter review):
  quantified a seed-shopping vulnerability in the MCS/identification layer (see `?mcs`,
  "Adversarial use" section) and added `report()`'s `seed=` argument so a caller can check it;
  added defensive guards around the `MCS::MCSprocedure()` cross-check call and `save_loss_panel()`'s
  atomic write; pinned a minimum `MCS` version; found and fixed a fresh-session `.Random.seed`
  leak in 6 internal bootstrap wrappers (`pivot_agreement`, `mcs`, `model_confidence_set`,
  `winner_stability`, `exchangeable_benchmark`, `compare`), including a second, more subtle leak
  window where `set.seed()` ran one statement before `on.exit()`'s restore was registered (closed
  by reordering, not by re-deriving the restore logic itself); `report()`'s `seed=` now also
  threads into the PIVOT section's `pivot_agreement()` call, which was previously hardcoded to
  `seed=0` regardless of what the caller passed; closed several "fixed one parameter, missed an
  identical sibling" validation gaps found by repeated strict full-history regression audits
  (`exchangeable_benchmark()`'s `T`, `mcs()`'s `elimination`, `identify()`'s internal `seed`,
  `compare()`'s `n_perm` -- the last of which could silently return a wrong statistic under a
  fractional value, not just crash -- and `loss_panel()`'s weights accepting a logical vector).
  A further round found and closed: `breakdown_number()`'s greedy elimination loop used naive
  float64 subtraction while its starting total used compensated summation, letting rounding
  error cross the stop threshold one removal too early in rare near-tied panels (understating
  k*, confirmed via 50-digit decimal arithmetic and a brute-force adversarial sweep); three more
  RNG-consuming functions (`winner_stability`, `exchangeable_benchmark`, `pivot_agreement`) were
  missing the same seed-validation guard added elsewhere, plus a theoretical (currently
  unreachable at default settings) seed-collision in `exchangeable_benchmark()`'s loop
  arithmetic, both now guarded; an output-injection bug where a model name containing control
  characters (e.g. an embedded newline) could print a fake section header into `report()`'s
  LEADERBOARD, now escaped; `mcs()`'s advertised small-T calibration was independently confirmed,
  via direct comparison against live Python and the external `MCS::MCSprocedure()` engine, to be
  an inherent property of the Hansen-Lunde-Nason procedure rather than an R-side defect (three
  independent implementations show the same pattern); `pivot_agreement()`'s weak discriminative
  power was likewise confirmed shared with the Python original, not an R-specific flaw; and the
  three different "which opponent" tie-break rules across `decision_breakdown()`/
  `concentration_share()`/`resolution_report()` were confirmed, from the Python oracle's own
  documented rationale, to be intentionally different by design rather than an inconsistency to
  unify. A final strict-audit round the same day closed several more gaps: `mcs()`'s own `seed=`
  and `compare()`'s internal `.churn_base_rate()` `seed=` had no coercion/validation guard at all
  -- not merely missing from the three RNG functions listed above -- unlike `identify()`'s
  internal `seed` (already listed above as fixed); `per_period_winner()`/`decision_breakdown()`'s
  shared `return_ties` parameter and `decision_breakdown()`'s own `a=` (explicit-champion)
  parameter had no input validation either, the latter previously mis-blaming a length-mismatch
  error on `breakdown_number()` instead of naming the real problem (an unrecognized model name);
  `winner_stability()`'s `circular` parameter was unguarded, and its degenerate-pair short-circuit
  now `warning()`s that the returned `freq` is a hardcoded uniform placeholder, not a real
  bootstrap win frequency; `fragility.R`'s own internal weight validator (used by every raw-list
  call, not just `loss_panel()`) was mirrored to reject character/factor/logical weight vectors
  and cap weight magnitude at 1e100, matching `panel.R`'s already-hardened `.validate_weights()`;
  `loss_panel()` now rejects an NA/NULL period label outright (previously it passed silently
  unless duplicated, which could defeat `compare()`'s new-vs-missing-period safety check); `mcs()`
  now rejects a data.frame with non-numeric columns instead of silently coercing or crashing raw;
  `.is_degenerate_pair()`, `breakdown_number()`'s starting margin, and `fragility()`'s per-opponent
  margins now use the same permutation-order-invariant `.fsum()` already used in pivot.R, closing
  a sibling instance of the identical rename/reorder-dependence bug; `report()` now prints an
  explicit "these answer different questions" caveat when VERDICT says "not identified" but
  RESOLUTION says "resolved" (previously only the opposite direction was flagged), and a short
  explanatory line when Proposition 2.2's certificate and RESOLUTION's own "resolved" read
  disagree (different variance conventions, not a contradiction). Two further findings, confirmed
  but left unfixed as shared/oracle-pinned or out-of-scope for a formula change this close to
  submission: `mcs()`'s bootstrap is measurably over-sized even under a true null with zero
  autocorrelation (~18% false-elimination at alpha=0.10, T=30, K=3, vs. the nominal ~10%; ~9% at
  alpha=0.05 vs. the nominal 5%) -- additive to, and separate from, the already-documented AR(1)
  effect (see `?mcs`); and `minimum_detectable_edge()`/`significance_boundary()`/`mcb_bound()`/
  `resolution_report()`'s champion-mean normalization has a hard, unsmoothed floor at 1e-12 that a
  champion mean merely small relative to its own volatility (not just an extreme cross-model scale
  mismatch) can land near, where a sub-measurement-precision input change can swing the reported
  percentage by 10+ orders of magnitude (see their own `@section Assumption`).
  A final re-verification pass the same day, specifically targeting the fixes above rather than
  trusting them, found and closed several more: `exchangeable_benchmark()`'s seed-collision guard
  threshold was off by one (erred safe but rejected a legitimate `n_rep`), and separately a
  "valid" seed near `.Machine$integer.max` could overflow the function's own `seed + r` loop
  arithmetic back into the exact raw, unworded error the seed-guard round was meant to eliminate
  -- both now fixed; the control-character/ANSI-escape output-injection fix applied to `report()`'s
  LEADERBOARD had the identical gap in PIVOT's printed period labels and in `compare()`'s
  `print.change_report()` (a model name with an embedded newline could inject a fake section
  header into either), both now closed with the same escaping helper; `loss_panel()`'s empty-name
  rejection turned out to be deliberate on only one of its three construction paths (list) and
  accidental on the other two (matrix/data.frame, via a base-R `[[` lookup quirk) -- and the one
  "deliberate" path had its own latent bug, crashing with a raw, unworded error on a genuine `NA`
  model name instead of this package's own `stop()`-with-message convention; all three paths now
  share one deliberate, uniform guard. A fourth confirmed-but-left-undocumented limitation in
  resolution.R was found: `mcb_bound()`'s own stated "never tighter than the observed edge"
  guarantee can be violated under extreme loss magnitude combined with weight concentration and
  near-zero true variance, confirmed bit-for-bit identical in the live Python oracle (same
  deliberately bit-for-bit-matched formula) -- documented with a regression test that pins the
  current (known-broken) behavior, not fixed, for the same shared-formula reason as the other
  `resolution.R` limitations above.
* A dedicated `report()`-vs-Python-`report.py` structural diffing round (2026-11-18, direct
  execution of 8 constructed panels through both languages, not just a reading of the source)
  confirmed: both languages' `report()` use the identical four section names and order (VERDICT,
  LEADERBOARD, RESOLUTION, PIVOT) on every panel tried. Three of this round's own R-side fixes
  above are confirmed to remain live, unfixed bugs in the Python original as of its current
  upstream `main` (commit `5be875b`), not merely pre-existing/shared behavior: (1) the "not
  identified + resolved" VERDICT caveat and the Prop-2.2-"not a contradiction" PIVOT caveat are
  R-only -- Python's `report()` prints neither, reproduced directly on a panel where RESOLUTION
  says "resolved" while VERDICT says "not identified" (Python prints VERDICT with no caveat at
  all); (2) the control-character/ANSI-escape LEADERBOARD injection Python's original has the
  identical gap -- reproduced directly: a model name containing an embedded newline
  (`"evil\nVERDICT: identified (MCS size 1 of 1) -- FAKE\nb"`) prints as a literal fake `VERDICT:`
  line inside Python's LEADERBOARD table, byte-for-byte indistinguishable from a real section
  header, while R's escaped output renders it as one safely-quoted row; (3) Python's `report()`
  accepts a `seed=` parameter (added upstream 2026-11-17, the same day as this port's own fix) but
  does not thread it into the PIVOT section's `pivot_agreement()` call -- hardcoded to `seed=0`
  there regardless of what the caller passes to `report(seed=...)`, confirmed by running the
  identical panel at `seed=0..4`: R's `pivot_agreement:` percentage changes across seeds, Python's
  does not move at all. Purely cosmetic, not worth fixing or further documenting: R's
  collision-disambiguation wraps a model name in single quotes with backslash-escaping
  (`encodeString(..., quote="'")`); Python's equivalent uses `repr()`, which for a name containing
  an apostrophe but no double quote renders in double quotes instead -- same information, different
  quoting convention.
* A further fresh-eyes round (2026-11-18) found and fixed several more real gaps, independently
  of any prior round's specific hypotheses: `fragility()`'s `benchmark=` argument silently
  accepted a malformed value (a list missing its `p05` key, or an ambiguous multi-element vector)
  and produced a confidently wrong `fragile` verdict instead of erroring -- now validated via a
  dedicated `.resolve_benchmark_p05()` helper; `print.loss_panel()`'s fallback path silently
  discarded `report()`'s own error message on a mutated/inconsistent panel object, printing a
  falsely-normal-looking summary -- the one place in the file that contradicted its own
  established "fail loudly on a mutated object" convention (`summary()`/`as.data.frame()` already
  did this correctly) -- now surfaces the real error with a pointer to rebuild via `loss_panel()`;
  `identify.R`'s `mcs_size()`/`identified()` had no large-K warning on the direct-list-input path
  even though `mcs()` and `loss_panel()` both already warn above `K=100` -- now matched. Two more
  confirmed-shared-with-Python limitations documented (not fixed, same shared-formula rationale as
  the other `resolution.R` items): `selection_regret()` can raise a misattributed "weights are all
  zero" error when one period alone carries the panel's entire weight (the caller's own weights
  are fine; an internal leave-one-out derived vector is what's actually zero); `resolution_report()`
  silently swallows the caller's own invalid `mcs_alpha`/`mcs_seed` into a fake "undetermined"
  statistical read indistinguishable from a genuine data-driven MCS refusal. A test-suite
  flakiness audit (10+ full runs, 45 isolated per-file runs) found one test whose `set.seed(1)`
  construction only reproduced its intended knife-edge floating-point scenario on 8 of 15 nearby
  seeds -- fixed by replacing the seed with the literal doubles it produces, making the test
  RNG-and-R-version-independent. A true fresh-install integration test (building, installing, and
  running the full suite against the actually-installed package, not `devtools::load_all()`, for
  the first time in this project's history) found no behavioral blind spot. A performance audit
  (also the first in this project's history) found no regression from any of this session's many
  new validation guards and confirmed `exchangeable_benchmark()` is, by design, ~40-50x more
  expensive than every other function at default settings (200 repeated bootstrap calls), worth
  knowing before scripting it into a larger pipeline. Two quantified research findings added to
  `mcs()`'s documentation: the native and `MCS::MCSprocedure()`-delegated engines' exact reported
  MCS *size* (not the binary identified/not-identified verdict, which stays reliable) agree far
  less often under a near-complete-null as periods-per-model shrinks (~90% down to ~10%); and the
  `elimination="raw"` vs `"studentized"` choice, documented as "rarely disagreeing in practice,"
  actually drops to coin-flip agreement (~50%) at K=16-30 on realistic panels, confirmed across
  100+ trials -- the "rarely disagree" framing only holds at the small K values it was originally
  measured on. A cross-language file round-trip check (save_loss_panel()/load_loss_panel() against
  Python's real save/load) confirmed clean bit-for-bit round-tripping in both directions, with
  both R-only stricter guards (weight cap, NA-label rejection) correctly rejecting real
  Python-produced files that violate them.
* A dependency-version-floor audit (2026-11-18) found and fixed one real floor-accuracy bug:
  `DESCRIPTION` declared a bare `jsonlite` import with no version floor at all, but
  `save_loss_panel()` calls `jsonlite::write_json(..., digits = 17)` and documents a
  bit-identical round-trip guarantee (`identical(panel$losses, reloaded$losses)`) that depends on
  that call actually honoring 17 significant digits. Per jsonlite's own published NEWS, its
  `toJSON()`/`write_json()` digit cap was raised from 15 to 17 only in jsonlite 1.8.5 (confirmed
  live on the installed jsonlite 2.0.0: `toJSON(1/3, digits=17)` prints 17 significant digits,
  `digits=15` prints only 15) -- on any jsonlite older than 1.8.5, the same `digits=17` call would
  have been silently capped at 15 digits with no error, quietly breaking the documented
  round-trip-identity contract for any installed-at-the-declared-floor user. Fixed by raising the
  declared floor to `jsonlite (>= 1.8.5)`. The `MCS (>= 0.2.1)` and `R (>= 4.1)` floors were
  checked the same way and found accurate: the installed `MCS` is exactly 0.2.1, which is also the
  current (and only) version on CRAN (the CRAN archive tops out at 0.2.0), so the floor is both
  the minimum and the only version in existence at or above itself -- nothing newer could have
  been relied on by accident. `identify.R`'s own comments already point out that its defensive
  guard around `MCS::MCSprocedure()`'s returned `Info$included` field is forward-looking
  future-proofing, not evidence of a version-specific feature dependency. A full grep of every
  `R/*.R` file against R's own published NEWS for every "new function"/"new generic" entry from R
  4.2.0 through 4.6.2 found no match -- no native-pipe placeholder, no `\(x)` lambda shorthand, and
  none of the handful of genuinely new base functions introduced in that range (e.g. `sort_by()`,
  `array2DF()`, `chooseOpsMethod()`) appear anywhere in this package's source, so the declared
  `R (>= 4.1)` floor is not stale either.
* A round of ten genuinely new review lenses (2026-11-18), never previously applied to this
  package, found and fixed several more real issues, confirmed the package is safe or clean on
  several dimensions never tested before, and surfaced two exported-API inconsistencies left for
  deliberate human decision rather than a unilateral fix:
  - `compare()` trusted a stale, construction-time-cached `$models` field instead of live
    `names(losses)` -- the identical "trusts a mutated object" bug class already fixed in
    `print.loss_panel()`, just never re-checked at this call site. A panel mutated after
    construction (e.g. a model dropped from `$losses` without updating `$models`) could silently
    compare mismatched model sets with no error. Fixed to read live model names.
  - Two bare, non-radix `sort()` calls on model names/labels (in `compare()`'s mismatched-model
    error text and `loss_panel()`'s duplicate-label error text) contradicted the package's own
    documented "radix sort everywhere" invariant and were confirmed to actually produce
    locale-dependent error-message text under `tr_TR.UTF-8`; the `loss_panel()` one could even
    change *which* duplicate values get shown (via `utils::head()`) depending on locale. Both now
    use `method="radix"`, matching every other sort site in the package.
  - `pivot_agreement(frac=NA)` (and NULL/length>1/non-numeric/Inf) crashed with a raw, unworded
    base-R error -- found by a ~370,000-call pure random (non-hypothesis-driven) fuzzing sweep
    across every exported function, which otherwise found zero crashes, zero session failures,
    and zero other silent non-finite leaks. Now validated with the same worded-error pattern used
    elsewhere. The same sweep also surfaced (and this round documented, not fixed, since it's
    correct degenerate-ratio handling) that `surprise_concentration()$d_max_over_median` can
    legitimately be `Inf`/`NaN`/`1.0` on ordinary, non-adversarial input via three explicit,
    correct sentinel branches that were previously undocumented and untested.
  - `fragility()`'s `@return` doc had two inaccuracies found by a systematic return-contract
    audit: `shock_coincidence`'s doc implied a vacuous-truth `TRUE` on an empty `responsible` set
    that the code actually returns `FALSE` for; and `winner_stability`/`winner_freq`'s doc claimed
    the degenerate case always warns, when `fragility()`'s own inline degenerate branch (as
    opposed to calling `winner_stability()` directly) never does. Both corrected.
  - `resolution.R`'s seventh confirmed issue in as many dedicated rounds: `.validate_one_sided()`
    reuses `.validate_alpha()` to check `power`, so any invalid `power` (including the exact
    boundary `power=1.0`) raises an error naming "alpha" instead of "power" -- confirmed identical
    in the live Python oracle, documented per this file's established fix-vs-document discipline
    for shared, oracle-pinned behavior.
  - Confirmed clean for the first time on several previously-untested dimensions: concurrent/
    parallel execution (stress-tested with 60 concurrent writers and forked workers under both
    shared and distinct seeds -- safe by construction, with one new documentation section added
    on avoiding the one real usage risk, reusing a literal seed across workers); security/
    supply-chain (no code injection, path traversal, unbounded JSON-parsing cost, network egress,
    or unsafe file permissions); the subnormal/near-`.Machine$double.xmin` floating-point extreme
    (well-behaved everywhere tested, mirroring the already-extensively-tested large-magnitude
    extreme); and locale categories beyond the numeric decimal separator (`LC_TIME`, `LC_MESSAGES`,
    `LC_CTYPE` all clean; `LC_COLLATE` findings are the two radix-sort fixes above).
  - Two exported-API inconsistencies found and reported for deliberate human review, not fixed
    unilaterally since either would change public function behavior this close to a stable
    release: `identified()`/`mcs_size()` place `w` last in their signature while every other
    function taking both `L` and `w` places it second, immediately after `L` -- a realistic
    positional-argument footgun; and the package uses `NA` as its "can't determine" sentinel in
    some fields (`fragility()$fragile`, `prop22_certifies()`, `concentration_share()`) but `NULL`
    in others (`resolution_report()$identified`, `compare()$old_champion_still_in_mcs`) for the
    same underlying situation, with no cross-reference anywhere tying the two conventions together
    for a caller writing generic code against multiple functions.
  - A documentation gap-analysis against the broader forecast-comparison tooling landscape added
    brief scope-boundary notes to README/vignette: this package was previously silent on its
    relationship to the Diebold-Mariano test (likely the most common prior-knowledge anchor for
    its target users) and on the fact that it ships no plotting methods at all (a real, if minor,
    surprise for users coming from similar MCS-adjacent tooling that typically ships at least a
    basic diagnostic plot). A fresh-user, documentation-only walkthrough separately found that
    `report()` never surfaces or points to `winner_stability()`/`exchangeable_benchmark()` --
    the package's own calibrated fragility check -- so a user who stops at `report()`'s screen can
    walk away concluding "undetermined, can't trust this" when the fuller, correct picture from
    the calibrated check is "not point-identified at this sample size, but also not unusually
    fragile relative to chance." Flagged for a possible larger documentation-structure
    improvement; one concrete first-contact jargon gap (an unglossed "R1/R2" reference in
    README's Quick Start) was fixed directly.
* The two exported-API inconsistencies flagged above were resolved by an expert design review
  (2026-11-18) before this package's first CRAN submission -- the one window where either change
  is free. `identified()`/`mcs_size()` now put `w` second, immediately after `L`, matching every
  other `(L, w, ...)` function in the package (previously `w` sat last, so `identified(L, w)`
  silently bound `w` to `alpha`); confirmed safe since no call site anywhere in the package or
  its tests relied on the old positional order, and `MCS::MCSprocedure()` itself has no `w`-like
  parameter to stay aligned with. Confirmed directly against the installed Python 1.0.4
  (2026-11-18): this reorder is a NEW, previously-undisclosed divergence from the Python
  original, not a pre-existing one -- Python's `identified()`/`mcs_size()` still put `w` last
  (`identified(L, alpha=0.10, reps=500, block_size=3, seed=0, w=None)`), so before this fix the
  two languages' positional order agreed; a positional call written for one language no longer
  does the same thing in the other (see `README.md`/the vignette's "Relationship to the Python
  package" sections). The `NA`-vs-`NULL` "cannot determine" sentinel was NOT
  standardized -- it reflects a real, principled split (`NA` for a degenerate-but-computed
  result inside a typed scalar return; `NULL` for a caught error inside a list-returning
  function, with `resolution_report()$identified` specifically also mirroring the Python
  oracle's `None`) -- instead, a new "Sentinel conventions" section was added to the
  package-level documentation (`?selectionfragility`), cross-referenced from every affected
  function's `@return`.
* First deliberately PROACTIVE (not bug-reactive) test round (2026-11-18): every prior round's
  tests were added because an adversarial review found a specific defect. This round instead
  asked 11 domain experts (retail demand, energy/utility load, insurance claims reserving, macro/
  financial nowcasting, supply chain/logistics, epidemiological forecast-hub, weather/catastrophe
  risk, call-center/workforce management, tech/cloud capacity, hospital operations, and a
  cross-industry M4/M5-competition-scale check) to each construct a realistic use case grounded in
  their field's actual, well-documented data pathologies (not synthetic noise with an adversarial
  twist) and run the package's real workflow against it. Ten of eleven found no code defect --
  itself a meaningful, different kind of evidence than "no adversarial agent found anything" --
  and surfaced several real, previously-unexamined findings: `exchangeable_benchmark()`'s runtime
  scales as `O(n_rep*n_boot*T)` and takes ~78 seconds at a realistic half-hourly workforce-planning
  scale (T~8,700) with no prior documentation warning (now documented); `resolution_report()`'s
  weight/volatility-correlation safety warning checks `.binding_rival()` (closest pooled mean)
  rather than `decision_breakdown()`'s actual k*-driving `binding_opponent`, so on a realistic
  panel it can silently fail to fire even though the real risky pair clears its own thresholds
  (documented, not changed -- which rival the guard should check is a methodology decision);
  `mcs()`'s small-T miscalibration (previously measured at T=30) is roughly DOUBLE at the T=12/K=4
  scale that is the NORMAL, not edge-case, cadence for annual actuarial reserving (~41% vs. ~18%
  false-elimination), and is invisible to a user at runtime; the same class of gap exists for the
  autocorrelation assumption on realistic uniform-weight macro/financial panels, which only
  sometimes surfaces via the VERDICT/RESOLUTION disagreement caveat depending on the specific
  sample, not reliably; `concentration_share()`/`pivot_agreement()` both understate/degrade on
  multi-catastrophe (not just single-shock) concentration, and `winner_stability()`/
  `exchangeable_benchmark()` can give a falsely reassuring stability read on exactly the kind of
  multi-catastrophe panel where `decision_breakdown()` shows the decision is almost entirely driven
  by a handful of periods -- each statistic answers a different, individually-correct question,
  but the divergence is a real interpretive gap worth a user's attention. A portfolio-level check
  across 226 synthetic M4/M5-style heterogeneous panels found zero crashes/corruption and that
  flat/constant series are, as expected, by far the most fragile shape (59% identified vs. ~90%+
  for every other shape tested) -- itself useful, reportable adoption evidence. 11 new, permanent,
  separately-named test files (`test-realworld-*.R`) encode these scenarios as lasting regression
  coverage, distinct from the existing adversarial/regression test files.
* Acted on the two statistical-visibility gaps above, per a dedicated expert design review
  (2026-11-18): `mcs()` and `identified()`/`mcs_size()` now emit a STATIC (non-data-dependent)
  warning whenever `T/K < 10`, disclosing that the false-elimination rate under a true null runs
  well above nominal alpha at small T/K (measured ~18% at T=30/K=3, ~41% at T=12/K=4) -- this is
  a blanket caveat tied to sample size alone, not a diagnosis of any specific panel, since there
  is no cheap way to tell a genuinely-well-separated small-T panel apart from a genuinely-
  miscalibrated one without rerunning the bootstrap under a null. For the autocorrelation
  assumption, a dynamic runtime check was considered and explicitly rejected (see `.weighted_se`'s
  header comment in resolution.R for the full reasoning: at this package's typical T, lag-1 ACF
  sampling noise alone would fire on a large fraction of genuinely-fine panels, with no
  non-uniform-weight gate to narrow it the way the existing weight/volatility guard has) -- instead,
  `report()`'s RESOLUTION section now always prints a one-line, non-conditional disclosure of the
  assumption, rather than relying on it only sometimes surfacing via the VERDICT/RESOLUTION
  disagreement caveat.
* Both of this round's two new disclosures are R-only; the underlying statistical properties they
  disclose are NOT -- confirmed by direct live execution against Python v1.0.4 (2026-11-18), not
  assumed from the prior round's measurement. Python's `mcs()`/`identified()`/`mcs_size()` emit no
  warning of any kind on a T=12/K=4 panel (`warnings.catch_warnings(record=True)` captured zero
  warnings calling all three), and Python's `report()` prints no autocorrelation-related text
  anywhere in its RESOLUTION section (checked directly against the printed output, not the
  docstrings, which do mention it) -- so a script meant to behave identically across both languages
  will see R emit both the small-T warning and the autocorrelation line with nothing analogous in
  Python under the same inputs. But re-measuring directly in live Python (not trusting the prior
  round's number) confirms the small-T miscalibration ITSELF is shared, not an R defect: running
  Python's own `mcs()` under a true null for 300 trials each gave a false-elimination rate of 20.7%
  at T=30/K=3 and 45.7% at T=12/K=4 (alpha=0.10) -- the same order of magnitude as R's own ~18%/
  ~41%, with the residual gap explained by Monte Carlo sampling noise at this trial count, not a
  cross-language difference in the underlying procedure. In other words: R's new warning text
  discloses a property TRUE OF PYTHON TOO, just previously undisclosed there; it is the disclosure
  that is new and R-only, not the phenomenon.
* A 10-agent verification round (2026-11-18) re-checked the small-T/autocorrelation fixes above and
  caught a genuine `R CMD check --as-cran` ERROR before it reached CRAN: a `test-report.R`
  regression test located package source via a `getwd()` walk-up to `DESCRIPTION`, which only
  resolves under `devtools::test()` (source tree), not under `R CMD check` (installed package, no
  `R/` source reachable) -- fixed with `skip_on_cran()`. Also fixed in that round: `mcs()`'s
  data.frame guard missed the sibling case of a plain list/`loss_panel` passed directly to `mcs()`
  (raised a raw, unworded crash); `report()` double-fired its own new small-T/large-K warnings
  through its two internal MCS-engine call sites (found independently by two review agents,
  de-duplicated); 8 of the package's own `@examples` self-inflicted the new small-T warning,
  including `mcs()`'s own example warning about itself; a new, previously-undisclosed Python
  divergence from the earlier `w`-parameter reorder (R and Python no longer agree on
  `identified()`/`mcs_size()`'s positional argument order); and one vacuous
  `expect_true(TRUE)` assertion in a real-world test file that always passed regardless of the
  phenomenon it claimed to test for.
* A 28-agent real-world/proactive test expansion (2026-11-18) constructed domain-grounded use
  cases across 28 additional industries and sub-domains -- catastrophe reinsurance pricing,
  renewable generation forecasting, corporate credit risk, a deeper multi-catastrophe weather-risk
  pass, airline crew scheduling at extreme scale, telecom network traffic, agriculture, airline
  passenger demand, manufacturing predictive maintenance, education enrollment, government budget
  revenue, real estate, litigation settlement forecasting, sports analytics, streaming demand,
  pharmaceutical demand, e-commerce fraud, carbon emissions, fashion-retail markdown, ocean
  freight, foodborne-illness surveillance, gaming-platform capacity, population health, a
  competition-benchmark extension to K=50-80 and hierarchical aggregation, hotel occupancy, mining
  output, water-utility demand, and semiconductor fab demand -- adding 26 new permanent
  `test-realworld-*.R` files (~870 new assertions) and extending 2 existing ones. No new package
  defects were found; the round's value was independent confirmation that the small-T warning,
  the autocorrelation disclosure, the warning-deduplication fix, and the `concentration_share()`/
  `winner_stability()`-vs-`decision_breakdown()` divergence all generalize correctly across
  domains, plus several non-bug characterization findings worth knowing before relying on this
  package in production: `concentration_share()`'s known understatement of multi-event
  concentration reproduces (and sometimes sharpens) under at least five distinct causal mechanisms
  (weather catastrophes, binary rare-failure events, adversarial fraud waves, point-source
  outbreaks, heavy-tailed litigation) and gets proportionally worse as the number of distinct
  events grows (5->9 comparable catastrophes roughly halved the fraction of true concentration
  `concentration_share()` captures); at extreme autocorrelation (rho~0.73-0.85, e.g. a housing-
  price panel), a block-bootstrap re-estimate of the champion-vs-rival SE can run ~2x the naive
  estimate `resolution_report()` actually uses -- enough to flip "resolved" to "not resolved" on
  the identical panel, and `mcs()`'s VERDICT can flip non-monotonically (not just monotonically
  understate) as block size is swept across a plausible cycle-length range; and
  `exchangeable_benchmark()`'s previously-documented ~78s-at-T=8736 timing figure should not be
  linearly extrapolated to other T (fixed per-replicate overhead and machine-load sensitivity
  dominate at smaller T) -- its roxygen docs now say so explicitly. 2947 tests, `R CMD check
  --as-cran`: 0 errors, 0 warnings, 2 NOTEs (re-confirmed after this round, independently, not
  just via agent self-report).
* A line-by-line manual review of every R file, help page, the vignette, and the README
  (2026-11-18, done directly rather than delegated) found and fixed these. None changes a numeric
  result on valid input:
  - `model_confidence_set()` on a `loss_panel` with non-uniform weights silently discarded the
    weights and returned an unweighted Model Confidence Set, while `identified()`/`mcs_size()`/
    `report()` on the same panel correctly refused. It now refuses too, and points to
    `panel$losses` for anyone who deliberately wants an unweighted MCS. Python's
    `model_confidence_set()` has the same silent drop; R now refuses where Python proceeds.
  - `resolution_report()` swallowed an invalid `mcs_alpha`/`mcs_seed` (e.g. `mcs_alpha = 2`) into
    `identified = NULL`, `fragility_read = "undetermined"`, which looks exactly like a genuine,
    data-driven MCS refusal. Both are now validated up front and raise an error. `report()` got the
    same up-front check on its own `alpha`/`seed`, which previously degraded into a half-filled
    report. Python still swallows these.
  - An invalid `power` (e.g. `power = 1`) raised "alpha must be ...", naming the wrong argument.
    It now says "power must be ...". Python's message still says "alpha".
  - `selection_regret()` with all positive weight on one period raised "weights are all zero"
    about weights that were not all zero. It still errors on that input (as Python does), but now
    names the real cause and the period.
  - `report()`'s PIVOT line printed Date labels as `%Y-%m` regardless of the panel's cadence, so
    on a daily panel a pivotal day was named only by its month ("2024-03"), and switched to full
    dates only when two pivotal days happened to share a month. Labels now print at the panel's
    own cadence: unchanged `%Y-%m` for monthly-or-coarser panels (identical to Python), the full
    date for daily panels, and date plus time for sub-daily `POSIXct` labels. On non-monthly Date
    labels R's printed PIVOT text therefore differs from Python's.
  - The small-T warning's measured rates (~18%, ~41%) were taken at alpha = 0.10 but printed next
    to the caller's own alpha, so `alpha = 0.05` read as "alpha=0.05 ... (not ~10%)". The warning
    now states that the measurements are at alpha = 0.10.
  - `fragility()$responsible` was `list()` when k* = 0 but a typed vector otherwise; it is now
    always a vector of the labels' own type (zero-length when k* = 0).
  - Help-page and doc fixes: three help pages pointed users to "this file's header" (source
    comments a user never sees), now replaced with self-contained text; `?selectionfragility`
    said the bootstrap functions "require" a seed when each defaults to `seed = 0`; the vignette
    and README pointed to an accompanying paper that is not yet citable, now worded to match the
    Python repository's own citation status; three unexported internal helpers no longer ship
    their own help pages.
  2971 tests, `R CMD check --as-cran`: 0 errors, 0 warnings, 2 NOTEs (new submission; local
  HTML Tidy version).
