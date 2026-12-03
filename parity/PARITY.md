# selection-fragility: R / Python parity contract

**Status:** Approved 2026-11-19 (decisions in section 7). Step 2 (combined test suite) in place; 3b (section 8.7) in progress: step 1 (exact sums) built.

**Packages:**
- Python `selection-fragility`: github.com/sudhanshurai360/selection-fragility, PyPI 1.0.4
- R `selectionfragility`: github.com/sudhanshurai360/selectionfragility, not yet on CRAN

## 1. The promise

A user can pick either language and get the same tool:

1. **Same numbers.**
   - Every result that does not use randomness agrees to 1e-12 relative tolerance.
   - Every bootstrap result is identical for the same `seed`. This arrives in phase 4 (section 5).
2. **Same inputs accepted and refused.** If one language rejects an input, the other rejects it too, with the same meaning.
3. **Same messages.** Errors and warnings use the same wording. In error messages only these language-native literals may differ: `TRUE`/`True`, `FALSE`/`False`, `NULL`/`None`, `nan`/`NaN`, `inf`/`Inf`, the class name `LossPanel`/`LossPanel.from_losses`/`loss_panel`, and the directory of a temporary file (`NA` is not one of them: F-11). Warnings are compared verbatim.
4. **Same report.** `report()` prints the same lines in the same order, character for character.
5. **Same features.** Every capability exists in both. Shapes follow each language's idiom (named list vs dict/tuple) but carry the same fields.
6. **One combined test suite** passes in both (section 6).

**Rules used to settle a difference:**
- If an input is genuinely invalid, the stricter behaviour wins.
- If an input is valid and useful, the more capable behaviour wins.
- A warning or disclosure that protects users goes into both.

## 2. What already matches (verified 2026-11-19)

- **Shared call cases (section 6; counts as of 2026-11-19, before later cases were added):** of 4,426 calls replayed in both languages, 2,615 already agree
  exactly (every field, warning and error); 1,811 differ -- the items in section 3, and values that
  differ only through bootstrap randomness (step 4). Calls with language-only inputs are not shared.

- **Numbers:** 260 unique panels captured from all 37 R industry test files (T 6–1,460, K 2–50, 18 weighted). On every panel, both languages returned the same values for:
  - the pooled, plurality and Condorcet winners and Condorcet status;
  - k* with its opponent, removed periods and ties;
  - `concentration_share`;
  - the minimum detectable edge, significance boundary and MCB bound;
  - `selection_regret` and `surprise_concentration`;
  - `certified_tied_subset`;
  - the numeric fields of `resolution_report`.

  There were 0 differences at 1e-9.
- **Full audit of both test suites:** every valid panel used anywhere in either suite was captured (356 from R's 46 test files, 17,576 from Python's 39), 17,932 in total. Every non-random statistic was computed in both languages: 17,856 agree to 1e-12. The other 76 differ only in `observed_edge`, from last-bit rounding of weighted means (item B5).
- **Python has nothing R lacks** apart from `from_forecasts()` (G1) and the command line (G2). Every Python commit since 1.0.4 copies an R fix.
- **Function names and defaults match**, except item A1.

## 3. Differences found (each confirmed by running both languages on the same input)

"Probe" is the check ID in the probe scripts. "Code" means confirmed by reading both sources.

### A. API

| ID | Item | R now | Python now | Target | Change in |
|---|---|---|---|---|---|
| A1 | Argument order in `identified()` / `mcs_size()` | `(L, w, alpha, ...)` | `(L, alpha, ..., w)`; `identified(L, w_array)` crashes with a raw numpy error (P37) | `(L, w, alpha, ...)` (maintainer decision 2026-11-19: follow whichever is ahead). An array passed as `alpha` gets a clear error | Python (1.1.0) |
| A2 | `mcs()` / `model_confidence_set()` return the elimination rule used | yes | no (P30) | yes | Python |
| A3 | Panel helpers: `as.data.frame()`, `summary()` | yes | none | Python adds `LossPanel.to_frame()` and `LossPanel.summary()` with the same columns | Python |
| A4 | `compare()` options | `alpha`, `n_perm`, `seed` may be passed positionally | keyword-only (`compare(prev, curr, *, alpha=...)`) | keyword-only in both, which is safer for a CI gate | R |
| A5 | Multi-value results: `exchangeable_benchmark`, `winner_stability`, `mcs`, `model_confidence_set` | named lists (`$median`, `$p05`, ...) | plain tuples, so `fragility(benchmark=)` takes element `[1]` and fails on a dict (44 shared cases) | Python returns named tuples with R's field names (unpacking still works); `fragility(benchmark=)` accepts the named result, a scalar p05 or a mapping with `p05` | Python |

### B. Numbers (non-random)

| ID | Item | R now | Python now | Target | Change in |
|---|---|---|---|---|---|
| B1 | Margin summation for k*, the degeneracy floor and concentration (Code) | Sorted Neumaier sum plus a compensated running remainder | numpy pairwise `sum` plus a naive running subtraction | One correctly rounded summation S (8.1) in both: `math.fsum` in Python, a vectorised exact-sum `.fsum` in R; each k* remainder is an exact sum, found by binary search (8.1) | Both |
| B2 | Opponent tie-break sum, multi-tier cancellation (P39) | `rep(c(1,1e100,1,-1e100),5)` gives 0 | gives 10 (exact) | Exact (B1) | R |
| B3 | `fragility()$responsible` and `surprise_concentration()$hardest` on a panel with labels (P26) | Uses the panel's labels (2003, ...) | Ignores them and returns positions (2, ...) | Use the panel's labels | Python |
| B5 | Weighted means (all pooled means, edges and bounds). Full audit: 76 of 17,932 panels differ in `observed_edge` by 2e-12 to 2e-10 relative (more where the edge is near zero); R's own result also differs between x86_64 and arm64 | `weighted.mean` (long-double sum) | `np.average` (pairwise sum); the two differ from each other and from the exact value in the last 1–2 bits | `fsum(x*w)/fsum(w)` with exactly rounded summation in both, giving bit-identical means | Both |
| B6 | DataFrame with the default index (0, 1, 2, ...) | an R data.frame with default row names gives positional labels | gives non-positional labels, which changes how `compare()` matches periods | default index = positional, as in R | Python |
| B7 | `concentration_share()`'s degeneracy floor lacks the weight-scale factor every other floor has (Step 0 review) | a clear panel gives 0.119 at w = 1 but none at w = 1e-12 | same | floor times mean(w) (section 8) | Both |
| B8 | The champion (and the binding rival) are chosen by comparing weighted means, whose product rounding can misorder models on panels with large mixed-sign losses and near-zero means (Step 0 review) | same | same | chosen by exact pairwise margins (section 8.5; a later item, not in step 3) | Both |
| B4 | Non-integer counts: `exchangeable_benchmark(K="3")` or `T=10.7` (P32) | Silently coerces or truncates (T=10.7 runs as 10) | Raw TypeError | Clear error: K and T must be whole numbers | **Met in 3b (E19, 2026-11-25): both refuse "must be a whole number"** |

### C. Report text

| ID | Item | R | Python | Target | Change in |
|---|---|---|---|---|---|
| C1 | Caveat when RESOLUTION says resolved but VERDICT says not identified (P03) | printed | missing | printed | Python |
| C2 | Always-printed autocorrelation note in RESOLUTION (P04) | printed | missing | printed | Python |
| C3 | "Not a contradiction" note under a Prop 2.2 certificate (P05) | printed | missing | printed | Python |
| C4 | PIVOT `pivot_agreement` follows `report(seed=)` (P02) | varies with seed | always seed 0 (84.5% at every seed) | follows seed | Python |
| C5 | Model names or labels containing control characters, e.g. a newline (P06) | escaped, one line per model | printed raw, which can fake a VERDICT line | escaped | Python |
| C6 | Daily date labels in PIVOT (probe re-run) | `2024-01-30` | `2024-01` | Format follows the panel's cadence | Python |
| C7 | A warning that fires on both internal MCS calls | printed once | n/a (Python has no such warnings yet) | printed once | Python, with D1–D4 |
| C8 | `print(compare(...))` header | `change_report(` | `ChangeReport(` | Allowed difference: native class name | none |
| C9 | Model names that collide after padding in LEADERBOARD | quoted `'...'` with backslash escapes | quoted `"..."` (`repr`) | R's quoting | Python |

### D. Warnings

| ID | Warning | R | Python | Target | Change in |
|---|---|---|---|---|---|
| D1 | Small-sample (T/K < 10) on `mcs`, `identified`, `mcs_size` (P09) | yes | no | yes | Python |
| D2 | Large K (>100) on `mcs` / `identified` called with raw data, not a panel | yes | only when building a panel | yes | Python |
| D3 | Weight/volatility screening warning in `resolution_report` (P11) | yes | no | yes | Python |
| D4 | `winner_stability` degenerate pair (P12) | yes | silent | yes | Python |
| D5 | Wording of the large-K warning when building a panel, and of `mcs()`'s large-T×B cost warning | R wording | different wording (Python's T×B warning includes timings; R's doesn't) | One shared wording | Both |

### E. Input checks (accepted vs refused)

| ID | Input | R | Python | Target | Change in |
|---|---|---|---|---|---|
| E1 | `model_confidence_set()` on a weighted panel (P01) | refuses | silently ignores the weights | refuse | Python |
| E2 | `compare()` with the arguments swapped, positional labels (P13) | refuses | returns act=False | refuse | Python |
| E3 | Same, with real labels (P13b) | refuses | returns act=False | refuse | Python |
| E4 | NA/None period label (P15) | refuses | accepts | refuse | Python |
| E5 | A weight above 1e100 (P16a) | refuses | accepts (sum overflows downstream) | refuse | Python. **Met in step 3a (E21).** |
| E6 | True/False weights (P16b) | refuses | silently treated as 1/0 | refuse | Python |
| E7 | Empty model name `""` (P16c) | refuses | accepts | refuse | Python |
| E8 | `reps=1` (P18a) | refuses (needs at least 2) | accepts | refuse | Python |
| E9 | `block_size=0`, meaning i.i.d. resampling (P18b) | accepts | refuses | accept (valid and useful) | Python |
| E10 | Invalid `mcs_alpha` / `mcs_seed` in `resolution_report` (P19) | refuses | reports "undetermined" | refuse | **Met in 3b (C-i / E19, 2026-11-25)** |
| E11 | Invalid `alpha` / `seed` in `report` (P20) | refuses | prints a report | refuse | **Met in 3b (C-j / E19, 2026-11-25)** |
| E12 | `return_ties="yes"` (P24) | refuses | accepts | refuse | Python |
| E13 | `fragility(benchmark=[0.9, 0.1])` (P25b) | refuses as ambiguous | silently uses the first element | refuse | Python |
| E14 | `prop22_certifies(2.5, 10)` (P28a) | refuses (k must be whole) | returns False | refuse, with E19's wording ("k must be a whole number") | **Met in 3b (E19, 2026-11-25): both refuse "k must be a whole number"** |
| E15 | `winner_stability(circular=None/NA)` (P33a) | refuses | accepts | refuse | Python |
| E16 | Absurd sizes: `n_boot=3e9`, huge `reps`, `B`, `n_rep` | refused, except `mcs()` with a huge `B` and long `T`, which exhausts memory (case c00676) | runs for hours (4 shared cases hit the 5-minute limit) | refuse up front, with the same ceilings | Both |
| E17 | Numeric strings as weights (`["1","1","1"]`) | refused | silently converted | refuse | Python |
| E18 | A missing (`None`/NA) model or column name | refused | accepted (a model named "None") | refuse | Python |
| E19 | Fractional counts (`n_perm=10.5`, `block=2.5`, ...) | truncated silently | raw TypeError or numpy error | refuse, worded: counts must be whole numbers | **Met in 3b (2026-11-25): both refuse "<param> must be a whole number" (incl. numeric strings, vectors, NaN/Inf, logicals)** |
| E20 | NaN loss passed straight to `decision_breakdown()` | **R bug:** crashes with R's raw "missing value where TRUE/FALSE needed" | worded error | worded error | R. **Met in step 3a:** E21 removed R's early magnitude check that crashed on NaN; the shared validator now refuses with a worded message. The remaining wording difference ("NaN/inf" vs "NA/NaN/Inf") is F-11. |
| E21 | Loss and weight magnitude caps (Step 0 review) | losses above 1e100 refused by some entry points (`loss_panel()`, `decision_breakdown()` and the functions that call it, `mcs()`, `identified`/`mcs_size`) and accepted by others; weights above 1e100 refused everywhere except `identified`/`mcs_size` with uniform weights (a lower bound only in `.effective_n`) | the same split for losses; weights refused for their size only by the resolution functions | at every public entry point: losses finite with \|x\| <= 1e100; weights finite, non-negative, not all zero, each at most 1e100; the largest at least 1e-100 where n_eff is computed (section 8.4) | Both. **Met in step 3a**; boundary cases in `tests/test_e21_magnitude_caps.py` and its R twin. |

### F. Error wording (both refuse; Python's message is raw or misleading)

| ID | Case | Python today | Target |
|---|---|---|---|
| F-1 | Invalid `power` (P21) | names `alpha` | names `power` |
| F-2 | `selection_regret` with all weight on one period (P22) | "weights are all zero" (false) | the real cause, with the position |
| F-3 | `decision_breakdown(a="zzz")` (P23) | `KeyError: 'zzz'` | names the valid models |
| F-4 | `benchmark` without p05 (P25a) | `float() ... not 'dict'` | worded |
| F-5 | `prop22_certifies([1,2], 10)` (P28b) | `must be real number, not list` | worded |
| F-6 | `pivot_agreement` / `winner_stability` negative seed (P29b, P33b) | numpy's "expected non-negative integer" | worded, naming the function |
| F-7 | `mcs()` given a dict or panel (P31) | `float() ... not 'dict'` | "use model_confidence_set()" |
| F-8 | Load: missing file or invalid JSON (P34) | raw OSError/JSONDecodeError, plus an unclosed-file warning | worded, naming the file |
| F-9 | Fractional `n_boot` (P33c) | raw TypeError | worded |
| F-10 | Metadata-column error | no hint for hand-typed toy data | same hint as R |
| F-11 | Language words inside messages ("double precision" vs "float64", "NA/NaN/Inf" vs "NaN/inf", lists printed `3, 4` vs `[3, 4]`), about 150 shared cases | — | One shared wording in both, written in terms neither language owns (e.g. "floating-point", "missing or infinite") |

### G. Features

| ID | Feature | R | Python | Target |
|---|---|---|---|---|
| G1 | `from_forecasts()`: build a panel from long forecast-vs-actual data | missing | yes | R adds `loss_panel_from_forecasts()` with the same metrics and inference rules |
| G2 | Command-line `compare` for CI gates | missing | `python -m selection_fragility compare` | R adds an exported `compare_files()` plus a bundled script (`Rscript <script> compare prev.json curr.json [--alpha A] [--exit-code]`) with the same output text and exit codes. Decided 2026-11-19 |
| G3 | Saved panel files | JSON | JSON | A file saved in either language loads in the other with identical losses (tested, not assumed) |

### H. Found in the E21 review (2026-11-20), not caused by E21; to decide later

- **H1 (both, statistical):** `certified_tied_subset` passes the actual weights to `pooled_winner` and
  `breakdown_number` once they pass the uniformity test, though Proposition 2.2 is proved for the
  unweighted k*. In an exact near-tie the certified k* can differ by one. Candidate fix: use unit
  weights once the test passes. **Met (8.6).**
- **H2 (both, statistical):** `_effective_n` refuses when the largest weight is below 1e-100, which
  makes a scale-free statistic depend on scale (`pooled_winner` accepts weights of 1e-200,
  `resolution_report` refuses them). Dividing by the largest weight first would remove the refusal.
  Separately, k* can read 0 for losses near 1e-20 with weights near 1e-310 (subnormal products),
  and `report()` with every weight below 1e-100 prints "observed edge n/a ... cannot determine at this
  sample size", blaming the sample size for what is the weights' scale.
- **H3 (both, docs):** under long discounting the standard error uses the unweighted variance of all
  T periods while n_eff is about 19; for non-stationary series that misstates the SE. Worth a line
  in the docs.
- **H4 (R, phase 4):** R's `identified()`/`mcs_size()` refuse a panel with one extreme loss among
  ordinary ones ("Bootstrap variance is zero for a non-constant loss contrast ..."), where Python
  returns a result. Reproduction: `identified(list(a = c(8.851, 4.126, x, 3, 2.2, 7.1), b = c(2, 1, 3,
  5, 4, 6), c = c(3.1, 3.3, 2.9, 3.4, 3, 3.5)))` refuses for x = -1e20, -1e40, -1e80 and 1e20, and
  accepts x = -1e16 (measured 2026-11-20). Panels whose losses are all large together are accepted.
- **H5 (both, speed):** E21's validation runs inside every `pooled_winner` call, bootstraps included.
  Measured 2026-11-20 (minimum of repeated runs, HEAD vs E21): Python `pooled_winner` +36-38% per call
  at T = 12, K = 2 and at T = 200, K = 5; Python `winner_stability` +19-24%, `pivot_agreement` +21%,
  `fragility` +18%; R `winner_stability` at T = 5000, K = 10 +15-18%. The 3b speed gate re-measures;
  a no-revalidation inner path for the bootstrap is the candidate fix.
- **H6 (Python, wording):** an integer loss beyond float range (e.g. `10**400`) raises a raw
  `OverflowError` in `LossPanel.from_losses`, `mcs`, `identified`/`mcs_size` and `breakdown_number`,
  and in the functions that reach them (`model_confidence_set`, `report`, `compare`). The shared loss
  check and the weight helper word it. R has no such input.
- **H7 (Python, wording):** `LossPanel.from_forecasts` with `metric="mse"` or `"rmse"` on values near
  1e160 refuses with the NaN/inf message ("missing a forecast ... MAPE"), because the squared error is
  already inf; `"mae"` gives the E21 message. The refusal is right, the stated reason is not. The R port
  of `from_forecasts` (G1) should not copy it.
- **H8 (both, wording):** `model_confidence_set()` given a dict / named list refuses an over-cap loss
  with "(the loss matrix)" rather than naming the model, because it goes through `mcs()`.
- **H9 (Python, warnings):** `surprise_concentration` emits numpy RuntimeWarnings ("invalid value
  encountered in scalar divide", "divide by zero") on some panels where R is silent; the returned values
  match (including NaN). Same before E21.
- **H10 (both, statistical):** when the per-period surprises `surprise_concentration` squares are all
  below about 1e-162, the squares underflow and `eff_surprising_periods` comes out NaN or Inf (which one
  depends on T). Seen with every loss at or below about 1e-163, and with nearly identical losses at larger
  scales (about 1e-150 with a relative spread of 1e-15). Both languages agree; values stay finite for
  ordinary panels up to the 1e100 cap. H9's Python RuntimeWarnings come from the same underflow.
- **H11 (both, wording):** `breakdown_number` with no weights reports `len(w)=1` in Python and
  `length(w)=0` in R (`np.asarray(None).size` is 1). Same before E21; belongs with F-11/E19.
- **H12 (harness, batch 2):** the 2026-11-20 audit found what the combined suite cannot see:
  printed output (`print(compare(...))`, report printouts) is never recorded, and differences exist
  (`act=FALSE` vs `act=False`; R escapes control characters in model names, Python prints them raw); the
  D5 warnings are checked only in the uncommitted large tier, not in CI; some known failures belong to no
  contract item or cannot be fixed as written. Case ids renumber on every rebuild; these are the ids in the
  fixture of the E21 hardening commit (the one after the E21 commit itself), with the call that identifies
  each: c00797
  `pivot_agreement(frac='0.8')`; c00443 and c00447 `exchangeable_benchmark` with `n_rep=0` and `T=-5` (raw
  numpy errors); c03760 `pooled_winner` with named-list weights; and c00702/c00703 (`mcs_size` with
  `block_size` or `seed` = 3e9) and c00482 (`exchangeable_benchmark` with seed 2146483644), whose R targets
  are R-only 32-bit-overflow refusals that section 3 allows; and roughly 150 Python wording
  failures sit under F-11 though they are whole different sentences, not language words.
- **H13 (harness):** in `sf_cases.R`, `fragility`'s canonical form turns a NULL `winner_freq` into an empty
  list where Python keeps None, and `classify` treats a NULL status differently; neither occurs today.
- **H14 (both, report text):** with losses near 1e-20, the edge, MDE and MCB percentages print "0.0%"
  because `_scale` (resolution.py) / `.res_scale` (resolution.R) switches to an absolute scale when
  |mean| < 1e-12 (other percentages, such
  as concentration share and pivot agreement, are unaffected; found in the H2 spec review).
- **H15 (both, statistical; published v1.0.4 too):** Proposition 2.2's certificate and
  `certified_tied_subset` can falsely certify non-significance when per-period differences are below
  about 1e-12 of the loss level: k*'s relative tie tolerance swallows a consistent lead (losses about 1e6,
  differences about 1e-6: a wins 2,000 of 2,000 periods, t = 449, k* = 1, "certifies"). A second route:
  `pooled_winner`'s own tie tolerance can name the wrong champion, and k* = 0 then admits the real leader.
  Even with the right champion, k* = 0 when the whole margin is below the tolerance (losses about 1e6,
  differences 0.9e-6, a wins 2,000 of 2,000: k* = 0 and the subset is [a, b]; found in the H1 docs review).
  A real-data application audited safe (3,545 pairs; closest margin at least 3.5 orders above the
  tolerance; its half-panels not rechecked). Status: documented (8.6), fix pending. Plan (decided 2026-11-20): documented
  in the H1 step; fixed as its own item
  right after 3b's exact sums, by extending Proposition 2.2's bound to a nonzero remainder (|t| <= dbar *
  sqrt(T) * sqrt(k(T-k)) / ((T-k) dbar - s), with a written proof and its own review; a plain "remainder
  <= 0" guard was rejected) and closing the wrong-champion route.
- **H16 (Python, error text; found in the H1 docs review 2026-11-20):** `certified_tied_subset`'s refusal of
  non-uniform weights tells users to "use the Model Confidence Set (mcs.py) instead, which supports weights
  correctly", which is false (`model_confidence_set` has no `w`; `identified(L, w=...)` refuses non-uniform
  weights). R's message is correct (use `winner_stability()` or `fragility()`). Fix with batch 2's error
  wording; the fixture's known failures on this message (6 cases) close then.
- **H17 (both, numbers; B5 scope, site S18; found in the H1 step 2026-11-20):** on constant losses
  a = 1e-20, b = 3e-20 (T = 10, no weights) Python's `minimum_detectable_edge` and `significance_boundary`
  return 2.7249e-36 and 1.8388e-36 where R returns exactly 0 (also at HEAD before H1): in `_weighted_se`
  (resolution.py, S18) `np.var(diff, ddof=1)` is about 1e-71 instead of 0 (SD about 3e-36). The panels
  harness lists `mde` and `significance_boundary` under their own pending item H17 (`build_fixtures.py`
  KNOWN_PENDING), whose tolerance (`sf_parity` PENDING_TOL: 1e-12 relative or 1e-30 absolute) admits differences
  below 1e-30 on every panel, which in the current fixture occur only on the H17 panel. 3b's exact variance (8.1) gives exactly 0 here; KNOWN_PENDING is removed in 3b (8.3).
- **H18 (both, error text; found in the 3b spec revision 2026-11-20):** when a bootstrap resample or
  subsample happens to contain only zero-weight periods, `winner_stability` and `pivot_agreement` stop with
  "weights are all zero; at least one period must carry positive weight.", although the caller's weights
  are not all zero (a = 1..8, b = (2, 1, 4, 3, 6, 5, 8, 9), w = (0, 0, 0, 0, 0, 0, 0, 1), both languages,
  measured 2026-11-20). 3b keeps the behaviour (8.7.4); the wording, or skipping such draws, is to decide
  later.
- **H19 (both, statistical; found while reviewing 3b, 2026-11-20; not part of 3b):** with two models of
  equal true loss (stationary, unweighted, T = 400), `resolved` came out true in about 10% of replications at
  the 0.05 setting (10.1% +- 1% over 1,000 replications), about twice the setting, as expected of a
  one-sided test applied after the winner is picked; with five or more equal models it was below the
  setting. To check against what `alpha` is documented to promise, and decide, after 3b. (Discounting with
  rising recent volatility raises the rate further; that is H3.)

### Allowed differences (language idiom, documented, not "fixed")

- **Indexing:** R positions are 1-based (`decision_breakdown()$removed`); Python's are 0-based. Default positional period labels are 0-based in both.
- **Containers:** named lists and S3 classes in R; dicts, tuples and dataclasses in Python. The fields are the same.
- **An empty `responsible`:** R gives a typed empty vector, Python an empty list.
- **Literal tokens in error messages:** the ones listed in section 1, item 3 (warnings and report text are identical).
- **Critical values:** the t and normal quantiles (scipy vs R's `qt` / `qnorm`) differ in their
  last bits, so `mde`, `significance_boundary` and `mcb_bound` agree to 1e-12 relative (until 3b, `mde`
  and `significance_boundary` also within 1e-30 absolute: H17), not bit for bit. `resolved` (observed_edge >= boundary) can therefore differ when the two values are within a
  few ulps; such a case is recorded as a known failure, with this reason (section 8.3).
- **Number literals typed in R at the 1e100 / 1e-100 boundaries:** R's decimal parser is not
  correctly rounded on every platform; on arm64 macOS it reads `1e100` one ulp high and `1e-100`
  two ulps low. The packages compare against the exact doubles (R writes them as hex literals), so
  both refuse and accept the same doubles, but a value TYPED in R is a different double from the
  same text in Python: a loss or weight typed as `1e100` is refused (Python accepts its `1e100`), and
  weights typed as `rep(1e-100, T)` are refused by the resolution functions as below the 1e-100 floor
  (Python accepts them; before E21 R accepted them too). Values that reach R through JSON (jsonlite rounds correctly)
  are unaffected. `as.numeric()` on decimal strings has the same issue; nothing in either package
  or the harness converts numbers from text.
- **R-only safeguards with no Python equivalent:** R's global seed handling, locale-dependent sorting, vector recycling, factors, 32-bit integer overflow.

## 4. Order of work (agreed 2026-11-19)

0. Commit the R comment cleanup. **Done** (R `5b9463b`, dev `48237d3`).
1. This contract, approved by the maintainer.
2. Shared fixtures and checks for sections 3–4, run in both languages. Python fails many at first.
3. Make each change in the language its row names ("Change in"). It starts with E21 (3a), then B1/B2/B5/B7 (3b), as section 8 specifies. Python: A1–A3, A5, B3, B6, C1–C7, C9, D1–D4, E1–E15, E17, E18, F-1 to F-10 (E14: the refusal) (C7 lands with D1–D4). R: A4, B2, E20, G1, G2. Both: B1, B4, B5, B7, D5, E14 (wording), E16, E19, E21, F-11, and G3 (tested in both). Both existing suites stay green.
4. Shared random-number generator and a single MCS engine (section 5).
5. The combined suite is green in both. Python comment cleanup. Release both as 1.1.0 (no interim release).

## 5. Phase 4 design: same random numbers (outline only; detailed design comes for review before any code)

- **The generator:** one small generator using 32-bit integer arithmetic only, written in plain R and plain numpy with no compiled code. It runs vectorized across bootstrap replicates, so it stays fast.
- **What it drives:** every resampling index (block starts, subsamples, permutations) is drawn from it. Neither language's own `sample`, `rnorm` or `Generator` is used.
- **Normal draws** (`exchangeable_benchmark`'s null panels) come from the same uniforms through one fixed transform in both languages.
- **The MCS engine:** `identified()`, `mcs_size()`, `report()` and `compare()` use the package's own MCS engine in both languages. `MCS::MCSprocedure` (R) and `arch` (Python) no longer drive results. Whether to keep them as optional cross-checks is decided in the detailed design.
- **Re-validation:** after the switch, the false-elimination rates quoted in the documentation (~18% at T=30/K=3, ~41% at T=12/K=4) are re-measured and the docs updated to the new numbers.
- **The test bar:** a fixed seed gives byte-identical draws in R and Python over 10^6 values, and identical bootstrap outputs on every fixture.

## 6. Combined test suite

The `parity/` folder is byte-identical in both repositories. The source of truth is the Python
repository; `tools/sync.py` copies it into the R repositories, and CI in both repositories checks
that the two copies are identical (enforced on the weekly and manual runs; advisory on push and pull
requests, since one repository is always pushed first). `.gitattributes` keeps line endings unchanged on every platform.

### What it checks

| Fixture | Cases | What must match |
|---|---|---|
| `fixtures/panels.json` | 1,145 panels captured from both test suites | every non-random statistic (section 2's list -- for `resolution_report` its edge and resolved flag, recomputed from the package's internals; the report itself is checked by the call cases -- plus k* against each rival, the Prop 2.2 certificate on k*, all non-random `fragility()` fields), to 1e-12 relative. When the fixture is built, k* is also checked against an exhaustive brute-force search on every panel with T <= 12 (a build-time check; the tests do not repeat it) |
| `fixtures/cases.json` | every public call R's test suite makes and a sample of Python's (see "Which calls"), plus hand-written calls, replayed in both languages | status, error text (only the native literals of section 1 may differ, and runs of whitespace), the whole result (every field, bootstrap-dependent ones included, plus any field one language adds; report text exactly), and the warnings verbatim, with their counts and their order |
| `fixtures/behaviour.json` | 48 hand-written checks of sections 3A-3F | one condition each (an error phrase, a warning, a report line, a value) |

### Rules

- **Targets.** A case's target is R's outcome, except where the contract names R as the language
  that must change, and only while R does not meet it yet (`contract_target` in
  `build_case_fixture.py`): G1 (`from_forecasts`; target is Python's outcome), E20 (R's raw
  crash; Python's worded error), E16 (R exhausting memory; a worded refusal containing
  "<param>=" for the first of B, n_boot, reps, n_rep that the call passes (e.g. "B="), with no
  warning before it -- or, when the call has no size
  parameter, Python's refusal if Python refuses) and E19/B4 (counts given as fractions or text: refused with "<param> must be a whole
  number", matched at word boundaries, with no warning before the refusal -- counts are
  validated first). Once R meets the item, R's own outcome is the target again.
- **Nothing is masked.** Bootstrap-dependent values that differ until step 4 (shared random
  numbers) are known failures like any other, pinned by their exact key.
- **Known gaps.** A case that fails today records its exact failure key per language
  (`known_failing`): each failing component with the values involved (numbers to 10 significant
  digits), for report text a SHA-1 of the whole text, and for warnings each missing or extra
  warning with its count -- or, when only their order differs, the warnings in the order raised
  (`warning_order`; a backslash and ">>" inside a warning are escaped, so the key is unambiguous). The test passes only while that language fails in exactly that way: if
  the failure changes in any way, or the case starts passing, the test fails until the fixture is
  rebuilt. So no known gap can be fixed, or broken further, silently. The 48 behaviour checks test
  one condition each and use plain expected-failure markers.
- **Stored form.** Every outcome is compared as the replay tools store it (JSON written and read
  back: `as_stored` / `sf_as_stored`), in the tests, the replay and the recorders' fidelity check.
  The committed fixtures are plain JSON with one case or panel per line, so a rebuild that changes
  a few cases adds a small change to the repository's history.
- **Build environment.** The fixtures hold numbers and messages that partly come from code outside
  the package (scipy's distribution functions; numpy's, CPython's, base R's and jsonlite's warning
  and error text), and their last bits depend on the machine until B1/B5 land. So they are exact
  only under the environment they were built with, recorded by the panel and case builders in
  `fixtures/env.json`: Python's minor version, architecture and numpy/scipy/pandas/arch versions,
  and under "r" R's minor version, architecture and jsonlite/MCS/digest versions
  (`tools/requirements-parity.txt` pins the Python side). Each language's fixture tests skip, with
  the reason, under any other environment -- as in the Python 3.10-3.13 test matrix -- unless
  `SF_PARITY_STRICT=1`; the harness self-tests (in R, when `digest` is installed) and the manifest check always run where
  `parity/` is present (built packages, CRAN and the sdist omit it, so they skip). Each repository
  has a parity CI job that sets `SF_PARITY_STRICT=1` (Python installs the pinned versions; R is
  pinned to the recorded minor version and jsonlite/MCS/digest to the recorded versions): required on macOS (arm64, the build architecture),
  advisory on Linux and Windows (x86_64) until B1/B5 land (see the x86_64 limit below); each
  package's own tests stay required on every platform. Windows has no per-case time limit, so there
  the Python cases test skips the cases whose known failure is a timeout (E16); they are all
  release-tier cases, so this applies only to a local release run on Windows.
- **Pending items (panels).** The stored panel outputs are R's, computed on arm64. Until
  B5 and B1 land, the last bits of weighted means and margin sums depend on the language and on
  the machine (R's `sum()` accumulates in 80-bit long double on x86_64 but not on arm64; numpy's
  pairwise sum depends on SIMD width). So on every panel, in both languages' tests, the fields of
  these items may differ within the item's tolerance (`relax` in `sf_parity`): B5 (weighted means;
  `edge.observed_edge`) by 1e-9 relative or 1e-14 absolute -- observed up to 2e-10 relative, or
  up to 1.1e-4 relative where the edge itself is about 1e-12 and the absolute bound applies -- and
  B1 (margin sums; `fragility_deterministic.concentration*`, observed up to 6.8e-6 relative on
  near-zero margins) by 1e-5 relative or 1e-14 absolute, and H17 (`mde`, `significance_boundary`;
  sub-1e-30 noise on constant losses) by 1e-12 relative or 1e-30 absolute. Everything else is compared to
  1e-12.
  The fields a panel lists under `pending` differed between R and Python when the fixture was
  built; the Python test fails once one of them agrees with R to 1e-12, so the fixture is rebuilt
  when the fix lands.
- **Language-only inputs.** Calls whose inputs the other language cannot represent (listed in
  `tools/ENCODING.md`) are not shared; they stay in their own language's suite. The recorders
  count them by reason.
- **Which calls.** Every call each test suite makes directly (both parity suites excluded), each
  checked by replaying it in its own language before it is kept. From Python, per test file and
  function: every distinct outcome (each error message and warning set), then evenly spaced calls
  up to 40, always including at least one plain success. Plus the hand-written calls in `tools/inputs/extra_calls.json`
  (`make_extra_calls.py`), which reach code paths no test call does (found by planting bugs).
  Recording is deterministic (property-based tests use fixed examples). Known limits: the recorder
  runs each call twice more while a test's own spies and timers are active, so a few tests that
  count calls or time themselves fail under recording and their later calls are not recorded
  (both recorders list them); a call made under a mock or monkeypatch is replayed without it; a
  panel's cached fields are rebuilt on decode; printed output (`print`/`repr`) and the command line
  are not recorded.
- **Allowed equivalences.** In JSON an R vector of length 1 is written as a scalar, so a scalar
  equals a one-element list -- as a whole value or a field's value only, never as an element of a
  list (R never writes `[[x]]` for an atomic value). The strings "NaN"/"Inf" equal the
  corresponding numbers.
- **Known limits of the comparison.** Not compared: Python's exception class (only the message);
  runs of whitespace inside an error message (collapsed); Python warnings of class
  `DeprecationWarning` or `ResourceWarning` (or a subclass), which are not recorded (so a warning R
  also gives must not use either class); the string "NA" versus a missing value
  (R's JSON writes a missing value as "NA"); how often Python's warnings filter would repeat a
  warning across calls (both sides record every warning of a single call). Numbers inside a known
  failure's key are kept to 10 significant digits. The order of names inside a result is compared
  only where users see it as data -- `winner_stability()`'s `freq`, `fragility()`'s `winner_freq`,
  and the columns of `summary()`/`as.data.frame()` -- not for other fields or nested mappings. Python's plain-tuple results are mapped to R's
  field names by position until A5 lands; the mapping then stops on purpose: `canon` raises a
  `HarnessError`. Any failure inside `canon` (not only this one) is recorded as a decode error,
  never as a package outcome, so the test fails and the build refuses to run until `canon` is
  rewritten to read the new result shape. (Python only: R's outcomes are the targets.) Further limits:
  - Cases are replayed with every argument named, so argument order (A1, A4) is checked only by
    the hand-written behaviour cases.
  - `save_loss_panel()` returns nothing, so its cases check only that saving succeeds; reading a
    file saved in the other language (G3) is checked by the `load_loss_panel()` cases on files
    from the tests, not on each language's own output.
  - The cases test compares at 1e-12 without the B5/B1 relaxation the panels test applies, and its
    targets were recorded on arm64. If R's long-double sums on x86_64 move a weighted mean or a
    concentration share by a last bit, a case fails there; B1/B5 (exact summation) remove this.
  - R's `NULL` and `NA` are not told apart: R's JSON writer stores `NA` as "NA", which is read as
    missing (Python's `None`), the same as `NULL`. An R result field changing from one to the other
    passes.
  - A whole value, or a field's value, equals a one-element list holding it (the scalar rule
    above), so a Python result changing from `x` to `[x]` passes; Python's own tests cover its
    return types.
  - Two recording limits with no case today: R's JSON writer replaces an empty-string list name
    with its position, so an R result with a field named "" would be stored under "1"; and a
    one-row data frame from R carries scalar columns with no type, so Python may decode a whole
    double as an integer or an NA as None.
- **Tiers** (`tools/slow_cases.json`, derived from measured timings, the slower language's). A case
  keeps its tier unless its timing is clearly outside it, so timing noise never moves it: fast to
  full at 1.5 s or more, full to fast below 0.7 s; to release at 60 s or more or on a timeout,
  release to full below 30 s (to fast below 0.7 s). Moves to a faster tier are applied only by
  `--refresh-slow`. The build stops while a case must move to a slower tier, until
  `--refresh-slow` applies the moves, so a newly slow call never lands in the fast tier. "full"
  cases run only with `SF_PARITY_FULL=1` (weekly in CI). "release" cases, plus cases with more
  than 20,000 input values (of any tier), go to `fixtures/large/`, which is regenerated and run
  locally before a release (`SF_PARITY_FULL=1` with the file present) and not committed -- so no
  committed result depends on how fast the machine is. CI never runs them, not even weekly.
- **R and CRAN.** `parity/` is excluded from the CRAN build, so the R parity tests skip under
  `R CMD check`; they run under `devtools::test()` and in the `parity` workflow.

### Regenerating everything

Requirements: Python 3.13 with `tools/requirements-parity.txt` installed (the versions in
`fixtures/env.json`; the builders refuse a mixed build; `SF_PARITY_NEW_ENV=1` lets a builder
record a new environment, and under it every fixture must be rebuilt (steps 2-4) in the same
session, since once `env.json` is rewritten nothing detects a fixture left under the old versions); R with `devtools`, `digest`, `jsonlite` and the package's
dependencies. Run from the Python repository root (`$R` is the public R repository). Intermediate
files go in `.parity_work/` (ignored by git), which keeps them for the next rebuild; every tool
that writes there creates the folder if it is missing.

1. `Rscript parity/tools/make_inputs.R $R`: the two input panels for the behaviour cases.
2. `python parity/tools/build_behaviour.py`: `fixtures/behaviour.json`.
3. Panels: capture, then build.
   - `Rscript parity/tools/capture_all.R $R .parity_work` writes `.parity_work/captured_R.json`.
   - `SF_CAPTURE_OUT=.parity_work/captured_Py.json PYTHONPATH=src:parity/tools python -m pytest -p capture_plugin --ignore=tests/test_parity_panels.py --ignore=tests/test_parity_behaviour.py --ignore=tests/test_parity_cases.py`
     (both captures skip the parity tests themselves, which only replay the fixtures; property-based
     tests draw fixed examples, so captures repeat exactly)
   - `PYTHONPATH=src python parity/tools/build_fixtures.py .parity_work/captured_R.json .parity_work/captured_Py.json $R`
4. Calls: record (with the fidelity check), merge, replay in both languages, build.
   - `Rscript parity/tools/record_calls.R $R .parity_work/calls_R.json`
   - `SF_RECORD_OUT=.parity_work/calls_Py.json PYTHONPATH=src:parity/tools python -m pytest -p record_plugin --ignore=tests/test_parity_panels.py --ignore=tests/test_parity_behaviour.py --ignore=tests/test_parity_cases.py`
   - `python parity/tools/make_extra_calls.py` (hand-written calls reaching paths no test call does)
   - `python parity/tools/build_cases.py .parity_work/calls_R.json .parity_work/calls_Py.json .parity_work/cases.json.gz parity/tools/inputs/extra_calls.json`
   - `Rscript parity/tools/run_cases.R $R .parity_work/cases.json.gz .parity_work/out_R.json`
   - `PYTHONPATH=src python parity/tools/run_cases.py .parity_work/cases.json.gz .parity_work/out_py.json`
   - `PYTHONPATH=src python parity/tools/build_case_fixture.py .parity_work/cases.json.gz .parity_work/out_R.json .parity_work/out_py.json`
     (add `--refresh-slow` when it asks for a tier move; see Tiers). The baseline is the fixture
     committed at git HEAD (`--baseline=<file>` chooses another), so repeated builds are all
     compared with the same committed state. The build clears the previous run's
     `target_changes.json` and `to_accept.txt` (except an accept file passed with `--accept-file`;
     it refuses to start when `to_accept.txt` holds accepted lines but is not passed), writes the changes against the baseline to
     `.parity_work/target_changes.json`, and writes no fixture until its checks pass: it stops if
     the fixtures would mix build environments, and on every change that needs acceptance (step 3
     of "After a package fix" below; a dropped case is one).
   - Optional: `PYTHONPATH=src python parity/tools/diff_cases.py .parity_work/cases.json.gz .parity_work/out_R.json .parity_work/out_py.json`
     prints the differences by component.
4b. 3b primitives (8.7.5; needs the pinned NumPy): `python parity/tools/make_primitive_cases.py
   parity/fixtures/primitives.json`, then `python parity/tools/make_inline_tests.py . $R [<R dev repo>]`
   (writes both packages' never-skipping inline tests).
5. `python parity/tools/sync.py $R [<R dev repo>]`: regenerates `MANIFEST.md5`, copies the folder into
   both R repositories and compares every file's contents, and copies the R parity test files
   (`tests/testthat/test-parity-*.R`, whose source is the public R repository) into the mirror.
   Every target must be a git checkout. The R dev mirror is the maintainer's private development copy of
   the R package (the public repository without `.github`); contributors pass only `$R`. Never edit
   `parity/` in an R repository; edit it here and sync.
6. Run both full test suites.
7. Commit `.gitattributes` (`parity/** -text`) no later than `parity/` in every repository: without
   it, Windows checkouts convert line endings and the manifest test fails. Push both repositories;
   the cross-repository check is advisory on push (one repository is always pushed first) and
   enforced by the weekly and manual runs.

**After a package fix (the usual case).** A fix that changes one language's package but no test
needs only that language's replay and the build, in this order:
1. Replay that language: its `run_cases` line from step 4, writing over its own outcomes file in
   `.parity_work/`. For a Python fix, add `--reuse-release=.parity_work/out_py.json`: the
   release-tier outcomes are copied from the previous replay (matched by case key, and refused if
   that file's `.keys` is stale) instead of rerun, saving about 20 of its 25 minutes; the old file is
   read before it is overwritten. Do not reuse them when the fix touches `mcs`, `mcs_size`,
   `pivot_agreement`, `exchangeable_benchmark` or the size and count checks (E16, E19): the
   release-tier cases are those calls. Replay them in full before a release.
2. If the fix meets a behaviour check, remove that language from the check's `known_failing` in
   `build_behaviour.py` and rerun step 2 (the behaviour test fails until then).
3. `build_case_fixture.py` as in step 4. The fix's known failures become "fixed" (the test asks
   for exactly this rebuild). A fixed known failure needs nothing more. Every other change against
   the baseline stops the build until it is accepted: a moved target, or a known failure that is
   "new", "broader" (fails in a component it did not fail in before) or "changed", in either
   language; a large case whose state differs from the digest the baseline recorded; a case
   dropped from the build; and an added case that fails (a recorder change that alters a call's
   arguments shows as one dropped case, plus one added case if the new call fails) -- a narrowed failure and a regression
   elsewhere look alike in a key, so each is read, not judged automatically. A stopped build has written the details of every change to
   `.parity_work/target_changes.json` (dropped cases and added cases that fail included) and the list to
   `.parity_work/to_accept.txt`: one line per change, naming the case (by case key), what changed and
   a hash of its new state (a dropped case has none), with the case id, function and kind of change
   as a comment, so a line accepts exactly that change and never a later one on the same case.
   Accepting is opt-in: every change not yet accepted is written as a comment starting `#NEW `. Read
   each change; it should belong to the item being fixed (its failures narrow, or a target moves as
   "Which targets may move" says). To accept one, delete its `#NEW ` prefix; leave the others
   commented and fix those changes. Then rerun the same command (keeping `--refresh-slow` or any other
   flag you used) with `--accept-file=.parity_work/to_accept.txt` added; a build run without it
   refuses to start while the file holds accepted lines. A build that stops for acceptance rewrites
   the file (lines accepted in it stay so; every other change is listed again as `#NEW `); a build
   that writes the fixture removes `.parity_work/to_accept.txt`; one that stops on another check keeps
   it when it was passed with `--accept-file` (a file never passed is cleared at the next start, unless
   it holds accepted lines, which makes the build refuse to start). `--accept-all` accepts every change, for a deliberate wholesale change
   such as a contract decision, after reading `target_changes.json`.
4. Steps 5 and 6.

This path needs the `.parity_work/` files from an earlier full rebuild on the same machine; on a
fresh clone, run step 4 in full first. Commit the fixture before a series of fixes: the build
compares with the fixture committed at HEAD, so within a series each report is cumulative (and a
change accepted in an earlier build needs accepting again); only when no
fixture is committed does it fall back to the working-tree file, with a warning. The large cases are
never committed; the committed fixture records each one's key and a digest of its target and known
failures (`large_keys`), and each is compared in full with the local `fixtures/large/` file where
that file, or the archive of earlier states every build adds to (`fixtures/large/by_digest/`),
holds it in exactly the recorded state. Any other large case (e.g. on a fresh clone, before a full
rebuild) has only its recorded digest; the build warns, naming it, and if its new state's digest
differs the change needs acceptance. Its entry in `target_changes.json` then shows only the new
state, so judge it from that and the item being fixed.

Two items are stubbed in the replay until they land, and the stubs step aside on their own:
`summary()`/`as.data.frame()` call Python's `LossPanel.summary()`/`LossPanel.to_frame()` as soon as
they exist (A3; `sf_cases.call`), and `loss_panel_from_forecasts()` calls R's function as soon as it
exists (G1; `sf_run_values`). Their cases then show "fixed"; for G1 the target becomes R's outcome
(`contract_target` keys G1 on the stub's message), so those targets move as part of that fix. Re-record (step 4 from the top) when tests were added or
changed; recapture the panels (step 3) when a non-random statistic changed. New hand-written calls
go at the end of `make_extra_calls.py`, so earlier case ids do not move.

**Which targets may move.** A target is R's outcome, except the contract targets: cases whose
`target_from` names G1, E20, or E16 without a size parameter copy Python's outcome, and E16 and E19
cases with a size or count parameter have a fixed refusal. So after a Python fix, only targets
copied from Python's outcome may move, and only where the fix changes that function's outcome;
after an R fix, only the cases of the item being fixed move. Any other moved target is a regression
or an unintended change in R: find out which before committing. Where the target did not move, a
known failure that is new, broader or changed is a regression in the language just changed. Where
the target moved, a new failure can appear in either language and be intended -- e.g. after R's E20
or G1 fix R's outcome becomes the target, and Python, unchanged, must now match it. Accept such a
change only if the item being fixed intends it (step 3 above).

## 7. Decisions (2026-11-19)

1. **G2:** R gets the same command-line `compare` (consistency between languages).
2. **Versions:** both packages release as 1.1.0. No interim Python release.
3. **Order:** combine all test cases into the shared suite (step 2) before changing either package.

## 8. Summation rule (B1, B2, B5, B7) and magnitude caps (E21): specification

Status: approved after nine Step 0 review rounds (2026-11-19/20, last round READY). Implementation follows: 3a, then 3b.

**Order:** E21 (uniform magnitude caps) is the first change of step 3 (3a, section 4), before the
summation change (3b). With every loss in
[-1e100, 1e100] and every weight in [0, 1e100] (not all zero):
- every contribution and product is finite (at most about 2e200);
- no sum, square or variance below can overflow;
- the overflow and non-finite rules in 8.1 become defence in depth, not a reachable path.

### 8.1 The primitives (identical meaning in both languages)

- **S(x), the exact sum.** On the plain path (below the rescale trigger) it is the correctly
  rounded (round-half-even) value of the exact real sum of the doubles `x`. On the rescaled path
  it is the correctly rounded sum of the scaled elements, times 2^64.
  - Either way the result is unique, so any correct implementation returns the same bits.
  - Python: `math.fsum`, called only on finite input below the rescale trigger (below). Amended by
    8.7.1: for n >= 256, the same extraction algorithm as R (same bits; on macOS arm64 faster than
    `math.fsum` from about n = 500-800, depending on the data, and slower below).
  - R: a new pure-R `.fsum()`, vectorised, with no compiled code and no new dependency:
    - repeat Rump-Ogita-Oishi ExtractVector on the remainder vector until it is all zero. Use
      sigma = 2^M * 2^ceil(log2(max|p|)), with M = ceil(log2(n + 2)) exactly (the trigger's a);
    - in each pass, `sum(q)` is exact by construction (so the rule that `sum()` sees only values
      whose double sum is exact holds by proof);
    - combine the pass totals (2-4 on typical data; msum accepts any number) with CPython's
      msum, including its half-even correction;
    - exponents (ceil(log2)) are computed exactly, with checks at powers of two.

    AccSum is NOT acceptable: it is only faithful (either neighbour of the true sum), so it does not
    match `fsum`. The algorithm replaces today's sorted Neumaier `.fsum`, which also silently drops
    NA through `sort()`. The Step 0 review's prototype matched `math.fsum` byte for byte on 6,000
    adversarial cases (heavy cancellation, exponents across +-1e300, half-ulp ties, subnormals,
    +-0).
  - Speed gates (superseded by the pinned gates of 8.7.6; kept for the record):
    - R's `.fsum` is no slower than today's `.fsum` at n = 200 and n = 60,000 on typical data (the
      prototype is 4-8 times faster);
    - R `winner_stability` at its default settings (K = 5, T = 200) is at most 2 times today's time
      (the prototype: 1.55 times).

    Worst case, documented: data whose exponents span the full range needs about
    2098 / (52 - log2 n) passes, so it is slower.
  - R's version is proven against Python's `math.fsum` and exact rational arithmetic.
- **Non-finite input** is handled before any summing, in this order:
  - R: any NA (not NaN) gives NA_real_.
  - Any NaN gives NaN.
  - +Inf together with -Inf gives NaN.
  - Otherwise any infinity gives that infinity.

  Python never passes a non-finite value to `math.fsum`.
- **Empty input** gives +0.0; this is decided before the trigger is computed. **A zero result is
  always +0.0**, as `math.fsum` gives (R implements the same).
- **NA:** NA never reaches S (losses and weights are validated, and E21 refuses NA). If it did, R
  would give NA_real_, which the harness stores as missing, unlike Python's NaN, so it would show
  as a parity failure.
- **Overflow (the rescale trigger).** This is defence in depth: it is unreachable under E21. The
  decision depends only on the input, never on where an implementation overflows:
  - With n elements and m = max|x_i|, use the rescaled path, S(x) = S(x * 2^-64) * 2^64, when
    a + b > 1022, computed in integers:
    - a = ceil(log2(n + 2)), which in Python is `(n + 1).bit_length()`;
    - b = ceil(log2(m)), from `math.frexp(m)` = (f, e): b = e - 1 if f == 0.5, else e. R computes
      the same values exactly.
    - m = 0 takes the plain path.

    On the plain path R's extraction sigma (at most 2^1022) cannot overflow and `math.fsum` cannot
    raise. Never form 2^1024 as a float.
  - Both factors are the exact double constants 2^-64 and 2^64; never use `ldexp`.
  - Elements below 2^-958 in magnitude may lose bits in the rescaling. The rule is identical in
    both languages, so the result is still identical.
  - The result is ±Inf when the rescaled sum times 2^64 overflows.
  - Python must not use fsum's OverflowError as the trigger.
  - The rule applies to every use of S. Today, raw entry points (`pooled_winner`, the resolution
    functions, `surprise_concentration`, `breakdown_number`) accept losses above 1e100, and Python
    caps weights only inside the resolution functions. E21 closes both.
- **Squares** are computed as `d * d` in every language. Never use Python float `**`, `math.pow`
  or `pow()`: on this platform they call libm `pow` and differ from `d * d` in the last bit for
  about 0.1% of doubles. numpy's `a**2` and R's `x^2` are `x*x`, but use `d * d` for clarity.
- **Banned built-ins** at every 8.2 site, so two careful implementers cannot diverge:
  - R: `sum`, `mean`, `weighted.mean`, `var`, `sd`, `median`, `colMeans`, `rowSums`, `cumsum`,
    `%*%`, `crossprod`;
  - Python: built-in `sum` (compensated since 3.12, not exact), `np.sum`, `np.mean`, `np.average`,
    `np.var`, `np.dot`, `np.median`, float `**`.

  Integer counts of booleans are exempt.
- **Median:** sort ascending. Odd n gives the middle element. Even n gives
  (x[h] + x[h+1]) / 2 in double, with x[h] and x[h+1] the two middle elements. (R's
  `stats::median` calls `mean()`, whose correction pass differs from (a + b) / 2 in the last bit
  for about a quarter of pairs of unequal magnitude.)
- **Floors keep today's grouping, evaluated left to right as Python writes them:**
  - tie floors in `pooled_winner` and `_binding_rival`: `(FLOOR * (|a| + |b|)) / 2.0` (R's
    `pooled_winner` writes `FLOOR * ((|a| + |b|) / 2)`, which differs for subnormal products, and
    changes to match);
  - `_is_degenerate_pair`: `FLOOR * (s * wscale)`, through `_pair_scale`;
  - `breakdown_number`: `((FLOOR * scale) * T) * wscale` and `(FLOOR * scale) * wscale`;
  - B7: `((floor * scale) * T) * mean(w)`.
- **Mean:** mean(x) = S(x) / n, for n >= 1. Callers handle n = 0 as today.
- **Weighted mean:** wmean(x, w) = S(x * w) / S(w), with the elementwise products in IEEE double.
  - Callers guarantee S(w) > 0 (validated: weights are non-negative and not all zero).
  - Zero weights are kept: their product is ±0, so only the sign of a zero term can differ from
    R's `weighted.mean`, which drops them. That cannot change S.
  - Products that underflow lose precision identically in both languages; this is documented, not
    corrected.
- **Sample variance (corrected two-pass):** with d = x - m and m = mean(x):
  - if S(d * d) = +Inf, var(x) = +Inf (unreachable under E21);
  - otherwise var(x) = max(0, S(d * d) - (S(d) * S(d)) / n) / (n - 1).

  For finite x, S(d * d) is never NaN or -Inf, so this covers every case. The +Inf rule exists
  because Python's `max(0, nan)` is 0 while R's is NaN.

  Known limitation, the same in both languages: with |d| below about 1.5e-162, d * d underflows,
  so var, the SE and the MDE come out 0. Likewise, with losses below about 1e-208 the
  contributions c (and products x * w) can underflow to 0, so M = 0 and k* = 0. Such losses are
  outside any real use, and the results are identical in both languages.
  - A constant vector gives exactly 0, which the documented "zero-variance panel gives SE = 0, so
    MDE = 0" relies on.
  - Callers guarantee n >= 2 (`_weighted_se` refuses T < 2).
  - sd(x) = sqrt(var(x)).
- **The pairwise contributions** are c = w * (lb - la), elementwise. If any c_i is non-finite
  (unreachable under E21), every pairwise function refuses with one shared message. M = S(c) is the
  pairwise margin for k*, the degeneracy test and concentration.
- **The edge and the MCB point keep today's definitions** (computed with the exact means):
  - `observed_edge = (mean_rival - mean_champ) / _scale(mean_champ)`;
  - the MCB point = S(c) / S(w), today's weighted mean of the differences.

  The champion and rival keep being chosen by comparing exact-sum means (S1, S3). Known
  limitation, the same in both languages (and present today): near ties, or on panels with large
  mixed-sign losses whose means cancel to near zero, `observed_edge` (a difference of two rounded
  means) can disagree in sign with M and the MCB point. On the extreme panels the reported champion
  can even lose on the exact margin, so k* = 0 ("no strict winner") is reported for it. B8 (8.5) is
  the separate item that would remove it.
- **The k\* remainder (B1).** With c sorted by decreasing value (stably, ties to the earliest
  period), let P be the number of positive c and R_j = S(c without its first j elements) for
  j = 1..P. R_j is non-increasing in j: the exact values strictly decrease, and rounding is
  monotone.
  - M > 0 implies P >= 1 (the early exit handles M <= 0).
  - k* is the smallest j in 1..P with R_j <= tau, where tau = ((FLOOR * scale) * T) * wscale as
    today. Such a j always exists, since R_P <= 0 <= tau.
  - It is found by binary search: about log2(P) exact sums, the same in both languages.
  - The removed periods are the first k* in that order.
  - This equals today's loop's intent, with every remainder exact instead of accumulated by
    rounded subtraction.

### 8.2 Sites (non-random code paths, plus one deterministic input to a seeded procedure)

| ID | Python | R | Today | After |
|---|---|---|---|---|
| S1 | `pooled_winner` (fragility.py) | `pooled_winner` (fragility.R) | `np.average` / `weighted.mean` | wmean; tie floor as in 8.1 |
| S2 | `report` model means (report.py) | `report()` body, model means (report.R; they sort the LEADERBOARD and print as mean=) | same | wmean |
| S3 | `_binding_rival` means (resolution.py) | `.binding_rival` (resolution.R) | same | wmean; tie floor as in 8.1 |
| S4 | `_edge_components`: mean_champ, mean_rival; `resolution_report`: observed_edge (resolution.py, near line 478) | `.edge_components`; `resolution_report` (resolution.R, near line 340; R's `_scale` is `.res_scale`) | wmeans; (mean_rival - mean_champ) / _scale | wmeans; same formula |
| S5 | `mcb_bound` point; the "bit-for-bit" rationale comment (resolution.py, near lines 372-375) | `mcb_bound` point; the rationale comment (resolution.R, near lines 203-204); the caveat "can be slightly smaller than observed_edge" (resolution.R, near 186-187; man/mcb_bound.Rd) | `np.average(diff)` / `weighted.mean(diff)` | S(c) / S(w); the caveat stays true and stays; the "bit-for-bit" rationale comments are rewritten (the point is no longer computed as `np.average`/`weighted.mean`) |
| S6 | `selection_regret` result | `selection_regret` result | `np.average` / `weighted.mean` | wmean |
| S7 | (A3: `LossPanel.summary` mean_loss, when added) | `summary.loss_panel` mean_loss | `weighted.mean` | wmean |
| S8 | `breakdown_number`: margin M | `breakdown_number`: M | `c.sum()` / Neumaier `.fsum` | S(c) |
| S9 | `breakdown_number`: running remainder | same | naive subtraction / Neumaier | exact remainders, binary search (8.1) |
| S10 | `_is_degenerate_pair`: M | `.is_degenerate_pair` | `c.sum()` / `.fsum` | S(c) |
| S11 | `fragility`: M and each `_Mm` (concentration) | `fragility`: M, Mm | `c.sum()` / `.fsum` | S(c) |
| S12 | `_champ_opp_contributions`: M (opponent tie-break; B2) | `.champ_opp_contributions` | `math.fsum` / Neumaier | S(c) |
| S13 | `concentration_share`: denom = S(abs(c)); scale = mean(abs(la) + abs(lb)) / 2; **floor gains `* mean(w)` (B7)** | same | `np.sum`, `np.mean` / `sum`, `mean` | S, mean |
| S14 | `_pair_scale`: (mean(abs(la)) + mean(abs(lb))) / 2 * mean(w) | `.pair_scale` | `np.mean` / `mean` | mean |
| S15 | `breakdown_number`: scale, wscale | same | `np.mean` / `mean` | mean |
| S16 | `_loss_scale` (no caller) | `.loss_scale` (no caller) | -- | deleted in both (dead code) |
| S17 | `_effective_n`: (S(w) * S(w)) / S(w * w) | `.effective_n` | `np.sum(w) ** 2` / `sum(w)^2` | S, products |
| S18 | `_weighted_se`: var(diff) | `.weighted_se` | `np.var(ddof=1)` / `var` | var (8.1) |
| S19 | `surprise_concentration`: b = median(d) (8.1); tot = S(s); eff = (S(u) * S(u)) / S(u * u), with u = s / max(s), which cannot underflow to 0/0; the tot = 0 fallback is the count as a double | same | `np.median`, `.sum()`, `tot ** 2` / `stats::median`, `sum`, `tot^2` | median, S, products |
| S20 | `_churn_base_rate`: mean_w (deterministic weight of the added period in a seeded procedure) | `.churn_base_rate` | `np.mean` / `mean` | mean |
| S21 | (D-item: when Python adds the weight-volatility warning) | `resolution_report`: cv_w = sd(w)/mean(w), resid2 | `sd`, `mean`; `cor` | sd, mean (8.1); `cor` is specified with that D item |

**B7** (new item, both languages): `concentration_share`'s degeneracy floor lacked the
weight-scale factor every other floor has. A clear panel gave 0.119 at w = 1 but None at
w = 1e-12; this is the same bug fixed elsewhere on 2026-08-26. The floor becomes
`floor * scale * T * mean(w)`, evaluated in that order (as in `breakdown_number`). The floor
constant is `_DEGENERATE_FLOOR` in Python and `.DEGENERATE_FLOOR_PIVOT` in R.

**Not changed, and why:**
- **Exact already:** counts of booleans (wins, ties, `sum(is_new)`, `sum(wv > 0)`) are exact integer
  sums.
- **Order statistics:** percentiles appear only in `exchangeable_benchmark` (phase 4). The one
  non-random median (`surprise_concentration`) is defined in 8.1 (S19).
- **The bootstrap and MCS engine (phase 4, section 5):** Python `mcs.py`, `identify.py` (`col_scale`,
  which sets about 1e-13 jitter), `exchangeable_benchmark`; R `mcs.R`, `identify.R` (which hands the
  work to the MCS package).
- **`from_forecasts()` group means** (the loss mean and the weight mean, panel.py): a Python-only
  feature until R adds G1. Then both languages use mean (8.1) for them.
- **S21's `cor`:** specified with its D item, so 8.3's "identical to the last bit" excludes it
  until then.

### 8.3 What changes in the fixtures

- **B5, B1 and B2 known failures** become "fixed".
- **The pending tolerances go** (the full list below). These are also removed: the `pending`
  argument and branch of the compare functions (`sf_parity.py`; `sf_parity.R`), and the fixture's
  `pending_tol` and `known_pending` keys (`build_fixtures.py`).
  - Python: `PENDING_TOL`, `relax` and `pending_item` are removed from `sf_parity.py`.
  - R: `sf_parity_pending_tol`, `sf_parity_relax` and `sf_parity_pending_item` are removed from
    `sf_parity.R`.
  - `KNOWN_PENDING`, and the pending branch of `build_fixtures.py`, are removed.
  - The panels' `pending` fields are removed from the fixture.
- **Not bit-identical, by design:**
  - The t and normal critical values (Python `scipy.stats.t.ppf` / `norm.ppf`, R `stats::qt` /
    `qnorm`) differ in their last bits, so `mde`, `significance_boundary` and `mcb_bound` are
    compared at 1e-12 relative (as the panels test already does), not bit for bit.
  - `resolved = observed_edge >= boundary` can therefore differ between the languages when the two
    values are within a few ulps. That is a documented allowed difference.
  - S21's `cor` is also excluded until its D item.
  - Every other non-random number is compared at 1e-12, and is identical to the last bit.
- **Moved targets:** targets may move in BOTH languages' outcomes and in R's own targets, wherever
  a decision sits on a boundary:
  - the tie floors in `pooled_winner` and `_binding_rival`;
  - the degeneracy and k* floors;
  - `resolved = observed_edge >= boundary`;
  - the report's "no edge exists" branch;
  - the LEADERBOARD order;
  - B7's floor.

  Each moved target is read and accepted explicitly (section 6). The check: the new decision is the
  one section 8's formulas give, computed with the computed threshold.
- **Seeded outputs** that call `pooled_winner` internally (`winner_stability`,
  `exchangeable_benchmark`, `pivot_agreement`, `_churn_base_rate`) may move in both languages too.
  They are compared with the same acceptance.

### 8.4 E21 (step 3a): uniform magnitude caps

Implemented 2026-11-20 (E21 row: met). "Before E21" below describes the code as it was.

- **One weight helper per language,** given the RAW weights before any coercion:
  - Python `_validate_weights` (panel.py); R `.validate_weights` (panel.R).
  - Callers: the weight block of `_validate_losses` / `.validate_losses`, both languages'
    `breakdown_number` (before E21 each coerced `w` first), and the MCS weight checks
    (`_validate_mcs_weights`, identify.py; `.validate_mcs_weights2`, identify.R), which before E21
    checked only uniformity. The MCS checks call it immediately after the frame is built
    (`_to_frame` / `.to_matrix_sorted`), with T = its number of rows, before the uniformity test.
    That moves these weight errors after the reps, block and seed checks; the moved errors are
    moved targets. (Python has no worded seed check yet; until batch 2 adds it, an invalid seed
    together with invalid weights gives the weight error in Python and the seed error in R.)
  - `breakdown_number`, in both languages, in this order:
    1. its own three-way length check on the raw sizes (`np.size` / `length`);
    2. the weight helper, with T = len(la);
    3. the combined finiteness check on `la` and `lb` (unchanged);
    4. the loss helper (magnitude only) on `la`, then on `lb`.
  - Check order inside the helper: type, (Python) 1-D shape, length, finite, non-negative, not all
    zero, then the caps last
    (as panel.R did before E21). "Type" means: the weights convert to a numeric vector (Python also
    words an int beyond float range). Python refuses a scalar or a 2-D array with a worded message;
    R reads a matrix as a vector. That shape difference, and which element types are refused
    (logical, numeric strings), belong to E6/E17, not E21.
- **Weight rule in the shared helper:** every weight is finite and non-negative, not all are zero,
  and each is at most 1e100 (R's `.validate_losses` already applied this before E21). No subset or
  resample can break the cap, so internal calls on resampled or truncated weights (bootstrap,
  subsamples, `compare`'s loops, leave-one-out folds) need no special path. A COMPUTED weight can:
  `compare`'s churn base rate adds a period weighted by mean(w), and `np.mean` of T copies of 1e100
  rounds one ulp above the cap for many T. Both languages clamp that weight to max(w), which only
  corrects rounding (a true mean equals max(w) only when all weights are equal). The clamp stays
  when S20 makes the mean exact in 3b. Python's `LossPanel.from_forecasts` averages rows per period
  (losses and a weights column) and had the same problem with pandas' mean (e.g. 463 rows of 1e100);
  each period's mean is clamped to the range of its rows. R has no `from_forecasts` yet (G1); its
  port must do the same. Known limitation,
  unchanged by E21: an all-zero resample or truncation already raises "weights are all zero"
  partway through (e.g. `winner_stability` with weights [1, 1, 1, 0, ...]), with the same message in
  both languages.
- **The tiny-weight check stays only in `_effective_n` / `.effective_n`,** the one place it matters
  (all weights tiny gives S(w * w) = 0, so n_eff = 0/0). It relaxes from "every nonzero weight at
  least 1e-100" to "the largest weight at least 1e-100", because a bound on each weight would
  refuse legitimate weights such as exponential discounting 0.9^(T - t) over 2,200 periods. The
  review checked n_eff against exact (integer) arithmetic with underflowing squares: Python's
  relative error stays within a few units of 1e-16 (largest measured 6.8e-16, T = 1e5). R's is
  larger on arm64 macOS (up to about 3e-14 at T = 1e5, measured 2026-11-20), because R's `sum()`
  accumulates in plain doubles there; that is the summation difference B1/B5 fixes in 3b, not E21.
- **Uniformity test, made scale-free:** one shared helper per language (`_weights_are_uniform` /
  `.weights_are_uniform`) applies the test to w / max(w), comparing every element with the first
  (`np.allclose(u, u[0])`: atol 1e-8, rtol 1e-5). Before E21 the absolute tolerance of 1e-8
  called [1e-9, 5e-9] uniform. Every caller uses it:
  - Python: prop22.py, report.py, identify.py (`_validate_mcs_weights`, which before E21 called
    `np.allclose` directly), `model_confidence_set` (E1, when it adds the check), and
    resolution.py's weight-volatility warning (D3, when Python adds it);
  - R: prop22.R, report.R, identify.R, mcs.R, resolution.R. In resolution.R the test gates the
    weight-volatility warning (D3), so when that warning fires can change.
- **One loss-magnitude helper per language** (`_check_loss_magnitude` / `.check_loss_magnitude`).
  - Rule: every value finite with |x| <= 1e100; losses have no lower bound.
  - It runs after the finiteness check, inside the same per-model loop.
  - It replaces every existing magnitude check:
    - Python: panel.py (`from_losses`, and `from_forecasts`' computed losses), identify.py,
      mcs.py, and `decision_breakdown`'s own pre-check in fragility.py (deleted, so the shared
      helper runs);
    - R: panel.R, identify.R, mcs.R, and `decision_breakdown`'s pre-check in fragility.R (deleted).
  - It is also called by `_validate_losses` / `.validate_losses` and by `breakdown_number`'s
    `la`/`lb`.
- **Messages, the same text in both languages** (the literal `1e+100` / `1e-100`, as `%.0e`
  prints it):
  - loss: "loss values must not exceed 1e+100 in magnitude (<where>); a value this large is almost
    certainly a units or scaling error, and it would overflow the sums." Here <where> is
    "model 'a'", "la", "lb" or "the loss matrix" (for `mcs()`).
  - weight above the cap: "weights must not exceed 1e+100 in magnitude; only relative weights
    matter, so rescale them."
  - all weights tiny (in `_effective_n` / `.effective_n` only): "the largest weight is below
    1e-100; only relative weights matter, so rescale them."

  These replaced the five Python and four R loss wordings and the two Python and three R weight
  wordings. Batch 2 may later fold them into key-phrase targets.
- **Native tests updated in the same step,** since section 4 requires both suites to stay green:
  - Python: test_security_adversarial.py (two tests matching "exceeds"); test_stage2_resolution.py: two tests keep their structure (`from_losses`
    still accepts weights that are all 1e-200; the refusal stays in the resolution functions), and
    their expected message becomes "largest weight is below 1e-100" (it no longer contains
    "underflow" or "magnitude");
  - R: test-mcs.R and test-fragility.R (matching "exceeds"); test-pivot.R (a comment only).
  - New in both: tests/test_e21_magnitude_caps.py and tests/testthat/test-e21-magnitude-caps.R.

- **Docs that describe the old weight-cap difference** are updated: the R `README.md` (two places)
  and `NEWS.md`.
- **Docs updated in 3b:**
  - the R `README.md` and `NEWS.md` passages, and the roxygen comment on `.fsum` (R/pivot.R),
    describing the old `.fsum` limitation (B2);
  - section 6's "Pending items" paragraph, which goes with the pending tolerances;
  - the CI parity jobs on Linux and Windows (x86_64) become required, once their first run after
    3b is green (section 6, "Build environment").
- **Native tests updated in 3b:** test-pivot.R pins the old R `.fsum`'s "known limitation"
  (`.fsum(rep(c(1, 1e100, 1, -1e100), 5))` gives 0); it now asserts the exact 10 (B2). These are
  re-run and must stay green, since 40,000 simulations found no change:
  - test-fragility.R's naive-sum reference loop and adversarial k* tests;
  - test_stage3_kstar_prop22.py's `TestKStarExactness`.
- **Fixtures:** these are moved targets, each accepted explicitly (section 6):
  - new refusals in cases that returned a result (or crashed) before E21, and the new message wordings;
  - everything the scale-free uniformity test can change for non-uniform weights far below 1 in
    scale: the MCS-based outputs (`identified`/`mcs_size` refuse; `report`'s verdict, `resolution_report`'s
    `identified` and `compare`'s `old_champion_still_in_mcs` become unavailable), the Prop 2.2
    certificate text in `report`, and whether R's D3 warning fires (resolution.R).
- **Known limitation, unchanged:** `summary.loss_panel` (R) and `report()` do not re-validate a
  panel edited after it was built.

### 8.5 B8 (separate, later item): champion, rival and edge by exact pairwise margins

Not part of 3a/3b; parity-only scope, maintainer decision 2026-11-19. It is recorded here for when it
is taken up.

- **The problem.** On panels with large mixed-sign losses whose weighted means cancel to near
  zero, comparing means (rounded products w * loss at the 1e12 scale) can misorder models.
  - With exact-sum means, 2,633 of 100,000 adversarial panels are misordered.
  - Reproducible example (Python `random.seed(1)`, first hit):
    la = [489629432242.48267, -1340983125266.9048, 95874553653.81625],
    lb = [489629432242.4823, -1340983125266.9055, 95874553653.81708],
    w = [0.9726471517864672, 0.4132356471791657, 0.812575954260339].
    The means put b first (0.0 vs -2.776e-05), but the exact margin says a.
- **What a fix needs** (Step 0 rounds 5-6):
  - the correctly rounded exact value of sum w_i * (Lb_i - La_i), using error-free transforms per
    period (TwoSum of the difference, then TwoProduct with w; about 4T terms), because rounding the
    differences and products first is not exact and not transitive;
  - a deterministic tournament over the (mean, name) order;
  - one definition shared by the champion, the rival, `observed_edge`, the MCB point and the k*
    contributions;
  - a cost budget for the bootstrap loops, possibly with a certified fast path that uses the means
    when a proven error bound already separates the candidates.

### 8.6 H1 (before 3b): APPROVED 2026-11-20

Approved after seven drafts and nine review rounds (numerics, statistics, completeness/executability
lenses). The last round's only Medium finding was a wording correction about the fixtures, applied below
without a further round; it changes no code, value or test.

Drafts 1-4 were reviewed by two or three lenses each. Decisions 2026-11-20: H2 moves into 3b (8.7). H15
is NOT guarded here: a "remainder <= 0" guard declined 6-7% of true certificates on decimal data and made
Python and R disagree; the sound fix extends Proposition 2.2's bound to a nonzero remainder and needs
3b's exact sums, so H15 becomes its own item right after 3b (see H15). This step only documents H15.

**Order** (section 6's steps): the E21 hardening is committed with its rebuilt fixture first. Then the H1
code, native tests, docs and `make_extra_calls.py`; `devtools::document()`; step 3 (recapture panels:
the new test files add panels); step 4 (re-record, merge, replay, build, accept explicitly); step 5
(sync); step 6 (both full suites); step 7 (commit both repositories).

**What is wrong today.** Proposition 2.2 is proved for the unweighted k*, but `certified_tied_subset` and
`report()`'s certificate line certify the WEIGHTED decision, also for weights that pass the uniformity
test (`np.allclose(u, u[0])` on u = w / max|w|: atol 1e-8 and rtol 1e-5; R identical). On 0-4 integer
losses, among weights 1 +/- up to 1e-5 that pass the test, the weighted and unweighted k* differed in
roughly 10-27% of panels at K = 3 (T = 100 down to 5) and 10-32% at K = 5 (two independent measurements,
2026-11-20; noisy at T = 100, where few draws pass); on continuous losses
in none of several thousand. On pinned panels P1 and P2 below this changes `certified_tied_subset`'s
answer in both languages (measured; Python and R agree on every pinned value today).

- **`certified_tied_subset`** (prop22.py ~:82-127; prop22.R ~:94-120): once the uniformity test passes,
  replace the weights with `np.ones(T)` / `rep(1, T)` (not None/NULL: `breakdown_number` refuses those).
  Admission is unchanged (k = 0, or `prop22_certifies(k, T)` TRUE). Non-uniform weights are refused as
  today. Docs: the Python docstring's "fully supported ... a documented no-op" sentence (prop22.py ~:99)
  and R's roxygen `@param w` say the weights are replaced by equal weights once they pass the test.
- **`report()` certificate line.** Moves into one helper per language: `_prop22_certificate_text(L, w,
  champ, k, opp, T, disp)` (report.py) and `.prop22_certificate_text(L, w, champ, k, opp, T, disp)`
  (report.R), returning (text, certificate) with certificate TRUE/FALSE/NA (Python True/False/None). `k,
  opp` are the printed `decision_breakdown(L, w, a=champ)` result (Python tuple; R `db$k`,
  `db$binding_opponent`); `disp` is the report's own LEADERBOARD name mapping (report.py :190, report.R
  :182), so name printing stays within the known items C5/C9. Called where the certificate is built today
  (PIVOT, the "resolved" fragility read with k > 0). Branches in order (the presence check first, so the
  uniformity helper never sees None; inside `report()` w is always present):
  1. w present and not uniform: "no constraint from Proposition 2.2 (panel has non-uniform weights)", NA
     (unchanged; reachable only by calling the helper: the MCS refuses such weights first);
  2. (ku, ru) = `decision_breakdown(L, a=champ)` WITHOUT weights (`return_ties` default; Python tuple, R
     `$k`, `$binding_opponent`), computed whenever w passes the test or is absent;
  3. ku == 0: "no constraint from Proposition 2.2 (with equal weights, {disp[champ]} does not lead
     {disp[ru]}: k*=0)", NA (true both when the equal-weights leader differs and in an exact tie);
  4. (ku, ru) == (k, opp): today's three texts from `prop22_certifies(ku, T)`: TRUE "certifies
     non-significance at the 5% level (Prop. 2.2, no simulation)"; FALSE "does not certify
     non-significance at the 5% level"; NA "no constraint from Proposition 2.2 at this k*";
  5. otherwise: "for the equal-weights statistic, {disp[champ]} vs {disp[ru]} has k*={ku}: " followed by
     the branch-4 text for `prop22_certifies(ku, T)`. k* is formatted as Python `f"{ku}"` and R
     `sprintf("%d", ku)` (never `paste0`, which can print 1e+05).
  R prints its C3 note "(not a contradiction ...)" when the returned certificate is TRUE (branches 4 and 5;
  C3 stays a known difference). The printed k* line stays weighted. Comments describing the old logic
  (report.py ~:279-289, report.R ~:241-243) are updated.
- **Pinned panels** (identical in `make_extra_calls.py` and both test files; losses are integers; weights
  w_i = [1+1e-6, 1-1e-6, 1][(i + off) mod 3] for i = 0..T-1, written in the R tests as the exact hex
  0x1.000010c6f7a0bp+0 and 0x1.ffffde7210be9p-1 (and 1), and as JSON numbers in `make_extra_calls.py`,
  which jsonlite reads back identical). Values measured 2026-11-20, identical in Python and R:

  | panel | off | losses | weighted champ, k*, opp, subset | equal weights k*, ru, subset |
  |---|---|---|---|---|
  | P1 | 2 | a 4,4,3,2,3,1,1,2,4,3,2,2; b 2,2,4,0,1,2,3,2,1,0,1,0; c 3,2,1,2,2,2,2,3,0,0,3,4 | b, 3, c, [b] | 2, c, [b, c] |
  | P2 | 0 | a 3,1,4,2,1,2,4,2,0,1,4,2; b 1,4,1,1,0,4,4,1,2,1,4,4; c 0,1,4,1,1,4,1,4,3,0,0,0 | c, 3, a, [c] | 2, a, [a, b, c] |
  | P3 | 1 | a 2,3,3,0,4,4,4,1,2,2; b 0,1,0,0,2,1,0,4,0,1; c 1,2,4,0,0,1,0,0,4,1 | b, 2, c, [b, c] | 1, c, [b, c] |
  | P4 | 1 | a 3,3,0,4,4,4,4,3; b 1,4,1,2,3,3,1,2; c 2,1,1,4,1,2,0,3 | c, 2, b, [b, c] | 1, b, [b, c] |
  | P5 | 2 | a 4,4,3,3,0,3,2,0; b 1,2,3,2,3,4,3,1 (equal sums) | a, 1, b, [a, b] | 0, b, [a, b] |
  | P6 | 1 | a 4,2,3,1,4,3,4,0,0,0,2,2; b 2,0,0,2,0,2,0,1,0,1,2,2 | b, 5, a, [b] | 4, a, [b] (4 not certified at T = 12) |
  | P7 | none | a 0,0,0,0,0,0; b 1,1,1,1,1,1 | (unweighted) a, 6, b | 6, b (k* = T: NA) |

  The values were measured once by a scratch script, not asserted in test code. The tests do call
  `certified_tied_subset(L, w)` on these panels, so the recorders add those calls to `cases.json` and the
  capture hooks add P1-P6 with their weights to `panels.json` (with their weighted `pooled_winner`,
  `decision_breakdown` and k* statistics). That is harmless: on every greedy prefix of P1-P6 the remaining
  margin is at least 1e-6, far above the 1e-12 tie tolerance and any summation-order noise, and both
  languages give identical values.
- **Tests, in both languages, on exactly these inputs.** The helper returns Python `(text, certificate)`
  and R `list(text = ..., certificate = ...)` (certificate TRUE/FALSE/NA; Python True/False/None).
  `disp` in the tests is the identity mapping (Python dict, R named character vector) over the panel's
  model names; T is the panel length; k is compared as an integer in both languages (R tests pass k as
  integer literals such as 3L; branch 4's test inside the helper is `ku == k && identical(ru, opp)` in R
  and `ku == k and ru == opp` in Python); weight vectors are written as doubles (R `c(1, 2, ...)`, Python
  floats), never integer ranges.
  - branch 1: P3's losses, w = 1.0, 2.0, ..., 10.0, literal (champ, k, opp) = ("b", 1, "c");
  - branch 3: P5 with its weights and literal ("a", 1, "b");
  - branch 4, all three texts: P1-P4 with their weights and LITERALS from the table (champ = the weighted
    champ, (k, opp) = the equal-weights (ku, ru)) (TRUE text); P6 with its weights and ("b", 4, "a") (FALSE text); P7 with w = ones and ("a", 6, "b")
    (NA text);
  - branch 5: P1-P4 with their weights and the literal weighted (champ, k, opp) (TRUE text, each naming
    its ru); P6 with its weights and ("b", 5, "a") (FALSE text: "... has k*=4: does not certify ...");
  - contract 1: `certified_tied_subset(L, w) == certified_tied_subset(L)` on P1-P6 with their weights;
  - contract 2 (for ku > 0, the helper certificate is TRUE iff ru is in `certified_tied_subset(L)`): on
    P1-P4 and P6 with the branch-5 inputs above, ru taken as the table literal;
  - non-uniform weights still refused by `certified_tied_subset` (P3, w = 1..10);
  - test-prop22.R ~:37-53 (near-uniform weights 2+1e-7, Python v1.0.4 oracle) re-checked.
  New twin files tests/test_h1_certificate.py and tests/testthat/test-h1-certificate.R.
- **Shared cases** (end of `make_extra_calls.py`): `certified_tied_subset` on P1-P4 with their weights.
  Also P6. (The tests' own calls also reach the fixtures through the recorders; see above.) No existing case is expected to move (at draft 7 the committed fixture's 44
  `certified_tied_subset` and 223 `report` cases have no weights, exactly equal weights, or non-uniform
  weights, and the two uniform-unequal ones give the same subset either way; the E21 hardening adds more
  `certified_tied_subset` cases, none uniform-unequal, and the count is re-taken once it is committed); a
  case that moves anyway is accepted only against the oracle "equals the unweighted result".
- **Tests added after the confirmation review (2026-11-20),** in both languages with identical values:
  `report()` on P8 (a 4,1,0,3,5,2,3; b 4,1,1,4,5,2,4; c 3,1,2,3,6,2,5; weights [1-1e-6, 1, 1+1e-6] cycling,
  T = 7) prints "k*=3 of 7 periods (2, 3, 6) -- for the equal-weights statistic, a vs c has k*=2: certifies
  ..." (reverting `report()` to the weighted certificate passed every earlier test); branch 4 with the same
  k* but another rival; a non-identity display mapping; exactly uniform weights of 1e-310 (old [a, b], new [a]).
  After the second review: a panel whose weighted and equal-weights champions differ (a 0,3,1,0,3,4,1,1;
  b 3,1,4,1,1,3,0,0; c 4,3,4,2,2,1,0,3; weights [1-1e-6, 1, 1+1e-6] cycling: champions b / a, subset old
  [a, b], new [a, b, c]); branch 3 on P5 with the names swapped and display names A1/B1. The 1e-310 test panel
  exposed H17 (B5 scope, site S18).
- **H15 documented now,** with this sentence in `prop22_certifies`' scope note (prop22.py ~:40-52; R
  roxygen ~:13-17) and in `certified_tied_subset`'s docs: "Known limitation (H15): k* treats a margin
  below about 1e-12 of the loss level as a tie, so when per-period loss differences are that small
  relative to the losses themselves, a consistent lead can get a small k* (or k* = 0, when the whole margin
  is below that tolerance, including when the pooled winner's own tie rule names the other model) and a
  false certificate; check the raw differences in that
  regime. A fix is planned." CHANGELOG and NEWS carry the same sentence.
- **Not changed:** the MCS weight checks (identify.py:120, identify.R:50, mcs.R:270); the harness's
  `prop22_on_kstar` probe (sf_parity.py ~:85-87, sf_parity.R).
- **Docs.** CHANGELOG and NEWS (certificates on weighted panels now use equal weights, which can change
  `certified_tied_subset` and the report line; H15 limitation), `report()` docstring and roxygen (PIVOT),
  man/ regenerated, PARITY row H1 marked met and H15's status. Claims measured first.

### 8.7 Step 3b: exact sums, weight scaling and loop cores (specification, 2026-11-21)

Condensed from eight review drafts (2026-11-20/21: numerics, proofs, two dry runs from the text, test
adequacy, red team, cross-platform, statistics, users, practitioner, pathological inputs, packaging,
process, evidence, maintainability). This section is the normative text; it amends sections 3, 4, 6 and
8.1-8.4, and wins where they disagree (step 4 edits them to match). The scripts behind the numbers that set
a limit or a rule are in `parity/tools/evidence/3b/` (`INDEX.json` names each claim, its command and its
last rerun); a number below that sets a limit cites its entry (E3b-nn), and a number that is a policy
choice says so.

**Scope and decisions (2026-11-20/21).** 3b implements B1, B2, B5, B7 (exact sums), H2 (power-of-two
weight scaling; the 1e-100 refusal goes) and H5 (validate once, loop over internal cores). R's minimum
becomes R >= 4.2. The promised platforms are macOS arm64 and Linux and Windows x86_64 (64-bit SSE2 or
arm64); 32-bit x87 builds are outside the promise. Speed on data with a wide dynamic range is handled by
the certified early exit and the estimate-then-verify k\* search below (chosen for usability and adoption).

#### 8.7.1 The exact sum S(x)

On the plain path S(x) is the correctly rounded (round-half-even) value of the exact sum of the doubles x;
on the rescaled path (8.1; unreachable under E21) it is S(x * 2^-64) * 2^64, which can differ when scaling
underflows tiny elements. Either way it is unique, so
any correct implementation returns the same bits.

1. **Input checks, in this order:** empty input gives +0.0; non-finite input follows 8.1's rules (R: any NA
   gives NA; any NaN gives NaN; +Inf with -Inf gives NaN; otherwise the infinity); max|x| == 0 gives +0.0
   (max computed with `np.max(np.abs(x))` / `max(abs(x))`, never Python's built-in `max`); then the rescale
   trigger of 8.1 (a + b > 1022 sums x * 2^-64 and multiplies by 2^64).
2. **Python dispatch:** n < 256 uses `math.fsum(x.tolist())`; n >= 256 uses the extraction below. Both give
   the same bits. The private keyword `_branch=None | "fsum" | "extract"` forces a branch for tests. S never
   modifies its argument.
3. **Extraction (R at every n, Python for n >= 256).** Mx = ceil(log2(n + 2)) (Python
   `(n + 1).bit_length()`). Each pass: mu = max|p| of the remainder p; if mu == 0 the sum is finished;
   sigma = 2^(Mx + b) with b = ceil(log2 mu) from the exponent helper (8.7.2); q = (sigma + p) - sigma
   (two separately rounded operations); p = p - q; the pass total is a plain sum of q (`np.add.reduce(q)` /
   `sum(q)`), which is exact in any order and at any accumulation width. Pass totals are combined by
   CPython's `math_fsum` algorithm (Python `math.fsum`; R a full port including its half-even correction,
   with n keeping C's meaning: C's test `n > 0 && p[n-1]` is R's `n > 0 && partials[n]`), except that one
   pass total is the result and two are combined by one IEEE addition (exact: the correctly rounded sum of
   two doubles is one addition). A zero result is +0.0.
4. **Certified early exit (normative schedule).** Before a further pass, when the count of pass totals is
   1, 2, 3, 4 or a power of two, let beta = mu * 2^Mx and compute s_lo and s_hi, the correctly rounded
   values of (sum of totals) - beta and + beta: with one total t1, `t1 - beta` and `t1 + beta`; with two or
   more, msum over (totals, -beta) and (totals, +beta). If s_lo == s_hi, S = s_lo. Proof: n <= 2^Mx - 2
   gives |sum p| < beta, and rounding is monotone. The result never depends on the schedule; the speed and
   the tests do, so the schedule is part of the specification. Halving beta is unsound.
5. **Cost bound.** Without an early exit the pass count is at most 1 + floor((b0 + 1074) / (53 - Mx)),
   b0 = ceil(log2 max|x|) (39 passes at n = 60,000 for vectors bounded by 4e100). With the exit, decaying
   weights such as 0.99^(T-t) need 2 passes instead of about 25.
6. **Optional K-row form:** one extraction over a K x T matrix gives the same bits; sigma per live row, the
   trigger decided per row, rows processed in chunks of at most 2^22 elements. The per-row loop with S(u)
   computed once is the default.
7. **Assumptions:** IEEE binary64 round-to-nearest-even with gradual underflow (no flush-to-zero), no
   reassociation, fast-math, FMA or x87 extended precision, n <= 2^52 - 2. Inline tripwires check gradual
   underflow and the absence of x87 double rounding (8.7.5); the rest is assumed.

#### 8.7.2 Exponent helper, powers of two, and H2 weight scaling

- **Exponent helper** e = frexp exponent of m, for every finite m > 0 (e = 1024 for m >= 2^1023); m = 0
  stops with an internal error. Python `math.frexp(m)[1]`. R: if m >= `.p2(1023)` then 1024, else
  `e <- min(as.integer(floor(log2(m))) + 1L, 1023L)` corrected by `while (m >= .p2(e)) e <- e + 1L;
  while (m < .p2(e - 1L)) e <- e - 1L` (exact comparisons; both powers stay in the table). The ceiling exponent is b = e - 1 when m is a power of two, else e
  (in R at e = 1024: 1023 if m == 2^1023, else 1024).
- **Powers of two.** R never uses `^` for them: a table built by exact doubling and halving lives in
  `R/aaa-p2.R` (collated first; built at install), read only through `.p2(k)` (plus `.P2_1023`, 2^1023 read once
  for the exponent helper's hot path), which accepts a single whole number k in -1074..1023 and otherwise
  stops with an internal error (no coercion); Python's `_p2` refuses the same invalid values (non-whole,
  out of range, NaN, infinite, boolean, text, vectors) and uses
  `float.fromhex(f"0x1p{k}")`. The `+ 0` on zero results and R's upward correction loop are defensive: no
  input reaches them on IEEE platforms whose `log2` is monotone and exact at powers of two, so no test can tell them apart.
- **Internal errors** start with the text "selectionfragility internal error:" in both languages; Python
  raises a dedicated `RuntimeError` subclass and R a condition of class `selectionfragility_internal_error`;
  the `tryCatch` / `except ValueError` sites in `report` and `compare` re-raise it.
  Both raise it for S given None/NULL, text, complex numbers, dates or object arrays; R also refuses its
  lists, factors and data frames, while Python sums any numeric array-like (lists, tuples, pandas objects).
  Both raise it for the exponent helper given anything but one finite real m > 0 (booleans, text and vectors
  included).
- **H2 scaling.** Every weight-derived quantity uses u = w * 2^(1-e) with e from m = max|w|, so max u is in
  [1, 2) and unit weights are unchanged. One multiply when 1 - e <= 1023, else two (2^1023, then the rest).
  Every weight caller first tests max|w| > 0 and raises the existing "weights are all zero; at least one
  period must carry positive weight." Scaling is all or nothing: wmean, k\*'s contributions, tau's wscale,
  `_pair_scale`, B7's mean, the MCB point, n_eff, the binding rival, `report()`'s means, champion and
  largest-contributor vector, `_edge_components`, and R's D3 warning. Inside loops, e comes from the
  resample's own weights. `_edge_components` and `_effective_n` keep their raw-w signatures and scale
  inside; `_effective_n` keeps its 1e100 cap and loses the 1e-100 refusal. `_churn_base_rate`'s appended
  weight stays min(mean(w), max(w)) on the unscaled w.
- **Exactness.** Scaling up never rounds; scaling down rounds only weights whose scaled value falls below
  2^-1022. Results equal the unscaled ones whenever no weight, product, sum, quotient, mean or floor product
  on either side is subnormal or underflows to zero, under E21's caps (sufficient, not necessary).

#### 8.7.3 Other primitives and k\*

| Primitive | Python | R | Result |
|---|---|---|---|
| exact sum | `_xsum(x, *, _branch=None)` | `.xsum(x)` | S(x) |
| exponent | `_frexp_e(m)` | `.frexp_e(m)` | e |
| weight scaling | `_scale_weights(w)` | `.scale_weights(w)` | u |
| mean | `_xmean(x)` | `.xmean(x)` | S(x) / n (n >= 1) |
| weighted mean | `_xwmean(x, u, su)` | `.xwmean(x, u, su)` | S(x * u) / su, su = S(u) computed once per call |
| variance | `_xvar(x)` | `.xvar(x)` | 8.1's corrected two-pass rule (n >= 2) |
| median | `_xmedian(x)` | `.xmedian(x)` | stable ascending sort; even n: (x[h] + x[h+1]) / 2; zero is +0.0 |
| k\* | `_breakdown_number_core(la, lb, w)` | `.breakdown_number_core(la, lb, w)` | (k\*, removed) |

The Python primitives that call S also take `_branch` (median sums nothing). mean, var and median are called only on validated finite data.

**k\*.** c = u * (lb - la), M = S(c), scale = (mean|la| + mean|lb|) / 2, wscale = mean(u), FLOOR = 1e-12
(`_MARGIN_REL_FLOOR` / `.MARGIN_REL_FLOOR`).
- k\* = 0, nothing removed, if M <= 0 or M / T <= (FLOOR * scale) * wscale (that grouping).
- Otherwise, with c sorted by decreasing value (stable, ties to the earliest period), P the number of
  positive c and R_j = S(c without its first j elements), k\* is the smallest j in 1..P with
  R_j <= tau = ((FLOOR * scale) * T) * wscale. The removed periods are the first k\* in that order, in
  removal order, 0-based in Python and 1-based in R.
- Any search returning that j is allowed. 3b uses estimate-then-verify: est_j = the rounded suffix sums of
  the sorted c with est_T = 0 (Python `np.append(np.cumsum(cs[::-1])[::-1], 0.0)`, index j; R
  `c(rev(cumsum(rev(cs))), 0)`, index j + 1); j0 = the smallest j in 1..P with est_j <= tau (P if none);
  evaluate R_j0 exactly; gallop down (hi = j0; cand = max(1, hi - step), step doubling, until some
  R_cand > tau or hi = 1) or up (lo = j0 + 1; cand = min(P, lo + step - 1), step doubling, until some
  R_cand <= tau); then bisect the bracket. Every probe lies in 1..P; est never enters a result.
- One search function serves both `_breakdown_number_core` and `_decision_breakdown_core`.

#### 8.7.4 Cores and loops (H5)

Each public function validates and coerces once, then calls a core; loops call cores. Cores take a mapping
of unique model names to float arrays of equal length T >= 1 and w as a float array (ones for None/NULL),
do no type, length, finiteness or cap checks, and do test max|w| > 0.

- `_pooled_winner_core(L, w)`; `_breakdown_number_core(la, lb, w)`; `_decision_breakdown_core(L, w, a)`,
  which always returns (k, binding opponent, removed, ties) and computes u, mean(u) and the champion's
  mean|la| once; `_champ_opp_contributions_core(L, w)`, which returns (champ, opp, c) with c in u and calls
  only cores. R names are the same with a leading dot. Python cores live in fragility.py (the
  contributions core in pivot.py); compare.py and resolution.py import `_pooled_winner_core` by name.
- Loops that call a core per iteration: `winner_stability` (bootstrap), `pivot_agreement` (subsamples),
  `_churn_base_rate` (permutations), `decision_breakdown` and `certified_tied_subset` (opponents),
  `selection_regret` (leave-one-out). `exchangeable_benchmark`, `report`, `resolution_report` and the MCS
  code are not loops over validating calls.
- Unchanged behaviour: a resample with only zero-weight periods still raises "weights are all zero..."
  mid-loop (H18); Python `selection_regret` still stops mid-loop where R refuses at entry (F-2).

#### 8.7.5 Tests that 3b adds

- **Shared primitives fixture** `parity/fixtures/primitives.json`, written by
  `parity/tools/make_primitive_cases.py`, which carries its own reference implementation of every
  primitive (Fraction for S; 8.1's formulas in IEEE double for the rest), never the package's.
  `{"format", "seed", "records"}`, one record per line, each `{"kind", "family", "inputs", "expected"}`,
  doubles as Python `float.hex()` strings, removed periods 0-based. Kinds: sum, frexp_e, pow2 (every k
  from -1074 to 1023), scale_weights (including the two-multiply case), mean, var, median, wmean, kstar;
  keys (inputs -> expected): sum x -> s; mean, var, median x -> v; wmean x, w -> v; frexp_e m -> e;
  pow2 k -> p; scale_weights w -> u; kstar la, lb, w -> k, removed. Families cover the non-finite inputs
  the file can encode (NaN, +-Inf; R's NA-before-NaN rule is tested inline), lengths around 256 and around powers of two, cancellation, the full exponent range
  (including max >= 2^1023), half-ulp and three-term ties, same-sign near-max vectors, subnormals, signed
  zeros, the rescale trigger and its exact boundary (appended last), decaying-weight products, the
  certified-exit families (planted midpoints;
  same-sign remainders [big, v x (n - 1)] at n = 2^Mx - 2 with big a multiple of the first pass's grid and v
  that multiple plus r, ulp(t1) / (2(n - 1)) < r < ulp(t1) / 2^Mx (t1 the first pass total); 1, 2, 3, 7 and 15 cancelling
  pairs at least 53 bits apart prepended so a wrong beta fails at counts 2, 3, 4, 8 and 16), and k\*
  boundary records (R_j == tau, both tau groupings, rounded subtraction, ties incl. T >= 17, the k\* early
  exit at exact equality, H2 underflow, and est-versus-exact straddles). Under 15,000,000 bytes.
- **Mutant check.** The generator refuses to write unless each mutant fails on at least 10 records:
  sigma exponent one too small; b = e - 1 for non-powers; msum without half-even; one pass then
  `math.fsum([t1, np.add.reduce(rest)])`; pass totals combined by plain left-to-right addition; median
  without +0.0; `R_j < tau`; each tau regrouping; rounded subtraction from M; no k\* early exit; est
  unverified; j0 accepted without checking j0 - 1; [0.5, 1) scaling; no H2 scaling; wscale from raw w;
  beta * 2^-8 and beta / 2 at every check, at one count only (1, 2, 3, 4, 8, 16), and in the msum branch
  only; and the same with the first check at 2 totals.
- **Native tests** (`tests/test_primitives.py`, `tests/testthat/test-primitives.R`; both skip when the file
  is absent; Python runs every record with both S branches forced and with the default dispatch) compare
  bit for bit (a NaN only needs to be NaN): Python by hex string, R by
  `identical(x, as.numeric(hex), num.eq = FALSE)`
  (never `%a` strings across languages, never typed decimals; R 4.6.2 on macOS arm64 (long double = double) reads
  `0x1pK` for K <= -1024 as 0 (evidence E3b-04), so subnormals are written in Python's `0x0.<13 hex digits>p-1022`
  form). Every kstar record also runs through `_decision_breakdown_core`.
- **Inline tests that never skip** (`test_xsum_inline.py`, `test-xsum-inline.R`, written by
  `parity/tools/make_inline_tests.py`): 90 records from the file (33 sum, 3 sum with pass counts from the
  reference model, 6 frexp_e including 0x1.fffffffffffffp+1022, 2^1023 and DBL_MAX, 9 pow2, and 30 of
  step 2: 8 mean, 8 var, 8 median, 5 wmean, 1 scale_weights, and 9 kstar, one per family, run through both
  cores), asserted to appear in the file when it is present; hand-written checks of
  `.xsum(c(2^1023, 10, -2^1023)) == 10`, DBL_MAX, overflow to Inf, the signs of infinities, the rescale
  trigger's boundary (a + ceil_log2(m) = 1022), Mx at a power-of-two length, the pass counter's reset, R's
  NA/NaN order, the downward side of the early-exit bracket, the exponent helper's downward correction (R),
  `.p2` / `_p2`, S and the exponent helper refusing bad input (the internal error's class and text), the
  counter on all-zero and non-finite input, R's `.msum` last partial, and (Python) the branch dispatch, an
  unknown `_branch` on every path and the unmodified argument; for step 2, all-zero weights refused, unit
  weights unchanged, a constant vector's variance exactly 0, variance overflowing to +Inf, the median of -0
  and 0 being +0, an odd-length median, non-finite weights refused, a caller's strict NumPy error settings
  changing nothing, and reference-checked values that pin max|w| (not max w), the caller's su, the
  S(d)^2 term, the exact mean inside the variance, and the median's (a + b) / 2; plus two
  run-time tripwires: flush-to-zero (`.p2(-1060) * 0.5 > 0`; in Python built with `float.fromhex` after
  importing the package, as a float and in a NumPy array) and x87 double rounding
  (`1 + (0x1p-53 + 0x1p-105) == 1 + 0x1p-52`).
- **Pass-count tests** (both languages; private counters `_XSUM_PASSES` read as a module attribute and
  `.xsum_state$passes`, counting the pass totals of the last outside call: the inner call on the rescaled path counts; 0 for the
  `math.fsum` branch and for empty, all-zero or non-finite input): G5's m1 * w takes exactly 2;
  [1.0] + (n - 1) x 2^-100 takes exactly 1 at n = 12 (Python with `_branch="extract"`), 300 and 60,000; the same with p cancelling pads
  prepended takes exactly p + 1 for p = 2, 3 and 7. No test asserts j0 or the number of exact sums in the k\* search (est differs
  by platform; G5's `decision_breakdown` limit guards the speed).
- **Exact panel comparison.** `sf_parity.compare` / `sf_parity_compare` gain `exact = TRUE`: numbers compare
  by `==` with NaN matching NaN (zeros of either sign match), all other rules unchanged (scalar = one-element
  list, "NaN"/"Inf" strings, error against value, missing is not null, booleans only equal booleans).
  Excluded (1e-12): `mde`, `significance_boundary`, `mcb_bound`; `edge.resolved` may differ only when
  |observed_edge - significance_boundary| <= 1e-12 * |significance_boundary|. The list is stored in the
  fixture (`exact_exclusions`, format bumped) and asserted by both panel tests. Error text is not compared,
  but no error may contain the internal-error prefix (after a leading "<Class>: "), and the all-zero message
  may appear only in `fragility_deterministic` and, in Python, `selection_regret` (H18, F-2; p0383, p0384).
  Panels gain the SE of `_weighted_se` as a field compared exactly.
- **Site oracle.** `build_fixtures.py` recomputes, with the generator's reference primitives (Fraction S;
  k\* by a linear scan of Fraction remainders), every panel field an 8.2 site produces, named by exact path
  in the oracle's code (pooled winner, `edge.observed_edge` / champion / binding rival, the SE,
  `selection_regret`, `surprise.*`, `concentration_share`, `breakdown_vs_rivals`, `decision_breakdown`,
  `fragility_deterministic`'s k, removed, concentration and degeneracy fields, `prop22_on_kstar`,
  `certified_tied_subset`), and
  refuses to build unless R's computed values equal them exactly. The fixture records `site_oracle: true`, asserted by both panel tests; the build's own R-against-Python
  check uses the exact comparison, while the cases and behaviour tests stay at 1e-12. A field that differs
  is a 3b bug, not a new exclusion.
- **Panel acceptance.** `parity/tools/diff_panels.py <old> <new>` keys panels by (models, losses, weights,
  src) as a multiset and lists added, dropped and changed panels; discrete changes (winner, rival, k,
  removed, booleans, None/NaN flips) and fields the oracle does not check are read against 4g's list; any
  unexplained change stops 3b. It runs in 4g against HEAD and after any later fix.
- **Coverage registry** `parity/tools/sites.json`: every exported function in both languages with its 8.2
  site IDs (or none), oracle fields, exclusions, H2 status and phase-4 flag. The scanner, the site oracle,
  panel capture and the H2 test read their lists from it; a native test asserts that its keys equal the
  exports, so a new export without an entry fails (where `parity/` is present).
- **Reduction scanner.** Starting from every export (stopping at phase-4 functions: `identified`,
  `mcs_size`, `mcs`, `model_confidence_set`, `exchangeable_benchmark`, their internals, the MCS package,
  S21's `cor`), the test fails on any float reduction, scan or matrix product that is not a primitive, a
  core or an exempted exact call (parsed calls compared with `identical()` in R, `ast.unparse` text in
  Python, both printed on failure). The exemptions include `np.add.reduce(q)` / `sum(q)` on the extracted
  q, `math.fsum` on pass totals, the k\* hint `np.cumsum(cs[::-1])` / `cumsum(rev(cs))`, `T ** (1 / 3)`,
  and integer counts of booleans. Python's `@` and float `**` are banned. Exports that 8.2 leaves
  unchanged (e.g. `LossPanel`, `loss_panel`) are flagged `unchanged` in `sites.json` and not scanned. Every other external name must be on an explicit per-language list kept
  in the test (constructors, shape, predicates, conditions, strings, RNG, `qt` / `tdist.ppf`). Formals and
  default arguments are scanned; calls through variables, subscripts, `getattr`/`get` with non-literal
  names, dunder calls, ufunc `.at`/`.outer`, and recursion outside named functions fail; an accumulating
  `x <- x + ...` / `x += ...` inside a loop or comprehension fails unless exempted.
- **Other standing tests:** H2 invariance (weights {1, 1.25, 1.5, 1.75}; one-decimal losses and the same
  times 1e-20; w against w * 2^k for k in -1060, -520, 300; every float field, string and warning identical,
  except outputs that return the weights and, at -1060, the churn rate; at -1060 the 1e-20 variant must give
  k\* > 0 and stability < 1; n_boot = n_perm = 50) plus the report panel w = 1e-310, la = 1e-20,
  lb = la + (1, 2, 1, 1, 9, 1, 1, 1) * 1e-21 (`report()` prints "k*=8 of 8 periods" and "largest single
  contributor: 4"); zero-weight resamples raise
  exactly the existing message; spy tests that each loop calls its core once per iteration; the 1e-100
  refusal and `.MIN_LARGEST_WEIGHT` are gone (R checked on the installed namespace); no test asserts a
  property of base summation; bit-exact expectations use hex literals or file values only.

#### 8.7.6 Speed gates

Scripts `parity/tools/speed_gate.py` / `.R <baseline_dir> <candidate_dir> [--report-only]`. Baseline =
`git archive` of `ca02a7d` / `8e54944`; candidate = a copy of the working tree; each process prints its
package path. Data: losses x[k, t] = 1 + k/100 + ((7919 t + 104729 k) mod 1009) / 1009 - 0.5 (models m1..mK);
weighted variant w[t] = 1 + (t mod 7) / 7; G5's weights w[T] = 1, w[t-1] = w[t] * `0x1.fae147ae147aep-1`
in an explicit loop. Timing: minimum of 7 runs per process after a warm-up, three alternating processes per
side, on an idle machine; one rerun allowed and both reported. Results (names, k, removed, stability,
report text, booleans exactly; floats to 1e-12) must match the baseline. The scripts are the full
definition: they also hold G0's vectors (y[t] = ((7919 t) mod 1009) / 1009 - 0.5 and
z[t] = (((7919 t) mod 61) - 30) / 10), the call inputs (LossPanels with labels 1..T; `compare` with
previous = periods 1..T-10; `breakdown_number` on the pooled winner against the binding opponent with
w = ones(T) when unweighted), the repeat counts (one baseline run at least 10 ms) and the timers
(`perf_counter` / `Sys.time`, never `system.time`). A gate fails if it fails twice (one rerun of the whole
alternation). Each gated call is in exactly one class. The gates bind on macOS arm64 only and only
against the pinned baselines (the scripts fingerprint the baseline's sources and refuse a candidate equal
to it). Self-test in step 1: the baseline export as both sides, with `SPEED_GATE_SELFTEST=1`, passes
G1-G6 (G0 fails by design, both sides timing `.fsum`), and an artificial delay fails.

| Gate | Sizes | User-facing (limit) | Building blocks (limit) |
|---|---|---|---|
| G0 (R) | n = 200, 60,000 | -- | `.xsum` vs today's `.fsum` (1.0) |
| G1 | K = 2, T = 12 | `winner_stability`, `pivot_agreement`, `resolution_report` (1.5) | `pooled_winner`, `breakdown_number` (3.0) |
| G2 | K = 5, T = 200, unweighted and weighted | G1's plus `fragility`, `report`, `compare` (1.5) | G1's plus weighted `report` and `resolution_report` (3.0) |
| G3 | K = 10, T = 5,000 | `winner_stability` (n_boot 200), `pivot_agreement`, `resolution_report` (2.0) | G1's (5.0) |
| G4 | K = 10, T = 60,000 | `winner_stability` (n_boot 50) (2.0) | G1's (5.0) |
| G5 | G4's sizes, decaying weights | `winner_stability` (2.5), `pivot_agreement` n_boot 20 (2.0), `decision_breakdown` (2.0) | G1's (5.0) |
| G6 | K = 200, T = 12 and 200 | `winner_stability` n_boot 200, `pivot_agreement` (2.5) | -- |

A failing gate stops 3b for a decision; a limit is never raised silently. `--report-only` (one process per
side, results printed not compared) also times the leaderboard grid (K = 50 and 200 at T = 12, 200, 2,000,
5,000; `winner_stability` n_boot 200, `pivot_agreement` n_boot 50), `selection_regret` at G3, and K = 10,
T = 1e6 with G5's weights, for the release notes against `v1.0.4` / `5b9463b`. After 1.1.0 the baseline is
re-pinned to the two packages' release tags (Python v1.1.0 and the matching R release) and the gates run
once per release. Sources of the limits: building blocks 3.0 / 5.0 from `pooled_winner` (E3b-05) and
user-facing 1.5 / 2.0 from the `winner_stability` loops (E3b-06), extended by policy to the other calls of
each class; G5's loops (E3b-07, E3b-08), with G5's building blocks at 5.0 by policy; G6 2.5 with the two-total combine, R loops (E3b-09). Policies: G0's 1.0
("no slower than today's `.fsum`"), the 10 ms floor, the n < 256 dispatch (Python's extraction overtakes
`math.fsum` only near n = 500-800, depending on the data, so 256 trades a little speed for testing the shared path at moderate n) and 2^22-element chunks
(speed and memory choices), the R CMD check time rule and the 120-minute CI timeout. The 15,000,000-byte
cap is E3b-03; the 10-record mutant threshold is a policy.

#### 8.7.7 Steps and commits

Three commits (step 1; step 2; steps 3 and 4), each in the R repo, the R dev mirror and the Python repo, in
that order, with both full suites, the parity suites and `R CMD check --as-cran` green (no NOTE beyond
"New submission" and, from step 1, "Version contains large components"), and the R tests' check time,
measured by alternating baseline and candidate tarballs, at most 25% above the baseline's and under 5
minutes. Sync (`parity/tools/sync.py`) is the last edit before any suite run; files outside `parity/` reach
the mirror by direct copy, checked by comparing `git ls-files -co --exclude-standard` contents
(identical except `.github`, which the mirror does not have).

1. **Gates, helpers and the exact sum, no behaviour change.** Speed-gate scripts; `R/aaa-p2.R`, the
   exponent helper, `_xsum` / `.xsum` beside today's `.fsum`; `make_primitive_cases.py`, `primitives.json`
   (all kinds; step 1's tests cover the `sum`, `frexp_e` and `pow2` kinds, step 2 the other primitives,
   step 3 the kstar records through `_decision_breakdown_core`), the native and inline tests; `sites.json` and its test; G0 against the baseline. Delete the R test
   assertion `expect_false(identical(sum(lb1), sum(lb2)))` (test-fragility.R near line 460; it fails on
   x86_64) in favour of `identical(.xsum(lb1), .xsum(lb2), num.eq = FALSE)`. DESCRIPTION `R (>= 4.2)`;
   `Version` 0.1.0.9000 in DESCRIPTION, codemeta.json and CITATION.cff; NEWS line; R README install note
   ("Requires R 4.2 or later on a 64-bit build; to stay on R 4.1:
   `remotes::install_github("sudhanshurai360/selectionfragility@v0.1.0")`"); local annotated tag `v0.1.0`
   on `5b9463b` in the public R repo, pushed with `git push origin v0.1.0`; a required CI job
   `test-r42` (ubuntu and windows, R 4.2, `setup-r-dependencies` with `any::testthat`,
   `testthat::test_local(filter = "parity", invert = TRUE, stop_on_failure = TRUE)`, 120-minute timeout),
   unverified until pushed.
2. **The other primitives,** tested against `primitives.json`, no call site changes.
3. **Cores, sites and H2 together** (8.7.2-8.7.4), every 8.2 site, B1/B2/B5/B7, the 1e-100 refusal removed,
   R's `.fsum` deleted, the standing tests of 8.7.5, and the native tests that depend on the old behaviour
   moved (the tiny-weight tests, the `.fsum` tests, the wiring tests that patch `pooled_winner`, the direct
   callers of `_champ_opp_contributions`). The real-data application tests run once with a locally supplied panel CSV,
   diffed against the baseline and `v1.0.4`. Gates G0-G6.
4. **Harness and fixtures:** (a) remove the pending tolerances and add the exact comparison; (b) the site
   oracle, `oracle_kstar` on the reference S, `diff_panels.py`; (c) new `make_extra_calls.py` calls (the
   kstar records, the zero-weight calls); (d) roxygen and docstring edits, `devtools::document()`;
   (e) recapture, re-record, replay (no `--reuse-release`), build; (f) docs; (g) explicit acceptance of moved cases and panels (`diff_panels.py`); the expected moves are 8.3's list
   plus: the 14 cases and the 24 panel fields refused today for tiny weights (now results), k\* 0 to 10 and
   its dependent fields on the two 1e-310 panels, removed-period order where products were subnormal,
   champion and rival reorderings, printed digits, the `_scale` switch, `surprise_concentration`'s
   branches, the D3/D4 thresholds and H9's warnings; each H2 move is checked against "the same call with
   w * 2^k" (every w * 2^k exact; factors above 2^1023 as two multiplies; S20 excluded where the mean is
   subnormal; integers and removed periods equal; uniform-weight panels also match the unit-weight call
   within 1e-12);
   (h) sync, suites, R CMD check, review, commit.

**Docs that 3b updates:** Python CHANGELOG and R NEWS (a plain-language "What changes for you" section
first, then the technical changes, measured against `v1.0.4` and `5b9463b`); the shared Weights doc block
(only relative weights matter; scaling is exact; weights change the mean and n_eff, not the per-period
variance; zero-weighted periods still count in the variance and in T, so drop periods to exclude them;
discounting with rising recent volatility can make `resolved` over-confident); README timings and install
notes; a one-page `CONTRIBUTING-NUMERICS.md` in both repos; and every passage elsewhere in this document,
the code comments and the tests that names the replaced arithmetic (`.fsum`, `math.fsum`, `np.average`,
`weighted.mean`, `1e-100`, "until B1/B5").

#### 8.7.8 Known limitations kept by 3b

H14 (percentages near |mean| = 1e-12 print "0.0%"), H15 (false certificates below the 1e-12 tie
tolerance), H18 (zero-heavy weights stop the bootstrap loops mid-loop; workaround: drop the zero-weight
periods), F-2 (`selection_regret`'s entry checks differ), H19 (`resolved` at two models), and H3 (the SE
uses the unweighted variance) stay open and are listed in the release notes. Making the x86_64 CI parity
jobs required is a follow-up after 3b, once one weekly run passes on Linux and Windows (read from the
parity step's own outcome, since it runs with `continue-on-error`).
