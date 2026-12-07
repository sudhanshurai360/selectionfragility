#' selectionfragility: Decision Breakdown Point and Selection-Fragility Diagnostics
#'
#' A staged pipeline for forecast-model-selection diagnostics, from a validated loss panel
#' through identification ([mcs()]/[mcs_size()]), the decision breakdown point ([decision_breakdown()]),
#' resolution/power checks ([resolution_report()]), significance certification ([prop22_certifies()]),
#' pivot/concentration analysis ([pivot_agreement()]), and run-over-run comparison ([compare()]).
#' Start at [loss_panel()] and [report()], or read `vignette("selectionfragility")` for a guided tour.
#'
#' @section Running this package's bootstrap functions in parallel:
#' Every function in this package that consumes randomness -- [mcs()]/[model_confidence_set()],
#' [winner_stability()], [exchangeable_benchmark()], [pivot_agreement()], [compare()],
#' [mcs_size()]/[identified()], [resolution_report()], and [report()] (which calls several of the
#' above internally) -- takes a `seed=` argument (default `0`), pins the RNG
#' (`RNGkind("Mersenne-Twister", "Inversion", "Rejection")`) and reseeds from it, then restores the
#' caller's `RNGkind` and `.Random.seed` on exit, so their results neither depend on nor disturb the
#' session's RNG state. Pinning the kind (not just the seed) is what makes a given `seed=` reproduce
#' the same numbers across R versions and across sessions that set a non-default `sample.kind`
#' (R 3.6 changed `sample()`'s default algorithm). They are all safe to call from
#' `parallel::mclapply()`/`future`/`foreach` workers, provided each worker gets a *different*
#' seed: the same literal seed in every worker reproduces one bootstrap N times. Use e.g.
#' `parallel::mclapply(1:4, function(s) winner_stability(L, seed = s))`.
#'
#' @section Sentinel conventions for "cannot determine":
#'   `NA` marks a result that was computed but where the question does not apply to this input
#'   (e.g. [fragility()]'s `fragile` with no `benchmark`, [prop22_certifies()] when `k<=0` or
#'   `k>=T`); it appears inside scalar or typed-vector returns. `NULL` marks a diagnostic whose
#'   computation did not complete -- a caught error inside a list-returning function, e.g.
#'   `resolution_report()$identified` or `compare()$old_champion_still_in_mcs` (matching Python's
#'   `None`). Check each field's documentation for which sentinel it uses.
#'
#' @keywords internal
"_PACKAGE"
