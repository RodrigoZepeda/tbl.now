# tidy() for fitted nowcasts ----------------------------------------------------
#
# One shape of answer, whatever engine produced it. The converters normalise what
# goes INTO a nowcasting package; these methods normalise what comes OUT.

#' Tidy a fitted nowcast into one standard table
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Every nowcasting package returns its answer in its own shape -- a matrix of
#' posterior draws, an `stsNC` object, a Stan fit, an INLA summary, a bare list.
#' `tidy()` turns any of them into the **same** table, so downstream code
#' (plotting, scoring, comparison) does not care which engine produced it.
#'
#' @section Value:
#'
#' A [tibble][tibble::tibble] with one row per event date (per stratum, where the
#' fit carries strata) and these columns:
#'
#' \describe{
#'   \item{`event_date`}{`Date`. The event/reference date, **on the engine's own
#'     grid**. `tidy()` deliberately does not re-grid: some packages bin onto
#'     week starts of their own choosing, and silently snapping them would hide a
#'     real difference. Align afterwards if you need to.}
#'   \item{`stratum`}{`character`. One label per stratum the fit reports, and
#'     `"all"` when the fit is unstratified. Several stratifying columns are
#'     pasted `" | "`-separated, matching the `triangle_list` naming of
#'     [tbl_now_to_baselinenowcast()]. `(stratum, event_date)` is therefore a
#'     unique key.}
#'   \item{`estimate`}{`numeric`. The point nowcast -- the posterior median where
#'     the engine provides draws or a median, otherwise its point estimate.}
#'   \item{`conf.low`, `conf.high`}{`numeric`. Interval bounds, following
#'     \pkg{broom}'s naming. `NA` when the engine returns no interval.}
#'   \item{`level`}{`numeric`. The width the interval actually has, e.g. `0.95`.
#'     Engines differ -- \pkg{epinowcast} reports a 90% band by default while
#'     others report 95% -- and without this column those get compared as if they
#'     were the same thing. `NA` whenever the width cannot be established:
#'     because the engine returned no interval (a \pkg{baselinenowcast} fit made
#'     with `output_type = "point"`), or because it returned one without saying
#'     how wide it is. \pkg{NobBS} is the latter case -- its `lower`/`upper`
#'     come from `specs$conf`, and `NobBS()` does not return `specs` -- so pass
#'     `level` yourself if you need it filled in. A guessed default is worse than
#'     `NA` in the one column that exists to stop widths being compared blindly.}
#'   \item{`engine`}{`character`. Which package produced the fit.}
#' }
#'
#' When `probs` is supplied, one extra column per requested quantile is appended,
#' named `q5`, `q50`, `q95` and so on (the probability times 100, so `0.025`
#' becomes `q2.5`).
#'
#' @section Which engines can honour `probs`:
#'
#' Engines that expose **draws** (\pkg{diseasenowcasting},
#' \pkg{baselinenowcast}, \pkg{epinowcast} and \pkg{EpiNow2}) or a full
#' predictive PMF (\pkg{surveillance} when fitted with
#' `control = list(predPMF = TRUE)`, as [engine_surveillance()] does) can
#' compute arbitrary quantiles. Otherwise asking for a quantile that was not
#' computed at fit time is an error rather than a silent approximation.
#'
#' @param x A fitted nowcast. See *Supported objects*.
#' @param probs Optional numeric vector of probabilities in `[0, 1]`. Adds a
#'   `q*` column per probability. Only available for engines that expose draws.
#' @param engine Optional string naming the engine. Needed only for the shapes
#'   that arrive as an **unclassed list** -- a \pkg{NobBS} fit, an
#'   [EpiNow2::regional_epinow()] result, or a per-stratum list of
#'   [surveillance::nowcast()] fits -- which are otherwise recognised by their
#'   structure.
#' @param level Interval width to report for an engine that does not say what it
#'   produced. Only used by the \pkg{NobBS} branch (see `level` under *Value*);
#'   `NULL`, the default, reports `NA`.
#' @param ... Passed to methods.
#'
#' @section Supported objects:
#'
#' * `nowcast_prediction` (S7) from `diseasenowcasting::predict()`
#' * `baselinenowcast_df` from `baselinenowcast::baselinenowcast()` -- both the
#'   single-series fit (from a `reporting_triangle`) and the stratified fit
#'   (from a long `data.frame` with `strata_cols = `). A stratified fit is
#'   tidied one row per (stratum, event_date), with the strata columns pasted
#'   into the `stratum` label.
#' * `epinowcast` fits
#' * `stsNC` from `surveillance::nowcast()`
#' * the list returned by `NobBS::NobBS()` or by `NobBS::NobBS.strat()` (the
#'   stratified variant is recognised by its `stratum` column)
#'
#' @return A tibble, as described above.
#'
#' @examplesIf requireNamespace("baselinenowcast", quietly = TRUE)
#' data(denguedat)
#' # A few years of data and a small number of draws, to keep the example quick.
#' dengue <- tbl_now(denguedat[1:10000, ],
#'   event_date = "onset_week", report_date = "report_week", verbose = FALSE
#' )
#' triangle <- suppressWarnings(
#'   tbl_now_to_baselinenowcast(dengue, verbose = FALSE)
#' )
#' fit <- baselinenowcast::baselinenowcast(
#'   triangle, output_type = "samples", draws = 25
#' )
#' tidy(fit)
#'
#' @seealso
#' [run_nowcast()] and [tidy()][tidy.tbl_nowcast], which give you this shape
#' without needing to call the modelling package yourself;
#' [tidy()][tidy.nowcast_backtest] for a backtest;
#' [tidy.epidist_fit()] and [tidy.estimate_dist()] for fitted *delay
#' distributions* rather than case counts;
#' [score_nowcast()] to score the result. The
#' [*One dataset, many nowcasts* article](https://rodrigozepeda.github.io/tbl.now/articles/nowcasting-models.html)
#' shows each engine's native output next to this one.
#'
#' @name tidy.nowcast
NULL

#' @rdname tidy.nowcast
#' @importFrom generics tidy
#' @export
generics::tidy

# -- shared helpers -------------------------------------------------------------

#' Assemble the standard tidy-nowcast table
#'
#' @param event_date,estimate,conf.low,conf.high Vectors of equal length.
#' @param level Interval width actually returned.
#' @param engine Name of the producing package.
#' @param stratum Stratum label.
#' @param quantiles Optional named list of quantile vectors.
#'
#' @return A tibble in the documented column order.
#'
#' @keywords internal
#' @noRd
.tidy_nowcast_frame <- function(event_date, estimate, conf.low, conf.high,
                                level, engine, stratum = "all",
                                quantiles = NULL) {
  out <- tibble::tibble(
    event_date = as.Date(event_date),
    stratum    = as.character(stratum),
    estimate   = as.numeric(estimate),
    conf.low   = as.numeric(conf.low),
    conf.high  = as.numeric(conf.high),
    level      = as.numeric(level),
    engine     = as.character(engine)
  )
  if (!is.null(quantiles)) out <- dplyr::bind_cols(out, tibble::as_tibble(quantiles))
  out[order(out$stratum, out$event_date), ]
}

#' Name a quantile column the way the documentation promises
#'
#' `0.05` becomes `"q5"`, `0.025` becomes `"q2.5"`.
#'
#' @param probs Numeric vector of probabilities.
#'
#' @return Character vector of column names.
#'
#' @keywords internal
#' @noRd
.tidy_quantile_names <- function(probs) {
  paste0("q", format(probs * 100, trim = TRUE, scientific = FALSE, drop0trailing = TRUE))
}

#' Compute requested quantiles from a draws matrix
#'
#' @param draws Numeric matrix, draws x event times.
#' @param probs Numeric vector of probabilities, or `NULL`.
#'
#' @return A named list of numeric vectors, or `NULL`.
#'
#' @keywords internal
#' @noRd
.tidy_quantiles_from_draws <- function(draws, probs) {
  if (is.null(probs) || length(probs) == 0L) return(NULL)
  .assert_probs(probs)
  values <- lapply(probs, function(p) unname(apply(draws, 2, stats::quantile, probs = p)))
  stats::setNames(values, .tidy_quantile_names(probs))
}

#' Reject probabilities an engine cannot compute
#'
#' @param probs Numeric vector.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
.assert_probs <- function(probs) {
  if (!is.numeric(probs) || anyNA(probs) || any(probs < 0 | probs > 1)) {
    cli::cli_abort("{.arg probs} must be numbers between 0 and 1.")
  }
  invisible(NULL)
}

#' Abort when `probs` is asked of an engine that keeps no draws
#'
#' @param probs Numeric vector or `NULL`.
#' @param engine Engine name, for the message.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
.reject_probs <- function(probs, engine) {
  if (!is.null(probs) && length(probs) > 0L) {
    cli::cli_abort(c(
      "{.pkg {engine}} does not keep posterior draws, so {.arg probs} cannot be \\
       honoured.",
      "i" = "It reports a fixed set of summaries; returning anything else would \\
             be an approximation dressed up as a quantile.",
      "i" = "Draws are available from {.pkg diseasenowcasting}, \\
             {.pkg baselinenowcast} and {.pkg epinowcast}."
    ))
  }
  invisible(NULL)
}

#' Read back the quantiles a \pkg{NobBS} fit was ASKED to compute
#'
#' \pkg{NobBS} keeps no draws, so it can only report quantiles it was told about
#' at fit time, through `specs$quantiles`. Those land in the `estimates` table as
#' `q_0.1`-style columns. Asking `tidy()` for one of them is therefore a
#' *lookup*, not an approximation, and it is what
#' `NobBS(specs = list(quantiles = ...))` exists for.
#'
#' Anything the fit was not asked for is genuinely unrecoverable, and that still
#' aborts -- naming the missing levels and where to ask for them.
#'
#' @param estimates The fit's `estimates` data frame.
#' @param probs The probabilities the caller asked for, or `NULL`.
#'
#' @return A named list of columns to append, or `NULL`.
#'
#' @keywords internal
#' @noRd
.nobbs_quantile_columns <- function(estimates, probs) {
  if (is.null(probs) || length(probs) == 0L) return(NULL)
  .assert_probs(probs)

  # NobBS names them from the number it was handed, so match on the VALUE rather
  # than on a formatted string: `0.5` may be written `q_0.5`, and `0.025`
  # `q_0.025`.
  available <- grep("^q_", names(estimates), value = TRUE)
  levels <- suppressWarnings(as.numeric(sub("^q_", "", available)))
  matched <- vapply(probs, function(p) {
    hit <- which(!is.na(levels) & abs(levels - p) < 1e-8)
    if (length(hit)) available[hit[1L]] else NA_character_
  }, character(1))

  if (anyNA(matched)) {
    missing <- probs[is.na(matched)]
    cli::cli_abort(c(
      "{.pkg NobBS} did not compute {cli::qty(length(missing))} quantile{?s} \\
       {.val {missing}}.",
      "i" = "It keeps no draws, so a quantile it was not asked for cannot be \\
             recovered afterwards -- returning one would be an approximation \\
             dressed up as a quantile.",
      "i" = "Ask at fit time: {.code NobBS(..., specs = list(quantiles = \\
             c({paste(sort(unique(c(levels[!is.na(levels)], probs))), \\
             collapse = \", \")})))}."
    ))
  }

  stats::setNames(
    lapply(matched, function(column) estimates[[column]]),
    .tidy_quantile_names(probs)
  )
}

# -- methods --------------------------------------------------------------------

#' @rdname tidy.nowcast
#' @exportS3Method generics::tidy
tidy.baselinenowcast_df <- function(x, probs = NULL, ...) {
  draws_df <- as.data.frame(x)

  # `new_baselinenowcast_df()` always stamps `output_type`, asserted to be
  # "samples" or "point". A point fit holds ONE value per reference date, so
  # every quantile of it is that same value: quoting it as a 95% interval would
  # dress a point estimate up as a band that happens to have zero width.
  is_point <- identical(unique(draws_df$output_type), "point")
  if (is_point && !is.null(probs) && length(probs) > 0L) {
    cli::cli_abort(c(
      "This {.pkg baselinenowcast} fit was produced with \\
       {.code output_type = \"point\"}, so {.arg probs} cannot be honoured.",
      "i" = "It carries a single value per reference date; any quantile of \\
             that is the value itself.",
      "i" = "Refit with {.code output_type = \"samples\"} for draws."
    ))
  }
  .assert_probs(probs %||% 0.5)

  # `baselinenowcast(df, strata_cols = ...)` returns a single frame with the
  # strata columns still present alongside the standard structure columns
  # (`reference_date`, `pred_count`, `draw`, `output_type`, `nowcast`), so a
  # stratified fit is just an unstratified one with more grouping keys. Detect
  # them by everything else being a fixed schema.
  known_cols <- c("reference_date", "pred_count", "draw", "output_type", "nowcast")
  strata_cols <- setdiff(names(draws_df), known_cols)

  stratum_label <- if (length(strata_cols) > 0L) {
    .tbl_now_strata_label(draws_df, strata_cols)
  } else {
    rep("all", nrow(draws_df))
  }

  # Split by (stratum, reference_date) so per-group summaries stay aligned; a
  # named list keyed by "stratum | date" gives one summary per group in one
  # pass.
  key <- paste(stratum_label, as.character(draws_df$reference_date), sep = "")
  grouped <- split(draws_df$pred_count, key)
  key_parts <- strsplit(names(grouped), "", fixed = TRUE)
  stratum_out <- vapply(key_parts, `[[`, character(1), 1L)
  dates_out <- as.Date(vapply(key_parts, `[[`, character(1), 2L))

  if (is_point) {
    return(.tidy_nowcast_frame(
      event_date = dates_out,
      estimate   = vapply(grouped, stats::median, numeric(1)),
      conf.low   = NA_real_,
      conf.high  = NA_real_,
      level      = NA_real_,
      engine     = "baselinenowcast",
      stratum    = stratum_out
    ))
  }

  quantiles <- if (!is.null(probs)) {
    stats::setNames(
      lapply(probs, function(p) vapply(grouped, stats::quantile, numeric(1), probs = p)),
      .tidy_quantile_names(probs)
    )
  }

  .tidy_nowcast_frame(
    event_date = dates_out,
    estimate   = vapply(grouped, stats::median, numeric(1)),
    conf.low   = vapply(grouped, stats::quantile, numeric(1), probs = 0.025),
    conf.high  = vapply(grouped, stats::quantile, numeric(1), probs = 0.975),
    level      = 0.95,
    engine     = "baselinenowcast",
    stratum    = stratum_out,
    quantiles  = quantiles
  )
}

#' Stratum labels for the rows of an \pkg{epinowcast} summary table
#'
#' A fit built with `by = "age_group"` reports one block per group, and
#' `summary()` carries both the `.group` index and the grouping columns
#' themselves. The *values* are the label a reader wants, so they are pasted --
#' `" | "` separated for several columns, matching
#' [tbl_now_to_baselinenowcast()]'s `triangle_list` naming.
#'
#' @param summary_table A `summary(fit, type = "nowcast"/"nowcast_samples")`
#'   table.
#' @param fit The `epinowcast` fit, whose `by` element names the grouping
#'   columns.
#'
#' @return A character vector, one label per row of `summary_table`; all
#'   `"all"` when the fit is unstratified.
#'
#' @keywords internal
#' @noRd
.epinowcast_stratum <- function(summary_table, fit) {
  by_cols <- intersect(unlist(fit$by), names(summary_table))
  if (length(by_cols) == 0L) {
    return(rep("all", nrow(summary_table)))
  }
  do.call(
    paste, c(unname(as.list(summary_table[by_cols])), sep = " | ")
  )
}

#' Widest symmetric quantile pair present in an epinowcast `type = "nowcast"`
#' summary
#'
#' \pkg{epinowcast}'s `summary()` names quantile columns `q<percent>` from
#' whichever `probs` the caller supplied (default
#' `c(0.05, 0.2, 0.35, 0.5, 0.65, 0.8, 0.95)` -> `q5`, ..., `q95`). A user who
#' picks non-default `probs` may leave the previously-hardcoded `q5`/`q95` pair
#' absent, which was crashing `tidy.epinowcast()`. Pick whichever symmetric pair
#' `(qp, q(100-p))` is present with the smallest `p` -- the widest band the
#' caller asked for.
#'
#' @param nowcast A `type = "nowcast"` summary data frame.
#'
#' @return A list with `low` / `high` (either vectors from `nowcast`, or `NA`
#'   of the right length) and `level` (`1 - 2p`, or `NA`).
#'
#' @keywords internal
#' @noRd
.epinowcast_widest_band <- function(nowcast) {
  qcols <- grep("^q[0-9.]+$", names(nowcast), value = TRUE)
  probs <- suppressWarnings(as.numeric(sub("^q", "", qcols))) / 100
  valid <- !is.na(probs) & probs > 0 & probs < 1
  qcols <- qcols[valid]
  probs <- probs[valid]

  n <- nrow(nowcast)
  na_result <- list(low = rep(NA_real_, n), high = rep(NA_real_, n), level = NA_real_)

  lows <- probs[probs < 0.5]
  if (length(lows) == 0L) return(na_result)

  # Widest first: start from the smallest lower prob and take the first that
  # has a matching upper column. Compare via `abs(sum - 1) < tol` to keep
  # something like (0.025, 0.975) working when the columns are `q2.5`/`q97.5`.
  for (p in sort(lows)) {
    hi <- 1 - p
    match <- abs(probs - hi) < 1e-6
    if (any(match)) {
      lo_col <- qcols[abs(probs - p) < 1e-6][[1]]
      hi_col <- qcols[match][[1]]
      return(list(
        low   = nowcast[[lo_col]],
        high  = nowcast[[hi_col]],
        level = 1 - 2 * p
      ))
    }
  }
  na_result
}

#' @rdname tidy.nowcast
#' @exportS3Method generics::tidy
tidy.epinowcast <- function(x, probs = NULL, ...) {
  .need_pkg("epinowcast")
  nowcast <- as.data.frame(summary(x, type = "nowcast"))
  stratum <- .epinowcast_stratum(nowcast, x)

  quantiles <- NULL
  if (!is.null(probs)) {
    .assert_probs(probs)
    samples <- as.data.frame(summary(x, type = "nowcast_samples"))
    # Index the split by the nowcast's OWN (stratum, reference_date) key. A
    # stratified fit repeats every reference date once per stratum, so keying on
    # the date alone would hand each date's quantiles to whichever stratum
    # `split()` happened to sort first.
    draws_by_cell <- split(
      samples$sample,
      paste(
        .epinowcast_stratum(samples, x), as.Date(samples$reference_date)
      )
    )
    key <- paste(stratum, as.Date(nowcast$reference_date))
    quantiles <- stats::setNames(
      lapply(probs, function(p) {
        vapply(
          draws_by_cell[key], stats::quantile, numeric(1),
          probs = p, USE.NAMES = FALSE
        )
      }),
      .tidy_quantile_names(probs)
    )
  }

  # epinowcast's default band is q5-q95 (level 0.90) -- but non-default `probs`
  # may leave that pair absent. Pick whichever symmetric pair is present with
  # the smallest lower prob, i.e. the widest band the caller asked for.
  band <- .epinowcast_widest_band(nowcast)

  .tidy_nowcast_frame(
    event_date = as.Date(nowcast$reference_date),
    estimate   = nowcast$median,
    conf.low   = band$low,
    conf.high  = band$high,
    level      = band$level,
    engine     = "epinowcast",
    stratum    = stratum,
    quantiles  = quantiles
  )
}

#' @rdname tidy.nowcast
#' @exportS3Method generics::tidy
tidy.stsNC <- function(x, probs = NULL, ...) {
  .need_pkg("surveillance")
  estimate <- as.numeric(surveillance::upperbound(x))
  keep <- !is.na(estimate)

  # An `stsNC` carries its prediction interval in the `pi` slot: a
  # (time x unit x 2) array of lower/upper bounds. The Bayesian methods fill it,
  # `lawless` and `unif` may not, so fall back to NA rather than assume.
  bounds <- .stsNC_interval(x, keep)
  event_dates <- as.Date(surveillance::epoch(x))[keep]
  quantiles <- .stsNC_quantiles(x, event_dates, probs)

  .tidy_nowcast_frame(
    event_date = event_dates,
    estimate   = estimate[keep],
    conf.low   = bounds$conf.low,
    conf.high  = bounds$conf.high,
    level      = bounds$level,
    engine     = "surveillance",
    quantiles  = quantiles
  )
}

#' Extract requested quantile columns from an `stsNC` object's `predPMF` slot
#'
#' @param x An `stsNC` object (or list stub).
#' @param event_dates Date vector aligned with the rows kept by `tidy.stsNC()`.
#' @param probs Numeric vector of probabilities, or `NULL`.
#'
#' @return A named list of numeric vectors, or `NULL`.
#'
#' @keywords internal
#' @noRd
.stsNC_quantiles <- function(x, event_dates, probs) {
  if (is.null(probs) || length(probs) == 0L) {
    return(NULL)
  }
  .assert_probs(probs)

  pred_pmf <- .surveillance_slot(x, "predPMF")
  if (!is.list(pred_pmf) || length(pred_pmf) == 0L ||
      is.null(.surveillance_pmf_dates(pred_pmf))) {
    cli::cli_abort(c(
      "This {.cls stsNC} object has no usable {.field predPMF} slot, so {.arg probs} \\
       cannot be computed.",
      "i" = "Refit with {.code control = list(predPMF = TRUE)} in \\
             {.fn surveillance::nowcast}, or use {.fn engine_surveillance}."
    ))
  }

  ctrl <- .surveillance_slot(x, "control")
  method_name <- ctrl$method[1L]
  support <- ctrl$N.tInf.support

  rows <- lapply(as.character(event_dates), function(d) {
    pmf <- .surveillance_pmf_entry(pred_pmf[[d]], method_name)
    if (is.null(pmf)) {
      cli::cli_abort(
        "This {.cls stsNC} object has a missing {.field predPMF} entry for {.val {d}}."
      )
    }
    .surveillance_pmf_quantiles(pmf, support, probs)
  })
  mat <- do.call(rbind, rows)
  if (is.null(mat)) {
    mat <- matrix(numeric(0), nrow = 0L, ncol = length(probs))
  }
  stats::setNames(
    lapply(seq_along(probs), function(j) as.numeric(mat[, j])),
    .tidy_quantile_names(probs)
  )
}

#' Pull the prediction interval off an `stsNC` object
#'
#' The width is whatever `nowcast()` was given as `control$alpha` (0.05 by
#' default, i.e. a 95% interval); the slot's third dimension is named with the
#' two quantiles, so it can be recovered from there when `alpha` is missing.
#'
#' @param x An `stsNC` object.
#' @param keep Logical vector selecting the rows with a non-`NA` estimate.
#'
#' @returns A list with `conf.low`, `conf.high` and `level`, all `NA` when the
#'   method produced no interval.
#'
#' @noRd
.stsNC_interval <- function(x, keep) {
  empty <- list(
    conf.low  = rep(NA_real_, sum(keep)),
    conf.high = rep(NA_real_, sum(keep)),
    level     = NA_real_
  )

  pi <- methods::slot(x, "pi")
  if (is.null(pi) || length(dim(pi)) != 3L || all(is.na(pi))) {
    return(empty)
  }

  alpha <- x@control$alpha
  level <- if (is.numeric(alpha) && length(alpha) == 1L) {
    1 - alpha
  } else {
    # e.g. c("2.5%", "97.5%") -> 0.95.
    tails <- suppressWarnings(
      as.numeric(sub("%$", "", dimnames(pi)[[3]])) / 100
    )
    if (length(tails) == 2L && !anyNA(tails)) diff(tails) else NA_real_
  }

  list(
    conf.low  = as.numeric(pi[keep, 1L, 1L]),
    conf.high = as.numeric(pi[keep, 1L, 2L]),
    level     = level
  )
}

#' Tidy a diseasenowcasting prediction
#'
#' Registered dynamically in `.onLoad()`, not with `@exportS3Method`: the object
#' is an S7 class whose `class()` is `"diseasenowcasting::nowcast_prediction"`,
#' and a `::` cannot appear in an S3 method NAME, so the usual
#' `tidy.<class>` convention cannot express it.
#'
#' \pkg{diseasenowcasting} 2.1.0 ships an equivalent method itself, and
#' `.onLoad()` stands down when it finds one. From 2.2.0 that method is removed
#' and this becomes the only one, so the two were reconciled first: everything
#' \pkg{diseasenowcasting}'s version did that this one did not -- the `level`
#' argument, the guard for a prediction with no calendar grid, `na.rm` on the
#' quantiles, and sorting the result -- is here now, so the handover is not a
#' behaviour change for anyone.
#'
#' The one deliberate difference is the argument name. \pkg{diseasenowcasting}
#' called it `conf.level`; every `tidy()` method in this package calls it
#' `level`, so that is the name here. Passing `conf.level` is an **error**
#' rather than being silently swallowed by `...` and ignored.
#'
#' @inheritParams tidy.nowcast
#' @param level Width of the reported interval. Defaults to `0.95`.
#'
#' @return A tibble, as for the other `tidy()` methods.
#'
#' @keywords internal
#' @noRd
tidy_nowcast_prediction <- function(x, probs = NULL, level = 0.95, ...) {
  dots <- list(...)
  if ("conf.level" %in% names(dots)) {
    cli::cli_abort(c(
      "{.arg conf.level} is not an argument of this method.",
      "i" = "It is called {.arg level} here, matching every other \\
             {.fn tidy} method in {.pkg tbl.now}.",
      "i" = "Use {.code tidy(x, level = {dots$conf.level})}."
    ))
  }
  if (!is.numeric(level) || length(level) != 1L || is.na(level) ||
        level <= 0 || level >= 1) {
    cli::cli_abort("{.arg level} must be a single number strictly between 0 and 1.")
  }
  if (!is.null(probs) && length(probs) > 0L) .assert_probs(probs)

  event_dates   <- S7::prop(x, "event_dates")
  strata_draws  <- S7::prop(x, "strata_draws")
  strata_levels <- S7::prop(x, "strata_levels")

  # A prediction fitted from something other than a `tbl_now` may carry no
  # calendar grid at all, and `event_date` is not inventable.
  if (is.null(event_dates)) {
    cli::cli_abort(c(
      "This prediction carries no calendar grid, so {.fn tidy} cannot build \\
       {.field event_date}.",
      "i" = "Fit with a {.cls tbl_now} so the event dates are known."
    ))
  }
  event_dates <- as.Date(event_dates)
  tail_probs  <- c((1 - level) / 2, 1 - (1 - level) / 2)

  column_quantile <- function(draws, p) {
    unname(apply(draws, 2L, stats::quantile, probs = p, na.rm = TRUE, names = FALSE))
  }

  summarise_draws <- function(draws, stratum) {
    .tidy_nowcast_frame(
      event_date = event_dates,
      estimate   = column_quantile(draws, 0.5),
      conf.low   = column_quantile(draws, tail_probs[1]),
      conf.high  = column_quantile(draws, tail_probs[2]),
      level      = level,
      engine     = "diseasenowcasting",
      stratum    = stratum,
      quantiles  = .tidy_quantiles_from_draws(draws, probs)
    )
  }

  # A stratified fit carries `strata_draws`: draws x event times x stratum.
  # Report one block per stratum, matching what the other engines do. Branch on
  # `strata_draws` and NOT on `strata_levels` alone: an unstratified fit labels
  # its single cell "all" rather than leaving the levels NULL, so reading the
  # levels by themselves would silently pool a stratified fit.
  out <- if (!is.null(strata_draws) && length(strata_levels) > 0L) {
    dplyr::bind_rows(lapply(seq_along(strata_levels), function(k) {
      summarise_draws(strata_draws[, , k, drop = TRUE], strata_levels[k])
    }))
  } else {
    summarise_draws(S7::prop(x, "draws"), "all")
  }

  dplyr::arrange(out, .data$stratum, .data$event_date)
}

# -- EpiNow2 --------------------------------------------------------------------
#
# Every EpiNow2 summary goes through `calc_summary_measures()`, which emits
# `median`, `mean`, `sd` and one `lower_<pct>` / `upper_<pct>` pair per requested
# credible interval. `CrIs` is a USER argument, so the widths present depend on
# how the fit was made -- reading them off the column names is the only way to
# report `level` honestly.

#' Pull the widest credible interval out of an \pkg{EpiNow2} summary
#'
#' @param summary_table A `calc_summary_measures()` result.
#'
#' @return A list with `conf.low`, `conf.high` and `level`; all `NA` when the
#'   summary carries no interval columns at all.
#'
#' @keywords internal
#' @noRd
.epinow2_interval <- function(summary_table) {
  n <- nrow(summary_table)
  lower <- grep("^lower_", names(summary_table), value = TRUE)
  upper <- grep("^upper_", names(summary_table), value = TRUE)
  widths <- suppressWarnings(as.numeric(sub("^lower_", "", lower)))
  ok <- !is.na(widths) & sub("^lower_", "upper_", lower) %in% upper
  if (!any(ok)) {
    return(list(
      conf.low = rep(NA_real_, n), conf.high = rep(NA_real_, n),
      level = NA_real_
    ))
  }
  widest <- lower[ok][which.max(widths[ok])]
  list(
    conf.low  = summary_table[[widest]],
    conf.high = summary_table[[sub("^lower_", "upper_", widest)]],
    # `lower_90` is a 90% interval, so the column name is the width in percent.
    level     = max(widths[ok]) / 100
  )
}

#' Tidy any \pkg{EpiNow2} fit that predicts cases by date
#'
#' @param x An `estimate_infections`, `epinow` or `estimate_truncation` fit.
#' @param probs Optional numeric vector of probabilities.
#' @param stratum Stratum label.
#'
#' @return A tibble in the standard tidy-nowcast shape.
#'
#' @keywords internal
#' @noRd
.tidy_epinow2_predictions <- function(x, probs = NULL, stratum = "all") {
  .need_pkg("EpiNow2")
  summarised <- as.data.frame(EpiNow2::get_predictions(x, format = "summary"))
  bounds <- .epinow2_interval(summarised)

  quantiles <- NULL
  if (!is.null(probs) && length(probs) > 0L) {
    .assert_probs(probs)
    samples <- as.data.frame(EpiNow2::get_predictions(x, format = "sample"))
    grouped <- split(samples$predicted, as.Date(samples$date))
    key <- as.character(as.Date(summarised$date))
    quantiles <- stats::setNames(
      lapply(probs, function(p) {
        vapply(
          grouped[key], stats::quantile, numeric(1),
          probs = p, na.rm = TRUE, USE.NAMES = FALSE
        )
      }),
      .tidy_quantile_names(probs)
    )
  }

  .tidy_nowcast_frame(
    event_date = as.Date(summarised$date),
    estimate   = summarised$median,
    conf.low   = bounds$conf.low,
    conf.high  = bounds$conf.high,
    level      = bounds$level,
    engine     = "EpiNow2",
    stratum    = stratum,
    quantiles  = quantiles
  )
}

#' @rdname tidy.nowcast
#' @exportS3Method generics::tidy
tidy.estimate_infections <- function(x, probs = NULL, ...) {
  .tidy_epinow2_predictions(x, probs = probs)
}

#' @rdname tidy.nowcast
#' @exportS3Method generics::tidy
tidy.epinow <- function(x, probs = NULL, ...) {
  # On \pkg{EpiNow2} 1.9.0 an `epinow` object inherits from
  # `estimate_infections` and `$estimates` is defunct; on older versions the
  # fit sits under `$estimates`. `.epinow2_unwrap()` reaches the right thing
  # either way without triggering the defunct accessor.
  .tidy_epinow2_predictions(.epinow2_unwrap(x), probs = probs)
}

#' @rdname tidy.nowcast
#' @exportS3Method generics::tidy
tidy.estimate_truncation <- function(x, probs = NULL, ...) {
  .tidy_epinow2_predictions(x, probs = probs)
}

#' Moments of a fitted \pkg{EpiNow2} delay distribution, per posterior draw
#'
#' The mean and sd are what a reader actually wants off a delay fit, but
#' \pkg{EpiNow2} exposes only the distribution's own parameters (`meanlog`,
#' `sdlog`, ...). Deriving the moments with the family's algebra would mean a
#' `switch()` over lognormal / gamma / normal / exp / weibull in *this* package --
#' which silently returns nothing the day \pkg{EpiNow2} gains a sixth family.
#'
#' So they are computed from the **distribution**, not from the parameters:
#' [EpiNow2::discretise()] turns a fixed `dist_spec` into a PMF whatever family
#' it is, and the moments follow by summation. The parameter *names* come off the
#' object too, so nothing here names a family. A new family works the day
#' `discretise()` supports it.
#'
#' Accuracy against the closed forms, checked on lognormal, gamma and Weibull:
#' the mean is exact, the sd is high by roughly 1% -- the variance a discrete
#' grid adds. These are the moments of the discretised delay, which is the
#' distribution \pkg{EpiNow2} itself convolves with downstream.
#'
#' @param fit An `estimate_dist` fit.
#' @param draws The `delay_params` draws matrix.
#'
#' @return A two-column matrix (`mean`, `sd`), one row per draw; `NULL` when the
#'   distribution cannot be discretised.
#'
#' @keywords internal
#' @noRd
.epinow2_delay_moments <- function(fit, draws) {
  template <- tryCatch(
    EpiNow2::fix_parameters(EpiNow2::get_parameters(fit)$delay),
    error = function(e) NULL
  )
  if (is.null(template)) return(NULL)

  moments <- tryCatch(
    t(apply(draws, 1, function(row) {
      spec <- template
      # Overwrite by position: `.extract_to_dist_spec()` builds the parameters in
      # the same order as the draws columns, and a fixed `dist_spec` holds bare
      # numerics, so this needs no knowledge of what the family is.
      spec$parameters[] <- as.list(row)
      pmf <- EpiNow2::discretise(spec)$pmf
      delay <- seq_along(pmf) - 1
      total <- sum(pmf)
      mean_delay <- sum(delay * pmf) / total
      c(
        mean = mean_delay,
        sd   = sqrt(sum(delay^2 * pmf) / total - mean_delay^2)
      )
    })),
    error = function(e) NULL
  )
  moments
}

#' Posterior draws of an \pkg{EpiNow2} delay fit, parameters and moments
#'
#' Split out from [tidy.estimate_dist()] so the summarising can be tested without
#' a Stan fit: mock this and the rest is arithmetic.
#'
#' @param x An `estimate_dist` fit.
#'
#' @return A numeric matrix, draws x terms, with the family's own parameter names
#'   plus `mean` and `sd` where the distribution could be discretised.
#'
#' @keywords internal
#' @noRd
.epinow2_delay_draws <- function(x) {
  draws <- EpiNow2::extract_samples(x$fit, pars = "delay_params")$delay_params
  # The parameter names come off the fitted object, in the same order as the
  # draws columns, so this works for whatever family was fitted.
  spec <- EpiNow2::get_parameters(x)$delay
  colnames(draws) <- names(EpiNow2::fix_parameters(spec)$parameters)

  moments <- .epinow2_delay_moments(x, draws)
  if (!is.null(moments)) draws <- cbind(draws, moments)
  draws
}

#' Tidy a fitted delay distribution
#'
#' @description `r lifecycle::badge("stable")`
#'
#' \pkg{epidist} and [EpiNow2::estimate_dist()] (new in \pkg{EpiNow2} 1.9.0) do
#' not produce a nowcast: they estimate a **reporting-delay distribution**. There
#' are therefore no per-event-date case estimates to tidy, and the columns
#' [tidy.nowcast()] promises (`event_date`, `stratum`, ...) would all be
#' meaningless. Both methods instead return the same *delay-shaped* table: one
#' row per distribution parameter, with `term` rather than `event_date`, so the
#' two packages' fits can be compared side by side.
#'
#' @section Value:
#'
#' A [tibble][tibble::tibble] with one row per parameter of the fitted delay
#' distribution -- whichever family was fitted, named as the fitting package
#' names it -- plus the derived **`mean`** and **`sd`** of the delay, which are
#' the numbers most people actually want. The columns are:
#'
#' \describe{
#'   \item{`term`}{`character`. The parameter: the distribution's own parameters
#'     (`mu`, `sigma`, ...) plus `mean` and `sd`.}
#'   \item{`estimate`}{`numeric`. Posterior median.}
#'   \item{`conf.low`, `conf.high`}{`numeric`. Interval bounds, following
#'     \pkg{broom}'s naming.}
#'   \item{`level`}{`numeric`. The width of that interval.}
#'   \item{`engine`}{`character`. `"epidist"` or `"EpiNow2"`.}
#' }
#'
#' Everything is summarised from the posterior draws, so `level` is the interval
#' you asked for rather than whichever `CrIs` the fit happened to use, and
#' `probs` appends one `q*` column per requested probability -- a real quantile
#' rather than an approximation.
#'
#' @section How `mean` and `sd` are obtained:
#'
#' \pkg{epidist} reports continuous-distribution moments via
#' `epidist::add_summaries()`.
#'
#' \pkg{EpiNow2} gets them without naming a distribution. It can fit five
#' families today and may add more, and a `switch()` in this package would
#' quietly stop reporting anything the day it does. Instead each draw's
#' parameters are put back into the fit's own `dist_spec` and discretised with
#' [EpiNow2::discretise()], which knows the families; the moments are then a
#' summation over the PMF. A new family works as soon as `discretise()` supports
#' it.
#'
#' The trade-off is that the \pkg{EpiNow2} numbers are the moments of the
#' **discretised** delay -- the distribution \pkg{EpiNow2} convolves with
#' downstream. Against the closed forms the mean is exact and the sd runs about
#' 1% high, that being the variance a discrete grid adds. Expect a difference of
#' that order when comparing the two packages' fits.
#'
#' @section A name collision worth knowing about:
#'
#' `summary()` on an `estimate_dist` fit has `mean` and `sd` **columns**, and
#' those are the posterior mean and sd **of the parameter** on that row -- not of
#' the delay. The `mean` and `sd` these methods report are **rows**, and are the
#' delay distribution's own moments. Same words, different quantities.
#'
#' @section Dispatch:
#'
#' `epidist()` returns an object of class `c("brmsfit", "epidist_fit")`, in that
#' order, so if \pkg{broom.mixed} is loaded its `tidy.brmsfit()` method matches
#' **first** and you get raw \pkg{brms} parameters instead of this table. Call
#' `tidy.epidist_fit(fit)` explicitly when you want the delay distribution and
#' cannot be sure which method will win.
#'
#' @param x A fit from [epidist::epidist()] or [EpiNow2::estimate_dist()].
#' @param probs Optional numeric vector of probabilities in `[0, 1]`, adding one
#'   `q*` column each.
#' @param level Width of the reported interval. Defaults to `0.95`.
#' @param newdata `tidy.epidist_fit()` only. Optional data frame passed to
#'   [epidist::delay_parameter_draws()], for a fit with covariates in the
#'   delay model (`formula = mu ~ 1 + gender`, say). `NULL` uses the fit's own
#'   data.
#' @param ... Unused, for generic consistency.
#'
#' @returns A tibble, as described in *Value*.
#'
#' @seealso
#' [tbl_now_to_epidist()] and [tbl_now_to_EpiNow2()] for the conversions;
#' [tidy()][tidy.nowcast] for tidying a *case-count* nowcast rather than a delay
#' distribution; [revision_delay] for the delay these are estimating.
#'
#' @examplesIf requireNamespace("EpiNow2", quietly = TRUE)
#' data(denguedat)
#' # A short window: fitting a delay distribution does not need twenty years of
#' # data, and Stan is slow.
#' recent <- subset(denguedat, onset_week >= as.Date("2010-06-01"))
#' nowobj <- tbl_now(recent,
#'   event_date = "onset_week", report_date = "report_week", verbose = FALSE
#' )
#'
#' # `target = "estimate_dist"` gives the censored linelist EpiNow2 wants: one
#' # row per case, each date as the interval it is known to fall in.
#' delays <- tbl_now_to_EpiNow2(nowobj,
#'   target = "estimate_dist", verbose = FALSE, quiet = TRUE
#' )
#' head(delays)
#'
#' # A short chain keeps the example quick -- use EpiNow2's defaults for real
#' ## work. `try()` guards the case where EpiNow2 is installed but its Stan
#' # toolchain is not.
#' fit <- try(
#'   EpiNow2::estimate_dist(
#'     delays,
#'     stan = EpiNow2::stan_opts(samples = 100, chains = 1)
#'   ),
#'   silent = TRUE
#' )
#'
#' # One row per fitted parameter, plus the delay's own mean and sd.
#' if (!inherits(fit, "try-error")) {
#'   print(tidy(fit))
#'   print(tidy(fit, probs = c(0.05, 0.95)))
#' }
#'
#' @name tidy.delay_distribution
#' @rdname tidy.delay_distribution
#' @exportS3Method generics::tidy
tidy.estimate_dist <- function(x, probs = NULL, level = 0.95, ...) {
  .need_pkg("EpiNow2")
  if (!is.numeric(level) || length(level) != 1L || is.na(level) ||
        level <= 0 || level >= 1) {
    cli::cli_abort("{.arg level} must be a single number strictly between 0 and 1.")
  }

  draws <- .epinow2_delay_draws(x)

  tail_probs <- c((1 - level) / 2, 1 - (1 - level) / 2)
  if (!is.null(probs) && length(probs) > 0L) .assert_probs(probs)

  # `apply()` carries the column names through onto the result; unname so the
  # tibble's columns are bare vectors rather than named ones.
  by_term <- function(f, ...) unname(apply(draws, 2, f, ...))

  out <- tibble::tibble(
    term      = colnames(draws),
    estimate  = by_term(stats::median, na.rm = TRUE),
    conf.low  = by_term(stats::quantile, probs = tail_probs[1], na.rm = TRUE),
    conf.high = by_term(stats::quantile, probs = tail_probs[2], na.rm = TRUE),
    level     = level,
    engine    = "EpiNow2"
  )
  if (!is.null(probs) && length(probs) > 0L) {
    quantiles <- lapply(probs, function(p) {
      unname(apply(draws, 2, stats::quantile, probs = p, na.rm = TRUE))
    })
    out <- dplyr::bind_cols(
      out, tibble::as_tibble(stats::setNames(quantiles, .tidy_quantile_names(probs)))
    )
  }
  out
}

#' @rdname tidy.nowcast
#' @exportS3Method generics::tidy
tidy.list <- function(x, probs = NULL, engine = NULL, level = NULL, ...) {
  # Two different things arrive here as a bare `list`, so S3 dispatch cannot tell
  # them apart: a NobBS fit, and the per-stratum list of fits produced by
  # `lapply(tbl_now_to_baselinenowcast(x, format = "triangle_list"), ...)`.
  # Identify by structure, and let the caller override.
  engine <- engine %||% .tidy_detect_engine(x)

  if (identical(engine, "NobBS")) {
    est <- as.data.frame(x$estimates)
    # NOT `.reject_probs()`. NobBS computes whatever `specs$quantiles` asked for
    # and puts it in `estimates`, so a requested level that is already there is
    # a lookup rather than an approximation.
    quantile_columns <- .nobbs_quantile_columns(est, probs)
    # `NobBS.strat()` stacks one block per stratum and names it in a `stratum`
    # column; plain `NobBS()` has no such column and is a single pooled series.
    # Reading only the first would drop strata, and labelling them all "all"
    # would make (stratum, event_date) non-unique.
    stratum <- if ("stratum" %in% names(est)) {
      as.character(est$stratum)
    } else {
      "all"
    }
    # `lower`/`upper` are the `specs$conf` interval, and `NobBS()` does not
    # return `specs` -- its value is `list(estimates, estimates.inflated,
    # nowcast.post.samps, params.post)`. The width is therefore genuinely
    # unrecoverable from the fit, so it is reported as NA unless the caller says
    # what they asked for. Guessing the 0.95 default would put a number in the
    # one column that exists to stop widths being compared blindly.
    tidied <- .tidy_nowcast_frame(
      event_date = as.Date(est$onset_date),
      estimate   = est$estimate,
      conf.low   = est$lower,
      conf.high  = est$upper,
      level      = .tidy_level(level),
      engine     = "NobBS",
      stratum    = stratum,
      quantiles  = quantile_columns
    )
    return(tidied)
  }

  # `regional_epinow()` returns a plain nested list, one block per region under
  # `$regional`. Same treatment as the per-stratum list below: one block per
  # region, labelled with the region name. `.epinow2_unwrap()` reaches the
  # underlying `estimate_infections`, avoiding the `epinow()$estimates`
  # accessor that became defunct in EpiNow2 1.9.0 (the object now inherits
  # from `estimate_infections` and can be used directly).
  if (identical(engine, "EpiNow2")) {
    regional <- x$regional
    return(dplyr::bind_rows(lapply(names(regional), function(region) {
      .tidy_epinow2_predictions(
        .epinow2_unwrap(regional[[region]]),
        probs = probs, stratum = region
      )
    })))
  }

  # A per-stratum list of `stsNC` from `split()`-ing a surveillance line list --
  # surveillance has no strata argument, so a stratified analysis is one fit per
  # stratum. Tidy each and label it with its list name.
  if (identical(engine, "surveillance")) {
    labels <- names(x)
    if (is.null(labels) || any(!nzchar(labels))) {
      labels <- as.character(seq_along(x))
    }
    return(dplyr::bind_rows(lapply(seq_along(x), function(i) {
      one <- tidy(x[[i]], probs = probs, ...)
      one$stratum <- labels[i]
      one
    })))
  }

  cli::cli_abort(c(
    "Don't know how to {.fn tidy} this list.",
    "i" = "Recognised shapes are a {.pkg NobBS} fit, a {.pkg EpiNow2} \\
           {.fn regional_epinow} result, and a per-stratum list of \\
           {.cls stsNC} fits.",
    "i" = "For a stratified {.pkg baselinenowcast} fit, pass the strata to \\
           {.fn baselinenowcast::baselinenowcast} directly with \\
           {.code strata_cols = }, or use {.fn run_nowcast} with \\
           {.fn engine_baselinenowcast}.",
    "i" = "Supply {.arg engine} explicitly, e.g. \\
           {.code tidy(x, engine = \"NobBS\")}."
  ))
}

#' Validate a caller-supplied interval width
#'
#' `NULL` means "the engine did not say", which is reported as `NA` rather than
#' guessed.
#'
#' @param level A single number strictly between 0 and 1, or `NULL`.
#'
#' @return `NA_real_` or `level`.
#'
#' @keywords internal
#' @noRd
.tidy_level <- function(level) {
  if (is.null(level)) {
    return(NA_real_)
  }
  if (!is.numeric(level) || length(level) != 1L || is.na(level) ||
        level <= 0 || level >= 1) {
    cli::cli_abort(
      "{.arg level} must be a single number strictly between 0 and 1."
    )
  }
  level
}

#' Work out which package produced an unclassed list
#'
#' @param x A list.
#'
#' @return `"NobBS"` or `NULL`.
#'
#' @keywords internal
#' @noRd
.tidy_detect_engine <- function(x) {
  if (!is.list(x)) {
    return(NULL)
  }
  if ("estimates" %in% names(x) &&
        "onset_date" %in% names(as.data.frame(x$estimates))) {
    return("NobBS")
  }
  # `regional_epinow()` nests its per-region fits under `$regional`.
  if ("regional" %in% names(x) && is.list(x$regional) &&
        length(x$regional) > 0L) {
    return("EpiNow2")
  }
  # `surveillance::nowcast()` has no strata argument at all, so a stratified
  # analysis is `split()` plus a loop -- which yields a list of `stsNC` objects
  # the same shape as the one above.
  if (length(x) > 0L && all(vapply(x, inherits, logical(1), "stsNC"))) {
    return("surveillance")
  }
  NULL
}

#' @rdname tidy.delay_distribution
#' @exportS3Method generics::tidy
tidy.epidist_fit <- function(x, probs = NULL, level = 0.95, newdata = NULL,
                             ...) {
  .need_pkg("epidist")
  if (!is.numeric(level) || length(level) != 1L || level <= 0 || level >= 1) {
    cli::cli_abort("{.arg level} must be a single number strictly between 0 and 1.")
  }

  # Draws of the delay parameters, one row per draw per observation.
  # `add_summaries()` appends the mean and sd of the distribution those
  # parameters imply, which is what a reader actually wants to read off a delay
  # fit.
  draws <- epidist::delay_parameter_draws(x, newdata = newdata)
  family <- attr(draws, "epidist_family")
  draws <- dplyr::ungroup(epidist::add_summaries(draws))

  # `delay_parameter_draws()` binds every column of the prediction data in front
  # of the draws -- `delay_lwr`, `relative_obs_time`, `n` and the like, all
  # numeric -- so the parameters are read off the family epidist records rather
  # than guessed from what is left. The blocklist is the fallback for draws that
  # carry no family.
  terms <- if (!is.null(family$dpars)) {
    intersect(c(family$dpars, "mean", "sd"), names(draws))
  } else {
    bookkeeping <- c(
      "draw", "index", ".draw", ".chain", ".iteration", ".observation", ".row",
      "obs", "n", "weight", names(newdata %||% x$data)
    )
    candidates <- setdiff(names(draws), bookkeeping)
    candidates[vapply(draws[candidates], is.numeric, logical(1))]
  }

  # `delay_parameter_draws()` returns one row per draw x OBSERVATION, and the
  # quantiles below pool over both. For an intercept-only delay model every
  # observation shares the draw's value, so that pooling is exactly the posterior
  # interval. With covariates in the delay model (`formula = mu ~ 1 + gender`)
  # the parameter genuinely differs between observations, and pooling reports a
  # mixture ACROSS covariate levels rather than a posterior interval for any one
  # of them. Say so rather than let the number be read as the latter.
  .warn_epidist_mixture(draws, terms)

  tail_probs <- c((1 - level) / 2, 1 - (1 - level) / 2)

  summaries <- lapply(terms, function(term) {
    values <- draws[[term]]
    bounds <- stats::quantile(values, probs = tail_probs, na.rm = TRUE)
    row <- tibble::tibble(
      term      = term,
      estimate  = stats::median(values, na.rm = TRUE),
      conf.low  = unname(bounds[1]),
      conf.high = unname(bounds[2]),
      level     = level,
      engine    = "epidist"
    )
    if (!is.null(probs) && length(probs) > 0L) {
      .assert_probs(probs)
      extra <- lapply(probs, function(p) {
        unname(stats::quantile(values, probs = p, na.rm = TRUE))
      })
      row <- dplyr::bind_cols(
        row, tibble::as_tibble(stats::setNames(extra, .tidy_quantile_names(probs)))
      )
    }
    row
  })

  dplyr::bind_rows(summaries)
}

#' Warn when an epidist delay model varies by observation
#'
#' Detected on a single draw: if a parameter takes more than one value within one
#' draw, it is a function of the data and the pooled quantile is a mixture.
#' Checking one draw is enough, and keeps this O(n_obs) rather than O(n_draws x
#' n_obs).
#'
#' @param draws The data frame from [epidist::delay_parameter_draws()].
#' @param terms Character vector of the parameter columns being summarised.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
.warn_epidist_mixture <- function(draws, terms) {
  draw_id <- if ("draw" %in% names(draws)) draws$draw else draws$.draw
  if (is.null(draw_id) || length(unique(draw_id)) == nrow(draws)) {
    return(invisible(NULL))
  }

  first <- draws[draw_id == draw_id[1], , drop = FALSE]
  if (nrow(first) < 2L) {
    return(invisible(NULL))
  }
  varying <- terms[vapply(
    terms,
    function(term) length(unique(first[[term]])) > 1L,
    logical(1)
  )]
  if (length(varying) == 0L) {
    return(invisible(NULL))
  }

  cli::cli_warn(c(
    "This delay model has covariates: {.field {varying}} take{?s/} a \\
     different value for different observations.",
    "i" = "{.arg estimate} and the interval pool over draws {.emph and} \\
           observations, so they describe the mixture across covariate \\
           levels, not one level's posterior.",
    "i" = "Pass {.arg newdata} with the covariate combination you want, e.g. \\
           {.code tidy(fit, newdata = data.frame(gender = \"female\"))}."
  ))
  invisible(NULL)
}
