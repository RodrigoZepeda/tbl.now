# The real backends. Only `baselinenowcast` is fast enough to run routinely; the
# others need a Stan, JAGS or CmdStan toolchain and minutes per fit, so what is
# checked here is the part tbl.now actually owns: that each backend feeds its
# modelling package through the matching `tbl_now_to_*()` converter, with the
# arguments derived from the object. The modelling call itself is mocked.

backend_tbl_now <- function(strata = FALSE) {
  data(denguedat, package = "tbl.now", envir = environment())
  recent <- denguedat[denguedat$onset_week >= as.Date("2009-01-01"), ]

  tbl_now(recent,
    event_date = "onset_week", report_date = "report_week",
    strata = if (strata) "gender" else NULL,
    verbose = FALSE
  )
}

# Count data carrying far more cases than it has rows: the shape that makes a
# row-counting engine silently wrong.
counts_tbl_now <- function(strata = FALSE) {
  data <- tidyr::expand_grid(
    event_date = as.Date("2020-01-06") + 7 * (0:9),
    delay = 0:2,
    sex = c("F", "M")
  ) |>
    dplyr::mutate(
      report_date = .data$event_date + 7 * .data$delay,
      n = as.integer(100 - 20 * .data$delay)
    ) |>
    dplyr::select("event_date", "report_date", "sex", "n")

  if (!strata) {
    data <- data |>
      dplyr::group_by(.data$event_date, .data$report_date) |>
      dplyr::summarise(n = sum(.data$n), .groups = "drop")
  }

  tbl_now(data,
    event_date = "event_date", report_date = "report_date",
    case_count = "n", data_type = "count-incidence",
    strata = if (strata) "sex" else NULL, verbose = FALSE
  )
}

test_that("baselinenowcast produces draws on the object's own event dates", {
  skip_on_cran()
  skip_if_not_installed("baselinenowcast")

  x <- backend_tbl_now()
  set.seed(20260824)
  nowcast <- suppressWarnings(
    run_nowcast(x, engine_baselinenowcast(draws = 100), verbose = FALSE)
  )

  expect_true(is_tbl_nowcast(nowcast))
  expect_equal(nowcast@method, "baselinenowcast")
  expect_false(is.null(nowcast@draws))
  expect_equal(length(unique(nowcast@draws$.draw)), 100)

  # The predictions run on the object's own weekly grid and REACH the `now`.
  # They are not confined to the weeks that carry rows: a line list cannot
  # express a zero week, so the newest weeks may have none at all -- and those
  # are exactly the weeks a nowcast exists to estimate.
  dates <- sort(unique(nowcast@predictions$onset_week))
  expect_s3_class(dates, "Date")
  expect_gte(min(dates), min(x$onset_week))
  expect_equal(max(dates), get_now(x))
  expect_true(all(as.integer(diff(dates)) == 7L))

  # Scoring the object against the data it was fitted on must line up
  scores <- score_nowcast(nowcast)
  expect_gt(nrow(scores), 0)
  expect_false(any(is.na(scores$wis)))

  # ...and so must `tidy()`, which is the user's way into the same numbers
  tidied <- tidy(nowcast)
  expect_equal(unique(tidied$engine), "baselinenowcast")
  expect_equal(unique(tidied$level), 0.95)
  expect_equal(nrow(tidied), length(unique(nowcast@predictions$onset_week)))
})

test_that("baselinenowcast nowcasts each stratum separately", {
  skip_on_cran()
  skip_if_not_installed("baselinenowcast")

  x <- backend_tbl_now(strata = TRUE)
  set.seed(20260824)
  nowcast <- suppressWarnings(
    run_nowcast(x, engine_baselinenowcast(draws = 50), verbose = FALSE)
  )

  expect_equal(nowcast@strata, "gender")
  expect_setequal(unique(nowcast@predictions$gender), unique(x$gender))
  expect_true("gender" %in% colnames(nowcast@draws))

  # The strata survive into `tidy()` as labels, one block each
  expect_setequal(unique(tidy(nowcast)$stratum), as.character(unique(x$gender)))
})

test_that("baselinenowcast works on a grouped tbl_now", {
  skip_on_cran()
  skip_if_not_installed("baselinenowcast")

  # A grouped_tbl_now is a DIFFERENT class from a tbl_now (DEVELOPMENT_SKILL
  # section 8): the engine must accept it, and the strata dispatch must not
  # decide the answer differs because of an incidental grouping.
  x <- backend_tbl_now(strata = TRUE)

  set.seed(20260824)
  nc_grouped <- suppressWarnings(
    run_nowcast(
      x |> dplyr::group_by(gender),
      engine_baselinenowcast(draws = 25), verbose = FALSE
    )
  )
  set.seed(20260824)
  nc_ungrouped <- suppressWarnings(
    run_nowcast(x, engine_baselinenowcast(draws = 25), verbose = FALSE)
  )

  expect_true(is_tbl_nowcast(nc_grouped))
  expect_equal(
    dplyr::arrange(as.data.frame(tidy(nc_grouped)), stratum, event_date),
    dplyr::arrange(as.data.frame(tidy(nc_ungrouped)), stratum, event_date)
  )
})

test_that("baselinenowcast passes `strata_sharing` through to the backend", {
  skip_on_cran()
  skip_if_not_installed("baselinenowcast")

  x <- backend_tbl_now(strata = TRUE)

  # `strata_sharing = "delay"` shares one delay PMF across strata; the fit
  # still returns per-stratum draws in the same schema. The point of the test
  # is that the argument is accepted and that both fits produce comparable
  # tidy output, not that the numbers agree -- sharing is a modelling choice.
  set.seed(20260824)
  nc_none <- suppressWarnings(
    run_nowcast(x, engine_baselinenowcast(draws = 25, strata_sharing = "none"),
                verbose = FALSE)
  )
  set.seed(20260824)
  nc_delay <- suppressWarnings(
    run_nowcast(x, engine_baselinenowcast(draws = 25, strata_sharing = "delay"),
                verbose = FALSE)
  )

  expect_setequal(unique(tidy(nc_delay)$stratum), as.character(unique(x$gender)))
  expect_setequal(unique(tidy(nc_delay)$stratum), unique(tidy(nc_none)$stratum))
})

test_that("two baselinenowcast fits can be ensembled", {
  skip_on_cran()
  skip_if_not_installed("baselinenowcast")

  x <- backend_tbl_now()
  set.seed(20260824)
  members <- lapply(1:2, function(i) {
    suppressWarnings(run_nowcast(x, engine_baselinenowcast(draws = 100), verbose = FALSE))
  })

  ensemble <- nowcast_ensemble(a = members[[1]], b = members[[2]], verbose = FALSE)
  pooled <- nowcast_ensemble(
    a = members[[1]], b = members[[2]],
    type = "linear_pool", n_draws = 200, verbose = FALSE
  )

  expect_true(is_tbl_nowcast(ensemble))
  expect_equal(nrow(ensemble@predictions), nrow(members[[1]]@predictions))
  expect_equal(length(unique(pooled@draws$.draw)), 200)
})

# NobBS -----------------------------------------------------------------------

test_that("NobBS is handed one row per CASE, not one row per count row", {
  skip_on_cran()
  skip_if_not_installed("NobBS")

  x <- counts_tbl_now()
  total_cases <- sum(x$n)
  expect_lt(nrow(x), total_cases) # the setup only means anything if this holds

  seen <- NULL
  local_mocked_bindings(
    NobBS = function(data, ...) {
      seen <<- data
      list(estimates = data.frame(
        onset_date = unique(data$onset_date), estimate = 1,
        q_0.5 = 1, lower = 0, upper = 2
      ))
    },
    .package = "NobBS"
  )

  suppressWarnings(run_nowcast(x, engine_nobbs(), verbose = FALSE))

  # THE failure this converter exists to prevent: 30 rows carrying 1,800 cases
  # nowcast as 30 cases, with no error and an answer 60 times too small.
  expect_equal(nrow(seen), total_cases)
  expect_true(all(c("onset_date", "report_date") %in% colnames(seen)))
  expect_s3_class(seen$onset_date, "Date")
})

test_that("NobBS is told the quantile levels that were asked for", {
  skip_on_cran()
  skip_if_not_installed("NobBS")

  x <- counts_tbl_now()
  seen <- NULL
  local_mocked_bindings(
    NobBS = function(data, ..., specs) {
      seen <<- specs
      list(estimates = data.frame(
        onset_date = unique(data$onset_date), estimate = 1, q_0.5 = 1
      ))
    },
    .package = "NobBS"
  )

  # NobBS reports whichever quantiles it is given at FIT time, so the levels have
  # to reach `specs` -- they cannot be recovered afterwards.
  suppressWarnings(
    run_nowcast(x, engine_nobbs(quantile_levels = c(0.1, 0.5, 0.9)), verbose = FALSE)
  )
  expect_equal(seen$quantiles, c(0.1, 0.5, 0.9))

  # An explicit `specs$quantiles` still wins
  suppressWarnings(run_nowcast(
    x,
    engine_nobbs(
      specs = list(quantiles = c(0.25, 0.75)),
      quantile_levels = c(0.1, 0.5, 0.9)
    ),
    verbose = FALSE
  ))
  expect_equal(seen$quantiles, c(0.25, 0.75))
})

test_that("a single stratum routes NobBS through NobBS.strat()", {
  skip_on_cran()
  skip_if_not_installed("NobBS")

  x <- counts_tbl_now(strata = TRUE)
  seen <- NULL
  local_mocked_bindings(
    NobBS.strat = function(data, ..., strata) {
      seen <<- list(data = data, strata = strata)
      dates <- unique(data$onset_date)
      list(estimates = data.frame(
        onset_date = rep(dates, 2),
        stratum = rep(c("F", "M"), each = length(dates)),
        estimate = 1, q_0.5 = 1
      ))
    },
    .package = "NobBS"
  )

  nowcast <- suppressWarnings(run_nowcast(x, engine_nobbs(), verbose = FALSE))

  # `tbl_now_to_nobbs()` builds the single column `NobBS.strat()` takes, and the
  # engine hands over that column whether there is one declared stratum or six.
  # Passing "sex" directly (as this did before 0.22.0) worked only in the
  # one-stratum case, and left the engine carrying its own copy of the pasting
  # logic for every other case.
  expect_equal(seen$strata, "strata")
  expect_equal(seen$data$strata, as.character(seen$data$sex))
  expect_equal(nrow(seen$data), sum(x$n))
  # NobBS.strat() calls the column `stratum`; the nowcast must report it under
  # the name the `tbl_now` declared, or the strata cannot be joined to anything.
  expect_equal(nowcast@strata, "sex")
  expect_true("sex" %in% colnames(nowcast@predictions))
  expect_setequal(unique(nowcast@predictions$sex), c("F", "M"))
})

test_that("NobBS refuses a grid it cannot model", {
  skip_on_cran()
  skip_if_not_installed("NobBS")

  monthly <- tbl_now(
    data.frame(
      event_date = as.Date(c("2020-01-01", "2020-02-01")),
      report_date = as.Date(c("2020-02-01", "2020-03-01"))
    ),
    event_date = "event_date", report_date = "report_date",
    event_units = "months", report_units = "months",
    data_type = "linelist", verbose = FALSE
  )

  expect_error(run_nowcast(monthly, engine_nobbs(), verbose = FALSE), "event units")
})

# surveillance ----------------------------------------------------------------

test_that("surveillance gets a line list and a grid that reaches `now`", {
  skip_on_cran()
  skip_if_not_installed("surveillance")

  x <- counts_tbl_now()
  seen <- NULL
  local_mocked_bindings(
    nowcast = function(now, when, data, ..., D, control) {
      seen <<- list(now = now, when = when, data = data, D = D, control = control)
      structure(list(), class = "stsNC")
    },
    .package = "surveillance"
  )

  suppressWarnings(nowcast_fit(engine_surveillance(), x, verbose = FALSE))

  expect_equal(nrow(seen$data), sum(x$n))
  expect_true(all(c("dHospital", "dReport") %in% colnames(seen$data)))
  expect_equal(seen$now, get_now(x))
  # A line list cannot express a zero week -- no rows -- so `dRange` has to be
  # handed over explicitly or `surveillance` stops at the last week that
  # happened to carry a report.
  expect_equal(max(seen$control$dRange), get_now(x))
  expect_true(isTRUE(seen$control$predPMF))
  expect_equal(seen$D, as.integer(ceiling(max(x$.delay))))
  expect_length(seen$when, seen$D + 1L)

  expect_error(
    nowcast_fit(engine_surveillance(), x, control = list(alpha = c(0.1, 0.2)), verbose = FALSE),
    "single probability"
  )
})

test_that("surveillance is fitted once per stratum", {
  skip_on_cran()
  skip_if_not_installed("surveillance")

  x <- counts_tbl_now(strata = TRUE)
  seen <- list()
  local_mocked_bindings(
    nowcast = function(now, when, data, ...) {
      seen[[length(seen) + 1L]] <<- data
      structure(list(), class = "stsNC")
    },
    .package = "surveillance"
  )

  fit <- suppressWarnings(nowcast_fit(engine_surveillance(), x, verbose = FALSE))

  # `surveillance::nowcast()` models ONE series and has no strata argument, so
  # two strata must mean two fits, each carrying only its own cases.
  expect_length(seen, 2)
  expect_s3_class(fit, "surveillance_strata")
  expect_named(fit, c("F", "M"))
  expect_equal(sum(vapply(seen, nrow, integer(1))), sum(x$n))
})

test_that("surveillance's predictions come from tidy(), keeping its own width", {
  skip_if_not_installed("surveillance")

  x <- counts_tbl_now(strata = TRUE)
  dates <- sort(unique(x$event_date))

  # `tidy.stsNC()` reads the interval width off the fit's `pi` slot; mocking
  # `tidy()` here checks that the backend USES that answer rather than
  # re-deriving one, which is where the audited bugs came from.
  local_mocked_bindings(
    tidy = function(x, ...) {
      dplyr::tibble(
        event_date = dates, stratum = "all",
        estimate = 100, conf.low = 60, conf.high = 150,
        level = 0.8, engine = "surveillance"
      )
    },
    .package = "tbl.now"
  )

  fit <- structure(
    list(F = structure(list(), class = "stsNC"), M = structure(list(), class = "stsNC")),
    class = "surveillance_strata"
  )
  tidied <- suppressWarnings(
    nowcast_tidy(engine_surveillance(), fit, x,
      quantile_levels = nowcast_quantile_levels()
    )
  )

  # An 80% interval means the 0.1 and 0.9 quantiles -- not the 0.025/0.975 the
  # default levels ask for, which this engine simply does not have.
  expect_setequal(unique(tidied$predictions$.quantile_level), c(0.1, 0.5, 0.9))
  expect_null(tidied$draws)
  expect_setequal(unique(tidied$predictions$sex), c("F", "M"))
})

test_that("a backend that reports one interval says what it cannot report", {
  skip_on_cran()
  skip_if_not_installed("surveillance")

  x <- counts_tbl_now()
  tidied <- dplyr::tibble(
    event_date = sort(unique(x$event_date)), stratum = "all",
    estimate = 10, conf.low = 5, conf.high = 20, level = 0.95,
    engine = "surveillance"
  )

  expect_warning(
    result <- .tidy_to_predictions(
      tidied, x, nowcast_quantile_levels(), "surveillance"
    ),
    "cannot report"
  )
  expect_setequal(
    unique(result$predictions$.quantile_level), c(0.025, 0.5, 0.975)
  )

  # Asking only for what it has is silent
  expect_silent(
    .tidy_to_predictions(tidied, x, c(0.025, 0.5, 0.975), "surveillance")
  )

  # No interval at all: the median survives, nothing is invented around it
  no_interval <- dplyr::mutate(
    tidied, conf.low = NA_real_, conf.high = NA_real_, level = NA_real_
  )
  bare <- suppressWarnings(
    .tidy_to_predictions(no_interval, x, nowcast_quantile_levels(), "surveillance")
  )
  expect_equal(unique(bare$predictions$.quantile_level), 0.5)
})

test_that("surveillance honours default and custom quantile_levels from predPMF", {
  # Build a realistic `stsNC`-shaped stub with a discrete PMF over 0:20
  # (each date has support 0..20, uniform over 10..19 -> probabilities 0.1 each).
  make_sts_stub <- function(dates, method_name = "bayes.notrunc.bnb", offset_shift = 0) {
    pmf <- c(rep(0, 10), rep(0.1, 10), 0)
    pred_pmf <- stats::setNames(
      lapply(seq_along(dates), function(i) stats::setNames(list(pmf), method_name)),
      as.character(dates + offset_shift)
    )
    structure(
      list(
        predPMF = pred_pmf,
        control = list(method = method_name, N.tInf.support = 0:20)
      ),
      class = "stsNC"
    )
  }

  x <- counts_tbl_now()
  dates <- tail(sort(unique(x$event_date)), 3L)
  fit <- make_sts_stub(dates)

  # Default `quantile_levels` (`nowcast_quantile_levels()`) are all computed
  # without warning instead of collapsing to three.
  expect_no_warning(
    res_default <- nowcast_tidy(
      engine_surveillance(), fit, x,
      quantile_levels = nowcast_quantile_levels()
    )
  )
  expect_null(res_default$draws)
  expect_equal(
    sort(unique(res_default$predictions$.quantile_level)),
    nowcast_quantile_levels()
  )
  expect_equal(nrow(res_default$predictions), length(dates) * length(nowcast_quantile_levels()))

  # Custom `quantile_levels` (including non-symmetric levels) are honoured.
  expect_no_warning(
    res_custom <- nowcast_tidy(
      engine_surveillance(quantile_levels = c(0.1, 0.2)), fit, x,
      quantile_levels = c(0.1, 0.2)
    )
  )
  expect_equal(sort(unique(res_custom$predictions$.quantile_level)), c(0.1, 0.2))
  # On uniform 10..19, P(N <= 10) = 0.1 and P(N <= 11) = 0.2, so `cumsum > q`
  # gives 11 for q = 0.1 and 12 for q = 0.2.
  expect_equal(
    res_custom$predictions$.value[res_custom$predictions$.quantile_level == 0.1],
    rep(11, length(dates))
  )
  expect_equal(
    res_custom$predictions$.value[res_custom$predictions$.quantile_level == 0.2],
    rep(12, length(dates))
  )

  # Stratified and grouped `tbl_now` preserve all strata and agree with ungrouped.
  x_strat <- counts_tbl_now(strata = TRUE)
  fit_strat <- structure(
    list(F = make_sts_stub(dates), M = make_sts_stub(dates)),
    class = "surveillance_strata"
  )
  res_strat <- nowcast_tidy(
    engine_surveillance(quantile_levels = c(0.1, 0.2)), fit_strat, x_strat,
    quantile_levels = c(0.1, 0.2)
  )
  res_grouped <- nowcast_tidy(
    engine_surveillance(quantile_levels = c(0.1, 0.2)), fit_strat,
    dplyr::group_by(x_strat, sex),
    quantile_levels = c(0.1, 0.2)
  )
  expect_setequal(unique(res_strat$predictions$sex), c("F", "M"))
  expect_equal(res_grouped$predictions, res_strat$predictions)

  # Sunday-start weekly series restores the weekday offset from Monday keys.
  sundays <- as.Date("2022-01-02") + 7 * (0:3)
  x_sun <- tbl_now(
    data.frame(event_date = sundays, report_date = sundays, n = 10L),
    event_date = "event_date", report_date = "report_date",
    case_count = "n", data_type = "count-incidence", units = "weeks",
    verbose = FALSE
  )
  fit_sun <- make_sts_stub(sundays, offset_shift = -6)
  res_sun <- nowcast_tidy(
    engine_surveillance(quantile_levels = c(0.1, 0.2)), fit_sun, x_sun,
    quantile_levels = c(0.1, 0.2)
  )
  expect_true(all(format(res_sun$predictions$event_date, "%u") == "7"))
  expect_setequal(unique(res_sun$predictions$event_date), sundays)

  # `.stsNC_quantiles()` extracts `q*` columns when predPMF is present, and
  # refuses when predPMF is absent.
  qcols <- .stsNC_quantiles(fit, dates, c(0.1, 0.2))
  expect_named(qcols, c("q10", "q20"))
  expect_equal(qcols$q10, rep(11, length(dates)))
  expect_equal(qcols$q20, rep(12, length(dates)))
  expect_error(
    .stsNC_quantiles(structure(list(), class = "stsNC"), dates, c(0.1, 0.2)),
    "predPMF"
  )

  # Edge cases in `.surveillance_pmf_quantiles()`: q = 0, q = 1, truncated tail, NA PMF.
  pmf_edge <- c(0, 0.2, 0.8, 0)
  expect_equal(.surveillance_pmf_quantiles(pmf_edge, 0:3, c(0, 0.5, 1)), c(1, 2, 2))
  expect_equal(.surveillance_pmf_quantiles(c(0.5, 0.4), 0:1, 0.95), 1)
  expect_equal(.surveillance_pmf_quantiles(c(NA_real_, 0.5), 0:1, 0.5), NA_real_)

  # Defensive guards: unnamed predPMF errors cleanly instead of subscript out
  # of bounds, and a NULL predPMF entry falls back via tidy() instead of
  # silently emitting NA quantile rows.
  unnamed_fit <- structure(
    list(
      predPMF = list(list(bayes.notrunc.bnb = c(0.5, 0.5))),
      control = list(method = "bayes.notrunc.bnb", N.tInf.support = 0:1)
    ),
    class = "stsNC"
  )
  expect_false(.has_usable_surveillance_pmf(unnamed_fit))
  expect_error(
    .surveillance_pmf_predictions(list(all = unnamed_fit), x, c(0.1, 0.5), offset = 0L),
    "YYYY-MM-DD"
  )

  null_entry_fit <- structure(
    list(
      predPMF = stats::setNames(list(NULL), as.character(dates[1])),
      control = list(method = "bayes.notrunc.bnb", N.tInf.support = 0:1)
    ),
    class = "stsNC"
  )
  expect_false(.has_usable_surveillance_pmf(null_entry_fit))
  expect_error(
    .stsNC_quantiles(null_entry_fit, dates[1], c(0.1, 0.5)),
    "missing"
  )
  local_mocked_bindings(
    tidy = function(x, ...) {
      dplyr::tibble(
        event_date = dates, stratum = "all",
        estimate = 10, conf.low = 5, conf.high = 15,
        level = 0.95, engine = "surveillance"
      )
    },
    .package = "tbl.now"
  )
  expect_warning(
    fallback <- nowcast_tidy(
      engine_surveillance(), null_entry_fit, x,
      quantile_levels = nowcast_quantile_levels()
    ),
    "cannot report"
  )
  expect_false(anyNA(fallback$predictions$.value))
})

test_that("run_nowcast(surveillance) honours default and custom quantile_levels", {
  skip_on_cran()
  skip_if_not_installed("surveillance")

  x <- counts_tbl_now()

  # `tbl_now_to_surveillance()` warns when expanding counts and `surveillance`
  # warns when snapping weekly dates; `nowcast_tidy()` itself must not emit a
  # dropped-quantile warning.
  fit_default <- suppressWarnings(suppressMessages(
    nowcast_fit(engine_surveillance(D = 2), x, verbose = FALSE)
  ))
  expect_no_warning(
    tidied_default <- nowcast_tidy(
      engine_surveillance(D = 2), fit_default, x,
      quantile_levels = nowcast_quantile_levels()
    )
  )
  expect_equal(
    sort(unique(tidied_default$predictions$.quantile_level)),
    nowcast_quantile_levels()
  )

  # PMF quantiles at 0.5, 0.025, 0.975 match surveillance's own upperbound() and @pi.
  nc_default <- suppressWarnings(suppressMessages(
    run_nowcast(x, engine_surveillance(D = 2), verbose = FALSE)
  ))
  keep <- !is.na(as.numeric(surveillance::upperbound(nc_default@fit)))
  preds <- nc_default@predictions
  expect_equal(
    preds$.value[preds$.quantile_level == 0.5],
    as.numeric(surveillance::upperbound(nc_default@fit))[keep]
  )
  expect_equal(
    preds$.value[preds$.quantile_level == 0.025],
    as.numeric(nc_default@fit@pi[keep, 1L, 1L])
  )
  expect_equal(
    preds$.value[preds$.quantile_level == 0.975],
    as.numeric(nc_default@fit@pi[keep, 1L, 2L])
  )

  # Custom non-symmetric quantile levels work end-to-end.
  expect_no_warning(
    tidied_custom <- nowcast_tidy(
      engine_surveillance(D = 2, quantile_levels = c(0.1, 0.2)),
      fit_default, x,
      quantile_levels = c(0.1, 0.2)
    )
  )
  expect_equal(sort(unique(tidied_custom$predictions$.quantile_level)), c(0.1, 0.2))

  nc_custom <- suppressWarnings(suppressMessages(
    run_nowcast(
      x,
      engine_surveillance(D = 2, quantile_levels = c(0.1, 0.2)),
      verbose = FALSE
    )
  ))
  expect_equal(sort(unique(nc_custom@predictions$.quantile_level)), c(0.1, 0.2))

  # Scalar control$alpha = 0.1 keeps 90% @pi while still reporting all default quantiles.
  nc_alpha <- suppressWarnings(suppressMessages(
    run_nowcast(
      x,
      engine_surveillance(D = 2, control = list(alpha = 0.1)),
      verbose = FALSE
    )
  ))
  expect_equal(unique(tidy(nc_alpha@fit)$level), 0.9)
  expect_equal(
    sort(unique(nc_alpha@predictions$.quantile_level)),
    nowcast_quantile_levels()
  )

  tidied_fit <- tidy(nc_default@fit, probs = c(0.1, 0.2))
  expect_true(all(c("q10", "q20") %in% names(tidied_fit)))

  # Daily line list produces zero warnings across the whole run_nowcast() call.
  x_daily <- engine_fixture(units = "days", data_type = "linelist", n_periods = 20L)
  expect_no_warning(
    nc_daily <- run_nowcast(
      x_daily,
      engine_surveillance(quantile_levels = c(0.1, 0.2)),
      verbose = FALSE
    )
  )
  expect_equal(sort(unique(nc_daily@predictions$.quantile_level)), c(0.1, 0.2))
})

test_that("nowcast_backtest() compares baselinenowcast and surveillance at default quantiles", {
  skip_on_cran()
  skip_if_not_installed("surveillance")
  skip_if_not_installed("baselinenowcast")

  x <- counts_tbl_now()
  bt <- suppressWarnings(suppressMessages(
    nowcast_backtest(
      x,
      engine_baselinenowcast(draws = 25),
      engine_surveillance(D = 2),
      now_dates = tail(sort(unique(x$report_date)), 2L),
      seed = 20260827,
      verbose = FALSE
    )
  ))
  expect_setequal(bt$methods, c("baselinenowcast", "surveillance"))
  expect_equal(
    sort(unique(bt$predictions$.quantile_level[bt$predictions$.method == "surveillance"])),
    nowcast_quantile_levels()
  )
})

# EpiNow2 ---------------------------------------------------------------------

test_that("EpiNow2 uses estimate_infections(), and regional_epinow() for strata", {
  skip_on_cran()
  skip_if_not_installed("EpiNow2")

  x <- counts_tbl_now()
  seen <- NULL
  local_mocked_bindings(
    estimate_infections = function(data, ...) {
      seen <<- data
      structure(list(), class = "estimate_infections")
    },
    .package = "EpiNow2"
  )

  fit <- nowcast_fit(engine_epinow2(), x, verbose = FALSE)

  expect_s3_class(fit, "estimate_infections")
  # `tbl_now_to_EpiNow2()`'s `estimate_infections` target: a date/confirm series
  # laid on EpiNow2's daily grid, because it has no `timestep` argument.
  expect_true(all(c("date", "confirm") %in% colnames(seen)))

  regional_seen <- NULL
  local_mocked_bindings(
    regional_epinow = function(data, ...) {
      regional_seen <<- data
      list(regional = list())
    },
    .package = "EpiNow2"
  )

  stratified <- nowcast_fit(
    engine_epinow2(), counts_tbl_now(strata = TRUE), verbose = FALSE
  )

  expect_true("region" %in% colnames(regional_seen))
  expect_setequal(unique(regional_seen$region), c("F", "M"))
  expect_named(stratified, "regional")
})

test_that("EpiNow2 engine surfaces censored-report handling", {
  skip_if_not_installed("EpiNow2")

  x <- engine_fixture(
    units = "days", data_type = "count-incidence", censored = TRUE,
    n_periods = 20L
  )
  seen <- NULL
  local_mocked_bindings(
    estimate_infections = function(data, ...) {
      seen <<- data
      structure(list(), class = "estimate_infections")
    },
    .package = "EpiNow2"
  )

  warnings <- character()
  withCallingHandlers(
    suppressMessages(nowcast_fit(engine_epinow2(), x, verbose = FALSE)),
    warning = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )

  expect_true(any(grepl("censor", warnings, ignore.case = TRUE)))
  expect_false("is_censored_report" %in% colnames(seen))
})

test_that("EpiNow2 engine maps supported report temporal effects to obs_opts", {
  skip_on_cran()
  skip_if_not_installed("EpiNow2")

  x <- counts_tbl_now() |>
    add_temporal_effects(
      temporal_effects(day_of_week = TRUE), date_type = "report_date"
    )
  seen_args <- NULL
  local_mocked_bindings(
    estimate_infections = function(data, ...) {
      seen_args <<- list(...)
      structure(list(), class = "estimate_infections")
    },
    .package = "EpiNow2"
  )

  suppressWarnings(nowcast_fit(engine_epinow2(), x, verbose = FALSE))

  expect_s3_class(seen_args$obs, "obs_opts")
  expect_true(seen_args$obs$week_effect)
})

test_that("EpiNow2 engine does not overwrite an explicit obs option", {
  skip_on_cran()
  skip_if_not_installed("EpiNow2")

  x <- counts_tbl_now() |>
    add_temporal_effects(
      temporal_effects(day_of_week = TRUE), date_type = "report_date"
    )
  explicit_obs <- EpiNow2::obs_opts(week_effect = FALSE)
  seen_args <- NULL
  local_mocked_bindings(
    estimate_infections = function(data, ...) {
      seen_args <<- list(...)
      structure(list(), class = "estimate_infections")
    },
    .package = "EpiNow2"
  )

  suppressWarnings(
    nowcast_fit(engine_epinow2(obs = explicit_obs), x, verbose = FALSE)
  )

  expect_identical(seen_args$obs, explicit_obs)
})

test_that("EpiNow2 engine warns when explicit obs shadows a declared week effect", {
  skip_on_cran()
  skip_if_not_installed("EpiNow2")

  # A declared report-date `day_of_week` effect is normally applied through
  # `obs = obs_opts(week_effect = TRUE)`. If the user passes their own `obs`,
  # the engine leaves it alone (by design, and the test above pins that) --
  # but the declared effect then goes nowhere, and used to disappear
  # silently. It must warn.
  x <- counts_tbl_now() |>
    add_temporal_effects(
      temporal_effects(day_of_week = TRUE), date_type = "report_date"
    )
  local_mocked_bindings(
    estimate_infections = function(data, ...) {
      structure(list(), class = "estimate_infections")
    },
    .package = "EpiNow2"
  )

  warnings <- character()
  withCallingHandlers(
    suppressMessages(nowcast_fit(
      engine_epinow2(obs = EpiNow2::obs_opts(week_effect = FALSE)),
      x, verbose = FALSE
    )),
    warning = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("day_of_week", warnings)))
  expect_true(any(grepl("obs", warnings)))
})

# The .quietly_if silencer used to swallow warnings ---------------------------
#
# DEVELOPMENT_SKILL section 9: a Stan fit that does not converge does not
# error, it returns numbers, and a wrapper that hides divergent-transition
# and low-ESS warnings turns a broken fit into a cached one. The silencer
# captures stdout and the message stream so external constructors (surveillance
# / JAGS / cat()-progress) do not chatter, but warnings must survive.

test_that(".epinow2_unwrap reaches the fit without tripping defunct `$estimates`", {
  skip_on_cran()
  # EpiNow2 1.9.0 made `epinow()$estimates` DEFUNCT and made the `epinow`
  # object inherit from `estimate_infections`, so `x$estimates %||% x` --
  # which was the pre-existing idiom -- errors on the LHS before `%||%` can
  # pick the RHS. This was caught by test-engines-matrix.R fitting real
  # EpiNow2 models and finding all twelve 2-strata shapes broken with
  # "epinow()$estimates was deprecated in EpiNow2 1.9.0 and is now defunct".

  # 1.9.0 shape: an epinow object IS an estimate_infections.
  fit <- structure(list(), class = c("epinow", "estimate_infections", "list"))
  expect_identical(tbl.now:::.epinow2_unwrap(fit), fit)

  # Pre-1.9.0 shape simulated: both `$.epinow` (defunct error) and
  # `[[.epinow` (refuses `exact = TRUE`, breaking `getElement()`) are still
  # exported, so a naive `$` unwrap OR a `getElement()` unwrap both fail. The
  # helper uses `.subset2()`, which bypasses S3 dispatch.
  fake_defunct <- function(...) {
    stop("epinow()$estimates was deprecated in EpiNow2 1.9.0 and is now defunct.",
         call. = FALSE)
  }
  wrapped <- structure(
    list(estimates = structure(list(marker = 1L), class = "estimate_infections")),
    class = c("epinow", "list")
  )
  # Local S3 methods for `$` and `[[` on `epinow` that mimic 1.9.0's traps.
  registerS3method("$", "epinow", fake_defunct, envir = globalenv())
  registerS3method("[[", "epinow", function(x, i, ...) stop("no exact= here"),
                   envir = globalenv())
  on.exit({
    if (exists("$.epinow", envir = globalenv(), inherits = FALSE)) {
      rm("$.epinow", envir = globalenv())
    }
    if (exists("[[.epinow", envir = globalenv(), inherits = FALSE)) {
      rm("[[.epinow", envir = globalenv())
    }
  }, add = TRUE)

  # `$` on this shape would error; `.epinow2_unwrap` must not touch it.
  expect_error(wrapped$estimates, "defunct")
  # But the helper reaches the fit.
  out <- tbl.now:::.epinow2_unwrap(wrapped)
  expect_s3_class(out, "estimate_infections")
  expect_equal(out$marker, 1L)
})

test_that(".quietly_if(verbose = FALSE) re-emits warnings from wrapped code", {
  skip_on_cran()
  saw <- character()
  withCallingHandlers(
    tbl.now:::.quietly_if(warning("divergent transitions"), verbose = FALSE),
    warning = function(cnd) {
      saw <<- c(saw, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("divergent transitions", saw)))
})

test_that(".quietly_if(verbose = FALSE) still swallows messages and stdout", {
  skip_on_cran()
  # Messages -- would otherwise show under `verbose = FALSE`.
  expect_message(
    tbl.now:::.quietly_if(message("progress"), verbose = FALSE), NA
  )
  # stdout -- surveillance and JAGS write here, so it must be captured. Assign
  # the result so the outer capture.output() does not auto-print `NULL` and
  # count that as escaped output.
  seen <- utils::capture.output({
    result <- tbl.now:::.quietly_if(cat("progress\n"), verbose = FALSE)
  })
  expect_length(seen, 0L)
})

test_that("EpiNow2 engine warns for unavailable temporal effects", {
  skip_on_cran()
  skip_if_not_installed("EpiNow2")

  x <- counts_tbl_now() |>
    add_temporal_effects(temporal_effects(week_of_year = TRUE))
  local_mocked_bindings(
    estimate_infections = function(data, ...) {
      structure(list(), class = "estimate_infections")
    },
    .package = "EpiNow2"
  )

  warnings <- character()
  withCallingHandlers(
    suppressMessages(nowcast_fit(engine_epinow2(), x, verbose = FALSE)),
    warning = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("Unavailable", warnings)))
  expect_true(any(grepl("temporal effects", warnings)))
})

test_that("EpiNow2's predictions come from tidy(), keeping its own width", {
  skip_on_cran()
  skip_if_not_installed("EpiNow2")

  x <- counts_tbl_now()
  dates <- sort(unique(x$event_date))

  # EpiNow2's `CrIs` is a user argument, so a default fit reports a 90% band and
  # one built with `CrIs = 0.95` reports 95%. `tidy()` reads which; the backend
  # must not overrule it.
  local_mocked_bindings(
    tidy = function(x, ...) {
      dplyr::tibble(
        event_date = dates, stratum = "all",
        estimate = 42, conf.low = 30, conf.high = 55,
        level = 0.9, engine = "EpiNow2"
      )
    },
    .package = "tbl.now"
  )

  tidied <- suppressWarnings(
    nowcast_tidy(
      engine_epinow2(), structure(list(), class = "estimate_infections"),
      x, quantile_levels = nowcast_quantile_levels()
    )
  )

  expect_setequal(unique(tidied$predictions$.quantile_level), c(0.05, 0.5, 0.95))
  expect_equal(
    tidied$predictions$.value[tidied$predictions$.quantile_level == 0.05],
    rep(30, length(dates))
  )
})

test_that("epinowcast engine wires event and report covariates into default modules", {
  skip_on_cran()
  skip_if_not_installed("epinowcast")

  x <- counts_tbl_now() |>
    dplyr::mutate(
      school_open = as.integer(event_date >= min(event_date) + 21),
      region = ifelse(event_date < min(event_date) + 35, "north", "south")
    ) |>
    add_event_covariates(school_open) |>
    add_report_covariates(region)

  preprocessed <- suppressWarnings(
    tbl_now_to_epinowcast(x, max_delay = 3, verbose = FALSE, quiet = TRUE)
  )
  args <- tbl.now:::.epinowcast_apply_role_covariates(x, preprocessed, list())

  expect_true("expectation" %in% names(args))
  expect_true("reference" %in% names(args))
  expect_true(grepl("school_open", args$expectation$formula$r, fixed = TRUE))
  expect_true(grepl("region", args$reference$formula$parametric, fixed = TRUE))

  completed <- suppressWarnings(
    tbl_now_to_epinowcast(x, max_delay = 3, preprocess = FALSE, verbose = FALSE, quiet = TRUE)
  )
  expect_true(all(c("school_open", "region") %in% colnames(completed)))
})

test_that("diseasenowcasting engine receives covariate role attributes", {
  skip_on_cran()
  skip_if_not_installed("diseasenowcasting")

  x <- counts_tbl_now() |>
    dplyr::mutate(
      school_open = as.integer(event_date >= min(event_date) + 21),
      region = ifelse(event_date < min(event_date) + 35, "north", "south")
    ) |>
    add_event_covariates(school_open) |>
    add_report_covariates(region)

  seen <- NULL
  local_mocked_bindings(
    nowcast = function(data, ...) {
      seen <<- data
      structure(list(), class = "diseasenowcasting_fit")
    },
    .package = "diseasenowcasting"
  )

  nowcast_fit(engine_diseasenowcasting(), x, verbose = FALSE)
  expect_equal(get_event_covariates(seen), "school_open")
  expect_equal(get_report_covariates(seen), "region")
})

# The catalogue ---------------------------------------------------------------

test_that("every built-in method has both extension methods registered", {
  skip_on_cran()
  builtin <- c(
    "diseasenowcasting", "baselinenowcast", "epinowcast", "surveillance",
    "EpiNow2", "NobBS"
  )
  registered_fit <- sub("^nowcast_fit\\.", "", as.character(utils::methods("nowcast_fit")))
  registered_tidy <- sub("^nowcast_tidy\\.", "", as.character(utils::methods("nowcast_tidy")))

  expect_true(all(builtin %in% registered_fit))
  expect_true(all(builtin %in% registered_tidy))

  # `nowcaster`'s converters went in 0.16.0 and its backend in 0.18.0. A leftover
  # backend would abort at fit time on `tbl_now_to_nowcaster()` and
  # `get_nowcaster_strata()`, which no longer exist.
  expect_false("nowcaster" %in% registered_fit)
  expect_false("nowcaster" %in% registered_tidy)
})

test_that("built-in method names are matched case-insensitively", {
  skip_on_cran()
  expect_equal(engine("epinow2")$name, "EpiNow2")
  expect_equal(engine("EPINOW2")$name, "EpiNow2")
  expect_equal(engine("Surveillance")$name, "surveillance")
})

# A nowcast estimates what has already happened -----------------------------
#
# `EpiNow2::estimate_infections()` also forecasts: it returns one period past the
# end of the data, so a weekly object comes back with an extra week after `now`.
# Left in, it reaches `nowcast_ensemble()` as a target no other member predicted.

test_that("predictions after `now` are dropped, with a message naming them", {
  skip_on_cran()
  x <- counts_tbl_now()
  now <- get_now(x)
  event_col <- get_event_date(x)

  # A tidied frame in the shape every engine hands to `.tidy_to_predictions()`,
  # carrying one row past `now`.
  tidied <- dplyr::tibble(
    event_date = c(now - 7, now, now + 7),
    stratum    = "all",
    estimate   = c(10, 20, 30),
    conf.low   = c(5, 15, 25),
    conf.high  = c(15, 25, 35),
    level      = 0.95,
    engine     = "EpiNow2"
  )

  # The fixture reports one interval, so the "cannot report levels" warning is
  # expected noise here; the message about `now` is what is under test.
  expect_message_quietly(
    out <- suppressWarnings(tbl.now:::.tidy_to_predictions(
      tidied, x, nowcast_quantile_levels(), "EpiNow2"
    )),
    "after"
  )
  expect_equal(max(out$predictions[[event_col]]), now)
  expect_false((now + 7) %in% out$predictions[[event_col]])
  # Everything at or before `now` survives untouched.
  expect_setequal(unique(out$predictions[[event_col]]), c(now - 7, now))
})

test_that("an engine that stops at `now` is left alone and stays silent", {
  skip_on_cran()
  x <- counts_tbl_now()
  now <- get_now(x)

  tidied <- dplyr::tibble(
    event_date = c(now - 7, now), stratum = "all",
    estimate = c(10, 20), conf.low = c(5, 15), conf.high = c(15, 25),
    level = 0.95, engine = "baselinenowcast"
  )

  expect_no_message(
    out <- suppressWarnings(tbl.now:::.tidy_to_predictions(
      tidied, x, nowcast_quantile_levels(), "baselinenowcast"
    ))
  )
  expect_equal(nrow(dplyr::distinct(out$predictions[get_event_date(x)])), 2L)
})
