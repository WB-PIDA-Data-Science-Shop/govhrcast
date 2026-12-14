# R/horizon_class.R
# =============================================================================
# S3 class: `horizon`
# =============================================================================
# Returned by simulate_horizon() and generate_scenario_matrix().
# Structure:
#   $comparison  — data.table  one row per (scenario × period)
#   $metadata    — list        policy_args + call metadata
# =============================================================================

#' Constructor for the `horizon` S3 class
#'
#' @description
#' Wraps a simulation summary table and its generating metadata into a
#' lightweight S3 object.  End-users should not call this directly; it is
#' invoked by \code{\link{simulate_horizon}}.
#'
#' @param comparison data.table.  One row per (scenario × period).  Must
#'   contain at least \code{period_start_date}, \code{period_end_date} and
#'   \code{wage_bill_end}.
#' @param metadata Named list.  Policy arguments and call context used to
#'   generate the simulation (captured via \code{match.call()} in the calling
#'   function).
#'
#' @return An object of class \code{horizon}.
#' @keywords internal
new_horizon <- function(comparison, metadata = list()) {
  stopifnot(data.table::is.data.table(comparison))
  # summary_dt is kept as a backward-compatible alias so that existing code
  # using res$summary_dt continues to work without modification.
  structure(
    list(
      comparison = comparison,
      summary_dt = comparison,   # alias — same object
      metadata   = metadata
    ),
    class = "horizon"
  )
}


#' Validate a `horizon` object
#'
#' @param x Object to check.
#' @return Invisible \code{x} if valid; stops with informative error otherwise.
#' @keywords internal
validate_horizon <- function(x) {
  if (!inherits(x, "horizon")) {
    stop("Object is not of class 'horizon'.", call. = FALSE)
  }
  if (!is.list(x) || !all(c("comparison", "metadata") %in% names(x))) {
    stop("A 'horizon' object must contain '$comparison' and '$metadata'.",
         call. = FALSE)
  }
  if (!data.table::is.data.table(x$comparison)) {
    stop("'horizon$comparison' must be a data.table.", call. = FALSE)
  }
  required_cols <- c("period_start_date", "period_end_date", "wage_bill_end")
  missing_cols  <- setdiff(required_cols, names(x$comparison))
  if (length(missing_cols) > 0L) {
    stop("'horizon$comparison' is missing required columns: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  invisible(x)
}


#' Test whether an object is a `horizon`
#'
#' @param x Any R object.
#' @return Logical scalar.
#' @export
is.horizon <- function(x) inherits(x, "horizon")


# =============================================================================
# print / format / summary methods
# =============================================================================

#' Print a `horizon` object
#'
#' @description
#' Concise console summary: scenario count, period range, and headline
#' figures for the first and last period.
#'
#' @param x A \code{horizon} object.
#' @param ... Ignored.
#' @return Invisibly returns \code{x}.
#' @export
print.horizon <- function(x, ...) {
  validate_horizon(x)
  dt <- x$comparison

  has_label   <- "scenario_label" %in% names(dt)
  n_scenarios <- if (has_label) data.table::uniqueN(dt$scenario_label) else 1L
  n_periods   <- data.table::uniqueN(dt$period_start_date)

  # From the start of the first year to the end of the last
  date_range <- c(min(dt$period_start_date, na.rm = TRUE), max(dt$period_end_date, na.rm = TRUE))

  cat("<horizon>\n")
  cat(sprintf("  Scenarios : %d\n", n_scenarios))
  cat(sprintf("  Periods   : %d  (%s \u2013 %s)\n",
              n_periods,
              format(date_range[1], "%Y-%m-%d"),
              format(date_range[2], "%Y-%m-%d")))
  cat(sprintf("  Columns   : %d\n", ncol(dt)))

  if (n_scenarios <= 4L) {
    scen_col <- if (has_label) dt$scenario_label else rep("(single)", nrow(dt))
    cat("  Scenario labels:\n")
    for (s in unique(scen_col)) cat(sprintf("    - %s\n", s))
  }

  invisible(x)
}


#' One-line summary of a `horizon` object
#'
#' @description
#' Prints the final-period wage bill and headcount for every scenario.
#'
#' @param object A \code{horizon} object.
#' @param ... Ignored.
#' @return Invisibly returns a data.table with the summary.
#' @export
summary.horizon <- function(object, ...) {
  validate_horizon(object)
  dt <- object$comparison

  keep_cols <- intersect(
    c("scenario_label", "period_end_date", "n_headcount_end",
      "wage_bill_end", "total_wage_bill_end", "allowance_cost_end",
      "pension_cost_total", "n_exits", "n_hires"),
    names(dt)
  )

  # Final period per scenario
  if ("scenario_label" %in% names(dt)) {
    out <- dt[dt[, .I[which.max(period_end_date)], by = "scenario_label"]$V1, ..keep_cols]
  } else {
    out <- dt[nrow(dt), ..keep_cols]
  }

  print(out)
  invisible(out)
}


# =============================================================================
# Stacking several runs
# =============================================================================

#' Stack Multiple Projection Runs for Plotting
#'
#' @description
#' Puts the microdata of several [simulate_horizon()] runs into one contract, one
#' personnel and one allowance table, ready for govhr's `compute_*()` and
#' `plot_*()` functions to compare the scenarios side by side. Each table holds
#' your observed history once, then every run's projected years.
#'
#' @param ... Runs from [simulate_horizon()], each made with
#'   `define_output_control(scenario_name = ..., return_microdata = TRUE)`.
#'   Every run needs its own `scenario_name`: it is the name govhr shows in chart
#'   legends. Run them from the same data, the same `baseline_date` and the
#'   same `n_periods`, so every scenario covers the same years (and the same
#'   `seed`, so differences come from the policies, not from random
#'   selection). To stack a list of runs, use `do.call(stack_horizons, runs)`.
#' @param ref_date_col Character. The snapshot date column in the runs' tables.
#'   Default `"ref_date"`, the name govhr's analysis functions read.
#'
#' @return A list of three data.tables: `contract_dt`, `personnel_dt` and
#'   `allowance_dt` (`NULL` when no run has allowances). Each has a `scenario`
#'   column:
#'   * `NA` on your observed rows, up to `baseline_date`, which appear once;
#'   * the run's `scenario_name` on its projected rows, which follow run by run
#'     in the order given.
#'
#'   govhr reads `NA` rows as history, and starts every scenario's series from
#'   the last observed date. These are person-level data: handle them like the
#'   input microdata before saving or sharing them.
#'
#' @details
#' It stops with an error when:
#' * a run is not from [simulate_horizon()], or has no microdata;
#' * a run has no `scenario_name`, or two runs share one;
#' * the runs start from different `baseline_date`s, or hold a different number
#'   of observed rows in a table (they were made from different data);
#' * the runs simulate different numbers of years (`n_periods`): govhr would give
#'   a shorter run empty years where the longer runs continue, and read them as
#'   everyone leaving;
#' * a table's observed rows end before `baseline_date` (e.g. personnel data with
#'   no snapshot at that date), since govhr would start that table's forecast too
#'   early.
#'
#' Don't pass the stacked tables back to [simulate_horizon()], or to govhr's
#' person-level panel functions (e.g. `govhr::detect_movement()`): they don't
#' know the `scenario` column.
#'
#' @seealso [simulate_horizon()]; [define_output_control()] to name a run.
#'
#' @examples
#' \donttest{
#' sim_start <- as.Date("2012-09-01")
#' hist_c <- bra_hrmis_contract[ref_date <= sim_start]
#' hist_p <- bra_hrmis_personnel[ref_date <= sim_start]
#' salary_scale <- hist_c[ref_date == sim_start & !is.na(base_salary_lcu),
#'                        .(base_salary_lcu = mean(base_salary_lcu)), by = est_id]
#' run <- function(name, hiring_policy) {
#'   simulate_horizon(hist_c, hist_p, salary_scale, n_periods = 3L,
#'     baseline_date = sim_start, retirement_policy = NULL,
#'     hiring_policy = hiring_policy,
#'     column_spec_args = define_column_spec(salary_cols = "base_salary_lcu"),
#'     output_control_args = define_output_control(scenario_name = name,
#'                                                 return_microdata = TRUE),
#'     seed = 1L)
#' }
#' stacked <- stack_horizons(
#'   run("Status quo", design_hiring_policy_status_quo(group_cols = "est_id")),
#'   run("Hiring freeze", NULL)
#' )
#' stacked$contract_dt[, .N, by = .(ref_date, scenario)]
#' }
#' @export
stack_horizons <- function(..., ref_date_col = "ref_date") {
  runs <- list(...)
  .check_stackable(runs, ref_date_col)

  labels        <- vapply(runs, function(run) run$metadata$scenario_name, character(1))
  baseline_date <- runs[[1L]]$metadata$policy_args$baseline_date

  list(
    contract_dt  = .stack_table(runs, "contract_dt",  labels, baseline_date, ref_date_col),
    personnel_dt = .stack_table(runs, "personnel_dt", labels, baseline_date, ref_date_col),
    allowance_dt = .stack_table(runs, "allowance_dt", labels, baseline_date, ref_date_col)
  )
}

#' Stack One Table From Several Runs
#'
#' @description
#' Builds one of [stack_horizons()]'s tables: the history once, from the first
#' run that has the table, with `scenario` set to `NA`; then each run's
#' simulated years, with `scenario` set to its label. Rows dated after
#' `baseline_date` are the simulated years. The runs passed in are not changed.
#'
#' @param runs List of `horizon` objects, already checked by
#'   [.check_stackable()].
#' @param table Character. Which table: `"contract_dt"`, `"personnel_dt"` or
#'   `"allowance_dt"`.
#' @param labels Character, one per run: each run's `scenario_name`.
#' @param baseline_date Date. Where the runs' projections start.
#' @param ref_date_col Character. The snapshot date column.
#' @return A data.table with a `scenario` column, or `NULL` when no run has the
#'   table.
#' @keywords internal
.stack_table <- function(runs, table, labels, baseline_date, ref_date_col) {
  pieces <- list()
  for (i in seq_along(runs)) {
    dt <- runs[[i]][[table]]
    if (is.null(dt)) next   # this run has no such table, e.g. no allowances

    is_history <- dt[[ref_date_col]] <= baseline_date

    # The history once, from the first run: every run holds the same rows up to baseline_date
    if (length(pieces) == 0L) {
      pieces <- c(pieces, list(dt[is_history][, scenario := NA_character_]))
    }
    # Then this run's simulated years, under its label
    pieces <- c(pieces, list(dt[!is_history][, scenario := labels[i]]))
  }
  if (length(pieces) == 0L) return(NULL)
  data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE)
}

#' Check That Several Runs Can Be Stacked
#'
#' @description
#' The rules [stack_horizons()] enforces so the stacked tables hold one history
#' that govhr can read: each run is a `horizon` with microdata and its own
#' `scenario_name`; all runs start from the same `baseline_date` and simulate
#' the same number of years (`n_periods`); and in each
#' table they hold the same number of observed rows (up to `baseline_date`),
#' ending at `baseline_date`.
#'
#' @param runs List of the objects passed to [stack_horizons()].
#' @param ref_date_col Character. The snapshot date column.
#' @return `invisible(TRUE)`; stops with an error naming the rule broken.
#' @keywords internal
.check_stackable <- function(runs, ref_date_col) {
  if (length(runs) == 0L) stop("stack_horizons: pass at least one run.", call. = FALSE)

  # Runs from simulate_horizon(), with microdata
  for (i in seq_along(runs)) {
    if (!is.horizon(runs[[i]])) {
      stop("stack_horizons: run ", i, " is not a `horizon` from simulate_horizon().",
           call. = FALSE)
    }
    if (is.null(runs[[i]]$contract_dt)) {
      stop("stack_horizons: run ", i, " has no microdata. Run it with ",
           "define_output_control(return_microdata = TRUE).", call. = FALSE)
    }
  }

  # Each run has its own label: govhr shows it in chart legends to tell runs apart
  labels  <- lapply(runs, function(run) run$metadata$scenario_name)
  unnamed <- which(vapply(labels, is.null, logical(1)))
  if (length(unnamed) > 0L) {
    stop("stack_horizons: run(s) ", paste(unnamed, collapse = ", "), " have no scenario_name. ",
         "Give each run its own label with define_output_control(scenario_name = ...).",
         call. = FALSE)
  }
  labels <- unlist(labels)
  if (anyDuplicated(labels)) {
    stop("stack_horizons: two runs have the same scenario_name (",
         paste(unique(labels[duplicated(labels)]), collapse = ", "),
         "). Give each run its own label.", call. = FALSE)
  }

  # One baseline date
  baselines <- unique(lapply(runs, function(run) run$metadata$policy_args$baseline_date))
  if (length(baselines) > 1L) {
    stop("stack_horizons: the runs have different baseline_date (",
         paste(vapply(baselines, format, character(1)), collapse = ", "),
         "). Stack only runs that start from the same date.", call. = FALSE)
  }
  baseline_date <- baselines[[1L]]

  # The same years
  n_periods <- vapply(runs, function(run) as.integer(run$metadata$policy_args$n_periods), integer(1))
  if (length(unique(n_periods)) > 1L) {
    stop("stack_horizons: the runs simulate different numbers of years (n_periods: ",
         paste(n_periods, collapse = ", "),
         "). Stack only runs with the same n_periods.", call. = FALSE)
  }

  # One history per table: the same row count in every run, ending at baseline_date
  for (table in c("contract_dt", "personnel_dt", "allowance_dt")) {
    history_dates <- lapply(runs, function(run) {
      dates <- run[[table]][[ref_date_col]]   # NULL when the run has no such table
      dates[dates <= baseline_date]
    })
    n_history <- lengths(history_dates)
    if (length(unique(n_history)) > 1L) {
      stop("stack_horizons: the runs have a different history in ", table, " (",
           paste(n_history, "rows", collapse = ", "), "). Stack only runs made from the same ",
           "input data.", call. = FALSE)
    }
    if (n_history[1L] > 0L && max(history_dates[[1L]]) < baseline_date) {
      stop("stack_horizons: the history in ", table, " ends before baseline_date (",
           format(max(history_dates[[1L]])), " < ", format(baseline_date), "). ",
           "Give it a snapshot at baseline_date, as contract_dt has.", call. = FALSE)
    }
  }
  invisible(TRUE)
}
