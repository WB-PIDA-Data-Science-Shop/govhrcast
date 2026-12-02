# Suppress R CMD check NOTEs for data.table column names.
utils::globalVariables(c(
  ".multiplier",    # apply_salary_scale_adjustment: temp join column
  "i..multiplier"   # apply_salary_scale_adjustment: i-prefix from data.table join
))

#' Salary Scale Utilities
#'
#' @description
#' Utility functions for adjusting salary scale tables.  These are neutral
#' helpers -- users label the adjustment concept (COLA, regrading, compression
#' policy) in their own code and documentation.
#'
#' @import data.table
#' @name salary_scale_utils
NULL


#' Apply a Multiplier Adjustment to a Salary Scale
#'
#' @description
#' Multiplies all or selected salary entries in a salary scale table by a
#' scalar or named numeric vector.  The result is a consistent salary scale
#' that can be passed into \code{hiring_policy$salary_scale} or
#' \code{movement_policy$salary_scale}, or used directly before calling
#' \code{simulate_horizon()}.
#'
#' Behaviour:
#' \itemize{
#'   \item Scalar \code{adjustment} (e.g. \code{1.05}, \strong{unnamed}) --
#'     every entry is multiplied by the same factor.
#'   \item Named numeric vector, \strong{of any length including one}
#'     (e.g. \code{c(hazard = 1.20)} to adjust a single key) -- matched
#'     against \code{salary_scale_dt[[key_col]]}; unmatched entries receive
#'     multiplier \code{1.0} (unchanged) and a warning is issued. Dispatch is
#'     based on whether \code{adjustment} is named, not its length -- a
#'     single named value is not treated as a scalar.
#'   \item Zero or negative multipliers raise an error.
#'   \item Multipliers outside the range \code{(0.9, 1.2)} trigger a warning
#'     (likely user error -- the limits are not enforced).
#' }
#'
#' @param salary_scale_dt data.table.  The salary scale to adjust.  Must
#'   contain \code{salary_col}.  Modified \strong{in a copy} -- the caller's
#'   object is not changed.
#' @param adjustment Numeric.  An \strong{unnamed} single value applies to
#'   every row uniformly.  A \strong{named} vector -- even a single named
#'   value, e.g. \code{c(hazard = 1.20)} -- is matched by name against
#'   \code{salary_scale_dt[[key_col]]}; only matching rows are adjusted.
#' @param salary_col Character.  Name of the salary column to update.
#'   Default \code{"gross_salary_lcu"}.
#' @param key_col Character or \code{NULL}.  Column whose values are matched
#'   against \code{names(adjustment)} when \code{adjustment} is a named
#'   vector.  Ignored for scalar adjustments.  Default \code{NULL}.
#'
#' @return A copy of \code{salary_scale_dt} with \code{salary_col} updated.
#'
#' @examples
#' \dontrun{
#' library(data.table)
#'
#' scale <- data.table(
#'   grade            = c("G1", "G2", "G3"),
#'   gross_salary_lcu = c(40000, 55000, 70000)
#' )
#'
#' # Scalar: 5% COLA for all grades
#' apply_salary_scale_adjustment(scale, adjustment = 1.05)
#'
#' # Named vector: grade-specific regrading
#' apply_salary_scale_adjustment(
#'   scale,
#'   adjustment = c(G1 = 1.0, G2 = 1.08, G3 = 1.15),
#'   key_col    = "grade"
#' )
#' }
#'
#' @export
apply_salary_scale_adjustment <- function(salary_scale_dt,
                                          adjustment,
                                          salary_col = "gross_salary_lcu",
                                          key_col    = NULL) {

  if (!data.table::is.data.table(salary_scale_dt))
    stop("salary_scale_dt must be a data.table.", call. = FALSE)

  if (!salary_col %in% names(salary_scale_dt))
    stop("salary_col '", salary_col, "' not found in salary_scale_dt.",
         call. = FALSE)

  if (!is.numeric(adjustment))
    stop("adjustment must be numeric (scalar or named vector).", call. = FALSE)

  # Validate: no zero or negative values
  if (any(adjustment <= 0, na.rm = TRUE))
    stop("All adjustment values must be > 0.", call. = FALSE)

  # Warn on extreme values
  if (any(adjustment < 0.9 | adjustment > 1.2, na.rm = TRUE))
    warning(
      "Some adjustment values are outside the range (0.9, 1.2). ",
      "Verify these are intentional -- large multipliers can produce ",
      "unrealistic salary scales.",
      call. = FALSE
    )

  # Work on a copy -- don't modify the caller's object
  out <- data.table::copy(salary_scale_dt)

  if (is.null(names(adjustment))) {
    # True scalar (unnamed, any length -- but validated to length 1 below):
    # apply uniformly. Checking names() rather than length() matters because
    # a *named* single-element vector (e.g. c(G2 = 1.5)) must still be routed
    # to the key_col-matching path below, not treated as a uniform scalar.
    if (length(adjustment) != 1L)
      stop("adjustment must be a single unnamed scalar, or a named vector.",
           call. = FALSE)
    out[, (salary_col) := get(salary_col) * adjustment]
    return(out)
  }

  # Named vector adjustment (one or more elements)
  if (is.null(key_col))
    stop(
      "key_col must be specified when adjustment is a named vector.",
      call. = FALSE
    )
  if (!key_col %in% names(out))
    stop("key_col '", key_col, "' not found in salary_scale_dt.", call. = FALSE)

  adj_dt <- data.table::data.table(
    .key_val_   = names(adjustment),
    .multiplier = as.numeric(adjustment)
  )
  data.table::setnames(adj_dt, ".key_val_", key_col)

  # Warn about unmatched keys
  scale_keys <- unique(out[[key_col]])
  adj_keys   <- names(adjustment)
  unmatched  <- setdiff(scale_keys, adj_keys)
  if (length(unmatched) > 0L) {
    warning(
      "The following key_col values in salary_scale_dt are not in names(adjustment) ",
      "and will be left unchanged: ",
      paste(unmatched, collapse = ", "),
      call. = FALSE
    )
  }

  unknown_keys <- setdiff(adj_keys, scale_keys)
  if (length(unknown_keys) > 0L) {
    warning(
      "The following names(adjustment) do not match any value in key_col '",
      key_col, "' and will be ignored: ",
      paste(unknown_keys, collapse = ", "),
      call. = FALSE
    )
  }

  # Join multipliers, default unmatched to 1.0
  out[adj_dt, .multiplier := i..multiplier, on = key_col]
  out[is.na(.multiplier), .multiplier := 1.0]
  out[, (salary_col) := get(salary_col) * .multiplier]
  out[, .multiplier := NULL]

  out
}


#' Build a Pay Table From the Data
#'
#' @description
#' Summarises the pay of the staff on the payroll at \code{baseline_date} into
#' one value per group (for example, the mean pay of each pay grade). The result
#' is the pay table \code{\link{simulate_horizon}()} takes as
#' \code{salary_scale_dt}: hires and people promoted into a group are paid that
#' group's value.
#'
#' Only staff count. Rows whose contract type is \code{"pensioner"} or
#' \code{"inactive"} are left out, because pensions and lapsed contracts sit in
#' the same pay column and would distort the table. A row with a blank contract
#' type counts as staff (blank is treated as missing data, as everywhere in the
#' package); if your pensioners have a blank contract type, drop their rows
#' before calling this.
#'
#' Blank pay follows the same rule as the wage bill. A row with no pay in any
#' salary column is missing data and is left out. On a row with pay in some
#' salary column, a blank in the column summarised counts as 0: someone paid
#' base pay with a blank seniority bonus has a bonus of 0, not an unknown one.
#'
#' @param contract_dt data.table. Contract-level data, with the salary columns,
#'   the snapshot date column, the contract type column and \code{group_cols}.
#'   It can hold many snapshots; only \code{baseline_date}'s rows are used.
#' @param baseline_date Date, or a \code{"YYYY-MM-DD"} string. The snapshot to
#'   take pay from, normally the one the projection starts from.
#' @param group_cols Character vector. The columns that define a group (e.g.
#'   \code{"paygrade"}, or \code{c("est_id", "paygrade")}): one row is returned
#'   per combination. \code{NULL} gives a single value over all staff.
#' @param fn A function, or its name as a string (\code{mean}, \code{"median"},
#'   \code{stats::quantile}, or a function of your own). It receives the pay of
#'   one group and must return a single number. Default \code{mean}.
#' @param ... Further arguments passed on to \code{fn}, for example
#'   \code{probs = 0.75} for \code{stats::quantile}. Blank pay is already
#'   handled (see Description), so \code{na.rm = TRUE} is not needed for it.
#' @param salary_col Character or \code{NULL}. The salary column to summarise,
#'   one of \code{salary_cols} in \code{column_spec_args}. With a single salary
#'   column, leave it \code{NULL} and that column is used. With several (base
#'   pay and a seniority bonus, say), each needs its own pay table, so name the
#'   one this call builds; combine the tables with
#'   \code{\link{design_salary_scale}()}. Because it comes after \code{...}, it
#'   must be named in the call.
#' @param column_spec_args Column names, from \code{\link{define_column_spec}()}.
#'   Uses \code{salary_cols}, \code{ref_date_col} and \code{contract_type_col}.
#'   Because it comes after \code{...}, it must be named in the call.
#'
#' @return A data.table with \code{group_cols} and one pay column named after
#'   the salary column summarised, one row per group.
#'
#' @examples
#' library(data.table)
#' # Mean pay of each pay grade at the 2017 snapshot
#' estimate_baseline_salary_scale(bra_hrmis_contract, "2017-09-01", "paygrade", mean)
#'
#' # The 75th percentile instead
#' estimate_baseline_salary_scale(bra_hrmis_contract, "2017-09-01", "paygrade",
#'                      stats::quantile, probs = 0.75, names = FALSE)
#'
#' # With pay in two parts, one pay table per part
#' spec <- define_column_spec(salary_cols = c("base_salary_lcu", "allowance_lcu"))
#' design_salary_scale(
#'   base_salary_lcu = estimate_baseline_salary_scale(
#'     bra_hrmis_contract, "2017-09-01", "paygrade", salary_col = "base_salary_lcu",
#'     column_spec_args = spec),
#'   allowance_lcu = estimate_baseline_salary_scale(
#'     bra_hrmis_contract, "2017-09-01", "est_id", salary_col = "allowance_lcu",
#'     column_spec_args = spec),
#'   column_spec_args = spec
#' )
#'
#' @seealso \code{\link{apply_salary_scale_adjustment}} to scale the table up or
#'   down afterwards.
#' @export
estimate_baseline_salary_scale <- function(contract_dt,
                                           baseline_date,
                                           group_cols,
                                           fn = mean,
                                           ...,
                                           salary_col = NULL,
                                           column_spec_args = define_column_spec()) {
  # 1. Check the inputs
  .check_column_spec(column_spec_args)
  cols <- column_spec_args

  # The salary column to summarise: the only one, or the one named. With
  # several, picking one silently could build the wrong column's table.
  if (is.null(salary_col)) {
    if (length(cols$salary_cols) > 1L) {
      stop("estimate_baseline_salary_scale: there are several salary columns; ",
           "name the one to summarise in salary_col.", call. = FALSE)
    }
    salary_col <- cols$salary_cols
  }
  validate_choice(salary_col, cols$salary_cols, "salary_col")

  validate_datatable(contract_dt, "contract_dt")
  .check_spec_columns(contract_dt, NULL, cols, required = list(
    contract_dt = c("ref_date_col", "contract_type_col", "salary_cols")))
  validate_columns_exist(contract_dt, group_cols, "contract_dt")
  baseline_date <- validate_date_format(baseline_date, "baseline_date")

  # fn may be given as a function (mean) or as its name ("mean")
  fn <- match.fun(fn)

  # 2. Staff on the payroll at the baseline date, with pay in at least one
  #    salary column. Pensions and inactive contracts are left out; so is a
  #    row with no pay recorded, which is missing data, not a pay of 0 (as in
  #    simulate_horizon(), which drops such rows from the payroll).
  staff <- contract_dt[get(cols$ref_date_col) == baseline_date &
                         .on_payroll(get(cols$contract_type_col))]
  staff <- staff[!is.na(.sum_salary_cols(staff, cols$salary_cols))]
  if (nrow(staff) == 0L) {
    stop("estimate_baseline_salary_scale: nobody on the payroll at ", format(baseline_date),
         " in contract_dt.", call. = FALSE)
  }

  # 3. One value per group. On a row with pay, a blank salary column counts as
  #    0, as it does in the wage bill. Anything after fn in the call is passed
  #    on to it. as.numeric(): median() of whole numbers returns an integer for
  #    some groups and a double for others, and a column needs one type.
  scale_dt <- staff[, as.numeric(fn(data.table::fcoalesce(as.numeric(get(salary_col)), 0), ...)),
                    by = group_cols]

  # A function that returns several values (range(), say) gives a group several rows
  if (any(scale_dt[, .N, by = group_cols]$N > 1L)) {
    stop("estimate_baseline_salary_scale: fn must return one value per group.", call. = FALSE)
  }

  data.table::setnames(scale_dt, "V1", salary_col)
  scale_dt[]
}

#' Put Together the Pay Tables, One per Salary Column
#'
#' @description
#' When pay is made of several salary columns (`salary_cols` in
#' [define_column_spec()], for example base pay and a seniority bonus), each
#' column has its own pay table: the amount a new hire, or someone who moves
#' into a group, is paid in that column. This function takes those tables,
#' checks them, and returns them in the form [simulate_horizon()] takes as
#' `salary_scale_dt`, or a hiring policy takes as its `salary_scale`.
#'
#' Each table can be keyed by different groups: base pay by pay grade, a bonus
#' by establishment. A new hire or a mover is paid, in each column, the amount
#' its table lists for their group, read from the group columns of the hiring
#' or movement policy that the table holds. A table's other columns are
#' ignored, and a table holding none of the policy's group columns must have a
#' single row, paid to everyone. Groups are read from the contract, so a table
#' keyed by years of service or age, which a contract does not hold, cannot be
#' used. Build a table from the data with [estimate_baseline_salary_scale()],
#' write it yourself, or adjust one with [apply_salary_scale_adjustment()].
#'
#' With a single salary column you can skip this and pass the table itself as
#' `salary_scale_dt`.
#'
#' @param ... One pay table (a data.table or data.frame) per salary column, each
#'   given as `name = table`, where the name is the salary column. Each table
#'   holds the pay in a numeric column of that same name, one row per group.
#' @param column_spec_args Column names, from [define_column_spec()]. Its
#'   `salary_cols` says which tables are needed. Pass the same spec to
#'   [simulate_horizon()].
#'
#' @return A named list of data.tables, one per salary column, in the order of
#'   `salary_cols`. Pass it to [simulate_horizon()] as `salary_scale_dt`.
#'
#' @details
#' Stops with an error naming the problem when a salary column has no table, a
#' table is given for a column not in `salary_cols` or without a name, a table
#' has no numeric pay column with its salary column's name, or a table lists a
#' group twice (each group gets one amount).
#'
#' Pay tables set the pay of new hires and movers only. Everyone else keeps
#' their pay, grown each year by `salary_growth_rate`.
#'
#' @examples
#' library(data.table)
#' spec <- define_column_spec(salary_cols = c("base_salary_lcu", "seniority_lcu"))
#'
#' # Base pay by pay grade, a bonus by establishment
#' grade_scale <- data.table(paygrade = c("G1", "G2"), base_salary_lcu = c(1000, 1500))
#' est_scale   <- data.table(est_id = c("E1", "E2"), seniority_lcu = c(50, 80))
#'
#' design_salary_scale(base_salary_lcu = grade_scale,
#'                     seniority_lcu   = est_scale,
#'                     column_spec_args = spec)
#'
#' @seealso [estimate_baseline_salary_scale()] to build a table from the data.
#' @export
design_salary_scale <- function(..., column_spec_args = define_column_spec()) {
  .check_column_spec(column_spec_args)
  .check_salary_scales(list(...), column_spec_args$salary_cols, "design_salary_scale")
}


#' Turn the Pay Table Argument Into One Table per Salary Column
#'
#' @description
#' [simulate_horizon()] and [simulate_scenario()] take the pay tables either as
#' [design_salary_scale()]'s result or, with a single salary column, as a plain
#' table (a data.table or data.frame). This turns either into one data.table
#' per salary column, so the code after it handles a single form, and checks it
#' with the same rules as [design_salary_scale()] (see `.check_salary_scales()`):
#' a list built or edited by hand is checked too.
#'
#' @param salary_scale_dt A data.table or data.frame (one salary column only),
#'   or a named list of pay tables, one per salary column.
#' @param column_spec_args Column names, from [define_column_spec()].
#' @param name Character. What the user called the pay tables, to start each
#'   error message: `"salary_scale_dt"` (the default), or `"salary_scale"` in a
#'   hiring or movement policy.
#'
#' @return A named list of data.tables, one per salary column, in the order of
#'   `salary_cols`.
#'
#' @keywords internal
.make_salary_scales <- function(salary_scale_dt, column_spec_args, name = "salary_scale_dt") {
  salary_cols <- column_spec_args$salary_cols
  if (is.data.frame(salary_scale_dt)) {
    if (length(salary_cols) > 1L) {
      stop(name, ": with several salary columns, give one pay table per column ",
           "with design_salary_scale().", call. = FALSE)
    }
    salary_scale_dt <- stats::setNames(list(salary_scale_dt), salary_cols)
  }
  if (!is.list(salary_scale_dt)) {
    stop(name, " must be a data.table, a data.frame, or design_salary_scale()'s result.",
         call. = FALSE)
  }
  .check_salary_scales(salary_scale_dt, salary_cols, name)
}
