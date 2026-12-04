#' Utility Helper Functions
#'
#' @description
#' Collection of utility functions used across all simulation modules.
#' Includes date calculations, tenure computation, and other common operations.
#'
#' @import data.table
#' @importFrom methods as
#' @name utils
#' @keywords internal
NULL

# Suppress R CMD check NOTEs for data.table column names used in compute_tenure().
utils::globalVariables(c(
  ".eff_end",    # compute_tenure: effective end date temp col
  ".s",          # compute_tenure: segment start numeric
  ".e",          # compute_tenure: segment end numeric
  ".lag_max_e",  # compute_tenure: lagged max end for overlap detection
  ".contrib",    # compute_tenure: per-segment tenure contribution
  "rank_val"     # .select_personnel_subset: ordering column built from dynamic strategy col
))

#' Calculate Years Between Two Dates
#'
#' @description
#' Vectorised computation of elapsed time in years between two \code{Date}
#' vectors.  Uses a 365.25-day year to account for leap years consistently
#' across all age and tenure calculations in the package.
#'
#' @param start_date Date vector.  Start dates.  Recycled to length of
#'   \code{end_date} by standard R rules.
#' @param end_date Date vector.  End dates.  Must be coercible to \code{Date}
#'   via \code{as.numeric(difftime(..., units = "days"))}.
#'
#' @return Numeric vector (length = \code{max(length(start_date), length(end_date))})
#'   of elapsed years.  Negative if \code{end_date < start_date}.
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' compute_years(as.Date("2000-01-01"), as.Date("2025-01-01"))
#' # Returns: 25
#' }
compute_years <- function(start_date, end_date) {
  days_diff <- as.numeric(difftime(end_date, start_date, units = "days"))
  years <- days_diff / 365.25
  
  return(years)
}


#' Calculate Age from Birth Date
#'
#' @description
#' Computes age in fractional years at a reference date for every person in
#' \code{personnel_dt}.  Thin wrapper around \code{\link{compute_years}}
#' that extracts the birth date column and returns a tidy two-column
#' \code{data.table} ready for joining onto eligibility tables.
#'
#' @param personnel_dt data.table.  Personnel register.  Required columns:
#'   \code{personnel_id_col}, \code{birth_date_col}.
#' @param as_of_date Date.  The reference date used as the \emph{end} date for
#'   the age interval.  Typically the simulation period close date.
#' @param birth_date_col Character.  Date of birth column in
#'   \code{personnel_dt}.  (default: \code{"birth_date"}).
#' @param personnel_id_col Character.  Unique personnel identifier column.
#'   (default: \code{"personnel_id"}).
#'
#' @return data.table (one row per person) with columns:
#'   \describe{
#'     \item{\emph{\code{personnel_id_col}}}{Personnel identifier, under the
#'       caller's column name.}
#'     \item{\code{age}}{Numeric.  Age in fractional years at \code{as_of_date}.}
#'   }
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' age_dt <- compute_age(
#'   personnel_dt = personnel_data,
#'   as_of_date = as.Date("2025-01-01"),
#'   birth_date_col = "birth_date"
#' )
#' }
compute_age <- function(personnel_dt,
                        as_of_date,
                        birth_date_col = "birth_date",
                        personnel_id_col = "personnel_id") {
  
  # One row per person: the caller's ID column and age at as_of_date (the
  # input table is not modified)
  age_dt <- personnel_dt[, c(personnel_id_col, birth_date_col), with = FALSE]
  age_dt[, age := compute_years(start_date = get(birth_date_col), end_date = as_of_date)]
  age_dt[, (birth_date_col) := NULL]

  return(age_dt)
}


#' Compute employment tenure from contract history
#'
#' Computes cumulative employment tenure for each personnel member as of a
#' specified reference date while avoiding double-counting overlapping
#' contracts. Contracts with type \code{"inactive"} or
#' \code{"pensioner"} are excluded. Open-ended contracts are truncated at
#' the reference date before overlapping contract periods are merged to
#' calculate total tenure.
#'
#' Tenure is calculated independently for each personnel member and,
#' optionally, within additional grouping variables supplied through
#' \code{group_cols}. Gaps between contracts are excluded from the total
#' tenure.
#'
#' The implementation uses an interval-union algorithm based on
#' \code{cummax()} to efficiently merge overlapping contract periods,
#' resulting in an \eqn{O(n \log n)} algorithm dominated by the initial
#' sorting step.
#'
#' @param contract_dt data.table containing the contract history. Must include
#'   personnel identifiers, contract identifiers, contract start and end
#'   dates, contract types, and any grouping variables supplied in
#'   \code{group_cols}.
#' @param as_of_date Date. Reference date at which tenure is calculated.
#' @param personnel_id_col Character. Name of the personnel identifier column.
#'   Default is \code{"personnel_id"}.
#' @param contract_id_col Character. Name of the contract identifier column.
#'   Default is \code{"contract_id"}.
#' @param start_date_col Character. Name of the contract start date column.
#'   Default is \code{"start_date"}.
#' @param end_date_col Character. Name of the contract end date column.
#'   Default is \code{"end_date"}.
#' @param contract_type_col Character. Name of the contract type column.
#'   Default is \code{"contract_type"}.
#' @param group_cols Optional character vector of additional variables over
#'   which tenure should be calculated independently (for example,
#'   establishment, occupation, or organization). Default is
#'   \code{NULL}.
#'
#' @return A data.table with one row per unique combination of
#'   \code{personnel_id} and optional \code{group_cols}, containing:
#'   \describe{
#'     \item{tenure_days}{Total employment tenure in days.}
#'     \item{tenure_years}{Total employment tenure in years, calculated as
#'     tenure days divided by 365.25.}
#'   }
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' tenure_dt <- compute_tenure(
#'   contract_dt = contract_data,
#'   as_of_date = as.Date("2025-01-01")
#' )
#' }
compute_tenure <- function(contract_dt,
                           as_of_date,
                           personnel_id_col = "personnel_id",
                           contract_id_col = "contract_id",
                           start_date_col = "start_date",
                           end_date_col = "end_date",
                           contract_type_col = "contract_type",
                           group_cols = NULL) {
  
  # 0. always ensure data.table
  contract_dt <- as.data.table(contract_dt)

  if (is.null(group_cols) == FALSE) {

     validate_columns_exist(dt = contract_dt, 
                            colnames = group_cols)

  }

  
  # 1. Filter inactive types — subset returns a new object, no copy() needed
  dt <- contract_dt[.on_payroll(get(contract_type_col))]

  # 2. Keep only contracts that started on or before as_of_date
  dt <- dt[get(start_date_col) <= as_of_date]

  # 3. Cap open-ended / future contracts at as_of_date
  dt[, .eff_end := data.table::fifelse(
    is.na(get(end_date_col)) | get(end_date_col) > as_of_date,
    as_of_date,
    get(end_date_col)
  )]

  # 4. Deduplicate panel snapshots: one row per (contract_id, start_date)
  dt <- dt[dt[, .I[1L], by = c(contract_id_col, start_date_col)]$V1]

  # 5. Work on numeric days — use numeric (not integer) to avoid overflow when
  #    subtracting the sentinel fill value from real date integers.
  dt[, .s := as.numeric(get(start_date_col))]
  dt[, .e := as.numeric(.eff_end)]

  # Drop zero-length contracts (start == end contributes nothing)
  dt <- dt[.e > .s]

  if (nrow(dt) == 0L) {
    empty <- data.table::data.table(
      personnel_id = character(0),
      tenure_days  = numeric(0),
      tenure_years = numeric(0)
    )
    data.table::setnames(empty, "personnel_id", personnel_id_col)
    return(empty[, c(personnel_id_col, "tenure_days", "tenure_years"), with = FALSE])
  }

  # 6. Sort by person then start — O(n log n)
  data.table::setorderv(dt, c(personnel_id_col, group_cols, ".s"))

  # 7. Lagged cummax of end-dates within each person.
  #    fill = -1e15 (a numeric constant far outside any real date range) ensures
  #    the first interval per person is always classified as a new span without
  #    triggering integer overflow.
  dt[, .lag_max_e := data.table::shift(cummax(.e), fill = -1e15),
     by = c(personnel_id_col, group_cols)]

  # 8. Classify each interval and compute its contribution to the union
  #    >= in Case 1: adjacent intervals (end_prev == start_curr) are new spans,
  #    not extensions and not nested.
  dt[, .contrib := data.table::fcase(
    .s >= .lag_max_e,  .e - .s,          # Case 1: new span (or exact-boundary adjacent)
    .e >  .lag_max_e,  .e - .lag_max_e,  # Case 2: partial extension
    default = 0                           # Case 3: nested
  )]

  # 9. Sum contributions per person
  # result <- dt[,
  #   .(tenure_days = sum(.contrib, na.rm = TRUE)),
  #   by = .(personnel_id_val = get(personnel_id_col))
  # ]

  result <- dt[, .(tenure_days = sum(.contrib, na.rm = TRUE)),
                  by = c(personnel_id_col, group_cols)]

  result[, tenure_years := tenure_days / 365.25]
  # data.table::setnames(result, "personnel_id_val", personnel_id_col)

  result[, c(personnel_id_col, group_cols, 
             "tenure_days", "tenure_years"), with = FALSE]
}


#' Compute employment tenure from a stacked contract panel
#'
#' Computes cumulative employment tenure for each personnel member at each
#' reference date while avoiding double-counting overlapping contracts.
#' Contracts with type \code{"inactive"} or \code{"pensioner"} are excluded.
#' Open-ended contracts are truncated at the corresponding reference date,
#' after which overlapping contract periods are merged before calculating
#' total tenure.
#'
#' Tenure is calculated independently within each combination of
#' \code{personnel_id}, optional grouping variables supplied through
#' \code{group_cols}, and \code{ref_date}.
#'
#' @param contract_dt data.table containing the stacked contract panel.
#'   Must include personnel identifiers, contract identifiers, contract
#'   start and end dates, reference dates, contract types, and any grouping
#'   variables supplied in \code{group_cols}.
#' @param personnel_id_col Character. Name of the personnel identifier column.
#'   Default is \code{"personnel_id"}.
#' @param ref_date_col Character. Name of the reference date column.
#'   Default is \code{"ref_date"}.
#' @param contract_id_col Character. Name of the contract identifier column.
#'   Default is \code{"contract_id"}.
#' @param start_date_col Character. Name of the contract start date column.
#'   Default is \code{"start_date"}.
#' @param end_date_col Character. Name of the contract end date column.
#'   Default is \code{"end_date"}.
#' @param contract_type_col Character. Name of the contract type column.
#'   Default is \code{"contract_type"}.
#' @param group_cols Optional character vector of additional variables over
#'   which tenure should be calculated independently (for example,
#'   establishment, occupation, or organization). Default is \code{NULL}.
#'
#' @return A data.table with one row per unique combination of
#'   \code{personnel_id}, optional \code{group_cols}, and
#'   \code{ref_date}, containing:
#'   \describe{
#'     \item{tenure_days}{Total employment tenure in days.}
#'     \item{tenure_years}{Total employment tenure in years, calculated as
#'     tenure days divided by 365.25.}
#'   }
#'
#' @keywords internal

compute_tenure_panel <- function(contract_dt,
                                 personnel_id_col  = "personnel_id",
                                 ref_date_col      = "ref_date",
                                 contract_id_col   = "contract_id",
                                 start_date_col    = "start_date",
                                 end_date_col      = "end_date",
                                 contract_type_col = "contract_type",
                                 group_cols        = NULL) {
  
  # 0. Quick set up ensuring data.table and to define a grouping key once at the start
  contract_dt <- as.data.table(contract_dt)

  if (is.null(group_cols) == FALSE) {

     validate_columns_exist(dt = contract_dt, 
                            colnames = group_cols)

  }
 
  by_cols <- c(personnel_id_col, group_cols, ref_date_col)
  
  # 1. Filter: active types only, started on or before each row's ref_date
  dt <- contract_dt[
    get(start_date_col) <= get(ref_date_col) &
      .on_payroll(get(contract_type_col))
  ]

  # 2. Cap open-ended / future contracts at each row's ref_date
  dt[, .eff_end := data.table::fifelse(
    is.na(get(end_date_col)) | get(end_date_col) > get(ref_date_col),
    get(ref_date_col),
    get(end_date_col)
  )]

  # 3. Dedup panel snapshots: one row per (contract_id, start_date, ref_date)
  dt <- dt[dt[, .I[1L], by = c(contract_id_col, start_date_col, ref_date_col)]$V1]

  # 4. Numeric days for arithmetic; drop zero-length contracts
  dt[, .s := as.numeric(get(start_date_col))]
  dt[, .e := as.numeric(.eff_end)]
  dt <- dt[.e > .s]

  if (nrow(dt) == 0L) {
    empty <- data.table::data.table(
      .pid = character(0), .refdt = as.Date(character(0)), tenure_years = numeric(0)
    )
    data.table::setnames(empty, c(".pid", ".refdt"), c(personnel_id_col, ref_date_col))
    return(empty)
  }

  # 5. Sort by (person, snapshot, start) then apply cummax within each group
  data.table::setorderv(dt, c(personnel_id_col, ref_date_col, ".s"))
  dt[, .lag_max_e := data.table::shift(cummax(.e), fill = -1e15),
     by = by_cols]

  # 6. Classify and sum contributions
  dt[, .contrib := data.table::fcase(
    .s >= .lag_max_e,  .e - .s,
    .e >  .lag_max_e,  .e - .lag_max_e,
    default = 0
  )]

  result <- dt[,
    .(tenure_years = sum(.contrib, na.rm = TRUE) / 365.25,
      tenure_days = sum(.contrib, na.rm = TRUE)),
    by = by_cols
  ]

  result[, c(personnel_id_col, group_cols, ref_date_col, 
             "tenure_days", "tenure_years"), with = FALSE]
}


# Contract types that are off the payroll. Every other type, including a blank,
# is staff: a blank contract type is missing data, not a reason to go unpaid.
.OFF_PAYROLL_TYPES <- c("pensioner", "inactive")

#' Give a NULL Age or Tenure Column Its Default Name
#'
#' @description
#' In [define_column_spec()], `age_col = NULL` or `tenure_col = NULL` means the
#' default column name: `"age"` and `"personnel_tenure"`. [simulate_horizon()]
#' fills that column in when it is missing or empty; retirement reads it. Every
#' function that reads age or tenure calls this first, so `NULL` means the same
#' everywhere.
#'
#' @param column_spec_args Column names, from [define_column_spec()].
#'
#' @return `column_spec_args`, with `age_col` and `tenure_col` always named.
#'
#' @keywords internal
.fill_age_tenure_col_names <- function(column_spec_args) {
  column_spec_args$age_col    <- column_spec_args$age_col    %||% "age"
  column_spec_args$tenure_col <- column_spec_args$tenure_col %||% "personnel_tenure"
  column_spec_args
}

#' Tell Which Contracts Are on the Payroll
#'
#' @description
#' The one rule for payroll membership: a contract is on the payroll unless its
#' type is `"pensioner"` or `"inactive"` (`.OFF_PAYROLL_TYPES`). A blank type
#' counts as on the payroll. Works inside data.table brackets:
#' `contract_dt[.on_payroll(get(contract_type_col))]`.
#'
#' @param contract_type Character. Contract types, one per row.
#' @return Logical vector, the same length as `contract_type`.
#' @keywords internal
.on_payroll <- function(contract_type) !contract_type %in% .OFF_PAYROLL_TYPES

#' Add Up Pay Across Someone's Rows
#'
#' @description
#' The sum of `pay`, with blanks counting as 0 — but blank if every value is
#' blank: no pay recorded at all is missing data, not a pay of zero.
#'
#' @param pay Numeric. Pay values, e.g. one person's contracts.
#' @return Numeric scalar, or `NA` when every value is blank.
#' @keywords internal
.total_pay <- function(pay) {
  if (all(is.na(pay))) NA_real_ else sum(as.numeric(pay), na.rm = TRUE)
}

#' Add Up the Wage Bill
#'
#' @description
#' The single place that decides what counts as payroll: the pay on every
#' contract row on the payroll (see `.on_payroll()`), so a person with two
#' contracts contributes both, with every salary column added up and a blank
#' counting as 0. Pensions are excluded: their cost is tracked in
#' `pensioner_register`. Used by [simulate_scenario()] (the wage bill at the
#' start, before growth and at the end), by the allowance module, and to report
#' the share of gross pay the salary columns cover.
#'
#' Adding up each column over the rows gives the same total as adding up each
#' row's columns, so no row totals are needed.
#'
#' @param contract_dt data.table. The contracts.
#' @param contract_type_col Character. The contract type column, to find who is
#'   on the payroll.
#' @param salary_cols Character. The salary columns to add up.
#' @return Numeric. The wage bill; 0 when nobody is on the payroll.
#' @keywords internal
.active_wage_bill <- function(contract_dt, contract_type_col, salary_cols) {
  contract_dt[.on_payroll(get(contract_type_col)),
              sum(vapply(.SD, sum, numeric(1), na.rm = TRUE)), .SDcols = salary_cols]
}

#' Add Up the Salary Columns on Each Row
#'
#' @description
#' Each row's total pay: its salary columns added up, a blank column counting as
#' 0. The total is blank only when every column is blank, because no pay
#' recorded is missing data, not a pay of 0 (the same rule as `.total_pay()`).
#'
#' @param dt data.table. Holds the salary columns.
#' @param salary_cols Character. The salary columns, from
#'   `column_spec_args$salary_cols`.
#' @return Numeric vector, one value per row of `dt`.
#' @keywords internal
.sum_salary_cols <- function(dt, salary_cols) {
  cols  <- lapply(salary_cols, function(col) as.numeric(dt[[col]]))
  total <- Reduce(`+`, lapply(cols, data.table::fcoalesce, 0))   # a blank adds 0
  # a row with every column blank has no pay recorded, not a pay of 0
  total[Reduce(`&`, lapply(cols, is.na))] <- NA
  total
}

#' Add Up the Pay on a Set of Contracts
#'
#' @description
#' The pay on a set of contracts as one number: every salary column the table
#' has, added up over all its rows, a blank adding 0. Used for what hires cost
#' and what leavers save.
#'
#' @param dt data.table or `NULL`. The contracts, or the people, holding pay.
#' @param salary_cols Character. The salary columns, from
#'   `column_spec_args$salary_cols`; any the table lacks are skipped.
#' @return Numeric scalar; 0 when `dt` is `NULL`, has no rows, or holds none of
#'   the salary columns.
#' @keywords internal
.sum_pay <- function(dt, salary_cols) {
  if (is.null(dt) || nrow(dt) == 0L) return(0)
  cols <- intersect(salary_cols, names(dt))
  sum(vapply(cols, function(col) sum(dt[[col]], na.rm = TRUE), numeric(1)))
}

#' Paste Group Columns into One Key per Row
#'
#' @description
#' Joins a row's values in `cols` with `"||"`, the form movement group keys
#' take (e.g. `"E1||A"`). Comparing these keys as text lets a group held as a
#' number on the contracts match the same group held as text in a pay table.
#'
#' @param dt data.table or list. Holds `cols`.
#' @param cols Character. The group columns, in order.
#' @return Character vector, one key per row of `dt`.
#' @keywords internal
.paste_keys <- function(dt, cols) {
  do.call(paste, c(as.list(dt)[cols], sep = "||"))
}

#' Set Each Part of Pay from Its Own Pay Table
#'
#' @description
#' Prices contracts from the pay tables: each salary column is looked up in its
#' own table, on the policy's group columns that table holds, as they are on the
#' contract. Groups are compared as text, so a group held as a number on the
#' contracts matches the same group held as text in a table. A table's other
#' columns are ignored, so a pay table can carry columns it does not price by;
#' a table holding none of the group columns prices everyone the same, so it
#' must have one row. Used for new hires and for movers. A contract whose group
#' has no row in a table keeps what it had in that column (blank for a new
#' hire, the old value for a mover), and the user is warned, naming the column.
#'
#' @param contract_dt data.table. The contracts; changed in place.
#' @param salary_scales Named list of pay tables, one per salary column, as
#'   `.make_salary_scales()` returns.
#' @param rows Integer. The rows of `contract_dt` to price.
#' @param group_cols Character or `NULL`. The policy's group columns, which the
#'   contracts hold.
#' @param who Character. Starts each message, so it names the module.
#' @return `contract_dt`, with the salary columns set on `rows` as numbers (a
#'   salary column it did not have is added). Stops, before any column changes,
#'   when a table has more than one row for a group.
#' @keywords internal
.set_pay_from_scales <- function(contract_dt, salary_scales, rows, group_cols, who) {
  keys <- lapply(salary_scales, function(tbl) intersect(group_cols, names(tbl)))
  # One row per group in every table, checked before any column changes
  for (col in names(salary_scales)) {
    tbl <- salary_scales[[col]]
    if (length(keys[[col]]) == 0L && nrow(tbl) > 1L) {
      stop(who, ": the pay table for ", col, " has several rows but holds none of the group ",
           "columns (", if (length(group_cols)) paste(group_cols, collapse = ", ") else "none",
           "), so it must have one row.", call. = FALSE)
    }
    if (length(keys[[col]]) > 0L && anyDuplicated(tbl, by = keys[[col]])) {
      dup <- unlist(tbl[duplicated(tbl, by = keys[[col]]), keys[[col]], with = FALSE][1L],
                    use.names = FALSE)
      stop(who, ": the pay table for ", col, " has several rows for the same ",
           paste(keys[[col]], collapse = " + "), " (e.g. ", paste(dup, collapse = " + "),
           "). Give it one row per group.", call. = FALSE)
    }
  }

  for (col in names(salary_scales)) {
    if (!col %in% names(contract_dt)) contract_dt[, (col) := NA_real_]
    tbl <- salary_scales[[col]]
    on_contract <- contract_dt[rows, keys[[col]], with = FALSE]
    at <- if (length(keys[[col]]) == 0L) rep(1L, length(rows))
          else match(.paste_keys(on_contract, keys[[col]]), .paste_keys(tbl, keys[[col]]))
    vals <- as.numeric(tbl[[col]])[at]
    if (anyNA(vals)) {
      example <- unlist(on_contract[which(is.na(vals))[1L]], use.names = FALSE)
      warning(who, ": ", sum(is.na(vals)), " contract(s) have no row in the pay table for ",
              col, " (e.g. ", paste(example, collapse = " + "), "), so their ", col,
              " is left as it was.", call. = FALSE)
    }
    contract_dt[rows, (col) := data.table::fcoalesce(vals, as.numeric(get(col)))]
  }
  contract_dt
}

#' Keep the Contracts a Policy Covers
#'
#' @description
#' From contracts already known to be active, keeps those whose type is in the
#' policy's `defaults$active_types`. With no `active_types`, the policy covers
#' them all. A blank type is missing data and still counts as staff.
#'
#' @param contracts data.table. Active contracts.
#' @param policy_params List. The policy; only `defaults$active_types` is read.
#' @param contract_type_col Character. Name of the contract type column.
#' @return data.table: the rows of `contracts` the policy covers.
#' @keywords internal
.covered_by_policy <- function(contracts, policy_params, contract_type_col) {
  active_types <- policy_params$defaults$active_types
  if (is.null(active_types)) return(contracts)
  contracts[get(contract_type_col) %in% c(active_types, NA_character_)]
}


#' Get Active Contracts at Reference Date
#'
#' @description
#' Returns the strictly active workforce subset of \code{contract_dt}:
#' contracts that have started, have not yet ended, and are not classified as
#' \code{"inactive"} or \code{"pensioner"}.
#'
#' Use this filter for hiring demand and retirement eligibility.
#' \code{simulate_horizon()} clears staff end dates at the start of a projection
#' (contracts are renewed), so there it picks out the same rows as the payroll.
#'
#' @param contract_dt data.table.  Contract register.  Required columns:
#'   \code{start_date_col}, \code{end_date_col}, \code{contract_type_col}.
#' @param as_of_date Date.  The snapshot date.  A contract is included if
#'   \code{start_date <= as_of_date} and
#'   (\code{is.na(end_date)} or \code{end_date >= as_of_date}).
#' @param start_date Date the contract level start date
#' @param end_date_col Character.  Contract end date column; \code{NA} for
#'   open-ended contracts.  (default: \code{"end_date"}).
#' @param contract_type_col Character.  Contract classification column.
#'   Contracts with type \code{"inactive"} or \code{"pensioner"} are
#'   excluded.  (default: \code{"contract_type"}).
#'
#' @return data.table.  Subset of \code{contract_dt} containing only active
#'   contracts at \code{as_of_date}.  All original columns are preserved.
#' @keywords internal
get_active_contracts <- function(contract_dt,
                                 as_of_date,
                                 start_date_col = "start_date",
                                 end_date_col = "end_date",
                                 contract_type_col = "contract_type") {
  
  # Filter: started before/on as_of_date AND (no end date OR ended after as_of_date)
  # AND not inactive AND not pensioner (pensioners are not part of the active workforce)
  active <- contract_dt[
    get(start_date_col) <= as_of_date &
    (is.na(get(end_date_col)) | get(end_date_col) >= as_of_date) &
    .on_payroll(get(contract_type_col))
  ]
  
  return(active)
}


#' Get Primary Contract for Each Personnel
#'
#' @description
#' Deduplicates \code{contract_dt} to one row per person by applying a
#' three-level priority rule: (1) latest \code{start_date}, (2) highest
#' total pay on the contract (the salary columns added up, a blank part counting
#' as 0), (3) lowest \code{contract_id} (tie-break for determinism).
#' Typically called on the output of \code{\link{get_active_contracts}} to
#' obtain a unique primary contract per eligible employee.
#'
#' @param contract_dt data.table.  Contract register, pre-filtered to the
#'   relevant subset (e.g. active contracts only).  Required columns:
#'   \code{personnel_id_col}, \code{contract_id_col}, \code{start_date_col},
#'   \code{salary_col}.
#' @param personnel_id_col Character.  Personnel identifier column.
#'   (default: \code{"personnel_id"}).
#' @param contract_id_col Character.  Contract identifier column used as the
#'   deterministic tie-break (lowest value wins).
#'   (default: \code{"contract_id"}).
#' @param start_date_col Character.  Contract start date column.
#'   (default: \code{"start_date"}).
#' @param salary_cols Character.  The salary columns; their total on each
#'   contract is the second priority level (highest total pay wins when start
#'   dates are tied).  (default: \code{"gross_salary_lcu"}).
#' @param snapshot_col Character or \code{NULL}.  With panel data, the snapshot
#'   date column, to get one main contract per person per snapshot.  With the
#'   default, \code{NULL}, one per person.
#'
#' @details
#' A blank start date or salary never wins: it ranks below any real value.  The
#' caller's table is not changed.
#'
#' @return data.table.  One row per unique \code{personnel_id_col} value,
#'   containing all original columns of the highest-priority contract.
#' @keywords internal
get_primary_contract <- function(contract_dt,
                                 personnel_id_col = "personnel_id",
                                 contract_id_col = "contract_id",
                                 start_date_col = "start_date",
                                 salary_cols = "gross_salary_lcu",
                                 snapshot_col = NULL) {

  # Sort a copy by priority: newest start, then highest total pay, then lowest ID,
  # with blanks last. Then the first row per person is their main contract.
  contract_dt <- data.table::copy(contract_dt)
  contract_dt[, .row_pay_ := .sum_salary_cols(contract_dt, salary_cols)]
  data.table::setorderv(
    contract_dt,
    cols = c(start_date_col, ".row_pay_", contract_id_col),
    order = c(-1, -1, 1),
    na.last = TRUE
  )
  unique(contract_dt, by = c(personnel_id_col, snapshot_col))[, .row_pay_ := NULL][]
}


#' Generate New Personnel IDs
#'
#' @description
#' Creates deterministic personnel IDs for new hires using a date + group + sequence
#' scheme.  Calling with the same inputs always produces the same IDs, making
#' period-over-period microdata joins and snapshot tests reproducible.
#' If \code{group_key} is supplied it is sanitised (non-alphanumeric chars → "_") and
#' embedded in the ID to prevent collisions when called multiple times on the same
#' \code{as_of_date} (e.g. once per group in a loop).
#'
#' @param n Integer. Number of IDs to generate
#' @param as_of_date Date. Reference date for ID stamping
#' @param prefix Character. Prefix for IDs (default "NEW")
#' @param group_key Character scalar. Optional group identifier to embed in ID
#'   (e.g. "HR" or "ministry_of_finance"). Non-alphanumeric characters are
#'   replaced with underscores.
#'
#' @return Character vector of new IDs
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' generate_new_ids(3, as.Date("2025-01-15"), prefix = "P", group_key = "HR")
#' # Returns: c("P_2025-01-15_HR_001", "P_2025-01-15_HR_002", "P_2025-01-15_HR_003")
#' }
generate_new_ids <- function(n, as_of_date, prefix = "NEW", group_key = NULL) {
  date_str <- format(as_of_date, "%Y%m%d")
  seq_str  <- formatC(seq_len(n), width = max(3L, nchar(as.character(n))), flag = "0")
  if (!is.null(group_key) && nchar(group_key) > 0L) {
    # Sanitise: replace any non-alphanumeric character with underscore, collapse runs
    safe_key <- gsub("[^[:alnum:]]+", "_", group_key)
    safe_key <- gsub("^_|_$", "", safe_key)  # strip leading/trailing underscores
    paste0(prefix, "_", date_str, "_", safe_key, "_", seq_str)
  } else {
    paste0(prefix, "_", date_str, "_", seq_str)
  }
}


#' Create Empty Event Data Table
#'
#' @description
#' Creates an empty data.table with standard event structure.
#' Used when no events occur in a simulation step.
#'
#' @param event_type Character. Type of event (e.g., "retirement", "hire")
#'
#' @return Empty data.table with standard event columns
#' @keywords internal
create_empty_events <- function(event_type = "event") {
  empty_events <- data.table::data.table(
    personnel_id = character(0),
    event_type = character(0),
    event_date = as.Date(character(0))
  )
  
  return(empty_events)
}


#' Select Nearest Reference Date
#'
#' @description
#' Finds the reference date in a vector that is closest to (but not after)
#' a specified target date. Used to select appropriate snapshot from panel data.
#'
#' @param x Date vector. Available reference dates to choose from
#' @param as_of_date Date. Target reference date
#'
#' @return Date. Single date value (closest to as_of_date without exceeding it)
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' dates <- as.Date(c("2015-01-01", "2016-01-01", "2017-01-01"))
#' select_nearest_ref_date(dates, as.Date("2016-06-01"))
#' # Returns: 2016-01-01
#' }
select_nearest_ref_date <- function(x, as_of_date) {
  unique_dates <- unique(x)
  # Remove NA values before comparison
  unique_dates <- unique_dates[!is.na(unique_dates)]
  valid_dates <- unique_dates[unique_dates <= as_of_date]
  
  if (length(valid_dates) == 0) {
    stop("No dates found on or before ", as_of_date, call. = FALSE)
  }
  
  max(valid_dates)
}


#' Take One Snapshot of a Panel
#'
#' @description
#' The rows of a panel dated `date`, without the date column. The rows are
#' picked outside the data.table brackets: inside them, `date` would read a
#' column of that name instead of this argument, and the caller's columns can
#' have any name.
#'
#' @param panel_dt data.table. A panel of several snapshots.
#' @param ref_date_col Character. Name of the snapshot date column.
#' @param date Date. The snapshot to take.
#' @return data.table: that snapshot's rows, without `ref_date_col`.
#' @keywords internal
.panel_snapshot <- function(panel_dt, ref_date_col, date) {
  on_date <- panel_dt[[ref_date_col]] == date
  panel_dt[on_date, !ref_date_col, with = FALSE]
}


#' Format Date as YYYYMMDD String
#'
#' @description
#' Converts dates to compact string format for IDs and timestamps.
#'
#' @param date Date vector
#'
#' @return Character vector in YYYYMMDD format
#' @keywords internal
format_date_stamp <- function(date) {
  date_str <- gsub("-", "", as.character(date))
  
  return(date_str)
}


#' Expand a Rate Parameter to a Per-Period Vector
#'
#' @description
#' Validates and expands a scalar or length-\code{n} rate parameter (e.g.
#' \code{salary_growth_rate}, \code{pension_cola_rate}) into a numeric vector
#' of exactly length \code{n_periods}.  A scalar is recycled via
#' \code{rep()}; a vector of any other length triggers an error with a
#' informative message that names the offending parameter.
#'
#' @param x Numeric scalar or vector.
#' @param n_periods Positive integer.  Expected length of the output vector.
#' @param param_name Character scalar.  Name of the parameter (used in the
#'   error message).
#'
#' @return Numeric vector of length \code{n_periods}.
#' @keywords internal
expand_rate_vector <- function(x, n_periods, param_name) {
  if (length(x) == 1L) {
    rep(x, n_periods)
  } else if (length(x) == n_periods) {
    x
  } else {
    stop(
      param_name, " must be a scalar or a vector of length n_periods (",
      n_periods, ").",
      call. = FALSE
    )
  }
}


#' Save the Caller's Random-Number State
#'
#' @description
#' A run with a `seed` calls `set.seed()`, which overwrites the session's
#' random stream (`.Random.seed` in the global environment).
#' `simulate_horizon()` and `simulate_scenario()` save the state on entry with
#' this function and restore it on exit with [.restore_rng_state()], so seeding
#' a run never changes the draws in the user's own code afterwards (ADR 0008).
#' Base R only: `withr::local_seed()` would do the same but is not a dependency
#' of this package.
#'
#' @return The current `.Random.seed`, or `NULL` when the session has not drawn
#'   a random number yet.
#' @keywords internal
.save_rng_state <- function() {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
    get(".Random.seed", envir = globalenv()) else NULL
}

#' Restore the Caller's Random-Number State
#'
#' @description
#' Puts back the random-number state [.save_rng_state()] saved at the start of
#' a run, so a seeded run leaves the user's random stream as it found it.
#'
#' @param state The value `.save_rng_state()` returned. `NULL` (the session had
#'   drawn no random number) removes the seed the run created.
#' @return Called for its effect on the global environment; the value returned
#'   (invisibly) is not used.
#' @keywords internal
.restore_rng_state <- function(state) {
  if (is.null(state)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  } else {
    assign(".Random.seed", state, envir = globalenv())
  }
}


#' Extract group_cols from a param spec
#'
#' @description
#' Returns the \code{group_cols} slot when \code{param_spec} is a three-slot
#' list, otherwise \code{NULL}. Used internally to collect all contract
#' columns that must be joined onto the working data before calling
#' \code{dispatch_param()}.
#'
#' @param param_spec A bare scalar, or a list with a \code{group_cols} slot.
#' @return Character vector or \code{NULL}.
#' @keywords internal
.param_group_cols <- function(param_spec) {
  if (is.list(param_spec) && !data.table::is.data.table(param_spec))
    param_spec$group_cols
  else
    NULL
}


#' Dispatch a Policy Parameter to a Per-Row Vector
#'
#' @description
#' Resolves a policy parameter specification into a numeric vector aligned
#' to the rows of \code{working_dt}. Accepts three input forms:
#' \itemize{
#'   \item A bare scalar (e.g. \code{60}) — repeated for every row.
#'   \item A three-slot list with \code{group_cols = NULL} — \code{default}
#'         is repeated for every row.
#'   \item A three-slot list with \code{group_cols} and \code{policy_table} — the
#'         param table is joined onto \code{working_dt} by \code{group_cols}
#'         and the \code{param_name} column is returned; unmatched rows are
#'         filled with \code{default}, or an error is raised if
#'         \code{default} is \code{NULL}.
#' }
#'
#' @param param_spec Scalar, or a list with slots:
#'   \describe{
#'     \item{default}{Scalar fallback value. Used directly when
#'       \code{group_cols} is \code{NULL}, or as fill for unmatched rows
#'       when \code{group_cols} is set.}
#'     \item{group_cols}{Character vector of column names in
#'       \code{working_dt} that define the grouping key. \code{NULL} for
#'       scalar dispatch.}
#'     \item{policy_table}{data.table with \code{group_cols} plus a column named
#'       \code{param_name} holding the per-group values. Required when
#'       \code{group_cols} is non-\code{NULL}.}
#'   }
#' @param working_dt data.table. The working data against which the parameter
#'   is resolved. Must contain all columns listed in \code{group_cols}.
#' @param param_name Character scalar. Name of the parameter being resolved;
#'   must match the value column in \code{dt}.
#'
#' @return Numeric (or logical/character) vector of length \code{nrow(working_dt)}.
#'
#' @examples
#' \dontrun{
#' library(data.table)
#' dt <- data.table(grade = c("A", "B", "A"), salary = c(5000, 4000, 3000))
#'
#' # Scalar dispatch
#' dispatch_param(60, dt, "min_age")
#' # [1] 60 60 60
#'
#' # Group-level dispatch
#' lookup <- data.table(grade = c("A", "B"), min_age = c(60, 55))
#' dispatch_param(
#'   list(default = NULL, group_cols = "grade", policy_table = lookup),
#'   dt, "min_age"
#' )
#' # [1] 60 55 60
#' }
#'
#' @keywords internal
dispatch_param <- function(param_spec, working_dt, param_name) {

  # --- Normalise bare scalar to canonical three-slot form -----------------
  if (!is.list(param_spec) || data.table::is.data.table(param_spec))
    param_spec <- list(default = param_spec, group_cols = NULL, policy_table = NULL)

  group_cols   <- param_spec$group_cols
  default      <- param_spec$default
  lookup_dt    <- param_spec$policy_table

  # --- Validate: policy_table without group_cols or group_cols without policy_table ---
  if (is.null(group_cols) && !is.null(lookup_dt))
    stop("dispatch_param: '", param_name,
         "' has policy_table but group_cols is NULL. ",
         "Specify group_cols or remove policy_table.", call. = FALSE)

  if (!is.null(group_cols) && is.null(lookup_dt))
    stop("dispatch_param: '", param_name,
         "' has group_cols but policy_table is NULL. ",
         "Provide a policy_table or set group_cols = NULL for scalar dispatch.",
         call. = FALSE)

  # --- Scalar path: no join needed ----------------------------------------
  if (is.null(group_cols))
    return(rep(default, nrow(working_dt)))

  # --- Group-level path ---------------------------------------------------

  # Validate group_cols exist in working_dt
  missing_cols <- setdiff(group_cols, names(working_dt))
  if (length(missing_cols) > 0L)
    stop("dispatch_param: '", param_name,
         "' group_cols not found in working_dt: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)

  # Validate value column exists in lookup_dt
  if (!param_name %in% names(lookup_dt))
    stop("dispatch_param: '", param_name,
         "' column not found in dt. ",
         "dt must contain a column named '", param_name, "'.", call. = FALSE)

  # Select only the columns we need — avoid dragging extra cols through join
  lookup_slim <- lookup_dt[, c(group_cols, param_name), with = FALSE]

  # Left-join: every row of working_dt gets the matched value (or NA)
  joined <- lookup_slim[working_dt, on = group_cols]
  vals   <- joined[[param_name]]

  # Fill unmatched rows
  unmatched <- is.na(vals)
  if (any(unmatched)) {
    if (is.null(default))
      stop("dispatch_param: '", param_name, "' has ",
           sum(unmatched), " unmatched group(s) and no default value. ",
           "Add a default or make the lookup dt exhaustive.", call. = FALSE)
    vals[unmatched] <- default
  }

  vals
}


#' Resolve All Policy Parameters to Per-Row Vectors
#'
#' @description
#' The unified group-level policy parameter resolver.  Performs a single left
#' join of \code{policy_params$policy_table} onto \code{working_dt} by
#' \code{policy_params$group_cols}, then fills every unmatched cell (and every
#' parameter not present in \code{policy_table}) from
#' \code{policy_params$defaults}.
#'
#' The result is a named list of vectors, each of length
#' \code{nrow(working_dt)}, ready to be assigned as columns on the working
#' data.table.  Parameters absent from both \code{defaults} and
#' \code{policy_table} are silently omitted.
#'
#' \code{policy_table} must have one row per group: a group listed twice stops
#' with an error naming it, because its rows would get two values each and
#' every value after them would land on the wrong row.
#'
#' @param policy_params List.  Must contain at minimum a \code{defaults} named
#'   list of scalar fallback values.  Optionally:
#'   \describe{
#'     \item{group_cols}{Character vector of join-key column names present in
#'       \code{working_dt}.  \code{NULL} for scalar-only dispatch.}
#'     \item{policy_table}{data.table with \code{group_cols} plus any
#'       per-group parameter columns; or \code{NULL}.}
#'   }
#' @param working_dt data.table.  The working data to resolve parameters
#'   against.  Must contain all columns listed in \code{group_cols}.
#' @param param_names Character vector.  Names of parameters to resolve.
#'
#' @return Named list of vectors, each of length \code{nrow(working_dt)}.
#'
#' @examples
#' \dontrun{
#' library(data.table)
#' dt <- data.table(paygrade = c("A", "B", "A"), salary = c(5000, 4000, 3000))
#'
#' # Scalar path — no policy_table
#' policy_params <- list(
#'   group_cols   = NULL,
#'   policy_table = NULL,
#'   defaults     = list(min_age = 60, pension_type = "db")
#' )
#' resolve_policy_table(policy_params, dt, c("min_age", "pension_type"))
#' # $min_age: c(60, 60, 60)  $pension_type: c("db","db","db")
#'
#' # Group-level path
#' pt <- data.table(paygrade = c("A", "B"), min_age = c(60, 55))
#' policy_params <- list(
#'   group_cols   = "paygrade",
#'   policy_table = pt,
#'   defaults     = list(min_age = 58, pension_type = "db")
#' )
#' resolve_policy_table(policy_params, dt, c("min_age", "pension_type"))
#' # $min_age: c(60, 55, 60)  $pension_type: c("db","db","db")
#' }
#'
#' @keywords internal
resolve_policy_table <- function(policy_params, working_dt, param_names) {

  # A default given as NULL counts as no default
  defaults     <- Filter(Negate(is.null), policy_params$defaults)
  group_cols   <- policy_params$group_cols
  policy_table <- policy_params$policy_table
  n            <- nrow(working_dt)

  # Which parameters come from the table (only when there are groups to join
  # on), and which from the defaults alone. A parameter in neither is left out.
  use_table     <- !is.null(policy_table) && !is.null(group_cols)
  from_table    <- if (use_table) intersect(param_names, names(policy_table)) else character(0)
  from_defaults <- intersect(setdiff(param_names, from_table), names(defaults))

  # Default-only parameters: the same value on every row
  result <- lapply(defaults[from_defaults], rep, n)

  if (use_table) {
    missing_gc <- setdiff(group_cols, names(working_dt))
    if (length(missing_gc) > 0L)
      stop("resolve_policy_table: group_cols not found in working_dt: ",
           paste(missing_gc, collapse = ", "), call. = FALSE)
  }

  if (length(from_table) > 0L) {
    # Only the keys and the wanted parameters, as a new table (so the caller's
    # table is never changed)
    lookup <- policy_table[, c(group_cols, from_table), with = FALSE]

    # Give each key the class it has in working_dt: data.table cannot join,
    # for example, a character key to an integer one
    for (col in group_cols) {
      to   <- class(working_dt[[col]])[1L]
      from <- class(lookup[[col]])[1L]
      if (!identical(to, from)) {
        tryCatch(
          data.table::set(lookup, j = col, value = methods::as(lookup[[col]], to)),
          error = function(e)
            warning("resolve_policy_table: could not coerce policy_table$", col,
                    " from ", from, " to ", to,
                    ". Join may produce NA values.", call. = FALSE)
        )
      }
    }

    # One row per group, checked after the key types are matched ("1" and "01"
    # are one group once both are integers). A group with two rows would give
    # its working_dt rows two values each and push every later value onto the
    # wrong row.
    validate_one_row_per_group(lookup, group_cols, "policy_table")

    # One join, one row per working_dt row, returning only the parameter
    # columns: none of working_dt's other columns are copied
    looked_up <- lookup[working_dt, on = group_cols, from_table, with = FALSE]

    # A group the table lacks (or a blank cell) takes the default. With no
    # default, a column blank on every row stops; a partly blank one keeps
    # its blanks. Only touched when there are blanks: assigning the default
    # would otherwise still change the column's type (60 into an integer
    # column makes it double).
    for (p in from_table) {
      v <- looked_up[[p]]
      if (anyNA(v)) {
        if (!is.null(defaults[[p]])) {
          v[is.na(v)] <- defaults[[p]]
        } else if (all(is.na(v))) {
          stop("resolve_policy_table: '", p,
               "' has unmatched groups and no default. ",
               "Add a default or make policy_table exhaustive.",
               call. = FALSE)
        }
      }
      result[[p]] <- v
    }
  }

  # In the order the caller asked for
  result[intersect(param_names, names(result))]
}


#' Select a Subset of Personnel from a Pool
#'
#' @description
#' Shared selection mechanism used by every module that must draw a fixed
#' number of individuals from a candidate pool: random draw, or rank-by-column
#' (ascending — lowest values selected first). Originally exit-specific
#' (\code{.select_exits()} in \code{exit_core.R}); relocated here once
#' retirement's hazard-rate path needed the identical mechanism, since neither
#' the pool/rank/random logic nor its inputs were ever exit-specific.
#'
#' @param pool_ids Character vector.  Candidate personnel IDs to select from.
#' @param pool_dt data.table.  Table containing \code{personnel_id_col} and,
#'   when \code{strategy} names columns, those ranking columns.
#' @param n_select Integer.  Number of IDs to select.  Capped at
#'   \code{length(pool_ids)}.
#' @param strategy Character.  Either \code{"random"}, or the names of one or
#'   more numeric columns in \code{pool_dt}, added up on each row (a blank
#'   adding 0), to rank ascending: each ID by its largest row, lowest values
#'   selected first, an ID blank on every row first of all.  Falls back to
#'   random selection when a named column is not in \code{pool_dt} (callers
#'   such as \code{simulate_exits()} check the names first).
#' @param personnel_id_col Character.  Personnel identifier column name in
#'   \code{pool_dt}.
#'
#' @return Character vector of selected personnel IDs, length
#'   \code{min(n_select, length(pool_ids))}.  Empty \code{character(0)} when
#'   \code{n_select <= 0}.
#' @keywords internal
.select_personnel_subset <- function(pool_ids,
                                     pool_dt,
                                     n_select,
                                     strategy,
                                     personnel_id_col) {

  n_select <- as.integer(min(n_select, length(pool_ids)))
  if (n_select <= 0L) return(character(0))

  # Random draws index into pool_ids rather than sample(pool_ids): for a single
  # numeric ID, sample(12345, 1) would draw from 1:12345 instead of returning
  # 12345. For two or more IDs this draws the same as sample(pool_ids, n).
  if (identical(strategy, "random")) {
    return(pool_ids[sample.int(length(pool_ids), n_select)])
  }

  # Treat strategy as a column name -- rank ascending, lowest values first.
  # Restrict to pool_ids before ranking: pool_dt may be a shared, ungrouped
  # table (e.g. the full active workforce passed once per group from a
  # grouped caller), so ranking over pool_dt unfiltered would rank across
  # every group's candidates together and could return IDs outside pool_ids
  # entirely.
  # Several columns are added up on each row, a blank adding 0, then each
  # person is ranked by their largest row.
  if (all(strategy %in% names(pool_dt))) {
    pool <- pool_dt[get(personnel_id_col) %in% pool_ids]
    pool[, rank_val := .sum_salary_cols(pool, strategy)]
    primary <- pool[, .(rank_val = max(rank_val, na.rm = TRUE)), by = c(personnel_id_col)]
    # Someone blank on every row ranks first, as base max()'s -Inf always placed them
    primary[is.na(rank_val), rank_val := -Inf]
    primary <- primary[order(rank_val)]
    return(head(primary[[personnel_id_col]], n_select))
  }

  # Fallback to random
  pool_ids[sample.int(length(pool_ids), n_select)]
}


#' Build Status Quo Policy Parameters from Panel Data
#'
#' @description
#' Convenience helper that constructs all four canonical policy objects
#' (retirement, exit, movement, hiring) pre-configured for a status quo
#' projection — i.e. one that replicates recently observed behaviour
#' with no policy change.  Panel-based parameters (exit rates, movement
#' transition matrix) are estimated from the supplied data.
#'
#' @details
#' **What each policy does** \cr
#' \describe{
#'   \item{\code{retirement}}{Standard \code{age_and_tenure} rule with
#'     \code{min_age = 60}, \code{min_tenure = 10}, defined-benefit pension
#'     (\code{accrual_rate = 0.02}, \code{max_years = 35},
#'     \code{replacement_cap = 0.80}).  Purely scalar — no panel needed.}
#'   \item{\code{exit}}{Non-retirement attrition at the historically
#'     observed aggregate rate, estimated via
#'     \code{estimate_historical_exit_rates()}.  Falls back to a 5%
#'     annual rate with a warning when fewer than two snapshots are present.}
#'   \item{\code{movement}}{Grade/group transition probabilities estimated
#'     from the panel via \code{estimate_historical_movement_rates()}.  Requires
#'     \code{movement_group_cols} to be specified (see argument).  When the
#'     panel is insufficient (fewer than 2 snapshots) a warning is raised and
#'     \code{policy_table} is left \code{NULL} with a 5% \code{movement_rate}
#'     in \code{defaults} -- but note that
#'     \code{simulate_promotions_transfers()} currently does not apply that
#'     flat rate to single-snapshot data, so this yields no movements.}
#'   \item{\code{hiring}}{Flow-based replacement at 1:1 (\code{replacement_rate
#'     = 1.0}), using \code{salary_scale_dt} for new-hire pay.}
#' }
#'
#' The returned list is designed to be passed directly to
#' \code{simulate_horizon()} and can be inspected or modified before use:
#' \preformatted{
#' policies <- make_status_quo_policies(
#'   contract_dt     = ct,
#'   personnel_dt    = pt,
#'   salary_scale_dt = ss
#' )
#' # Inspect estimated exit rates:
#' policies$exit$policy_table
#' # Override retirement age before running:
#' policies$retirement$defaults$min_age <- 58
#'
#' simulate_horizon(
#'   contract_dt       = ct,
#'   personnel_dt      = pt,
#'   salary_scale_dt   = ss,
#'   n_periods         = 10L,
#'   retirement_policy = policies$retirement,
#'   exit_policy       = policies$exit,
#'   movement_policy   = policies$movement,
#'   hiring_policy     = policies$hiring
#' )
#' }
#'
#' @param contract_dt data.table.  Full panel contract microdata (multiple
#'   \code{ref_date} snapshots).  Used for exit rate and movement baseline
#'   estimation.
#' @param personnel_dt data.table.  Full panel personnel microdata.
#' @param salary_scale_dt data.table.  Pay table injected into the hiring
#'   policy.  Must contain a numeric column with the same name as
#'   \code{salary_cols}.
#' @param movement_group_cols Character vector or \code{NULL}.  Columns that
#'   define mobility states for the movement baseline (e.g.
#'   \code{c("paygrade")}).  \code{NULL} disables movement estimation and the
#'   movement policy is set to \code{NULL} (skip).
#' @param exit_group_cols Character vector or \code{NULL}.  Group columns for
#'   historical exit rate estimation.  \code{NULL} estimates an aggregate rate.
#' @param hiring_group_cols Character vector or \code{NULL}.  Group columns
#'   for the flow-based hiring policy.  \code{NULL} hires at the aggregate
#'   level.
#' @param column_spec_args Column names, from \code{\link{define_column_spec}()}.  Change only
#'   the ones that differ from the \code{govhr} defaults, e.g.
#'   \code{define_column_spec(salary_cols = "base_salary_lcu")}.  See
#'   \code{\link{define_column_spec}} for the keys and defaults.  Pass the same
#'   spec to \code{simulate_horizon()} when you run these policies.
#'
#' @return Named list with four elements:
#'   \describe{
#'     \item{\code{retirement}}{Canonical 3-slot retirement policy list.}
#'     \item{\code{exit}}{Canonical 3-slot exit policy list, with
#'       \code{policy_table} populated from panel estimation (or \code{NULL}
#'       with a scalar fallback when panel is insufficient).}
#'     \item{\code{movement}}{Canonical 3-slot movement policy list, with
#'       \code{policy_table} populated from panel estimation, or \code{NULL}
#'       when \code{movement_group_cols = NULL}.}
#'     \item{\code{hiring}}{Flat hiring policy list ready for
#'       \code{simulate_hiring()}.}
#'   }
#'
#' @export
make_status_quo_policies <- function(contract_dt,
                                     personnel_dt,
                                     salary_scale_dt,
                                     movement_group_cols = NULL,
                                     exit_group_cols     = NULL,
                                     hiring_group_cols   = NULL,
                                     column_spec_args    = define_column_spec()) {

  .Deprecated(msg = paste0(
    "make_status_quo_policies() is deprecated. Use the design_*_status_quo() helpers, which ",
    "estimate retirement from the history instead of assuming a rule: see ?simulate_horizon."
  ))

  if (!data.table::is.data.table(contract_dt))
    contract_dt <- data.table::as.data.table(contract_dt)
  if (!data.table::is.data.table(personnel_dt))
    personnel_dt <- data.table::as.data.table(personnel_dt)

  .check_column_spec(column_spec_args)
  cols <- column_spec_args

  has_panel <- cols$ref_date_col %in% names(contract_dt) &&
               data.table::uniqueN(contract_dt[[cols$ref_date_col]]) >= 2L

  # ------------------------------------------------------------------
  # 1. Retirement — fully scalar, no estimation needed
  # ------------------------------------------------------------------
  retirement <- design_retirement_policy_eligibility(
    retirement_rule_age_tenure(min_age = 60, min_tenure = 10),
    pension_db(accrual_rate = 0.02, max_years = 35, replacement_cap = 0.80)
  )

  # ------------------------------------------------------------------
  # 2. Exits — estimate from panel; fall back to 5% scalar
  # ------------------------------------------------------------------
  if (has_panel) {
    exit_rates <- tryCatch(
      estimate_historical_exit_rates(
        panel_contract_dt  = contract_dt,
        panel_personnel_dt = personnel_dt,
        group_cols         = exit_group_cols,
        column_spec_args   = cols
      ),
      error = function(e) {
        warning("make_status_quo_policies: exit rate estimation failed (",
                conditionMessage(e), "). Falling back to exit_rate = 0.05.",
                call. = FALSE)
        NULL
      }
    )
  } else {
    warning("make_status_quo_policies: fewer than 2 snapshots in contract_dt; ",
            "cannot estimate historical exit rates. Falling back to exit_rate = 0.05.",
            call. = FALSE)
    exit_rates <- NULL
  }

  exit <- list(
    group_cols   = exit_group_cols,
    policy_table = exit_rates,
    defaults = list(
      exit_rate     = 0.05,      # fallback when policy_table estimation fails
      exit_strategy = "random",
      active_types  = c("permanent", "fixed-term", "short-term")
    )
  )

  # ------------------------------------------------------------------
  # 3. Movement — estimate from panel when group_cols supplied
  # ------------------------------------------------------------------
  if (!is.null(movement_group_cols) && has_panel) {
    mov_baseline <- tryCatch(
      estimate_historical_movement_rates(
        contract_dt       = contract_dt,
        group_cols        = movement_group_cols,
        column_spec_args  = cols
      ),
      error = function(e) {
        warning("make_status_quo_policies: movement baseline estimation failed (",
                conditionMessage(e), "). Falling back to movement_rate = 0.05.",
                call. = FALSE)
        NULL
      }
    )
    movement <- list(
      group_cols   = movement_group_cols,
      policy_table = mov_baseline,
      defaults = list(
        movement_rate      = 0.05,
        movement_strategy  = "tenure",
        active_types       = "permanent",
        salary_update_rule = "scale"
      )
    )
  } else if (!is.null(movement_group_cols) && !has_panel) {
    warning("make_status_quo_policies: fewer than 2 snapshots; ",
            "cannot estimate movement baseline. Falling back to movement_rate = 0.05.",
            call. = FALSE)
    movement <- list(
      group_cols   = movement_group_cols,
      policy_table = NULL,
      defaults = list(
        movement_rate      = 0.05,
        movement_strategy  = "tenure",
        active_types       = "permanent",
        salary_update_rule = "scale"
      )
    )
  } else {
    # movement_group_cols = NULL: skip movement module
    movement <- NULL
  }

  # ------------------------------------------------------------------
  # 4. Hiring — flow-based 1:1 replacement
  # ------------------------------------------------------------------
  hiring <- list(
    mode             = "flow",
    group_cols       = hiring_group_cols,
    replacement_rate = 1.0,
    salary_scale     = data.table::copy(salary_scale_dt)
  )

  list(
    retirement = retirement,
    exit       = exit,
    movement   = movement,
    hiring     = hiring
  )
}



