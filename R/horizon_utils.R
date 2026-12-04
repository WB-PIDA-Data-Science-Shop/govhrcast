# Internal helpers used only by simulate_scenario() / simulate_horizon().

#' Say Which Payroll Groups Have No Rate
#'
#' @description
#' Called once per module by `prepare_horizon_inputs()`, so a group that a rate
#' table leaves out (and that therefore never exits, moves or retires by rate)
#' is reported rather than frozen silently. Groups are compared by the rate
#' table's keys other than whole-year age and tenure, which are not on
#' contracts. Prints a message naming up to five such groups; prints nothing
#' when every group has a rate, when there is no table, or when the table has
#' no other keys.
#'
#' @param module Character. The module's name, for the message.
#' @param consequence Character. What happens to those groups, for the message.
#' @param rate_table data.table or `NULL`. The module's rate table.
#' @param group_cols Character. The rate table's keys.
#' @param contract_dt data.table. The contracts at the baseline date.
#' @param contract_type_col Character. The contract type column, to find who is
#'   on the payroll.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
.report_groups_without_rate <- function(module, consequence, rate_table, group_cols,
                                        contract_dt, contract_type_col) {
  # Whole-year age and tenure are not on contracts: the check is by the other keys
  group_cols <- setdiff(group_cols, c("age_yr_int", "tenure_yr_int"))
  if (is.null(rate_table) || length(group_cols) == 0L) return(invisible(NULL))

  group_key <- function(dt) do.call(paste, c(dt[, group_cols, with = FALSE], sep = "||"))
  staffed <- stats::na.omit(
    unique(contract_dt[.on_payroll(get(contract_type_col)), group_cols, with = FALSE])
  )
  rated <- if ("from_group" %in% names(rate_table)) rate_table$from_group else group_key(rate_table)
  missing_groups <- setdiff(group_key(staffed), rated)

  if (length(missing_groups) > 0L) {
    shown <- paste(utils::head(missing_groups, 5L), collapse = ", ")
    if (length(missing_groups) > 5L) shown <- paste0(shown, ", ...")
    message("simulate_horizon: ", module, ": ", length(missing_groups),
            " group(s) on the payroll have no rate in the table (", shown, "). ", consequence)
  }
  invisible(NULL)
}

#' Say What Share of Gross Pay the Salary Columns Cover
#'
#' @description
#' When the data holds gross pay (`gross_col`, `gross_salary_lcu` in govhr's
#' dictionary: total pay) but
#' the salary columns are other columns, any pay in neither them nor the
#' simulated allowances is left out of the wage bill. Called once by
#' `prepare_horizon_inputs()`, this prints a message giving the share of gross
#' pay on the payroll at the start that the salary columns add up to, so a
#' short wage bill is seen rather than missed. Prints nothing when gross pay is
#' a salary column, is not in the data, or is fully covered.
#'
#' @param contract_dt data.table. The contracts at the baseline date.
#' @param contract_type_col Character. The contract type column, to find who is
#'   on the payroll.
#' @param salary_cols Character. The salary columns.
#' @param gross_col Character. The gross pay column, from
#'   `column_spec_args$gross_col`.
#' @param simulate_allowances Logical. Whether an allowance policy is set; the
#'   message then says the allowances may make up the rest.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
.report_salary_cols_coverage <- function(contract_dt, contract_type_col, salary_cols, gross_col,
                                         simulate_allowances) {
  if (!gross_col %in% names(contract_dt) || gross_col %in% salary_cols) return(invisible(NULL))
  total   <- .active_wage_bill(contract_dt, contract_type_col, gross_col)
  covered <- .active_wage_bill(contract_dt, contract_type_col, salary_cols)
  if (total > 0 && covered < total) {
    message("simulate_horizon: the salary columns (", paste(salary_cols, collapse = ", "),
            ") add up to ", round(100 * covered / total, 1), "% of ", gross_col, " at the ",
            "start. The rest (allowances, other pay) is not in the wage bill",
            if (simulate_allowances) " unless the allowance policy adds it" else "", ".")
  }
  invisible(NULL)
}

#' Find the Latest Snapshot Both Tables Hold
#'
#' @description
#' Where a projection starts when the caller gives no `baseline_date`. If the
#' personnel table has no date column, the contract table decides.
#'
#' @param contract_dt,personnel_dt data.table. The input panels.
#' @param ref_date_col Character. Name of the snapshot date column.
#' @return Date. Stops if no snapshot date is found in both tables.
#' @keywords internal
.latest_snapshot <- function(contract_dt, personnel_dt, ref_date_col) {
  dates <- contract_dt[[ref_date_col]]
  if (ref_date_col %in% names(personnel_dt)) {
    dates <- dates[dates %in% personnel_dt[[ref_date_col]]]
  }
  if (all(is.na(dates))) {
    stop(
      "simulate_horizon: found no snapshot date in '", ref_date_col, "' that both ",
      "contract_dt and personnel_dt hold, so the projection has no starting point. ",
      "Pass baseline_date, the date your data describe.",
      call. = FALSE
    )
  }
  as.Date(max(dates, na.rm = TRUE))
}

#' Create an Empty Pensioner Register
#'
#' @description
#' The pensioner register before anyone is on it, with its columns and types
#' set, so registers from different years and runs stack with `rbindlist()`.
#'
#' @param personnel_id_col Character. The caller's name for the person ID
#'   column.
#' @return Zero-row data.table with the person ID column, `pension_amount`,
#'   `final_salary`, `tenure_years_at_retirement`, `age_at_retirement`,
#'   `retire_reason` and `period_date`.
#' @keywords internal
.empty_pensioner_register <- function(personnel_id_col) {
  register <- data.table::data.table(
    .id                        = character(0),
    pension_amount             = numeric(0),   # COLA-adjusted each period
    final_salary               = numeric(0),   # salary at moment of retirement
    tenure_years_at_retirement = numeric(0),
    age_at_retirement          = numeric(0),
    retire_reason              = character(0), # "rule" or "status_quo"; blank for people retired before the projection
    period_date                = as.Date(character(0))
  )
  data.table::setnames(register, ".id", personnel_id_col)
}

#' Move a Date Forward by Whole Years, Months or Days
#'
#' @description
#' Gives the date of each projected year: the baseline plus `n` years.
#' Calendar arithmetic, so 1 March plus one year is 1 March.
#'
#' @param date Date. The starting date.
#' @param n Integer. How many units to move forward. Default 1.
#' @param unit Character. `"year"` (default), `"month"` or `"day"`.
#' @return Date. Stops on an unknown `unit`.
#' @keywords internal
.advance_period <- function(date, n = 1L, unit = "year") {
  switch(
    unit,
    year  = seq(date, by = "year",  length.out = n + 1L)[n + 1L],
    month = seq(date, by = "month", length.out = n + 1L)[n + 1L],
    day   = date + as.integer(n),
    stop(".advance_period: unknown unit '", unit, "'", call. = FALSE)
  )
}

#' Set the Dictionary's Pay Columns on One Year's Snapshot
#'
#' @description
#' Makes a simulated year's contracts read like govhr data, so the returned
#' microdata can be analysed and plotted like the input (e.g. in govhrapp).
#' Called by `simulate_horizon()` on each year's returned snapshot only, never
#' on the tables the simulation carries on with. Only columns the data hold are
#' touched:
#' - `allowance_lcu`: the contract's simulated allowances that year, all types
#'   added up; blank with no allowance policy, or for a contract with no
#'   allowance (e.g. a pension row).
#' - The gross column (`gross_col`, `gross_salary_lcu` in the dictionary): the
#'   salary columns added up plus those allowances, a blank part counting 0;
#'   blank only when there is neither. On a pension row it is the pension.
#' - `base_salary_lcu` and `net_salary_lcu`, when they are not salary columns:
#'   blank, since they are not simulated.
#'
#' A column listed in `salary_cols` is left as simulated. `allowance_lcu`,
#' `base_salary_lcu` and `net_salary_lcu` are the dictionary's fixed names; only
#' gross pay can be renamed, through `column_spec_args`.
#'
#' @param ct data.table. One year's contract snapshot; changed in place.
#' @param year_allowances data.table or `NULL`. That year's rows of the
#'   allowance ledger (`amount` per person, contract and type), or `NULL` when
#'   no allowances are simulated.
#' @param salary_cols Character. The salary columns, from
#'   `column_spec_args$salary_cols`.
#' @param gross_col Character. The gross pay column, from
#'   `column_spec_args$gross_col`.
#' @param personnel_id_col,contract_id_col Character. The person and contract
#'   ID columns, in both tables. Allowances are matched on both, since two
#'   people may share a contract ID.
#' @return `ct`, with the pay columns set.
#' @keywords internal
.set_dictionary_pay <- function(ct, year_allowances, salary_cols, gross_col,
                                personnel_id_col, contract_id_col) {
  alw <- rep(NA_real_, nrow(ct))
  if (!is.null(year_allowances)) {
    # By person and contract: two people may share a contract ID
    keys <- c(personnel_id_col, contract_id_col)
    alw <- year_allowances[, list(amount = sum(amount)), by = keys][ct, on = keys, amount]
  }
  if ("allowance_lcu" %in% names(ct) && !"allowance_lcu" %in% salary_cols) {
    ct[, ("allowance_lcu") := alw]
  }
  if (gross_col %in% names(ct) && !gross_col %in% salary_cols) {
    # The same rule as pay itself: blank parts add 0, blank only when all are
    parts <- list(pay = .sum_salary_cols(ct, salary_cols), allowances = alw)
    ct[, (gross_col) := .sum_salary_cols(parts, c("pay", "allowances"))]
  }
  blank <- setdiff(intersect(c("base_salary_lcu", "net_salary_lcu"), names(ct)), salary_cols)
  if (length(blank) > 0L) ct[, (blank) := NA_real_]
  ct[]
}
