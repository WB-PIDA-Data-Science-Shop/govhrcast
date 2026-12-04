#' State Update Functions for Retirement
#'
#' @description
#' Functions for updating contract_dt and personnel_dt after retirement events.
#' Handles primary contract selection and status updates.
#'
#' @import data.table
#' @name retirement_update
#' @keywords internal
NULL

#' Update Contracts for Retirees
#'
#' @description
#' Applies retirement to \code{contract_dt}.  Every contract a retiree holds on
#' the payroll ends on \code{as_of_date}.  Their main contract becomes their
#' pension row: type \code{"pensioner"}, the pension in the first salary
#' column and the other salary columns blank, the way harmonized data hold a
#' pension.  Any other job ends as \code{"inactive"} with its pay left as it
#' was, the same as an exit.  Pension rows are off the payroll, so the pension
#' never enters the wage bill; its cost is counted from the pensioner register.
#'
#' @param contract_dt data.table.  Contract register (modified in place by
#'   \code{:=}).  Required columns: \code{personnel_id_col},
#'   \code{contract_id_col}, \code{contract_type_col}, \code{end_date_col},
#'   \code{salary_cols}.
#' @param retirees_dt data.table.  The retirees as
#'   \code{\link{prepare_retiree_data}} gives them, with their pension added:
#'   \code{personnel_id_col}, \code{contract_id_col} (their main contract) and
#'   \code{pension}.  The main contract is matched on the person and the
#'   contract, so a contract ID someone else also holds is left alone.
#' @param as_of_date Date.  The simulation period date.  Stamped as
#'   \code{end_date_col} on all closing contracts.
#' @param column_spec_args Complete column specification
#'   (\code{define_column_spec()}), in the caller's column names. Keys read:
#'   \code{personnel_id_col} and \code{contract_id_col} (in both tables);
#'   \code{end_date_col} (set to \code{as_of_date} on every closing contract);
#'   \code{salary_cols} (the first holds the pension on the pension row, the
#'   rest are blanked there; other jobs keep their pay);
#'   \code{contract_type_col} (\code{"pensioner"} for the main contract,
#'   \code{"inactive"} for other jobs; contracts already off the payroll are
#'   skipped).
#'
#' @section Data Integrity:
#' \code{contract_dt} is modified in place via \code{data.table} \code{:=}.
#' The caller's object is mutated.  Pass \code{data.table::copy(contract_dt)}
#' if the original must be preserved (\code{\link{simulate_retirement}} does
#' this automatically at entry).
#'
#' @return \code{contract_dt} (invisibly; the same object, modified in place).
#' @keywords internal
update_contracts_for_retirees <- function(contract_dt,
                                          retirees_dt,
                                          as_of_date,
                                          column_spec_args = define_column_spec()) {
  personnel_id_col  <- column_spec_args$personnel_id_col
  contract_id_col   <- column_spec_args$contract_id_col
  end_date_col      <- column_spec_args$end_date_col
  salary_cols       <- column_spec_args$salary_cols
  contract_type_col <- column_spec_args$contract_type_col

  # If no retirees, return unchanged
  if (nrow(retirees_dt) == 0) {
    return(contract_dt)
  }

  # Every contract a retiring person holds on the payroll ends today, as an exit
  # would, its pay left as it was. Rows already off the payroll are untouched.
  leaving <- contract_dt[[personnel_id_col]] %in% retirees_dt[[personnel_id_col]] &
    .on_payroll(contract_dt[[contract_type_col]])
  contract_dt[leaving, c(contract_type_col, end_date_col) := list("inactive", as_of_date)]

  # Their main contract becomes their pension row: the pension in the first
  # salary column, the other salary columns blank, so the row reads as the
  # pension, as it does in harmonized data. Matched on the person as well as the
  # contract, so a contract ID another person also holds is left alone.
  main <- c(personnel_id_col, contract_id_col)
  contract_dt[retirees_dt, on = main, c(contract_type_col, salary_cols) := c(
    list("pensioner", as.numeric(i.pension)), rep(list(NA_real_), length(salary_cols) - 1L))]

  return(contract_dt)
}


#' Update Personnel Status for Retirees
#'
#' @description
#' Sets \code{status_col} to \code{"pensioner"} in \code{personnel_dt} for
#' every person in \code{retirees_dt}. It goes by who retired this period, not
#' by who holds a pension row, because someone can hold a pension and a working
#' contract without retiring from the job.
#'
#' @param personnel_dt data.table.  Personnel register (modified in place).
#'   Required columns: \code{personnel_id_col}, \code{status_col}.
#' @param retirees_dt data.table.  Table of confirmed retirees.  Only
#'   \code{personnel_id_col} is used.
#' @param personnel_id_col Character.  Personnel identifier column in both
#'   tables.  (default: \code{"personnel_id"}).
#' @param status_col Character.  Employment status column in
#'   \code{personnel_dt}.  (default: \code{"employment_status"}).
#'
#' @section Data Integrity:
#' \code{personnel_dt} is modified in place via \code{data.table} \code{:=}.
#' The caller's object is mutated.  \code{\link{simulate_retirement}} passes a
#' deep copy so the caller's original is unaffected.
#'
#' @return \code{personnel_dt} (invisibly; the same object, modified in place).
#' @keywords internal
update_personnel_for_retirees <- function(personnel_dt,
                                          retirees_dt,
                                          personnel_id_col = "personnel_id",
                                          status_col       = "employment_status") {
  personnel_dt[get(personnel_id_col) %in% retirees_dt[[personnel_id_col]],
               (status_col) := "pensioner"]
  invisible(personnel_dt)
}
