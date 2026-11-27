#' State Update Functions for Promotions and Transfers
#'
#' @description
#' Functions for selecting individuals to promote/transfer using strategy-based
#' ranking engines, and for updating contract_dt and personnel_dt with new
#' group assignments and salaries. Only \code{update_state_with_movement}
#' modifies state.
#'
#' @import data.table
#' @name movement_update
#' @keywords internal
NULL


#' Stochastic Round
#'
#' @description
#' Turns an expected number of people into a whole number: always at least
#' floor(x), with probability (x - floor(x)) of rounding up by one.  A group
#' expecting 0.3 people gets one person three years in ten, so small groups are
#' not stuck at zero and totals match what the rates imply.  This is the one
#' rounding rule for exits, retirements, moves and hires, and it is reproducible
#' under \code{seed}.  It draws one random number per value whatever the value is,
#' so a reform that changes one group's rate leaves the other groups' draws alone.
#'
#' @param x Numeric vector.
#' @return Integer vector, the same length as \code{x}.
#' @keywords internal
stochastic_round <- function(x) {
  floor_x <- floor(x)
  as.integer(floor_x + (stats::runif(length(x)) < x - floor_x))
}


#' Identify Movers from Current Workforce
#'
#' @description
#' Selects individual personnel to promote or transfer based on the
#' computed movement demand table. For each \code{from_group -> to_group}
#' pair, selects exactly \code{n_movers} individuals using the specified
#' strategy (tenure, wage_based, random, reverse_tenure).
#'
#' Requires pre-computed tenure / time-in-grade columns to be available in
#' the merged contract+personnel view, or will compute on-the-fly from
#' the provided contract_dt.
#'
#' @param contract_dt data.table. Current (single-snapshot) contract data
#' @param personnel_dt data.table. Current personnel data
#' @param demand_dt data.table. Output of \code{compute_movement_demand()}
#'   or \code{compute_fixed_rate_movements()}.
#'   Must have columns: from_group, to_group, n_movers
#' @param policy_params List. Canonical three-slot movement policy. Reads:
#'   \describe{
#'     \item{group_cols}{Character vector defining state columns}
#'     \item{defaults$movement_strategy}{Character. \code{"tenure"},
#'       \code{"wage_based"}, \code{"reverse_tenure"}, or \code{"random"}.
#'       If absent, a legacy top-level \code{promotion_strategy} is used,
#'       and failing that \code{"tenure"}.}
#'     \item{promotion_order_col}{Character or \code{NULL}, top level (not
#'       in \code{defaults}). Optional.  When provided, overrides
#'       \code{movement_strategy} ordering by ranking eligible persons on
#'       this column (descending — highest value moved first).  Must be a
#'       numeric column present in \code{contract_dt} or the merged
#'       workforce view.  Default \code{NULL}.}
#'   }
#' @param as_of_date Date or character. Reference date
#' @param baseline_matrix data.table. Full baseline matrix (used to compute
#'   max_salary per grade for wage_based strategy). Can be NULL.
#' @param column_spec_args Complete column specification from
#'   \code{define_column_spec()}.
#'
#' @return data.table with columns:
#'   \describe{
#'     \item{(the caller's personnel ID column)}{Character. Selected mover ID}
#'     \item{from_group}{Character. Origin state key}
#'     \item{to_group}{Character. Destination state key}
#'   }
#' @keywords internal
identify_movers <- function(contract_dt,
                             personnel_dt,
                             demand_dt,
                             policy_params,
                             as_of_date,
                             baseline_matrix = NULL,
                             column_spec_args = define_column_spec()) {
  personnel_id_col  <- column_spec_args$personnel_id_col
  start_date_col    <- column_spec_args$start_date_col
  end_date_col      <- column_spec_args$end_date_col
  contract_type_col <- column_spec_args$contract_type_col
  salary_col        <- column_spec_args$salary_cols
  ref_date_col      <- column_spec_args$ref_date_col

  as_of_date <- validate_date_format(as_of_date, "as_of_date")

  if (is.null(demand_dt) || nrow(demand_dt) == 0) {
    return(.movers_table(character(0), character(0), character(0), personnel_id_col))
  }

  group_cols         <- policy_params$group_cols
  movement_strategy  <- policy_params$defaults$movement_strategy %||%
                        policy_params$promotion_strategy %||% "tenure"
  promotion_order_col <- policy_params$promotion_order_col

  # ------------------------------------------------------------------
  # Build active workforce view with all needed ranking columns
  # ------------------------------------------------------------------
  active_contracts <- .covered_by_policy(get_active_contracts(
    contract_dt = contract_dt,
    as_of_date = as_of_date,
    start_date_col = start_date_col,
    end_date_col = end_date_col,
    contract_type_col = contract_type_col
  ), policy_params, contract_type_col)

  # One row per active person (primary contract)
  workforce <- active_contracts[
    personnel_dt[get(column_spec_args$status_col) == "active"],
    on = personnel_id_col,
    nomatch = NULL
  ]

  workforce <- get_primary_contract(
    contract_dt = workforce,
    personnel_id_col = personnel_id_col,
    contract_id_col = column_spec_args$contract_id_col,
    start_date_col = start_date_col,
    salary_col = salary_col
  )

  # Add group key
  workforce[, .from_group := do.call(paste, c(.SD, sep = "||")), .SDcols = group_cols]

  # ------------------------------------------------------------------
  # Compute tenure (total) for tenure-based strategies
  # ------------------------------------------------------------------
  needs_tenure <- movement_strategy %in% c("tenure", "reverse_tenure")

  # promotion_order_col is a user-supplied numeric column; if it's not already
  # in the workforce view, check contract_dt (and join if needed).
  if (!is.null(promotion_order_col)) {
    if (!promotion_order_col %in% names(workforce)) {
      if (promotion_order_col %in% names(contract_dt)) {
        poc_dt <- unique(contract_dt[, c(personnel_id_col, promotion_order_col),
                                      with = FALSE])
        workforce <- poc_dt[workforce, on = personnel_id_col]
      } else {
        warning("promotion_order_col '", promotion_order_col,
                "' not found in contract_dt or workforce view; ",
                "falling back to promotion_strategy.", call. = FALSE)
        promotion_order_col <- NULL
      }
    }
  }

  if (needs_tenure) {
    tenure_dt <- compute_tenure(
      contract_dt = contract_dt,
      as_of_date = as_of_date,
      personnel_id_col = personnel_id_col,
      contract_id_col = column_spec_args$contract_id_col,
      start_date_col = start_date_col,
      end_date_col = end_date_col,
      contract_type_col = contract_type_col
    )
    workforce <- tenure_dt[workforce, on = personnel_id_col]
  }

  # ------------------------------------------------------------------
  # Compute time-in-grade for tenure-based PROMOTION strategy
  # ------------------------------------------------------------------
  needs_tig <- (movement_strategy == "tenure")
  if (needs_tig && ref_date_col %in% names(contract_dt)) {
    tig_dt <- compute_time_in_grade(
      contract_dt = contract_dt,
      as_of_date = as_of_date,
      group_cols = group_cols,
      column_spec_args = column_spec_args
    )
    workforce <- tig_dt[workforce, on = personnel_id_col]
  } else if (needs_tig) {
    # Fall back to start_date if no panel data
    workforce[, time_in_grade := as.numeric(
      difftime(as_of_date, get(start_date_col), units = "days")
    ) / 365.25]
  }

  # ------------------------------------------------------------------
  # Compute max_salary per from_group for wage_based promotion
  # ------------------------------------------------------------------
  if (movement_strategy == "wage_based" && salary_col %in% names(workforce)) {
    max_salary_dt <- workforce[, .(max_salary = max(get(salary_col), na.rm = TRUE)),
                               by = .(.from_group)]
    workforce <- max_salary_dt[workforce, on = ".from_group"]
    workforce[, salary_ratio := get(salary_col) / max_salary]
    workforce[is.na(salary_ratio) | !is.finite(salary_ratio), salary_ratio := 0]
  }

  # ------------------------------------------------------------------
  # Select movers for each from_group -> to_group transition
  # ------------------------------------------------------------------
  # Guard: a person can only be selected ONCE across all transitions
  already_selected <- character(0)

  mover_list <- vector("list", nrow(demand_dt))

  for (i in seq_len(nrow(demand_dt))) {
    row          <- demand_dt[i]
    fg           <- row$from_group
    tg           <- row$to_group
    n_select     <- row$n_movers

    # Eligible pool: in the from_group and not yet selected
    pool <- workforce[.from_group == fg & !get(personnel_id_col) %in% already_selected]

    if (nrow(pool) == 0 || n_select <= 0L) {
      next
    }

    # Cap to available pool
    n_select <- min(n_select, nrow(pool))

    selected_ids <- if (!is.null(promotion_order_col) &&
                        promotion_order_col %in% names(pool)) {
      data.table::setorderv(pool, promotion_order_col, order = -1L)
      head(pool[[personnel_id_col]], n_select)
    } else {
      switch(
        movement_strategy,

        "tenure" = {
          if ("time_in_grade" %in% names(pool)) {
            data.table::setorderv(pool, "time_in_grade", order = -1L)
          } else {
            data.table::setorderv(pool, start_date_col, order = 1L)
          }
          head(pool[[personnel_id_col]], n_select)
        },

        "wage_based" = {
          if ("salary_ratio" %in% names(pool)) {
            data.table::setorderv(pool, "salary_ratio", order = 1L)
          }
          head(pool[[personnel_id_col]], n_select)
        },

        "reverse_tenure" = {
          if ("tenure_years" %in% names(pool)) {
            data.table::setorderv(pool, "tenure_years", order = 1L)
          }
          head(pool[[personnel_id_col]], n_select)
        },

        # default: random
        sample(pool[[personnel_id_col]], size = n_select, replace = FALSE)
      )
    }

    if (length(selected_ids) == 0) next

    mover_list[[i]] <- .movers_table(selected_ids, fg, tg, personnel_id_col)

    already_selected <- c(already_selected, selected_ids)
  }

  movers_dt <- data.table::rbindlist(
    mover_list[!vapply(mover_list, is.null, logical(1L))],
    fill = TRUE, use.names = TRUE
  )

  if (nrow(movers_dt) == 0) {
    movers_dt <- .movers_table(character(0), character(0), character(0), personnel_id_col)
  }

  return(movers_dt)
}

# One row per mover, under the caller's name for the ID column.
.movers_table <- function(ids, from_group, to_group, personnel_id_col) {
  movers <- data.table::data.table(.id = ids, from_group = from_group, to_group = to_group)
  data.table::setnames(movers, ".id", personnel_id_col)
  movers
}


#' Update State with Movement (Promotions and Transfers)
#'
#' @description
#' The ONLY function that modifies state in the promotions/transfers module.
#' Updates \code{contract_dt} to reflect new group assignments (the
#' \code{group_cols} columns) and, when \code{salary_update_rule = "scale"},
#' re-assigns salary from the salary scale for all selected movers.  A mover moves
#' on their main contract only (see \code{\link{get_primary_contract}}): a second
#' job, a closed contract or a pension row stays as it is.
#'
#' @param contract_dt data.table. Current contract data (modified in place,
#'   see Data Integrity)
#' @param personnel_dt data.table. Current personnel data (returned unchanged)
#' @param movers_dt data.table. Output of \code{identify_movers()}.
#'   Must have columns: \code{personnel_id_col}, from_group, to_group
#' @param policy_params List. Canonical three-slot movement policy. Reads:
#'   \describe{
#'     \item{group_cols}{Character vector defining state columns}
#'     \item{defaults$salary_update_rule}{Character. How to set salary after
#'       a move: \code{"scale"} (default) assigns the destination salary
#'       from the salary scale; \code{"keep"} retains the mover's current
#'       salary. A legacy top-level \code{salary_update_rule} is also
#'       accepted.}
#'     \item{salary_scale}{data.table. Legacy fallback, used only when
#'       \code{salary_scale_dt} is \code{NULL}.}
#'   }
#' @param salary_scale_dt data.table or \code{NULL}. Salary scale keyed on
#'   \code{group_cols}, one row per group, with the pay in a column named
#'   \code{salary_cols}.
#' @param as_of_date Date or character. Reference date
#' @param column_spec_args Complete column specification from
#'   \code{define_column_spec()}.  \code{salary_cols} is the pay column, in
#'   \code{contract_dt} and in the salary scale.
#'
#' @return List containing:
#'   \describe{
#'     \item{contract_dt}{Updated contract data}
#'     \item{personnel_dt}{Updated personnel data (unchanged in current spec)}
#'   \item{movers_dt}{The input movers_dt with a \code{salary_before} column
#'     added (pre-move salary summed across the mover's contracts)}
#'   }
#' @section Data Integrity:
#'   Modifies \code{contract_dt} **in place** via data.table reference semantics
#'   before returning the list.  Pass \code{data.table::copy()} if the original
#'   must be preserved.
#' @keywords internal
update_state_with_movement <- function(contract_dt,
                                       personnel_dt,
                                       movers_dt,
                                       policy_params,
                                       salary_scale_dt = NULL,
                                       as_of_date,
                                       column_spec_args = define_column_spec()) {
  personnel_id_col <- column_spec_args$personnel_id_col
  salary_col       <- column_spec_args$salary_cols

  as_of_date <- validate_date_format(as_of_date, "as_of_date")

  # Guard: no movers
  if (is.null(movers_dt) || nrow(movers_dt) == 0) {
    return(list(
      contract_dt  = contract_dt,
      personnel_dt = personnel_dt,
      movers_dt    = movers_dt
    ))
  }

  # ------------------------------------------------------------------
  # Capture pre-move salary per mover (summed across all contracts per person)
  # Must happen BEFORE any group or salary updates are applied.
  # ------------------------------------------------------------------
  mover_ids <- movers_dt[[personnel_id_col]]
  pre_salary_dt <- contract_dt[
    get(personnel_id_col) %in% mover_ids,
    .(salary_before = sum(get(salary_col), na.rm = TRUE)),
    by = c(personnel_id_col)
  ]
  # NECESSARY copy: adds salary_before column to movers_dt without modifying caller's object.
  movers_dt <- data.table::copy(movers_dt)
  movers_dt <- pre_salary_dt[movers_dt, on = personnel_id_col]
  # If no salary column in contract_dt, default to 0
  movers_dt[is.na(salary_before), salary_before := 0]

  group_cols         <- policy_params$group_cols
  salary_scale       <- salary_scale_dt %||% policy_params$salary_scale
  salary_update_rule <- policy_params$defaults$salary_update_rule %||%
                        policy_params$salary_update_rule %||% "scale"

  if (!salary_update_rule %in% c("scale", "keep")) {
    stop('policy_params$salary_update_rule must be "scale" or "keep"', call. = FALSE)
  }

  # ------------------------------------------------------------------
  # Validate salary_scale (only needed when rule = "scale")
  # ------------------------------------------------------------------
  if (salary_update_rule == "scale" &&
      (is.null(salary_scale) || !data.table::is.data.table(salary_scale))) {
    stop("policy_params$salary_scale must be a data.table", call. = FALSE)
  }

  if (salary_update_rule == "scale") {
    .check_pay_column(salary_scale, salary_col, "salary_scale")

    if (anyDuplicated(salary_scale, by = group_cols)) {
      stop("Duplicate keys found in salary_scale for group_cols: ",
           paste(group_cols, collapse = ", "),
           ". Ensure salary_scale has unique rows per group.", call. = FALSE)
    }
  }

  # ------------------------------------------------------------------
  # Split to_group key back into group_col values
  # ------------------------------------------------------------------
  # No copy() needed here — movers_dt was already copied above to add salary_before
  movers_dt[, c(paste0(".new_", group_cols)) :=
              data.table::tstrsplit(to_group, split = "||", fixed = TRUE)]

  # ------------------------------------------------------------------
  # Update group columns in contract_dt for each mover
  # ------------------------------------------------------------------
  # Use a join approach: set new group values in one pass
  # Build a lookup: personnel_id -> new group values
  update_lookup <- movers_dt[, c(personnel_id_col, paste0(".new_", group_cols)),
                              with = FALSE]
  data.table::setnames(update_lookup,
                       paste0(".new_", group_cols),
                       group_cols)

  # Check for duplicate key detection
  if (anyDuplicated(update_lookup, by = personnel_id_col)) {
    warning("Some personnel appear in multiple movement transitions. ",
            "Only the last transition will be applied.", call. = FALSE)
    update_lookup <- unique(update_lookup, by = personnel_id_col, fromLast = TRUE)
  }

  mover_pids <- update_lookup[[personnel_id_col]]

  # A mover moves on their main contract only, the one they were selected on. A
  # second job, a closed contract or a pension row stays as it is.
  main_contracts <- get_primary_contract(
    contract_dt = .covered_by_policy(get_active_contracts(
      contract_dt = contract_dt[get(personnel_id_col) %in% mover_pids],
      as_of_date = as_of_date,
      start_date_col = column_spec_args$start_date_col,
      end_date_col = column_spec_args$end_date_col,
      contract_type_col = column_spec_args$contract_type_col
    ), policy_params, column_spec_args$contract_type_col),
    personnel_id_col = personnel_id_col,
    contract_id_col = column_spec_args$contract_id_col,
    start_date_col = column_spec_args$start_date_col,
    salary_col = salary_col
  )
  is_main <- contract_dt[[column_spec_args$contract_id_col]] %in%
    main_contracts[[column_spec_args$contract_id_col]]

  for (gc in group_cols) {
    # The new values come out of the group key as text: give them the column's type
    new_vals <- update_lookup[[gc]]
    if (!is.factor(contract_dt[[gc]])) storage.mode(new_vals) <- storage.mode(contract_dt[[gc]])
    names(new_vals) <- mover_pids

    contract_dt[is_main, (gc) := new_vals[get(personnel_id_col)]]
  }

  # ------------------------------------------------------------------
  # Re-assign salary based on new group (skipped when rule = "keep")
  # ------------------------------------------------------------------
  if (salary_update_rule == "scale") {
    # Build salary lookup: group_col values -> salary
    scale_subset <- unique(salary_scale[, c(group_cols, salary_col), with = FALSE])

    # Add group key to scale_subset
    scale_subset[, .group_key := do.call(paste, c(.SD, sep = "||")), .SDcols = group_cols]

    # Build a personnel_id -> new salary lookup via to_group key
    salary_lookup <- movers_dt[, c(personnel_id_col, "to_group"), with = FALSE]
    data.table::setnames(salary_lookup, "to_group", ".group_key")
    salary_lookup <- scale_subset[, .(.group_key, .new_salary = get(salary_col))][
      salary_lookup, on = ".group_key"
    ]
    salary_lookup <- salary_lookup[!is.na(.new_salary)]

    if (nrow(salary_lookup) > 0) {
      new_salary_vec <- salary_lookup$.new_salary
      names(new_salary_vec) <- salary_lookup[[personnel_id_col]]

      # Ensure salary column exists in contract_dt
      if (!salary_col %in% names(contract_dt)) {
        contract_dt[, (salary_col) := NA_real_]
      }

      contract_dt[is_main & get(personnel_id_col) %in% names(new_salary_vec),
                  (salary_col) := new_salary_vec[get(personnel_id_col)]]
    }

    # Warn if any movers didn't get a salary assigned
    n_unmatched <- length(setdiff(mover_pids, salary_lookup[[personnel_id_col]]))
    if (n_unmatched > 0) {
      warning(n_unmatched, " mover(s) could not be matched to salary_scale. ",
              "Their salary was not updated.", call. = FALSE, immediate. = TRUE)
    }
  }
  # salary_update_rule == "keep": salaries left unchanged in contract_dt

  # Clean up temporary columns from movers_dt
  movers_dt[, c(paste0(".new_", group_cols)) := NULL]

  return(list(
    contract_dt  = contract_dt,
    personnel_dt = personnel_dt,
    movers_dt    = movers_dt
  ))
}
