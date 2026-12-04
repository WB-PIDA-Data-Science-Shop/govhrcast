# Unit tests for simulate_hiring.R
# Testing the main orchestrator function

library(testthat)
library(data.table)

# =============================================================================
# Test data setup
# =============================================================================

create_complete_test_data <- function() {
  contract_dt <- data.table(
    contract_id = paste0("C", 1:30),
    personnel_id = paste0("P", 1:30),
    start_date = as.Date("2020-01-01"),
    end_date = as.Date(c(rep(NA, 25), rep("2023-12-31", 5))),
    gross_salary_lcu = rep(c(50000, 60000, 70000), 10),
    department = rep(c("HR", "IT", "Finance"), 10),
    paygrade = rep(c("G5", "G6"), 15),
    contract_type = c(rep("permanent", 25), rep("inactive", 5))
  )
  
  personnel_dt <- data.table(
    personnel_id = paste0("P", 1:30),
    birth_date = as.Date("1965-01-01"),  # Age 59 at ref_date 2024-06-01
    employment_status = c(rep("active", 25), rep("inactive", 5))
  )
  
  list(contract_dt = contract_dt, personnel_dt = personnel_dt)
}

# =============================================================================
# Test simulate_hiring() with stock mode
# =============================================================================

test_that("simulate_hiring works with stock mode", {
  test_data <- create_complete_test_data()
  
  stock_targets <- data.table(
    department = c("HR", "IT", "Finance"),
    target_stock = c(10, 12, 8)
  )
  
  salary_scale <- data.table(
    department = c("HR", "IT", "Finance"),
    gross_salary_lcu = c(50000, 60000, 55000)
  )
  
  policy_params <- list(
    mode = "stock",
    group_cols = c("department"),
    stock_targets = stock_targets,
    salary_scale = salary_scale
  )
  
  results <- simulate_hiring(
    contract_dt = test_data$contract_dt,
    personnel_dt = test_data$personnel_dt,
    policy_params = policy_params,
    as_of_date = as.Date("2024-06-01")
  )
  
  expect_type(results, "list")
  expect_true(all(c("summary", "contract_dt", "personnel_dt", 
                    "adjustment_dt", "new_hires_dt") %in% names(results)))
  
  expect_s3_class(results$summary, "data.table")
  expect_s3_class(results$contract_dt, "data.table")
  expect_s3_class(results$personnel_dt, "data.table")
  expect_s3_class(results$adjustment_dt, "data.table")
  
  # Check summary structure
  expect_true(all(c("n_new_hires", "net_headcount_change", "total_headcount",
                    "total_new_salary_cost") %in% names(results$summary)))
})

test_that("simulate_hiring works with flow mode", {
  test_data <- create_complete_test_data()
  
  # Create retirees data
  retirees_dt <- data.table(
    personnel_id = paste0("P", 1:5),
    department = c("HR", "HR", "IT", "IT", "Finance")
  )
  
  salary_scale <- data.table(
    department = c("HR", "IT", "Finance"),
    gross_salary_lcu = c(50000, 60000, 55000)
  )
  
  policy_params <- list(
    mode = "flow",
    group_cols = c("department"),
    replacement_rate = 1.0,
    salary_scale = salary_scale
  )
  
  results <- simulate_hiring(
    contract_dt = test_data$contract_dt,
    personnel_dt = test_data$personnel_dt,
    policy_params = policy_params,
    leavers_dt = retirees_dt,
    as_of_date = as.Date("2024-06-01")
  )
  
  expect_type(results, "list")
  expect_s3_class(results$summary, "data.table")
  
  # Should hire to replace retirees
  expect_true(results$summary$n_new_hires > 0)
})

test_that("simulate_hiring handles no adjustments needed", {
  test_data <- create_complete_test_data()
  
  # Set targets equal to current stock
  stock_targets <- data.table(
    department = c("HR", "IT", "Finance"),
    target_stock = c(8, 9, 8)  # Approximately current levels
  )
  
  salary_scale <- data.table(
    department = c("HR", "IT", "Finance"),
    gross_salary_lcu = c(50000, 60000, 55000)
  )
  
  policy_params <- list(
    mode = "stock",
    group_cols = c("department"),
    stock_targets = stock_targets,
    salary_scale = salary_scale
  )
  
  results <- simulate_hiring(
    contract_dt = test_data$contract_dt,
    personnel_dt = test_data$personnel_dt,
    policy_params = policy_params,
    as_of_date = as.Date("2024-06-01")
  )
  
  expect_type(results, "list")
  expect_s3_class(results$summary, "data.table")
  
  # Should handle gracefully even if no hires needed
  expect_true(is.numeric(results$summary$n_new_hires))
})

test_that("simulate_hiring handles downsizing", {
  test_data <- create_complete_test_data()
  
  # Set very low targets
  stock_targets <- data.table(
    department = c("HR", "IT", "Finance"),
    target_stock = c(2, 3, 2)
  )
  
  policy_params <- list(
    mode = "stock",
    group_cols = c("department"),
    stock_targets = stock_targets,
    salary_scale = NULL,
    removal_strategy = "last_hired_first"
  )
  
  results <- simulate_hiring(
    contract_dt = test_data$contract_dt,
    personnel_dt = test_data$personnel_dt,
    policy_params = policy_params,
    as_of_date = as.Date("2024-06-01")
  )
  
  expect_type(results, "list")
  expect_s3_class(results$summary, "data.table")
  
  # Net headcount change should be negative
  expect_true(results$summary$net_headcount_change < 0)
  expect_equal(results$summary$n_new_hires, 0)  # No new hires in downsizing
})

test_that("simulate_hiring preserves input data (copy-once pattern)", {
  test_data <- create_complete_test_data()
  original_contract_nrow <- nrow(test_data$contract_dt)
  original_personnel_nrow <- nrow(test_data$personnel_dt)
  
  stock_targets <- data.table(
    department = c("HR", "IT", "Finance"),
    target_stock = c(10, 15, 10)
  )
  
  salary_scale <- data.table(
    department = c("HR", "IT", "Finance"),
    gross_salary_lcu = c(50000, 60000, 55000)
  )
  
  policy_params <- list(
    mode = "stock",
    group_cols = c("department"),
    stock_targets = stock_targets,
    salary_scale = salary_scale
  )
  
  results <- simulate_hiring(
    contract_dt = test_data$contract_dt,
    personnel_dt = test_data$personnel_dt,
    policy_params = policy_params,
    as_of_date = as.Date("2024-06-01")
  )
  
  # Original data should be unchanged
  expect_equal(nrow(test_data$contract_dt), original_contract_nrow)
  expect_equal(nrow(test_data$personnel_dt), original_personnel_nrow)
  
  # Returned data should be modified
  expect_true(nrow(results$contract_dt) >= original_contract_nrow)
  expect_true(nrow(results$personnel_dt) >= original_personnel_nrow)
})

test_that("simulate_hiring works without grouping (overall)", {
  test_data <- create_complete_test_data()
  
  stock_targets <- data.table(
    target_stock = 30
  )
  
  salary_scale <- data.table(
    gross_salary_lcu = 55000
  )
  
  policy_params <- list(
    mode = "stock",
    group_cols = NULL,
    stock_targets = stock_targets,
    salary_scale = salary_scale
  )
  
  results <- simulate_hiring(
    contract_dt = test_data$contract_dt,
    personnel_dt = test_data$personnel_dt,
    policy_params = policy_params,
    as_of_date = as.Date("2024-06-01")
  )
  
  expect_type(results, "list")
  expect_s3_class(results$summary, "data.table")
  expect_true(results$summary$total_headcount >= 25)  # At least current stock
})

test_that("simulate_hiring integrates with retirement module output", {
  test_data <- create_complete_test_data()
  
  # Simulate some retirements first (simplified)
  retirees_dt <- data.table(
    personnel_id = paste0("P", 1:3),
    department = c("HR", "IT", "Finance"),
    pension = c(40000, 45000, 42000)
  )
  
  salary_scale <- data.table(
    department = c("HR", "IT", "Finance"),
    gross_salary_lcu = c(50000, 60000, 55000)
  )
  
  policy_params <- list(
    mode = "flow",
    group_cols = c("department"),
    replacement_rate = 1.0,
    salary_scale = salary_scale
  )
  
  results <- simulate_hiring(
    contract_dt = test_data$contract_dt,
    personnel_dt = test_data$personnel_dt,
    policy_params = policy_params,
    leavers_dt = retirees_dt,
    as_of_date = as.Date("2024-06-01")
  )
  
  expect_type(results, "list")
  expect_s3_class(results$summary, "data.table")
  
  # Should hire 3 people to replace retirees
  expect_equal(results$summary$n_new_hires, 3)
})

test_that("simulate_hiring handles panel data with ref_date_col", {
  # Create panel data
  contract_panel <- rbindlist(list(
    create_complete_test_data()$contract_dt[, ref_date := as.Date("2023-01-01")],
    create_complete_test_data()$contract_dt[, ref_date := as.Date("2024-01-01")]
  ))
  
  personnel_panel <- rbindlist(list(
    create_complete_test_data()$personnel_dt[, ref_date := as.Date("2023-01-01")],
    create_complete_test_data()$personnel_dt[, ref_date := as.Date("2024-01-01")]
  ))
  
  stock_targets <- data.table(
    target_stock = 30
  )
  
  salary_scale <- data.table(
    gross_salary_lcu = 55000
  )
  
  policy_params <- list(
    mode = "stock",
    group_cols = NULL,
    stock_targets = stock_targets,
    salary_scale = salary_scale
  )
  
  results <- simulate_hiring(
    contract_dt = contract_panel,
    personnel_dt = personnel_panel,
    policy_params = policy_params,
    as_of_date = as.Date("2024-06-01"),
    column_spec_args = define_column_spec(ref_date_col = "ref_date")
  )
  
  expect_type(results, "list")
  expect_s3_class(results$summary, "data.table")
  
  # Should select 2024-01-01 snapshot (closest to but not after 2024-06-01)
  expect_true(all(results$contract_dt$ref_date == as.Date("2024-01-01")))
})

# =============================================================================
# Test validation through simulate_hiring()
# =============================================================================

test_that("simulate_hiring validates inputs correctly", {
  test_data <- create_complete_test_data()
  
  # Missing mode
  policy_params_invalid <- list(
    group_cols = c("department")
  )
  
  expect_error(
    simulate_hiring(
      contract_dt = test_data$contract_dt,
      personnel_dt = test_data$personnel_dt,
      policy_params = policy_params_invalid,
      as_of_date = as.Date("2024-06-01")
    ),
    "must contain 'mode'"
  )
  
  # Invalid mode
  policy_params_invalid2 <- list(
    mode = "invalid_mode"
  )
  
  expect_error(
    simulate_hiring(
      contract_dt = test_data$contract_dt,
      personnel_dt = test_data$personnel_dt,
      policy_params = policy_params_invalid2,
      as_of_date = as.Date("2024-06-01")
    ),
    "Invalid mode"
  )
})

test_that("simulate_hiring requires stock_targets for stock mode", {
  test_data <- create_complete_test_data()
  
  policy_params <- list(
    mode = "stock",
    group_cols = c("department"),
    salary_scale = data.table(department = "HR", gross_salary_lcu = 50000)
  )
  
  expect_error(
    simulate_hiring(
      contract_dt = test_data$contract_dt,
      personnel_dt = test_data$personnel_dt,
      policy_params = policy_params,
      as_of_date = as.Date("2024-06-01")
    ),
    "stock_targets is required"
  )
})

test_that("simulate_hiring requires replacement_rate for flow mode", {
  test_data <- create_complete_test_data()
  
  policy_params <- list(
    mode = "flow",
    group_cols = c("department"),
    salary_scale = data.table(department = "HR", gross_salary_lcu = 50000)
  )
  
  expect_error(
    simulate_hiring(
      contract_dt = test_data$contract_dt,
      personnel_dt = test_data$personnel_dt,
      policy_params = policy_params,
      as_of_date = as.Date("2024-06-01")
    ),
    "replacement_rate is required"
  )
})

# =============================================================================
# Status-quo hiring: rate_mult scales the historical rate once
# =============================================================================

# 100 active staff on one-row pay; a pre-estimated historical hiring rate of
# 10% and rate_mult = 0.5 (hire at half the historical pace).
make_status_quo_hiring_fixture <- function() {
  ids <- sprintf("P%03d", 1:100)
  list(
    contract_dt = data.table(
      contract_id = sub("P", "C", ids), personnel_id = ids,
      start_date = as.Date("2010-01-01"), end_date = as.Date(NA),
      contract_type = "permanent", gross_salary_lcu = 1000
    ),
    personnel_dt = data.table(personnel_id = ids, employment_status = "active"),
    policy = list(
      mode = "status_quo", group_cols = NULL, rate_mult = 0.5,
      squorate_dt  = data.table(hiring_rate = 0.10),
      salary_scale = data.table(gross_salary_lcu = 1000)
    ),
    ref_date = as.Date("2025-01-01")
  )
}

test_that("status-quo hiring applies rate_mult once, however many periods reuse the policy", {
  d <- make_status_quo_hiring_fixture()
  hires <- vapply(1:3, function(i) {
    simulate_hiring(d$contract_dt, d$personnel_dt, policy_params = d$policy,
                    as_of_date = d$ref_date)$summary$n_new_hires
  }, integer(1))
  # 100 staff x 0.10 historical rate x 0.5 = 5 hires in every period
  expect_identical(hires, c(5L, 5L, 5L))
})

test_that("status-quo hiring leaves the policy's historical rates unchanged", {
  d <- make_status_quo_hiring_fixture()
  simulate_hiring(d$contract_dt, d$personnel_dt, policy_params = d$policy,
                  as_of_date = d$ref_date)
  expect_identical(d$policy$squorate_dt$hiring_rate, 0.10)
})

test_that("simulate_hiring() in status-quo mode requires the historical rate table", {
  d <- make_status_quo_hiring_fixture()
  d$policy$squorate_dt <- NULL
  expect_error(simulate_hiring(d$contract_dt, d$personnel_dt, policy_params = d$policy,
                               as_of_date = d$ref_date),
               "squorate_dt .* is required for mode 'status_quo'")
})

# =============================================================================
# A hiring table must have one row per group
# =============================================================================
# Each row of the demand becomes its own round of hiring or letting go, so a
# group listed twice is acted on twice.

# 25 active staff across HR (9), IT (8) and Finance (8); HR is listed twice
# in whichever table the test builds.
hire_in <- function(policy, leavers_dt = NULL) {
  d <- create_complete_test_data()
  policy$salary_scale <- data.table(department = c("HR", "IT", "Finance"), gross_salary_lcu = 1000)
  simulate_hiring(d$contract_dt, d$personnel_dt, policy, leavers_dt, as.Date("2024-06-01"))
}
hr_twice <- function(col, value) {
  data.table(department = c("HR", "HR", "IT", "Finance"), value)[, (col) := value][, c("department", col), with = FALSE]
}

test_that("stock hiring stops when a group has two targets, instead of cutting it twice", {
  # HR's target of 5 from 9 staff, listed twice, let 8 people go and left 1
  targets <- hr_twice("target_stock", c(5, 5, 8, 8))
  expect_error(hire_in(list(mode = "stock", group_cols = "department", stock_targets = targets)),
               "stock_targets has more than one row for the same department.*HR")
})

test_that("status-quo hiring stops when a group has two rates", {
  rates <- hr_twice("hiring_rate", 0.2)
  expect_error(hire_in(list(mode = "status_quo", group_cols = "department", squorate_dt = rates)),
               "squorate_dt has more than one row for the same department.*HR")
})

test_that("status-quo hiring with no groups stops when the rate table has more than one row", {
  expect_error(hire_in(list(mode = "status_quo", group_cols = NULL,
                            squorate_dt = data.table(hiring_rate = c(0.2, 0.3)))),
               "squorate_dt must have one row")
})

test_that("flow hiring stops when a group has two replacement rates", {
  leavers <- data.table(personnel_id = paste0("P", 1:5), department = c("HR", "HR", "IT", "IT", "Finance"))
  rates   <- hr_twice("replacement_rate", 1)
  expect_error(hire_in(list(mode = "flow", group_cols = "department", replacement_rate = rates), leavers),
               "replacement_rate has more than one row for the same department.*HR")
})

test_that("flow hiring leaves the caller's retirees table unchanged (custom ID column)", {
  # Everything keyed by a non-default ID column name, "pid"
  ids <- sprintf("S%02d", 1:10)
  contract_dt <- data.table(contract_id = sub("S", "C", ids), pid = ids,
                            start_date = as.Date("2010-01-01"), end_date = as.Date(NA),
                            contract_type = "permanent", gross_salary_lcu = 1000)
  personnel_dt <- data.table(pid = ids, employment_status = "active")
  retirees_dt  <- data.table(pid = c("R1", "R2"), gross_salary_lcu = c(900, 1100))
  retirees_before <- copy(retirees_dt)
  policy <- list(mode = "flow", replacement_rate = 1, group_cols = NULL,
                 salary_scale = data.table(gross_salary_lcu = 1000))

  res <- simulate_hiring(contract_dt, personnel_dt, policy_params = policy,
                         leavers_dt = retirees_dt, as_of_date = as.Date("2025-01-01"),
                         column_spec_args = define_column_spec(personnel_id_col = "pid"))

  expect_identical(retirees_dt, retirees_before)   # still keyed by "pid"
  expect_identical(res$summary$n_new_hires, 2L)    # 2 retirees x replacement rate 1
})
