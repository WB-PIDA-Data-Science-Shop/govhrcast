# Unit tests for retirement_update.R functions
# Testing contract and personnel state update logic

library(testthat)
library(data.table)

# =============================================================================
# Test data setup
# =============================================================================

create_test_contracts_for_update <- function() {
  data.table(
    contract_id = c("C001", "C002", "C003", "C004", "C005", "C006"),
    personnel_id = c("P001", "P001", "P002", "P003", "P003", "P004"),
    start_date = as.Date(c("2000-01-01", "2010-01-01", "2005-01-01", 
                           "2000-01-01", "2015-01-01", "2010-01-01")),
    end_date = as.Date(c(NA, NA, NA, "2020-01-01", NA, NA)),
    gross_salary_lcu = c(8000, 10000, 9000, 5000, 7000, 6000),
    contract_type = c("perm", "perm", "perm", "inactive", "perm", "perm")
  )
}

create_test_personnel_for_update <- function() {
  data.table(
    personnel_id = c("P001", "P002", "P003", "P004"),
    employment_status = c("active", "active", "active", "active")
  )
}

# =============================================================================
# update_contracts_for_retirees()
# =============================================================================

# The retirees as prepare_retiree_data() gives them: one row per person, their
# main contract's ID, and their pension
retirees_for <- function(ids, main_ids, pensions) {
  data.table(personnel_id = ids, contract_id = main_ids, pension = pensions)
}

test_that("update_contracts_for_retirees makes the main contract the pension row and ends any other job", {
  contract_dt <- create_test_contracts_for_update()
  ref_date <- as.Date("2025-01-01")

  # P001 retires from two jobs; C002 is the main contract
  result <- update_contracts_for_retirees(contract_dt, retirees_for("P001", "C002", 4000), ref_date)

  expect_equal(result[contract_id == "C002", .(contract_type, end_date, gross_salary_lcu)],
               data.table(contract_type = "pensioner", end_date = ref_date, gross_salary_lcu = 4000))
  # The other job ends, its pay as it was
  expect_equal(result[contract_id == "C001", .(contract_type, end_date, gross_salary_lcu)],
               data.table(contract_type = "inactive", end_date = ref_date, gross_salary_lcu = 8000))
  # Other people unchanged
  expect_equal(result[contract_id == "C003", contract_type], "perm")
  expect_true(is.na(result[contract_id == "C003", end_date]))
})

test_that("update_contracts_for_retirees handles several retirees at once", {
  result <- update_contracts_for_retirees(create_test_contracts_for_update(),
                                          retirees_for(c("P001", "P002"), c("C002", "C003"), c(4000, 3000)),
                                          as.Date("2025-01-01"))
  expect_equal(result[contract_id %in% c("C002", "C003"), gross_salary_lcu], c(4000, 3000))
  expect_equal(result[contract_id %in% c("C005", "C006"), contract_type], c("perm", "perm"))
})

test_that("update_contracts_for_retirees leaves contracts already off the payroll as they are", {
  contract_dt <- data.table(
    contract_id = c("C001", "C002"),
    personnel_id = "P001",
    start_date = as.Date(c("2000-01-01", "2010-01-01")),
    end_date = as.Date(c("2010-01-01", NA)),
    gross_salary_lcu = c(15000, 10000),
    contract_type = c("inactive", "perm")
  )
  result <- update_contracts_for_retirees(contract_dt, retirees_for("P001", "C002", 5000),
                                          as.Date("2025-01-01"))
  expect_equal(result[contract_id == "C001", .(contract_type, end_date, gross_salary_lcu)],
               data.table(contract_type = "inactive", end_date = as.Date("2010-01-01"),
                          gross_salary_lcu = 15000))
  expect_equal(result[contract_id == "C002", contract_type], "pensioner")
})

test_that("update_contracts_for_retirees handles empty retirees list", {
  contract_dt <- create_test_contracts_for_update()
  result <- update_contracts_for_retirees(contract_dt, retirees_for(character(0), character(0), numeric(0)),
                                          as.Date("2025-01-01"))
  expect_equal(result, create_test_contracts_for_update())
})

test_that("update_contracts_for_retirees modifies input data.table in place", {
  contract_dt <- create_test_contracts_for_update()
  result <- update_contracts_for_retirees(contract_dt, retirees_for("P001", "C002", 4000),
                                          as.Date("2025-01-01"))
  expect_true(identical(contract_dt, result))
  expect_true(any(contract_dt$contract_type == "pensioner"))
})

# =============================================================================
# update_personnel_for_retirees()
# =============================================================================

test_that("update_personnel_for_retirees gives retirees the status pensioner", {
  personnel_dt <- create_test_personnel_for_update()
  result <- update_personnel_for_retirees(personnel_dt, data.table(personnel_id = "P001"))
  expect_equal(result[personnel_id == "P001"]$employment_status, "pensioner")
  expect_equal(result[personnel_id == "P002"]$employment_status, "active")
  expect_equal(result[personnel_id == "P003"]$employment_status, "active")
  expect_equal(result[personnel_id == "P004"]$employment_status, "active")
})

test_that("update_personnel_for_retirees handles multiple retirees", {
  personnel_dt <- create_test_personnel_for_update()
  result <- update_personnel_for_retirees(personnel_dt, data.table(personnel_id = c("P001", "P002")))
  expect_equal(result[personnel_id %in% c("P001", "P002")]$employment_status, c("pensioner", "pensioner"))
  expect_equal(result[personnel_id %in% c("P003", "P004")]$employment_status, c("active", "active"))
})

test_that("update_personnel_for_retirees with nobody retiring changes nothing", {
  personnel_dt <- create_test_personnel_for_update()
  result <- update_personnel_for_retirees(personnel_dt, data.table(personnel_id = character()))
  expect_true(all(result$employment_status == "active"))
})

test_that("update_personnel_for_retirees modifies input data.table in place", {
  personnel_dt <- create_test_personnel_for_update()
  original_personnel_dt <- copy(personnel_dt)
  result <- update_personnel_for_retirees(personnel_dt, data.table(personnel_id = "P001"))
  expect_true(identical(personnel_dt, result))
  expect_false(identical(personnel_dt, original_personnel_dt))
  expect_equal(personnel_dt[personnel_id == "P001"]$employment_status, "pensioner")
})

test_that("update_personnel_for_retirees ignores a retiree not in the personnel table", {
  personnel_dt <- data.table(personnel_id = c("P001", "P002"),
                             employment_status = c("active", "active"))
  result <- update_personnel_for_retirees(personnel_dt, data.table(personnel_id = "P999"))
  expect_equal(nrow(result), 2)
  expect_true(all(result$employment_status == "active"))
})
