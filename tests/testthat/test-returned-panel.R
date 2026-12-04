# The microdata simulate_horizon() returns reads like govhr data
#
# The rules, from the user's decisions:
#   * People who leave drop out of the projected snapshots, as they do in the
#     history: no "inactive" rows after the baseline. The simulation still
#     carries them, so the summary counts their exit.
#   * contract_tenure (a dictionary column) grows a year each year on payroll
#     contracts; a hire's contract starts at 0.
#   * A hire's first_employment_date is their hire date.

library(data.table)

start <- as.Date("2020-01-01")
before <- as.Date("2019-01-01")

# stay and leave: staff (leave is lowest paid, so goes first); retiree: born
# 1950, with a main job (C3, the latest started) and a second job (C4); pens:
# an existing pensioner. In the history, gone left before the baseline and is
# typed "inactive" there.
panel_fixture <- function() {
  c_dt <- data.table(
    ref_date         = c(rep(start, 5), before),
    contract_id      = c("C1", "C2", "C3", "C4", "C5", "C9"),
    personnel_id     = c("stay", "leave", "retiree", "retiree", "pens", "gone"),
    est_id           = "E1",
    start_date       = as.Date(c("2017-01-01", "2019-01-01", "2010-01-01", "1990-01-01",
                                 "1980-01-01", "2010-01-01")),
    end_date         = as.Date(NA),
    contract_type    = c("permanent", "permanent", "permanent", "fixed-term", "pensioner", "inactive"),
    gross_salary_lcu = c(100, 50, 300, 40, 400, 70),
    contract_tenure  = c(3, 1, 30, 10, 40, 9)
  )
  p_dt <- data.table(
    ref_date              = c(rep(start, 4), before),
    personnel_id          = c("stay", "leave", "retiree", "pens", "gone"),
    employment_status     = c("active", "active", "active", "pensioner", "inactive"),
    birth_date            = as.Date(c("1980-01-01", "1990-01-01", "1950-01-01", "1945-01-01",
                                      "1970-01-01")),
    gender                = "F",
    first_employment_date = as.Date(c("2017-01-01", "2019-01-01", "1990-01-01", "1980-01-01",
                                      "2010-01-01"))
  )
  list(c = c_dt, p = p_dt, s = data.table(est_id = "E1", gross_salary_lcu = 150))
}

panel_run <- function(d, ..., n_periods = 1L) {
  suppressMessages(simulate_horizon(
    d$c, d$p, d$s, n_periods = n_periods, baseline_date = start, seed = 1L,
    output_control_args = define_output_control(return_microdata = TRUE), ...))
}

# One year: the retiree retires, then half the staff left (one person, the
# lowest paid: leave) exit, and each leaver is replaced
leavers_run <- function(d = panel_fixture()) {
  panel_run(d,
            retirement_policy = design_retirement_policy_eligibility(retirement_rule_age(65),
                                                                     pension_db(0.02)),
            exit_policy   = design_exit_policy_flat(0.5, exit_strategy = "gross_salary_lcu"),
            hiring_policy = design_hiring_policy_flow(replacement_rate = 1, group_cols = "est_id"))
}

projected <- function(dt) dt[ref_date > start]

# -- Leavers drop out of the projected snapshots ------------------------------

test_that("someone who leaves is in the baseline snapshot and in no projected one", {
  run <- leavers_run()
  expect_equal(run$comparison$n_non_ret_exits, 1L)
  expect_true("leave" %in% run$contract_dt[ref_date == start, personnel_id])
  expect_false("leave" %in% projected(run$contract_dt)$personnel_id)
  expect_false("leave" %in% projected(run$personnel_dt)$personnel_id)
  expect_false("inactive" %in% projected(run$contract_dt)$contract_type)
  expect_false("inactive" %in% projected(run$personnel_dt)$employment_status)
})

test_that("a new retiree's other job drops out; their pension row stays", {
  run <- leavers_run()
  retiree <- projected(run$contract_dt)[personnel_id == "retiree"]
  expect_equal(retiree$contract_id, "C3")
  expect_equal(retiree$contract_type, "pensioner")
  expect_equal(projected(run$personnel_dt)[personnel_id == "retiree", employment_status], "pensioner")
})

test_that("each projected year, pensioners' gross pay adds up to the pension cost", {
  run <- leavers_run()
  status <- run$personnel_dt[, .(personnel_id, ref_date, employment_status)]
  joined <- status[projected(run$contract_dt), on = .(personnel_id, ref_date)]
  expect_equal(joined[employment_status == "pensioner", sum(gross_salary_lcu)],
               run$comparison$pension_cost_total)
})

test_that("staff holding a pension who leave their job stay, as pensioners", {
  d <- panel_fixture()
  # stay also holds a pension
  d$c <- rbind(d$c, d$c[contract_id == "C5"][, `:=`(contract_id = "C6", personnel_id = "stay")])
  for (cut in list(design_exit_policy_flat(1),     # an exit
                   design_hiring_policy_stock(data.table(est_id = "E1", target_stock = 0),
                                              group_cols = "est_id"))) {   # downsizing
    run <- panel_run(d, retirement_policy = NULL,
                     exit_policy   = if (!is.null(cut$defaults$exit_rate)) cut,
                     hiring_policy = if (is.null(cut$defaults$exit_rate)) cut)
    expect_equal(projected(run$contract_dt)[personnel_id == "stay", contract_id], "C6")
    expect_equal(projected(run$personnel_dt)[personnel_id == "stay", employment_status], "pensioner")
  }
})

test_that("rows typed inactive in the history stay as they were", {
  d <- panel_fixture()
  run <- leavers_run(d)
  expect_equal(run$contract_dt[ref_date == before], d$c[ref_date == before], ignore_attr = TRUE)
  expect_equal(run$personnel_dt[ref_date == before, employment_status], "inactive")
})

test_that("govhr finds the projected exits as separations from the returned panel", {
  run <- leavers_run()
  moves <- data.table::as.data.table(govhr::compute_movement(as.data.frame(run$personnel_dt)))
  expect_equal(moves[ref_date > start, separations], run$comparison$n_non_ret_exits)
})

# -- contract_tenure grows ------------------------------------------------------

# Two years; one hire in year 1 brings E1 to four staff
tenure_run <- function(d = panel_fixture()) {
  panel_run(d, n_periods = 2L, retirement_policy = NULL,
            hiring_policy = design_hiring_policy_stock(data.table(est_id = "E1", target_stock = 4),
                                                       group_cols = "est_id"))
}

test_that("a contract on the payroll gains a year of contract tenure each year", {
  run <- tenure_run()
  stay <- projected(run$contract_dt)[contract_id == "C1"][order(ref_date)]
  expect_equal(stay$contract_tenure, c(3 + 1, 3 + 2))
})

test_that("a hire's contract starts at 0 contract tenure and grows like everyone's", {
  run <- tenure_run()
  hire <- projected(run$contract_dt)[!contract_id %in% panel_fixture()$c$contract_id][order(ref_date)]
  expect_equal(run$comparison$n_hires, c(1L, 0L))
  # Hired at the start of year 1, so a year by its end
  expect_equal(hire$contract_tenure, c(1, 2))
})

test_that("a pension row's contract tenure does not grow", {
  run <- tenure_run()
  expect_equal(projected(run$contract_dt)[contract_id == "C5", contract_tenure], c(40, 40))
})

test_that("data without contract_tenure run as before and get no such column", {
  d <- panel_fixture()
  d$c[, contract_tenure := NULL]
  run <- tenure_run(d)
  expect_false("contract_tenure" %in% names(run$contract_dt))
  expect_equal(run$comparison$n_hires, c(1L, 0L))
})

# -- A hire's first employment date -------------------------------------------

test_that("a hire's first_employment_date is their hire date; staff keep theirs", {
  run <- tenure_run()
  hire_contract <- projected(run$contract_dt)[!contract_id %in% panel_fixture()$c$contract_id]
  hire <- projected(run$personnel_dt)[personnel_id %in% hire_contract$personnel_id]
  expect_equal(unique(hire$first_employment_date), unique(hire_contract$start_date))
  expect_equal(unique(hire$first_employment_date), start)
  expect_equal(unique(projected(run$personnel_dt)[personnel_id == "stay", first_employment_date]),
               as.Date("2017-01-01"))
})

test_that("data without first_employment_date run as before and get no such column", {
  d <- panel_fixture()
  d$p[, first_employment_date := NULL]
  run <- tenure_run(d)
  expect_false("first_employment_date" %in% names(run$personnel_dt))
})
