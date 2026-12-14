# stack_horizons(): several runs' microdata as one set of tables for govhr
#
# govhr reads one column, `scenario`: NA on observed rows, the run's name on
# simulated ones. It takes the forecast start to be the latest ref_date among the
# observed rows, so that must be baseline_date in every stacked table.

library(data.table)

before <- as.Date("2019-01-01")
start  <- as.Date("2020-01-01")
after  <- as.Date("2021-01-01")

# Two staff on base pay, observed before and at the baseline (and, with
# later = TRUE, once after it), each with a transport allowance
stack_fixture <- function(later = FALSE) {
  dates <- c(before, start, if (later) after)
  c_dt <- CJ(ref_date = dates, contract_id = c("C1", "C2"))
  c_dt[, `:=`(personnel_id = sub("C", "P", contract_id), est_id = "E1",
              start_date = as.Date("2010-01-01"), end_date = as.Date(NA),
              contract_type = "permanent", base_salary_lcu = 100)]
  p_dt <- CJ(ref_date = dates, personnel_id = c("P1", "P2"))
  p_dt[, `:=`(employment_status = "active", birth_date = as.Date("1980-01-01"), gender = "F")]
  a_dt <- c_dt[, .(ref_date, personnel_id, contract_id,
                   allowance_type = "transport", allowance_lcu = 20)]
  list(c = c_dt, p = p_dt, a = a_dt, s = data.table(est_id = "E1", base_salary_lcu = 150))
}

transport <- design_allowance_policy_adjustment(data.table(allowance_type = "transport", amount = 20))

# Two years from the baseline; no retirements, so runs differ only where a test says
stack_run <- function(d, name, allowance_policy = transport, allowance_dt = d$a,
                      baseline = start, microdata = TRUE, n_periods = 2L) {
  suppressMessages(simulate_horizon(
    d$c, d$p, d$s, n_periods = n_periods, retirement_policy = NULL,
    allowance_policy = allowance_policy, allowance_dt = allowance_dt,
    baseline_date = baseline, column_spec_args = base_pay_spec, seed = 1L,
    output_control_args = define_output_control(scenario_name = name,
                                                return_microdata = microdata)))
}

tables <- c("contract_dt", "personnel_dt", "allowance_dt")

# -- Labels and history -------------------------------------------------------------

test_that("the history is unlabelled and each run's simulated years carry its name, in run order", {
  d <- stack_fixture()
  stacked <- stack_horizons(stack_run(d, "Status quo"), stack_run(d, "Reform"))
  for (table in tables) {
    dt <- stacked[[table]]
    expect_identical(unique(dt[ref_date <= start, scenario]), NA_character_, label = table)
    expect_identical(unique(dt[ref_date >  start, scenario]), c("Status quo", "Reform"), label = table)
  }
})

test_that("the history appears once; each run adds only its simulated years", {
  d <- stack_fixture()
  sq     <- stack_run(d, "Status quo")
  reform <- stack_run(d, "Reform")
  stacked <- stack_horizons(sq, reform)
  for (table in tables) {
    history <- nrow(sq[[table]][ref_date <= start])
    expect_equal(nrow(stacked[[table]][is.na(scenario)]), history, label = table)
    expect_equal(nrow(stacked[[table]]),
                 history + nrow(sq[[table]][ref_date > start]) + nrow(reform[[table]][ref_date > start]),
                 label = table)
  }
})

test_that("in every table the forecast starts at baseline_date, also when the data run past it", {
  for (later in c(FALSE, TRUE)) {
    d <- stack_fixture(later)
    sq <- stack_run(d, "Status quo")
    stacked <- stack_horizons(sq, stack_run(d, "Reform"))
    for (table in tables) {
      expect_equal(max(stacked[[table]][is.na(scenario), ref_date]),
                   sq$metadata$policy_args$baseline_date, label = paste(table, later))
    }
  }
})

test_that("a single named run stacks on its own", {
  stacked <- stack_horizons(stack_run(stack_fixture(), "Status quo"))
  expect_identical(unique(stacked$contract_dt[ref_date > start, scenario]), "Status quo")
})

test_that("runs with no allowances give allowance_dt NULL", {
  d <- stack_fixture()
  stacked <- stack_horizons(stack_run(d, "A", allowance_policy = NULL, allowance_dt = NULL),
                            stack_run(d, "B", allowance_policy = NULL, allowance_dt = NULL))
  expect_null(stacked$allowance_dt)
})

test_that("stacking leaves the runs passed in unchanged", {
  sq <- stack_run(stack_fixture(), "Status quo")
  before_stacking <- data.table::copy(sq$contract_dt)
  stack_horizons(sq)
  expect_identical(sq$contract_dt, before_stacking)
})

# -- Errors -----------------------------------------------------------------------

test_that("stacking stops on something that is not a run with microdata", {
  d  <- stack_fixture()
  sq <- stack_run(d, "Status quo")
  expect_error(stack_horizons(sq, sq$contract_dt), "not a `horizon`")
  expect_error(stack_horizons(sq, stack_run(d, "No microdata", microdata = FALSE)),
               "return_microdata = TRUE")
})

test_that("stacking stops on a run without a name, or two runs with the same name", {
  d  <- stack_fixture()
  sq <- stack_run(d, "Status quo")
  expect_error(stack_horizons(sq, stack_run(d, NULL)), "no scenario_name")
  expect_error(stack_horizons(sq, stack_run(d, "Status quo")), "same scenario_name")
})

test_that("stacking stops on runs that cannot share one history", {
  d  <- stack_fixture()
  sq <- stack_run(d, "Status quo")
  expect_error(stack_horizons(sq, stack_run(d, "Earlier", baseline = before)),
               "different baseline_date")
  shorter <- d
  shorter$c <- d$c[ref_date == start]
  expect_error(stack_horizons(sq, stack_run(shorter, "Shorter history")), "different history")
})

test_that("runs that simulate different years are refused", {
  d <- stack_fixture()
  expect_error(
    stack_horizons(stack_run(d, "Two years"), stack_run(d, "One year", n_periods = 1L)),
    "different numbers of years"
  )
})

test_that("stacking stops when a table's history ends before baseline_date", {
  d <- stack_fixture()
  short_personnel <- d
  short_personnel$p <- d$p[ref_date != start]
  expect_error(stack_horizons(stack_run(short_personnel, "A", allowance_policy = NULL)),
               "personnel_dt.*ends before baseline_date")
  expect_error(stack_horizons(stack_run(d, "A", allowance_dt = d$a[ref_date != start])),
               "allowance_dt.*ends before baseline_date")
})
