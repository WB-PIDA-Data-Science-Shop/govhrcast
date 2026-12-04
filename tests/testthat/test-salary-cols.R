# Pay made of several salary columns (salary_cols)
#
# The rules, from the user's decisions:
#   * Total pay is the salary columns added up (plus simulated allowances). A
#     blank column counts as 0; a row is blank only when every column is blank.
#   * Each salary column has its own pay table, keyed by its own groups.
#   * Existing pensions sit in the same columns as pay, so an existing pension
#     is the salary columns added up on that person's pension rows.
#   * Every salary column grows at the one salary growth rate.

library(data.table)

start <- as.Date("2020-01-01")
two_cols <- define_column_spec(salary_cols = c("base_salary_lcu", "seniority_lcu"))

# Staff with pay in both columns, in one, and in none; pensioners whose pension
# is in one column, and in none.
pay_fixture <- function() {
  c_dt <- data.table(
    contract_id      = paste0("C", 1:5),
    personnel_id     = c("both_cols", "base_only", "no_pay", "pension_500", "pension_blank"),
    est_id           = "E1",
    start_date       = as.Date("2000-01-01"),
    end_date         = as.Date(NA),
    contract_type    = c("permanent", "permanent", "permanent", "pensioner", "pensioner"),
    base_salary_lcu  = c(100, 200, NA, NA, NA),
    seniority_lcu    = c(10, NA, NA, 500, NA)
  )
  p_dt <- data.table(
    personnel_id      = c_dt$personnel_id,
    employment_status = c("active", "active", "active", "pensioner", "pensioner"),
    birth_date        = as.Date("1980-01-01"),
    gender            = "F"
  )
  scales <- design_salary_scale(
    base_salary_lcu = data.table(est_id = "E1", base_salary_lcu = 150),
    seniority_lcu   = data.table(seniority_lcu = 20),
    column_spec_args = two_cols
  )
  list(c = c_dt, p = p_dt, s = scales)
}

horizon_run <- function(d, ..., n_periods = 1L, spec = two_cols, retirement_policy = NULL) {
  simulate_horizon(d$c, d$p, d$s, n_periods = n_periods, baseline_date = start,
                   retirement_policy = retirement_policy, seed = 1L, column_spec_args = spec,
                   output_control_args = define_output_control(return_microdata = TRUE), ...)
}

# An allowance of 10 for everyone on the payroll
allowance <- design_allowance_policy_adjustment(data.table(allowance_type = "a", amount = 10))

# -- simulate_horizon(): the wage bill adds the salary columns up --------------

test_that("the wage bill adds up every salary column, a blank column counting as 0", {
  run <- suppressMessages(horizon_run(pay_fixture()))
  # both_cols 100 + 10, base_only 200 + blank
  expect_equal(run$comparison$wage_bill_start, 310)
  expect_equal(run$comparison$wage_bill_end, 310)
})

test_that("a staff row stays while any salary column has pay, and leaves when all are blank", {
  run <- suppressMessages(horizon_run(pay_fixture()))
  expect_equal(run$comparison$n_headcount_start, 2L)
  expect_setequal(run$contract_dt[ref_date > start & contract_type != "pensioner", personnel_id],
                  c("both_cols", "base_only"))
})

# -- Existing pensions sit in the same salary columns --------------------------

test_that("an existing pension is the salary columns added up, whichever holds it", {
  reg <- suppressMessages(horizon_run(pay_fixture()))$pensioner_register
  # pension_500: base blank, seniority 500
  expect_equal(reg[personnel_id == "pension_500", pension_amount], 500)
  expect_equal(reg[personnel_id == "pension_500", final_salary], 500)
})

test_that("an existing pension split across columns on different rows is added up", {
  d <- pay_fixture()
  # pension_500 gets a second pension row, paid in the other column
  d$c <- rbind(d$c, d$c[personnel_id == "pension_500"][
    , `:=`(contract_id = "C6", base_salary_lcu = 100, seniority_lcu = NA)])
  reg <- suppressMessages(horizon_run(d))$pensioner_register
  expect_equal(reg[personnel_id == "pension_500", pension_amount], 600)
})

test_that("a pensioner with every salary column blank keeps a blank pension, and the user is told", {
  expect_message(run <- horizon_run(pay_fixture()),
                 "1 existing pensioner[(]s[)] have no value in 'base_salary_lcu' or 'seniority_lcu'")
  expect_true(is.na(run$pensioner_register[personnel_id == "pension_blank", pension_amount]))
  expect_equal(run$comparison$pension_cost_total, 500)
})

# -- Every salary column grows at the one salary growth rate -------------------

test_that("growth raises every salary column on staff contracts and in every pay table", {
  d <- pay_fixture()
  staff <- d$c[contract_type == "permanent" & personnel_id != "no_pay"]
  out <- simulate_scenario(staff, d$p[personnel_id %in% staff$personnel_id], d$s,
                           period_date = start, salary_growth_rate = 0.05,
                           column_spec_args = two_cols)
  pay <- out$contract_dt[order(personnel_id)]   # base_only, both_cols
  expect_equal(pay$base_salary_lcu, c(210, 105))
  expect_equal(pay$seniority_lcu, c(NA, 10.5))
  expect_equal(out$salary_scale_dt$base_salary_lcu$base_salary_lcu, 157.5)
  expect_equal(out$salary_scale_dt$seniority_lcu$seniority_lcu, 21)
  # the caller's pay tables are not changed
  expect_equal(d$s$base_salary_lcu$base_salary_lcu, 150)
  expect_equal(d$s$seniority_lcu$seniority_lcu, 20)
})

test_that("with allowances on, the total wage bill is every salary column plus the allowances", {
  run <- suppressMessages(horizon_run(pay_fixture(), salary_growth_rate = 0.10,
                                      allowance_policy = allowance, allowance_growth_rate = 0.10))
  cmp <- run$comparison
  # 2 staff x 10 allowance, grown 10%; salary columns 310, grown 10%
  expect_equal(cmp$wage_bill_end, 310 * 1.10)
  expect_equal(cmp$allowance_cost_end, 2 * 10 * 1.10)
  expect_equal(cmp$total_wage_bill_end, 310 * 1.10 + 2 * 10 * 1.10)
})

test_that("the inflation effect is the wage bill before growth times the rate, all columns included", {
  run <- suppressMessages(horizon_run(pay_fixture(), salary_growth_rate = 0.05))
  cmp <- run$comparison
  expect_equal(cmp$inflation_effect, 310 * 0.05)
  expect_equal(cmp$wage_bill_end, 310 * 1.05)
})

# -- A salary column the run cannot find ---------------------------------------

test_that("a salary column missing from the data stops, naming it", {
  d <- pay_fixture()
  d$c[, seniority_lcu := NULL]
  expect_error(horizon_run(d), "salary_cols = 'seniority_lcu': column not found in contract_dt")
})

test_that("a salary column without a pay table stops, naming it", {
  d <- pay_fixture()
  d$s <- d$s["base_salary_lcu"]
  expect_error(horizon_run(d), "no pay table for seniority_lcu")
  d$s <- d$s$base_salary_lcu   # a plain table cannot cover two salary columns
  expect_error(horizon_run(d), "with several salary columns, give one pay table per column")
})

test_that("with one salary column the pay table can be a data.frame; anything else stops", {
  d <- pay_fixture()
  base_only <- define_column_spec(salary_cols = "base_salary_lcu")
  d$s <- data.frame(est_id = "E1", base_salary_lcu = 150)
  run <- suppressMessages(horizon_run(d, spec = base_only))
  expect_equal(run$comparison$wage_bill_start, 300)   # both_cols 100 + base_only 200
  expect_false(is.data.table(d$s))                      # the caller's data.frame is left alone
  d$s <- 150
  expect_error(horizon_run(d, spec = base_only), "salary_scale_dt must be a data.table")
})

# -- Pay counted twice, and pay left out ---------------------------------------


test_that("gross pay listed with another salary column stops: it already holds that pay", {
  d <- pay_fixture()
  d$c[, gross_salary_lcu := 1]
  spec <- define_column_spec(salary_cols = c("gross_salary_lcu", "base_salary_lcu"))
  d$s <- design_salary_scale(gross_salary_lcu = data.table(gross_salary_lcu = 1),
                             base_salary_lcu  = data.table(base_salary_lcu = 1),
                             column_spec_args = spec)
  expect_error(horizon_run(d, spec = spec), "gross_salary_lcu already includes")
})

test_that("gross pay with simulated allowances stops: the allowances would count twice", {
  d <- pay_fixture()
  d$c[, gross_salary_lcu := 1]
  d$s <- data.table(gross_salary_lcu = 1)
  expect_error(horizon_run(d, spec = define_column_spec(), allowance_policy = allowance),
               "gross_salary_lcu already includes")
})

test_that("allowance_lcu as a salary column with simulated allowances stops", {
  d <- pay_fixture()
  d$c[, allowance_lcu := 5]
  spec <- define_column_spec(salary_cols = c("base_salary_lcu", "allowance_lcu"))
  d$s <- design_salary_scale(base_salary_lcu = data.table(base_salary_lcu = 1),
                             allowance_lcu   = data.table(allowance_lcu = 1),
                             column_spec_args = spec)
  expect_error(horizon_run(d, spec = spec, allowance_policy = allowance),
               "allowance_lcu is in the wage bill and allowances are also simulated")
})

test_that("with gross pay in the data but not listed, the user is told the share the salary columns cover", {
  d <- pay_fixture()
  # staff gross 150 + 250 = 400; the salary columns add up to 310 of it
  d$c[, gross_salary_lcu := c(150, 250, NA, 500, NA)]
  expect_match(capture_messages(horizon_run(d)), "add up to 77.5% of gross_salary_lcu", all = FALSE)
  # with allowances simulated, they may make up the rest, and the message says so
  expect_match(capture_messages(horizon_run(d, allowance_policy = allowance)),
               "unless the allowance policy adds it", all = FALSE)
})

test_that("no coverage message when the salary columns cover all of gross pay", {
  d <- pay_fixture()
  d$c[, gross_salary_lcu := c(110, 200, NA, 500, NA)]
  expect_false(any(grepl("of gross_salary_lcu", capture_messages(horizon_run(d)))))
})

# -- simulate_hiring(): every part of a hire's pay, from its own table ---------

# Two staff in E1 and one in E2; the stock target hires two more into E1
hiring_fixture <- function() {
  c_dt <- data.table(
    contract_id     = paste0("C", 1:3),
    personnel_id    = paste0("P", 1:3),
    est_id          = c("E1", "E1", "E2"),
    start_date      = as.Date("2000-01-01"),
    end_date        = as.Date(NA),
    contract_type   = "permanent",
    base_salary_lcu = c(100, 100, 300),
    seniority_lcu   = c(10, NA, 30)
  )
  p_dt <- data.table(personnel_id = c_dt$personnel_id, employment_status = "active",
                     birth_date = as.Date("1980-01-01"), gender = "F")
  list(c = c_dt, p = p_dt)
}

hire_into <- function(d, targets, salary_scale, spec = two_cols) {
  policy <- design_hiring_policy_stock(data.table(est_id = names(targets), target_stock = targets),
                                       group_cols = "est_id", salary_scale = salary_scale)
  simulate_hiring(d$c, d$p, policy, as_of_date = start, column_spec_args = spec)
}

test_that("a hire gets each part of pay from its own table, each keyed its own way", {
  scales <- design_salary_scale(
    base_salary_lcu = data.table(est_id = c("E1", "E2"), base_salary_lcu = c(150, 350)),
    seniority_lcu   = data.table(seniority_lcu = 20),
    column_spec_args = two_cols)
  res <- hire_into(hiring_fixture(), c(E1 = 4, E2 = 1), scales)
  hires <- res$new_hire_contracts_dt
  expect_equal(nrow(hires), 2L)
  expect_equal(hires$base_salary_lcu, c(150, 150))
  expect_equal(hires$seniority_lcu, c(20, 20))
  # two hires at 150 + 20
  expect_equal(res$summary$total_new_salary_cost, 340)
})

test_that("a part with no row for the hire's group is left blank, with a warning naming it; other parts are set", {
  scales <- design_salary_scale(
    base_salary_lcu = data.table(est_id = "E1", base_salary_lcu = 150),
    seniority_lcu   = data.table(est_id = "E2", seniority_lcu = 30),
    column_spec_args = two_cols)
  expect_warning(res <- hire_into(hiring_fixture(), c(E1 = 3, E2 = 1), scales),
                 "1 contract[(]s[)] have no row in the pay table for seniority_lcu [(]e.g. E1[)]")
  hire <- res$new_hire_contracts_dt
  expect_equal(hire$base_salary_lcu, 150)
  expect_true(is.na(hire$seniority_lcu))
  expect_equal(res$summary$total_new_salary_cost, 150)
})

test_that("a pay table holding none of the hiring groups must have one row: with several it stops, naming it", {
  scales <- design_salary_scale(
    base_salary_lcu = data.table(est_id = "E1", base_salary_lcu = 150),
    seniority_lcu   = data.table(tenure_yr_int = 0:1, seniority_lcu = c(0, 5)),
    column_spec_args = two_cols)
  expect_error(hire_into(hiring_fixture(), c(E1 = 3, E2 = 1), scales),
               "simulate_hiring: the pay table for seniority_lcu has several rows but holds none of the group columns [(]est_id[)]")
})

test_that("with several salary columns a plain hiring pay table stops, pointing to design_salary_scale()", {
  plain <- data.table(est_id = "E1", base_salary_lcu = 150, seniority_lcu = 20)
  expect_error(hire_into(hiring_fixture(), c(E1 = 3, E2 = 1), plain),
               "salary_scale: with several salary columns, give one pay table per column")
  expect_error(hire_into(hiring_fixture(), c(E1 = 3, E2 = 1), as.data.frame(plain)),
               "salary_scale: with several salary columns, give one pay table per column")
})

test_that("downsizing savings add up every part of the pay of those let go", {
  scales <- design_salary_scale(
    base_salary_lcu = data.table(est_id = c("E1", "E2"), base_salary_lcu = c(150, 350)),
    seniority_lcu   = data.table(seniority_lcu = 20),
    column_spec_args = two_cols)
  # E2 goes from 1 to 0: P3 is let go, paid 300 + 30
  res <- hire_into(hiring_fixture(), c(E1 = 2, E2 = 0), scales)
  expect_equal(res$summary$n_downsized, 1L)
  expect_equal(res$summary$downsizing_savings, 330)
})

# -- simulate_scenario(): the hiring pay tables --------------------------------

# Hiring by establishment, with base pay by establishment x grade and the
# seniority part by grade
scenario_hire <- function(hiring_salary_scale = NULL, growth = 0) {
  d <- hiring_fixture()
  d$c[, paygrade := c("A", "B", "A")]
  scales <- design_salary_scale(
    base_salary_lcu = data.table(est_id = c("E1", "E1", "E2"), paygrade = c("A", "B", "A"),
                                 base_salary_lcu = c(100, 200, 300)),
    seniority_lcu   = data.table(paygrade = c("A", "B"), seniority_lcu = c(10, 30)),
    column_spec_args = two_cols)
  policy <- design_hiring_policy_stock(data.table(est_id = c("E1", "E2"), target_stock = c(3, 1)),
                                       group_cols = "est_id", salary_scale = hiring_salary_scale)
  simulate_scenario(d$c, d$p, scales, period_date = start, hiring_policy = policy,
                    salary_growth_rate = growth, column_spec_args = two_cols, seed = 1L)
}

test_that("with no hiring pay table, each part is averaged down to the hiring groups its table holds", {
  res <- scenario_hire()
  hire <- res$contract_dt[!personnel_id %in% paste0("P", 1:3)]
  expect_equal(nrow(hire), 1L)
  # E1's base pay averaged over its grades: (100 + 200) / 2
  expect_equal(hire$base_salary_lcu, 150)
  # The seniority table holds no hiring group, so it is averaged over every grade: (10 + 30) / 2
  expect_equal(hire$seniority_lcu, 20)
})

test_that("a hiring pay table passed in grows in every part, and the caller's tables are not changed", {
  given <- design_salary_scale(
    base_salary_lcu = data.table(est_id = c("E1", "E2"), base_salary_lcu = c(150, 350)),
    seniority_lcu   = data.table(seniority_lcu = 20),
    column_spec_args = two_cols)
  res <- scenario_hire(given, growth = 0.10)
  grown <- res$hiring_policy$salary_scale
  expect_equal(grown$base_salary_lcu$base_salary_lcu, c(165, 385))
  expect_equal(grown$seniority_lcu$seniority_lcu, 22)
  expect_equal(given$base_salary_lcu$base_salary_lcu, c(150, 350))
  expect_equal(given$seniority_lcu$seniority_lcu, 20)
})

# -- simulate_promotions_transfers(): every part of a mover's pay --------------

# P1 and P2 in E1/A, P3 in E2/B. Base pay is set by grade, seniority pay by
# establishment.
movement_fixture <- function() {
  c_dt <- data.table(
    contract_id     = paste0("C", 1:3),
    personnel_id    = paste0("P", 1:3),
    est_id          = c("E1", "E1", "E2"),
    paygrade        = c("A", "A", "B"),
    start_date      = as.Date("2000-01-01"),
    end_date        = as.Date(NA),
    contract_type   = "permanent",
    base_salary_lcu = c(100, 90, 200),
    seniority_lcu   = c(10, 30, 30)
  )
  p_dt <- data.table(personnel_id = c_dt$personnel_id, employment_status = "active",
                     birth_date = as.Date("1980-01-01"), gender = "F")
  list(c = c_dt, p = p_dt)
}

grade_and_est_scales <- function() design_salary_scale(
  base_salary_lcu = data.table(paygrade = c("A", "B"), base_salary_lcu = c(100, 200)),
  seniority_lcu   = data.table(est_id = c("E1", "E2"), seniority_lcu = c(10, 30)),
  column_spec_args = two_cols)

move <- function(d, moves, scales = grade_and_est_scales(), ...) {
  policy <- list(group_cols = c("est_id", "paygrade"), policy_table = moves,
                 defaults = list(...))
  simulate_promotions_transfers(d$c, d$p, scales, policy, as_of_date = start,
                                column_spec_args = two_cols)
}

one_move <- data.table(from_group = "E1||A", to_group = "E2||B", movement_rate = 0.5)

test_that("a mover gets each part of pay from its own table at the destination", {
  res <- move(movement_fixture(), one_move, movement_strategy = "wage_based")
  mover <- res$contract_dt[personnel_id %in% res$movers_dt$personnel_id]
  expect_equal(nrow(mover), 1L)
  expect_equal(mover$base_salary_lcu, 200)   # grade B
  expect_equal(mover$seniority_lcu, 30)      # establishment E2
})

test_that("wage_based moves the lowest total pay in the group first, every part counted", {
  # P1: 100 + 10 = 110; P2: 90 + 30 = 120. On base pay alone P2 would go first.
  res <- move(movement_fixture(), one_move, movement_strategy = "wage_based")
  expect_equal(res$movers_dt$personnel_id, "P1")
  expect_equal(res$movers_dt$salary_before, 110)
})

test_that("with the keep rule a mover changes group and keeps every part of pay", {
  res <- move(movement_fixture(), one_move, movement_strategy = "wage_based",
              salary_update_rule = "keep")
  mover <- res$contract_dt[personnel_id == "P1"]
  expect_equal(c(mover$est_id, mover$paygrade), c("E2", "B"))
  expect_equal(c(mover$base_salary_lcu, mover$seniority_lcu), c(100, 10))
})

test_that("a destination a table keyed by a movement group cannot price is dropped; a one-row table limits none", {
  scales <- design_salary_scale(
    base_salary_lcu = data.table(paygrade = "A", base_salary_lcu = 100),   # no grade B
    seniority_lcu   = data.table(seniority_lcu = 5),
    column_spec_args = two_cols)
  moves <- data.table(from_group = "E1||A", to_group = c("E2||B", "E2||A"), movement_rate = 0.5)
  expect_message(res <- move(movement_fixture(), moves, scales, movement_strategy = "wage_based"),
                 "dropped 1 move[(]s[)] to groups a pay table has no pay for")
  expect_equal(res$movers_dt$to_group, "E2||A")
  expect_equal(res$contract_dt[personnel_id == res$movers_dt$personnel_id, seniority_lcu], 5)
})

test_that("someone with two contracts starting the same day moves on the one with more total pay", {
  # C4 has more base pay; C5 has more in total once its seniority pay is added
  d <- movement_fixture()
  d$c <- data.table(contract_id = c("C4", "C5"), personnel_id = "P4", est_id = c("E1", "E2"),
                    paygrade = c("A", "B"), start_date = as.Date("2000-01-01"), end_date = as.Date(NA),
                    contract_type = "permanent", base_salary_lcu = c(150, 100), seniority_lcu = c(NA, 80))
  d$p <- d$p[1][, personnel_id := "P4"]
  res <- move(d, data.table(from_group = "E2||B", to_group = "E1||A", movement_rate = 1))
  expect_equal(res$movers_dt$personnel_id, "P4")
  moved <- res$contract_dt[contract_id == "C5"]
  expect_equal(c(moved$est_id, moved$paygrade), c("E1", "A"))
  expect_equal(c(moved$base_salary_lcu, moved$seniority_lcu), c(100, 10))
})

test_that("with no table holding every movement column, the flat-rate fallback moves people between the groups on the payroll", {
  d <- movement_fixture()
  d$c <- d$c[personnel_id != "P2"]
  d$p <- d$p[personnel_id != "P2"]
  scales <- design_salary_scale(   # grade C and E3 have nobody in them
    base_salary_lcu = data.table(paygrade = c("A", "B", "C"), base_salary_lcu = c(100, 200, 300)),
    seniority_lcu   = data.table(est_id = c("E1", "E2", "E3"), seniority_lcu = c(10, 30, 50)),
    column_spec_args = two_cols)
  no_history <- data.table(from_group = character(0), to_group = character(0), movement_rate = numeric(0))
  res <- move(d, no_history, scales, movement_rate = 1)
  expect_setequal(paste(res$movers_dt$personnel_id, res$movers_dt$to_group),
                  c("P1 E2||B", "P3 E1||A"))
})

test_that("status-quo movement rates count someone in the group of the contract with more total pay", {
  # 2020: P4 holds C4 in E1 (more base pay) and C5 in E2 (more in total); 2021: P4 is in E3
  panel <- data.table(
    contract_id = c("C4", "C5", "C6"), personnel_id = "P4", est_id = c("E1", "E2", "E3"),
    start_date = as.Date(c("2000-01-01", "2000-01-01", "2021-01-01")),
    end_date = as.Date(c("2020-12-31", "2020-12-31", NA)), contract_type = "permanent",
    ref_date = as.Date(c("2020-06-30", "2020-06-30", "2021-06-30")),
    base_salary_lcu = c(150, 100, 100), seniority_lcu = c(NA, 80, NA))
  rates <- estimate_historical_movement_rates(panel, "est_id", column_spec_args = two_cols)
  expect_equal(paste(rates$from_group, rates$to_group), "E2 E3")
  tpl <- movement_policy_template(panel, "est_id", column_spec_args = two_cols)
  expect_equal(paste(tpl$from_group, tpl$to_group), "E2 E3")
})

# -- simulate_exits(): every part of a leaver's pay ----------------------------

exit_run <- function(d, ...) {
  simulate_exits(d$c, d$p, policy_params = design_exit_policy_flat(...), as_of_date = start,
                 column_spec_args = two_cols)
}

test_that("exit savings add up every part of the pay of those who leave", {
  res <- exit_run(hiring_fixture(), exit_rate = 1)
  # (100 + 10) + (100 + blank) + (300 + 30)
  expect_equal(res$summary$exit_savings, 540)
  expect_equal(res$exits_dt[order(personnel_id), seniority_lcu], c(10, 0, 30))
})

test_that("exit_strategy naming several columns ranks people by those columns added up, a blank adding 0", {
  d <- hiring_fixture()
  d$c[personnel_id == "P2", base_salary_lcu := 105]
  # P1: 100 + 10 = 110; P2: 105 + blank = 105; P3: 330. On base pay alone P1 would go first.
  res <- exit_run(d, exit_rate = 1 / 3,
                  exit_strategy = c("base_salary_lcu", "seniority_lcu"))
  expect_equal(res$exits_dt$personnel_id, "P2")
})

test_that("exit_strategy is \"random\" on its own or column names; \"random\" among names stops", {
  expect_no_error(design_exit_policy_flat(0.1, exit_strategy = c("base_salary_lcu", "seniority_lcu")))
  expect_error(design_exit_policy_flat(0.1, exit_strategy = c("random", "base_salary_lcu")),
               "exit_strategy must be \"random\" on its own, or the names of numeric columns")
})

# -- simulate_horizon(): the breakdown adds up with several salary columns -----

test_that("with exits, movements and hiring on, the breakdown of the wage bill change adds up", {
  n <- 12L
  c_dt <- data.table(
    contract_id     = paste0("C", seq_len(n)),
    personnel_id    = paste0("P", seq_len(n)),
    est_id          = rep(c("E1", "E2"), each = n / 2),
    paygrade        = rep(c("A", "A", "B"), n / 3),
    start_date      = as.Date("2000-01-01") + seq_len(n),
    end_date        = as.Date(NA),
    contract_type   = "permanent",
    base_salary_lcu = 100 + 10 * seq_len(n),
    seniority_lcu   = c(NA, 5 * seq_len(n - 1))
  )
  p_dt <- data.table(personnel_id = c_dt$personnel_id, employment_status = "active",
                     birth_date = as.Date("1980-01-01"), gender = "F")
  scales <- design_salary_scale(
    base_salary_lcu = data.table(paygrade = c("A", "B"), base_salary_lcu = c(150, 260)),
    seniority_lcu   = data.table(est_id = c("E1", "E2"), seniority_lcu = c(12, 40)),
    column_spec_args = two_cols)
  run <- suppressMessages(simulate_horizon(
    c_dt, p_dt, scales, n_periods = 3L, baseline_date = start, retirement_policy = NULL,
    exit_policy     = design_exit_policy_flat(0.2),
    movement_policy = list(group_cols = c("est_id", "paygrade"),
                           policy_table = data.table(from_group = "E1||A", to_group = "E2||B",
                                                     movement_rate = 0.5),
                           defaults = list(movement_strategy = "wage_based")),
    hiring_policy   = design_hiring_policy_flow(replacement_rate = 1, group_cols = "est_id"),
    salary_growth_rate = 0.05, seed = 1L, column_spec_args = two_cols))
  cmp <- run$comparison
  # Each piece is at work, so the identity is not met by zeros
  expect_true(all(cmp$non_ret_exit_savings > 0))
  expect_true(any(cmp$promotion_effect != 0))
  expect_true(all(cmp$hiring_effect > 0))
  explained <- cmp[, wage_bill_start - exit_savings - non_ret_exit_savings +
                     promotion_effect + transfer_effect + hiring_effect -
                     downsizing_savings + inflation_effect]
  expect_equal(cmp$wage_bill_end, explained)
})

# -- Review fixes ---------------------------------------------------------------

test_that("pay tables holding whole numbers (integer pay) price hires and movers", {
  scales <- design_salary_scale(
    base_salary_lcu = data.table(est_id = c("E1", "E2"), base_salary_lcu = c(150L, 350L)),
    seniority_lcu   = data.table(seniority_lcu = 20L),
    column_spec_args = two_cols)
  hires <- hire_into(hiring_fixture(), c(E1 = 3, E2 = 1), scales)$new_hire_contracts_dt
  expect_equal(c(hires$base_salary_lcu, hires$seniority_lcu), c(150, 20))

  grade_scales <- design_salary_scale(
    base_salary_lcu = data.table(paygrade = c("A", "B"), base_salary_lcu = c(100L, 200L)),
    seniority_lcu   = data.table(est_id = c("E1", "E2"), seniority_lcu = c(10L, 30L)),
    column_spec_args = two_cols)
  res <- move(movement_fixture(), one_move, grade_scales, movement_strategy = "wage_based")
  expect_equal(res$contract_dt[personnel_id == "P1", c(base_salary_lcu, seniority_lcu)], c(200, 30))
})

test_that("a mover is priced when the contract holds a group as a number and the pay table as text", {
  d <- movement_fixture()
  d$c[, paygrade := c(1L, 1L, 2L)]
  scales <- design_salary_scale(
    base_salary_lcu = data.table(paygrade = c("1", "2"), base_salary_lcu = c(100, 200)),
    seniority_lcu   = data.table(est_id = c("E1", "E2"), seniority_lcu = c(10, 30)),
    column_spec_args = two_cols)
  res <- move(d, data.table(from_group = "E1||1", to_group = "E2||2", movement_rate = 0.5),
              scales, movement_strategy = "wage_based")
  expect_equal(res$contract_dt[personnel_id == "P1", c(base_salary_lcu, seniority_lcu)], c(200, 30))
})

test_that("ranking exits by a column, someone with no value in it on any contract goes first, as before", {
  d <- hiring_fixture()
  d$c[personnel_id == "P3", base_salary_lcu := NA]
  res <- exit_run(d, exit_rate = 1 / 3, exit_strategy = "base_salary_lcu")
  expect_equal(res$exits_dt$personnel_id, "P3")
})

test_that("a hiring pay table that does not fit the salary columns stops at the start of the run", {
  plain <- data.table(est_id = "E1", base_salary_lcu = 150, seniority_lcu = 20)
  expect_error(
    horizon_run(pay_fixture(), hiring_policy = design_hiring_policy_flow(
      replacement_rate = 1, group_cols = "est_id", salary_scale = plain)),
    "simulate_horizon: hiring_policy[$]salary_scale: with several salary columns")
})

test_that("hiring with no pay table stops, asking for a salary scale; downsizing needs none", {
  msg <- "simulate_hiring: new hires have no pay to start on. Give the hiring policy a salary scale"
  expect_error(hire_into(hiring_fixture(), c(E1 = 3, E2 = 1), NULL), msg)
  overall <- design_hiring_policy_stock(data.table(target_stock = 5))
  d <- hiring_fixture()
  expect_error(simulate_hiring(d$c, d$p, overall, as_of_date = start, column_spec_args = two_cols), msg)
  expect_equal(hire_into(d, c(E1 = 2, E2 = 0), NULL)$summary$n_downsized, 1L)
})

test_that("an exit_strategy column the contracts do not have stops, naming it", {
  expect_error(exit_run(hiring_fixture(), exit_rate = 1 / 3,
                        exit_strategy = c("base_salary_lcu", "seniorty_lcu")),
               "simulate_exits: exit_strategy names seniorty_lcu, which the contract data does not have")
})

test_that("the movement effect is 0 when the contracts hold none of the salary columns", {
  movers <- data.table(personnel_id = "P1", salary_before = 100)
  expect_equal(compute_movement_effect(movers, data.table(personnel_id = "P1"),
                                       salary_cols = c("base_salary_lcu", "seniority_lcu"))$movement, 0)
})

# -- simulate_retirement(): pensionable pay and the retiree's rows -------------

# P1 holds two jobs (base + seniority on one, base only on the other); P2 has no
# seniority pay at all; P3 is too young to retire. Ages and tenure at `start`.
retirement_fixture <- function() {
  c_dt <- data.table(
    contract_id     = c("C1", "C2", "C3", "C4"),
    personnel_id    = c("P1", "P1", "P2", "P3"),
    est_id          = "E1",
    start_date      = as.Date(c("2000-01-01", "1999-01-01", "2000-01-01", "2000-01-01")),
    end_date        = as.Date(NA),
    contract_type   = "permanent",
    base_salary_lcu = c(100, 50, 200, 300),
    seniority_lcu   = c(10, NA, NA, 30)
  )
  p_dt <- data.table(personnel_id = c("P1", "P2", "P3"), employment_status = "active",
                     birth_date = as.Date(c("1950-01-01", "1950-01-01", "1990-01-01")),
                     gender = "F", age = c(70, 70, 30), personnel_tenure = 20)
  list(c = c_dt, p = p_dt)
}

retire <- function(d, pension) {
  simulate_retirement(d$c, d$p, as_of_date = start, column_spec_args = two_cols,
                      policy_params = design_retirement_policy_eligibility(retirement_rule_age(60), pension))
}

test_that("a pension is based on total pay: every salary part, on every contract, added up", {
  res <- retire(retirement_fixture(), pension_db(0.02))
  pension <- setNames(res$retirees_dt$pension, res$retirees_dt$personnel_id)
  # P1: 0.02 x 20 years x ((100 + 10) + (50 + blank)); P2: 0.02 x 20 x 200
  expect_equal(pension[c("P1", "P2")], c(P1 = 64, P2 = 80))
})

test_that("a custom pension formula can name the salary parts, a part blank on every contract counting 0", {
  res <- retire(retirement_fixture(), pension_custom("(base_salary_lcu + seniority_lcu) * 0.5"))
  pension <- setNames(res$retirees_dt$pension, res$retirees_dt$personnel_id)
  expect_equal(pension[c("P1", "P2")], c(P1 = 80, P2 = 100))
})

test_that("a retiree's main contract becomes their pension row; a second job ends with its pay as it was", {
  res <- retire(retirement_fixture(), pension_db(0.02))
  c_dt <- res$contract_dt
  # C1 is P1's main contract: it started later
  expect_equal(c_dt[contract_id == "C1", contract_type], "pensioner")
  expect_equal(c_dt[contract_id == "C1", c(base_salary_lcu, seniority_lcu)], c(64, NA))
  expect_equal(c_dt[contract_id == "C2", contract_type], "inactive")
  expect_equal(c_dt[contract_id == "C2", c(base_salary_lcu, end_date)], c(50, start))
  expect_equal(c_dt[contract_id == "C3", c(base_salary_lcu, seniority_lcu)], c(80, NA))
  expect_equal(c_dt[contract_id == "C4", contract_type], "permanent")
})

# -- simulate_horizon() with retirement on -------------------------------------

# 12 staff in two establishments and two grades; P1-P4 are old enough to retire
# at 65 in the first year. Pay is base plus a seniority part (blank for P1).
horizon_fixture <- function() {
  n <- 12L
  c_dt <- data.table(
    contract_id     = paste0("C", seq_len(n)),
    personnel_id    = paste0("P", seq_len(n)),
    est_id          = rep(c("E1", "E2"), each = n / 2),
    paygrade        = rep(c("A", "A", "B"), n / 3),
    start_date      = as.Date("2000-01-01") + seq_len(n),
    end_date        = as.Date(NA),
    contract_type   = "permanent",
    base_salary_lcu = 100 + 10 * seq_len(n),
    seniority_lcu   = c(NA, 5 * seq_len(n - 1))
  )
  p_dt <- data.table(personnel_id = c_dt$personnel_id, employment_status = "active",
                     birth_date = as.Date(ifelse(seq_len(n) <= 4, "1950-01-01", "1980-01-01")),
                     gender = "F")
  scales <- design_salary_scale(
    base_salary_lcu = data.table(paygrade = c("A", "B"), base_salary_lcu = c(150, 260)),
    seniority_lcu   = data.table(est_id = c("E1", "E2"), seniority_lcu = c(12, 40)),
    column_spec_args = two_cols)
  list(c = c_dt, p = p_dt, s = scales)
}

run_all_modules <- function(d, n_periods = 3L) {
  suppressMessages(simulate_horizon(
    d$c, d$p, d$s, n_periods = n_periods, baseline_date = start,
    retirement_policy = design_retirement_policy_eligibility(retirement_rule_age(65), pension_db(0.02)),
    exit_policy     = design_exit_policy_flat(0.1),
    movement_policy = list(group_cols = c("est_id", "paygrade"),
                           policy_table = data.table(from_group = "E1||A", to_group = "E2||B",
                                                     movement_rate = 0.5),
                           defaults = list(movement_strategy = "wage_based")),
    hiring_policy   = design_hiring_policy_flow(replacement_rate = 1, group_cols = "est_id"),
    salary_growth_rate = 0.05, pension_cola_rate = 0.02, seed = 1L, column_spec_args = two_cols,
    output_control_args = define_output_control(return_microdata = TRUE)))
}

test_that("with retirement on as well, the breakdown adds up and retirees' final salary is total pay", {
  d <- horizon_fixture()
  run <- run_all_modules(d)
  cmp <- run$comparison
  expect_equal(cmp$n_exits[1], 4L)
  expect_true(all(cmp$exit_savings[1] > 0, cmp$non_ret_exit_savings > 0, cmp$hiring_effect > 0))
  explained <- cmp[, wage_bill_start - exit_savings - non_ret_exit_savings +
                     promotion_effect + transfer_effect + hiring_effect -
                     downsizing_savings + inflation_effect]
  expect_equal(cmp$wage_bill_end, explained)
  # Year 1 retirees retire before growth: their pay is the starting pay, every part
  reg <- run$pensioner_register[personnel_id %in% paste0("P", 1:4)]
  expect_equal(reg[order(personnel_id), final_salary],
               d$c[1:4, base_salary_lcu + data.table::fcoalesce(seniority_lcu, 0)])
})

# -- Pensioners stay in the returned tables, their pension in the salary columns

test_that("existing pensioners stay in every simulated year, their pension growing as on the register", {
  run <- suppressMessages(horizon_run(pay_fixture(), n_periods = 2L, pension_cola_rate = 0.1))
  sim <- run$contract_dt[ref_date > start]
  for (year in unique(sim$ref_date)) {
    t <- which(sort(unique(sim$ref_date)) == year)
    row <- sim[ref_date == year & personnel_id == "pension_500"]
    expect_equal(row$contract_type, "pensioner")
    expect_equal(row$seniority_lcu, 500 * 1.1^t)
    expect_true(is.na(sim[ref_date == year & personnel_id == "pension_blank", seniority_lcu]))
    expect_setequal(run$personnel_dt[ref_date == year & employment_status == "pensioner", personnel_id],
                    c("pension_500", "pension_blank"))
  }
  # The rows match the register, and stay off the wage bill
  expect_equal(run$pensioner_register[personnel_id == "pension_500", pension_amount], 500 * 1.1^2)
  expect_equal(run$comparison$wage_bill_end, c(310, 310))
})

test_that("everyone in the simulation ages a year each year, pensioners too; only staff gain tenure", {
  d <- pay_fixture()
  d$p[, personnel_tenure := c(10, 10, 10, 30, 30)]
  run <- suppressMessages(horizon_run(d, n_periods = 2L))
  p <- run$personnel_dt[ref_date > start][order(personnel_id, ref_date)]
  growth <- p[, .(age_gain = diff(age), tenure_gain = diff(personnel_tenure)), by = personnel_id]
  expect_equal(growth$age_gain, rep(1, 5))
  expect_equal(growth[personnel_id %in% c("both_cols", "base_only"), tenure_gain], rep(1, 2))
  expect_equal(growth[personnel_id %in% c("pension_500", "pension_blank"), tenure_gain], c(0, 0))
})

test_that("year 1 counts only people who retire that year, not those already on a pension", {
  d <- horizon_fixture()
  # P13 was on a pension before the start
  d$c <- rbind(d$c, d$c[1][, `:=`(contract_id = "C13", personnel_id = "P13", contract_type = "pensioner",
                                  base_salary_lcu = 90, seniority_lcu = NA)])
  d$p <- rbind(d$p, d$p[1][, `:=`(personnel_id = "P13", employment_status = "pensioner",
                                  birth_date = as.Date("1940-01-01"))])
  d$p[, personnel_tenure := 20]
  run <- run_all_modules(d, n_periods = 1L)
  expect_equal(run$comparison$n_exits, 4L)
  # P1-P4 only: 0.02 x 20 years x pay (110, 120 + 5, 130 + 10, 140 + 15); P13's 90 is not new
  expect_equal(run$comparison$pension_cost_new, 0.4 * (110 + 125 + 140 + 155))
  # In the returned tables: active at the start, a pensioner in year 1
  p <- run$personnel_dt
  was_active <- p[ref_date == start & employment_status == "active", personnel_id]
  now_pensioner <- p[ref_date > start & employment_status == "pensioner", personnel_id]
  expect_setequal(intersect(was_active, now_pensioner), paste0("P", 1:4))
  expect_true("P13" %in% now_pensioner)
})

test_that("status-quo replacement rates compare total pension with total pay, every part counted", {
  dates <- as.Date(c("2019-06-30", "2020-06-30"))
  c_dt <- data.table(contract_id = "C1", personnel_id = "P1", ref_date = dates,
                     contract_type = c("permanent", "pensioner"),
                     base_salary_lcu = c(100, 60), seniority_lcu = c(20, NA))
  p_dt <- data.table(personnel_id = "P1", ref_date = dates, employment_status = c("active", "pensioner"))
  rates <- estimate_replacement_rates(c_dt, p_dt, column_spec_args = two_cols)
  # last pay 100 + 20, first pension 60 + blank
  expect_equal(rates[, c(last_salary, first_pension, replacement_rate)], c(120, 60, 0.5))
})

test_that("flow hiring called on its own works out who retires with several salary columns", {
  d <- retirement_fixture()
  scales <- design_salary_scale(base_salary_lcu = data.table(est_id = "E1", base_salary_lcu = 150),
                                seniority_lcu = data.table(seniority_lcu = 20), column_spec_args = two_cols)
  policy <- list(mode = "flow", replacement_rate = 1, group_cols = "est_id", salary_scale = scales,
                 defaults = list(eligibility_type = "age_only", min_age = 60))
  res <- simulate_hiring(d$c, d$p, policy, as_of_date = start, column_spec_args = two_cols)
  expect_equal(res$summary$n_new_hires, 2L)   # P1 and P2 replaced
})

# -- Stage 3 review fixes -------------------------------------------------------

test_that("a pension goes on the retiree's own main contract, even when another person shares its ID", {
  d <- retirement_fixture()
  d$c[personnel_id == "P3", contract_id := "C1"]   # P3's contract has P1's main contract's ID
  c_dt <- retire(d, pension_db(0.02))$contract_dt
  expect_equal(c_dt[personnel_id == "P3", .(contract_type, base_salary_lcu)],
               data.table(contract_type = "permanent", base_salary_lcu = 300))
  expect_equal(c_dt[personnel_id == "P1" & contract_id == "C1", base_salary_lcu], 64)
})

test_that("integer salary columns hold pensions and their growth to the cent, matching the register", {
  d <- pay_fixture()
  d$c[, `:=`(base_salary_lcu = as.integer(base_salary_lcu), seniority_lcu = as.integer(seniority_lcu))]
  run <- suppressMessages(horizon_run(d, n_periods = 2L, pension_cola_rate = 0.015))
  last <- run$contract_dt[ref_date == max(ref_date) & personnel_id == "pension_500"]
  expect_equal(last$seniority_lcu, 500 * 1.015^2)
  expect_equal(run$pensioner_register[personnel_id == "pension_500", pension_amount], 500 * 1.015^2)
})

test_that("flow hiring replaces a leaver in the group of their job, not of a pension row they hold", {
  d <- hiring_fixture()
  # P1 also holds a pension from E2, started later than their job in E1
  d$c <- rbind(d$c, d$c[personnel_id == "P1"][, `:=`(contract_id = "C9", est_id = "E2",
                                                      start_date = as.Date("2010-01-01"),
                                                      contract_type = "pensioner", seniority_lcu = NA)])
  d$c[personnel_id == "P1" & contract_type == "permanent", base_salary_lcu := 50]   # lowest paid: leaves
  scales <- design_salary_scale(
    base_salary_lcu = data.table(est_id = c("E1", "E2"), base_salary_lcu = c(150, 350)),
    seniority_lcu   = data.table(seniority_lcu = 20), column_spec_args = two_cols)
  res <- simulate_scenario(d$c, d$p, scales, period_date = start, seed = 1L, column_spec_args = two_cols,
                           exit_policy = design_exit_policy_flat(1 / 3, exit_strategy = "base_salary_lcu"),
                           hiring_policy = design_hiring_policy_flow(replacement_rate = 1, group_cols = "est_id"))
  hire <- res$contract_dt[!contract_id %in% d$c$contract_id]
  expect_equal(hire$est_id, "E1")
})

test_that("pension rows grow with pension_cola_rate even when no register is passed in", {
  d <- pay_fixture()
  res <- simulate_scenario(d$c, d$p, d$s, period_date = start, pension_cola_rate = 0.1,
                           column_spec_args = two_cols)
  expect_equal(res$contract_dt[personnel_id == "pension_500", seniority_lcu], 550)
})

test_that("someone holding a pension and only a contract off the payroll is a pensioner, not active staff", {
  d <- pay_fixture()
  d$c <- rbind(d$c, d$c[personnel_id == "pension_500"][, `:=`(
    contract_id = c("C7"), personnel_id = "left_job", contract_type = "pensioner")])
  d$c <- rbind(d$c, d$c[personnel_id == "both_cols"][, `:=`(
    contract_id = "C8", personnel_id = "left_job", contract_type = "inactive")])
  d$p <- rbind(d$p, d$p[personnel_id == "both_cols"][, personnel_id := "left_job"])
  run <- suppressMessages(horizon_run(d))
  expect_equal(run$personnel_dt[ref_date > start & personnel_id == "left_job", employment_status],
               "pensioner")
})

# -- Stage 4: the returned tables fit govhr's dictionary -----------------------

# The fixture with the dictionary's other pay columns, as harmonized data hold them
with_dictionary_pay <- function(d) {
  d$c[, `:=`(gross_salary_lcu = 999, net_salary_lcu = 888, allowance_lcu = 0)]
  d
}

hire_to_three <- design_hiring_policy_stock(data.table(est_id = "E1", target_stock = 3),
                                            group_cols = "est_id")

test_that("personnel comes back without the hiring group columns it did not have", {
  run <- suppressMessages(horizon_run(pay_fixture(), hiring_policy = hire_to_three))
  expect_gt(run$comparison$n_hires, 0L)
  expect_false("est_id" %in% names(run$personnel_dt))
})

test_that("each simulated year's gross is the salary columns plus that year's allowances", {
  run <- suppressMessages(horizon_run(with_dictionary_pay(pay_fixture()), n_periods = 2L,
                                      hiring_policy = hire_to_three, allowance_policy = allowance))
  sim <- run$contract_dt[ref_date > start]
  for (year in unique(sim$ref_date)) {
    y <- sim[ref_date == year]
    hire <- y[!personnel_id %in% pay_fixture()$c$personnel_id]
    # salary parts + an allowance of 10 for everyone on the payroll
    expect_equal(y[personnel_id == "both_cols", c(gross_salary_lcu, allowance_lcu)], c(100 + 10 + 10, 10))
    expect_equal(y[personnel_id == "base_only", c(gross_salary_lcu, allowance_lcu)], c(200 + 10, 10))
    expect_equal(hire[, c(gross_salary_lcu, allowance_lcu)], c(150 + 20 + 10, 10))
    # A pension row: the pension, and no allowance
    expect_equal(y[personnel_id == "pension_500", c(gross_salary_lcu, allowance_lcu)], c(500, NA))
    expect_true(is.na(y[personnel_id == "pension_blank", gross_salary_lcu]))
    # Net pay is not simulated, so it is blank
    expect_true(all(is.na(y$net_salary_lcu)))
  }
  # History is as it was given
  expect_equal(run$contract_dt[ref_date == start, unique(c(gross_salary_lcu, net_salary_lcu))], c(999, 888))
})

test_that("without an allowance policy, contracts' allowance is blank and gross is the salary columns", {
  run <- suppressMessages(horizon_run(with_dictionary_pay(pay_fixture())))
  y <- run$contract_dt[ref_date > start]
  expect_equal(y[personnel_id == "both_cols", gross_salary_lcu], 110)
  expect_true(all(is.na(y$allowance_lcu)))
})

test_that("base pay is blank in simulated years when it is not a salary column", {
  d <- with_dictionary_pay(pay_fixture())
  d$c[, gross_salary_lcu := base_salary_lcu]
  d$s <- data.table(est_id = "E1", gross_salary_lcu = 150)
  run <- suppressMessages(horizon_run(d, spec = define_column_spec()))
  y <- run$contract_dt[ref_date > start]
  expect_true(all(is.na(y$base_salary_lcu)))
  expect_equal(y[personnel_id == "both_cols", gross_salary_lcu], 100)
})

test_that("simulated rows meet govhr's wage bill rules on gross, base and allowances", {
  run <- suppressMessages(horizon_run(with_dictionary_pay(pay_fixture()), n_periods = 2L,
                                      hiring_policy = hire_to_three, allowance_policy = allowance))
  sim <- run$contract_dt[ref_date > start]
  rules <- data.table::as.data.table(govhr::contract_rules)[
    name %in% c("wagebill_gross_composition", "wagebill_base_le_gross", "wagebill_gross_positive")]
  expect_equal(nrow(rules), 3L)   # a renamed rule would otherwise check nothing
  for (i in seq_len(nrow(rules))) {
    ok <- sim[, eval(str2lang(rules$rule[i]))]
    expect_true(all(ok, na.rm = TRUE), info = rules$name[i])
  }
})

test_that("the allowance table comes back as govhr data: history, then each simulated year dated as the contracts", {
  history <- data.table(personnel_id = c("both_cols", "base_only"), contract_id = c("C1", "C2"),
                        ref_date = start, allowance_type = "a", allowance_lcu = 7)
  run <- suppressMessages(horizon_run(with_dictionary_pay(pay_fixture()), n_periods = 2L,
                                      allowance_policy = allowance, allowance_dt = history))
  alw <- run$allowance_dt
  expect_setequal(names(alw), c("personnel_id", "contract_id", "ref_date", "allowance_type", "allowance_lcu"))
  expect_equal(alw[ref_date == start], history)
  # Each simulated year: the same dates as the contract snapshots, and the same totals
  sim_dates <- sort(unique(run$contract_dt[ref_date > start, ref_date]))
  expect_equal(sort(unique(alw[ref_date > start, ref_date])), sim_dates)
  per_contract <- alw[ref_date > start, .(allowance_lcu = sum(allowance_lcu)), by = .(contract_id, ref_date)]
  on_contracts <- run$contract_dt[ref_date > start & !is.na(allowance_lcu), .(contract_id, ref_date, allowance_lcu)]
  expect_equal(per_contract[order(ref_date, contract_id)], on_contracts[order(ref_date, contract_id)],
               ignore_attr = TRUE)
})

test_that("allowance history without the dictionary's columns stops at the start, naming them", {
  bad <- data.table(personnel_id = "both_cols", contract_id = "C1", ref_date = start,
                    allowance_type = "a", amount = 7)
  expect_error(horizon_run(pay_fixture(), allowance_dt = bad), "allowance_dt.*allowance_lcu")
})

test_that("allowance history that is not a data.table stops before the inputs are prepared", {
  history <- data.frame(personnel_id = "both_cols", contract_id = "C1", ref_date = start,
                        allowance_type = "a", allowance_lcu = 7)
  # Preparing these inputs reports that the salary columns cover only part of
  # gross pay: nothing may be reported before the stop
  expect_no_message(expect_error(
    horizon_run(with_dictionary_pay(pay_fixture()), allowance_dt = history),
    "allowance_dt must be a data.table"))
})

test_that("each person's contract gets their own allowance when two people share a contract ID", {
  d <- with_dictionary_pay(pay_fixture())
  d$c[personnel_id == "base_only", contract_id := "C1"]   # the same ID as both_cols's contract
  run <- suppressMessages(horizon_run(d, allowance_policy = allowance))
  y <- run$contract_dt[ref_date > start]
  expect_equal(y[personnel_id == "both_cols", c(gross_salary_lcu, allowance_lcu)], c(100 + 10 + 10, 10))
  expect_equal(y[personnel_id == "base_only", c(gross_salary_lcu, allowance_lcu)], c(200 + 10, 10))
})

test_that("with no allowance policy and no allowance history there is no allowance table", {
  run <- suppressMessages(horizon_run(pay_fixture()))
  expect_null(run$allowance_dt)
})

test_that("a gross column under another name (gross_col) is rebuilt in the output and guarded against double counting", {
  d <- with_dictionary_pay(pay_fixture())
  data.table::setnames(d$c, "gross_salary_lcu", "bruto")
  spec <- define_column_spec(salary_cols = c("base_salary_lcu", "seniority_lcu"), gross_col = "bruto")
  run <- suppressMessages(horizon_run(d, spec = spec))
  expect_equal(run$contract_dt[ref_date > start & personnel_id == "both_cols", bruto], 110)

  # Listed with another pay column it counts pay twice, renamed or not
  twice <- define_column_spec(salary_cols = c("bruto", "seniority_lcu"), gross_col = "bruto")
  d$s <- design_salary_scale(bruto = data.table(est_id = "E1", bruto = 150),
                             seniority_lcu = data.table(seniority_lcu = 20), column_spec_args = twice)
  expect_error(horizon_run(d, spec = twice), "salary_cols: bruto already includes all other pay")
})

test_that("on the bundled data, a base-pay run carries every existing pension", {
  base <- as.Date("2017-09-01")
  spec <- define_column_spec(salary_cols = "base_salary_lcu")
  pensions <- bra_hrmis_contract[ref_date == base & personnel_id %in%
                                   bra_hrmis_personnel[ref_date == base & employment_status == "pensioner",
                                                       personnel_id]]
  run <- suppressMessages(simulate_horizon(
    bra_hrmis_contract, bra_hrmis_personnel,
    estimate_baseline_salary_scale(bra_hrmis_contract, base, "est_id", column_spec_args = spec),
    n_periods = 1L, baseline_date = base, retirement_policy = NULL, column_spec_args = spec))
  reg <- run$pensioner_register
  expect_equal(nrow(reg), data.table::uniqueN(pensions$personnel_id))
  expect_false(anyNA(reg$pension_amount))
  # The pension is the gross pay on their rows, now also held in base pay
  expect_equal(sum(reg$pension_amount), sum(pensions$gross_salary_lcu, na.rm = TRUE))
})
