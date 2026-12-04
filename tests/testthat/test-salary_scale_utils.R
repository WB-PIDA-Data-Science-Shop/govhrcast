library(testthat)
library(data.table)

make_scale <- function() {
  data.table::data.table(
    grade            = c("G1", "G2", "G3"),
    gross_salary_lcu = c(40000, 55000, 70000)
  )
}

# =============================================================================
# apply_salary_scale_adjustment()
# =============================================================================

test_that("Phase 4a: scalar multiplier applied to all entries", {
  sc     <- make_scale()
  result <- apply_salary_scale_adjustment(sc, adjustment = 1.05)

  expect_equal(result$gross_salary_lcu,
               c(40000, 55000, 70000) * 1.05)
})

test_that("Phase 4a: scalar multiplier = 1.0 leaves scale unchanged", {
  sc     <- make_scale()
  result <- apply_salary_scale_adjustment(sc, adjustment = 1.0)

  expect_equal(result$gross_salary_lcu, sc$gross_salary_lcu)
})

test_that("Phase 4a: named vector adjusts matched entries, unmatched stay unchanged", {
  sc <- make_scale()
  # G2 and G3 adjusted; G1 not in names → multiplier 1.0
  adj    <- c(G2 = 1.1, G3 = 1.15)
  result <- suppressWarnings(
    apply_salary_scale_adjustment(sc, adjustment = adj, key_col = "grade")
  )

  expect_equal(result[grade == "G1"]$gross_salary_lcu, 40000)   # unchanged
  expect_equal(result[grade == "G2"]$gross_salary_lcu, 55000 * 1.1)
  expect_equal(result[grade == "G3"]$gross_salary_lcu, 70000 * 1.15)
})

test_that("Phase 4a: all grades matched in named vector — no unmatched warning", {
  sc  <- make_scale()
  adj <- c(G1 = 1.02, G2 = 1.03, G3 = 1.04)
  expect_no_warning(
    apply_salary_scale_adjustment(sc, adjustment = adj, key_col = "grade")
  )
})

test_that("Phase 4a: unmatched key_col values produce a warning", {
  sc <- make_scale()
  # G1 not in names(adj)
  adj <- c(G2 = 1.05, G3 = 1.05)
  expect_warning(
    apply_salary_scale_adjustment(sc, adjustment = adj, key_col = "grade"),
    regexp = "G1"
  )
})

test_that("Phase 4a: zero multiplier raises error", {
  sc <- make_scale()
  expect_error(
    apply_salary_scale_adjustment(sc, adjustment = 0),
    regexp = "> 0"
  )
})

test_that("Phase 4a: negative multiplier raises error", {
  sc <- make_scale()
  expect_error(
    apply_salary_scale_adjustment(sc, adjustment = -1.05),
    regexp = "> 0"
  )
})

test_that("Phase 4a: extreme multiplier triggers warning", {
  sc <- make_scale()
  expect_warning(
    apply_salary_scale_adjustment(sc, adjustment = 2.0),
    regexp = "1\\.2"
  )
})

test_that("Phase 4a: output schema identical to input (same columns)", {
  sc     <- make_scale()
  result <- apply_salary_scale_adjustment(sc, adjustment = 1.05)

  expect_equal(names(result), names(sc))
  expect_equal(nrow(result), nrow(sc))
})

test_that("Phase 4a: input is not modified (copy semantics)", {
  sc         <- make_scale()
  orig_vals  <- copy(sc$gross_salary_lcu)
  apply_salary_scale_adjustment(sc, adjustment = 1.1)

  expect_equal(sc$gross_salary_lcu, orig_vals)
})

test_that("Phase 4a: named vector with unknown key gives warning", {
  sc <- make_scale()
  adj <- c(G1 = 1.0, G2 = 1.0, G3 = 1.0, G99 = 1.0)  # G99 not in scale, value in-range
  expect_warning(
    apply_salary_scale_adjustment(sc, adjustment = adj, key_col = "grade"),
    regexp = "G99"
  )
})

test_that("Phase 4a: key_col must be provided for named vector", {
  sc <- make_scale()
  adj <- c(G1 = 1.05, G2 = 1.05, G3 = 1.05)
  expect_error(
    apply_salary_scale_adjustment(sc, adjustment = adj, key_col = NULL),
    regexp = "key_col"
  )
})

test_that("Phase 4a: non-data.table input raises error", {
  sc <- as.data.frame(make_scale())
  expect_error(
    apply_salary_scale_adjustment(sc, adjustment = 1.05),
    regexp = "data.table"
  )
})

test_that("a single-element NAMED vector adjusts only that key, not every row (regression)", {
  sc <- make_scale()
  # Named length-1 vector must NOT be treated as a uniform scalar -- only
  # G2 should change; G1/G3 must stay exactly as they were.
  result <- suppressWarnings(
    apply_salary_scale_adjustment(sc, adjustment = c(G2 = 1.5), key_col = "grade")
  )
  expect_equal(result[grade == "G1"]$gross_salary_lcu, 40000)
  expect_equal(result[grade == "G2"]$gross_salary_lcu, 55000 * 1.5)
  expect_equal(result[grade == "G3"]$gross_salary_lcu, 70000)
})

test_that("a single-element named vector still requires key_col", {
  sc <- make_scale()
  expect_error(
    suppressWarnings(apply_salary_scale_adjustment(sc, adjustment = c(G2 = 1.5), key_col = NULL)),
    regexp = "key_col"
  )
})

test_that("an unnamed length-1 adjustment is still treated as a uniform scalar", {
  sc <- make_scale()
  result <- apply_salary_scale_adjustment(sc, adjustment = 1.05)
  expect_equal(result$gross_salary_lcu, sc$gross_salary_lcu * 1.05)
})

# =============================================================================
# design_salary_scale(): one pay table per salary column
# =============================================================================

two_cols     <- define_column_spec(salary_cols = c("base_salary_lcu", "seniority_lcu"))
grade_scale  <- data.table(paygrade = c("G1", "G2"), base_salary_lcu = c(100, 200))
tenure_scale <- data.table(tenure_yr_int = 0:1, seniority_lcu = c(0, 15))

test_that("design_salary_scale gives one pay table per salary column, each keyed its own way", {
  scales <- design_salary_scale(seniority_lcu = tenure_scale, base_salary_lcu = grade_scale,
                                column_spec_args = two_cols)
  expect_named(scales, c("base_salary_lcu", "seniority_lcu"))   # in salary_cols order
  expect_identical(scales$base_salary_lcu, grade_scale)
  expect_identical(scales$seniority_lcu, tenure_scale)
})

test_that("design_salary_scale stops when a salary column has no pay table, naming it", {
  expect_error(design_salary_scale(base_salary_lcu = grade_scale, column_spec_args = two_cols),
               "no pay table for seniority_lcu")
})

test_that("design_salary_scale stops on a pay table for a column not in salary_cols, naming it", {
  expect_error(design_salary_scale(base_salary_lcu = grade_scale, seniority_lcu = tenure_scale,
                                   overtime_lcu = tenure_scale, column_spec_args = two_cols),
               "overtime_lcu is not in salary_cols")
})

test_that("design_salary_scale stops on a pay table given without its column's name", {
  expect_error(design_salary_scale(grade_scale, seniority_lcu = tenure_scale,
                                   column_spec_args = two_cols),
               "give each pay table as name = table")
})

test_that("design_salary_scale stops on a pay table given twice, naming it", {
  expect_error(design_salary_scale(base_salary_lcu = grade_scale, base_salary_lcu = grade_scale,
                                   seniority_lcu = tenure_scale, column_spec_args = two_cols),
               "'base_salary_lcu' is given twice")
})

test_that("design_salary_scale stops on a pay table without its column, or with text pay", {
  expect_error(design_salary_scale(base_salary_lcu = grade_scale,
                                   seniority_lcu = data.table(tenure_yr_int = 0:1, pay = 1),
                                   column_spec_args = two_cols),
               "pay table for seniority_lcu must have a column named 'seniority_lcu'")
  expect_error(design_salary_scale(base_salary_lcu = copy(grade_scale)[, base_salary_lcu := as.character(base_salary_lcu)],
                                   seniority_lcu = tenure_scale, column_spec_args = two_cols),
               "column 'base_salary_lcu' must be numeric")
})

test_that("design_salary_scale stops when a pay table lists a group twice, naming it", {
  expect_error(design_salary_scale(base_salary_lcu = grade_scale,
                                   seniority_lcu = data.table(tenure_yr_int = c(0L, 0L), seniority_lcu = c(0, 15)),
                                   column_spec_args = two_cols),
               "more than one row for the same tenure_yr_int.*0")
})

test_that("design_salary_scale takes a data.frame pay table, returns a data.table, and leaves the caller's alone", {
  grade_df <- as.data.frame(grade_scale)
  scales <- design_salary_scale(base_salary_lcu = grade_df, seniority_lcu = tenure_scale,
                                column_spec_args = two_cols)
  expect_true(is.data.table(scales$base_salary_lcu))
  expect_equal(scales$base_salary_lcu, grade_scale)
  expect_false(is.data.table(grade_df))
})

test_that("design_salary_scale stops on a pay table that is not a table, naming it", {
  expect_error(design_salary_scale(base_salary_lcu = grade_scale, seniority_lcu = 15,
                                   column_spec_args = two_cols),
               "pay table for seniority_lcu must be a data.table or data.frame")
})
