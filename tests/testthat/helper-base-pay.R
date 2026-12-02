# Gross pay already includes the allowances (govhr::dictionary), so a run that
# simulates allowances measures pay in base pay. These turn a gross-pay fixture
# into a base-pay one, keeping its pay values.

base_pay_spec <- define_column_spec(salary_cols = "base_salary_lcu")

# Renames the pay column of a table by reference, and returns the table
rename_to_base_pay <- function(dt) {
  data.table::setnames(dt, "gross_salary_lcu", "base_salary_lcu")
}
