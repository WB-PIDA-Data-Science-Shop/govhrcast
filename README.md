
<!-- README.md is generated from README.Rmd. Please edit that file -->

# govhrcast

<!-- badges: start -->

[![Codecov test
coverage](https://codecov.io/gh/WB-PIDA-Data-Science-Shop/govhrcast/graph/badge.svg)](https://app.codecov.io/gh/WB-PIDA-Data-Science-Shop/govhrcast)
[![R-CMD-check](https://github.com/WB-PIDA-Data-Science-Shop/govhrcast/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/WB-PIDA-Data-Science-Shop/govhrcast/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Designing a new retirement policy? Planning a hiring freeze? Considering
a civil service pay reform? govhrcast is an R package that lets you
simulate the workforce and wage bill implications of public sector
policy decisions from HRMIS microdata at the contract and personnel
level. See \[govhr\]
(<https://github.com/WB-PIDA-Data-Science-Shop/govhr>) package for the
pre-requisite data requirements.

The package provides a modular simulation engine built around a single
projection function, simulate_horizon(), which chains four workforce
modules — retirement, non-retirement exits, hiring, and
promotions/transfers — over successive time periods. Each module is
independently configurable, so you can hold some processes at their
historical baseline while reforming others.

## Installation

You can install the development version of govhrcast from
[GitHub](https://github.com/WB-PIDA-Data-Science-Shop/govhrcast) with:

``` r

# Install the development version from GitHub
remotes::install_github("WB-PIDA-Data-Science-Shop/govhrcast")
```

## Quick start

The package ships with harmonized example data from hypothetical
Brazilian state government HRMIS. A minimal status quo projection
requires three inputs: a contract module, a personnel module as well as
a supplementary allowance module.

``` r
library(govhrcast)
library(data.table)
#> 
#> Attaching package: 'data.table'
#> The following object is masked from 'package:base':
#> 
#>     %notin%

# Contract module — one row per contract per snapshot
head(bra_hrmis_contract[ref_date == as.Date("2017-09-01"),
                         .(personnel_id, contract_id, est_id, paygrade,
                           contract_type, gross_salary_lcu)])
#>    personnel_id contract_id                             est_id paygrade
#>          <char>      <char>                             <char>   <char>
#> 1:  10128158468      133603                ALAGOAS PREVIDENCIA     <NA>
#> 2:  10139748407      168900         POLICIA MILITAR DE ALAGOAS     <NA>
#> 3:  10142013498      157463   SECRETARIA DE ESTADO DA EDUCACAO     <NA>
#> 4:   1021134406      142348         POLICIA MILITAR DE ALAGOAS     <NA>
#> 5:   1029262470      108796      SECRETARIA DE ESTADO DA SAUDE        A
#> 6:    103891480      100370 POLICIA CIVIL DO ESTADO DE ALAGOAS        C
#>    contract_type gross_salary_lcu
#>           <char>            <num>
#> 1:          <NA>          1578.04
#> 2:     permanent          3633.85
#> 3:    short-term           600.00
#> 4:     permanent          4060.24
#> 5:     permanent          2136.14
#> 6:     permanent          8046.56

# Personnel module — one row per person per snapshot
head(bra_hrmis_personnel[ref_date == as.Date("2017-09-01"),
                          .(personnel_id, age, personnel_tenure,
                            employment_status)])
#>    personnel_id      age personnel_tenure employment_status
#>          <char>    <num>            <num>            <char>
#> 1:  10128158468 60.82683         7.397673         pensioner
#> 2:  10139748407 46.31075         1.314168            active
#> 3:  10142013498 68.40520         2.261465            active
#> 4:   1021134406 34.96509         6.924025            active
#> 5:   1029262470 36.33949        11.452430            active
#> 6:    103891480 42.46407        13.785079            active

# Allowance module - one row per person per contract per allowance type per snapshot
head(bra_hrmis_allowance[ref_date == as.Date("2017-09-01"),
                         .(personnel_id, contract_id, allowance_type, allowance_lcu)])
#>    personnel_id contract_id                    allowance_type allowance_lcu
#>          <char>      <char>                            <char>         <num>
#> 1:  21060525453       34448           ADICIONAL_TEMPO_SERVICO             0
#> 2:  21060525453       34448                          COMISSAO             0
#> 3:  21060525453       34448                 ABONO_PERMANENCIA             0
#> 4:  21060525453       34448     DEMAIS_GRATIFICACOES_CARREIRA             0
#> 5:  21060525453       34448 DEMAIS_GRATIFICACOES_TRANSITORIAS             0
#> 6:  78750962434      144215           ADICIONAL_TEMPO_SERVICO             0
```

## A Status Quo Projection

The status quo run holds every process at its historically observed
rate. Retirement follows an age threshold, exits use establishment-level
attrition rates estimated from the panel, hiring replicates historical
intake rates, and promotions/transfers replicate the observed transition
matrix.

``` r

baseline <- as.Date("2017-09-01")

# Pay table: mean gross pay per establishment x paygrade at the baseline
salary_scale_dt <- estimate_baseline_salary_scale(
  bra_hrmis_contract,
  baseline_date = baseline,
  group_cols    = c("est_id", "paygrade"),
  na.rm         = TRUE
)

statusquo_sim <- simulate_horizon(
  contract_dt     = bra_hrmis_contract,
  personnel_dt    = bra_hrmis_personnel,
  salary_scale_dt = salary_scale_dt,
  n_periods       = 5,
  baseline_date   = baseline,

  # Retire at 60, on a pension of 15% of final pay
  retirement_policy = design_retirement_policy_eligibility(
    rule    = retirement_rule_age(60),
    pension = pension_rate(0.15)
  ),
  # Each establishment's exit rate, estimated from the panel
  exit_policy = design_exit_policy_status_quo(group_cols = "est_id"),
  # Promotions at the rates seen in the panel, paid from the pay table
  movement_policy = design_movement_policy_status_quo(
    group_cols    = c("est_id", "paygrade"),
    movement_type = "promotion"
  ),
  # Hiring at the rates seen in the panel
  hiring_policy = design_hiring_policy_status_quo(group_cols = c("est_id", "paygrade")),

  salary_growth_rate  = 0.04,
  column_spec_args    = define_column_spec(hire_date_col = "first_employment_date"),
  output_control_args = define_output_control(scenario_name = "status_quo"),
  seed                = 1
)
#> simulate_horizon: movement: 41 group(s) on the payroll have no rate in the table (SECRETARIA DE ESTADO DA SAUDE||E, SEC DE ESTADO DA AGRICULTURA PECUARIA PESCA E AQUICULTURA||C, SECRETARIA DE ESTADO DA FAZENDA||4, DEPARTAMENTO DE ESTRADAS DE RODAGEM||D, SECRETARIA DE ESTADO DA EDUCACAO||F, ...). Nobody moves out of them.
#> Scrubbed 8 transition(s) where to_group not found in salary_scale_dt.
#> Scrubbed 7 transition(s) where to_group not found in salary_scale_dt.
#> Scrubbed 7 transition(s) where to_group not found in salary_scale_dt.
#> Scrubbed 7 transition(s) where to_group not found in salary_scale_dt.
#> Scrubbed 7 transition(s) where to_group not found in salary_scale_dt.
```

### Projection output

simulate_horizon() returns a horizon object. The \$comparison element
contains one row per simulation period with key workforce and wage bill
statistics.

``` r

print(statusquo_sim$comparison)
#>    scenario_id scenario_label is_baseline period period_start_date
#>         <char>         <char>      <lgcl>  <int>            <Date>
#> 1:  status_quo     status_quo       FALSE      1        2017-09-01
#> 2:  status_quo     status_quo       FALSE      2        2018-09-01
#> 3:  status_quo     status_quo       FALSE      3        2019-09-01
#> 4:  status_quo     status_quo       FALSE      4        2020-09-01
#> 5:  status_quo     status_quo       FALSE      5        2021-09-01
#>    period_end_date n_headcount_start wage_bill_start n_exits exit_savings
#>             <Date>             <int>           <num>   <int>        <num>
#> 1:      2018-09-01               928         3736386      96    400196.19
#> 2:      2019-09-01               874         3534917      16     74527.26
#> 3:      2020-09-01               933         3764089      19     98665.84
#> 4:      2021-09-01              1038         4184472      18     80669.79
#> 5:      2022-09-01              1246         5092981      15     63063.53
#>    n_non_ret_exits non_ret_exit_savings pension_cost_new pension_cost_total
#>              <int>                <num>            <num>              <num>
#> 1:              28            125063.40         60029.43            2820747
#> 2:              30            134257.02         11179.09            2945203
#> 3:              30            105615.44         14799.88            3078403
#> 4:              31             94585.41         12100.47            3214124
#> 5:              33            109918.40          9459.53            3352527
#>    n_promotions n_transfers promotion_effect transfer_effect n_hires
#>           <int>       <int>            <num>           <num>   <int>
#> 1:            3           0         7446.311               0      70
#> 2:            0           0            0.000               0     105
#> 3:            2           0        -3038.771               0     154
#> 4:            2           0        -2789.067               0     257
#> 5:            3           0        -3128.431               0     472
#>    hiring_effect n_downsized downsizing_savings inflation_effect
#>            <num>       <int>              <num>            <num>
#> 1:      180386.2           0                  0         135958.4
#> 2:      293183.8           0                  0         144772.7
#> 3:      466761.1           0                  0         160941.2
#> 4:      890669.4           0                  0         195883.9
#> 5:     1859859.1           0                  0         271069.2
#>    n_headcount_end wage_bill_end allowance_cost_end
#>              <int>         <num>              <num>
#> 1:             874       3534917                  0
#> 2:             933       3764089                  0
#> 3:            1038       4184472                  0
#> 4:            1246       5092981                  0
#> 5:            1670       7047799                  0
#>    exit_savings_pct_of_end_bill non_ret_exit_savings_pct_of_end_bill
#>                           <num>                                <num>
#> 1:                  0.113212321                           0.03537944
#> 2:                  0.019799546                           0.03566786
#> 3:                  0.023579045                           0.02523985
#> 4:                  0.015839406                           0.01857172
#> 5:                  0.008947976                           0.01559613
#>    promotion_effect_pct_of_end_bill transfer_effect_pct_of_end_bill
#>                               <num>                           <num>
#> 1:                     0.0021065021                               0
#> 2:                     0.0000000000                               0
#> 3:                    -0.0007262019                               0
#> 4:                    -0.0005476295                               0
#> 5:                    -0.0004438877                               0
#>    hiring_effect_pct_of_end_bill downsizing_savings_pct_of_end_bill
#>                            <num>                              <num>
#> 1:                    0.05102981                                  0
#> 2:                    0.07788970                                  0
#> 3:                    0.11154600                                  0
#> 4:                    0.17488175                                  0
#> 5:                    0.26389220                                  0
#>    inflation_effect_pct_of_end_bill allowance_cost_start total_wage_bill_start
#>                               <num>                <num>                 <num>
#> 1:                       0.03846154                    0               3736386
#> 2:                       0.03846154                    0               3534917
#> 3:                       0.03846154                    0               3764089
#> 4:                       0.03846154                    0               4184472
#> 5:                       0.03846154                    0               5092981
#>    total_wage_bill_end
#>                  <num>
#> 1:             3534917
#> 2:             3764089
#> 3:             4184472
#> 4:             5092981
#> 5:             7047799
```

### How it works

simulate_horizon() chains five optional modules (set any to NULL if you
prefer) over each projection period in a fixed sequence:

``` mermaid
flowchart TD
    A["Contract & Personnel data"] --> B["simulate_retirement()"]
    B --> C["simulate_exits()"]
    C --> D["simulate_promotions_transfers()"]
    D --> E["simulate_hiring()"]
    E --> H["simulate_allowances()"]
    H --> F{Next period?}
    F -- Yes --> B
    F -- No --> G["horizon object"]
```

Each module is independently configurable through a policy list and
leaves the others unchanged, so you can reform one dimension of the
workforce system while holding everything else at its baseline.

| Module | What it models |
|----|----|
| simulate_retirement() | Age- and/or tenure-based retirement eligibility; defined benefit, defined contribution, rate, flat, and hybrid pension formulas |
| simulate_exits() | Non-retirement attrition at scalar or group-varying rates; random or rank-based exit selection |
| simulate_hiring() | Demand-driven hiring under three modes: status quo, flow (replacing the people who left), and stock (headcount target) |
| simulate_promotions_transfers() | Vertical promotions and lateral transfers via empirical transition matrices or user-specified rates; four mover selection strategies |

## What can you model:

`govhrcast` is designed around the kinds of questions that arise in
public sector fiscal and workforce reform work:

- **Fiscal consolidation** — what happens to the wage bill if we freeze
  hiring for three years and rely on natural attrition to reduce
  headcount?
- **Retirement waves** — how many workers will become eligible for
  retirement over the next decade, and what is the pension liability?
- **Replacement policy** — if we replace only 80% of retirees, how long
  until headcount stabilises, and at what wage bill level?
- **Pay reform** — how does a salary scale restructuring interact with
  planned hiring and expected attrition over five years?
- **Promotion acceleration** — what is the wage bill cost of doubling
  promotion rates into senior grades as part of a civil service reform?

Scenarios are compared by running `simulate_horizon()` multiple times
with different policy lists and inspecting the `$comparison` element of
the returned `horizon` object.

## Policy specification

Every module follows the same three-slot policy format:

``` r

list(
  group_cols   = "est_id",          # grouping variables — NULL for uniform policy
  policy_table = exit_dt,           # group-specific overrides — NULL for defaults only
  defaults     = list(              # fallback values for all groups
    exit_rate    = 0.05,
    active_types = c("permanent", "short-term", "fixed-term")
  )
)
```

Groups absent from policy_table automatically inherit the corresponding
value from defaults. This means you can calibrate policy for the
establishments you have data for and fall back gracefully for the rest.

## Documentation

Full function-level documentation is available via ?simulate_horizon,
?simulate_retirement, ?simulate_exits, ?simulate_hiring, and
?simulate_promotions_transfers.

Vignettes covering status quo projections, reform scenario comparisons,
and pension liability estimation are in development.

## License

MIT © Ifeanyi Edochie, Galileu Kim
