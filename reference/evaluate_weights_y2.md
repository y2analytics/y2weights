# Compare weighted and unweighted data vs the ideal

Use evaluate_weights_y2() to evaluate given variables given weighting.
For variables used in weighting, compare 1) unweighted data, 2) weighted
data, 3) target weighting goals, 4) movement after weighting, and 5)
difference from the target. For variables not used in weighting, can
only compare 1) unweighted data, 2) weighted data, and 3) movement.

## Usage

``` r
evaluate_weights_y2(
  dataset,
  ...,
  weight_var,
  nas = TRUE,
  remove_missing = FALSE
)
```

## Arguments

- dataset:

  A dataframe to be weighted

- ...:

  List of variables to check

- weight_var:

  Weight variable

- nas:

  DEFAULT = TRUE, Remove NAs from calculations

- remove_missing:

  DEFAULT = FALSE, Before running frequencies, filter out responses that
  are "MISSING"

## Value

A tibble with the following columns: variable, label, result_unweighted,
target, result_weighted, movement, diff_from_target

## Examples

``` r
municipal_data |>
  define_target_y2(
    s_sex,
    c(
      '1' = 0.49,
      '2' = 0.5,
      '3' = 0.01
    )
  )
#> <environment: R_GlobalEnv>

weights_schema <- municipal_data |>
  rake_y2(
    s_sex
  )

municipal_data$trimmed_weights <- trim_weights_y2(weights_schema)

municipal_data |>
  evaluate_weights_y2(
    s_sex,
    weight_var = trimmed_weights
  )
#> # A tibble: 3 × 7
#>   variable label               result_unweighted target result_weighted movement
#>   <chr>    <chr>                           <dbl>  <dbl>           <dbl>    <dbl>
#> 1 s_sex    Male                             0.35   0.49            0.49     0.14
#> 2 s_sex    Female                           0.41   0.5             0.5      0.09
#> 3 s_sex    In another way, sp…              0.24   0.01            0.01    -0.23
#> # ℹ 1 more variable: diff_from_target <dbl>
```
