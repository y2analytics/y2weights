# Test Data -----------------------------------------------------------

set.seed(1)

test_df <- data.frame(
  w_sex = c(
    rep('Male', 375), # 50%
    rep('Female', 368), # 49%
    rep('MISSING', 7) # 1%
  ) |>
    sample(),
  w_age = c(
    rep('18 - 34', 75), # 10%
    rep('35 - 44', 150), # 20%
    rep('45 - 54', 150), # 20%
    rep('55 - 64', 150), # 20%
    rep('65+', 225) # 30 %
  ) |>
    sample(),
  w_race = c(
    rep('White', 660), # 88%
    rep('Non-white', 75), # 10%
    rep('MISSING', 15) # 2%
  ) |>
    sample()
)


# Errors and Warnings -----------------------------------------------------

test_that('Error: Missing weight_var', {
  define_target_y2(
    test_df,
    w_sex,
    c(
      'Female' = 0.52,
      'Male' = 0.48
    )
  )

  set.seed(1)
  svy_design <- rake_y2(
    test_df,
    w_sex
  )
  test_df$weights <- weights(svy_design)

  expect_error(
    weights_eval <- test_df |>
      evaluate_weights_y2(
        w_sex
      ),
    'Argument "weight_var" is missing',
    fixed = TRUE
  )
})

# Arguments ---------------------------------------------------------------

test_that('Evaluation Keeps Missing Values', {
  define_target_y2(
    test_df,
    w_sex,
    c(
      'Female' = 0.52,
      'Male' = 0.48
    )
  )

  set.seed(1)
  svy_design <- rake_y2(
    test_df,
    w_sex
  )
  test_df$weights <- weights(svy_design)

  weights_eval <- evaluate_weights_y2(
    test_df,
    w_sex,
    weight_var = weights
  )
  var_levels_present <- weights_eval |> dplyr::pull(label)

  weights_eval <- evaluate_weights_y2(
    test_df,
    w_sex,
    weight_var = weights,
    remove_missing = TRUE
  )
  var_levels_missing <- weights_eval |> dplyr::pull(label)

  expect_true('MISSING' %in% var_levels_present)
  expect_true(!'MISSING' %in% var_levels_missing)
})

test_that('Correct columns for non-weighting vars', {
  define_target_y2(
    test_df,
    w_sex,
    c(
      'Female' = 0.52,
      'Male' = 0.48
    )
  )

  set.seed(1)
  svy_design <- rake_y2(
    test_df,
    w_sex
  )
  test_df$weights <- weights(svy_design)

  test_df_new_var <- test_df |>
    dplyr::mutate(
      w_party = c(
        rep('Democrat', 113),
        rep('Republican', 375),
        rep('Unaffiliated', 262)
      )
    )

  weights_eval <- evaluate_weights_y2(
    test_df_new_var,
    w_party,
    weight_var = weights
  )

  expect_equal(
    colnames(weights_eval),
    c('variable', 'label', 'result_unweighted', 'result_weighted', 'movement')
  )
})

test_that('Correct column order for mixed var types', {
  define_target_y2(
    test_df,
    w_sex,
    c(
      'Female' = 0.52,
      'Male' = 0.48
    )
  )

  set.seed(1)
  svy_design <- rake_y2(
    test_df,
    w_sex
  )
  test_df$weights <- weights(svy_design)

  test_df_new_var <- test_df |>
    dplyr::mutate(
      w_party = c(
        rep('Democrat', 113),
        rep('Republican', 375),
        rep('Unaffiliated', 262)
      )
    )

  weights_eval <- evaluate_weights_y2(
    test_df_new_var,
    w_party,
    w_sex,
    weight_var = weights
  )

  expect_equal(
    colnames(weights_eval),
    c(
      'variable',
      'label',
      'result_unweighted',
      'target',
      'result_weighted',
      'movement',
      'diff_from_target'
    )
  )
})

# Labelled and factor variables -------------------------------------------

test_that('Targets are matched on value for labelled variables', {
  set.seed(1)
  labelled_df <- tibble::tibble(
    country = haven::labelled(
      sample(
        c(1, 2, 3, 97),
        500,
        replace = TRUE,
        prob = c(0.5, 0.3, 0.15, 0.05)
      ),
      labels = c(
        'Canada' = 1,
        'United States' = 2,
        'Norway' = 3,
        'Other' = 97
      )
    )
  )

  define_target_y2(
    labelled_df,
    country,
    c('1' = 0.4, '2' = 0.4, '3' = 0.15, '97' = 0.05)
  )
  labelled_df$weights <- weights(rake_y2(labelled_df, country))

  weights_eval <- evaluate_weights_y2(
    labelled_df,
    country,
    weight_var = weights
  )

  expect_equal(
    weights_eval$label,
    c('Canada', 'United States', 'Norway', 'Other')
  )
  expect_equal(weights_eval$target, c(0.4, 0.4, 0.15, 0.05))
  expect_false('value' %in% colnames(weights_eval))
})

test_that('Targets are matched on label for factor variables', {
  set.seed(1)
  factor_df <- tibble::tibble(
    region = factor(
      sample(c('East', 'West'), 500, replace = TRUE, prob = c(0.7, 0.3)),
      levels = c('East', 'West')
    )
  )

  define_target_y2(
    factor_df,
    region,
    c('East' = 0.5, 'West' = 0.5)
  )
  factor_df$weights <- weights(rake_y2(factor_df, region))

  weights_eval <- evaluate_weights_y2(
    factor_df,
    region,
    weight_var = weights
  )

  expect_equal(weights_eval$label, c('East', 'West'))
  expect_equal(weights_eval$target, c(0.5, 0.5))
})
