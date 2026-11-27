test_that("expressions are invariant to `options(OutDec)`", {
  check_outdec <- function(fn, stochastic = FALSE) {
    run <- function(dec) {
      withr::local_options(list(OutDec = dec))
      if (stochastic) {
        set.seed(123)
      }
      fn()[["expression"]]
    }

    expect_identical(run(","), run("."))
  }

  bayes_df <- dplyr::tibble(
    bf10 = 3,
    estimate = 0.4,
    conf.level = 0.95,
    conf.low = 0.1,
    conf.high = 0.7,
    conf.method = "ETI",
    method = "Bayesian t-test",
    prior.scale = 0.707,
    effectsize = "Cohen's d",
    n.obs = 20L
  )

  check_outdec(\() add_expression_col(bayes_df))
  check_outdec(\() contingency_table(mtcars, am, type = "bayes"))
  check_outdec(\() pairwise_comparisons(mtcars, cyl, wt))
  check_outdec(
    \() pairwise_comparisons(mtcars, cyl, wt, type = "bayes"),
    stochastic = TRUE
  )
  check_outdec(\() pairwise_contingency_table(mtcars, cyl, am))
  check_outdec(\() centrality_description(mtcars, am, wt))
})
