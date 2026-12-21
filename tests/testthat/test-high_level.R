library(evalITR)
library(dplyr)
test_that("Sample Splitting Works", {
  skip_if_not_installed("elasticnet")
  load("star.rda")
  # specifying the outcome
  outcomes <- "g3tlangss"

  # specifying the treatment
  treatment <- "treatment"

  # specifying the data (remove other outcomes)
  star_data <- star %>% dplyr::select(-c(g3treadss,g3tmathss))

  # specifying the formula
  user_formula <- as.formula(
    "g3tlangss ~ treatment + gender + race + birthmonth +
  birthyear + SCHLURBN + GRDRANGE + GKENRMNT + GKFRLNCH +
  GKBUSED + GKWHITE ")


  # estimate ITR
  fit <- estimate_itr(
    treatment = treatment,
    form = user_formula,
    data = star_data,
    algorithms = c("lasso"),
    budget = 0.2,
    split_ratio = 0.7)
  expect_no_error(estimate_itr(
    treatment = treatment,
    form = user_formula,
    data = star_data,
    algorithms = c("lasso"),
    budget = 0.2,
    split_ratio = 0.7))


  # evaluate ITR
  est <- evaluate_itr(fit)
  expect_no_error(evaluate_itr(fit))

  # GATE intervals: lower below upper, 95% normal interval
  gate <- summary(est)$GATE
  expect_true(all(gate$lower < gate$upper))
  expect_equal(gate$upper - gate$estimate, qnorm(0.975) * gate$std.deviation)
  expect_equal(gate$estimate - gate$lower, qnorm(0.975) * gate$std.deviation)
})

