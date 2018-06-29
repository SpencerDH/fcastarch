context("Testing ts_cv()")

s <- sample(8:30, size = 25, replace = TRUE)
t <- sample(8:30, size = 125, replace = TRUE)
pred_values <- vector()

test_that("ts_cv() returns a dataframe", {
  expect_equal(class(ts_cv(s, 15, "auto.arima", 3, "exp_fixed_k", 1, "none", pred_values)),
               "data.frame")
  expect_equal(class(ts_cv(t, 110, "auto.arima", 3, "exp_fixed_k", 1, "none", pred_values)),
               "data.frame")
  expect_equal(class(ts_cv(s, 15, "auto.arima", 3, "exp_moving_k", 1, "none",
                           pred_values)), "data.frame")
})

test_that("plot_ts_cv() returns a ggplot", {
  expect_equal(class(plot_ts_cv(s, 15, "auto.arima", 3, "exp_fixed_k",
                                1, "none", pred_values)), c("gg", "ggplot"))
  expect_equal(class(plot_ts_cv(s, 15, "auto.arima", 3, "exp_moving_k",
                          1, "none", pred_values)), c("gg", "ggplot"))
})

test_that("ts_cv()'s transformations work", {
  expect_equal(class(ts_cv(s, 15, "auto.arima", 3, "exp_fixed_k", 1, "box.cox", pred_values)),
               "data.frame")
  expect_equal(class(ts_cv(s, 15, "auto.arima", 3, "exp_fixed_k", 1, "log", pred_values)),
               "data.frame")
})
