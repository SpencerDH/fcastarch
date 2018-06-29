context("Testing get_mae() and plot_preds()")

s <- sample(8:30, size = 25, replace = TRUE)

test_that("get_mae() splits into train and test properly", {
  expect_equal(nrow(get_mae(pi_vec = s, model_type = "auto.arima", k = 9)), 25 - 10)
  expect_equal(nrow(get_mae(pi_vec = s, model_type = "auto.arima", k = 15)), 25 - 16)
})

test_that("get_mae() doesn't return missing values in dataframe", {
  expect_equal(sum(is.na(get_mae(pi_vec = s, model_type = "auto.arima", k = 5))), 0)
})

test_that("plot_preds() returns a plot", {
  d.frame <- get_mae(pi_vec = s, model_type = "auto.arima", k = 5)
  expect_equal(sum(class(plot_preds(d.frame, FALSE)) == c("gg", "ggplot")), 2)
})



