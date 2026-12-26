# Tests for average_cstv() and boot_average_cstv()

dat <- soiltestcorr::freitas1966

test_that("average_cstv() combines the estimates of each model", {
  
  fit <- average_cstv(dat, STK, RY, target = 90)
  lp <- linear_plateau(dat, STK, RY, target = 90)
  qp <- quadratic_plateau(dat, STK, RY, target = 90)
  mits <- mitscherlich(dat, STK, RY, target = 90)
  
  # Same CSTV at the target as the individual functions (STVt is rounded there)
  expect_equal(round(fit$CSTV_LP, 1), lp$STVt)
  expect_equal(round(fit$CSTV_QP, 1), qp$STVt)
  expect_equal(fit$CSTV_MITS, mits$CSTV)
  
  # Akaike weights
  ic <- c(lp$AICc, qp$AICc, mits$AICc)
  w <- exp(-(ic - min(ic)) / 2)
  w <- w / sum(w)
  expect_equal(c(fit$weight_LP, fit$weight_QP, fit$weight_MITS), w)
  expect_equal(fit$CSTV, sum(w * c(fit$CSTV_LP, fit$CSTV_QP, fit$CSTV_MITS)))
  
})

test_that("average_cstv() supports the different weights", {
  
  equal <- average_cstv(dat, STK, RY, target = 90, weights = "equal")
  expect_equal(equal$CSTV, mean(c(equal$CSTV_LP, equal$CSTV_QP, equal$CSTV_MITS)))
  
  # With type = 3 models differ in number of parameters, so the criteria differ
  for (w in c("AIC", "AICc", "BIC")) {
    fit <- average_cstv(dat, STK, RY, target = 90, type = 3, weights = w, tidy = FALSE)
    expect_equal(sum(fit$models$weight), 1)
    expect_equal(fit$models$delta, fit$models[[w]] - min(fit$models[[w]]))
  }
  
})

test_that("average_cstv() uses the join points if target = NULL", {
  
  fit <- average_cstv(dat, STK, RY, models = c("LP", "QP"), target = NULL)
  expect_equal(fit$CSTV_LP, linear_plateau(dat, STK, RY)$CSTV)
  expect_equal(fit$CSTV_QP, quadratic_plateau(dat, STK, RY)$CSTV)
  expect_true(is.na(fit$target))
  expect_error(average_cstv(dat, STK, RY, target = NULL), "no join point")
  
})

test_that("average_cstv() handles targets that a model does not reach", {
  
  w <- capture_warnings(fit <- average_cstv(dat, STK, RY, target = 97))
  expect_length(w, 3)
  expect_match(w, "LP: the target is above the plateau", all = FALSE)
  expect_match(w, "MITS was left out", all = FALSE)
  expect_true(is.na(fit$CSTV_MITS))
  expect_equal(fit$weight_LP + fit$weight_QP, 1)
  expect_equal(fit$CSTV_LP, linear_plateau(dat, STK, RY)$CSTV)
  
})

test_that("average_cstv() removes missing values", {
  
  dat_na <- rbind(dat, data.frame(STK = c(NA, 50), RY = c(90, NA)))
  expect_warning(fit <- average_cstv(dat_na, STK, RY, target = 90), "2 observation")
  expect_equal(fit, average_cstv(dat, STK, RY, target = 90))
  
})

test_that("average_cstv() warns about extrapolated CSTVs", {
  
  expect_warning(average_cstv(dat, STK, RY, target = 50), "outside the range")
  
})

test_that("average_cstv() returns the expected types", {
  
  expect_s3_class(average_cstv(stv = dat$STK, ry = dat$RY, target = 90), "data.frame")
  expect_type(average_cstv(dat, STK, RY, target = 90, tidy = FALSE), "list")
  
  p <- average_cstv(dat, STK, RY, target = 90, plot = TRUE, point_shape = 24,
                    line_color = c("red", "blue", "black"),
                    line_type = c("solid", "dashed", "dotted"))
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  
  # A model that was left out
  p <- suppressWarnings(average_cstv(dat, STK, RY, target = 97, plot = TRUE))
  expect_no_error(ggplot2::ggplot_build(p))
  
})

test_that("average_cstv() stops with invalid arguments", {
  
  expect_error(average_cstv(dat, ry = RY), "`stv`")
  expect_error(average_cstv(dat, stv = STK), "`ry`")
  expect_error(average_cstv(dat, STK, RY, models = "LP"), "at least two models")
  expect_error(average_cstv(dat, STK, RY, models = c("LP", "ALCC")), "at least two models")
  expect_error(average_cstv(dat, STK, RY, weights = "R2"))
  expect_error(average_cstv(stv = dat$STK, ry = dat$RY / 100), "percentage scale")
  expect_error(average_cstv(dat, STK, RY, plot = TRUE, line_color = "red"), "one color per model")
  expect_error(average_cstv(dat, STK, RY, plot = TRUE, line_type = "solid"), "one type per model")
  
  # No response to soil test value
  expect_error(suppressWarnings(
    average_cstv(stv = 1:15, ry = seq(100, 60, length.out = 15) + rep(c(-2, 1, 1), 5))),
    "nothing to average")
  
})

test_that("boot_average_cstv() returns one row per resample, by group", {
  
  groups <- rbind(data.frame(dat, soil = "a"), data.frame(dat, soil = "b"))
  
  set.seed(123)
  boot <- suppressWarnings(
    boot_average_cstv(groups, STK, RY, n = 5, target = 85, soil))
  
  expect_equal(as.vector(table(boot$soil)), c(5, 5))
  expect_true(all(is.finite(boot$CSTV)))
  expect_gt(length(unique(boot$CSTV)), 5)
  
})
