# Test for cate_nelson_1965()

# 1
## cate_nelson_1965
## nrow<4
context("run cate_nelson_1965() with packaged dataset freitas1966")

freitas_less_4 <- soiltestcorr::freitas1966 %>% dplyr::slice_head(n=3)

cate_nelson_1965.test <- try(cate_nelson_1965(data = freitas_less_4, stv = STK, ry = RY, target = 90,
                                          tidy=FALSE,
                                          plot = FALSE),
                           silent = TRUE)

test_that("no error in fitting cate_nelson_1965() for the example dataset", {
  
  expect_false(inherits(cate_nelson_1965.test, "try-error"))
  
})

# 2
## cate_nelson_1965
## missing stv

cate_nelson_1965.test <- try(cate_nelson_1965(data = freitas1966, ry = RY, target = 90,
                                          tidy=FALSE,
                                          plot = FALSE),
                           silent = TRUE)

test_that("no error in fitting cate_nelson_1965() for the example dataset", {
  
  expect_true(inherits(cate_nelson_1965.test, "try-error"))
  
})

# 3
## cate_nelson_1965
## missing ry

cate_nelson_1965.test <- try(cate_nelson_1965(data = freitas1966, stv = STK, target = 90,
                                          tidy=FALSE,
                                          plot = FALSE),
                           silent = TRUE)

test_that("no error in fitting cate_nelson_1965() for the example dataset", {
  
  expect_true(inherits(cate_nelson_1965.test, "try-error"))
  
})



#######################################
# 4
## cate_nelson_1965
## Options plot = FALSE, tidy = FALSE
context("run cate_nelson_1965() with packaged dataset freitas1966")

cate_nelson_1965.test <- try(cate_nelson_1965(data = freitas1966, stv = STK, ry = RY, target = 90,
                                              plot = FALSE, tidy = FALSE),
                             silent = TRUE)

test_that("no error in fitting cate_nelson_1965() for the example dataset", {
  
  expect_false(inherits(cate_nelson_1965.test, "try-error"))
  
})

#######################################
# 5
## cate_nelson_1965
## Options plot = FALSE, tidy = TRUE
context("run cate_nelson_1965() with packaged dataset freitas1966")

cate_nelson_1965.test <- try(cate_nelson_1965(data = freitas1966, stv = STK, ry = RY, target = 90,
                                              plot = FALSE, tidy = TRUE),
                             silent = TRUE)

test_that("no error in fitting cate_nelson_1965() for the example dataset", {
  
  expect_false(inherits(cate_nelson_1965.test, "try-error"))
  
})

#######################################
# 6
## cate_nelson_1965
## Options plot = TRUE, tidy = FALSE
context("run cate_nelson_1965() with packaged dataset freitas1966")

cate_nelson_1965.test <- try(cate_nelson_1965(data = freitas1966, stv = STK, ry = RY, target = 90,
                                              plot = TRUE, tidy = FALSE),
                             silent = TRUE)

test_that("no error in fitting cate_nelson_1965() for the example dataset", {
  
  expect_false(inherits(cate_nelson_1965.test, "try-error"))
  
})

# 7
## boot_cate_nelson_1965
context("run boot_cate_nelson_1965() with packaged dataset freitas1966")

boot_cn_1965.test <- try(boot_cn_1965(
                                  data = freitas1966, stv = STK, ry = RY, target = 90,
                                  n=2),
                             silent = TRUE)

test_that("no error in fitting boot_cn_1965() for the example dataset", {
  
  expect_false(inherits(boot_cn_1965.test, "try-error"))
  
})

# 8
## CSTV values

# Reference: evaluate every midpoint between consecutive soil test values
best_cn_1965 <- function(stv, ry, target) {
  u <- sort(unique(stv))
  mid <- (u[-1] + u[-length(u)]) / 2
  err <- sapply(mid, function(m) {
    sum(stv < m & ry >= target) + sum(stv >= m & ry < target)
  })
  list(CSTV = mid[which.min(err)], negative = min(err))
}

test_that("cate_nelson_1965() returns the expected CSTV for known data", {
  
  dat <- data.frame(ry = c(65,80,85,88,90,94,93,96,97,95,98,100,99,99,100),
                    stv = 1:15)
  
  expect_equal(cate_nelson_1965(dat, stv, ry, target = 90)$CSTV, 4.5)
  expect_equal(cate_nelson_1965(dat, stv, ry, target = 95)$CSTV, 7.5)
  
  fit <- suppressWarnings(cate_nelson_1965(freitas1966, STK, RY, target = 90))
  expect_equal(fit$CSTV, 46.5)
  expect_equal(fit$quadrants$negative, 4)
  
})

test_that("cate_nelson_1965() minimizes the points in the error quadrants", {
  
  set.seed(1)
  for (i in 1:25) {
    stv <- round(runif(25, 1, 60), 1)
    ry <- 100 * (1 - exp(-0.06 * stv)) + rnorm(25, 0, 7)
    fit <- suppressWarnings(cate_nelson_1965(stv = stv, ry = ry, target = 85))
    ref <- best_cn_1965(stv, ry, target = 85)
    expect_equal(fit$CSTV, ref$CSTV)
    expect_equal(fit$quadrants$negative, ref$negative)
  }
  
})
