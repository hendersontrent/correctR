
test_that("random subsampling correction works", {
  rss <- resampled_ttest(x = x, y = y, n = 30, n1 = 80, n2 = 20) # Random subsampling
  expect_equal(2, ncol(rss))
})

test_that("k-fold correction works", {
  kcv <- kfold_ttest(x = x, y = y, n = 30, k = 30) # k-fold cross-validation
  expect_equal(2, ncol(kcv))
})

test_that("repeated k-fold correction works", {
  rkcv <- repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2) # Repeated k-fold cross-validation
  expect_equal(2, ncol(rkcv))
})

#--------- Correctness of the corrections ---------

test_that("kfold_ttest matches the Nadeau and Bengio / Corani et al. correction (#24)", {
  a <- c(0.81, 0.84, 0.80, 0.86, 0.83)
  b <- c(0.80, 0.82, 0.80, 0.83, 0.82)
  k <- 5
  J <- length(a)
  d <- a - b
  t_ref <- mean(d) / sqrt(stats::var(d) * (1 / J + (1 / k) / (1 - 1 / k)))
  p_ref <- 2 * stats::pt(-abs(t_ref), J - 1)

  kcv <- kfold_ttest(a, b, n = J, k = k)
  expect_equal(kcv$statistic, t_ref)
  expect_equal(kcv$p.value, p_ref)

  # Equivalent to the resampled correction with n2 / n1 = 1 / (k - 1)
  rss <- resampled_ttest(a, b, n = J, n1 = (k - 1) * 100, n2 = 100)
  expect_equal(kcv, rss)
})

test_that("resampled_ttest matches the Nadeau and Bengio correction", {
  d <- x - y
  t_ref <- mean(d) / sqrt(stats::var(d) * (1 / 30 + 20 / 80))
  rss <- resampled_ttest(x = x, y = y, n = 30, n1 = 80, n2 = 20)
  expect_equal(rss$statistic, t_ref)
  expect_equal(rss$p.value, 2 * stats::pt(-abs(t_ref), 29))
})

test_that("repkfold_ttest matches the Bouckaert and Frank correction", {
  d <- tmp$values[tmp$model == 1] - tmp$values[tmp$model == 2]
  t_ref <- mean(d) / sqrt(stats::var(d) * (1 / 4 + 20 / 80))
  rkcv <- repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2)
  expect_equal(rkcv$statistic, t_ref)
  expect_equal(rkcv$p.value, 2 * stats::pt(-abs(t_ref), 3))
})

#--------- Argument handling ---------

test_that("resampled_ttest defaults n to length(x)", {
  expect_message(rss <- resampled_ttest(x = x, y = y, n1 = 80, n2 = 20), "length\\(x\\)")
  expect_equal(rss, resampled_ttest(x = x, y = y, n = length(x), n1 = 80, n2 = 20))
})

test_that("one-tailed tests without 'greater' give an informative error", {
  expect_error(kfold_ttest(x = x, y = y, n = 30, k = 30, tailed = "one"), "greater")
  expect_error(resampled_ttest(x = x, y = y, n = 30, n1 = 80, n2 = 20, tailed = "one"), "greater")
  expect_error(repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2, tailed = "one"), "greater")
})

test_that("one-tailed p-values are consistent with two-tailed p-values", {
  a <- c(0.81, 0.84, 0.80, 0.86, 0.83)
  b <- c(0.80, 0.82, 0.80, 0.83, 0.82)
  two <- kfold_ttest(a, b, n = 5, k = 5)
  one <- kfold_ttest(a, b, n = 5, k = 5, tailed = "one", greater = "y")
  expect_equal(two$p.value, 2 * min(one$p.value, 1 - one$p.value))

  two <- resampled_ttest(a, b, n = 5, n1 = 80, n2 = 20)
  one <- resampled_ttest(a, b, n = 5, n1 = 80, n2 = 20, tailed = "one", greater = "x")
  expect_equal(two$p.value, 2 * min(one$p.value, 1 - one$p.value))

  two <- repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2)
  one <- repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2, tailed = "one", greater = 2)
  expect_equal(two$p.value, 2 * min(one$p.value, 1 - one$p.value))
})

test_that("missing values do not cause an error", {
  expect_error(kfold_ttest(x = c(x, NA), y = c(y, 0.5), n = 30, k = 30), NA)
  expect_error(resampled_ttest(x = c(x, NA), y = c(y, 0.5), n = 30, n1 = 80, n2 = 20), NA)
})

#--------- repkfold_ttest data handling ---------

test_that("repkfold_ttest does not depend on row order (#18)", {
  ref <- repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2)

  # Model 2 first
  expect_equal(repkfold_ttest(data = tmp[order(-tmp$model), ], n1 = 80, n2 = 20, k = 2, r = 2), ref)

  # Model 2 first in only one fold-repeat combination
  expect_equal(repkfold_ttest(data = tmp[c(5, 1:4, 6:8), ], n1 = 80, n2 = 20, k = 2, r = 2), ref)

  # Any shuffle
  expect_equal(repkfold_ttest(data = tmp[c(8, 3, 6, 1, 7, 2, 4, 5), ], n1 = 80, n2 = 20, k = 2, r = 2), ref)
})

test_that("repkfold_ttest does not require folds and repeats to be labelled 1:k and 1:r", {
  ref <- repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2)
  relabelled <- tmp
  relabelled$k <- relabelled$k - 1
  relabelled$r <- relabelled$r * 10
  expect_equal(repkfold_ttest(data = relabelled, n1 = 80, n2 = 20, k = 2, r = 2), ref)
})

test_that("repkfold_ttest errors when models have unequal values in a fold-repeat combination", {
  expect_error(repkfold_ttest(data = tmp[-8, ], n1 = 80, n2 = 20, k = 2, r = 2), "same number of values")
})

test_that("repkfold_ttest works with character and factor model labels", {
  ref <- repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2)
  chr <- tmp
  chr$model <- ifelse(chr$model == 1, "A", "B")
  expect_equal(repkfold_ttest(data = chr, n1 = 80, n2 = 20, k = 2, r = 2), ref)

  fct <- chr
  fct$model <- factor(fct$model)
  expect_equal(repkfold_ttest(data = fct, n1 = 80, n2 = 20, k = 2, r = 2), ref)
  expect_equal(repkfold_ttest(data = fct, n1 = 80, n2 = 20, k = 2, r = 2, tailed = "one", greater = "A"),
               repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 2, r = 2, tailed = "one", greater = 1))
})
