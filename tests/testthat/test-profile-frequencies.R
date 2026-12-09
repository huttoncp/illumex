# ilm_profile_frequencies(): each value of each categorical column, per cluster,
# counted among the cluster's rows. A missing value has its own row,
# "(missing)", whose count was read as 0 in every cluster: the cluster's
# counts were looked up by name, and a missing value's name is NA.

freq <- function(d, cl, missing = FALSE) ilm_profile_frequencies(d, cl, missing = missing)
row_of <- function(fr, cluster, variable, value)
  fr[fr$cluster == cluster & fr$variable == variable & fr$value == value, ]

test_that("a missing value in one cluster is counted there, and 0 in the other", {
  d <- data.frame(g = factor(c("a", "b", NA, "a", "b", "b")))
  fr <- freq(d, c(1, 1, 1, 2, 2, 2))
  m1 <- row_of(fr, 1, "g", "(missing)")
  m2 <- row_of(fr, 2, "g", "(missing)")
  expect_identical(m1$n, 1L)
  expect_equal(m1$share, round(1 / 3, 3))
  expect_identical(m2$n, 0L)
  expect_equal(m2$share, 0)
  ## among all rows: 1 of 6, in both clusters' rows
  expect_equal(c(m1$share_all, m2$share_all), rep(round(1 / 6, 3), 2))
})

test_that("missing values in text and logical columns are counted in each cluster", {
  d <- data.frame(g = c("a", NA, NA, "a", "b", NA), l = c(TRUE, NA, FALSE, TRUE, TRUE, NA),
                  stringsAsFactors = FALSE)
  cl <- c(1, 1, 1, 2, 2, 2)
  fr <- freq(d, cl)
  for (v in names(d)) for (cc in 1:2) {
    want <- sum(is.na(d[[v]][cl == cc]))
    got <- row_of(fr, cc, v, "(missing)")
    expect_identical(got$n, want, label = paste(v, "cluster", cc))
    expect_equal(got$share, round(want / 3, 3), label = paste(v, "cluster", cc))
  }
})

test_that("every cluster's counts add up to its size, and its shares to 1", {
  set.seed(73)
  d <- data.frame(g = factor(sample(c("a", "b", "c", NA), 50, TRUE)),
                  h = sample(c("x", "y", NA), 50, TRUE),
                  l = sample(c(TRUE, FALSE, NA), 50, TRUE),
                  stringsAsFactors = FALSE)
  cl <- sample(1:3, 50, TRUE)
  cl[c(4, 9)] <- NA                       # rows with no cluster are left out
  fr <- freq(d, cl)
  size <- table(cl)
  for (v in names(d)) for (cc in names(size)) {
    sub <- fr[fr$variable == v & fr$cluster == as.numeric(cc), ]
    expect_identical(sum(sub$n), as.integer(size[[cc]]), label = paste(v, cc))
    expect_equal(sum(sub$share), 1, tolerance = 0.01, label = paste(v, cc))
    ## and each value's count is what counting the cluster's rows gives
    x <- d[[v]][!is.na(cl) & cl == as.numeric(cc)]
    for (k in seq_len(nrow(sub))) {
      want <- if (sub$value[k] == "(missing)") sum(is.na(x)) else sum(as.character(x) == sub$value[k], na.rm = TRUE)
      expect_identical(sub$n[k], as.integer(want), label = paste(v, cc, sub$value[k]))
    }
  }
})

test_that("a level named \"NA\" and a missing value are counted apart", {
  d <- data.frame(g = factor(c("NA", NA, "a", "NA", NA, NA)))
  fr <- freq(d, c(1, 1, 1, 2, 2, 2))
  expect_identical(row_of(fr, 1, "g", "NA")$n, 1L)
  expect_identical(row_of(fr, 1, "g", "(missing)")$n, 1L)
  expect_identical(row_of(fr, 2, "g", "NA")$n, 1L)
  expect_identical(row_of(fr, 2, "g", "(missing)")$n, 2L)
})

test_that("with nothing missing there is no (missing) row, and the counts are as before", {
  d <- data.frame(g = factor(c("a", "b", "a", "a", "b", "b")))
  fr <- freq(d, c(1, 1, 1, 2, 2, 2))
  expect_false(any(fr$value == "(missing)"))
  expect_identical(fr$n, c(2L, 1L, 2L, 1L))
  expect_identical(fr$value, c("a", "b", "b", "a"))
})

test_that("markers of missingness are counted as before", {
  d <- data.frame(g_na = c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE))
  fr <- freq(d, c(1, 1, 1, 2, 2, 2), missing = TRUE)
  expect_identical(fr$value, c("missing", "present", "present", "missing"))
  expect_identical(fr$n, c(2L, 1L, 3L, 0L))
})

test_that("ilm_profile()'s frequencies count a cluster's missing values", {
  skip_if_not_installed("cluster")
  set.seed(1)
  d <- data.frame(x = c(rnorm(30, 0), rnorm(30, 5)), y = c(rnorm(30, 0), rnorm(30, 5)),
                  g = factor(sample(c("a", "b"), 60, TRUE)))
  d$g[c(3, 7, 11)] <- NA
  p <- suppressMessages(suppressWarnings(ilm_profile(d, k = 2, var_contrib = FALSE, seed = 1)))
  fr <- p$frequencies
  cl <- p$cluster$ind_cluster$cluster
  g <- d$g[as.integer(p$cluster$ind_cluster$row_id)]
  for (cc in sort(unique(cl))) {
    sub <- fr[fr$variable == "g" & fr$cluster == cc, ]
    expect_identical(sub$n[sub$value == "(missing)"], sum(is.na(g[cl == cc])))
    expect_equal(sum(sub$share), 1, tolerance = 0.01)
  }
})
