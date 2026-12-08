# The faster form of ilm_recode_errors() and ilm_recode_errors_vec(): values
# found on a factor's levels, collapse::fmatch() for plain vectors, and no copy
# of a column's rows when all rows are chosen. It must give what the two
# functions gave before it, compared exactly: values, warnings and stops.
#
# "Before" is the two functions as they stood with drop_levels built and the
# faster form not (commit 1 of the drop_levels work). Their lines are kept
# below, word for word, and run in the same run as the new ones.

recode_vec_before <- function(x, errors, replacement = NA, drop_levels = TRUE) {
  if (missing(errors) || !length(errors))
    stop("`errors` must contain at least one value to recode", call. = FALSE)
  ilm_check_drop_levels(drop_levels)
  hit <- if (is.factor(x)) as.character(x) %in% as.character(errors)
         else x %in% errors
  if (is.factor(x))
    return(ilm_recode_factor(x, hit, errors, replacement, drop_levels, keep = FALSE))
  if (any(hit)) x[hit] <- replacement
  x
}

recode_before <- function(data, errors, replacement = NA,
                          subset = NULL, cols = NULL, ind = NULL, keep_all = TRUE,
                          subset_negate = FALSE, subset_fixed = FALSE,
                          cols_negate = FALSE, cols_fixed = FALSE, drop_levels = TRUE) {
  if (missing(errors) || !length(errors))
    stop("`errors` must contain at least one value to recode", call. = FALSE)
  ilm_check_drop_levels(drop_levels)

  if (is.data.frame(data) || is.matrix(data)) {
    if (!is.null(ind))
      stop("`ind` applies to vector input; use `subset` and `cols` for a ",
           if (is.matrix(data)) "matrix" else "data frame", call. = FALSE)
    df <- as.data.frame(data, stringsAsFactors = FALSE)
    if (is.matrix(data) && is.null(colnames(data))) names(df) <- paste0("V", seq_len(ncol(df)))
    nms <- names(df)
    if (is.numeric(cols)) {
      bad <- cols[cols < 1 | cols > length(nms) | cols != round(cols)]
      if (length(bad))
        stop("column index out of range: ", paste(bad, collapse = ", "),
             " (data has ", length(nms), " columns)", call. = FALSE)
      cols <- nms[cols]
    }
    ci <- match(ilm_resolve_cols(df, cols, negate = cols_negate, fixed = cols_fixed), nms)
    ri <- ilm_resolve_rows(df, subset, subset_negate, subset_fixed, allow_sample = FALSE,
                           fn = "ilm_recode_errors")$rows
    if (is.matrix(data)) {
      sub <- data[ri, ci, drop = FALSE]
      sub[sub %in% errors] <- replacement
      data[ri, ci] <- sub
      return(if (isTRUE(keep_all)) data else data[ri, ci, drop = FALSE])
    }
    for (j in ci) {
      v <- data[[j]]
      if (is.factor(v)) {
        hit <- logical(length(v))
        hit[ri] <- as.character(v[ri]) %in% as.character(errors)
        data[[j]] <- ilm_recode_factor(v, hit, errors, replacement, drop_levels, keep = TRUE)
        next
      }
      v[ri] <- recode_vec_before(v[ri], errors, replacement)
      data[[j]] <- v
    }
    return(if (isTRUE(keep_all)) data else data[ri, ci, drop = FALSE])
  }

  if (!is.null(subset) || !is.null(cols))
    stop("`subset` and `cols` apply to data frame or matrix input; use `ind` ",
         "for a vector", call. = FALSE)
  if (is.null(ind)) return(recode_vec_before(data, errors, replacement, drop_levels))
  bad <- ind[ind < 1 | ind > length(data)]
  if (length(bad))
    stop("index out of range: ", paste(bad, collapse = ", "),
         " (vector has ", length(data), " elements)", call. = FALSE)
  if (is.factor(data)) {
    hit <- logical(length(data))
    hit[ind] <- as.character(data[ind]) %in% as.character(errors)
    return(ilm_recode_factor(data, hit, errors, replacement, drop_levels, keep = TRUE))
  }
  data[ind] <- recode_vec_before(data[ind], errors, replacement)
  data
}

## What a call gives: its value or its stop's message, and its warnings, in order.
outcome <- function(f, ...) {
  w <- character(0)
  v <- withCallingHandlers(
    tryCatch(f(...), error = function(e) structure(list(conditionMessage(e)), class = "stopped")),
    warning = function(cnd) {
      w <<- c(w, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    })
  list(value = v, warnings = w)
}

## Run every case through the new function and the old; return the labels of
## those that differ, and how many ran.
compare_all <- function(new, old, cases) {
  bad <- character(0)
  for (k in seq_along(cases)) {
    a <- cases[[k]]
    if (!identical(do.call(outcome, c(list(new), a)), do.call(outcome, c(list(old), a))))
      bad <- c(bad, names(cases)[k])
  }
  list(bad = bad, n = length(cases))
}

n_rows <- 12L
frame <- function() {
  d <- data.frame(
    num = c(1, 999, -1, NA, NaN, 0, -0, 2.5, 999, Inf, 3, 1e15 + 0.5),
    int = c(1L, 999L, -1L, NA, 0L, 2L, 999L, 3L, 4L, 5L, 6L, 7L),
    chr = c("a", "unknown", "999", NA, "", "NA", "b", "unknown", "é", "1", "TRUE", "c"),
    lgl = c(TRUE, FALSE, NA, TRUE, TRUE, FALSE, NA, FALSE, TRUE, TRUE, FALSE, TRUE),
    fct = factor(c("a", "unknown", "b", NA, "a", "unknown", "c", "b", "a", "999", "a", "b"),
                 levels = c("a", "b", "c", "unknown", "999", "never")),
    ord = factor(c("lo", "mid", "hi", "unknown", "lo", NA, "mid", "hi", "unknown", "lo", "mid", "hi"),
                 levels = c("lo", "mid", "hi", "unknown"), ordered = TRUE),
    fna = factor(c("a", NA, "b", NA, "a", "b", "a", NA, "b", "a", "a", "b"), exclude = NULL),
    dte = as.Date("2020-01-01") + c(0, 1, 2, NA, 4, 1, 6, 7, 8, 9, 10, 1),
    dtm = as.POSIXct("2020-01-01 12:00:00", tz = "UTC") + 3600 * c(0, 1, 2, NA, 4, 1, 6, 7, 8, 9, 10, 1),
    dif = as.difftime(c(1, 999, 3, NA, 5, 999, 7, 8, 9, 10, 11, 12), units = "secs"),
    stringsAsFactors = FALSE)
  d$lst <- list(1, 999, "a", NA, NULL, "unknown", 2, 3, 4, 5, 6, 7)
  d
}

errors_set <- list(
  999, 999L, "999", "unknown", c("unknown", NA), NA, NaN, c(999, -1), TRUE, 0, -0, Inf, "",
  "a", 1, 1e15 + 0.5, "NA", factor("unknown"), factor(c("a", "999")), factor("lo"),
  as.Date("2020-01-02"), as.POSIXct("2020-01-01 13:00:00", tz = "UTC"), "2020-01-02",
  as.difftime(999, units = "secs"), NA_character_, NA_integer_, c(NA, NaN))
replacement_set <- list(NA, 0, "z", -99L, NA_character_, "unknown", c("x", "y"))
## every row in reverse order too: a replacement longer than 1 is recycled over
## the hits in the rows' order, so that order must be the column's on both paths
subset_set <- list(NULL, 1:6, c(2L, 5L, 12L),
                   rep(c(TRUE, FALSE, NA), length.out = n_rows), rep(TRUE, n_rows),
                   rev(seq_len(n_rows)))

test_that("ilm_recode_hit() gives what %in% gives, for every type of column and errors", {
  d <- frame()
  cases <- 0L
  for (nm in names(d)) for (e in errors_set) {
    x <- d[[nm]]
    want <- if (is.factor(x)) as.character(x) %in% as.character(e) else x %in% e
    expect_identical(ilm_recode_hit(x, e), want, label = paste(nm, deparse(e)))
    cases <- cases + 1L
  }
  expect_identical(cases, length(d) * length(errors_set))
})

test_that("collapse::fmatch() matches as %in% does on plain vectors of each basic type", {
  ## the comparison of the two, one type against another, with random draws;
  ## collapse's fmatch() is called here as the package calls it
  pool <- list(
    lgl = c(TRUE, FALSE, NA),
    int = c(1L, 0L, -1L, 999L, NA, 2147483647L),
    dbl = c(1, 0, -0, -1, 999, 0.1 + 0.2, 0.3, 1e15 + 0.5, 1 / 3, NA, NaN, Inf, -Inf, 2147483647, 1e-300),
    chr = c("1", "0", "-1", "999", "TRUE", "NA", NA, "NaN", "Inf", "0.3", "a", "", "é", "1e+15"),
    cpx = c(1 + 0i, 0 + 0i, NA, complex(real = NaN, imaginary = 0)))
  set.seed(57)
  for (a in names(pool)) for (b in names(pool)) for (k in 1:20) {
    tbl <- sample(pool[[b]], sample(1:4, 1), replace = TRUE)
    x <- sample(pool[[a]], 30, replace = TRUE)
    expect_identical(ilm_recode_hit(x, tbl), x %in% tbl, label = paste(a, b, k))
  }
})

test_that("text in two encodings is matched as %in% matches it", {
  utf8 <- "café"
  latin <- iconv(utf8, "UTF-8", "latin1")
  x <- c(utf8, latin, "cafe", NA)
  expect_identical(Encoding(x)[1:2], c("UTF-8", "latin1"))
  for (e in list(utf8, latin, c(latin, NA)))
    expect_identical(ilm_recode_hit(x, e), x %in% e)
  f <- factor(x)
  expect_identical(ilm_recode_hit(f, utf8), as.character(f) %in% utf8)
  r <- compare_all(ilm_recode_errors, recode_before,
                   list(df = list(data.frame(x = x, f = f), utf8, "z"),
                        vec = list(x, latin), fct = list(f, utf8, NA, ind = 2:3)))
  expect_identical(r$bad, character(0))
})

test_that("the data-frame path gives what it gave, column by column, for every errors, replacement and subset", {
  d <- frame()
  cases <- list()
  for (nm in names(d)) for (ei in seq_along(errors_set)) for (ri in seq_along(replacement_set))
    for (si in seq_along(subset_set)) for (dl in c(TRUE, FALSE)) {
      a <- list(d, errors_set[[ei]], replacement_set[[ri]], cols = nm, drop_levels = dl)
      if (!is.null(subset_set[[si]])) a$subset <- subset_set[[si]]
      cases[[paste(nm, ei, ri, si, dl)]] <- a
    }
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
  expect_identical(r$n, length(d) * length(errors_set) * length(replacement_set) *
                     length(subset_set) * 2L)
})

test_that("all columns at once, keep_all FALSE, and a tibble give what they gave", {
  d <- frame()
  d$lst <- NULL
  cases <- list()
  for (ei in seq_along(errors_set)) for (si in seq_along(subset_set)) for (ka in c(TRUE, FALSE)) {
    a <- list(d, errors_set[[ei]], NA, keep_all = ka)
    if (!is.null(subset_set[[si]])) a$subset <- subset_set[[si]]
    cases[[paste("all", ei, si, ka)]] <- a
  }
  if (requireNamespace("tibble", quietly = TRUE)) {
    tb <- tibble::as_tibble(d)
    for (ei in seq_along(errors_set)) cases[[paste("tibble", ei)]] <- list(tb, errors_set[[ei]], 0)
  }
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
})

test_that("the vector function and the ind path give what they gave", {
  d <- frame()
  cases <- list()
  for (nm in names(d)) for (ei in seq_along(errors_set)) for (ri in seq_along(replacement_set))
    for (dl in c(TRUE, FALSE)) {
      x <- d[[nm]]
      cases[[paste("vec", nm, ei, ri, dl)]] <- list(x, errors_set[[ei]], replacement_set[[ri]], drop_levels = dl)
      cases[[paste("ind", nm, ei, ri, dl)]] <- list(x, errors_set[[ei]], replacement_set[[ri]],
                                                    ind = c(2, 5, 5, 12), drop_levels = dl)
    }
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
  ## the exported vector function itself, against its earlier lines
  vcases <- cases[startsWith(names(cases), "vec")]
  rv <- compare_all(ilm_recode_errors_vec, recode_vec_before, vcases)
  expect_identical(rv$bad, character(0))
  expect_identical(rv$n, length(d) * length(errors_set) * length(replacement_set) * 2L)
})

test_that("matrix input gives what it gave", {
  m <- matrix(c(1, 999, 3, NA, 999, NaN, -1, 0, 999), 3)
  mc <- matrix(c("a", "unknown", "b", NA, "999", "unknown"), 3, dimnames = list(NULL, c("p", "q")))
  cases <- list()
  for (ei in seq_along(errors_set)) for (ri in seq_along(replacement_set)) {
    cases[[paste("num", ei, ri)]] <- list(m, errors_set[[ei]], replacement_set[[ri]])
    cases[[paste("num sub", ei, ri)]] <- list(m, errors_set[[ei]], replacement_set[[ri]],
                                             subset = 2:3, cols = 2, keep_all = FALSE)
    cases[[paste("chr", ei, ri)]] <- list(mc, errors_set[[ei]], replacement_set[[ri]], cols = "q")
  }
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
  ## the vector function on a matrix, as a vector with dimensions
  rv <- compare_all(ilm_recode_errors_vec, recode_vec_before,
                    lapply(errors_set, function(e) list(m, e, 0)))
  expect_identical(rv$bad, character(0))
})

test_that("a factor given as errors, against a plain, a factor and a classed column", {
  d <- frame()
  cases <- list()
  for (nm in c("num", "int", "chr", "fct", "ord", "dte", "dif"))
    for (e in list(factor("unknown"), factor(c("1", "999")), factor("2020-01-02"), factor(NA, exclude = NULL)))
      for (s in list(NULL, 1:6)) {
        a <- list(d, e, NA, cols = nm)
        if (!is.null(s)) a$subset <- s
        cases[[paste(nm, deparse(e), length(s))]] <- a
      }
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
})

test_that("a column of a class with no method for taking rows gives what it gave, with and without a subset", {
  d <- data.frame(k = 1:4)
  d$z <- structure(c(1, 999, 3, 999), class = "ilm_test_no_subset_method")
  cases <- list()
  for (e in list(999, "999", c(999, NA))) for (s in list(NULL, 1:2, c(TRUE, FALSE, TRUE, TRUE)))
    for (rp in list(NA, 0, "z")) {
      a <- list(d, e, rp, cols = "z")
      if (!is.null(s)) a$subset <- s
      cases[[paste(deparse(e), deparse(s), deparse(rp))]] <- a
    }
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
})

test_that("classed columns from another package give what they gave", {
  skip_if_not_installed("data.table")
  d <- data.frame(k = 1:4)
  d$idate <- data.table::as.IDate(c("2020-01-01", "2020-01-02", NA, "2020-01-02"))
  cases <- list()
  for (e in list(data.table::as.IDate("2020-01-02"), as.Date("2020-01-02"), "2020-01-02", 18263L))
    for (s in list(NULL, 2:3)) {
      a <- list(d, e, NA, cols = "idate")
      if (!is.null(s)) a$subset <- s
      cases[[paste(deparse(e), length(s))]] <- a
    }
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
})

test_that("odd shapes give what they gave: a matrix held as a column, no rows, a factor with another class", {
  d <- data.frame(k = 1:3)
  d$m <- matrix(c(1, 999, 3, 999, 5, 999), 3)
  d0 <- frame()[0, ]
  fx <- structure(factor(c("a", "unknown", "b")), class = c("my_factor", "factor"))
  dx <- data.frame(k = 1:3)
  dx$fx <- fx
  cases <- list(
    mcol = list(d, 999, 0, cols = "m"), mcol_sub = list(d, 999, 0, cols = "m", subset = 2:3),
    zero = list(d0, 999, NA), zero_chr = list(d0, "unknown", "z"),
    myfct = list(dx, "unknown", NA, cols = "fx"), myfct_sub = list(dx, "unknown", "z", cols = "fx", subset = 2:3),
    myfct_vec = list(fx, "unknown"), no_errors = list(frame(), character(0)),
    bad_drop = list(frame(), 999, drop_levels = NA))
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
})

test_that("random frames give what they gave", {
  set.seed(5701)
  draw <- function(n) {
    pick <- sample(1:5, 1)
    switch(pick,
      sample(c(1, 2, 999, -1, NA, NaN, 0.5), n, TRUE),
      sample(c(1L, 2L, 999L, -1L, NA), n, TRUE),
      sample(c("a", "b", "unknown", "999", NA, ""), n, TRUE),
      factor(sample(c("a", "b", "unknown", "999", NA), n, TRUE), levels = c("a", "b", "unknown", "999", "z")),
      as.Date("2020-01-01") + sample(c(0:3, NA), n, TRUE))
  }
  cases <- list()
  for (k in 1:300) {
    n <- sample(c(1, 5, 20), 1)
    d <- data.frame(a = draw(n), b = draw(n), stringsAsFactors = FALSE)
    e <- sample(list(999, "999", "unknown", c("unknown", NA), -1L, as.Date("2020-01-02"),
                     factor("a"), NA, c(1, 2)), 1)[[1]]
    a <- list(d, e, sample(list(NA, 0, "z"), 1)[[1]], drop_levels = sample(c(TRUE, FALSE), 1))
    if (n > 1 && sample(c(TRUE, FALSE), 1)) a$subset <- sort(sample(n, sample(n - 1, 1)))
    cases[[as.character(k)]] <- a
  }
  r <- compare_all(ilm_recode_errors, recode_before, cases)
  expect_identical(r$bad, character(0))
  expect_identical(r$n, 300L)
})
