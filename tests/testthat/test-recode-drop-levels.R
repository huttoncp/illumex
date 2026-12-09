# drop_levels in ilm_recode_errors() and ilm_recode_errors_vec(): a factor level
# named in `errors` that no row holds after the recoding is dropped (the
# default) or kept; a replacement that is not yet a level is added, last.

f <- factor(c("a", "b", "unknown", "a", "unknown"), levels = c("a", "b", "unknown", "never"))
d <- data.frame(f = f, k = 1:5)
lv <- function(x) levels(x)
vals <- function(x) as.character(x)

test_that("the whole column recoded: the level goes by default, in both functions, and stays under FALSE", {
  v <- ilm_recode_errors_vec(f, "unknown")
  r <- ilm_recode_errors(d, "unknown", cols = "f")$f
  expect_identical(lv(v), c("a", "b", "never"))
  expect_identical(lv(r), lv(v))
  expect_identical(vals(r), vals(v))
  expect_identical(vals(v), c("a", "b", NA, "a", NA))
  v0 <- ilm_recode_errors_vec(f, "unknown", drop_levels = FALSE)
  r0 <- ilm_recode_errors(d, "unknown", cols = "f", drop_levels = FALSE)$f
  expect_identical(lv(v0), lv(f))
  expect_identical(lv(r0), lv(f))
  expect_identical(vals(r0), vals(v0))
  ## a factor given by itself, with no ind, takes the vector route
  expect_identical(ilm_recode_errors(f, "unknown"), v)
  expect_identical(ilm_recode_errors(f, "unknown", drop_levels = FALSE), v0)
})

test_that("a level that another row still holds is kept, under either setting", {
  for (dl in c(TRUE, FALSE)) {
    r <- ilm_recode_errors(d, "unknown", cols = "f", subset = 1:3, drop_levels = dl)$f
    expect_identical(lv(r), lv(f))
    expect_identical(vals(r), c("a", "b", NA, "a", "unknown"))
    i <- ilm_recode_errors(f, "unknown", ind = 3, drop_levels = dl)
    expect_identical(lv(i), lv(f))
    expect_identical(vals(i), c("a", "b", NA, "a", "unknown"))
  }
  ## when the rows recoded are all the rows that hold it, it goes (default) or stays (FALSE)
  r <- ilm_recode_errors(d, "unknown", cols = "f", subset = c(3, 5))$f
  expect_identical(lv(r), c("a", "b", "never"))
  r0 <- ilm_recode_errors(d, "unknown", cols = "f", subset = c(3, 5), drop_levels = FALSE)$f
  expect_identical(lv(r0), lv(f))
  i <- ilm_recode_errors(f, "unknown", ind = c(3, 5))
  expect_identical(lv(i), c("a", "b", "never"))
  ## keep_all = FALSE returns the chosen rows with the levels the whole column has
  k <- ilm_recode_errors(d, "unknown", cols = "f", subset = 1:3, keep_all = FALSE)
  expect_identical(lv(k$f), lv(f))
  expect_identical(nrow(k), 3L)
})

test_that("a level not named in errors that was unused before the call is left as it was", {
  for (dl in c(TRUE, FALSE)) {
    expect_true("never" %in% lv(ilm_recode_errors_vec(f, "unknown", drop_levels = dl)))
    expect_true("never" %in% lv(ilm_recode_errors(d, "unknown", cols = "f", drop_levels = dl)$f))
    expect_true("never" %in% lv(ilm_recode_errors(d, "nothere", cols = "f", drop_levels = dl)$f))
    expect_true("never" %in% lv(ilm_recode_errors_vec(f, "nothere", drop_levels = dl)))
  }
  ## nothing matched, nothing named: the column is what it was
  expect_identical(ilm_recode_errors(d, "nothere", cols = "f"), d)
  expect_identical(ilm_recode_errors_vec(f, "nothere"), factor(vals(f), levels = lv(f)))
})

test_that("a level named in errors that no row held before the call is dropped by default, and kept under FALSE", {
  v <- ilm_recode_errors_vec(f, "never")
  r <- ilm_recode_errors(d, "never", cols = "f")$f
  expect_identical(lv(v), c("a", "b", "unknown"))
  expect_identical(lv(r), lv(v))
  expect_identical(vals(r), vals(f))
  expect_identical(lv(ilm_recode_errors_vec(f, "never", drop_levels = FALSE)), lv(f))
  expect_identical(lv(ilm_recode_errors(d, "never", cols = "f", drop_levels = FALSE)$f), lv(f))
  ## two named at once, one held and recoded, one unused
  v2 <- ilm_recode_errors_vec(f, c("unknown", "never"))
  expect_identical(lv(v2), c("a", "b"))
  expect_identical(lv(ilm_recode_errors(d, c("unknown", "never"), cols = "f")$f), c("a", "b"))
})

test_that("a replacement that is not a level is added last, on both paths, with no warning", {
  expect_no_warning(v <- ilm_recode_errors_vec(f, "unknown", "z"))
  expect_no_warning(r <- ilm_recode_errors(d, "unknown", "z", cols = "f")$f)
  expect_no_warning(i <- ilm_recode_errors(f, "unknown", "z", ind = c(3, 5)))
  for (x in list(v, r, i)) {
    expect_identical(lv(x), c("a", "b", "never", "z"))
    expect_identical(vals(x), c("a", "b", "z", "a", "z"))
  }
  ## the old level follows the rule: kept while another row holds it, and under FALSE
  p <- ilm_recode_errors(d, "unknown", "z", cols = "f", subset = 1:3)$f
  expect_identical(lv(p), c("a", "b", "unknown", "never", "z"))
  expect_identical(vals(p), c("a", "b", "z", "a", "unknown"))
  keep <- ilm_recode_errors(d, "unknown", "z", cols = "f", drop_levels = FALSE)$f
  expect_identical(lv(keep), c("a", "b", "unknown", "never", "z"))
  expect_identical(lv(ilm_recode_errors_vec(f, "unknown", "z", drop_levels = FALSE)), lv(keep))
  ## a replacement that is a level already adds nothing and moves nothing
  e <- ilm_recode_errors(d, "unknown", "b", cols = "f")$f
  expect_identical(lv(e), c("a", "b", "never"))
  expect_identical(vals(e), c("a", "b", "b", "a", "b"))
  expect_identical(lv(ilm_recode_errors_vec(f, "unknown", "b")), lv(e))
  ## a number is a level by its text
  n <- ilm_recode_errors(d, "unknown", 0, cols = "f")$f
  expect_identical(lv(n), c("a", "b", "never", "0"))
  ## NA as a character is no level
  expect_identical(lv(ilm_recode_errors(d, "unknown", NA_character_, cols = "f")$f), c("a", "b", "never"))
  ## every row recoded to a new level
  all_u <- factor(c("u", "u"))
  expect_identical(lv(ilm_recode_errors_vec(all_u, "u", "z")), "z")
  expect_identical(lv(ilm_recode_errors(data.frame(g = all_u), "u", "z")$g), "z")
})

test_that("a replacement that is the named level itself keeps it", {
  g <- factor(c("a", "unknown"), levels = c("a", "unknown"))
  for (dl in c(TRUE, FALSE)) {
    v <- ilm_recode_errors_vec(g, "unknown", "unknown", drop_levels = dl)
    expect_true("unknown" %in% lv(v))
    expect_identical(vals(v), c("a", "unknown"))
    r <- ilm_recode_errors(data.frame(g = g), "unknown", "unknown", drop_levels = dl)$g
    expect_identical(lv(r), lv(v)); expect_identical(vals(r), vals(v))
  }
})

test_that("a column that is not a factor comes back as before, with either setting", {
  num <- c(1, 999, 3); chr <- c("a", "unknown", "c")
  dt <- as.Date("2026-01-01") + c(0, 1, 2)
  dd <- data.frame(n = num, s = chr, t = dt, stringsAsFactors = FALSE)
  for (dl in c(TRUE, FALSE)) {
    expect_identical(ilm_recode_errors_vec(num, 999, drop_levels = dl), c(1, NA, 3))
    expect_identical(ilm_recode_errors_vec(chr, "unknown", "z", drop_levels = dl), c("a", "z", "c"))
    r <- ilm_recode_errors(dd, c(999, "unknown"), drop_levels = dl)
    expect_identical(r$n, c(1, NA, 3))
    expect_identical(r$s, c("a", NA, "c"))
    expect_identical(r$t, dt)
    m <- matrix(c(1, 999, 3, 4), 2)
    expect_identical(ilm_recode_errors(m, 999, drop_levels = dl), matrix(c(1, NA, 3, 4), 2))
  }
})

test_that("the column's class and attributes stay on the data-frame and ind paths", {
  o <- factor(c("lo", "mid", "hi", "unknown", "lo"), levels = c("lo", "mid", "hi", "unknown"), ordered = TRUE)
  r <- ilm_recode_errors(data.frame(o = o), "unknown")$o
  expect_s3_class(r, "ordered")
  expect_identical(lv(r), c("lo", "mid", "hi"))
  expect_identical(vals(r), c("lo", "mid", "hi", NA, "lo"))
  expect_s3_class(ilm_recode_errors(o, "unknown", ind = 4), "ordered")
  g <- f; attr(g, "label") <- "a label"; names(g) <- letters[1:5]
  i <- ilm_recode_errors(g, "unknown", ind = 3)
  expect_identical(attr(i, "label"), "a label")
  expect_identical(names(i), letters[1:5])
  dg <- data.frame(g = g)
  expect_identical(attr(ilm_recode_errors(dg, "unknown")$g, "label"), "a label")
})

test_that("drop_levels must be one TRUE or FALSE", {
  for (bad in list(NA, "yes", c(TRUE, FALSE), NULL, 1))
    for (fun in list(function(...) ilm_recode_errors_vec(f, "unknown", ...),
                     function(...) ilm_recode_errors(d, "unknown", ...),
                     function(...) ilm_recode_errors(c(1, 999), 999, ...)))
      expect_error(fun(drop_levels = bad), "`drop_levels` must be TRUE or FALSE", fixed = TRUE)
  ## the check for errors comes first, as before
  expect_error(ilm_recode_errors_vec(f, character(0), drop_levels = NA), "at least one value")
})

## today's vector function, copied from main (9f16bb2), to show that its default
## is unchanged wherever the new rules do not apply: a replacement that is not
## one of the levels named in `errors`
old_vec <- function(x, errors, replacement = NA) {
  hit <- if (is.factor(x)) as.character(x) %in% as.character(errors) else x %in% errors
  if (is.factor(x)) {
    lv <- setdiff(levels(x), as.character(errors))
    x <- factor(ifelse(hit, NA_character_, as.character(x)), levels = lv)
    if (!is.na(replacement)) {
      x <- factor(ifelse(hit, as.character(replacement), as.character(x)),
                  levels = unique(c(lv, as.character(replacement))))
    }
    return(x)
  }
  if (any(hit)) x[hit] <- replacement
  x
}

test_that("the vector function's default gives what it gave, on random factors", {
  set.seed(570)
  pool <- c(letters[1:6], "unknown", "N/A")
  for (i in 1:300) {
    levs <- sample(pool, sample(2:8, 1L))
    x <- factor(sample(c(levs, NA), sample(0:12, 1L), replace = TRUE), levels = levs)
    errs <- sample(pool, sample(1:3, 1L))
    repl <- list(NA, NA_character_, "z", "new", 0, if (length(setdiff(levs, errs))) setdiff(levs, errs)[1L] else "q")[[sample(6, 1L)]]
    expect_identical(ilm_recode_errors_vec(x, errs, repl), old_vec(x, errs, repl))
  }
  ## and the other kinds of vector
  expect_identical(ilm_recode_errors_vec(c(1, 999, NA), 999), old_vec(c(1, 999, NA), 999))
  expect_identical(ilm_recode_errors_vec(c("a", "x"), "x", "y"), old_vec(c("a", "x"), "x", "y"))
  expect_identical(ilm_recode_errors_vec(1:3, 99L, 0L), old_vec(1:3, 99L, 0L))
})

test_that("a factor column recoded in a data frame has the levels the vector function gives for the whole column", {
  set.seed(571)
  pool <- c(letters[1:5], "unknown")
  for (i in 1:100) {
    levs <- sample(pool, sample(2:6, 1L))
    x <- factor(sample(c(levs, NA), sample(1:10, 1L), replace = TRUE), levels = levs)
    errs <- sample(pool, sample(1:2, 1L))
    repl <- list(NA, "z")[[sample(2, 1L)]]
    for (dl in c(TRUE, FALSE)) {
      v <- ilm_recode_errors_vec(x, errs, repl, drop_levels = dl)
      r <- ilm_recode_errors(data.frame(x = x), errs, repl, drop_levels = dl)$x
      expect_identical(lv(r), lv(v))
      expect_identical(vals(r), vals(v))
    }
  }
})
