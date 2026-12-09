## A data frame's id is defined for every double. readBin() reads the 32-bit
## word 0x80000000 as NA, which made the id NA for -0, for 2097153, 2^22 + 2,
## 1 + 2^-21 and many other values, so two different frames of one shape had
## the same id. Every id that was defined before is unchanged.

## a double from its bits, as 16 hexadecimal digits, the most significant first
dbl <- function(hex)
  readBin(as.raw(strtoi(substring(hex, seq(1, 15, 2), seq(2, 16, 2)), 16L)), "double", endian = "big")

test_that("ids defined before the mend are unchanged", {
  expect_identical(c(dbl("3FF0000000000000"), dbl("C000000000000000"), dbl("0000000000000000")), c(1, -2, 0))
  ## recorded on main 9f16bb2, before the mend
  d <- data.frame(a = c(1.5, -2, NA, 4), b = c("x", "y", NA, "é"),
                  f = factor(c("u", "v", "u", NA)), l = c(TRUE, FALSE, NA, TRUE),
                  i = c(1L, NA, 3L, 4L), stringsAsFactors = FALSE)
  expect_identical(ilm_data_id(d), "4x5:194f66064e")
  ## 0.1, 1e300 and -1e-300 are given by their bits, as R 4.4.3 read the decimals
  ## on Windows when the id was recorded: R reads a decimal with its own routine,
  ## whose last bit can differ between machines, and the id is of the bits
  x <- c(dbl("3FB999999999999A"), dbl("7E37E43C8800759C"), dbl("81A56E1FC2F8F359"),
         2^53, NA, NaN, Inf, -Inf, 8388607, 2^22 + 1)
  expect_identical(ilm_data_id(data.frame(x = x)), "10x1:d492a11c8a")
  expect_identical(ilm_data_id(data.frame(z = complex(real = c(1, 2.5), imaginary = c(-3, 0)))),
                   "2x1:5a2fee2a4c")
  expect_identical(ilm_data_id(ilm_example_data()), "900x13:a98c16e181")
  expect_identical(ilm_data_id(mtcars), "32x11:01845ee7ce")
  for (v in list(1, 2, 0, 2097152, NA_real_, NaN, Inf, -Inf))
    expect_false(grepl("NA", ilm_data_id(data.frame(a = c(5, v)))))
  expect_identical(ilm_data_id(data.frame(a = c(5, 1))), "2x1:59fd85c92c")
  expect_identical(ilm_data_id(data.frame(a = c(5, 0))), "2x1:a4bf4575fa")
  expect_identical(ilm_data_id(data.frame(a = c(5, NA))), "2x1:3a85b82b0d")
  expect_identical(ilm_data_id(data.frame(a = c(5, NaN))), "2x1:91c04f06b5")
  expect_identical(ilm_data_id(data.frame(a = c(5, Inf))), "2x1:663ec16346")
  expect_identical(ilm_data_id(data.frame(a = c(5, -Inf))), "2x1:4dbc4a2f12")
})

test_that("a value holding the word 0x80000000 gives a defined id, which tells frames apart", {
  vals <- c(-0, round(-0.0001, 3), 2097153, 2097155, 4194303, 2^22 + 2, 1 + 2^-21,
            2097153 + 2 * (0:20), 2^23 - 1 - 4 * (0:5))
  for (v in vals) {
    id <- ilm_data_id(data.frame(a = c(5, v)))
    expect_match(id, "^2x1:[0-9a-f]{10}$", label = format(v, digits = 17))
  }
  ## two different frames of one shape, each holding such a value
  expect_false(ilm_data_id(data.frame(a = c(1, 2097153))) == ilm_data_id(data.frame(a = c(5, 2097153))))
  expect_false(ilm_data_id(data.frame(a = c(1, -0))) == ilm_data_id(data.frame(a = c(5, -0))))
  expect_false(ilm_data_id(data.frame(a = c(5, 2097153))) == ilm_data_id(data.frame(a = c(5, 2097155))))
})

test_that("an id is never NA, over random bit patterns", {
  set.seed(5401)
  bytes <- as.raw(sample(0:255, 8L * 20000L, TRUE))
  ## every eighth pair of words forced to 0x80000000 low or high, so the case
  ## is common rather than one in four billion
  x <- readBin(bytes, "double", n = 20000L, size = 8L, endian = "little")
  w <- readBin(writeBin(x, raw(), endian = "little"), "integer", n = 40000L, size = 4L, endian = "little")
  hit <- seq(1L, 40000L, by = 16L)
  w[hit] <- NA_integer_; w[hit + 3L] <- NA_integer_
  x <- readBin(writeBin(w, raw(), endian = "little"), "double", n = 20000L, size = 8L, endian = "little")
  expect_true(sum(is.na(readBin(writeBin(x, raw(), endian = "little"), "integer",
                               n = 40000L, size = 4L, endian = "little"))) >= 2500L)
  for (k in 0:19) {
    id <- ilm_data_id(data.frame(a = x[k * 1000L + seq_len(1000L)]))
    expect_match(id, "^1000x1:[0-9a-f]{10}$")
  }
  expect_match(ilm_data_id(data.frame(a = x)), "^20000x1:[0-9a-f]{10}$")
})

test_that("a remedies table listed for one such frame is refused for another of its shape", {
  A <- data.frame(x = c(1, 2097153, 3), k = 1)
  B <- data.frame(x = c(9, 2097153, 7), k = 1)
  rem <- ilm_remedies(ilm_check_data(A))
  expect_error(suppressMessages(ilm_apply_remedy(B, rem, "drop_cols/k", reason = "test")),
               "listed for other data")
  out <- suppressMessages(ilm_apply_remedy(A, rem, "drop_cols/k", reason = "test"))
  expect_identical(names(out), "x")
  expect_false(anyNA(attr(out, "cleaning_log")$id_before))
})

## -0 is equal to 0 and prints as 0, so a frame holding it has the id of the
## same frame holding 0.
test_that("a frame holding -0 has the id of the same frame holding 0", {
  expect_true(1 / -0 < 0)                      # it is negative zero
  expect_identical(ilm_data_id(data.frame(a = c(5, -0))), ilm_data_id(data.frame(a = c(5, 0))))
  expect_identical(ilm_data_id(data.frame(a = c(-0, 5))), ilm_data_id(data.frame(a = c(0, 5))))
  ## and that is the id the frame with 0 had before the mend (see the first test)
  expect_identical(ilm_data_id(data.frame(a = c(5, -0))), "2x1:a4bf4575fa")
  ## a value that rounds to -0
  expect_true(1 / round(-0.0001, 3) < 0)
  expect_identical(ilm_data_id(data.frame(a = c(5, round(-0.0001, 3)))),
                   ilm_data_id(data.frame(a = c(5, 0))))
  ## several columns and rows, with a complex column and a column of text
  d0 <- data.frame(x = c(0, 1.5, 0, -2), y = c(3, 0, 0, 7),
                   z = complex(real = c(0, 1, 0, 2), imaginary = c(0, 0, -3, 0)),
                   s = c("a", "b", "c", "d"), stringsAsFactors = FALSE)
  d1 <- d0
  d1$x[c(1, 3)] <- -0
  d1$y[c(2, 3)] <- -0
  d1$z <- complex(real = c(-0, 1, -0, 2), imaginary = c(-0, -0, -3, -0))
  expect_identical(ilm_data_id(d1), ilm_data_id(d0))
  ## -0 does not hide a difference elsewhere
  d2 <- d1; d2$x[2] <- 1.25
  expect_false(ilm_data_id(d2) == ilm_data_id(d0))
  expect_false(ilm_data_id(data.frame(a = c(1, -0))) == ilm_data_id(data.frame(a = c(5, -0))))
})

test_that("turning every 0 into -0 never changes an id, over random frames", {
  set.seed(7)
  for (k in 1:30) {
    n <- sample(2:40, 1)
    d <- data.frame(x = sample(c(0, 0, 1, -1, 2.5, 1e-300, NA, NaN, Inf, 2097153), n, TRUE),
                    y = sample(c(0, 5, -3.25), n, TRUE))
    e <- d
    e$x[which(e$x == 0)] <- -0
    e$y[which(e$y == 0)] <- -0
    expect_identical(ilm_data_id(e), ilm_data_id(d), label = paste("frame", k))
  }
})

test_that("a tiny negative number keeps an id of its own", {
  ## -2^-1074 has the word 0x80000000 as its high word, like -0, and 1 as its low
  tiny <- -2^-1074
  expect_true(tiny < 0)
  id <- ilm_data_id(data.frame(a = c(5, tiny)))
  expect_match(id, "^2x1:[0-9a-f]{10}$")
  expect_false(id == ilm_data_id(data.frame(a = c(5, 0))))
})
