# Replace known-bad values in a vector

The vector path of
[`ilm_recode_errors()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors.md),
exposed for use inside other pipelines. For a factor, a level named in
`errors` that no element holds after the recoding is dropped, unless
`drop_levels = FALSE`, and a replacement that is not yet a level is
added as the last level.

## Usage

``` r
ilm_recode_errors_vec(x, errors, replacement = NA, drop_levels = TRUE)
```

## Arguments

- x:

  A vector.

- errors:

  Values to recode.

- replacement:

  What to put in their place.

- drop_levels:

  `TRUE` (the default) drops a factor level named in `errors` that no
  element of `x` holds after the recoding; `FALSE` keeps it. A level not
  named in `errors` is left as it was, whether or not an element holds
  it. It has no effect on anything that is not a factor.

## Value

A vector of the same length as `x`.

## Examples

``` r
ilm_recode_errors_vec(factor(c("a", "b", "unknown")), errors = "unknown")
#> [1] a    b    <NA>
#> Levels: a b
ilm_recode_errors_vec(factor(c("a", "b", "unknown")), errors = "unknown",
                      drop_levels = FALSE)
#> [1] a    b    <NA>
#> Levels: a b unknown
```
